{*******************************************************}
{                                                       }
{       Thread-safe Dictionary Implementation           }
{                                                       }
{       Copyright (C) 2024-2026 ikelaiah               }
{                                                       }
{*******************************************************}

{
  This unit provides a thread-safe implementation of a generic dictionary
  that can be used in multi-threaded applications. It uses a hash table
  with separate chaining for collision resolution and provides automatic
  resizing when the load factor threshold is reached.

  Features:
  - Thread-safe operations using re-entrant critical sections
  - Separate chaining for collision handling
  - Automatic resizing when load factor exceeds 0.75
  - Support for custom hash functions and equality comparers
  - Dictionary-shaped API (not a proven drop-in replacement for Delphi's
    TDictionary; see ROADMAP's compatibility discussion)
  - RAII-style locking mechanism

  Key lookup behaviour:
  - string keys hash with XXHash32, integer keys with MultiplicativeHash,
    floating-point keys by normalized value and other keys with the RTL comparer
    unless a custom hash function is supplied.
  - Each nil callback selects its own default. Equal keys must hash alike.

  NOTE: This implementation shares common hash table patterns with ThreadSafeCollections.HashSet.
        Both use: bucket arrays, GetBucketIndex, Resize, CheckLoadFactor, and entry chaining.
        Future refactoring could extract a common base class to reduce duplication.

  Usage example:
    var
      Dict: specialize TThreadSafeDictionary<string, integer>;
      Pair: specialize TPair<string, integer>;
    begin
      Dict := TThreadSafeDictionary<string, integer>.Create;
      try
        Dict.Add('one', 1);
        Dict.AddOrSetValue('two', 2);

        // Using TPair from Generics.Collections;
        // dictionary iteration is a snapshot taken at loop start.
        for Pair in Dict do
          WriteLn(Format('%s: %d', [Pair.Key, Pair.Value]));
      finally
        Dict.Free;
      end;
    end;
}

unit ThreadSafeCollections.Dictionary;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses
  SysUtils, Classes, SyncObjs, HashFunctions, TypInfo, Generics.Defaults,
  ThreadSafeCollections.Interfaces, ThreadSafeCollections.ErrorMessages,
  Generics.Collections;


type
  { EKeyNotFoundException
    Custom exception raised when attempting to access a non-existent key }
  EKeyNotFoundException = class(Exception);

  { TDictionaryEntry
    Internal record representing a key-value pair in the hash table

    Parameters:
      TKey - The type of the dictionary keys
      TValue - The type of the dictionary values

    Fields:
      Key: The lookup key
      Value: The stored value
      Hash: Cached hash value to avoid recalculation during resize
      Next: Pointer to next entry (for handling collisions via chaining) }
  generic TDictionaryEntry<TKey, TValue> = record
    Key: TKey;
    Value: TValue;
    Hash: cardinal;
    Next: ^TDictionaryEntry;
  end;

  { THashFunction
    Function type for custom key hashing

    Parameters:
      T - The type of the key to hash
    Returns:
      Cardinal - The hash value for the key }
  generic THashFunction<T> = function(const Key: T): Cardinal;

  { TEqualityComparison
    Function type for custom key comparison

    Parameters:
      T - The type of the keys to compare
      Left, Right - The keys to compare
    Returns:
      Boolean - True if keys are equal, False otherwise }
  generic TEqualityComparison<T> = function(const Left, Right: T): Boolean;

  // The updater runs outside the method's locks and may be retried.
  generic TDictionaryUpdater<T> = function(const Current: T): T;

  { TThreadSafeDictionary
    Thread-safe implementation of a generic dictionary

    Parameters:
      TKey - The type of the dictionary keys
      TValue - The type of the dictionary values

    Thread Safety:
      All public methods are protected by recursive critical sections
      The Lock method provides RAII-style locking for bulk operations }
  generic TThreadSafeDictionary<TKey, TValue> = class(TInterfacedObject, 
    specialize IThreadSafeDictionary<TKey, TValue>)
  private
    type
      {$IFDEF TSC_ADAPTIVE_DICTIONARY}
      // Slot zero serializes allocator and count changes. Bucket counts are
      // powers of two >= 4, so every entry in a chain shares a slot.
      TDictionaryLock = class
        Slots: array[0..3] of TCriticalSection;
        LastSlot: Integer;
        Active: LongInt;
        InsertRun: Integer;
        function AcquireBucket(Hash: Cardinal): TCriticalSection;
        constructor Create(Striped: Boolean);
        destructor Destroy; override;
        procedure Acquire;
        procedure Release;
      end;

      TDictionaryToken = class(TInterfacedObject, ILockToken)
      private
        FGuard: TDictionaryLock;
      public
        constructor Create(Guard: TDictionaryLock);
        destructor Destroy; override;
        procedure Release;
      end;

      {$ENDIF}
      // PEntry is a pointer to a TEntry record, representing a single entry in the hash table
      PEntry = ^TEntry;

      // TEntry represents a key-value pair stored in the dictionary along with its hash and a pointer to the next entry (for collision resolution)
      TEntry = record
        Key: TKey;                         // The key associated with the value
        Value: TValue;                     // The value associated with the key
        Hash: Cardinal;                    // Cached hash value of the key to optimize lookups
        Next: PEntry;                      // Pointer to the next entry in the same bucket (in case of hash collisions)
      end;

      // TEnumerator is a helper class to enable iteration over the dictionary's key-value pairs.
      // It takes a snapshot of all entries at construction time so that modifications to the
      // dictionary during iteration do not cause access violations or corrupt the traversal.
      TEnumerator = class
      private
        type
          TSnapshot = array of specialize TPair<TKey, TValue>;
      private
        FSnapshot: TSnapshot;                        // Snapshot of key-value pairs taken at construction
        FSnapshotIndex: Integer;                     // Current position in the snapshot (-1 = before first)

        // Retrieves the current key-value pair
        function GetCurrent: specialize TPair<TKey, TValue>;

      public
        // Constructor initializes the enumerator and snapshots the dictionary contents
        constructor Create(ADictionary: TThreadSafeDictionary);

        // Destructor cleans up any resources
        destructor Destroy; override;

        // Advances the enumerator to the next key-value pair
        function MoveNext: Boolean;

        // Property to access the current key-value pair
        property Current: specialize TPair<TKey, TValue> read GetCurrent;
      end;

  private
    const
      INITIAL_BUCKET_COUNT = 16;   // Initial number of buckets in the hash table
      LOAD_FACTOR = 0.75;          // Load factor threshold to trigger resizing (75% full)
      ENTRY_BLOCK_SIZE = 256;      // Entries per allocator block (~8 KB for <string,int>)

    type
      TBatchValues = specialize TValueArray<TValue>;
      PStoredValue = ^TValue;

      // Key kind cached at construction to avoid repeated TypeInfo pointer comparisons
      // on every hash operation.
      TKeyKind = (kkString, kkInteger, kkSingle, kkDouble, kkExtended, kkOther);

      // Block allocator for TEntry records.
      // Allocates entries in flat blocks of ENTRY_BLOCK_SIZE to avoid per-entry heap
      // calls and improve cache locality.  Freed entries are recycled via a freelist
      // (the entry's own Next pointer is reused as the freelist link).
      // Hold the primary lock when accessing the allocator.
      PEntryBlock = ^TEntryBlock;
      TEntryBlock = record
        Entries: array[0..ENTRY_BLOCK_SIZE - 1] of TEntry;
        Next: PEntryBlock;   // singly-linked list of blocks
      end;

      TEntryAllocator = record
        FBlocks:      PEntryBlock;  // head of the block chain
        FFreeList:    PEntry;       // recycled entries waiting for reuse
        FUsedInBlock: Integer;      // entries consumed from the current (head) block
        procedure Init;
        function  Alloc: PEntry;
        procedure RecycleEntry(Entry: PEntry);
        procedure ReleaseAll;
      end;

  private
    {$IFDEF TSC_ADAPTIVE_DICTIONARY}
    FStriped: Boolean;
    FLock: TDictionaryLock;
    {$ELSE}
    FLock: TRecursiveCriticalSection;
    {$ENDIF}
    FBuckets: array of PEntry;   // Dynamic array of bucket heads; each bucket is a linked list of entries
    FCount: integer;             // Current number of key-value pairs stored in the dictionary
    FHashFunc: specialize THashFunction<TKey>;             // Custom hash function for hashing keys
    FEqualityComparer: specialize TEqualityComparison<TKey>; // Custom equality comparison function for keys
    FDefaultKeyComparer: specialize IEqualityComparer<TKey>; // Type-aware fallback equality for keys
    FValueComparer: specialize IEqualityComparer<TValue>;  // Type-aware default equality for values
    FKeyKind: TKeyKind;          // Cached key type to avoid TypeInfo comparisons per call
    FAllocator: TEntryAllocator; // Slab allocator for TEntry records

    { 
      Internal methods for hash table operations 
    }

    function FloatValue(const Key: TKey): Extended;

    { GetHashValue
      Computes the hash value for a given key
      
      Parameters:
        Key: The key to hash
      
      Returns:
        A positive cardinal value representing the hash
      
      Notes:
        - Uses custom hash function if provided
        - Falls back to type-specific hash for basic types
        - Ensures result is always positive }
    function GetHashValue(const Key: TKey): cardinal;

    { GetBucketIndex
      Maps a hash value to a bucket index
      
      Parameters:
        Hash: The hash value to map
      
      Returns:
        Index of the bucket for this hash
      
      Notes:
        - Uses bitwise AND for efficient modulo operation
        - Requires bucket count to be power of 2 }
    function GetBucketIndex(Hash: cardinal): integer; inline;

    { Resize
      Resizes the hash table and rehashes all entries
      
      Parameters:
        NewSize: The new size for the bucket array
      
      Notes:
        - Must be called within a lock
        - Preserves all existing entries
        - Maintains collision chains }
    procedure Resize(NewSize: integer);
    procedure CompactLocked;
    procedure ReserveBucketsLocked(Size: Integer);

    { CheckLoadFactor
      Monitors and maintains hash table efficiency
      
      Notes:
        - Called after each Add operation
        - Triggers resize when load > LOAD_FACTOR
        - Must be called within a lock }
    procedure CheckLoadFactor;

    { FindEntry
      Locates an entry in a specific bucket
      
      Parameters:
        Key: The key to find
        Hash: Pre-calculated hash value
        BucketIdx: Pre-calculated bucket index
      
      Returns:
        Pointer to found entry or nil if not found
      
      Notes:
        - Must be called within a lock
        - Uses cached hash for optimization }
    function FindEntry(const Key: TKey; Hash: cardinal; BucketIdx: integer): PEntry;

    { FindValue
      Searches for a specific value in the dictionary
      
      Parameters:
        Value: The value to find
      
      Returns:
        True if value exists, False otherwise
      
      Notes:
        - Must be called within a lock
        - Uses the RTL's type-aware default equality comparer }
    function FindValue(const Value: TValue): Boolean;

    // Compares two keys for equality using the equality comparer
    function CompareKeys(const Left, Right: TKey): Boolean;

    // Private helper methods
    function GetCount: Integer;
    procedure SetItem(const Key: TKey; const Value: TValue);

    procedure InitializeStorage(InitialCapacity: Integer;
      const AHashFunc: specialize THashFunction<TKey>;
      const AEqualityComparer: specialize TEqualityComparison<TKey>; AllowAdaptive: Boolean);
    function RemoveHashed(const Key: TKey; Hash: Cardinal; Destination: PStoredValue): Boolean;
    function TryBatch(const Keys: array of TKey; var Values: specialize TValueArray<TValue>;
      Claim: Boolean): Boolean;
    function BatchLocked(const Keys: array of TKey; var Pending: specialize TValueArray<TValue>;
      Claim: Boolean; const Tables: array of TThreadSafeDictionary; Shift: Integer): Boolean;
    procedure UnlinkKnown(Entry: PEntry);
    function RemoveEntry(const Key: TKey; Destination: PStoredValue): Boolean;
    procedure AddOrSetHashed(const Key: TKey; const Value: TValue; Hash: Cardinal); inline;
    procedure InternalInsertNew(const Key: TKey; const Value: TValue;
      Hash: Cardinal; BucketIdx: Integer);

  public
    { Create
      Creates a new dictionary with default settings
      
      The default constructor initializes the dictionary with:
      - Initial capacity of 16 buckets
      - Default hash function based on key type
      - Default equality comparison based on key type }
    constructor Create;

    { Create
      Creates a new dictionary with specified initial capacity
      
      Parameters:
        InitialCapacity: Desired initial bucket count (will be rounded up to next power of 2)
      
      Notes:
        Actual capacity will be at least MIN_BUCKET_COUNT (4) }
    constructor Create(InitialCapacity: integer);

    { Create
      Creates a new dictionary with custom hash and equality functions
      
      Parameters:
        AHashFunc: Custom function to compute hash values for keys
        AEqualityComparer: Custom function to compare keys for equality
      
      Use this constructor when working with compound keys or when
      custom hash/equality behavior is needed }
    constructor Create(const AHashFunc: specialize THashFunction<TKey>;
                      const AEqualityComparer: specialize TEqualityComparison<TKey>);

    { Create
      Creates a new dictionary with specified capacity and custom functions
      
      Parameters:
        InitialCapacity: Desired initial bucket count (will be rounded up to next power of 2)
        AHashFunc: Custom function to compute hash values for keys
        AEqualityComparer: Custom function to compare keys for equality
      
      This is the most flexible constructor, allowing full customization of both
      initial capacity and key handling behavior }
    constructor Create(InitialCapacity: integer;
                      const AHashFunc: specialize THashFunction<TKey>;
                      const AEqualityComparer: specialize TEqualityComparison<TKey>);

    { Destroy
      Cleans up all resources used by the dictionary
      
      Notes:
        - Automatically called when the dictionary is freed
        - Releases all memory used by entries
        - Releases the critical section }
    destructor Destroy; override;

    { Add
      Adds a new key-value pair to the dictionary
      
      Parameters:
        Key: The key to add
        Value: The value to associate with the key
      
      Raises:
        EArgumentException if the key already exists
      
      Thread Safety:
        Method is thread-safe }
    procedure Add(const Key: TKey; const Value: TValue);

    { GetItem
      Retrieves the value associated with a key
      
      Parameters:
        Key: The key to look up
      
      Returns:
        The value associated with the key
      
      Raises:
        EKeyNotFoundException if the key doesn't exist
      
      Thread Safety:
        Method is thread-safe }
    function GetItem(const Key: TKey): TValue;

    { TryGetValue
      Attempts to retrieve a value for the specified key
      
      Parameters:
        Key: The key to look up
        Value: Output parameter that receives the found value
      
      Returns:
        True if the key was found, False otherwise
      
      Thread Safety:
        Method is thread-safe }
    function TryGetValue(const Key: TKey; out Value: TValue): boolean;

    { Remove
      Removes a key-value pair from the dictionary
      
      Parameters:
        Key: The key to remove
      
      Returns:
        True if the key was found and removed
        False if the key wasn't found
      
      Thread Safety:
        Method is thread-safe }
    function Remove(const Key: TKey): boolean;

    { AddOrSetValue
      Adds a new key-value pair or updates an existing one
      
      Parameters:
        Key: The key to add or update
        Value: The value to store
      
      Notes:
        - If the key exists, its value is updated
        - If the key doesn't exist, a new pair is added
      
      Thread Safety:
        Method is thread-safe }
    procedure AddOrSetValue(const Key: TKey; const Value: TValue);

    { First
      Retrieves the first key-value pair in the dictionary
      
      Parameters:
        Key: Output parameter that receives the first key
        Value: Output parameter that receives the first value
      
      Returns:
        True if the dictionary is not empty and a pair was retrieved
        False if the dictionary is empty
      
      Notes:
        - The "first" pair is implementation-dependent
        - Don't rely on any specific ordering
      
      Thread Safety:
        Method is thread-safe }
    function First(out Key: TKey; out Value: TValue): boolean;

    { Last
      Retrieves the last key-value pair in the dictionary
      
      Parameters:
        Key: Output parameter that receives the last key
        Value: Output parameter that receives the last value
      
      Returns:
        True if the dictionary is not empty and a pair was retrieved
        False if the dictionary is empty
      
      Notes:
        - The "last" pair is implementation-dependent
        - Don't rely on any specific ordering
      
      Thread Safety:
        Method is thread-safe }
    function Last(out Key: TKey; out Value: TValue): boolean;

    { Clear
      Removes all key-value pairs from the dictionary
      
      Notes:
        - Maintains the current bucket count
        - Properly disposes of all entries
        - Resets count to 0
      
      Thread Safety:
        Method is thread-safe }
    procedure Clear;

    // Returns the number of key-value pairs currently stored in the dictionary.
    // Read as a property for consistency with the other collections.
    property Count: Integer read GetCount; 

    { ResizeBuckets
      Manually resizes the internal bucket array
      
      Parameters:
        NewSize: Desired new bucket count
      
      Notes:
        - Size will be adjusted to next power of 2
        - Won't resize smaller than minimum bucket count
        - Won't resize smaller than needed for current items
      
      Raises:
        Exception if new size is too small for current items
      
      Thread Safety:
        Method is thread-safe }
    procedure ResizeBuckets(NewSize: integer);

    { GetBucketCount
      Returns the current number of buckets in the hash table
      
      Returns:
        The current number of buckets (always a power of 2)
      
      Thread Safety:
        Method is thread-safe }
    function GetBucketCount: integer; 

    // Property to access the number of buckets
    property BucketCount: integer read GetBucketCount; 

    // Default property to access items by key, supports read and write operations
    property Items[const Key: TKey]: TValue read GetItem write AddOrSetValue; default;

    { GetEnumerator
      Creates an enumerator for iterating over the dictionary
      
      Returns:
        A new TEnumerator instance
      
      Notes:
        - Enumerator snapshots all pairs while briefly locked, then releases
          the lock; the snapshot is stable for the whole iteration even if the
          dictionary is modified meanwhile
        - Remember to free the enumerator when done
      
      Thread Safety:
        Iteration is thread-safe }
    function GetEnumerator: TEnumerator;

    { Lock
      Acquires an exclusive lock on the dictionary for the calling thread
      
      Returns:
        An ILockToken that automatically releases the lock when freed
      
      Notes:
        - The lock is re-entrant for the same thread: public methods can be
          called while a token is held, and other threads are mutually
          excluded for the whole sequence. This makes a sequence such as
          'check then update' atomic when guarded by one token.
        - Prefer the atomic helpers when a single call covers the workflow.
      
      Usage:
        var
          LockToken: ILockToken;
        begin
          LockToken := Dict.Lock;  // Lock acquired here
          try
            // Multiple thread-safe operations
            Dict.Add('one', 1);
            Dict.Remove('two');
            Dict.AddOrSetValue('three', 3);
          finally
            LockToken := nil;  // Lock released here
          end;
        end;
      
      Thread Safety:
        Core mechanism for atomic multi-operation sequences }
    function Lock: ILockToken;

    { ContainsKey
      Checks if the dictionary contains the specified key
      
      Parameters:
        Key: The key to check for
        
      Returns:
        True if the key exists, False otherwise
        
      Thread Safety:
        Method is thread-safe }
    function ContainsKey(const Key: TKey): Boolean;

    { GetKeys
      Returns an array containing all keys in the dictionary
      
      Returns:
        Array of TKey containing all dictionary keys
        
      Thread Safety:
        Method is thread-safe }
    function GetKeys: specialize TKeyArray<TKey>;

    { GetValues 
      Returns an array containing all values in the dictionary
      
      Returns:
        Array of TValue containing all dictionary values
        
      Thread Safety:
        Method is thread-safe }
    function GetValues: specialize TValueArray<TValue>;

    { TrimExcess
      Reduces the internal capacity to match the actual item count
      
      Notes:
        - Only trims if significant memory can be saved
        - May take longer with large dictionaries
        
      Thread Safety:
        Method is thread-safe }
    procedure TrimExcess;
    // Also reclaim unused entry blocks, copying live entries if needed.
    procedure Compact;
    // Reserve bucket space for a total entry count. Stripes share the hint evenly.
    procedure EnsureCapacity(Minimum: Integer);

    { TryAdd
      Attempts to add a key-value pair if the key doesn't exist
      
      Parameters:
        Key: The key to add
        Value: The value to associate with the key
        
      Returns:
        True if added successfully, False if key already exists
        
      Thread Safety:
        Method is thread-safe }
    function TryAdd(const Key: TKey; const Value: TValue): Boolean;

    // Atomic workflows on the concrete class. Keep the 1.x interface unchanged.
    function GetOrAdd(const Key: TKey; const AddValue: TValue): TValue;
    function TryUpdate(const Key: TKey; const NewValue, ExpectedValue: TValue): Boolean;
    function AddOrUpdate(const Key: TKey; const AddValue: TValue;
      Update: specialize TDictionaryUpdater<TValue>): TValue;
    function TryRemove(Key: TKey; out Value: TValue): Boolean;
    // Return values in request order. Missing keys fail the entire request.
    function TryGetValues(const Keys: array of TKey; var Values: specialize TValueArray<TValue>): Boolean;
    // Also reject equivalent keys. Only remove after all copies have succeeded.
    function TryRemoveBatch(const Keys: array of TKey; var Values: specialize TValueArray<TValue>): Boolean;
    // Skip missing keys. Earlier removals survive a callback failure.
    function RemoveRange(const Keys: array of TKey): Integer;

    { AddRange
      Adds all key-value pairs from another dictionary
      
      Parameters:
        ADictionary: Source dictionary to copy from
        
      Notes:
        - Skips if source dictionary is nil
        - Updates existing keys using AddOrSetValue
        - Thread-safe on both dictionaries
        
      Thread Safety:
        - Method is thread-safe
        - Locks both source and destination dictionaries }
    procedure AddRange(const ADictionary: specialize IThreadSafeDictionary<TKey, TValue>); overload;

    { AddRange
      Adds all key-value pairs from an array
      
      Parameters:
        AArray: Array of key-value pairs to add
        
      Thread Safety:
        Method is thread-safe }
    procedure AddRange(const AArray: specialize TPairArray<TKey, TValue>); overload;

    { ToArray
      Converts the dictionary contents to an array of key-value pairs
      
      Returns:
        Array of TPair containing all dictionary entries
        
      Thread Safety:
        Method is thread-safe }
    function ToArray: specialize TPairArray<TKey, TValue>;

    { ContainsValue
      Checks if the dictionary contains the specified value
      
      Parameters:
        Value: The value to search for
        
      Returns:
        True if value exists, False otherwise
        
      Notes:
        - This operation requires scanning all entries
        - May be slow for large dictionaries
        
      Thread Safety:
        Method is thread-safe }
    function ContainsValue(const Value: TValue): Boolean;
  end;

  // Independent tables. Routing uses the high bits of the Dictionary's
  // 31-bit hash. Each bucket mask uses the low bits of the same hash.
  generic TStripedDictionary<TKey, TValue> = class(TInterfacedObject, specialize IThreadSafeDictionary<TKey, TValue>)
  private
    type
      TBatchValues = specialize TValueArray<TValue>;
      TPart = specialize TThreadSafeDictionary<TKey, TValue>;
      TPartition = class(TPart)
      public
        constructor CreatePartition(Capacity: Integer;
          const HashFunc: specialize THashFunction<TKey>;
          const Equal: specialize TEqualityComparison<TKey>);
      end;
      TPairs = specialize TPairArray<TKey, TValue>;
      TAllLocks = class(TInterfacedObject, ILockToken)
      private
        FOwner: TStripedDictionary;
      public
        constructor Create(Owner: TStripedDictionary);
        destructor Destroy; override;
        procedure Release;
      end;
      TEnumerator = class
      private
        FSnapshot: specialize TPairArray<TKey, TValue>;
        FIndex: Integer;
        function GetCurrent: specialize TPair<TKey, TValue>;
      public
        constructor Create(Owner: TStripedDictionary);
        function MoveNext: Boolean;
        property Current: specialize TPair<TKey, TValue> read GetCurrent;
      end;
  private
    FParts: array of TPart;
    FShift: Integer;
    function Route(const Key: TKey; out Hash: Cardinal): TPart; inline;
    procedure AcquireAll;
    procedure ReleasePrefix(Held: Integer);
    procedure ReleaseAll;
    function LockedCount: Integer;
    function GetCount: Integer;
    function GetStripeCount: Integer;
    procedure SetItem(const Key: TKey; const Value: TValue);
    function Put(const Key: TKey; const Value: TValue; Replace: Boolean): Boolean;
    function TryBatch(const Keys: array of TKey; var Values: specialize TValueArray<TValue>;
      Claim: Boolean): Boolean;
    function Erase(const Key: TKey; Destination: TPart.PStoredValue): Boolean;
  public
    constructor Create(InitialCapacity: Integer = 256; AStripeCount: Integer = 16);
    constructor Create(const AHashFunc: specialize THashFunction<TKey>;
      const AEqualityComparer: specialize TEqualityComparison<TKey>;
      InitialCapacity: Integer = 256; AStripeCount: Integer = 16);
    destructor Destroy; override;
    procedure Add(const Key: TKey; const Value: TValue);
    function TryAdd(const Key: TKey; const Value: TValue): Boolean;
    procedure AddOrSetValue(const Key: TKey; const Value: TValue);
    function ContainsKey(const Key: TKey): Boolean;
    function ContainsValue(const Value: TValue): Boolean;
    function GetItem(const Key: TKey): TValue;
    function TryGetValue(const Key: TKey; out Value: TValue): Boolean;
    function Remove(const Key: TKey): Boolean;
    function TryRemove(Key: TKey; out Value: TValue): Boolean;
    // Return values in request order. Missing keys fail the entire request.
    function TryGetValues(const Keys: array of TKey; var Values: specialize TValueArray<TValue>): Boolean;
    // Also reject equivalent keys. Only remove after all copies have succeeded.
    function TryRemoveBatch(const Keys: array of TKey; var Values: specialize TValueArray<TValue>): Boolean;
    // Skip missing keys. Earlier removals survive a callback failure.
    function RemoveRange(const Keys: array of TKey): Integer;
    function GetOrAdd(const Key: TKey; const AddValue: TValue): TValue;
    function TryUpdate(const Key: TKey; const NewValue, ExpectedValue: TValue): Boolean;
    function AddOrUpdate(const Key: TKey; const AddValue: TValue;
      Update: specialize TDictionaryUpdater<TValue>): TValue;
    procedure AddRange(const ADictionary: specialize IThreadSafeDictionary<TKey, TValue>); overload;
    procedure AddRange(const AArray: specialize TPairArray<TKey, TValue>); overload;
    function ToArray: specialize TPairArray<TKey, TValue>;
    function GetKeys: specialize TKeyArray<TKey>;
    function GetValues: specialize TValueArray<TValue>;
    function GetEnumerator: TEnumerator;
    function Lock: ILockToken;
    procedure Clear;
    procedure TrimExcess;
    // Also reclaim unused entry blocks, copying live entries if needed.
    procedure Compact;
    // Reserve bucket space for a total entry count. Stripes share the hint evenly.
    procedure EnsureCapacity(Minimum: Integer);
    // Exact at one instant. Nonpositive thresholds always succeed.
    function HasAtLeast(Minimum: Integer): Boolean;
    function IsEmpty: Boolean;
    property StripeCount: Integer read GetStripeCount;
    property Count: Integer read GetCount;
    property Items[const Key: TKey]: TValue read GetItem write AddOrSetValue; default;
  end;

implementation

uses Math;

{$IFDEF TSC_ADAPTIVE_DICTIONARY}
constructor TThreadSafeDictionary.TDictionaryLock.Create(Striped: Boolean);
var
  I: Integer;
begin
  inherited Create;
  if Striped then LastSlot := High(Slots) else LastSlot := 0;
  for I := 0 to LastSlot do Slots[I] := TCriticalSection.Create;
end;

destructor TThreadSafeDictionary.TDictionaryLock.Destroy;
var
  I: Integer;
begin
  for I := LastSlot downto 0 do Slots[I].Free;
  inherited Destroy;
end;

// A mode transition holds every slot. A stale hint is rechecked under
// the selected slot before accessing the table. Never upgrade a slot.
function TThreadSafeDictionary.TDictionaryLock.AcquireBucket(Hash: Cardinal): TCriticalSection;
begin
  Result := Slots[0];
  if InterlockedCompareExchange(Active, 0, 0) = 0 then
    if Result.TryEnter then
    begin
      if Active = 0 then Exit;
      Result.Release;
    end;
  Result := Slots[Hash and High(Slots)];
  Result.Acquire;
  if Result = Slots[0] then
  begin
    InsertRun := 0;
    Exit;
  end;
  if Active <> 0 then Exit;
  Result.Release;
  Acquire;
  try
    InsertRun := 0;
    InterlockedExchange(Active, 1);
    // Retain one recursive acquisition across the transition.
    Result.Acquire;
  finally
    Release;
  end;
end;

procedure TThreadSafeDictionary.TDictionaryLock.Acquire;
var
  I: Integer;
begin
  for I := 0 to LastSlot do Slots[I].Acquire;
end;

procedure TThreadSafeDictionary.TDictionaryLock.Release;
var
  I: Integer;
begin
  for I := LastSlot downto 0 do Slots[I].Release;
end;

constructor TThreadSafeDictionary.TDictionaryToken.Create(Guard: TDictionaryLock);
begin
  inherited Create;
  Guard.Acquire;
  FGuard := Guard;
end;

procedure TThreadSafeDictionary.TDictionaryToken.Release;
begin
  if FGuard = nil then Exit;
  FGuard.Release;
  FGuard := nil;
end;

destructor TThreadSafeDictionary.TDictionaryToken.Destroy;
begin
  Release;
  inherited Destroy;
end;


{$ENDIF}
{ TEntryAllocator implementation }

procedure TThreadSafeDictionary.TEntryAllocator.Init;
begin
  FBlocks      := nil;
  FFreeList    := nil;
  FUsedInBlock := ENTRY_BLOCK_SIZE;  // force new block on first Alloc
end;

function TThreadSafeDictionary.TEntryAllocator.Alloc: PEntry;
var
  NewBlock: PEntryBlock;
begin
  // Prefer a recycled entry from the freelist
  if FFreeList <> nil then
  begin
    Result    := FFreeList;
    FFreeList := FFreeList^.Next;
    // Entry was finalized in RecycleEntry; re-initialize managed fields
    Initialize(Result^);
    Exit;
  end;

  // Need a fresh slot — allocate a new block if the current one is full
  if FUsedInBlock >= ENTRY_BLOCK_SIZE then
  begin
    New(NewBlock);  // New zeroes the block; FPC runtime initialises managed fields in Entries[]
    NewBlock^.Next := FBlocks;
    FBlocks        := NewBlock;
    FUsedInBlock   := 0;
  end;

  Result := @FBlocks^.Entries[FUsedInBlock];
  Inc(FUsedInBlock);
  // Slot is already zero-initialised by New(NewBlock), no explicit Initialize needed
end;

procedure TThreadSafeDictionary.TEntryAllocator.RecycleEntry(Entry: PEntry);
begin
  Finalize(Entry^);          // release managed-type reference counts (Key, Value)
  Entry^.Next := FFreeList;  // reuse Next as freelist link
  FFreeList   := Entry;
end;

procedure TThreadSafeDictionary.TEntryAllocator.ReleaseAll;
var
  Block, NextBlock: PEntryBlock;
  I: Integer;
begin
  Block := FBlocks;
  while Block <> nil do
  begin
    NextBlock := Block^.Next;
    // Finalize every slot.  Slots never handed out are zero (nil managed fields) — no-op.
    // Slots already recycled were finalized in RecycleEntry; their fields are nil — no-op.
    // Using FreeMem (not Dispose) to avoid the compiler generating a second FinalizeArray
    // over the entire Entries array, which would double-finalize managed fields.
    for I := 0 to ENTRY_BLOCK_SIZE - 1 do
      Finalize(Block^.Entries[I]);
    FreeMem(Block, SizeOf(TEntryBlock));
    Block := NextBlock;
  end;
  FBlocks      := nil;
  FFreeList    := nil;
  FUsedInBlock := ENTRY_BLOCK_SIZE;
end;


{ TThreadSafeDictionary implementation }

constructor TThreadSafeDictionary.Create;
begin
  Create(INITIAL_BUCKET_COUNT, nil, nil);  // Pass nil for hash and equality functions
end;

constructor TThreadSafeDictionary.Create(InitialCapacity: integer);
begin
  Create(InitialCapacity, nil, nil);  // Pass nil for hash and equality functions
end;


constructor TThreadSafeDictionary.Create(const AHashFunc: specialize THashFunction<TKey>;
                                       const AEqualityComparer: specialize TEqualityComparison<TKey>);
begin
  Create(INITIAL_BUCKET_COUNT, AHashFunc, AEqualityComparer);
end;

constructor TThreadSafeDictionary.Create(InitialCapacity: integer;
                                       const AHashFunc: specialize THashFunction<TKey>;
                                       const AEqualityComparer: specialize TEqualityComparison<TKey>);
begin
  inherited Create;
  InitializeStorage(InitialCapacity, AHashFunc, AEqualityComparer, True);
end;

procedure TThreadSafeDictionary.InitializeStorage(InitialCapacity: Integer;
  const AHashFunc: specialize THashFunction<TKey>;
  const AEqualityComparer: specialize TEqualityComparison<TKey>; AllowAdaptive: Boolean);
var
  AdjustedSize:Integer;
begin
  {$IFDEF TSC_ADAPTIVE_DICTIONARY}
  // Keep callback and managed-value paths exclusive for safe reentry.
  FStriped := AllowAdaptive and not Assigned(AHashFunc) and not Assigned(AEqualityComparer)
    and ((TypeInfo(TKey) = TypeInfo(Integer)) or (TypeInfo(TKey) = TypeInfo(string)))
    and (TypeInfo(TValue) = TypeInfo(Integer));
  FLock := TDictionaryLock.Create(FStriped);
  {$ELSE}
  FLock := TRecursiveCriticalSection.Create;
  {$ENDIF}
  FAllocator.Init;

  // Store the custom functions or use defaults
  FHashFunc := AHashFunc;
  FEqualityComparer := AEqualityComparer;
  FDefaultKeyComparer := specialize TEqualityComparer<TKey>.Default;
  FValueComparer := specialize TEqualityComparer<TValue>.Default;

  // Cache key type once so GetHashValue uses a fast case branch instead of
  // TypeInfo pointer comparisons on every single hash call.
  if TypeInfo(TKey) = TypeInfo(string) then
    FKeyKind := kkString
  else if TypeInfo(TKey) = TypeInfo(integer) then
    FKeyKind := kkInteger
  else if PTypeInfo(TypeInfo(TKey))^.Kind = tkFloat then
    case GetTypeData(TypeInfo(TKey))^.FloatType of
      ftSingle:   FKeyKind := kkSingle;
      ftDouble:   FKeyKind := kkDouble;
      ftExtended: FKeyKind := kkExtended;
    else
      FKeyKind := kkOther; // Currency and Comp have integer representations.
    end
  else
    FKeyKind := kkOther;

  // Ensure power of 2 and minimum size
  AdjustedSize := RoundedCollectionCapacity(InitialCapacity);
  SetLength(FBuckets, AdjustedSize);
  FCount := 0;
end;


destructor TThreadSafeDictionary.Destroy;
begin
  if Assigned(FLock) then Clear;
  FLock.Free;
  inherited Destroy;
end;

function TThreadSafeDictionary.GetBucketCount: integer;
begin
  FLock.Acquire;
  try
    Result := Length(FBuckets);
  finally
    FLock.Release;
  end;
end;


procedure TThreadSafeDictionary.ResizeBuckets(NewSize: integer);
var
  MinRequired: integer;
  AdjustedSize: integer;
begin
  FLock.Acquire;
  try
    // Calculate minimum size needed for current items
    MinRequired := Trunc(FCount / LOAD_FACTOR) + 1;
    
    // Ensure new size is adequate
    if NewSize < MinRequired then
      raise EArgumentOutOfRangeException.CreateFmt(
        'New size (%d) too small for current item count. Minimum required: %d',
        [NewSize, MinRequired]);
    
    // Adjust to next power of 2 and ensure minimum
    AdjustedSize := RoundedCollectionCapacity(NewSize);
    // Perform the resize
    Resize(AdjustedSize);
  finally
    FLock.Release;
  end;
end;


function TThreadSafeDictionary.FloatValue(const Key: TKey): Extended;
begin
  case FKeyKind of
    kkSingle: Result := PSingle(@Key)^;
    kkDouble: Result := PDouble(@Key)^;
  else
    Result := PExtended(@Key)^;
  end;
end;

function TThreadSafeDictionary.GetHashValue(const Key: TKey): cardinal;
var
  Value: Extended;
begin
  // Use custom hash function if provided
  if Assigned(FHashFunc) then
    Result := FHashFunc(Key)
  else
  begin
    // FKeyKind is set once in the constructor, avoiding repeated TypeInfo pointer
    // comparisons on every hash call.
    case FKeyKind of
      kkString:  Result := XXHash32(string((@Key)^));
      kkInteger: Result := MultiplicativeHash(cardinal(integer((@Key)^)));
      kkSingle, kkDouble, kkExtended:
        begin
          // FPC 3.2.2's RTL float hash calls Frexp, which cannot reduce
          // infinity. Keep the original precision for finite nonzero keys.
          Value := FloatValue(Key);
          if IsNan(Value) then
            Result := $7FC00000
          else if Value = 0 then
            Result := 0
          else
            Result := DefaultHash(Key, SizeOf(TKey));
        end;
    else
      // Hash managed keys by their contents using the same type information
      // as CompareKeys, rather than hashing a pointer or an untyped buffer.
      Result := FDefaultKeyComparer.GetHashCode(Key);
    end;
  end;

  Result := Result and $7FFFFFFF; // Ensure positive
end;


function TThreadSafeDictionary.GetBucketIndex(Hash: cardinal): integer;
begin
  Result := Hash and (Length(FBuckets) - 1);
end;


procedure TThreadSafeDictionary.CheckLoadFactor;
begin
  if (FCount / Length(FBuckets)) > LOAD_FACTOR then
    Resize(RoundedCollectionCapacity(Int64(Length(FBuckets)) * 2));
end;


procedure TThreadSafeDictionary.Resize(NewSize: integer);
var
  OldBuckets: array of PEntry;
  Entry, Next: PEntry;
  I, NewBucketIdx: integer;
begin
  // Store old buckets and create new array
  OldBuckets := FBuckets;
  SetLength(FBuckets, NewSize);

  // Initialize new buckets to nil
  for I := 0 to High(FBuckets) do
    FBuckets[I] := nil;

  // Rehash all existing entries
  for I := 0 to High(OldBuckets) do
  begin
    Entry := OldBuckets[I];
    while Entry <> nil do
    begin
      Next := Entry^.Next;  // Save next pointer before modifying entry

      // Calculate new bucket index using cached hash
      NewBucketIdx := Entry^.Hash and (NewSize - 1);

      // Insert at beginning of new bucket (prepend)
      Entry^.Next := FBuckets[NewBucketIdx];
      FBuckets[NewBucketIdx] := Entry;

      Entry := Next;  // Move to next entry in original chain
    end;
  end;
end;


function TThreadSafeDictionary.FindEntry(const Key: TKey; Hash: cardinal;
  BucketIdx: integer): PEntry;
var
  Entry: PEntry;
begin
  Entry := FBuckets[BucketIdx];
  while Entry <> nil do
  begin
    if (Entry^.Hash = Hash) and CompareKeys(Entry^.Key, Key) then
      Exit(Entry);
    Entry := Entry^.Next;
  end;
  Result := nil;
end;


function TThreadSafeDictionary.TryAdd(const Key: TKey; const Value: TValue): Boolean;
{$IFDEF TSC_ADAPTIVE_DICTIONARY}
const
  BatchThreshold = 32;
var
  Hash: Cardinal;
  BucketIdx, FirstSlot, LastSlot, I: Integer;
begin
  FLock.Slots[0].Acquire;
  try
    Hash := GetHashValue(Key);
    BucketIdx := GetBucketIndex(Hash);
    if FLock.Active = 0 then
    begin
      Result := FindEntry(Key, Hash, BucketIdx) = nil;
      if Result then InternalInsertNew(Key, Value, Hash, BucketIdx);
      Exit;
    end;

    // Slot zero owns allocation and this counter. A slot-zero read or
    // update resets the run. Growth and mode changes need every slot.
    Inc(FLock.InsertRun);
    if (FLock.InsertRun >= BatchThreshold) or
       (Int64(FCount) + 1 > Length(FBuckets) * LOAD_FACTOR) then
    begin
      FirstSlot := 1;
      LastSlot := FLock.LastSlot;
    end
    else
    begin
      LastSlot := BucketIdx and FLock.LastSlot;
      if LastSlot = 0 then FirstSlot := 1 else FirstSlot := LastSlot;
    end;
    for I := FirstSlot to LastSlot do FLock.Slots[I].Acquire;
    try
      if FLock.InsertRun >= BatchThreshold then
        InterlockedExchange(FLock.Active, 0);
      Result := FindEntry(Key, Hash, BucketIdx) = nil;
      if Result then InternalInsertNew(Key, Value, Hash, BucketIdx);
    finally
      for I := LastSlot downto FirstSlot do FLock.Slots[I].Release;
    end;
  finally
    FLock.Slots[0].Release;
  end;
end;

{$ELSE}
var
  Hash: Cardinal;
  BucketIdx: Integer;
begin
  FLock.Acquire;
  try
    Hash := GetHashValue(Key);
    BucketIdx := GetBucketIndex(Hash);
    Result := FindEntry(Key, Hash, BucketIdx) = nil;
    if Result then InternalInsertNew(Key, Value, Hash, BucketIdx);
  finally
    FLock.Release;
  end;
end;
{$ENDIF}

// Caller holds the dictionary lock. Striped inserts require slot zero plus
// the bucket slot, and every slot before growing a striped table.
// Accepting the precomputed hash/bucket avoids repeating both the hash and
// bucket-chain lookup in AddOrSetValue, TryAdd, and AddRange.
procedure TThreadSafeDictionary.InternalInsertNew(const Key: TKey;
  const Value: TValue; Hash: Cardinal; BucketIdx: Integer);
var
  NewEntry: PEntry;
begin
  NewEntry := FAllocator.Alloc;
  NewEntry^.Key := Key;
  NewEntry^.Value := Value;
  NewEntry^.Hash := Hash;
  NewEntry^.Next := FBuckets[BucketIdx];
  FBuckets[BucketIdx] := NewEntry;
  Inc(FCount);
  CheckLoadFactor;
end;

procedure TThreadSafeDictionary.Add(const Key: TKey; const Value: TValue);
begin
  if not TryAdd(Key, Value) then
    raise EArgumentException.Create(ERR_DUPLICATE_KEY);
end;

function TThreadSafeDictionary.GetOrAdd(const Key: TKey;
  const AddValue: TValue): TValue;
var
  Hash: Cardinal;
  BucketIdx: Integer;
  Entry: PEntry;
begin
  FLock.Acquire;
  try
    Hash := GetHashValue(Key);
    BucketIdx := GetBucketIndex(Hash);
    Entry := FindEntry(Key, Hash, BucketIdx);
    if Entry <> nil then
      Exit(Entry^.Value);
    Result := AddValue;
    InternalInsertNew(Key, Result, Hash, BucketIdx);
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDictionary.TryUpdate(const Key: TKey;
  const NewValue, ExpectedValue: TValue): Boolean;
var
  Hash: Cardinal;
  Entry: PEntry;
begin
  FLock.Acquire;
  try
    Hash := GetHashValue(Key);
    Entry := FindEntry(Key, Hash, GetBucketIndex(Hash));
    Result := (Entry <> nil) and FValueComparer.Equals(Entry^.Value, ExpectedValue);
    if Result then
      Entry^.Value := NewValue;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDictionary.AddOrUpdate(const Key: TKey;
  const AddValue: TValue; Update: specialize TDictionaryUpdater<TValue>): TValue;
var
  Current, Next: TValue;
begin
  if not Assigned(Update) then
    raise EArgumentException.Create('AddOrUpdate requires an update function');
  // No bucket pointer or internal lock survives a call to user code.
  repeat
    if TryGetValue(Key, Current) then
    begin
      // Non-reflexive values cannot satisfy the compare-and-swap condition.
      if not FValueComparer.Equals(Current, Current) then
        raise EArgumentException.Create('AddOrUpdate requires reflexive value equality');
      Next := Update(Current);
      if TryUpdate(Key, Next, Current) then Exit(Next);
    end
    else if TryAdd(Key, AddValue) then
      Exit(AddValue);
  until False;
end;

function TThreadSafeDictionary.Remove(const Key: TKey): boolean;
begin
  Result := RemoveEntry(Key, nil);
end;

function TThreadSafeDictionary.TryBatch(const Keys: array of TKey;
  var Values: specialize TValueArray<TValue>; Claim: Boolean): Boolean;
var
  Pending: TBatchValues;
begin
  Pending := nil;
  Result := True;
  if Length(Keys) > 0 then
  begin
    FLock.Acquire;
    try
      if Claim and (Length(Keys) > FCount) then Result := False
      else Result := BatchLocked(Keys, Pending, Claim, [], 0);
    finally
      FLock.Release;
    end;
  end;
  // Publish after the last key read, even if Keys and Values share storage.
  Values := Pending;
end;

function TThreadSafeDictionary.TryGetValues(const Keys: array of TKey;
  var Values: specialize TValueArray<TValue>): Boolean;
begin
  Result := TryBatch(Keys, Values, False);
end;

function TThreadSafeDictionary.TryRemoveBatch(const Keys: array of TKey;
  var Values: specialize TValueArray<TValue>): Boolean;
begin
  Result := TryBatch(Keys, Values, True);
end;

function TThreadSafeDictionary.RemoveRange(const Keys: array of TKey): Integer;
var
  I: SizeInt;
begin
  Result := 0;
  if Length(Keys) = 0 then Exit;
  FLock.Acquire;
  try
    for I := 0 to High(Keys) do
    begin
      if RemoveHashed(Keys[I], GetHashValue(Keys[I]), nil) then Inc(Result);
    end;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDictionary.TryRemove(Key: TKey; out Value: TValue): Boolean;
begin
  Value := Default(TValue);
  Result := RemoveEntry(Key, @Value);
end;

// Caller owns every relevant lock. Validation has already identified this
// exact entry. Re-find the link because a predecessor may have been removed.
procedure TThreadSafeDictionary.UnlinkKnown(Entry: PEntry);
var
  Link: ^PEntry;
begin
  Link := @FBuckets[GetBucketIndex(Entry^.Hash)];
  while Link^ <> Entry do Link := @Link^^.Next;
  Link^ := Entry^.Next;
  FAllocator.RecycleEntry(Entry);
  Dec(FCount);
end;

// The original table passes no partitions. Striped callers pass all tables
// with the same immutable key policy and routing shift as single-key calls.
function TThreadSafeDictionary.BatchLocked(const Keys: array of TKey;
  var Pending: specialize TValueArray<TValue>; Claim: Boolean;
  const Tables: array of TThreadSafeDictionary; Shift: Integer): Boolean;
var
  Matched, Seen: array of PEntry;
  Table: TThreadSafeDictionary;
  Entry: PEntry;
  Hash: Cardinal;
  I, Slot, Mask: SizeInt;
begin
  Table := Self;
  SetLength(Matched, Length(Keys));
  if Claim then
  begin
    SetLength(Seen, BucketsForEntries(Length(Keys)));
    Mask := High(Seen);
  end;
  for I := 0 to High(Keys) do
  begin
    Hash := GetHashValue(Keys[I]);
    if Length(Tables) <> 0 then Table := Tables[Hash shr Shift];
    Entry := Table.FindEntry(Keys[I], Hash, Table.GetBucketIndex(Hash));
    if Entry = nil then Exit(False);
    if Claim then
    begin
      // Compare stored identities, so equivalent keys resolve to a duplicate
      // without calling a user comparer a second time.
      Slot := Hash and Mask;
      while Seen[Slot] <> nil do
      begin
        if Seen[Slot] = Entry then Exit(False);
        Slot := (Slot + 1) and Mask;
      end;
      Seen[Slot] := Entry;
    end;
    Matched[I] := Entry;
  end;

  // Nothing has been detached. A failed allocation or managed copy leaves
  // the table intact and the caller's previous result untouched.
  SetLength(Pending, Length(Keys));
  for I := 0 to High(Keys) do Pending[I] := Matched[I]^.Value;
  if Claim then
    for I := 0 to High(Keys) do
    begin
      Entry := Matched[I];
      if Length(Tables) <> 0 then Table := Tables[Entry^.Hash shr Shift];
      Table.UnlinkKnown(Entry);
    end;
  Result := True;
end;

function TThreadSafeDictionary.RemoveEntry(const Key: TKey;
  Destination: PStoredValue): Boolean;
begin
  FLock.Acquire;
  try
    Result := RemoveHashed(Key, GetHashValue(Key), Destination);
  finally
    FLock.Release;
  end;
end;

// Caller holds the table lock. Reuse the routing hash for striped removal.
function TThreadSafeDictionary.RemoveHashed(const Key: TKey; Hash: Cardinal;
  Destination: PStoredValue): Boolean;
var
  BucketIdx: Integer;
  Entry, Prev: PEntry;
begin
  Result := False;
  BucketIdx := GetBucketIndex(Hash);

  Entry := FBuckets[BucketIdx];
  Prev := nil;

  while Entry <> nil do
  begin
    if (Entry^.Hash = Hash) and CompareKeys(Entry^.Key, Key) then
    begin
      if Destination <> nil then Destination^ := Entry^.Value;
      if Prev = nil then
        FBuckets[BucketIdx] := Entry^.Next
      else
        Prev^.Next := Entry^.Next;

      FAllocator.RecycleEntry(Entry);
      Dec(FCount);
      Result := True;
      Exit;
    end;
    Prev := Entry;
    Entry := Entry^.Next;
  end;
end;

// The caller already owns the table lock. Keep the last value for duplicate keys.
procedure TThreadSafeDictionary.AddOrSetHashed(const Key: TKey; const Value: TValue; Hash: Cardinal);
var
  Index: Integer;
  Entry: PEntry;
begin
  Index := GetBucketIndex(Hash);
  Entry := FindEntry(Key, Hash, Index);
  if Entry <> nil then Entry^.Value := Value
  else InternalInsertNew(Key, Value, Hash, Index);
end;

procedure TThreadSafeDictionary.AddOrSetValue(const Key: TKey; const Value: TValue);
var
  {$IFDEF TSC_ADAPTIVE_DICTIONARY}
  Slot: TCriticalSection;
  Entry: PEntry;
  {$ENDIF}
  Hash: Cardinal;
begin
  {$IFDEF TSC_ADAPTIVE_DICTIONARY}
  if FStriped then
  begin
    Hash := GetHashValue(Key);
    Slot := FLock.AcquireBucket(Hash);
    try
      Entry := FindEntry(Key, Hash, GetBucketIndex(Hash));
      if Entry <> nil then
      begin
        Entry^.Value := Value;
        Exit;
      end;
    finally
      Slot.Release;
    end;
    // Recheck absence after releasing the slot to preserve lock order.
  end;
  {$ENDIF}
  FLock.Acquire;
  try
    Hash := GetHashValue(Key);
    AddOrSetHashed(Key, Value, Hash);
  finally
    FLock.Release;
  end;
end;


function TThreadSafeDictionary.First(out Key: TKey; out Value: TValue): boolean;
var
  I: integer;
begin
  Result := False;
  FLock.Acquire;
  try
    for I := 0 to Length(FBuckets) - 1 do
      if FBuckets[I] <> nil then
      begin
        Key := FBuckets[I]^.Key;
        Value := FBuckets[I]^.Value;
        Result := True;
        Exit;
      end;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDictionary.Last(out Key: TKey; out Value: TValue): boolean;
var
  I: integer;
begin
  Result := False;
  FLock.Acquire;
  try
    for I := Length(FBuckets) - 1 downto 0 do
      if FBuckets[I] <> nil then
      begin
        Key := FBuckets[I]^.Key;
        Value := FBuckets[I]^.Value;
        Result := True;
        Exit;
      end;
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeDictionary.ReserveBucketsLocked(Size: Integer);
begin
  if Size > Length(FBuckets) then Resize(Size);
end;

procedure TThreadSafeDictionary.EnsureCapacity(Minimum: Integer);
var
  Size: Integer;
begin
  Size := BucketsForEntries(Minimum);
  FLock.Acquire;
  try
    ReserveBucketsLocked(Size);
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeDictionary.CompactLocked;
{$I ThreadSafeCollections.Compact.inc}

procedure TThreadSafeDictionary.Compact;
begin
  FLock.Acquire;
  try
    CompactLocked;
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeDictionary.Clear;
var
  I: integer;
  Entry, Next: PEntry;
begin
  FLock.Acquire;
  try
    for I := 0 to Length(FBuckets) - 1 do
    begin
      Entry := FBuckets[I];
      while Entry <> nil do
      begin
        Next := Entry^.Next;
        FAllocator.RecycleEntry(Entry);
        Entry := Next;
      end;
      FBuckets[I] := nil;
    end;
    FCount := 0;
    FAllocator.ReleaseAll;  // bulk-free all backing blocks
  finally
    FLock.Release;
  end;
end;


function TThreadSafeDictionary.GetCount: Integer;
begin
  FLock.Acquire;
  try
    Result := FCount;
  finally
    FLock.Release;
  end;
end;


function TThreadSafeDictionary.TryGetValue(const Key: TKey; out Value: TValue): boolean;
var
  {$IFDEF TSC_ADAPTIVE_DICTIONARY}
  Slot: TCriticalSection;
  {$ENDIF}
  Hash: cardinal;
  BucketIdx: integer;
  Entry: PEntry;
begin
  {$IFDEF TSC_ADAPTIVE_DICTIONARY}
  if FStriped then
  begin
    Hash := GetHashValue(Key);
    Slot := FLock.AcquireBucket(Hash);
  end
  else
  begin
    Slot := FLock.Slots[0];
    Slot.Acquire;
  end;
  try
    if not FStriped then Hash := GetHashValue(Key);
  {$ELSE}
  FLock.Acquire;
  try
    Hash := GetHashValue(Key);
  {$ENDIF}
    BucketIdx := GetBucketIndex(Hash);
    Entry := FindEntry(Key, Hash, BucketIdx);

    if Entry <> nil then
    begin
      Value := Entry^.Value;
      Result := True;
    end
    else
      Result := False;
  finally
    {$IFDEF TSC_ADAPTIVE_DICTIONARY}
    Slot.Release;
    {$ELSE}
    FLock.Release;
    {$ENDIF}
  end;
end;

{ TThreadSafeDictionary.TEnumerator }

constructor TThreadSafeDictionary.TEnumerator.Create(ADictionary: TThreadSafeDictionary);
begin
  inherited Create;
  FSnapshotIndex := -1;
  // ToArray releases the lock before the first call to MoveNext.
  FSnapshot := ADictionary.ToArray;
end;

destructor TThreadSafeDictionary.TEnumerator.Destroy;
begin
  inherited;
end;

function TThreadSafeDictionary.TEnumerator.GetCurrent: specialize TPair<TKey, TValue>;
begin
  if (FSnapshotIndex < 0) or (FSnapshotIndex >= Length(FSnapshot)) then
    raise EInvalidOperation.Create(ERR_INVALID_ENUMERATOR_POSITION);
  Result := FSnapshot[FSnapshotIndex];
end;

function TThreadSafeDictionary.TEnumerator.MoveNext: Boolean;
begin
  Inc(FSnapshotIndex);
  Result := FSnapshotIndex < Length(FSnapshot);
end;

function TThreadSafeDictionary.GetEnumerator: TEnumerator;
begin
  Result := TEnumerator.Create(Self);
end;

function TThreadSafeDictionary.Lock: ILockToken;
begin
  {$IFDEF TSC_ADAPTIVE_DICTIONARY}
  Result := TDictionaryToken.Create(FLock);
  {$ELSE}
  Result := TLockToken.Create(FLock);
  {$ENDIF}
end;

{ Helper function to compare keys safely }
function TThreadSafeDictionary.CompareKeys(const Left, Right: TKey): Boolean;
var
  A, B: Extended;
begin
  if Assigned(FEqualityComparer) then
    Result := FEqualityComparer(Left, Right)
  {$IFDEF TSC_ADAPTIVE_DICTIONARY}
  else if FKeyKind = kkInteger then
    Result := PInteger(@Left)^ = PInteger(@Right)^
  {$ENDIF}
  else if FKeyKind in [kkSingle, kkDouble, kkExtended] then
  begin
    A := FloatValue(Left);
    B := FloatValue(Right);
    if IsNan(A) then
      Exit(IsNan(B));
    if IsNan(B) then
      Exit(False);
    Result := A = B;
  end
  else
    Result := FDefaultKeyComparer.Equals(Left, Right);
end;

function TThreadSafeDictionary.GetItem(const Key: TKey): TValue;
var
  Hash: Cardinal;
  BucketIdx: Integer;
  Entry: PEntry;
begin
  FLock.Acquire;
  try
    Hash := GetHashValue(Key);
    BucketIdx := GetBucketIndex(Hash);
    Entry := FindEntry(Key, Hash, BucketIdx);
    if Entry = nil then
      raise EKeyNotFoundException.Create(ERR_KEY_NOT_FOUND);
    Result := Entry^.Value;
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeDictionary.SetItem(const Key: TKey; const Value: TValue);
begin
  AddOrSetValue(Key, Value);
end;

function TThreadSafeDictionary.ContainsKey(const Key: TKey): Boolean;
var
  Hash: Cardinal;
  BucketIdx: Integer;
begin
  FLock.Acquire;
  try
    Hash := GetHashValue(Key);
    BucketIdx := GetBucketIndex(Hash);
    Result := FindEntry(Key, Hash, BucketIdx) <> nil;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDictionary.GetKeys: specialize TKeyArray<TKey>;
var
  I: Integer;
  Entry: PEntry;
  Index: Integer;
begin
  FLock.Acquire;
  try
    Result := nil;
    SetLength(Result, FCount);
    Index := 0;
    for I := 0 to Length(FBuckets) - 1 do
    begin
      Entry := FBuckets[I];
      while Entry <> nil do
      begin
        Result[Index] := Entry^.Key;
        Inc(Index);
        Entry := Entry^.Next;
      end;
    end;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDictionary.GetValues: specialize TValueArray<TValue>;
var
  I: Integer;
  Entry: PEntry;
  Index: Integer;
begin
  FLock.Acquire;
  try
    Result := nil;
    SetLength(Result, FCount);
    Index := 0;
    for I := 0 to Length(FBuckets) - 1 do
    begin
      Entry := FBuckets[I];
      while Entry <> nil do
      begin
        Result[Index] := Entry^.Value;
        Inc(Index);
        Entry := Entry^.Next;
      end;
    end;
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeDictionary.TrimExcess;
var
  NewSize: Integer;
begin
  FLock.Acquire;
  try
    NewSize := RoundedCollectionCapacity(Trunc(FCount / LOAD_FACTOR) + 1);
    if NewSize < Length(FBuckets) then
      Resize(NewSize);
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeDictionary.AddRange(const ADictionary: specialize IThreadSafeDictionary<TKey, TValue>);
begin
  if ADictionary = nil then
    Exit;

  // Finish reading the source before locking the destination.
  AddRange(ADictionary.ToArray);
end;

procedure TThreadSafeDictionary.AddRange(const AArray: specialize TPairArray<TKey, TValue>);
var
  I: Integer;
begin
  if Length(AArray) = 0 then Exit;
  FLock.Acquire;
  try
    if Int64(FCount) + Length(AArray) > Length(FBuckets) * LOAD_FACTOR then
      ReserveBucketsLocked(BucketsForEntries(Int64(FCount) + Length(AArray)));
    for I := 0 to High(AArray) do
      AddOrSetHashed(AArray[I].Key, AArray[I].Value, GetHashValue(AArray[I].Key));
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDictionary.ToArray: specialize TPairArray<TKey, TValue>;
var
  I: Integer;
  Entry: PEntry;
  Index: Integer;
begin
  FLock.Acquire;
  try
    Result := nil;
    SetLength(Result, FCount);
    Index := 0;
    for I := 0 to Length(FBuckets) - 1 do
    begin
      Entry := FBuckets[I];
      while Entry <> nil do
      begin
        Result[Index].Key := Entry^.Key;
        Result[Index].Value := Entry^.Value;
        Inc(Index);
        Entry := Entry^.Next;
      end;
    end;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDictionary.FindValue(const Value: TValue): Boolean;
var
  I: Integer;
  Entry: PEntry;
begin
  Result := False;
  for I := 0 to Length(FBuckets) - 1 do
  begin
    Entry := FBuckets[I];
    while Entry <> nil do
    begin
      if FValueComparer.Equals(Entry^.Value, Value) then
        Exit(True);
      Entry := Entry^.Next;
    end;
  end;
end;

function TThreadSafeDictionary.ContainsValue(const Value: TValue): Boolean;
begin
  FLock.Acquire;
  try
    Result := FindValue(Value);
  finally
    FLock.Release;
  end;
end;

{ TStripedDictionary }

constructor TStripedDictionary.TPartition.CreatePartition(Capacity: Integer;
  const HashFunc: specialize THashFunction<TKey>;
  const Equal: specialize TEqualityComparison<TKey>);
begin
  // Use the same table initialization as the public constructors, but
  // always allocate a single lock per partition, even in adaptive builds.
  InitializeStorage(Capacity, HashFunc, Equal, False);
end;

constructor TStripedDictionary.Create(InitialCapacity: Integer; AStripeCount: Integer);
begin
  Create(nil, nil, InitialCapacity, AStripeCount);
end;

constructor TStripedDictionary.Create(const AHashFunc: specialize THashFunction<TKey>;
  const AEqualityComparer: specialize TEqualityComparison<TKey>;
  InitialCapacity: Integer; AStripeCount: Integer);
var
  I, Capacity: Integer;
begin
  inherited Create;
  case AStripeCount of
    4: FShift := 29;
    8: FShift := 28;
    16: FShift := 27;
    32: FShift := 26;
    64: FShift := 25;
    else raise EArgumentOutOfRangeException.Create('Stripe count must be 4, 8, 16, 32 or 64');
  end;
  Capacity := RoundedCollectionCapacity(InitialCapacity) div AStripeCount;
  SetLength(FParts, AStripeCount);
  for I := 0 to High(FParts) do
    FParts[I] := TPartition.CreatePartition(Capacity, AHashFunc, AEqualityComparer);
end;

destructor TStripedDictionary.Destroy;
var
  I: Integer;
begin
  for I := High(FParts) downto 0 do FParts[I].Free;
  inherited Destroy;
end;

function TStripedDictionary.GetStripeCount: Integer;
begin
  Result := Length(FParts);
end;

function TStripedDictionary.Route(const Key: TKey; out Hash: Cardinal): TPart;
begin
  // Only immutable key policy is read here. Callbacks may run concurrently.
  Hash := FParts[0].GetHashValue(Key);
  Result := FParts[Hash shr FShift];
end;

function TStripedDictionary.Put(const Key: TKey; const Value: TValue; Replace: Boolean): Boolean;
var
  P: TPart;
  Hash: Cardinal;
  Index: Integer;
  Entry: TPart.PEntry;
begin
  P := Route(Key, Hash);
  P.FLock.Acquire;
  try
    Index := P.GetBucketIndex(Hash);
    Entry := P.FindEntry(Key, Hash, Index);
    Result := Entry = nil;
    if Result then P.InternalInsertNew(Key, Value, Hash, Index)
    else if Replace then Entry^.Value := Value;
  finally
    P.FLock.Release;
  end;
end;

function TStripedDictionary.TryAdd(const Key: TKey; const Value: TValue): Boolean;
begin
  Result := Put(Key, Value, False);
end;

procedure TStripedDictionary.Add(const Key: TKey; const Value: TValue);
begin
  if not TryAdd(Key, Value) then
    raise EArgumentException.Create(ERR_DUPLICATE_KEY);
end;

procedure TStripedDictionary.AddOrSetValue(const Key: TKey; const Value: TValue);
begin
  Put(Key, Value, True);
end;

procedure TStripedDictionary.SetItem(const Key: TKey; const Value: TValue);
begin
  AddOrSetValue(Key, Value);
end;

function TStripedDictionary.TryGetValue(const Key: TKey; out Value: TValue): Boolean;
var
  P: TPart;
  Hash: Cardinal;
  Entry: TPart.PEntry;
begin
  P := Route(Key, Hash);
  P.FLock.Acquire;
  try
    Entry := P.FindEntry(Key, Hash, P.GetBucketIndex(Hash));
    Result := Entry <> nil;
    if Result then Value := Entry^.Value;
  finally
    P.FLock.Release;
  end;
end;

function TStripedDictionary.ContainsKey(const Key: TKey): Boolean;
var
  P: TPart;
  Hash: Cardinal;
begin
  P := Route(Key, Hash);
  P.FLock.Acquire;
  try
    Result := P.FindEntry(Key, Hash, P.GetBucketIndex(Hash)) <> nil;
  finally
    P.FLock.Release;
  end;
end;

function TStripedDictionary.GetItem(const Key: TKey): TValue;
begin
  if not TryGetValue(Key, Result) then
    raise EKeyNotFoundException.Create(ERR_KEY_NOT_FOUND);
end;

function TStripedDictionary.Erase(const Key: TKey; Destination: TPart.PStoredValue): Boolean;
var
  P: TPart;
  Hash: Cardinal;
begin
  P := Route(Key, Hash);
  P.FLock.Acquire;
  try
    Result := P.RemoveHashed(Key, Hash, Destination);
  finally
    P.FLock.Release;
  end;
end;

function TStripedDictionary.Remove(const Key: TKey): Boolean;
begin
  Result := Erase(Key, nil);
end;

function TStripedDictionary.TryBatch(const Keys: array of TKey;
  var Values: specialize TValueArray<TValue>; Claim: Boolean): Boolean;
var
  Pending: TBatchValues;
begin
  Pending := nil;
  Result := True;
  if Length(Keys) > 0 then
  begin
    AcquireAll;
    try
      if Claim and (Length(Keys) > LockedCount) then Result := False
      else Result := FParts[0].BatchLocked(Keys, Pending, Claim, FParts, FShift);
    finally
      ReleaseAll;
    end;
  end;
  // Publish after the last key read, even if Keys and Values share storage.
  Values := Pending;
end;

function TStripedDictionary.TryGetValues(const Keys: array of TKey;
  var Values: specialize TValueArray<TValue>): Boolean;
begin
  Result := TryBatch(Keys, Values, False);
end;

function TStripedDictionary.TryRemoveBatch(const Keys: array of TKey;
  var Values: specialize TValueArray<TValue>): Boolean;
begin
  Result := TryBatch(Keys, Values, True);
end;

function TStripedDictionary.RemoveRange(const Keys: array of TKey): Integer;
var
  I: SizeInt;
  P: TPart;
  Hash: Cardinal;
begin
  Result := 0;
  if Length(Keys) = 0 then Exit;
  AcquireAll;
  try
    for I := 0 to High(Keys) do
    begin
      P := Route(Keys[I], Hash);
      if P.RemoveHashed(Keys[I], Hash, nil) then Inc(Result);
    end;
  finally
    ReleaseAll;
  end;
end;

function TStripedDictionary.TryRemove(Key: TKey; out Value: TValue): Boolean;
begin
  Value := Default(TValue);
  Result := Erase(Key, @Value);
end;

function TStripedDictionary.GetOrAdd(const Key: TKey; const AddValue: TValue): TValue;
var
  P: TPart;
  Hash: Cardinal;
  Index: Integer;
  Entry: TPart.PEntry;
begin
  P := Route(Key, Hash);
  P.FLock.Acquire;
  try
    Index := P.GetBucketIndex(Hash);
    Entry := P.FindEntry(Key, Hash, Index);
    if Entry <> nil then Exit(Entry^.Value);
    Result := AddValue;
    P.InternalInsertNew(Key, Result, Hash, Index);
  finally
    P.FLock.Release;
  end;
end;

function TStripedDictionary.TryUpdate(const Key: TKey; const NewValue, ExpectedValue: TValue): Boolean;
var
  P: TPart;
  Hash: Cardinal;
  Entry: TPart.PEntry;
begin
  P := Route(Key, Hash);
  P.FLock.Acquire;
  try
    Entry := P.FindEntry(Key, Hash, P.GetBucketIndex(Hash));
    Result := (Entry <> nil) and P.FValueComparer.Equals(Entry^.Value, ExpectedValue);
    if Result then Entry^.Value := NewValue;
  finally
    P.FLock.Release;
  end;
end;

function TStripedDictionary.AddOrUpdate(const Key: TKey; const AddValue: TValue;
  Update: specialize TDictionaryUpdater<TValue>): TValue;
var
  Current, Next: TValue;
begin
  if not Assigned(Update) then
    raise EArgumentException.Create('AddOrUpdate requires an update function');
  // Each attempt reads and commits separately. No lock or entry survives
  // the call to Update, which may reenter the dictionary and be retried.
  repeat
    if TryGetValue(Key, Current) then
    begin
      if not FParts[0].FValueComparer.Equals(Current, Current) then
        raise EArgumentException.Create('AddOrUpdate requires reflexive value equality');
      Next := Update(Current);
      if TryUpdate(Key, Next, Current) then Exit(Next);
    end
    else if TryAdd(Key, AddValue) then Exit(AddValue);
  until False;
end;

procedure TStripedDictionary.AcquireAll;
var
  I: Integer;
begin
  I := 0;
  try
    while I < Length(FParts) do
    begin
      FParts[I].FLock.Acquire;
      Inc(I);
    end;
  except
    ReleasePrefix(I);
    raise;
  end;
end;

procedure TStripedDictionary.ReleasePrefix(Held: Integer);
begin
  while Held > 0 do
  begin
    Dec(Held);
    FParts[Held].FLock.Release;
  end;
end;

procedure TStripedDictionary.ReleaseAll;
begin
  ReleasePrefix(Length(FParts));
end;

constructor TStripedDictionary.TAllLocks.Create(Owner: TStripedDictionary);
begin
  inherited Create;
  Owner.AcquireAll;
  FOwner := Owner;
end;

procedure TStripedDictionary.TAllLocks.Release;
begin
  if FOwner = nil then Exit;
  FOwner.ReleaseAll;
  FOwner := nil;
end;

destructor TStripedDictionary.TAllLocks.Destroy;
begin
  Release;
  inherited Destroy;
end;

function TStripedDictionary.Lock: ILockToken;
begin
  Result := TAllLocks.Create(Self);
end;

function TStripedDictionary.LockedCount: Integer;
var
  I: Integer;
  Total: Int64;
begin
  Total := 0;
  for I := 0 to High(FParts) do Inc(Total, FParts[I].FCount);
  if Total > High(Integer) then
    raise ERangeError.Create('Dictionary count exceeds Integer range');
  Result := Total;
end;

function TStripedDictionary.GetCount: Integer;
begin
  AcquireAll;
  try
    Result := LockedCount;
  finally
    ReleaseAll;
  end;
end;

function TStripedDictionary.HasAtLeast(Minimum: Integer): Boolean;
var
  Held: Integer;
begin
  if Minimum <= 0 then Exit(True);
  Held := 0;
  try
    // Keep the prefix locked so a moving item cannot be counted twice.
    // Subtract from the threshold to avoid overflowing a total count.
    while Held < Length(FParts) do
    begin
      FParts[Held].FLock.Acquire;
      Inc(Held);
      Dec(Minimum, FParts[Held - 1].FCount);
      if Minimum <= 0 then Exit(True);
    end;
    Result := False;
  finally
    ReleasePrefix(Held);
  end;
end;

function TStripedDictionary.IsEmpty: Boolean;
begin
  Result := not HasAtLeast(1);
end;

procedure TStripedDictionary.EnsureCapacity(Minimum: Integer);
var
  I, Size: Integer;
begin
  // Both counts are powers of two. Each partition already has at least four
  // buckets. A hot partition may still grow if keys are unevenly distributed.
  Size := BucketsForEntries(Minimum) div Length(FParts);
  AcquireAll;
  try
    for I := 0 to High(FParts) do FParts[I].ReserveBucketsLocked(Size);
  finally
    ReleaseAll;
  end;
end;

procedure TStripedDictionary.Compact;
var
  I: Integer;
begin
  AcquireAll;
  try
    // Rebuild one partition at a time to limit temporary storage.
    for I := 0 to High(FParts) do FParts[I].Compact;
  finally
    ReleaseAll;
  end;
end;

procedure TStripedDictionary.Clear;
var
  I: Integer;
begin
  AcquireAll;
  try
    for I := 0 to High(FParts) do FParts[I].Clear;
  finally
    ReleaseAll;
  end;
end;

procedure TStripedDictionary.TrimExcess;
var
  I: Integer;
begin
  AcquireAll;
  try
    for I := 0 to High(FParts) do FParts[I].TrimExcess;
  finally
    ReleaseAll;
  end;
end;

function TStripedDictionary.ContainsValue(const Value: TValue): Boolean;
var
  I: Integer;
begin
  AcquireAll;
  try
    for I := 0 to High(FParts) do
      if FParts[I].FindValue(Value) then Exit(True);
    Result := False;
  finally
    ReleaseAll;
  end;
end;

procedure TStripedDictionary.AddRange(const ADictionary: specialize IThreadSafeDictionary<TKey, TValue>);
begin
  if ADictionary <> nil then AddRange(ADictionary.ToArray);
end;

procedure TStripedDictionary.AddRange(const AArray: specialize TPairArray<TKey, TValue>);
var
  I: Integer;
  Hash: Cardinal;
  P: TPart;
begin
  if Length(AArray) = 0 then Exit;
  AcquireAll;
  try
    // Keep callback and duplicate order. All partition locks are held already.
    for I := 0 to High(AArray) do
    begin
      P := Route(AArray[I].Key, Hash);
      P.AddOrSetHashed(AArray[I].Key, AArray[I].Value, Hash);
    end;
  finally
    ReleaseAll;
  end;
end;

function TStripedDictionary.ToArray: specialize TPairArray<TKey, TValue>;
var
  P: TPart;
  I, J: Integer;
  Entry: TPart.PEntry;
begin
  Result := nil;
  AcquireAll;
  try
    SetLength(Result, LockedCount);
    J := 0;
    for P in FParts do
      for I := 0 to High(P.FBuckets) do
      begin
        Entry := P.FBuckets[I];
        while Entry <> nil do
        begin
          Result[J].Key := Entry^.Key;
          Result[J].Value := Entry^.Value;
          Inc(J);
          Entry := Entry^.Next;
        end;
      end;
  finally
    ReleaseAll;
  end;
end;

function TStripedDictionary.GetKeys: specialize TKeyArray<TKey>;
var
  Pairs: TPairs;
  I: Integer;
begin
  Pairs := ToArray;
  Result := nil;
  SetLength(Result, Length(Pairs));
  for I := 0 to High(Pairs) do Result[I] := Pairs[I].Key;
end;

function TStripedDictionary.GetValues: specialize TValueArray<TValue>;
var
  Pairs: TPairs;
  I: Integer;
begin
  Pairs := ToArray;
  Result := nil;
  SetLength(Result, Length(Pairs));
  for I := 0 to High(Pairs) do Result[I] := Pairs[I].Value;
end;

constructor TStripedDictionary.TEnumerator.Create(Owner: TStripedDictionary);
begin
  inherited Create;
  FIndex := -1;
  FSnapshot := Owner.ToArray;
end;

function TStripedDictionary.TEnumerator.GetCurrent: specialize TPair<TKey, TValue>;
begin
  if (FIndex < 0) or (FIndex >= Length(FSnapshot)) then
    raise EInvalidOperation.Create(ERR_INVALID_ENUMERATOR_POSITION);
  Result := FSnapshot[FIndex];
end;

function TStripedDictionary.TEnumerator.MoveNext: Boolean;
begin
  Inc(FIndex);
  Result := FIndex < Length(FSnapshot);
end;

function TStripedDictionary.GetEnumerator: TEnumerator;
begin
  Result := TEnumerator.Create(Self);
end;

end.
