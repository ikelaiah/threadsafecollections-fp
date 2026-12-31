unit ThreadSafeCollections.HashSet;

{$mode objfpc}{$H+}{$J-}
{$modeswitch advancedrecords}

interface

uses
  Classes, SysUtils, SyncObjs, HashFunctions, TypInfo,
  ThreadSafeCollections.Interfaces, ThreadSafeCollections.ErrorMessages;

type
  // Legacy public comparer name retained for source compatibility.
  // Deprecated for new code: specialize THashSetEqualityComparer<T> is the
  // intended 1.0-facing name and both names denote the same underlying
  // function type, so the legacy name remains interchangeable wherever
  // THashSetEqualityComparer<T> is accepted.
  generic TEqualityComparer<T> = function(const A, B: T): Boolean;

  // The 1.0-facing public comparer type for TThreadSafeHashSet.
  // An unambiguous name is used deliberately: Generics.Defaults also exports a
  // TEqualityComparer<T>, and FPC's late generic specialization can otherwise
  // bind HashSet specializations to that class type in mixed-unit programs.
  generic THashSetEqualityComparer<T> = function(const A, B: T): Boolean;
  
  // Function type for generating hash codes for values of type T
  generic THashFunction<T> = function(const Value: T): Cardinal;

  { TThreadSafeHashSet<T>: A generic thread-safe hash set implementation
    - Uses separate chaining for collision resolution
    - Automatically resizes when load factor exceeds threshold
    - Thread-safe for all operations }
  {
    TThreadSafeHashSet<T>:
      A generic thread-safe hash set implementation.

      This class manages a collection of unique items of type T, ensuring thread safety
      for concurrent operations. It utilizes separate chaining for collision resolution
      and automatically resizes the underlying bucket array when the load factor exceeds
      a predefined threshold. This implementation is suitable for scenarios requiring
      high-performance set operations in multi-threaded environments.

      Features:
        - Separate chaining for resolving hash collisions.
        - Automatic resizing based on load factor to maintain performance.
        - Thread-safe operations for adding, removing, and searching items.

      NOTE: This implementation shares common hash table patterns with ThreadSafeCollections.Dictionary.
            Both use: bucket arrays, GetBucketIndex, Resize, CheckLoadFactor, and entry chaining.
            Future refactoring could extract a common base class to reduce duplication.
  }
  generic TThreadSafeHashSet<T> = class(TInterfacedObject, specialize IThreadSafeHashSet<T>)
  private
    type
      // PEntry is a pointer to a TEntry record, representing an individual entry in the hash set.
      PEntry = ^TEntry;
      
      { 
        TEntry: 
          Represents a single entry in the hash set.
          
          Each entry stores the value of type T, its precomputed hash code for performance,
          and a pointer to the next entry in the chain to handle hash collisions.
      }
      TEntry = record
        Value: T;        // The actual stored value in the hash set.
        Hash: Cardinal;  // Cached hash code of the value to optimize lookups.
        Next: PEntry;    // Pointer to the next entry in the chain (for handling collisions).
      end;

      { 
        TEnumerator: 
          Provides enumeration capabilities for iterating over the hash set's elements.
          
          This internal class allows users to traverse the hash set in a thread-safe manner,
          ensuring that the set's state remains consistent during iteration.
      }
      TEnumerator = class
      private
        FSet: TThreadSafeHashSet;    // Reference to the parent hash set being enumerated.
        FCurrentBucket: Integer;     // Index of the current bucket in the buckets array.
        FCurrentEntry: PEntry;       // Pointer to the current entry within the current bucket.
        FLockToken: ILockToken;      // Token managing the lock to ensure thread safety during enumeration.
      public
        constructor Create(ASet: TThreadSafeHashSet); // Initializes the enumerator with the target hash set.
        destructor Destroy; override;                  // Cleans up resources when the enumerator is destroyed.
        function GetCurrent: T;                        // Retrieves the current element in the enumeration.
        function MoveNext: Boolean;                    // Advances the enumerator to the next element.
        property Current: T read GetCurrent;            // Read-only property to access the current element.
      end;

      {
        Local array type for internal use only
        Using specialize TArray<T> for better compatibility with FPC's generic collections
      }
      _TArray = specialize TArray<T>;
      _TEqualityComparer = specialize THashSetEqualityComparer<T>;

    const
      INITIAL_BUCKET_COUNT = 16;   // Default number of buckets in the hash table upon initialization.
      LOAD_FACTOR = 0.75;          // Threshold ratio to determine when to resize the hash table (75% full).
      ENTRY_BLOCK_SIZE = 256;      // Entries per allocator block

    type
      // Block allocator for TEntry records.
      // Allocates entries in flat blocks of ENTRY_BLOCK_SIZE to avoid per-entry heap
      // calls and improve cache locality.  Freed entries are recycled via a freelist.
      // No internal lock — callers must hold FLock.
      PEntryBlock = ^TEntryBlock;
      TEntryBlock = record
        Entries: array[0..ENTRY_BLOCK_SIZE - 1] of TEntry;
        Next: PEntryBlock;
      end;

      TEntryAllocator = record
        FBlocks:      PEntryBlock;
        FFreeList:    PEntry;
        FUsedInBlock: Integer;
        procedure Init;
        function  Alloc: PEntry;
        procedure RecycleEntry(Entry: PEntry);
        procedure ReleaseAll;
      end;

    private
      FBuckets: array of PEntry;   // Dynamic array holding pointers to the head of each bucket's entry chain.
      FTakeBucket: Integer;         // Resume an unordered scan under FLock.
      FCount: Integer;             // Current number of unique items stored in the hash set.
      FLock: TRecursiveCriticalSection;  // Re-entrant lock; see ThreadSafeCollections.Interfaces
      FEqualityComparer: _TEqualityComparer;  // Delegate for comparing two items for equality.
      FHashFunction: specialize THashFunction<T>;          // Delegate for computing the hash code of an item.
      FAllocator: TEntryAllocator; // Slab allocator for TEntry records

      { 
        GetBucketIndex: 
          Maps a given hash code to an index within the buckets array.
          
          This function uses bitwise AND to ensure the hash code maps within the valid range
          of bucket indices, facilitating efficient access to the corresponding bucket.
          
          Parameters:
            - Hash: The hash code of an item.
          
          Returns:
            - The index of the bucket corresponding to the provided hash code.
      }
      function GetBucketIndex(Hash: Cardinal): Integer; inline;
      
      { 
        Resize: 
          Expands or contracts the bucket array to accommodate more or fewer items.
          
          When the number of items exceeds the load factor threshold, this procedure
          increases the number of buckets to maintain efficient operation and minimize
          collision chains. Resizing involves rehashing existing items to distribute them
          across the new bucket array.
          
          Parameters:
            - NewSize: The desired number of buckets after resizing.
      }
      procedure Resize(NewSize: Integer);
      procedure CompactLocked;
      procedure ReserveBucketsLocked(Size: Integer);
      
      { 
        CheckLoadFactor: 
          Evaluates whether the current load factor exceeds the predefined threshold.
          
          If the load factor (FCount / number of buckets) surpasses LOAD_FACTOR, the hash set
          triggers a resize to maintain optimal performance and prevent long collision chains.
      }
      procedure CheckLoadFactor;
      
      { 
        FindEntry: 
          Searches for a specific item within a designated bucket's entry chain.
          
          This function traverses the linked list of entries in the specified bucket to locate
          an entry matching the provided item based on its hash code and equality comparer.
          
          Parameters:
            - Item: The item to search for in the hash set.
            - Hash: The precomputed hash code of the item.
            - BucketIdx: The index of the bucket where the item should reside based on its hash code.
          
          Returns:
            - A pointer to the entry if found; otherwise, nil.
      }
      function FindEntry(const Item: T; Hash: Cardinal; BucketIdx: Integer): PEntry;

      {
        GetCount:
          Retrieves the current number of items stored in the hash set.

          This function provides a thread-safe way to access the FCount field.

          Returns:
            - The total number of unique items in the set.
      }
      function GetCount: Integer;

      // Internal unlocked helpers — must only be called while FLock is already held.
      function OccupiedBucket(Start: Integer): Integer; inline;
      procedure TakeLocked(out Item: T);
      procedure CopyClaims(var Items: _TArray; Offset, Amount: Integer);
      procedure DropClaims(Amount: Integer);
      function  InternalAdd(const Item: T): Boolean; inline;
      function  AddHashed(const Item: T; Hash: Cardinal): Boolean;
      function  InternalRemove(const Item: T): Boolean; inline;
      function  RemoveHashed(const Item: T; Hash: Cardinal): Boolean;

  public
    { 
      Create: 
        Constructor to initialize a new instance of TThreadSafeHashSet.
        
        This constructor sets up the hash set with the provided equality and hash functions,
        and initializes the bucket array based on the initial capacity.
        
        Parameters:
          - AEqualityComparer: A delegate function that compares two items of type T for equality.
          - AHashFunction: A delegate function that computes the hash code for an item of type T.
          - AInitialCapacity: Optional parameter to specify the initial number of buckets. Defaults to INITIAL_BUCKET_COUNT.
    }
    constructor Create(AEqualityComparer: specialize THashSetEqualityComparer<T>;
                      AHashFunction: specialize THashFunction<T>;
                      AInitialCapacity: Integer = INITIAL_BUCKET_COUNT); 

    { 
      Destroy: 
        Destructor to clean up resources used by the hash set.
        
        This procedure releases all allocated memory for entries and ensures that
        the critical section is properly disposed of to prevent resource leaks.
    }
    destructor Destroy; override;

    // Core operations

    { 
      Add: 
        Adds a new item to the hash set.
        
        This function inserts the item if it does not already exist in the set. It computes
        the item's hash code, determines the appropriate bucket, and appends the item to the
        bucket's entry chain. If the item is successfully added, the function returns True.
        
        Parameters:
          - Item: The item to be added to the hash set.
        
        Returns:
          - True if the item was newly added; False if the item already existed in the set.
    }
    function Add(const Item: T): Boolean;      // Returns true if item was newly added

    { 
      Remove: 
        Removes an existing item from the hash set.
        
        This function searches for the specified item and, if found, removes it from the set.
        It updates the entry chain accordingly and frees any associated memory. Returns True
        if the item was successfully removed.
        
        Parameters:
          - Item: The item to be removed from the hash set.
        
        Returns:
          - True if the item was found and removed; False otherwise.
    }
    function Remove(const Item: T): Boolean;   // Returns true if item was found and removed

    { 
      Contains: 
        Checks whether a specific item exists within the hash set.
        
        This function determines if the provided item is present by computing its hash code
        and searching the corresponding bucket's entry chain using the equality comparer.
        
        Parameters:
          - Item: The item to search for in the hash set.
        
        Returns:
          - True if the item exists in the set; False otherwise.
    }
    // Toggle returns membership after the change. TryTake removes any member.
    function Toggle(const Item: T): Boolean;
    function TryTake(out Item: T): Boolean;
    // Exact size or no removal. Zero succeeds and negative sizes raise.
    function TryTakeBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;
    function Contains(const Item: T): Boolean; // Returns true if item exists

    { 
      Clear: 
        Removes all items from the hash set, resetting it to an empty state.
        
        This procedure iterates through all buckets, freeing each entry and clearing the
        bucket array. It resets the item count to zero, effectively emptying the set.
    }
    procedure Clear;                           // Removes all items
    // Reclaim unused entry blocks and shrink the bucket table.
    procedure Compact;
    // Reserve bucket space for a total entry count. Stripes share the hint evenly.
    procedure EnsureCapacity(Minimum: Integer);

    { 
      Count: 
        Read-only property to access the number of items currently stored in the hash set.
        
        This property provides a thread-safe way to retrieve the count of items without
        modifying the set.
    }
    property Count: Integer read GetCount;       // Number of items in set

    { 
      GetEnumerator: 
        Provides an enumerator for iterating over the hash set's elements.
        
        This function returns an instance of TEnumerator, allowing users to traverse the
        set in a controlled and thread-safe manner.
        
        Returns:
          - An enumerator object for the hash set.
    }
    function GetEnumerator: TEnumerator;

    { 
      Lock: 
        Acquires an exclusive lock on the hash set for the calling thread.
        
        The lock is re-entrant for the same thread, so public methods may be
        called while a token is held; other threads are mutually excluded.
        This function returns an ILockToken that manages the lifecycle of the
        lock. When the token is destroyed or released, the lock is
        automatically released, ensuring that critical sections are properly
        managed.
        
        Returns:
          - An ILockToken instance representing the acquired lock.
    }
    function Lock: ILockToken;

    // IThreadSafeCollection methods

    { 
      IsEmpty: 
        Determines whether the hash set contains any items.
        
        This function provides a quick way to check if the set is empty without iterating
        through its elements.
        
        Returns:
          - True if the hash set has no items; False otherwise.
    }
    function IsEmpty: Boolean;

    // IThreadSafeHashSet methods

    { 
      ToArray: 
        Converts the hash set's elements into a dynamic array.
        
        This function creates an array containing all the items in the set, facilitating
        operations that require array-based data structures or interoperability with
        functions that accept arrays.
        
        Returns:
          - A dynamic array of type T containing all items from the hash set.
    }
    function ToArray: specialize TArray<T>;

    { 
      AddRange (array overload):
        Adds multiple items from an array to the hash set.
        
        This procedure efficiently adds multiple items at once while maintaining thread safety.
        Duplicate items are handled according to hash set rules.
        
        Parameters:
          - Items: Array of type T containing elements to add
    }
    procedure AddRange(const Items: array of T);

    { 
      AddRange (collection overload):
        Adds all items from another thread-safe hash set to this set.
        
        This procedure safely transfers items between sets while maintaining thread safety
        for both collections. Duplicate items are handled according to hash set rules.
        
        Parameters:
          - Collection: Source IThreadSafeHashSet to copy items from
    }
    procedure AddRange(const Collection: specialize IThreadSafeHashSet<T>);

    { 
      RemoveRange (array overload):
        Removes multiple items specified in an array from the hash set.
        
        This function attempts to remove each item in the array and counts successful removals.
        
        Parameters:
          - Items: Array of type T containing elements to remove
        Returns:
          - Number of items successfully removed
    }
    function RemoveRange(const Items: array of T): Integer;

    { 
      RemoveRange (collection overload):
        Removes all items present in another thread-safe hash set from this set.
        
        This function safely removes items that exist in both sets while maintaining
        thread safety.
        
        Parameters:
          - Collection: Source IThreadSafeHashSet containing items to remove
        Returns:
          - Number of items successfully removed
    }
    function RemoveRange(const Collection: specialize IThreadSafeHashSet<T>): Integer;

    { 
      TryGetValue:
        Attempts to retrieve a value from the set that matches the input item.
        
        This function is useful when the type T has additional properties beyond
        those used for equality comparison.
        
        Parameters:
          - Item: The item to search for
          - Value: Output parameter that receives the found value
        Returns:
          - True if the item was found; False otherwise
    }
    function TryGetValue(const Item: T; out Value: T): Boolean;

    { 
      IntersectWith:
        Modifies the current set to contain only elements present in both sets.
        
        This procedure performs a set intersection operation, keeping only items
        that exist in both this set and the provided collection.
        
        Parameters:
          - Collection: The IThreadSafeHashSet to intersect with
    }
    procedure IntersectWith(const Collection: specialize IThreadSafeHashSet<T>);

    { 
      UnionWith:
        Modifies the current set to contain all unique elements from both sets.
        
        This procedure performs a set union operation, adding all items from the
        provided collection while maintaining uniqueness.
        
        Parameters:
          - Collection: The IThreadSafeHashSet to union with
    }
    procedure UnionWith(const Collection: specialize IThreadSafeHashSet<T>);

    { 
      ExceptWith:
        Removes all elements in the specified collection from the current set.
        
        This procedure performs a set difference operation, removing any items
        that exist in the provided collection.
        
        Parameters:
          - Collection: The IThreadSafeHashSet containing items to remove
    }
    procedure ExceptWith(const Collection: specialize IThreadSafeHashSet<T>);

    { 
      Overlaps:
        Determines whether the current set and another collection share any elements.
        
        This function checks if there is at least one common element between the sets.
        
        Parameters:
          - Collection: The IThreadSafeHashSet to check for common elements
        Returns:
          - True if the sets have at least one element in common; False otherwise
    }
    function Overlaps(const Collection: specialize IThreadSafeHashSet<T>): Boolean;

    { 
      SetEquals:
        Determines whether the current set contains exactly the same elements as another collection.
        
        Both sets must agree on each matched pair, even with different comparers.
        
        Parameters:
          - Collection: The IThreadSafeHashSet to compare with
        Returns:
          - True if both sets contain exactly the same elements; False otherwise
    }
    function SetEquals(const Collection: specialize IThreadSafeHashSet<T>): Boolean;
  end;

  { Specialized hash set types with predefined hash and equality functions }
  
  { TThreadSafeHashSetInteger:
      Thread-safe hash set specialized for Integer values.
      Uses IntegerEquals for equality comparison and IntegerHash for hashing.
      Provides a simple way to store unique integer values in a thread-safe manner. }
  TThreadSafeHashSetInteger = class(specialize TThreadSafeHashSet<Integer>)
  public
    { Default constructor using standard integer hash function and equality comparer.
      Parameters:
        - AInitialCapacity: Initial size of the internal bucket array. Will be
                           rounded up to the next power of 2. Default is INITIAL_BUCKET_COUNT. }
    constructor Create(AInitialCapacity: Integer = INITIAL_BUCKET_COUNT); overload;
  end;

  { TThreadSafeHashSetString:
      Thread-safe hash set specialized for string values.
      Uses StringEquals for equality comparison and StringHash for hashing.
      
      The default constructor uses XXHash32 for string hashing, which provides:
      - Fast hashing performance
      - Good distribution characteristics
      - Low collision rates for typical string data
      
      A custom hash function can be provided via the overloaded constructor,
      which is particularly useful for testing collision handling and
      other edge cases in the hash set implementation. }
  TThreadSafeHashSetString = class(specialize TThreadSafeHashSet<string>)
  public
    { Default constructor using standard string hash function (XXHash32) }
    constructor Create(AInitialCapacity: Integer = INITIAL_BUCKET_COUNT); overload;
    
    { Special constructor that allows injection of custom hash function.
      Primary use: Testing hash collision scenarios
      Example: ForceCollisionHash function that returns constant value ($DEADBEEF)
               to force all items into same bucket }
    constructor Create(AHashFunction: specialize THashFunction<string>; 
                      AInitialCapacity: Integer = INITIAL_BUCKET_COUNT); overload;
  end;

  { TThreadSafeHashSetBoolean:
      Thread-safe hash set specialized for Boolean values.
      Uses BooleanEquals for equality comparison and BooleanHash for hashing.
      Note: Since Boolean only has two possible values, this is mainly useful
            for completeness and consistency with other primitive types. }
  TThreadSafeHashSetBoolean = class(specialize TThreadSafeHashSet<Boolean>)
  public
    constructor Create(AInitialCapacity: Integer = INITIAL_BUCKET_COUNT); overload;
  end;

  { TThreadSafeHashSetReal:
      Thread-safe hash set specialized for floating point Real values.
      Uses RealEquals for equality comparison and RealHash for hashing.
      Note: Due to floating point precision, be careful when using Real values
            as hash keys. Small rounding differences may cause unexpected behavior. }
  TThreadSafeHashSetReal = class(specialize TThreadSafeHashSet<Real>)
  public
    constructor Create(AInitialCapacity: Integer = INITIAL_BUCKET_COUNT); overload;
  end;

  // Opt-in partitioned set. Routing and equality callbacks must be stable,
  // thread-safe and must not reenter the set. No partition escapes this class.
  generic TStripedHashSet<T> = class(TInterfacedObject, specialize IThreadSafeHashSet<T>)
  private
    type
      TPart = specialize TThreadSafeHashSet<T>;
      TItems = specialize TArray<T>;
      TAllLocks = class(TInterfacedObject, ILockToken)
      private
        FOwner: TStripedHashSet;
      public
        constructor Create(Owner: TStripedHashSet);
        destructor Destroy; override;
        procedure Release;
      end;
      TEnumerator = class
      private
        FItems: TItems;
        FIndex: Integer;
        function GetCurrent: T;
      public
        constructor Create(const Items: TItems);
        function MoveNext: Boolean;
        property Current: T read GetCurrent;
      end;
    var
      FParts: array[0..15] of TPart;
      FHash: specialize THashFunction<T>;
      FEqual: specialize THashSetEqualityComparer<T>;
    function Part(Hash: Cardinal): TPart; inline;
    function AcquireEnough(Minimum: Integer; var Held: Integer): Boolean;
    procedure AcquireAll;
    procedure ReleasePrefix(Held: Integer);
    procedure ReleaseAll;
    function LockedCount: Integer;
  public
    constructor Create(AEqualityComparer: specialize THashSetEqualityComparer<T>;
      AHashFunction: specialize THashFunction<T>; AInitialCapacity: Integer = 256);
    destructor Destroy; override;
    function Add(const Item: T): Boolean;
    function Contains(const Item: T): Boolean;
    function Remove(const Item: T): Boolean;
    function Toggle(const Item: T): Boolean;
    function TryTake(out Item: T): Boolean;
    // Exact size or no removal. Zero succeeds and negative sizes raise.
    function TryTakeBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;
    function TryGetValue(const Item: T; out Value: T): Boolean;
    function GetCount: Integer;
    property Count: Integer read GetCount;
    // Exact at one instant. Nonpositive thresholds always succeed.
    function HasAtLeast(Minimum: Integer): Boolean;
    function IsEmpty: Boolean;
    // Reclaim unused entry blocks and shrink the bucket table.
    procedure Compact;
    // Reserve bucket space for a total entry count. Stripes share the hint evenly.
    procedure EnsureCapacity(Minimum: Integer);
    procedure Clear;
    function Lock: ILockToken;
    function ToArray: specialize TArray<T>;
    function GetEnumerator: TEnumerator;
    procedure AddRange(const Items: array of T); overload;
    procedure AddRange(const Collection: specialize IThreadSafeHashSet<T>); overload;
    function RemoveRange(const Items: array of T): Integer; overload;
    function RemoveRange(const Collection: specialize IThreadSafeHashSet<T>): Integer; overload;
    procedure IntersectWith(const Collection: specialize IThreadSafeHashSet<T>);
    procedure UnionWith(const Collection: specialize IThreadSafeHashSet<T>);
    procedure ExceptWith(const Collection: specialize IThreadSafeHashSet<T>);
    function Overlaps(const Collection: specialize IThreadSafeHashSet<T>): Boolean;
    function SetEquals(const Collection: specialize IThreadSafeHashSet<T>): Boolean;
  end;

  TStripedHashSetInteger = class(specialize TStripedHashSet<Integer>)
  public
    constructor Create(AInitialCapacity: Integer = 256);
  end;

  TStripedHashSetString = class(specialize TStripedHashSet<string>)
  public
    constructor Create(AInitialCapacity: Integer = 256);
  end;

// Basic equality comparers for primitive types
function IntegerEquals(const A, B: Integer): Boolean;
function StringEquals(const A, B: string): Boolean;
function BooleanEquals(const A, B: Boolean): Boolean;
function RealEquals(const A, B: Real): Boolean;

// Hash functions for primitive types
function IntegerHash(const Value: Integer): Cardinal;
function StringHash(const Value: string): Cardinal;
function BooleanHash(const Value: Boolean): Cardinal;
function RealHash(const Value: Real): Cardinal;

implementation

uses Math;

{ TEntryAllocator implementation }

procedure TThreadSafeHashSet.TEntryAllocator.Init;
begin
  FBlocks      := nil;
  FFreeList    := nil;
  FUsedInBlock := ENTRY_BLOCK_SIZE;
end;

function TThreadSafeHashSet.TEntryAllocator.Alloc: PEntry;
var
  NewBlock: PEntryBlock;
begin
  if FFreeList <> nil then
  begin
    Result    := FFreeList;
    FFreeList := FFreeList^.Next;
    Initialize(Result^);
    Exit;
  end;
  if FUsedInBlock >= ENTRY_BLOCK_SIZE then
  begin
    New(NewBlock);
    NewBlock^.Next := FBlocks;
    FBlocks        := NewBlock;
    FUsedInBlock   := 0;
  end;
  Result := @FBlocks^.Entries[FUsedInBlock];
  Inc(FUsedInBlock);
end;

procedure TThreadSafeHashSet.TEntryAllocator.RecycleEntry(Entry: PEntry);
begin
  Finalize(Entry^);
  Entry^.Next := FFreeList;
  FFreeList   := Entry;
end;

procedure TThreadSafeHashSet.TEntryAllocator.ReleaseAll;
var
  Block, NextBlock: PEntryBlock;
  I: Integer;
begin
  Block := FBlocks;
  while Block <> nil do
  begin
    NextBlock := Block^.Next;
    for I := 0 to ENTRY_BLOCK_SIZE - 1 do
      Finalize(Block^.Entries[I]);
    FreeMem(Block, SizeOf(TEntryBlock));
    Block := NextBlock;
  end;
  FBlocks      := nil;
  FFreeList    := nil;
  FUsedInBlock := ENTRY_BLOCK_SIZE;
end;


{ TThreadSafeHashSet }

// Basic equality comparers - straightforward comparisons
function IntegerEquals(const A, B: Integer): Boolean;
begin
  Result := A = B;
end;

function StringEquals(const A, B: string): Boolean;
begin
  Result := A = B;
end;

function BooleanEquals(const A, B: Boolean): Boolean;
begin
  Result := A = B;
end;

function RealEquals(const A, B: Real): Boolean;
begin
  if IsNan(A) then
    Exit(IsNan(B));
  if IsNan(B) then
    Exit(False);
  Result := A = B;
end;

// Hash functions for different types
function IntegerHash(const Value: Integer): Cardinal;
begin
  // Use multiplicative hash for integers (good distribution for sequential values)
  Result := MultiplicativeHash(Cardinal(Value));
end;

function StringHash(const Value: string): Cardinal;
begin
  // XXHash32 provides good distribution and performance for strings
  Result := XXHash32(Value);
end;

function BooleanHash(const Value: Boolean): Cardinal;
begin
  // Simple hash for boolean - just convert to number
  Result := MultiplicativeHash(Cardinal(Value));
end;

function RealHash(const Value: Real): Cardinal;
begin
  Result := DefaultHash(Value);
end;

constructor TThreadSafeHashSet.Create(AEqualityComparer: specialize THashSetEqualityComparer<T>;
                                    AHashFunction: specialize THashFunction<T>;
                                    AInitialCapacity: Integer = INITIAL_BUCKET_COUNT);
begin
  inherited Create;
  // Unlike the Dictionary, a generic hash set cannot guess a sensible default
  // hash/equality pair for an arbitrary T, so both callbacks are required.
  // Fail fast at construction instead of dereferencing nil on first use.
  if not Assigned(AEqualityComparer) then
    raise Exception.Create(ERR_EQUALITY_COMPARER_REQUIRED);
  if not Assigned(AHashFunction) then
    raise Exception.Create(ERR_HASH_FUNCTION_REQUIRED);

  // Initialize with thread safety and hash functions
  FLock := TRecursiveCriticalSection.Create;
  FAllocator.Init;
  FEqualityComparer := AEqualityComparer;
  FHashFunction := AHashFunction;
  FCount := 0;
  SetLength(FBuckets, RoundedCollectionCapacity(AInitialCapacity));
end;

destructor TThreadSafeHashSet.Destroy;
begin
  // A missing callback can fail construction before the lock exists.
  if Assigned(FLock) then
    Clear;
  FLock.Free;
  inherited;
end;

function TThreadSafeHashSet.GetBucketIndex(Hash: Cardinal): Integer;
begin
  Result := Hash and (Length(FBuckets) - 1);
end;

// Internal: add item without acquiring the lock. Caller must hold FLock.
function TThreadSafeHashSet.InternalAdd(const Item: T): Boolean;
begin
  Result := AddHashed(Item, FHashFunction(Item));
end;

function TThreadSafeHashSet.AddHashed(const Item: T; Hash: Cardinal): Boolean;
var
  BucketIdx: Integer;
  Entry: PEntry;
begin
  Result := False;
  BucketIdx := GetBucketIndex(Hash);
  if FindEntry(Item, Hash, BucketIdx) <> nil then
    Exit;
  Entry := FAllocator.Alloc;
  Entry^.Value := Item;
  Entry^.Hash := Hash;
  Entry^.Next := FBuckets[BucketIdx];
  FBuckets[BucketIdx] := Entry;
  Inc(FCount);
  CheckLoadFactor;
  Result := True;
end;

// Internal: remove item without acquiring the lock. Caller must hold FLock.
function TThreadSafeHashSet.InternalRemove(const Item: T): Boolean;
begin
  Result := RemoveHashed(Item, FHashFunction(Item));
end;

function TThreadSafeHashSet.RemoveHashed(const Item: T; Hash: Cardinal): Boolean;
var
  BucketIdx: Integer;
  Current, Previous: PEntry;
begin
  Result := False;
  BucketIdx := GetBucketIndex(Hash);
  Current := FBuckets[BucketIdx];
  Previous := nil;
  while Current <> nil do
  begin
    if Current^.Hash = Hash then
      if FEqualityComparer(Current^.Value, Item) then
      begin
        if Previous = nil then
          FBuckets[BucketIdx] := Current^.Next
        else
          Previous^.Next := Current^.Next;
        FAllocator.RecycleEntry(Current);
        Dec(FCount);
        Result := True;
        Exit;
      end;
    Previous := Current;
    Current := Current^.Next;
  end;
end;

function TThreadSafeHashSet.Add(const Item: T): Boolean;
begin
  FLock.Acquire;
  try
    Result := InternalAdd(Item);
  finally
    FLock.Release;
  end;
end;

function TThreadSafeHashSet.Toggle(const Item: T): Boolean;
begin
  FLock.Acquire;
  try
    if InternalRemove(Item) then Exit(False);
    Result := InternalAdd(Item);
  finally
    FLock.Release;
  end;
end;

// Precondition: at least one entry remains. Capacity is a power of two.
function TThreadSafeHashSet.OccupiedBucket(Start: Integer): Integer;
begin
  Result := Start;
  while FBuckets[Result] = nil do
    Result := (Result + 1) and High(FBuckets);
end;

procedure TThreadSafeHashSet.TakeLocked(out Item: T);
var
  Entry: PEntry;
begin
  FTakeBucket := OccupiedBucket(FTakeBucket);
  Entry := FBuckets[FTakeBucket];
  Item := Entry^.Value;
  FBuckets[FTakeBucket] := Entry^.Next;
  FAllocator.RecycleEntry(Entry);
  Dec(FCount);
end;

function TThreadSafeHashSet.TryTake(out Item: T): Boolean;
begin
  Item := Default(T);
  FLock.Acquire;
  try
    Result := FCount <> 0;
    if Result then TakeLocked(Item);
  finally
    FLock.Release;
  end;
end;

// Stage every output before changing any bucket. A striped caller holds
// the same prefix of locks across both passes, including all value copies.
procedure TThreadSafeHashSet.CopyClaims(var Items: _TArray; Offset, Amount: Integer);
var
  Bucket: Integer;
  Entry: PEntry;
begin
  Bucket := FTakeBucket;
  while Amount > 0 do
  begin
    Bucket := OccupiedBucket(Bucket);
    Entry := FBuckets[Bucket];
    repeat
      Items[Offset] := Entry^.Value;
      Inc(Offset);
      Dec(Amount);
      Entry := Entry^.Next;
    until (Amount = 0) or (Entry = nil);
    Bucket := (Bucket + 1) and High(FBuckets);
  end;
end;

procedure TThreadSafeHashSet.DropClaims(Amount: Integer);
var
  Entry: PEntry;
begin
  while Amount > 0 do
  begin
    FTakeBucket := OccupiedBucket(FTakeBucket);
    Entry := FBuckets[FTakeBucket];
    FBuckets[FTakeBucket] := Entry^.Next;
    FAllocator.RecycleEntry(Entry);
    Dec(FCount);
    Dec(Amount);
  end;
end;

function TThreadSafeHashSet.TryTakeBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;
begin
  Items := nil;
  if Amount < 0 then raise EArgumentOutOfRangeException.Create(ERR_INVALID_INDEX_OR_COUNT);
  if Amount = 0 then Exit(True);
  FLock.Acquire;
  try
    if Amount > FCount then Exit(False);
    SetLength(Items, Amount);
    CopyClaims(Items, 0, Amount);
    DropClaims(Amount);
    Result := True;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeHashSet.Contains(const Item: T): Boolean;
var
  Hash: Cardinal;
  BucketIdx: Integer;
begin
  FLock.Acquire;
  try
    Hash := FHashFunction(Item);
    BucketIdx := GetBucketIndex(Hash);
    Result := FindEntry(Item, Hash, BucketIdx) <> nil;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeHashSet.Remove(const Item: T): Boolean;
begin
  FLock.Acquire;
  try
    Result := InternalRemove(Item);
  finally
    FLock.Release;
  end;
end;

function TThreadSafeHashSet.FindEntry(const Item: T; Hash: Cardinal; BucketIdx: Integer): PEntry;
var
  Current: PEntry;
begin
  Result := nil;
  Current := FBuckets[BucketIdx];
  while Current <> nil do
  begin
    if Current^.Hash = Hash then
      if FEqualityComparer(Current^.Value, Item) then
      begin
        Result := Current;
        Exit;
      end;
    Current := Current^.Next;
  end;
end;

procedure TThreadSafeHashSet.CheckLoadFactor;
begin
  if FCount > Length(FBuckets) * LOAD_FACTOR then
    Resize(RoundedCollectionCapacity(Int64(Length(FBuckets)) * 2));
end;

procedure TThreadSafeHashSet.Resize(NewSize: Integer);
var
  OldBuckets: array of PEntry;
  I: Integer;
  Current, Next: PEntry;
  NewBucketIdx: Integer;
begin
  OldBuckets := FBuckets;
  SetLength(FBuckets, NewSize);
  FTakeBucket := 0;
  
  for I := 0 to Length(FBuckets) - 1 do
    FBuckets[I] := nil;
    
  for I := 0 to Length(OldBuckets) - 1 do
  begin
    Current := OldBuckets[I];
    while Current <> nil do
    begin
      Next := Current^.Next;
      NewBucketIdx := GetBucketIndex(Current^.Hash);
      Current^.Next := FBuckets[NewBucketIdx];
      FBuckets[NewBucketIdx] := Current;
      Current := Next;
    end;
  end;
end;

{ TThreadSafeHashSet.TEnumerator }

constructor TThreadSafeHashSet.TEnumerator.Create(ASet: TThreadSafeHashSet);
begin
  inherited Create;
  FSet := ASet;
  FLockToken := FSet.Lock;
  FCurrentBucket := -1;
  FCurrentEntry := nil;
end;

destructor TThreadSafeHashSet.TEnumerator.Destroy;
begin
  FLockToken := nil; // Release lock
  inherited;
end;

function TThreadSafeHashSet.TEnumerator.GetCurrent: T;
begin
  if FCurrentEntry = nil then
    raise EInvalidOperation.Create(ERR_INVALID_ENUMERATOR_POSITION);
  Result := FCurrentEntry^.Value;
end;

function TThreadSafeHashSet.TEnumerator.MoveNext: Boolean;
begin
  Result := False;
  
  // If we have a current entry, try its next entry first
  if FCurrentEntry <> nil then
    FCurrentEntry := FCurrentEntry^.Next;
    
  // If we need a new entry, search through buckets
  while (FCurrentEntry = nil) and (FCurrentBucket < Length(FSet.FBuckets) - 1) do
  begin
    Inc(FCurrentBucket);
    FCurrentEntry := FSet.FBuckets[FCurrentBucket];
  end;
  
  Result := FCurrentEntry <> nil;
end;

function TThreadSafeHashSet.GetEnumerator: TEnumerator;
begin
  Result := TEnumerator.Create(Self);
end;

function TThreadSafeHashSet.Lock: ILockToken;
begin
  Result := TLockToken.Create(FLock);
end;

// Specialized types with their own constructors
constructor TThreadSafeHashSetInteger.Create(AInitialCapacity: Integer = INITIAL_BUCKET_COUNT);
var
  EqualityComparer: specialize THashSetEqualityComparer<Integer>;
  HashFunc: specialize THashFunction<Integer>;
begin
  EqualityComparer := @IntegerEquals;
  HashFunc := @IntegerHash;
  inherited Create(EqualityComparer, HashFunc, AInitialCapacity);
end;

constructor TThreadSafeHashSetString.Create(AInitialCapacity: Integer = INITIAL_BUCKET_COUNT);
var
  EqualityComparer: specialize THashSetEqualityComparer<string>;
  HashFunc: specialize THashFunction<string>;
begin
  EqualityComparer := @StringEquals;
  HashFunc := @StringHash;
  inherited Create(EqualityComparer, HashFunc, AInitialCapacity);
end;

constructor TThreadSafeHashSetString.Create(AHashFunction: specialize THashFunction<string>; 
                                          AInitialCapacity: Integer = INITIAL_BUCKET_COUNT);
var
  EqualityComparer: specialize THashSetEqualityComparer<string>;
begin
  EqualityComparer := @StringEquals;
  inherited Create(EqualityComparer, AHashFunction, AInitialCapacity);
end;

constructor TThreadSafeHashSetBoolean.Create(AInitialCapacity: Integer = INITIAL_BUCKET_COUNT);
var
  EqualityComparer: specialize THashSetEqualityComparer<Boolean>;
  HashFunc: specialize THashFunction<Boolean>;
begin
  EqualityComparer := @BooleanEquals;
  HashFunc := @BooleanHash;
  inherited Create(EqualityComparer, HashFunc, AInitialCapacity);
end;

constructor TThreadSafeHashSetReal.Create(AInitialCapacity: Integer = INITIAL_BUCKET_COUNT);
var
  EqualityComparer: specialize THashSetEqualityComparer<Real>;
  HashFunc: specialize THashFunction<Real>;
begin
  EqualityComparer := @RealEquals;
  HashFunc := @RealHash;
  inherited Create(EqualityComparer, HashFunc, AInitialCapacity);
end;

function TThreadSafeHashSet.GetCount: Integer;
begin
  FLock.Acquire;
  try
    Result := FCount;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeHashSet.IsEmpty: Boolean;
begin
  FLock.Acquire;
  try
    Result := FCount = 0;
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeHashSet.ReserveBucketsLocked(Size: Integer);
begin
  if Size > Length(FBuckets) then Resize(Size);
end;

procedure TThreadSafeHashSet.EnsureCapacity(Minimum: Integer);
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

procedure TThreadSafeHashSet.CompactLocked;
{$I ThreadSafeCollections.Compact.inc}

procedure TThreadSafeHashSet.Compact;
begin
  FLock.Acquire;
  try
    CompactLocked;
    FTakeBucket := 0;
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeHashSet.Clear;
var
  I: Integer;
  Current, Next: PEntry;
begin
  FLock.Acquire;
  try
    for I := 0 to Length(FBuckets) - 1 do
    begin
      Current := FBuckets[I];
      while Current <> nil do
      begin
        Next := Current^.Next;
        FAllocator.RecycleEntry(Current);
        Current := Next;
      end;
      FBuckets[I] := nil;
    end;
    FCount := 0;
    FTakeBucket := 0;
    FAllocator.ReleaseAll;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeHashSet.ToArray: specialize TArray<T>;
var
  I: Integer;
  Current: PEntry;
  Index: Integer;
  LocalArray: _TArray;
begin
  FLock.Acquire;
  try
    SetLength(LocalArray, FCount);
    Index := 0;
    for I := 0 to Length(FBuckets) - 1 do
    begin
      Current := FBuckets[I];
      while Current <> nil do
      begin
        LocalArray[Index] := Current^.Value;
        Inc(Index);
        Current := Current^.Next;
      end;
    end;
    Result := LocalArray;
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeHashSet.AddRange(const Items: array of T);
var
  I: Integer;
begin
  if Length(Items) = 0 then
    Exit;

  FLock.Acquire;
  try
    // The input length is an upper bound on the number of distinct additions.
    if Int64(FCount) + Length(Items) > Length(FBuckets) * LOAD_FACTOR then
      ReserveBucketsLocked(BucketsForEntries(Int64(FCount) + Length(Items)));

    // Add items — use internal helper, lock already held
    for I := Low(Items) to High(Items) do
      InternalAdd(Items[I]);
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeHashSet.AddRange(const Collection: specialize IThreadSafeHashSet<T>);
var
  LocalArray: _TArray;
begin
  if Collection = nil then
    Exit;

  // Finish reading the source before locking the destination.
  LocalArray := Collection.ToArray;
  AddRange(LocalArray);
end;

function TThreadSafeHashSet.RemoveRange(const Items: array of T): Integer;
var
  I: Integer;
begin
  Result := 0;
  if Length(Items) = 0 then
    Exit;

  FLock.Acquire;
  try
    // Use internal helper — lock already held
    for I := Low(Items) to High(Items) do
      if InternalRemove(Items[I]) then
        Inc(Result);
  finally
    FLock.Release;
  end;
end;

function TThreadSafeHashSet.RemoveRange(const Collection: specialize IThreadSafeHashSet<T>): Integer;
var
  LocalArray: _TArray;
begin
  if Collection = nil then
    Exit(0);

  // Snapshot first, then mutate this set without holding the source lock.
  LocalArray := Collection.ToArray;
  Result := RemoveRange(LocalArray);
end;

function TThreadSafeHashSet.TryGetValue(const Item: T; out Value: T): Boolean;
var
  Hash: Cardinal;
  BucketIdx: Integer;
  Entry: PEntry;
begin
  FLock.Acquire;
  try
    Hash := FHashFunction(Item);
    BucketIdx := GetBucketIndex(Hash);
    Entry := FindEntry(Item, Hash, BucketIdx);
    Result := Entry <> nil;
    if Result then
      Value := Entry^.Value;
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeHashSet.IntersectWith(const Collection: specialize IThreadSafeHashSet<T>);
var
  ToRemove: _TArray;
  CurrentArray: _TArray;
  LookupBuckets: array of Integer;
  LookupNext: array of Integer;
  LookupHashes: array of Cardinal;
  RemoveCount, I, BucketIdx, LookupIndex, LookupSize: Integer;
  Hash: Cardinal;
  Entry: PEntry;
  FoundInOther: Boolean;
begin
  if Collection = nil then
  begin
    Clear;
    Exit;
  end;

  // Snapshot the other collection BEFORE acquiring our own lock to avoid the
  // ABBA lock-order deadlock that would occur if two threads simultaneously
  // called A.IntersectWith(B) and B.IntersectWith(A).
  CurrentArray := Collection.ToArray;

  // Index the snapshot with this set's hash/equality semantics. Bucket heads
  // and next links store array indexes plus one, leaving zero as the nil value
  // supplied by SetLength. The previous implementation linearly scanned the
  // snapshot for every item in Self, making intersection O(n*m) despite the
  // interface's O(n+m) average-case contract.
  LookupSize := RoundedCollectionCapacity(
    Trunc(Length(CurrentArray) / LOAD_FACTOR) + 1);
  SetLength(LookupBuckets, LookupSize);
  SetLength(LookupNext, Length(CurrentArray));
  SetLength(LookupHashes, Length(CurrentArray));

  for I := 0 to Length(CurrentArray) - 1 do
  begin
    Hash := FHashFunction(CurrentArray[I]);
    BucketIdx := Hash and (LookupSize - 1);
    LookupHashes[I] := Hash;
    LookupNext[I] := LookupBuckets[BucketIdx];
    LookupBuckets[BucketIdx] := I + 1;
  end;

  FLock.Acquire;
  try
    SetLength(ToRemove, FCount);
    RemoveCount := 0;

    for BucketIdx := 0 to Length(FBuckets) - 1 do
    begin
      Entry := FBuckets[BucketIdx];
      while Entry <> nil do
      begin
        FoundInOther := False;
        LookupIndex := LookupBuckets[
          Entry^.Hash and (LookupSize - 1)] - 1;
        while LookupIndex >= 0 do
        begin
          if LookupHashes[LookupIndex] = Entry^.Hash then
            if FEqualityComparer(
              Entry^.Value, CurrentArray[LookupIndex]) then
            begin
              FoundInOther := True;
              Break;
            end;
          LookupIndex := LookupNext[LookupIndex] - 1;
        end;
        if not FoundInOther then
        begin
          ToRemove[RemoveCount] := Entry^.Value;
          Inc(RemoveCount);
        end;
        Entry := Entry^.Next;
      end;
    end;

    // Remove only the items we actually want to remove — use internal helper
    for I := 0 to RemoveCount - 1 do
      InternalRemove(ToRemove[I]);
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeHashSet.UnionWith(const Collection: specialize IThreadSafeHashSet<T>);
begin
  if Collection = nil then
    Exit;
    
  AddRange(Collection);
end;

procedure TThreadSafeHashSet.ExceptWith(const Collection: specialize IThreadSafeHashSet<T>);
var
  LocalArray: _TArray;
begin
  if Collection = nil then
    Exit;
    
  LocalArray := Collection.ToArray;
  RemoveRange(LocalArray);
end;

function TThreadSafeHashSet.Overlaps(const Collection: specialize IThreadSafeHashSet<T>): Boolean;
var
  LocalArray: _TArray;
  I: Integer;
begin
  Result := False;
  if (Collection = nil) or IsEmpty or Collection.IsEmpty then
    Exit;
    
  LocalArray := Collection.ToArray;
  for I := 0 to Length(LocalArray) - 1 do
    if Contains(LocalArray[I]) then
      Exit(True);
end;

function TThreadSafeHashSet.SetEquals(const Collection: specialize IThreadSafeHashSet<T>): Boolean;
var
  Items, Matches: _TArray;
  I: Integer;

  function FindMatches: Boolean;
  var
    OtherLock: ILockToken;
    J: Integer;
  begin
    // Read the count and the stored representatives under one lock.
    // Its lifetime ends here, before invoking this set's comparer.
    OtherLock := Collection.Lock;
    if Length(Items) <> Collection.Count then
      Exit(False);
    SetLength(Matches, Length(Items));
    for J := 0 to High(Items) do
      if not Collection.TryGetValue(Items[J], Matches[J]) then
        Exit(False);
    Result := True;
  end;

begin
  if Collection = nil then
    Exit(False);

  Items := ToArray;
  if not FindMatches then
    Exit(False);

  // The other comparer accepted each pair. Requiring ours to agree also
  // prevents two distinct items from matching the same representative.
  FLock.Acquire;
  try
    for I := 0 to High(Items) do
      if not FEqualityComparer(Items[I], Matches[I]) then
        Exit(False);
    Result := True;
  finally
    FLock.Release;
  end;
end;

{ TStripedHashSet }

constructor TStripedHashSet.Create(AEqualityComparer: specialize THashSetEqualityComparer<T>;
  AHashFunction: specialize THashFunction<T>; AInitialCapacity: Integer);
var
  I, Capacity: Integer;
begin
  inherited Create;
  FHash := AHashFunction;
  FEqual := AEqualityComparer;
  Capacity := RoundedCollectionCapacity(AInitialCapacity) div Length(FParts);
  for I := 0 to High(FParts) do
    FParts[I] := TPart.Create(FEqual, FHash, Capacity);
end;

constructor TStripedHashSetInteger.Create(AInitialCapacity: Integer);
begin
  inherited Create(@IntegerEquals, @IntegerHash, AInitialCapacity);
end;

constructor TStripedHashSetString.Create(AInitialCapacity: Integer);
begin
  inherited Create(@StringEquals, @StringHash, AInitialCapacity);
end;

destructor TStripedHashSet.Destroy;
var
  I: Integer;
begin
  for I := High(FParts) downto 0 do FParts[I].Free;
  inherited Destroy;
end;

function TStripedHashSet.Part(Hash: Cardinal): TPart;
begin
  // Use the top four bits. The local bucket mask uses the low bits.
  Result := FParts[Hash shr 28];
end;

procedure TStripedHashSet.AcquireAll;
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

procedure TStripedHashSet.ReleasePrefix(Held: Integer);
begin
  while Held > 0 do
  begin
    Dec(Held);
    FParts[Held].FLock.Release;
  end;
end;

procedure TStripedHashSet.ReleaseAll;
begin
  ReleasePrefix(Length(FParts));
end;

constructor TStripedHashSet.TAllLocks.Create(Owner: TStripedHashSet);
begin
  inherited Create;
  Owner.AcquireAll;
  FOwner := Owner;
end;

procedure TStripedHashSet.TAllLocks.Release;
begin
  if FOwner = nil then Exit;
  FOwner.ReleaseAll;
  FOwner := nil;
end;

destructor TStripedHashSet.TAllLocks.Destroy;
begin
  Release;
  inherited Destroy;
end;

function TStripedHashSet.Lock: ILockToken;
begin
  Result := TAllLocks.Create(Self);
end;

function TStripedHashSet.Add(const Item: T): Boolean;
var
  P: TPart;
  Hash: Cardinal;
begin
  Hash := FHash(Item);
  P := Part(Hash);
  P.FLock.Acquire;
  try
    Result := P.AddHashed(Item, Hash);
  finally
    P.FLock.Release;
  end;
end;

function TStripedHashSet.Contains(const Item: T): Boolean;
var
  P: TPart;
  Hash: Cardinal;
begin
  Hash := FHash(Item);
  P := Part(Hash);
  P.FLock.Acquire;
  try
    Result := P.FindEntry(Item, Hash, P.GetBucketIndex(Hash)) <> nil;
  finally
    P.FLock.Release;
  end;
end;

function TStripedHashSet.Remove(const Item: T): Boolean;
var
  P: TPart;
  Hash: Cardinal;
begin
  Hash := FHash(Item);
  P := Part(Hash);
  P.FLock.Acquire;
  try
    Result := P.RemoveHashed(Item, Hash);
  finally
    P.FLock.Release;
  end;
end;

function TStripedHashSet.Toggle(const Item: T): Boolean;
var
  P: TPart;
  Hash: Cardinal;
begin
  Hash := FHash(Item);
  P := Part(Hash);
  P.FLock.Acquire;
  try
    if P.RemoveHashed(Item, Hash) then Exit(False);
    Result := P.AddHashed(Item, Hash);
  finally
    P.FLock.Release;
  end;
end;

function TStripedHashSet.TryGetValue(const Item: T; out Value: T): Boolean;
var
  P: TPart;
  Hash: Cardinal;
  Entry: TPart.PEntry;
begin
  Hash := FHash(Item);
  P := Part(Hash);
  P.FLock.Acquire;
  try
    Entry := P.FindEntry(Item, Hash, P.GetBucketIndex(Hash));
    Result := Entry <> nil;
    if Result then Value := Entry^.Value;
  finally
    P.FLock.Release;
  end;
end;

// Caller starts Held at zero and releases the prefix in a finally block.
// On failure all stripes stay locked until the caller releases them.
function TStripedHashSet.AcquireEnough(Minimum: Integer; var Held: Integer): Boolean;
begin
  while Held < Length(FParts) do
  begin
    FParts[Held].FLock.Acquire;
    Inc(Held);
    Dec(Minimum, FParts[Held - 1].FCount);
    if Minimum <= 0 then Exit(True);
  end;
  Result := False;
end;

function TStripedHashSet.TryTake(out Item: T): Boolean;
var
  Held: Integer;
begin
  Item := Default(T);
  Held := 0;
  try
    Result := AcquireEnough(1, Held);
    if Result then FParts[Held - 1].TakeLocked(Item);
  finally
    ReleasePrefix(Held);
  end;
end;

function TStripedHashSet.TryTakeBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;
var
  Held, I, Offset, Portion: Integer;
begin
  Items := nil;
  if Amount < 0 then raise EArgumentOutOfRangeException.Create(ERR_INVALID_INDEX_OR_COUNT);
  if Amount = 0 then Exit(True);
  Held := 0;
  try
    if not AcquireEnough(Amount, Held) then Exit(False);
    SetLength(Items, Amount);
    Offset := 0;
    // All preceding stripes are consumed completely. Only the final
    // stripe can contribute a partial batch.
    for I := 0 to Held - 2 do
    begin
      Portion := FParts[I].FCount;
      FParts[I].CopyClaims(Items, Offset, Portion);
      Inc(Offset, Portion);
    end;
    FParts[Held - 1].CopyClaims(Items, Offset, Amount - Offset);
    for I := 0 to Held - 2 do
      FParts[I].DropClaims(FParts[I].FCount);
    FParts[Held - 1].DropClaims(Amount - Offset);
    Result := True;
  finally
    ReleasePrefix(Held);
  end;
end;

function TStripedHashSet.LockedCount: Integer;
var
  I: Integer;
  Total: Int64;
begin
  Total := 0;
  for I := 0 to High(FParts) do Inc(Total, FParts[I].FCount);
  if Total > High(Integer) then
    raise ERangeError.Create('Set count exceeds Integer range');
  Result := Total;
end;

function TStripedHashSet.GetCount: Integer;
begin
  AcquireAll;
  try
    Result := LockedCount;
  finally
    ReleaseAll;
  end;
end;

function TStripedHashSet.HasAtLeast(Minimum: Integer): Boolean;
var
  Held: Integer;
begin
  if Minimum <= 0 then Exit(True);
  Held := 0;
  try
    Result := AcquireEnough(Minimum, Held);
  finally
    ReleasePrefix(Held);
  end;
end;

function TStripedHashSet.IsEmpty: Boolean;
begin
  Result := not HasAtLeast(1);
end;

procedure TStripedHashSet.EnsureCapacity(Minimum: Integer);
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

procedure TStripedHashSet.Compact;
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

procedure TStripedHashSet.Clear;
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

function TStripedHashSet.ToArray: specialize TArray<T>;
var
  I, J, Offset: Integer;
  Items: TItems;
begin
  Result := nil;
  AcquireAll;
  try
    SetLength(Result, LockedCount);
    Offset := 0;
    for I := 0 to High(FParts) do
    begin
      Items := FParts[I].ToArray;
      for J := 0 to High(Items) do
      begin
        Result[Offset] := Items[J];
        Inc(Offset);
      end;
    end;
  finally
    ReleaseAll;
  end;
end;

constructor TStripedHashSet.TEnumerator.Create(const Items: TItems);
begin
  inherited Create;
  FItems := Items;
  FIndex := -1;
end;

function TStripedHashSet.TEnumerator.MoveNext: Boolean;
begin
  if FIndex < Length(FItems) then Inc(FIndex);
  Result := FIndex < Length(FItems);
end;

function TStripedHashSet.TEnumerator.GetCurrent: T;
begin
  if (FIndex < 0) or (FIndex >= Length(FItems)) then
    raise EInvalidOperation.Create('Enumerator is not on a set member');
  Result := FItems[FIndex];
end;

function TStripedHashSet.GetEnumerator: TEnumerator;
begin
  Result := TEnumerator.Create(ToArray);
end;

procedure TStripedHashSet.AddRange(const Items: array of T);
var
  Hash: Cardinal;
  I: Integer;
begin
  AcquireAll;
  try
    for I := 0 to High(Items) do
    begin
      Hash := FHash(Items[I]);
      Part(Hash).AddHashed(Items[I], Hash);
    end;
  finally
    ReleaseAll;
  end;
end;

procedure TStripedHashSet.AddRange(const Collection: specialize IThreadSafeHashSet<T>);
begin
  if Collection <> nil then AddRange(Collection.ToArray);
end;

function TStripedHashSet.RemoveRange(const Items: array of T): Integer;
var
  Hash: Cardinal;
  I: Integer;
begin
  Result := 0;
  AcquireAll;
  try
    for I := 0 to High(Items) do
    begin
      Hash := FHash(Items[I]);
      if Part(Hash).RemoveHashed(Items[I], Hash) then Inc(Result);
    end;
  finally
    ReleaseAll;
  end;
end;

function TStripedHashSet.RemoveRange(const Collection: specialize IThreadSafeHashSet<T>): Integer;
begin
  if Collection = nil then Exit(0);
  Result := RemoveRange(Collection.ToArray);
end;

procedure TStripedHashSet.IntersectWith(const Collection: specialize IThreadSafeHashSet<T>);
var
  Lookup: TPart;
  Items: TItems;
  Hash: Cardinal;
  I: Integer;
begin
  if Collection = nil then
  begin
    Clear;
    Exit;
  end;
  // Prepare a private index using destination equality before locking Self.
  Lookup := TPart.Create(FEqual, FHash);
  try
    Lookup.AddRange(Collection.ToArray);
    AcquireAll;
    try
      Items := ToArray;
      for I := 0 to High(Items) do
        if not Lookup.Contains(Items[I]) then
        begin
          Hash := FHash(Items[I]);
          Part(Hash).RemoveHashed(Items[I], Hash);
        end;
    finally
      ReleaseAll;
    end;
  finally
    Lookup.Free;
  end;
end;

procedure TStripedHashSet.UnionWith(const Collection: specialize IThreadSafeHashSet<T>);
begin
  AddRange(Collection);
end;

procedure TStripedHashSet.ExceptWith(const Collection: specialize IThreadSafeHashSet<T>);
begin
  RemoveRange(Collection);
end;

function TStripedHashSet.Overlaps(const Collection: specialize IThreadSafeHashSet<T>): Boolean;
var
  Items: TItems;
  I: Integer;
begin
  if Collection = nil then Exit(False);
  Items := Collection.ToArray;
  AcquireAll;
  try
    for I := 0 to High(Items) do
      if Contains(Items[I]) then Exit(True);
    Result := False;
  finally
    ReleaseAll;
  end;
end;

function TStripedHashSet.SetEquals(const Collection: specialize IThreadSafeHashSet<T>): Boolean;
var
  Snapshot: TPart;
begin
  if Collection = nil then Exit(False);
  // Reuse the symmetric comparer check. Never hold two live sets' locks.
  Snapshot := TPart.Create(FEqual, FHash);
  try
    Snapshot.AddRange(ToArray);
    Result := Snapshot.SetEquals(Collection);
  finally
    Snapshot.Free;
  end;
end;

end.
