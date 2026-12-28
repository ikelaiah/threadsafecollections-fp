unit ThreadSafeCollections.List;

{$mode objfpc}{$H+}{$J-}
{$modeswitch advancedrecords}

interface

uses
  Classes, SysUtils, SyncObjs, ThreadSafeCollections.Interfaces,
  ThreadSafeCollections.ErrorMessages, Math;

type
  // Generic comparer type
  generic TComparer<T> = function(const A, B: T): Integer;

  { Array type declaration }
  generic TItemArray<T> = array of T;

  // Generic ThreadSafe List
  // This class provides a thread-safe implementation of a generic list.
  // It allows concurrent access and modifications by multiple threads without data corruption.
  generic TThreadSafeList<T> = class(TInterfacedObject, specialize IThreadSafeList<T>)
  private
    const
      DEFAULT_INITIAL_CAPACITY = 16;      // Default number of elements to allocate initially
      MIN_CAPACITY = 4;                   // Minimum capacity for the list
      SMALL_LIST_THRESHOLD = 64;          // Threshold for switching growth strategies
      GROWTH_FACTOR_DOUBLE = 2;           // Growth factor for small lists (double)
      GROWTH_FACTOR_LARGE_NUMERATOR = 3;  // Numerator for large list growth (3/2 = 1.5)
      GROWTH_FACTOR_LARGE_DENOMINATOR = 2;// Denominator for large list growth (3/2 = 1.5)
      ARRAY_ALIGNMENT = 16;               // Alignment boundary for small arrays

  private
    FList: array of T;                             // Internal dynamic array to store list items
    FCount: Integer;                               // Current number of items in the list
    FCapacity: Integer;                            // Current capacity of the internal array
    FLock: TRecursiveCriticalSection;              // Re-entrant lock; see ThreadSafeCollections.Interfaces
    FComparer: specialize TComparer<T>;            // Comparer function to define the sorting logic
    FSorted: Boolean;                              // Indicates whether the list is currently sorted
    FSortAscending: Boolean;                       // Direction represented when FSorted is true

    // Increases the capacity of the internal array when needed
    procedure Grow;

    // Performs the QuickSort algorithm on the list
    // Parameters:
    //   Left: The starting index of the segment to sort
    //   Right: The ending index of the segment to sort
    //   Ascending: Determines the sort order (True for ascending, False for descending)
    procedure QuickSort(Left, Right: Integer; Ascending: Boolean);

    // Retrieves an item at a specific index with thread safety
    // Parameters:
    //   Index: The position of the item to retrieve
    // Returns:
    //   The item at the specified index
    function GetItem(Index: Integer): T;

    // Sets the value of an item at a specific index with thread safety
    // Parameters:
    //   Index: The position of the item to set
    //   Value: The new value to assign to the item
    procedure SetItem(Index: Integer; const Value: T);

    // Retrieves the current count of items with thread safety
    // Returns:
    //   The number of items in the list
    function GetCount: Integer;

    // Accessors for Capacity property
    function GetCapacity: Integer;
    procedure SetCapacity(const Value: Integer);

    // Checks if the provided index is within the valid range
    // Parameters:
    //   Index: The index to check
    procedure RaiseIfOutOfBounds(Index: Integer);

    // Internal unlocked helpers — must only be called while FLock is already held.
    // They keep locked public methods independent and avoid nested lock entry,
    // keeping each method's acquire/release pairing obvious.
    function InOrder(const Left, Right: T): Boolean;
    procedure InternalAppend(const Item: T);
    procedure InternalSetCapacity(const Value: Integer);
    procedure InternalDelete(Index: Integer);
    function  InternalIndexOf(const Item: T): Integer;
    procedure InternalInsert(Index: Integer; const Item: T);
    procedure InternalDeleteRange(AIndex, ACount: Integer);
    function Bound(const Item: T; AfterEquals: Boolean): Integer;
    procedure Interval(const MinValue, MaxValue: T; out Start, Size: Integer);

    // Direction-aware binary search — only valid when FSorted = True.
    // Returns the first matching index, or -1 when Item is not present.
    function  InternalBinarySearch(const Item: T): Integer;

  public
    // Constructor
    // Initializes the thread-safe list with a provided comparer for sorting
    // Parameters:
    //   AComparer: A comparer function to determine the order of elements
    constructor Create(AComparer: specialize TComparer<T>);

    // v0.8: Constructor with initial capacity hint for performance optimization
    // Parameters:
    //   AComparer: A comparer function to determine the order of elements
    //   AInitialCapacity: Suggested initial capacity (will be pre-allocated to avoid early resizes)
    constructor Create(AComparer: specialize TComparer<T>; AInitialCapacity: Integer);

    // Destructor
    // Cleans up resources used by the list, including the critical section
    destructor Destroy; override;

    // Adds a new item to the list in a thread-safe manner
    // Parameters:
    //   Item: The item to add to the list
    // Returns:
    //   The index at which the item was added
    function Add(const Item: T): Integer;

    // Deletes an item from the list at a specified index in a thread-safe manner
    // Parameters:
    //   Index: The position of the item to delete
    procedure Delete(Index: Integer);

    // Finds the index of a specific item in the list
    // Parameters:
    //   Item: The item to search for
    // Returns:
    //   The index of the item if found; otherwise, -1
    function IndexOf(const Item: T): Integer;

    // Retrieves the first item in the list in a thread-safe manner
    // Returns:
    //   The first item in the list
    function First: T;

    // Retrieves the last item in the list in a thread-safe manner
    // Returns:
    //   The last item in the list
    function Last: T;

    // Sorts the list using the provided comparer
    // Parameters:
    //   Ascending: Optional parameter to sort in ascending order (default is True)
    procedure Sort(Ascending: Boolean = True);

    // Checks if the list is currently sorted
    // Returns:
    //   True if the list is sorted; otherwise, False
    function IsSorted: Boolean;

    // Require IsSorted. Bounds are positions in the active sort direction.
    // AddSorted inserts after ties. Value intervals include both endpoints
    // and take the comparer minimum first, even when sorted descending.
    function LowerBound(const Item: T): Integer;
    function UpperBound(const Item: T): Integer;
    function AddSorted(const Item: T): Integer;
    function CountBetween(const MinValue, MaxValue: T): Integer;
    function CopyBetween(const MinValue, MaxValue: T): specialize TArray<T>;
    function DeleteBetween(const MinValue, MaxValue: T): Integer;

    // Replaces an item at a specified index with a new item in a thread-safe manner
    // Parameters:
    //   Index: The position of the item to replace
    //   Item: The new item to assign to the specified index
    procedure Replace(Index: Integer; const Item: T);

    // Clears all items from the list in a thread-safe manner
    procedure Clear;

    // Checks if the list is empty in a thread-safe manner
    // Returns:
    //   True if the list contains no items; otherwise, False
    function IsEmpty: Boolean;

    // Default property to access items by index with thread safety
    property Items[Index: Integer]: T read GetItem write SetItem; default;

    // Property to get the current count of items with thread safety
    property Count: Integer read GetCount;

    // Enumerator Class
    // Provides iteration capabilities for the thread-safe list
    type
      TEnumerator = class
      private
        FList: specialize TThreadSafeList<T>;      // Reference to the thread-safe list being enumerated
        FIndex: Integer;                           // Current index in the enumeration
        FCurrent: T;                               // Current element in the enumeration
        FLockToken: ILockToken;                    // Lock token to ensure thread safety during enumeration

        // Retrieves the current element; raises before the first MoveNext,
        // matching the enumerators of the other collections.
        function GetCurrent: T;
      public
        // Constructor
        // Initializes the enumerator with a reference to the thread-safe list
        // Parameters:
        //   AList: The thread-safe list to enumerate
        constructor Create(AList: specialize TThreadSafeList<T>);

        // Destructor
        // Releases the lock token when the enumerator is destroyed
        destructor Destroy; override;

        // Moves to the next element in the list
        // Returns:
        //   True if there is a next element; otherwise, False
        function MoveNext: Boolean;

        // Property to access the current element in the enumeration
        property Current: T read GetCurrent;
      end;

    // GetEnumerator method for for-in loops
    // Returns an enumerator to iterate over the list's elements
    function GetEnumerator: TEnumerator;

    // Acquires a lock token for thread-safe operations outside the class
    // Re-entrant for the calling thread: public methods may be called while
    // the token is held; other threads are excluded for the whole sequence.
    // Returns:
    //   An ILockToken that manages the critical section lock
    function Lock: ILockToken;

    // Capacity management
    property Capacity: Integer read GetCapacity write SetCapacity;

    // Array operations
    // Converts the list to a dynamic array
    function ToArray: specialize TArray<T>;

    // Populates the list from a given array of values
    // Parameters:
    //   Values: An array of items to populate the list with
    procedure FromArray(const Values: array of T);

    // Range operations
    // Adds a range of values to the list
    procedure AddRange(const Values: array of T); overload;

    // Adds a range of values from another thread-safe list
    // Parameters:
    //   Collection: The source thread-safe list to copy items from
    // Notes:
    //   - If Collection is nil, the method exits without doing anything
    //   - The operation is thread-safe
    //   - The sorted status will be set to False after adding
    procedure AddRange(const Collection: specialize IThreadSafeList<T>); overload;

    // Inserts a range of values at a specific index
    procedure InsertRange(Index: Integer; const Values: array of T); overload;

    // Inserts a range of values from another thread-safe list at a specific index
    procedure InsertRange(Index: Integer; const Collection: specialize IThreadSafeList<T>); overload;

    // Deletes a range of items starting from a specific index
    procedure DeleteRange(AIndex, ACount: Integer);

    // Search operations
    // Checks if the list contains a specific value
    function Contains(const Value: T): Boolean;

    // Finds the index of an item starting from a specific index
    // Parameters:
    //   Item: The item to search for
    //   StartIndex: The index to start searching from
    // Returns:
    //   The index of the first occurrence of the item if found; otherwise, -1
    // Notes:
    //   - StartIndex must be within bounds (0 to Count-1)
    //   - The search uses the comparer function provided at creation
    function IndexOfItem(const Item: T; StartIndex: Integer): Integer; overload;

    // Finds the index of an item starting from a specific index and within a count
    function IndexOfItem(const Item: T; StartIndex, ACount: Integer): Integer; overload;

    // Finds the last index of an item in the list
    function LastIndexOf(const Item: T): Integer; overload;

    // Finds the last index of an item starting from a specific index
    function LastIndexOf(const Item: T; StartIndex: Integer): Integer; overload;

    // Finds the last index of an item starting from a specific index and within a count
    // Parameters:
    //   Item: The item to search for
    //   StartIndex: The index to start searching from (backwards)
    //   ACount: The maximum number of elements to search through
    // Returns:
    //   The index of the last occurrence of the item if found; otherwise, -1
    // Notes:
    //   - StartIndex and ACount are adjusted if they exceed bounds
    //   - The search uses the comparer function provided at creation
    function LastIndexOf(const Item: T; StartIndex, ACount: Integer): Integer; overload;

    // Additional utility methods
    // Inserts an item at a specific index
    procedure Insert(Index: Integer; const Item: T);

    // Exchanges two items at specified indices
    procedure Exchange(Index1, Index2: Integer);

    // Moves an item from one index to another in the list
    // Parameters:
    //   CurIndex: The current index of the item to move
    //   NewIndex: The target index where the item should be moved to
    // Notes:
    //   - Both indices must be within bounds (0 to Count-1)
    //   - The operation is thread-safe
    //   - The sorted status will be set to False after moving
    procedure MoveItem(CurIndex, NewIndex: Integer);

    // Reverses the order of items in the list
    procedure Reverse;

    // Extracts an item from the list and returns it
    // Parameters:
    //   Item: The item to find and extract from the list
    // Returns:
    //   The extracted item
    // Raises:
    //   EArgumentOutOfRangeException if the item is not found
    function Extract(const Item: T): T;

    // Extracts an item at a specific index
    // Parameters:
    //   Index: The index of the item to extract
    // Returns:
    //   The extracted item
    function ExtractAt(Index: Integer): T;

    // Trims excess capacity from the list
    procedure TrimExcess;
  end;

// Basic comparers declarations
function IntegerComparer(const A, B: Integer): Integer;
function StringComparer(const A, B: string): Integer;
function BooleanComparer(const A, B: Boolean): Integer;
function RealComparer(const A, B: Real): Integer;

implementation

// Basic comparers implementation
function IntegerComparer(const A, B: Integer): Integer;
begin
  // Safe comparison: A - B overflows when A=MaxInt and B<0
  if A < B then Result := -1
  else if A > B then Result := 1
  else Result := 0;
end;

function StringComparer(const A, B: string): Integer;
begin
  Result := CompareStr(A, B);
end;

function BooleanComparer(const A, B: Boolean): Integer;
begin
  Result := Ord(A) - Ord(B);
end;

function RealComparer(const A, B: Real): Integer;
begin
  if A < B then
    Result := -1
  else if A > B then
    Result := 1
  else
    Result := 0;
end;

{ TThreadSafeList }

constructor TThreadSafeList.Create(AComparer: specialize TComparer<T>);
begin
  Create(AComparer, DEFAULT_INITIAL_CAPACITY);  // v0.8: Delegate to overloaded constructor with default capacity
end;

constructor TThreadSafeList.Create(AComparer: specialize TComparer<T>; AInitialCapacity: Integer);
begin
  inherited Create;
  if not Assigned(AComparer) then
    raise Exception.Create(ERR_COMPARER_REQUIRED);

  FLock := TRecursiveCriticalSection.Create; // Re-entrant lock for this instance
  FComparer := AComparer;                // Assign the comparer function
  FCount := 0;                           // Initialize item count

  // v0.8: Use provided capacity hint or default to minimum
  if AInitialCapacity < MIN_CAPACITY then
    AInitialCapacity := MIN_CAPACITY;     // Minimum reasonable capacity
  FCapacity := AInitialCapacity;         // Set initial capacity
  SetLength(FList, FCapacity);           // Pre-allocate buffer to reduce early resizes
  FSorted := True;                       // Initially, the list is considered sorted
  FSortAscending := True;                // Empty lists use ascending as their default direction
end;

destructor TThreadSafeList.Destroy;
begin
  FLock.Free;                            // Free the critical section
  inherited;
end;

procedure TThreadSafeList.Grow;
begin
  // Publish the new capacity only after allocation succeeds.
  if FCapacity = 0 then
    InternalSetCapacity(DEFAULT_INITIAL_CAPACITY)
  else if FCapacity < SMALL_LIST_THRESHOLD then
    InternalSetCapacity(FCapacity * GROWTH_FACTOR_DOUBLE)
  else
    InternalSetCapacity(FCapacity + FCapacity div GROWTH_FACTOR_LARGE_DENOMINATOR);
end;

procedure TThreadSafeList.QuickSort(Left, Right: Integer; Ascending: Boolean);
var
  I, J: Integer;
  P, Temp: T;
begin
  if Right <= Left then Exit;              // Base case: segment size <= 1

  I := Left;
  J := Right;
  P := FList[Left + (Right - Left) div 2];        // Choose the pivot element

  repeat
    if Ascending then
    begin
      while FComparer(FList[I], P) < 0 do Inc(I);    // Find element >= pivot
      while FComparer(FList[J], P) > 0 do Dec(J);    // Find element <= pivot
    end else
    begin
      while FComparer(FList[I], P) > 0 do Inc(I);    // For descending order
      while FComparer(FList[J], P) < 0 do Dec(J);
    end;

    if I <= J then
    begin
      Temp := FList[I];                              // Swap elements
      FList[I] := FList[J];
      FList[J] := Temp;
      Inc(I);
      Dec(J);
    end;
  until I > J;

  if Left < J then QuickSort(Left, J, Ascending);     // Recursively sort left partition
  if I < Right then QuickSort(I, Right, Ascending);   // Recursively sort right partition
end;

function TThreadSafeList.InOrder(const Left, Right: T): Boolean;
begin
  if FSortAscending then
    Result := FComparer(Left, Right) <= 0
  else
    Result := FComparer(Left, Right) >= 0;
end;

procedure TThreadSafeList.InternalAppend(const Item: T);
begin
  // Compare before committing. A failed callback leaves the prefix searchable.
  if FSorted and (FCount > 0) then
    FSorted := InOrder(FList[FCount - 1], Item);
  FList[FCount] := Item;
  Inc(FCount);
end;

function TThreadSafeList.Add(const Item: T): Integer;
begin
  FLock.Acquire;
  try
    if FCount = FCapacity then
      Grow;
    Result := FCount;
    InternalAppend(Item);
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeList.Delete(Index: Integer);
begin
  FLock.Acquire;                                       // Enter critical section
  try
    InternalDelete(Index);
  finally
    FLock.Release;                                     // Exit critical section
  end;
end;

function TThreadSafeList.IndexOf(const Item: T): Integer;
begin
  FLock.Acquire;                                       // Enter critical section
  try
    Result := InternalIndexOf(Item);
  finally
    FLock.Release;                                     // Exit critical section
  end;
end;

function TThreadSafeList.First: T;
begin
  FLock.Acquire;                                       // Enter critical section
  try
    if FCount = 0 then
      raise EListError.Create(ERR_LIST_EMPTY);
    Result := FList[0];                                // Return the first item
  finally
    FLock.Release;                                     // Exit critical section
  end;
end;

function TThreadSafeList.Last: T;
begin
  FLock.Acquire;                                       // Enter critical section
  try
    if FCount = 0 then
      raise EListError.Create(ERR_LIST_EMPTY);
    Result := FList[FCount - 1];                       // Return the last item
  finally
    FLock.Release;                                     // Exit critical section
  end;
end;

procedure TThreadSafeList.Sort(Ascending: Boolean);
begin
  FLock.Acquire;
  try
    // QuickSort can swap elements before a comparer raises.
    FSorted := False;
    if FCount > 1 then
      QuickSort(0, FCount - 1, Ascending);
    FSortAscending := Ascending;
    FSorted := True;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeList.IsSorted: Boolean;
begin
  FLock.Acquire;                                       // Enter critical section
  try
    Result := FSorted;                                 // Return sorted status
  finally
    FLock.Release;                                     // Exit critical section
  end;
end;

function TThreadSafeList.Bound(const Item: T; AfterEquals: Boolean): Integer;
var
  Limit, Mid, Cmp: Integer;
begin
  if not FSorted then
    raise EInvalidOperation.Create(ERR_LIST_NOT_SORTED);
  // Half-open search. Never negate a comparator result (it can be Low(Integer)).
  Result := 0;
  Limit := FCount;
  while Result < Limit do
  begin
    Mid := Result + (Limit - Result) div 2;
    Cmp := FComparer(FList[Mid], Item);
    if (FSortAscending and (Cmp < 0)) or (not FSortAscending and (Cmp > 0))
       or (AfterEquals and (Cmp = 0)) then
      Result := Mid + 1
    else
      Limit := Mid;
  end;
end;

procedure TThreadSafeList.Interval(const MinValue, MaxValue: T; out Start, Size: Integer);
begin
  if FSortAscending then
  begin
    Start := Bound(MinValue, False);
    Size := Bound(MaxValue, True) - Start;
  end
  else
  begin
    Start := Bound(MaxValue, False);
    Size := Bound(MinValue, True) - Start;
  end;
  if Size < 0 then Size := 0;
end;

function TThreadSafeList.LowerBound(const Item: T): Integer;
begin
  FLock.Acquire;
  try
    Result := Bound(Item, False);
  finally
    FLock.Release;
  end;
end;

function TThreadSafeList.UpperBound(const Item: T): Integer;
begin
  FLock.Acquire;
  try
    Result := Bound(Item, True);
  finally
    FLock.Release;
  end;
end;

function TThreadSafeList.AddSorted(const Item: T): Integer;
begin
  FLock.Acquire;
  try
    Result := Bound(Item, True);
    InternalInsert(Result, Item);
  finally
    FLock.Release;
  end;
end;

function TThreadSafeList.CountBetween(const MinValue, MaxValue: T): Integer;
var
  Start: Integer;
begin
  FLock.Acquire;
  try
    Interval(MinValue, MaxValue, Start, Result);
  finally
    FLock.Release;
  end;
end;

function TThreadSafeList.CopyBetween(const MinValue, MaxValue: T): specialize TArray<T>;
var
  Start, Size, I: Integer;
begin
  Result := nil;
  FLock.Acquire;
  try
    Interval(MinValue, MaxValue, Start, Size);
    SetLength(Result, Size);
    for I := 0 to Size - 1 do
      Result[I] := FList[Start + I];
  finally
    FLock.Release;
  end;
end;

function TThreadSafeList.DeleteBetween(const MinValue, MaxValue: T): Integer;
var
  Start: Integer;
begin
  FLock.Acquire;
  try
    Interval(MinValue, MaxValue, Start, Result);
    InternalDeleteRange(Start, Result);
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeList.Replace(Index: Integer; const Item: T);
begin
  FLock.Acquire;
  try
    RaiseIfOutOfBounds(Index);
    if FSorted then
      FSorted := ((Index = 0) or InOrder(FList[Index - 1], Item)) and
                 ((Index = FCount - 1) or InOrder(Item, FList[Index + 1]));
    FList[Index] := Item;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeList.GetItem(Index: Integer): T;
begin
  FLock.Acquire;                                       // Enter critical section
  try
    if (Index < 0) or (Index >= FCount) then
      raise EArgumentOutOfRangeException.Create(ERR_INDEX_OUT_OF_BOUNDS);
    Result := FList[Index];                            // Retrieve the item
  finally
    FLock.Release;                                     // Exit critical section
  end;
end;

procedure TThreadSafeList.SetItem(Index: Integer; const Value: T);
begin
  Replace(Index, Value);                               // Delegate to Replace method
end;

{ TThreadSafeList.TEnumerator }

constructor TThreadSafeList.TEnumerator.Create(AList: specialize TThreadSafeList<T>);
begin
  inherited Create;
  FList := AList;
  FLockToken := FList.Lock;                             // Acquire a lock token for safe enumeration
  FIndex := -1;                                         // Initialize enumerator index
end;

destructor TThreadSafeList.TEnumerator.Destroy;
begin
  FLockToken := nil;                                    // Release the lock token
  inherited;
end;

function TThreadSafeList.TEnumerator.MoveNext: Boolean;
begin
  Inc(FIndex);                                          // Move to the next index
  if FIndex < FList.FCount then
  begin
    FCurrent := FList.FList[FIndex];                    // Retrieve the current item
    Result := True;                                     // Indicate that there is a next item
  end
  else
    Result := False;                                    // No more items
end;

function TThreadSafeList.TEnumerator.GetCurrent: T;
begin
  if FIndex < 0 then
    raise EInvalidOperation.Create(ERR_INVALID_ENUMERATOR_POSITION);
  Result := FCurrent;
end;

function TThreadSafeList.GetEnumerator: TEnumerator;
begin
  Result := TEnumerator.Create(Self);                     // Create and return an enumerator instance
end;

function TThreadSafeList.Lock: ILockToken;
begin
  Result := TLockToken.Create(FLock);                     // Create and return a lock token
end;

function TThreadSafeList.GetCount: Integer;
begin
  FLock.Acquire;                                           // Enter critical section
  try
    Result := FCount;                                      // Return the count
  finally
    FLock.Release;                                         // Exit critical section
  end;
end;

procedure TThreadSafeList.Clear;
begin
  FLock.Acquire;                                          // Enter critical section
  try
    SetLength(FList, 0);                                  // Clear the internal array
    FCount := 0;                                          // Reset count
    FCapacity := 0;                                       // Reset capacity
    FSorted := True;                                      // Reset sorted status
    FSortAscending := True;                               // Reset the default sort direction
  finally
    FLock.Release;                                        // Exit critical section
  end;
end;

function TThreadSafeList.IsEmpty: Boolean;
begin
  FLock.Acquire;                                           // Enter critical section
  try
    Result := FCount = 0;                                  // Check if the list is empty
  finally
    FLock.Release;                                         // Exit critical section
  end;
end;

{ TThreadSafeList implementation - Part 1: Capacity and Array Operations }

function TThreadSafeList.GetCapacity: Integer;
begin
  FLock.Acquire;                                           // Enter critical section
  try
    Result := FCapacity;                                   // Return current capacity
  finally
    FLock.Release;                                         // Exit critical section
  end;
end;

// Internal: resize without acquiring the lock. Caller must hold FLock.
procedure TThreadSafeList.InternalSetCapacity(const Value: Integer);
begin
  if Value < FCount then
    raise EArgumentOutOfRangeException.Create(ERR_CAPACITY_LESS_THAN_COUNT);
  if Value <> FCapacity then
  begin
    SetLength(FList, Value);
    FCapacity := Value;
  end;
end;

// Internal: delete element at Index without acquiring the lock. Caller must hold FLock.
procedure TThreadSafeList.InternalDelete(Index: Integer);
var
  I: Integer;
begin
  if (Index < 0) or (Index >= FCount) then
    raise EArgumentOutOfRangeException.Create(ERR_INDEX_OUT_OF_BOUNDS);
  for I := Index to FCount - 2 do
    FList[I] := FList[I + 1];
  FList[FCount - 1] := Default(T);  // clear last slot to release managed-type references
  Dec(FCount);
end;

// Internal: find index of Item without acquiring the lock. Caller must hold FLock.
function TThreadSafeList.InternalIndexOf(const Item: T): Integer;
var
  I: Integer;
begin
  if FSorted then
    Result := InternalBinarySearch(Item)
  else
  begin
    Result := -1;
    for I := 0 to FCount - 1 do
      if FComparer(FList[I], Item) = 0 then
      begin
        Result := I;
        Break;
      end;
  end;
end;

// Internal: direction-aware binary search on a sorted list.
// Caller must hold FLock and FSorted must be True.
function TThreadSafeList.InternalBinarySearch(const Item: T): Integer;
var
  Lo, Hi, Mid, Cmp: Integer;
begin
  Result := -1;
  Lo := 0;
  Hi := FCount - 1;
  while Lo <= Hi do
  begin
    Mid := Lo + (Hi - Lo) shr 1;
    Cmp := FComparer(FList[Mid], Item);
    if Cmp = 0 then
    begin
      Result := Mid;
      Hi := Mid - 1;
    end
    else if (FSortAscending and (Cmp < 0)) or
            ((not FSortAscending) and (Cmp > 0)) then
      Lo := Mid + 1
    else
      Hi := Mid - 1;
  end;
end;

procedure TThreadSafeList.SetCapacity(const Value: Integer);
begin
  FLock.Acquire;                                           // Enter critical section
  try
    InternalSetCapacity(Value);
  finally
    FLock.Release;                                         // Exit critical section
  end;
end;

function TThreadSafeList.ToArray: specialize TArray<T>;
var
  I: Integer;
begin
  FLock.Acquire;                                           // Enter critical section
  try
    Result := nil;
    SetLength(Result, FCount);
    // Element-wise assignment so managed types (string, interface, etc.)
    // have their reference counts updated correctly.
    for I := 0 to FCount - 1 do
      Result[I] := FList[I];
  finally
    FLock.Release;                                         // Exit critical section
  end;
end;

procedure TThreadSafeList.FromArray(const Values: array of T);
var
  NewCount, I: Integer;
begin
  FLock.Acquire;                                            // Enter critical section
  try
    NewCount := Length(Values);
    if NewCount > FCapacity then
      InternalSetCapacity(NewCount);                        // Use internal helper — lock already held
    // Element-wise assignment for managed-type safety
    for I := 0 to NewCount - 1 do
      FList[I] := Values[I];
    // Clear any leftover slots to release managed-type references
    for I := NewCount to FCount - 1 do
      FList[I] := Default(T);
    FCount := NewCount;
    FSorted := False;
  finally
    FLock.Release;                                          // Exit critical section
  end;
end;

{ Range Operations }

procedure TThreadSafeList.AddRange(const Values: array of T);
var
  I, NewCount, RequiredCapacity: Integer;
begin
  if Length(Values) = 0 then
    Exit;                                          // Nothing to add

  FLock.Acquire;                                   // Enter critical section
  try
    NewCount := FCount + Length(Values);

    // v0.8: Pre-allocate capacity if needed to avoid multiple resizes
    if NewCount > FCapacity then
    begin
      RequiredCapacity := NewCount;
      // Round up to avoid immediate regrowth
      if RequiredCapacity < SMALL_LIST_THRESHOLD then
        RequiredCapacity := ((RequiredCapacity + (ARRAY_ALIGNMENT - 1)) div ARRAY_ALIGNMENT) * ARRAY_ALIGNMENT  // Round to nearest alignment
      else
        RequiredCapacity := ((RequiredCapacity * GROWTH_FACTOR_LARGE_NUMERATOR) div GROWTH_FACTOR_LARGE_DENOMINATOR);  // 50% extra buffer
      InternalSetCapacity(RequiredCapacity);   // Use internal helper — lock already held
    end;

    for I := 0 to High(Values) do
      InternalAppend(Values[I]);
  finally
    FLock.Release;                                 // Exit critical section
  end;
end;

procedure TThreadSafeList.AddRange(const Collection: specialize IThreadSafeList<T>);
var
  SourceArray: specialize TItemArray<T>;
begin
  if Collection = nil then
    Exit;                                           // Exit if the collection is nil

  // Get array from source collection
  SourceArray := Collection.ToArray;
  AddRange(SourceArray);                            // Add the range from the array
end;

procedure TThreadSafeList.InsertRange(Index: Integer; const Values: array of T);
var
  InsertCount, J, K: Integer;
begin
  FLock.Acquire;                                           // Enter critical section
  try
    if (Index < 0) or (Index > FCount) then
      raise EArgumentOutOfRangeException.Create(ERR_INDEX_OUT_OF_BOUNDS);

    InsertCount := Length(Values);
    if InsertCount = 0 then
      Exit;                                                 // Nothing to insert

    // Ensure capacity — use internal helper, lock already held
    if FCount + InsertCount > FCapacity then
      InternalSetCapacity(FCount + InsertCount);

    // Shift existing items right to make room.
    // Iterate from the end to avoid overwriting elements before they are moved.
    // Element-wise for managed-type safety (reference counts must be maintained).
    if Index < FCount then
      for J := FCount - 1 downto Index do
        FList[J + InsertCount] := FList[J];

    // Copy new items — element-wise for managed-type safety
    for K := 0 to InsertCount - 1 do
      FList[Index + K] := Values[K];
    Inc(FCount, InsertCount);                               // Update the count
    FSorted := False;                                       // List is no longer sorted
  finally
    FLock.Release;                                          // Exit critical section
  end;
end;

procedure TThreadSafeList.InsertRange(Index: Integer; const Collection: specialize IThreadSafeList<T>);
var
  SourceArray: specialize TItemArray<T>;
begin
  if Collection = nil then
    Exit;                                                  // Exit if the collection is nil

  SourceArray := Collection.ToArray;
  InsertRange(Index, SourceArray);                         // Insert the range from the array
end;

procedure TThreadSafeList.InternalDeleteRange(AIndex, ACount: Integer);
var
  I: Integer;
begin
  if (AIndex < 0) or (ACount < 0) or (AIndex > FCount) or (ACount > FCount - AIndex) then
    raise EArgumentOutOfRangeException.Create(ERR_INVALID_INDEX_OR_COUNT);
  if ACount = 0 then Exit;
  for I := AIndex to FCount - ACount - 1 do
    FList[I] := FList[I + ACount];
  for I := FCount - ACount to FCount - 1 do
    FList[I] := Default(T);
  Dec(FCount, ACount);
end;

procedure TThreadSafeList.DeleteRange(AIndex, ACount: Integer);
begin
  FLock.Acquire;
  try
    InternalDeleteRange(AIndex, ACount);
  finally
    FLock.Release;
  end;
end;

{ TThreadSafeList implementation - Part 2: Search Operations }

function TThreadSafeList.Contains(const Value: T): Boolean;
begin
  Result := IndexOf(Value) >= 0;                           // Check if the item exists in the list
end;

function TThreadSafeList.IndexOfItem(const Item: T; StartIndex: Integer): Integer;
begin
  // Let the locked overload clamp the range to the current count.
  Result := IndexOfItem(Item, StartIndex, High(Integer));
end;

function TThreadSafeList.IndexOfItem(const Item: T; StartIndex, ACount: Integer): Integer;
var
  I: Integer;
begin
  FLock.Acquire;
  try
    if (StartIndex < 0) or (StartIndex >= FCount) or (ACount <= 0) then
      Exit(-1);
    ACount := Min(ACount, FCount - StartIndex);
    for I := StartIndex to StartIndex + ACount - 1 do
      if FComparer(FList[I], Item) = 0 then
        Exit(I);
    Result := -1;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeList.LastIndexOf(const Item: T): Integer;
begin
  Result := LastIndexOf(Item, High(Integer), High(Integer));
end;

function TThreadSafeList.LastIndexOf(const Item: T; StartIndex: Integer): Integer;
begin
  Result := LastIndexOf(Item, StartIndex, High(Integer));
end;

function TThreadSafeList.LastIndexOf(const Item: T; StartIndex, ACount: Integer): Integer;
var
  I: Integer;
begin
  FLock.Acquire;
  try
    if (FCount = 0) or (StartIndex < 0) or (ACount <= 0) then
      Exit(-1);
    StartIndex := Min(StartIndex, FCount - 1);
    ACount := Min(ACount, StartIndex + 1);
    for I := StartIndex downto StartIndex - ACount + 1 do
      if FComparer(FList[I], Item) = 0 then
        Exit(I);
    Result := -1;
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeList.MoveItem(CurIndex, NewIndex: Integer);
var
  Item: T;
  I: Integer;
begin
  FLock.Acquire;                                               // Enter critical section
  try
    if (CurIndex < 0) or (CurIndex >= FCount) or
       (NewIndex < 0) or (NewIndex >= FCount) then
      raise EArgumentOutOfRangeException.Create(ERR_INDEX_OUT_OF_BOUNDS);

    if CurIndex <> NewIndex then
    begin
      Item := FList[CurIndex];                                 // Store the item to move
      // Element-wise shift for managed-type safety
      if NewIndex < CurIndex then
      begin
        for I := CurIndex downto NewIndex + 1 do
          FList[I] := FList[I - 1];
      end
      else
      begin
        for I := CurIndex to NewIndex - 1 do
          FList[I] := FList[I + 1];
      end;
      FList[NewIndex] := Item;                                  // Place the item at the new index
      FSorted := False;                                         // List is no longer sorted
    end;
  finally
    FLock.Release;                                              // Exit critical section
  end;
end;

{ TThreadSafeList implementation - Additional methods }

procedure TThreadSafeList.RaiseIfOutOfBounds(Index: Integer);
begin
  if (Index < 0) or (Index >= FCount) then
    raise EArgumentOutOfRangeException.Create(ERR_INDEX_OUT_OF_BOUNDS);   // Raise exception for invalid index
end;

procedure TThreadSafeList.InternalInsert(Index: Integer; const Item: T);
var
  I: Integer;
begin
  if (Index < 0) or (Index > FCount) then
    raise EArgumentOutOfRangeException.Create(ERR_INDEX_OUT_OF_BOUNDS);
  if FCount = FCapacity then Grow;
  for I := FCount - 1 downto Index do
    FList[I + 1] := FList[I];
  FList[Index] := Item;
  Inc(FCount);
end;

procedure TThreadSafeList.Insert(Index: Integer; const Item: T);
begin
  FLock.Acquire;
  try
    InternalInsert(Index, Item);
    FSorted := False;
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeList.Exchange(Index1, Index2: Integer);
var
  Temp: T;
begin
  FLock.Acquire;                                               // Enter critical section
  try
    RaiseIfOutOfBounds(Index1);                                // Validate first index
    RaiseIfOutOfBounds(Index2);                                // Validate second index

    if Index1 <> Index2 then
    begin
      Temp := FList[Index1];                                   // Swap the items
      FList[Index1] := FList[Index2];
      FList[Index2] := Temp;
      FSorted := False;                                       // List is no longer sorted
    end;
  finally
    FLock.Release;                                               // Exit critical section
  end;
end;

procedure TThreadSafeList.Reverse;
var
  I: Integer;
  Temp: T;
begin
  FLock.Acquire;                                               // Enter critical section
  try
    // Swap elements from both ends towards the center
    for I := 0 to (FCount div 2) - 1 do
    begin
      Temp := FList[I];
      FList[I] := FList[FCount - 1 - I];
      FList[FCount - 1 - I] := Temp;
    end;
    FSorted := False;                                         // List is no longer sorted
  finally
    FLock.Release;                                            // Exit critical section
  end;
end;

function TThreadSafeList.Extract(const Item: T): T;
var
  Index: Integer;
begin
  FLock.Acquire;                                               // Enter critical section
  try
    Index := InternalIndexOf(Item);                            // Use internal helper — lock already held
    if Index = -1 then
      raise EArgumentOutOfRangeException.Create(ERR_ITEM_NOT_FOUND);
    Result := FList[Index];
    InternalDelete(Index);                                     // Use internal helper — lock already held
  finally
    FLock.Release;                                             // Exit critical section
  end;
end;

function TThreadSafeList.ExtractAt(Index: Integer): T;
begin
  FLock.Acquire;                                               // Enter critical section
  try
    RaiseIfOutOfBounds(Index);
    Result := FList[Index];
    InternalDelete(Index);                                     // Use internal helper — lock already held
  finally
    FLock.Release;                                             // Exit critical section
  end;
end;

procedure TThreadSafeList.TrimExcess;
begin
  FLock.Acquire;                                               // Enter critical section
  try
    if FCount < FCapacity then
      InternalSetCapacity(FCount);                             // Use internal helper — lock already held
  finally
    FLock.Release;                                             // Exit critical section
  end;
end;

end.
 
