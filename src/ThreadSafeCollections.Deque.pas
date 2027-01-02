unit ThreadSafeCollections.Deque;

{$mode ObjFPC}{$H+}
{$modeswitch ADVANCEDRECORDS}

interface

uses
  Classes, SysUtils, SyncObjs, ThreadSafeCollections.Interfaces,
  ThreadSafeCollections.ErrorMessages;

type

  // Logical item I lives at (FHead + I) and (FCapacity - 1).
  // FCount distinguishes a full buffer from an empty one when the ends meet.
  generic TThreadSafeDeque<T> = class(TInterfacedObject, specialize IThreadSafeDeque<T>)
  private
    const
      DEFAULT_INITIAL_CAPACITY = 16;  // Default number of elements to allocate initially

  private
    type TBatchAction = (baPeek, baPop, baPopUpTo);
  private
    FLock: TRecursiveCriticalSection;  // Re-entrant lock; see ThreadSafeCollections.Interfaces
    FBuffer: array of T;          // v0.8: Circular array buffer for storing elements
    FHead: Integer;               // v0.8: Index of the first element (front)
    FTail: Integer;               // v0.8: Index where next element will be added at back
    FCount: Integer;              // Tracks the current number of elements in the deque
    FCapacity: Integer;           // v0.8: Current capacity of the circular buffer

    // Caller holds FLock. Resizing linearizes a wrapped buffer in one pass.
    procedure ResizeBuffer(Required: Int64);
    function ReadBatch(Amount: Integer; FromBack: Boolean; Action: TBatchAction;
      out Items: specialize TArray<T>): Integer;

    {
      Retrieves the current number of elements in the deque in a thread-safe manner.
      Utilizes the critical section to prevent race conditions during access.
    }
    function GetCount: Integer;
    function GetCapacity: Integer;

  public
    type
      {
        TEnumerator provides the functionality to iterate over the elements of the deque.
        It ensures that the deque remains in a consistent state during enumeration by locking it.
      }
      TEnumerator = class
      private
        FDeque: TThreadSafeDeque;     // Reference to the deque being enumerated
        FCurrentIndex: Integer;       // v0.8: Current index in the iteration
        FCurrent: T;                  // Holds the current value of type T during iteration
        FLockToken: ILockToken;       // Manages the lock to ensure thread safety throughout enumeration

        {
          Retrieves the current element in the enumeration.
        }
        function GetCurrent: T;
      public
        {
          Initializes the enumerator with a reference to the deque.
          Acquires a lock to ensure the deque remains unchanged during iteration.
        }
        constructor Create(ADeque: TThreadSafeDeque);

        {
          Cleans up resources used by the enumerator.
          Ensures that the lock is released when the enumerator is destroyed.
        }
        destructor Destroy; override;

        {
          Advances the enumerator to the next element in the deque.
        }
        function MoveNext: Boolean;

        {
          Provides read-only access to the current element in the enumeration.
        }
        property Current: T read GetCurrent;
      end;

    {
      Constructs a new instance of TThreadSafeDeque with default capacity.
    }
    constructor Create;

    {
      v0.8: Constructs a new instance with specified initial capacity.
      Parameters:
        AInitialCapacity: Initial size of the circular buffer (will be power of 2)
    }
    constructor Create(AInitialCapacity: Integer);

    {
      Destroys the deque instance.
      Ensures that all resources are properly freed.
    }
    destructor Destroy; override;

    {
      Adds an item to the front of the deque.
      This operation is thread-safe and can be performed concurrently by multiple threads.
    }
    procedure PushFront(const AItem: T);

    {
      Adds an item to the back of the deque.
      This operation is thread-safe and can be performed concurrently by multiple threads.
    }
    procedure PushBack(const AItem: T);

    {
      Removes and returns the item at the front of the deque.
      Ensures thread safety by locking the deque during the operation.
    }
    function PopFront: T;

    {
      Attempts to remove the item from the front of the deque without raising an exception if the deque is empty.
    }
    function TryPopFront(out AValue: T): Boolean;

    {
      Removes and returns the item at the back of the deque.
      Ensures thread safety by locking the deque during the operation.
    }
    function PopBack: T;

    {
      Attempts to remove the item from the back of the deque without raising an exception if the deque is empty.
    }
    function TryPopBack(out AValue: T): Boolean;

    // Remove at most Maximum items in pop order and return the number taken.
    function PopFrontUpTo(Maximum: Integer; out Items: specialize TArray<T>): Integer;
    function PopBackUpTo(Maximum: Integer; out Items: specialize TArray<T>): Integer;

    // Inspect exactly Amount items in pop order without consuming them.
    function TryPeekFrontBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;
    function TryPeekBackBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;

    // In repeated pop order. Insufficient items leave the deque intact.
    function TryPopFrontBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;
    function TryPopBackBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;

    {
      Retrieves the item at the front of the deque without removing it.
      Ensures thread safety by locking the deque during the operation.
    }
    function PeekFront: T;

    {
      Attempts to retrieve the item at the front of the deque without removing it and without raising an exception.
    }
    function TryPeekFront(out AValue: T): Boolean;

    {
      Retrieves the item at the back of the deque without removing it.
      Ensures thread safety by locking the deque during the operation.
    }
    function PeekBack: T;

    {
      Attempts to retrieve the item at the back of the deque without removing it and without raising an exception.
    }
    function TryPeekBack(out AValue: T): Boolean;

    {
      Removes all elements from the deque, effectively resetting it to an empty state.
      Ensures thread safety by locking the deque during the operation.
    }
    procedure Clear;

    {
      Provides read-only access to the number of elements currently in the deque.
      This property is thread-safe and reflects the real-time count of elements.
    }
    property Count: Integer read GetCount;

    {
      Creates and returns an enumerator for iterating over the deque's elements.
      The enumerator maintains thread safety by locking the deque during enumeration.
    }
    function GetEnumerator: TEnumerator;

    {
      Acquires an exclusive lock on the deque for the calling thread.
      The lock is re-entrant for the same thread, so public methods may be
      called while a token is held; other threads are mutually excluded.
      The returned ILockToken automatically releases the lock when it goes out
      of scope, ensuring that locks are properly managed even if exceptions
      occur.
    }
    function Lock: ILockToken;

    {
      Checks whether the deque contains any elements.
    }
    function IsEmpty: Boolean;

    {
      Converts all elements of the deque into a dynamic array.
      This is useful for scenarios where array-based operations or interoperability is required.
      Ensures thread safety by locking the deque during the conversion process.
    }
    function ToArray: specialize TArray<T>;

    {
      Copies the elements of the deque into a provided array starting at a specified index.
      Ensures that the destination array has sufficient capacity to hold the copied elements.
    }
    procedure CopyTo(var AArray: array of T; AStartIndex: Integer = 0);

    {
      Adds a range of items to the back of the deque in a single operation.
      This method enhances performance by reducing the overhead of multiple individual push operations.
    }
    procedure PushRangeBack(const AItems: array of T);

    {
      Adds a range of items to the front of the deque in a single operation.
      This method enhances performance by reducing the overhead of multiple individual push operations.
    }
    procedure PushRangeFront(const AItems: array of T);

    // Reserve total slots without changing the logical order or shrinking.
    procedure EnsureCapacity(Minimum: Integer);
    // Shrink to the smallest supported power of two that fits Count.
    procedure TrimExcess;
    property Capacity: Integer read GetCapacity;
  end;

implementation

{ TThreadSafeDeque }

constructor TThreadSafeDeque.Create;
begin
  Create(DEFAULT_INITIAL_CAPACITY);  // v0.8: Default to reasonable initial capacity
end;

constructor TThreadSafeDeque.Create(AInitialCapacity: Integer);
begin
  inherited Create;
  FLock := TRecursiveCriticalSection.Create;
  FCapacity := RoundedCollectionCapacity(AInitialCapacity);
  SetLength(FBuffer, FCapacity);
  FHead := 0;
  FTail := 0;
  FCount := 0;
end;

destructor TThreadSafeDeque.Destroy;
begin
  // The dynamic array finalizes its elements even if construction failed.
  FLock.Free;
  inherited Destroy;
end;

procedure TThreadSafeDeque.ResizeBuffer(Required: Int64);
var
  NewCapacity, I, Idx: Integer;
  NewBuffer: array of T;
begin
  NewCapacity := RoundedCollectionCapacity(Required);
  SetLength(NewBuffer, NewCapacity);

  // Copy elements in order from old buffer to new buffer
  for I := 0 to FCount - 1 do
  begin
    Idx := (FHead + I) and (FCapacity - 1);  // Efficient modulo for power of 2
    NewBuffer[I] := FBuffer[Idx];
  end;

  FBuffer := NewBuffer;
  FCapacity := NewCapacity;
  FHead := 0;
  // Shrinking to a full buffer makes the next insertion point wrap.
  FTail := FCount and (FCapacity - 1);
end;

function TThreadSafeDeque.GetCapacity: Integer;
begin
  FLock.Acquire;
  try
    Result := FCapacity;
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeDeque.EnsureCapacity(Minimum: Integer);
begin
  if Minimum < 0 then
    raise EArgumentOutOfRangeException.Create('Capacity cannot be negative');
  FLock.Acquire;
  try
    if Minimum > FCapacity then ResizeBuffer(Minimum);
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeDeque.TrimExcess;
begin
  FLock.Acquire;
  try
    if RoundedCollectionCapacity(FCount) < FCapacity then
      ResizeBuffer(FCount);
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeDeque.PushFront(const AItem: T);
begin
  FLock.Acquire;
  try
    if FCount = FCapacity then
      ResizeBuffer(FCount + 1);

    // v0.8: Decrement head with wraparound
    FHead := (FHead - 1 + FCapacity) and (FCapacity - 1);
    FBuffer[FHead] := AItem;
    Inc(FCount);
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeDeque.PushBack(const AItem: T);
begin
  FLock.Acquire;
  try
    if FCount = FCapacity then
      ResizeBuffer(FCount + 1);

    // v0.8: Add at tail and increment with wraparound
    FBuffer[FTail] := AItem;
    FTail := (FTail + 1) and (FCapacity - 1);
    Inc(FCount);
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDeque.ReadBatch(Amount: Integer; FromBack: Boolean; Action: TBatchAction;
  out Items: specialize TArray<T>): Integer;
var
  I, Start, Step, Pos, Mask, Span: Integer;
begin
  Items := nil;
  if Amount < 0 then raise EArgumentOutOfRangeException.Create(ERR_INVALID_INDEX_OR_COUNT);
  if Amount = 0 then Exit(0);
  FLock.Acquire;
  try
    // Only an exact request can fail for shortage. Zero is a valid count.
    if Amount > FCount then
    begin
      if Action <> baPopUpTo then Exit(-1);
      Amount := FCount;
      if Amount = 0 then Exit(0);
    end;
    SetLength(Items, Amount);
    Mask := FCapacity - 1;
    // Integer slots hold no references. Copy the two possible ring spans
    // directly and leave retired slots outside the logical range.
    if (GetTypeKind(T) = tkInteger) and not FromBack then
    begin
      Span := FCapacity - FHead;
      if Span > Amount then Span := Amount;
      Move(FBuffer[FHead], Items[0], SizeInt(Span) * SizeOf(T));
      if Span < Amount then
        Move(FBuffer[0], Items[Span], SizeInt(Amount - Span) * SizeOf(T));
      if Action <> baPeek then
      begin
        FHead := (FHead + Amount) and Mask;
        Dec(FCount, Amount);
      end;
      Exit(Amount);
    end;
    if FromBack then
    begin
      Start := (FTail - 1) and Mask;
      Step := -1;
    end
    else
    begin
      Start := FHead;
      Step := 1;
    end;
    // Copy the entire batch before clearing any managed references.
    Pos := Start;
    for I := 0 to Amount - 1 do
    begin
      Items[I] := FBuffer[Pos];
      Pos := (Pos + Step) and Mask;
    end;
    if Action = baPeek then Exit(Amount);
    Pos := Start;
    for I := 0 to Amount - 1 do
    begin
      FBuffer[Pos] := Default(T);
      Pos := (Pos + Step) and Mask;
    end;
    if FromBack then FTail := (FTail - Amount) and Mask
    else FHead := Pos;
    Dec(FCount, Amount);
    Result := Amount;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDeque.PopFrontUpTo(Maximum: Integer; out Items: specialize TArray<T>): Integer;
begin
  Result := ReadBatch(Maximum, False, baPopUpTo, Items);
end;

function TThreadSafeDeque.TryPeekFrontBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;
begin
  Result := ReadBatch(Amount, False, baPeek, Items) >= 0;
end;

function TThreadSafeDeque.TryPopFrontBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;
begin
  Result := ReadBatch(Amount, False, baPop, Items) >= 0;
end;

function TThreadSafeDeque.PopBackUpTo(Maximum: Integer; out Items: specialize TArray<T>): Integer;
begin
  Result := ReadBatch(Maximum, True, baPopUpTo, Items);
end;

function TThreadSafeDeque.TryPeekBackBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;
begin
  Result := ReadBatch(Amount, True, baPeek, Items) >= 0;
end;

function TThreadSafeDeque.TryPopBackBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;
begin
  Result := ReadBatch(Amount, True, baPop, Items) >= 0;
end;

function TThreadSafeDeque.TryPopFront(out AValue: T): Boolean;
begin
  Result := False;
  FLock.Acquire;
  try
    if FCount > 0 then
    begin
      // v0.8: Get item at head and increment with wraparound
      AValue := FBuffer[FHead];
      FBuffer[FHead] := Default(T);
      FHead := (FHead + 1) and (FCapacity - 1);
      Dec(FCount);
      Result := True;
    end;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDeque.PopFront: T;
begin
  if not TryPopFront(Result) then
    raise EListError.Create(ERR_DEQUE_EMPTY);
end;

function TThreadSafeDeque.TryPopBack(out AValue: T): Boolean;
begin
  Result := False;
  FLock.Acquire;
  try
    if FCount > 0 then
    begin
      // v0.8: Decrement tail with wraparound and get item
      FTail := (FTail - 1 + FCapacity) and (FCapacity - 1);
      AValue := FBuffer[FTail];
      FBuffer[FTail] := Default(T);
      Dec(FCount);
      Result := True;
    end;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDeque.PopBack: T;
begin
  if not TryPopBack(Result) then
    raise EListError.Create(ERR_DEQUE_EMPTY);
end;

function TThreadSafeDeque.TryPeekFront(out AValue: T): Boolean;
begin
  Result := False;
  FLock.Acquire;
  try
    if FCount > 0 then
    begin
      AValue := FBuffer[FHead];
      Result := True;
    end;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDeque.PeekFront: T;
begin
  if not TryPeekFront(Result) then
    raise EListError.Create(ERR_DEQUE_EMPTY);
end;

function TThreadSafeDeque.TryPeekBack(out AValue: T): Boolean;
var
  BackIdx: Integer;
begin
  Result := False;
  FLock.Acquire;
  try
    if FCount > 0 then
    begin
      BackIdx := (FTail - 1 + FCapacity) and (FCapacity - 1);
      AValue := FBuffer[BackIdx];
      Result := True;
    end;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDeque.PeekBack: T;
begin
  if not TryPeekBack(Result) then
    raise EListError.Create(ERR_DEQUE_EMPTY);
end;

procedure TThreadSafeDeque.Clear;
var
  I: Integer;
begin
  FLock.Acquire;
  try
    // Reset all slots to Default(T) via element-wise assignment so that managed
    // types (string, interface, dynamic array, etc.) have their reference counts
    // decremented correctly. FillChar must not be used here because it bypasses
    // the reference-counting mechanism and would cause memory leaks or double-frees.
    for I := 0 to FCapacity - 1 do
      FBuffer[I] := Default(T);
    FHead := 0;
    FTail := 0;
    FCount := 0;
  finally
    FLock.Release;
  end;
end;

{ TThreadSafeDeque.TEnumerator }

constructor TThreadSafeDeque.TEnumerator.Create(ADeque: TThreadSafeDeque);
begin
  inherited Create;
  FDeque := ADeque;
  FLockToken := FDeque.Lock;
  FCurrentIndex := -1;
end;

destructor TThreadSafeDeque.TEnumerator.Destroy;
begin
  FLockToken := nil;
  inherited;
end;

function TThreadSafeDeque.TEnumerator.MoveNext: Boolean;
var
  Idx: Integer;
begin
  Inc(FCurrentIndex);
  Result := FCurrentIndex < FDeque.FCount;

  if Result then
  begin
    // v0.8: Calculate actual buffer index using circular array logic
    Idx := (FDeque.FHead + FCurrentIndex) and (FDeque.FCapacity - 1);
    FCurrent := FDeque.FBuffer[Idx];
  end;
end;

function TThreadSafeDeque.TEnumerator.GetCurrent: T;
begin
  if FCurrentIndex < 0 then
    raise EInvalidOperation.Create(ERR_INVALID_ENUMERATOR_POSITION);
  Result := FCurrent;
end;

function TThreadSafeDeque.GetEnumerator: TEnumerator;
begin
  Result := TEnumerator.Create(Self);
end;

function TThreadSafeDeque.Lock: ILockToken;
begin
  Result := TLockToken.Create(FLock);
end;

function TThreadSafeDeque.IsEmpty: Boolean;
begin
  FLock.Acquire;
  try
    Result := FCount = 0;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDeque.ToArray: specialize TArray<T>;
var
  I, Idx: Integer;
begin
  FLock.Acquire;
  try
    Result := nil;
    SetLength(Result, FCount);
    for I := 0 to FCount - 1 do
    begin
      Idx := (FHead + I) and (FCapacity - 1);
      Result[I] := FBuffer[Idx];
    end;
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeDeque.CopyTo(var AArray: array of T; AStartIndex: Integer = 0);
var
  I, Idx: Integer;
begin
  if AStartIndex < 0 then
    raise EArgumentOutOfRangeException.Create(ERR_START_INDEX_NEGATIVE);

  FLock.Acquire;
  try
    if Length(AArray) - AStartIndex < FCount then
      raise EArgumentException.Create(ERR_ARRAY_TOO_SMALL);

    for I := 0 to FCount - 1 do
    begin
      Idx := (FHead + I) and (FCapacity - 1);
      AArray[AStartIndex + I] := FBuffer[Idx];
    end;
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeDeque.PushRangeBack(const AItems: array of T);
var
  I, Span: Integer;
begin
  if Length(AItems) = 0 then
    Exit;

  FLock.Acquire;
  try
    if Int64(FCount) + Length(AItems) > FCapacity then
      ResizeBuffer(Int64(FCount) + Length(AItems));

    // Publish the new tail once after copying both spans. Keep typed
    // assignment for managed elements and records with copy operators.
    if GetTypeKind(T) = tkInteger then
    begin
      Span := FCapacity - FTail;
      if Span > Length(AItems) then Span := Length(AItems);
      Move(AItems[0], FBuffer[FTail], SizeInt(Span) * SizeOf(T));
      if Span < Length(AItems) then
        Move(AItems[Span], FBuffer[0], (Length(AItems) - Span) * SizeOf(T));
      FTail := (FTail + Length(AItems)) and (FCapacity - 1);
      Inc(FCount, Length(AItems));
      Exit;
    end;

    for I := Low(AItems) to High(AItems) do
    begin
      FBuffer[FTail] := AItems[I];
      FTail := (FTail + 1) and (FCapacity - 1);
      Inc(FCount);
    end;
  finally
    FLock.Release;
  end;
end;

procedure TThreadSafeDeque.PushRangeFront(const AItems: array of T);
var
  I: Integer;
begin
  if Length(AItems) = 0 then
    Exit;

  FLock.Acquire;
  try
    if Int64(FCount) + Length(AItems) > FCapacity then
      ResizeBuffer(Int64(FCount) + Length(AItems));

    // Push in forward order — each push prepends, making it the new front element
    for I := Low(AItems) to High(AItems) do
    begin
      FHead := (FHead - 1 + FCapacity) and (FCapacity - 1);
      FBuffer[FHead] := AItems[I];
      Inc(FCount);
    end;
  finally
    FLock.Release;
  end;
end;

function TThreadSafeDeque.GetCount: Integer;
begin
  FLock.Acquire;
  try
    Result := FCount;
  finally
    FLock.Release;
  end;
end;

end.
