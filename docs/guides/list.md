# ThreadSafeCollections.List Documentation

[Documentation home](../index.md) · [Project README](../../README.md) ·
[API cheat sheet](../start/cheat-sheet.md)

**Audience:** application developers and contributors who need the list API,
behavior, complexity notes, and implementation boundaries.

`TThreadSafeList<T>` is a generic dynamic-array list protected by one `TRecursiveCriticalSection` per list instance.

The current implementation lives in `src/ThreadSafeCollections.List.pas`.

## Start with a working example

Build and run [SimpleNumberList](../../examples/SimpleNumberList/SimpleNumberList.lpr)
using the [first-build commands](../project/building.md#first-build). It demonstrates
specialization, the required comparer, snapshots, duplicate searches and both sort directions.
Then return here for the complete API and behavior notes.

## Sorted operations

Starting in v1.3.0, keep a concrete `TThreadSafeList<T>` reference for the
six operations below. The interface stays unchanged. A new or cleared
list starts ascending. Call `Sort(False)` to choose descending order,
even on an empty list. After `FromArray`, positional insertion or any
edit that clears `IsSorted`, call `Sort` again. All six operations raise
`EInvalidOperation` when the order flag is false, even if the values look
ordered. They never silently sort.

For a descending list containing `91, 88, 88, 72` the following calls
each start with the same original values.

| Call | Result | Cost |
| --- | --- | --- |
| `LowerBound(88)` | 1, before the first tie | O(log n) |
| `UpperBound(88)` | 3, after the last tie | O(log n) |
| `AddSorted(88)` | Inserts at index 3 and returns 3 | O(n) worst case |
| `CountBetween(88, 91)` | 3 | O(log n) |
| `CopyBetween(88, 91)` | An independent array containing 91, 88, 88 | O(log n + k) for k results |
| `DeleteBetween(88, 91)` | Removes three entries and returns 3 | O(n) worst case |

Bounds are zero-based insertion positions in the active direction and can
equal `Count`. If the key is absent, both return the same position.
`AddSorted` preserves the order of existing ties. Sorting the full list
with `Sort` does not guarantee stable ties.

Intervals include both endpoints. Pass the smaller value first according
to the comparer, regardless of the list direction. Reversed endpoints
select nothing. A copy is shallow. Objects remain caller-owned, and
sort keys must remain stable. Use a consistent, non-reentrant comparer.
If comparison raises during one of these six operations, the list is
unchanged and the call releases its lock.

Each call holds the list lock for its full duration. Another thread can
move an item after a bound is returned. Use `AddSorted` for one atomic
insertion or hold a [token](lock-tokens.md) across dependent calls.
Array shifts and copies can delay writers. For repeated reads, process
a copied interval outside the lock.

[Run the scores example](../../examples/documentation/SortedScores.pas) ·
[Compare search costs](../../benchmarks/sorted-list/README.md)

## Dependencies

- Free Pascal 3.2.2 is verified; newer compatible releases are expected but are
  not tested by this repository
- `SyncObjs`
- `ThreadSafeCollections.Interfaces`
- `ThreadSafeCollections.ErrorMessages`

## Public Types

```pascal
generic TComparer<T> = function(const A, B: T): Integer;
generic TItemArray<T> = array of T;
```

Built-in comparers:

```pascal
function IntegerComparer(const A, B: Integer): Integer;
function StringComparer(const A, B: string): Integer;
function BooleanComparer(const A, B: Boolean): Integer;
function RealComparer(const A, B: Real): Integer;
```

## Construction

```pascal
constructor Create(AComparer: specialize TComparer<T>);
constructor Create(AComparer: specialize TComparer<T>; AInitialCapacity: Integer);
```

The comparer is required. Passing `nil` raises an exception with the message `Comparer must be provided`.

Default initial capacity is 16. Explicit initial capacity is rounded up to at least 4.

```pascal
var
  List: specialize TThreadSafeList<Integer>;
begin
  List := specialize TThreadSafeList<Integer>.Create(@IntegerComparer, 1000);
  try
    List.Add(42);
  finally
    List.Free;
  end;
end;
```

## Public API

Core operations:

```pascal
function Add(const Item: T): Integer;
procedure Delete(Index: Integer);
function IndexOf(const Item: T): Integer;
function First: T;
function Last: T;
procedure Sort(Ascending: Boolean = True);
function IsSorted: Boolean;
function LowerBound(const Item: T): Integer;
function UpperBound(const Item: T): Integer;
function AddSorted(const Item: T): Integer;
function CountBetween(const MinValue, MaxValue: T): Integer;
function CopyBetween(const MinValue, MaxValue: T): specialize TArray<T>;
function DeleteBetween(const MinValue, MaxValue: T): Integer;
procedure Replace(Index: Integer; const Item: T);
procedure Clear;
function IsEmpty: Boolean;
```

Indexed access:

```pascal
property Items[Index: Integer]: T read GetItem write SetItem; default;
property Count: Integer read GetCount;
property Capacity: Integer read GetCapacity write SetCapacity;
```

Array and range operations:

```pascal
function ToArray: specialize TArray<T>;
procedure FromArray(const Values: array of T);
procedure AddRange(const Values: array of T);
procedure AddRange(const Collection: specialize IThreadSafeList<T>);
procedure InsertRange(Index: Integer; const Values: array of T);
procedure InsertRange(Index: Integer; const Collection: specialize IThreadSafeList<T>);
procedure DeleteRange(AIndex, ACount: Integer);
```

Search and utility operations:

```pascal
function Contains(const Value: T): Boolean;
function IndexOfItem(const Item: T; StartIndex: Integer): Integer;
function IndexOfItem(const Item: T; StartIndex, ACount: Integer): Integer;
function LastIndexOf(const Item: T): Integer;
function LastIndexOf(const Item: T; StartIndex: Integer): Integer;
function LastIndexOf(const Item: T; StartIndex, ACount: Integer): Integer;
procedure Insert(Index: Integer; const Item: T);
procedure Exchange(Index1, Index2: Integer);
procedure MoveItem(CurIndex, NewIndex: Integer);
procedure Reverse;
function Extract(const Item: T): T;
function ExtractAt(Index: Integer): T;
procedure TrimExcess;
function Lock: ILockToken;
function GetEnumerator: TEnumerator;
```

## Thread Safety

The list synchronizes access to its storage. Use a [lock token](lock-tokens.md)
for a sequence of calls that must run together. A private helper such as
`InternalAppend` assumes its caller holds the lock. Both `Add` and `AddRange`
use this helper to apply the same ordering rules.

## Iteration

The enumerator holds an `ILockToken` for its entire lifetime:

```pascal
constructor TThreadSafeList.TEnumerator.Create(AList: specialize TThreadSafeList<T>);
begin
  inherited Create;
  FList := AList;
  FLockToken := FList.Lock;
  FIndex := -1;
end;
```

During a `for..in` loop, other threads attempting to mutate or read through public list methods must wait until enumeration ends.

```pascal
var
  Item: Integer;
begin
  for Item in List do
    WriteLn(Item);
end;
```

## Sorting and Searching

`Sort(True)` sorts ascending. `Sort(False)` sorts descending. `IsSorted` returns the current `FSorted` flag, while the private `FSortAscending` field records the active direction.

Current binary-search behavior:

- `IndexOf` calls `InternalIndexOf`.
- `Contains` calls `IndexOf`.
- `InternalIndexOf` uses `InternalBinarySearch` when `FSorted = True`.
- `IndexOfItem` overloads remain linear scans.
- `LastIndexOf` overloads remain linear scans.

`InternalBinarySearch` uses `FSortAscending` to select the correct comparison direction. It returns the first matching index for duplicate values in either direction. Appending or replacing an item preserves `FSorted` only when the new value respects the active sort direction.

### If a comparer raises

During an ordered append or replacement, the list checks the new neighbors
before writing the item. If that comparison raises, the edit does not take
effect. Earlier successful items in an `AddRange` remain.

`Sort` rearranges items in place. A failed comparison can leave them partly
reordered. `IsSorted` becomes false so subsequent searches scan linearly
until another successful sort. Keep comparers free of side effects.

### Search boundaries

`IndexOfItem` searches forward from the supplied index. `LastIndexOf` searches
backwards and clamps an oversized start to the last item. A negative start,
a nonpositive count or a missing item returns `-1`. Both methods limit the
scan to the available items while holding the lock.

## Capacity and Memory

Growth constants in the current code:

```pascal
DEFAULT_INITIAL_CAPACITY = 16;
MIN_CAPACITY = 4;
SMALL_LIST_THRESHOLD = 64;
GROWTH_FACTOR_DOUBLE = 2;
GROWTH_FACTOR_LARGE_NUMERATOR = 3;
GROWTH_FACTOR_LARGE_DENOMINATOR = 2;
```

Growth strategy:

- Capacity starts at 16 by default.
- Small lists double until the 64-item threshold.
- Larger lists grow by roughly 1.5x.
- `TrimExcess` shrinks capacity to `Count`.
- Assignments and shifts are element-wise so managed types such as `string` and interfaces keep correct reference counts.

## Complexity

| Operation | Complexity |
|---|---|
| `Add` | O(1) amortized, O(n) when growing |
| `Delete`, `Insert`, `DeleteRange`, `InsertRange` | O(n) due to shifting |
| `First`, `Last`, indexed get/set, `Count`, `IsEmpty` | O(1) |
| `Sort` | O(n log n) average |
| `IndexOf`, `Contains` unsorted | O(n) |
| `IndexOf`, `Contains` after `Sort(True)` or `Sort(False)` | O(log n) |
| `IndexOfItem`, `LastIndexOf` | O(n) |
| `ToArray`, `FromArray`, `Reverse`, `Clear` | O(n) |
| `TrimExcess` | O(n) when shrinking |

## Notes and Limitations

- One exclusive lock protects the entire list; there are no reader/writer locks.
- Iteration blocks other threads on this instance until the enumerator is destroyed.
- Avoid editing the list from the loop body. The enumerator walks live indices.
- Sorted search supports both ascending and descending comparer order.
- The list does not own or automatically free class instances stored as values.
- There is no `DEBUG_LOGGING` constant or runtime debug logging switch in this unit.
