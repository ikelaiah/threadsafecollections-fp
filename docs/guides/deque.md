# ThreadSafeCollections.Deque Documentation

[Documentation home](../index.md) · [Project README](../../README.md) ·
[API cheat sheet](../start/cheat-sheet.md)

**Audience:** application developers and contributors who need the deque API,
behavior, complexity notes, and implementation boundaries.

`TThreadSafeDeque<T>` is a generic double-ended queue protected by one `TRecursiveCriticalSection` per deque instance.

The current implementation lives in `src/ThreadSafeCollections.Deque.pas`.

Use [atomic batch processing](atomic-batches.md) to remove an exact
number of items under one lock. Back batches return the last item first.

## Bounded batch pops

A worker can handle up to three jobs. The queue holds five. An exact
request for three succeeds once, then fails with two jobs still waiting.
If the worker can use a smaller group, call `PopFrontUpTo(3, Items)`.
On successive calls with no other workers it gets three jobs, then two,
then zero. The return value always equals the length of the output array.

| Starting queue | Call | Items returned | Remaining |
|---|---|---|---|
| 1, 2, 3, 4, 5 | `PopFrontUpTo(3, Items)` | 1, 2, 3 | 4, 5 |
| 1, 2, 3, 4, 5 | `PopBackUpTo(3, Items)` | 5, 4, 3 | 1, 2 |
| 1, 2 | `PopBackUpTo(3, Items)` | 2, 1 | empty |

Use the concrete Deque and `specialize TArray<T>` in ObjFPC mode.
The [working example](../../examples/documentation/DrainBatch.pas)
drains a queue after its producers finish.

- **Choose the guarantee.** Use `TryPopFrontBatch` or `TryPopBackBatch`
  when taking a short group would be a mistake. Use the bounded calls to
  accept any available work up to a limit. Neither waits for new items.
  A zero result from a positive limit means the queue was empty during
  that call. A live producer can enqueue more work immediately afterwards.
- **Bounds.** A zero maximum returns zero and clears the output. A negative
  maximum raises `EArgumentOutOfRangeException`. A large positive maximum
  allocates only for the actual number returned. Capacity stays unchanged.
- **Concurrency.** Reading `Count` and then popping in a separate call
  leaves time for a second consumer to take the jobs. The bounded call
  selects the smaller of the maximum and current count under the same
  lock it holds through copying and removal.
- **Ownership.** The ring traversal copies every selected value before
  clearing the first slot. If a copy raises, the deque stays intact.
  Discard the output on exception. Copy hooks must avoid re-entry and
  cleanup must never raise. Object references follow normal Pascal rules.

Taking K items costs O(K) time and output space. Longer groups hold the
lock longer. The [drain comparison](../../benchmarks/deque-drain/README.md)
shows why avoiding a separate lock token matters more with small groups.
For a single item, use `TryPopFront` or `TryPopBack` to avoid an array.

## Batch previews

A monitor wants to show the next five jobs in a long queue. Calling
`PeekFront` five times can show the same job five times. Calling
`ToArray` copies every pending job. The concrete Deque can instead copy
exactly five items in one operation with `TryPeekFrontBatch(5, Items)`.

Declare `Items: specialize TArray<string>` for a string deque in ObjFPC
mode. The [runnable example](../../examples/documentation/PreviewBatch.pas)
starts with `[build, test, publish]` from front to back.

| Operation | Result | Items left |
|---|---|---:|
| `TryPeekFrontBatch(2, Items)` | build, test | 3 |
| `TryPeekBackBatch(2, Items)` | publish, test | 3 |
| `TryPopFrontBatch(2, Items)` | build, test | 1 |

- A shortage returns false with an empty array. Zero succeeds with an
  empty array. A negative amount raises `EArgumentOutOfRangeException`.
- The deque holds its lock through the size check and all copies. Both
  methods leave order, count and capacity unchanged. **A preview reserves
  nothing.** Another worker can pop or push before your next call. Use
  the values returned by the successful claim when processing jobs.
  If a decision depends on those exact items, hold a `Lock` token across
  preview and claim and keep the decision short.
- The output owns its array storage. Object references still point to
  the same objects. Copy hooks must avoid re-entry. If copying raises,
  the deque stays intact. Discard the output on exception.

A preview copies the requested elements. A pop also advances the matching
end and releases any managed references held by the removed slots.
For FPC's `tkInteger` types, front batch reads and `PushRangeBack`
use at most two contiguous copies, splitting at the buffer boundary.
A front batch pop can leave old integer bytes outside the active range
until overwritten. Removing data does not guarantee erasure.
Other types and reverse traversal use element-wise assignment.
See the [concurrent FIFO study](../../benchmarks/concurrency/README.md).

Copying fewer managed values also reduces reference-count work.
The [snapshot comparison](../../benchmarks/deque-peeks/README.md)
shows when this matters. Prefer `ToArray` for a complete snapshot.
Passing a separately read `Count` to a preview can race with a writer.

## Start with a working example

Build [all examples](../project/building.md#building-all-examples), then run
`SimpleDeque` from `example-bin/`. Its source demonstrates `PushFront`,
`PushBack`, `TryPopFront`, and `TryPopBack` before the reference material below.

## Dependencies

- Free Pascal 3.2.2 is verified; newer compatible releases are expected but are
  not tested by this repository
- `SyncObjs`
- `ThreadSafeCollections.Interfaces`
- `ThreadSafeCollections.ErrorMessages`

## Storage Model

The front sits at `FHead`. The next back insertion goes to `FTail`. Both
indices wrap around at the end of the array. When they meet, `Count` tells
you whether the deque is empty or full.

```pascal
Queue.PushRangeBack(['B', 'C', 'D', 'E']);
Queue.PopFront;      // Remove B.
Queue.PushBack('F'); // Reuse slot 0.
Queue.PushBack('G'); // Grow before appending.
```

![A full deque stores F before C in memory. Growing copies C, D, E, F in logical order and appends G.](../assets/deque-growth.svg)

Start with `Create(4)` to reproduce this layout. After the final push,
`PeekFront` returns C and `PeekBack` returns G. The next back insertion
will use slot 5.

All push operations use the same `Grow` helper. It copies items once in
logical order, even if a batch needs several doublings. A power-of-two
capacity lets the iterator wrap with a bit mask.

## Construction

```pascal
constructor Create;
constructor Create(AInitialCapacity: Integer);
```

Use [`EnsureCapacity(Minimum)`](capacity.md) to grow the buffer ahead of a
known burst. It preserves front-to-back order even when the ring wraps.
Read `Capacity` on the concrete class to see the current slot count.
Call [`TrimExcess`](memory.md) to shrink the ring while preserving order.
A separate read of `Count` may see a later state unless you hold a lock token.

`Create` uses default capacity 16. `Create(AInitialCapacity)` rounds up to the next power of two and uses at least 4.

```pascal
var
  Deque: specialize TThreadSafeDeque<Integer>;
begin
  Deque := specialize TThreadSafeDeque<Integer>.Create(1000);
  try
    Deque.PushBack(1);
    Deque.PushFront(2);
  finally
    Deque.Free;
  end;
end;
```

## Public API

Core operations:

```pascal
procedure PushFront(const AItem: T);
procedure PushBack(const AItem: T);
function PopFront: T;
function PopBack: T;
function PeekFront: T;
function PeekBack: T;
procedure Clear;
```

Safe operations:

```pascal
function TryPopFront(out AValue: T): Boolean;
function TryPopBack(out AValue: T): Boolean;
function PopFrontUpTo(Maximum: Integer; out Items: specialize TArray<T>): Integer;
function PopBackUpTo(Maximum: Integer; out Items: specialize TArray<T>): Integer;
function TryPeekFrontBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;
function TryPeekBackBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;
function TryPopFrontBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;
function TryPopBackBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean;
function TryPeekFront(out AValue: T): Boolean;
function TryPeekBack(out AValue: T): Boolean;
```

Array and bulk operations:

```pascal
function ToArray: specialize TArray<T>;
procedure CopyTo(var AArray: array of T; AStartIndex: Integer = 0);
procedure PushRangeBack(const AItems: array of T);
procedure PushRangeFront(const AItems: array of T);
```

Other operations:

```pascal
property Count: Integer read GetCount;
function IsEmpty: Boolean;
function GetEnumerator: TEnumerator;
function Lock: ILockToken;
```

There is no `Contains` method in the current deque API.

## Thread Safety

Use `TryPopFront` to check and remove in one operation. If another worker
empties the deque first, you get `False`. A [lock token](lock-tokens.md)
lets one thread group several public calls on the same deque.

## Iteration

The enumerator holds an `ILockToken` for the full enumeration:

```pascal
constructor TThreadSafeDeque.TEnumerator.Create(ADeque: TThreadSafeDeque);
begin
  inherited Create;
  FDeque := ADeque;
  FLockToken := FDeque.Lock;
  FCurrentIndex := -1;
end;
```

`MoveNext` maps the logical iteration index to the circular buffer:

```pascal
Idx := (FDeque.FHead + FCurrentIndex) and (FDeque.FCapacity - 1);
FCurrent := FDeque.FBuffer[Idx];
```

During a `for..in` loop, other threads accessing this deque wait until the enumerator is destroyed.

## Bulk Operation Ordering

`PushRangeBack` appends values in input order.

`PushRangeFront` loops forward and prepends each value. That means the last value in the input array becomes the front element:

```pascal
Deque.PushRangeFront([1, 2, 3]);
// Logical front-to-back order starts with 3, then 2, then 1.
```

To keep the input order at the front, prepend items from last to first.

## Clear and Managed Types

Both pop operations reset the vacated slot to `Default(T)` so the buffer releases its reference immediately.

`Clear` assigns `Default(T)` to every buffer slot from `0` to `FCapacity - 1`, then resets `FHead`, `FTail`, and `FCount`.

This is intentional. It releases references for managed types such as `string`, interfaces, and dynamic arrays. It also means `Clear` is O(capacity), not O(1).

## Complexity

| Operation | Complexity |
|---|---|
| `PushFront`, `PushBack` | O(1) amortized, O(n) when growing |
| `PopFront`, `PopBack` | O(1) |
| `TryPopFront`, `TryPopBack` | O(1) |
| `PopFrontUpTo`, `PopBackUpTo` | O(K) for K items taken, O(1) when empty |
| `TryPeekFrontBatch`, `TryPeekBackBatch`, `TryPopFrontBatch`, `TryPopBackBatch` | O(Amount) on success, O(1) for shortage |
| `PeekFront`, `PeekBack` | O(1) |
| `TryPeekFront`, `TryPeekBack` | O(1) |
| `Count`, `IsEmpty` | O(1) |
| `EnsureCapacity` | O(new capacity) on growth, O(1) otherwise |
| `Clear`, `TrimExcess` | O(capacity) worst case |
| `ToArray`, `CopyTo` | O(n) |
| `PushRangeBack`, `PushRangeFront` | O(n + existing items copied if resize is needed) |
| Iteration | O(n) |

## Notes and Limitations

- One exclusive lock protects the whole deque; there are no reader/writer locks.
- Iteration blocks other threads on this instance until the `for..in` loop finishes.
- The deque does not shrink automatically after `Clear`.
- There is no random access by index.
- There are no search, `Contains`, or bulk remove operations.
- The deque does not own or automatically free class instances stored as values.
- There is no `DEBUG_LOGGING` constant or runtime debug logging switch in this unit.
