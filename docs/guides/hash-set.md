# ThreadSafeCollections.HashSet Documentation

See [atomic workflows](thread-safety-and-iteration.md#atomic-workflows) for the v1.1.0 concrete methods.

[Documentation home](../index.md) · [Project README](../../README.md) ·
[API cheat sheet](../start/cheat-sheet.md)

**Audience:** application developers and contributors who need the hash-set API,
behavior, complexity notes, hashing rules, and implementation boundaries.

`TThreadSafeHashSet<T>` is a generic hash set protected by one `TRecursiveCriticalSection` per set instance.

The current implementation lives in `src/ThreadSafeCollections.HashSet.pas`.

## Start with a working example

Build [all examples](../project/building.md#building-all-examples), then run
`SimpleHashSet` from `example-bin/`. Its
[source](../../examples/SimpleHashSet/SimpleHashSet.lpr) demonstrates built-in
integer and string set types, membership, removal, and uniqueness. Continue with
[HashSetClientDemo](../../examples/HashSetClientDemo/HashSetClientDemo.lpr) for a
custom value type and bulk/set operations.

## Claim a batch

Both concrete set types expose
`TryTakeBatch(Amount: Integer; out Items: specialize TArray<T>): Boolean`.
Use it for an exact number of arbitrary members. If there are too few,
the call returns false with an empty array and removes nothing. Single
and batch takes resume the scan from a remembered bucket. Never rely on
selection order. See [atomic batch processing](atomic-batches.md).

After a burst, both concrete forms offer [`Compact`](memory.md) to release
spare entry blocks. This may change the order of subsequent takes.

## Striped sets

Starting in v1.2.0, use `TStripedHashSetInteger` or `TStripedHashSetString`
when several workers frequently access different keys. Both implement the
existing `IThreadSafeHashSet<T>` interface. No compiler flag is needed.
[Run the example](recipes.md#claim-jobs-from-a-striped-set) or
[compare measured workloads](../../benchmarks/scaling/README.md).

Choose the original set for small or mostly single-threaded collections,
frequent counts or whole-set operations, callbacks requiring serialization,
or code that depends on writers waiting throughout enumeration.

For a worked example, see [Lock striping in depth](lock-striping.md).

### Routing and synchronization

Each instance owns 16 independent sets. The top four bits of the 32-bit
hash select a partition. Low bits select the bucket inside that partition.
The optional initial capacity (default 256) is a total bucket hint. It is
rounded up to a power of two, divided among partitions, with a minimum
of four buckets per partition. Each partition allocates entries and grows
independently. Small sets pay extra space for the partition structures.

| Operation | Locking and cost |
|---|---|
| `Contains`, `TryGetValue`, `Add`, `Remove`, `Toggle` | One partition. Expected O(1) with well-distributed hashes, excluding hash cost. Growth can visit every entry in that partition. |
| `IsEmpty`, `HasAtLeast(N)` | [Exact threshold checks](lock-striping.md#exact-threshold-checks) stop once the locked stripes contain enough entries. |
| `Count`, `Lock` | Acquire all 16 locks in increasing order. Count is exact at one instant. |
| `TryTake`, `TryTakeBatch` | Lock stripes in order until enough members are protected. A shortage requires every stripe. |
| [`EnsureCapacity`](capacity.md) | Acquire all locks. Split the entry target evenly. Skew can force later growth. |
| [`Compact`](memory.md) | Acquire all locks. Pack entries and shrink buckets one partition at a time. |
| `Clear` | Acquire all locks. May visit all buckets. |
| `ToArray`, `for..in` | Acquire all locks for the copy, then release them. O(n) extra space. Traversal includes scanning the bucket arrays. |
| `AddRange`, `RemoveRange`, union, intersection and difference | Copy a collection source first. Hold all destination locks during the change. Intersection indexes the source using destination equality before taking the locks. |
| `Overlaps`, `SetEquals` | Compare a snapshot with the other set. Equality requires both comparers to agree. No joint snapshot of two sets is promised. |

A lock token excludes other threads from all partitions. Release it on
the acquiring thread before destroying the set. The owner can call set
methods and nest tokens. Release order for partitions is descending.
Avoid holding a token while acquiring another collection's locks. The
lock policy provides mutual exclusion without FIFO ordering or a bound
on waiting time. A busy partition can delay a whole-set operation.

A loop sees a shallow snapshot. Workers can change the live set while the
loop runs. Recheck with `Remove` if you must claim an item. An outer token
still holds the locks. No operation extends the lifetime of raw objects.
Stop all workers before destroying the set.

### Custom keys

Construct `specialize TStripedHashSet<T>` with equality and hash functions
in that order. Use deterministic, thread-safe callbacks. Equal keys must
hash identically. Spread the high bits as well as the low bits. A hash
that returns only small integers routes everything to one partition.

Single-key routing can call the hash function before a lock is acquired.
Callbacks can run concurrently and must never reenter the set, wait for
a worker needing it or acquire locks in conflicting order. This also applies
to managed-value finalizers. Keep keys immutable while stored. A callback
exception propagates and releases acquired locks. A bulk update can retain
items changed before the exception. Prefer the original class when these
restrictions do not fit.

## Dependencies

- Free Pascal 3.2.2 is verified; newer compatible releases are expected but are
  not tested by this repository
- `SyncObjs`
- `HashFunctions`
- `TypInfo`
- `ThreadSafeCollections.Interfaces`
- `ThreadSafeCollections.ErrorMessages`

## Public Types

```pascal
generic THashSetEqualityComparer<T> = function(const A, B: T): Boolean;
generic TEqualityComparer<T> = function(const A, B: T): Boolean;
generic THashFunction<T> = function(const Value: T): Cardinal;
```

`THashSetEqualityComparer<T>` is the constructor's comparer type and the
**recommended name**. The original `TEqualityComparer<T>` name is
retained as a legacy alias with the same signature and stays accepted by the
constructor (kept for source compatibility); the distinct internal name avoids
a Free Pascal late-specialization collision with `Generics.Defaults.TEqualityComparer<T>`.
Prefer `THashSetEqualityComparer<T>` in new code, especially in units that also
import `Generics.Defaults` or `Generics.Collections`.

Supply both callbacks to the generic constructor. A missing comparer or hash
function raises an exception at construction. Equal values must produce the
same hash.

Specialized classes:

```pascal
TThreadSafeHashSetInteger;
TThreadSafeHashSetString;
TThreadSafeHashSetBoolean;
TThreadSafeHashSetReal;
```

Primitive comparer/hash helpers:

```pascal
function IntegerEquals(const A, B: Integer): Boolean;
function StringEquals(const A, B: string): Boolean;
function BooleanEquals(const A, B: Boolean): Boolean;
function RealEquals(const A, B: Real): Boolean;

function IntegerHash(const Value: Integer): Cardinal;
function StringHash(const Value: string): Cardinal;
function BooleanHash(const Value: Boolean): Cardinal;
function RealHash(const Value: Real): Cardinal;
```

## Storage Model

The set uses separate chaining:

```pascal
FBuckets: array of PEntry;

TEntry = record
  Value: T;
  Hash: Cardinal;
  Next: PEntry;
end;
```

Entries are allocated by a slab allocator:

```pascal
ENTRY_BLOCK_SIZE = 256;
```

Freed entries are recycled through a freelist. The allocator has no lock of its own; callers must hold the set lock.

## Construction

Generic constructor:

```pascal
constructor Create(
  AEqualityComparer: specialize THashSetEqualityComparer<T>;
  AHashFunction: specialize THashFunction<T>;
  AInitialCapacity: Integer = INITIAL_BUCKET_COUNT);
```

Specialized constructors:

```pascal
constructor TThreadSafeHashSetInteger.Create(AInitialCapacity: Integer = INITIAL_BUCKET_COUNT);
constructor TThreadSafeHashSetString.Create(AInitialCapacity: Integer = INITIAL_BUCKET_COUNT);
constructor TThreadSafeHashSetString.Create(
  AHashFunction: specialize THashFunction<string>;
  AInitialCapacity: Integer = INITIAL_BUCKET_COUNT);
constructor TThreadSafeHashSetBoolean.Create(AInitialCapacity: Integer = INITIAL_BUCKET_COUNT);
constructor TThreadSafeHashSetReal.Create(AInitialCapacity: Integer = INITIAL_BUCKET_COUNT);
```

Use the specialized classes for common primitive types. Use the generic class with explicit equality and hash functions for custom types.

```pascal
type
  TPoint = record
    X: Integer;
    Y: Integer;
  end;

function PointEquals(const A, B: TPoint): Boolean;
begin
  Result := (A.X = B.X) and (A.Y = B.Y);
end;

function PointHash(const Value: TPoint): Cardinal;
begin
  Result := MultiplicativeHash(Cardinal(Value.X xor Value.Y));
end;

var
  Points: specialize TThreadSafeHashSet<TPoint>;
  P: TPoint;
begin
  Points := specialize TThreadSafeHashSet<TPoint>.Create(@PointEquals, @PointHash);
  try
    P.X := 1;
    P.Y := 1;
    Points.Add(P);
  finally
    Points.Free;
  end;
end;
```

## Public API

Core operations:

```pascal
function Add(const Item: T): Boolean;
function Remove(const Item: T): Boolean;
function Contains(const Item: T): Boolean;
procedure Clear;
property Count: Integer read GetCount;
function IsEmpty: Boolean;
```

Array and bulk operations:

```pascal
function ToArray: specialize TArray<T>;
procedure AddRange(const Items: array of T);
procedure AddRange(const Collection: specialize IThreadSafeHashSet<T>);
function RemoveRange(const Items: array of T): Integer;
function RemoveRange(const Collection: specialize IThreadSafeHashSet<T>): Integer;
```

Set operations:

```pascal
function TryGetValue(const Item: T; out Value: T): Boolean;
procedure IntersectWith(const Collection: specialize IThreadSafeHashSet<T>);
procedure UnionWith(const Collection: specialize IThreadSafeHashSet<T>);
procedure ExceptWith(const Collection: specialize IThreadSafeHashSet<T>);
function Overlaps(const Collection: specialize IThreadSafeHashSet<T>): Boolean;
function SetEquals(const Collection: specialize IThreadSafeHashSet<T>): Boolean;
```

Iteration and locking:

```pascal
function GetEnumerator: TEnumerator;
function Lock: ILockToken;
```

## Thread Safety

Most public operations acquire `FLock` directly and release it in `finally`.

Private helpers such as `InternalAdd` and `InternalRemove` assume the caller already holds `FLock`.

The thread holding a [lock token](lock-tokens.md) may call public methods
on the same set. For bulk operations, let the method take its own snapshot.
It finishes reading the source before locking the destination, so opposite
transfers do not need to hold both locks at once.

## Iteration

The original `TThreadSafeHashSet<T>` enumerator holds an `ILockToken` for the full enumeration:

```pascal
constructor TThreadSafeHashSet.TEnumerator.Create(ASet: TThreadSafeHashSet);
begin
  inherited Create;
  FSet := ASet;
  FLockToken := FSet.Lock;
  FCurrentBucket := -1;
  FCurrentEntry := nil;
end;
```

During a `for..in` loop on the original set, other threads wait for the loop to finish.
A [striped set](#striped-sets) copies its members under all 16 locks,
then releases those locks before the loop body. Changes after the copy
are absent from that snapshot. An outer manual token still blocks writers.

## Set Operations and Snapshots

`IntersectWith` snapshots the other collection with `ToArray` before acquiring this set's lock. That avoids the ABBA lock-order deadlock that would happen if two threads called `A.IntersectWith(B)` and `B.IntersectWith(A)`. It builds an array-backed hash index over that snapshot using this set's hash and equality functions, then performs average O(n+m) membership filtering without calling the source collection while the destination lock is held.

`AddRange`, `RemoveRange`, `ExceptWith` and `Overlaps` also snapshot the
other collection. Membership checks use the receiving set’s rules.

### Comparing sets with different comparers

`A.SetEquals(B)` requires equal counts and one-to-one matches. Both
comparers must accept each pair. A nil argument returns `False`.

| A ignores case | B respects case | Result in either direction |
|---|---|---|
| `a`, `b` | `a`, `b` | True |
| `a`, `b` | `A`, `b` | False. B distinguishes `a` from `A`. |
| `a`, `b` | `a`, `A` | False. Neither spelling matches `b`. |

The method snapshots A, then locks B while checking its count and finding
the stored value for each member of A. It releases B before checking those
pairs with A’s comparer. Each set contributes a consistent view, taken at
a different time. Concurrent writes can change the answer between calls.
Use external synchronization when both views must describe the same instant.

## Hashing

Specialized hash functions:

- `Integer`: multiplicative hash
- `string`: `XXHash32`
- `Boolean`: multiplicative hash of the Boolean value
- `Real` uses the full value without decimal rounding. Positive and negative
  zero represent one member, as do all NaNs. Positive and negative infinity
  remain distinct. For example, both `1.0` and `1.0000001` can be stored and
  retrieved, and hashing `1.0e20` needs no integer conversion.

The generic `TThreadSafeHashSet<T>` does not auto-select a hash function for arbitrary `T`; callers provide one.

## Load Factor and Resizing

Constants:

```pascal
INITIAL_BUCKET_COUNT = 16;
LOAD_FACTOR = 0.75;
ENTRY_BLOCK_SIZE = 256;
```

`CheckLoadFactor` resizes when `FCount / Length(FBuckets)` exceeds `LOAD_FACTOR`.

Both concrete forms offer [`EnsureCapacity`](capacity.md) for a total
entry count. Index growth uses cached hashes and can visit all old
buckets and entries. A resize resets the take cursor.

On the original set, `AddRange(const Items: array of T)` pre-calculates the required bucket count from the current count plus input length, then resizes once if needed.

The set does not shrink automatically after removals.

## Complexity

| Operation | Complexity |
|---|---|
| `Add`, `Remove`, `Contains`, `TryGetValue` | O(1) average, O(n) worst under collisions |
| `Clear` | O(n) |
| `ToArray`, iteration | O(n) |
| `AddRange(array)` | O(m) average, plus resize costs |
| `RemoveRange(array)` | O(m) average |
| `IntersectWith` | O(n + m) average after source snapshot; O(n * m) worst case under full hash collision |
| `UnionWith` | Delegates to `AddRange(Collection)` |
| `ExceptWith` | O(m) average after source snapshot |
| `Overlaps` | O(m) average after source snapshot |
| `SetEquals` | O(n) average time and O(n) temporary space for n members of the receiver |

## Usage Examples

```pascal
var
  Set: TThreadSafeHashSetInteger;
begin
  Set := TThreadSafeHashSetInteger.Create;
  try
    Set.Add(42);
    Set.Add(17);

    if Set.Contains(42) then
      WriteLn('Found 42');

    Set.Remove(17);
  finally
    Set.Free;
  end;
end;
```

```pascal
var
  SetA, SetB: TThreadSafeHashSetInteger;
begin
  SetA := TThreadSafeHashSetInteger.Create;
  SetB := TThreadSafeHashSetInteger.Create;
  try
    SetA.AddRange([1, 2, 3]);
    SetB.AddRange([2, 3, 4]);

    SetA.IntersectWith(SetB); // SetA contains 2 and 3.
  finally
    SetA.Free;
    SetB.Free;
  end;
end;
```

## Notes and Limitations

- One exclusive lock protects the whole set; there are no reader/writer locks.
- Iteration blocks other threads on this instance until the enumerator is destroyed.
- Ordering is bucket/chaining order and is not stable API.
- Heavy collisions degrade lookup operations to linear chain scans.
- The set does not own or automatically free class instances stored as values.
- There is no built-in serialization support.
- There is no `DEBUG_LOGGING` constant or runtime debug logging switch in this unit.
