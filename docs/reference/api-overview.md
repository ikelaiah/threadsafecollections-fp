# API Overview

The library ships four thread-safe collection families plus shared interface
forms. Each public method synchronizes access to the collection. The original classes default to one lock per instance. See [Thread-Safety and Iteration](../guides/thread-safety-and-iteration.md)
for the exact guarantees.

See [sorted List operations](../guides/list.md#sorted-operations) for the six v1.3.0 methods on the concrete class.

## Units

| Unit | Contents |
|---|---|
| `ThreadSafeCollections.List` | `TThreadSafeList<T>`, callback type and built-in comparers |
| `ThreadSafeCollections.Deque` | `TThreadSafeDeque<T>` |
| `ThreadSafeCollections.Dictionary` | `TThreadSafeDictionary<TKey, TValue>` and `TStripedDictionary<TKey, TValue>` |
| `ThreadSafeCollections.HashSet` | `TThreadSafeHashSet<T>`, `TStripedHashSet<T>` and specialized forms, callback types and helpers |
| `ThreadSafeCollections.Interfaces` | `ILockToken`, the shared collection interface, all four collection interfaces and snapshot aliases |
| `ThreadSafeCollections.ErrorMessages` | shared error-message constants |
| `HashFunctions` | hash primitives: `XXHash32`, `FNV1aHash`, `MultiplicativeHash`, `DefaultHash` |

See the [API freeze](api-freeze.md) for the compatibility policy and
complete declaration snapshot. The generated [cheat sheet](../start/cheat-sheet.md)
lists interface methods, complexity, constructors and selected concrete members.

## Public generic types

| Type | Element | Requires | Construct |
|---|---|---|---|
| `specialize TThreadSafeList<T>` | Elements | a comparer `specialize TComparer<T>` | `specialize TThreadSafeList<Integer>.Create(@IntegerComparer)` |
| `specialize TThreadSafeDeque<T>` | Elements | nothing | `specialize TThreadSafeDeque<Integer>.Create` |
| `specialize TThreadSafeDictionary<TKey, TValue>` | Key/value pairs | optional matching hash and equality callbacks | `specialize TThreadSafeDictionary<string, integer>.Create` |
| `specialize TThreadSafeHashSet<T>` | Unique elements | equality and hash functions | `TThreadSafeHashSetInteger.Create` |

See [striped sets](../guides/hash-set.md#striped-sets) for the optional
partitioned implementation, its constructors and snapshot semantics.

Generic classes implement matching interface forms, so a concrete instance can
be assigned to `IThreadSafeList<T>`, `IThreadSafeDeque<T>`, and so on. Interface
values are reference-counted by Free Pascal and are freed automatically.

## Shared interface

`IThreadSafeCollection<T>` declares the operations shared by the list, deque,
and hash set:

- `Count` (read-only), `IsEmpty`, `Clear`, `Lock`.

`IThreadSafeDictionary<TKey, TValue>` declares the dictionary surface directly
(interface inheritance is not used there because of the two generic
parameters).

## Support types

- `ILockToken` — an interface whose reference lifetime bounds a held lock; the
  underlying lock is re-entrant for the owning thread (v0.8.9). See
  [Lock Tokens (RAII)](../guides/lock-tokens.md).
- Array views for dictionary snapshots (declared in
  `ThreadSafeCollections.Interfaces`):
  - `TKeyArray<T>`, `TValueArray<T>`, `TPairArray<TKey, TValue>`.
- Hash/equality callbacks:
  - Dictionary: `THashFunction<T>`, `TEqualityComparison<T>`.
  - Hash set: `THashSetEqualityComparer<T>` (the recommended name; the legacy
    `TEqualityComparer<T>` alias from the HashSet unit remains accepted and is
    interchangeable, but can collide with `Generics.Defaults` in mixed programs),
    `THashFunction<T>`.
  - List: `specialize TComparer<T>` from `ThreadSafeCollections.List`.

## Planning capacity

Use [`EnsureCapacity`](../guides/capacity.md) with a target total on a
concrete Deque, Dictionary or HashSet. On striped tables the hint is
shared evenly. `BucketsForEntries` in `ThreadSafeCollections.Interfaces`
converts an entry count to a single table's bucket target.

## Reclaiming memory

Use `Compact` on the original or striped Dictionary and HashSet to
release unused entry blocks and trim buckets. The concrete Deque adds
read-only `Capacity` and `TrimExcess`. See [when to keep spare capacity](../guides/memory.md).

## Dictionary key batches

The concrete dictionaries expose `TryGetValues` and `TryRemoveBatch`
with ordered `TValueArray` results. Use `RemoveRange` for cleanup when
missing keys are acceptable. See [key batches](../guides/dictionary-batches.md).

## Deque batch previews

Use [TryPeekFrontBatch or TryPeekBackBatch](../guides/deque.md#batch-previews)
on the concrete Deque for a non-consuming view in pop order.

## Bounded batch pops

Use [PopFrontUpTo or PopBackUpTo](../guides/deque.md#bounded-batch-pops)
on the concrete Deque to remove up to a limit. Both return the number removed.

## Atomic batch claims

Use `TryPopFrontBatch` and `TryPopBackBatch` on the concrete Deque or
`TryTakeBatch` on either concrete HashSet. See the [size, order and
ownership rules](../guides/atomic-batches.md).

## Striped size checks

The concrete striped Dictionary and HashSet expose `HasAtLeast(Minimum: Integer): Boolean`
and `IsEmpty: Boolean`. See [threshold semantics](../guides/lock-striping.md#exact-threshold-checks).

## Dictionary surface

The interface, original class and [striped Dictionary](../guides/dictionary.md#striped-dictionary) expose a
read-only `Count` property. Only the original class exposes `First`, `Last`, `BucketCount`
and `ResizeBuckets`. These advanced members sit outside the v1.0 interface (see [Contracts & Limitations](contracts-and-limitations.md)).

## Built-in helpers

`ThreadSafeCollections.List` provides comparers for common element types:

```pascal
function IntegerComparer(const A, B: Integer): Integer;
function StringComparer(const A, B: string): Integer;
function BooleanComparer(const A, B: Boolean): Integer;
function RealComparer(const A, B: Real): Integer;
```

`ThreadSafeCollections.HashSet` provides hash and equality helpers for its
specialized classes (`IntegerHash`, `StringHash`, `RealHash`, and matching
equality functions). `HashFunctions` exposes the underlying hash primitives.

## Configuration decisions

Choices that affect behaviour (capacity, hash selection, equality) are
described in [Configuration](config.md). The exact behavioural contracts and
limitations are in [Contracts & Limitations](contracts-and-limitations.md), and
the differences between collections are summarized in the
[Feature Matrix](feature-matrix.md).