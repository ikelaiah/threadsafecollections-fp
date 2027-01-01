# Feature Matrix

A quick comparison of the four collections. Declaration-level detail lives in
the [API Overview](api-overview.md) and the generated
[Cheat Sheet](../start/cheat-sheet.md); behaviour lives in the
[collection guides](../guides/list.md).

| Feature | List | Deque | Dictionary | Hash Set |
|---|---|---|---|---|
| Element type | one (`T`) | one (`T`) | key + value | one (`T`, unique) |
| Required configuration | comparer | none | none (optional custom callbacks) | equality + hash |
| Constructor | `Create(Comparer)` or `Create(Comparer, Capacity)` | `Create` / `Create(Capacity)` | `Create` / `Create(Capacity)` / `Create(Hash, Equals)` | `Create(Equality, Hash)` or specialized |
| Indexed access | `Items[I]`, default | no | `Items[Key]` | no |
| Order guarantee | positional, supports sorting | positional (front/back) | none (hash order) | none (hash order) |
| Random access | O(1) | O(1) to an end | O(1) average by key | membership only |
| Sorting / searching | [sorting, bounds, inclusive intervals](../guides/list.md#sorted-operations) | no | yes for keys | membership / set ops |
| Iteration model | lock-holding | lock-holding | snapshot | original holds lock, striped takes snapshot |
| Bulk add/remove | `AddRange`, `InsertRange`, `DeleteRange` | `PushRangeFront/Back` | `AddRange` (dict/array) | `AddRange`, `RemoveRange` |
| Set algebra | — | — | — | `IntersectWith`, `UnionWith`, `ExceptWith`, `Overlaps`, `SetEquals` |
| [Batch previews](../guides/deque.md#batch-previews) | — | `TryPeekFrontBatch`, `TryPeekBackBatch` | — | — |
| [Bounded batch removal](../guides/deque.md#bounded-batch-pops) | — | `PopFrontUpTo`, `PopBackUpTo` | — | — |
| [Exact batch removal](../guides/atomic-batches.md) | — | `TryPopFrontBatch`, `TryPopBackBatch` | [`TryRemoveBatch`](../guides/dictionary-batches.md) | `TryTakeBatch` |
| [Read or clean up a group of keys](../guides/dictionary-batches.md) | — | — | `TryGetValues`, `RemoveRange` | — |
| `Try*` variants | no | `TryPopFront/Back`, `TryPeekFront/Back` | `TryGetValue`, `TryAdd`, `TryUpdate`, `TryRemove` | `TryGetValue`, `TryTake` |
| Additional concrete operations | `AddSorted`, `LowerBound`, `UpperBound`, `CountBetween`, `CopyBetween`, `DeleteBetween` | `CopyTo` | `GetOrAdd`, `AddOrUpdate` | `Toggle` |
| [Reserve a total](../guides/capacity.md) | raise `Capacity` if needed | `EnsureCapacity` | `EnsureCapacity` | `EnsureCapacity` |
| [Capacity control](../guides/memory.md) | `Capacity`, `TrimExcess` | read-only `Capacity`, `TrimExcess` | `Compact`, `TrimExcess`, original also has `ResizeBuckets` | `Compact` |
| Array conversion | `ToArray`, `FromArray` | `ToArray`, `CopyTo` on the concrete class | `ToArray` (pairs), `GetKeys`, `GetValues` | `ToArray` |
| Specialized classes | — | — | — | original Integer, String, Boolean, Real and striped Integer, String |
| Interface form | `IThreadSafeList<T>` | `IThreadSafeDeque<T>` | `IThreadSafeDictionary<TKey, TValue>` | `IThreadSafeHashSet<T>` |

Use the concrete classes for the sorted List methods, Dictionary
key batches, `TryUpdate`, `TryRemove`, `GetOrAdd` and `AddOrUpdate`, and both sets’
`TryTake` and `Toggle`. See [atomic operations](../guides/thread-safety-and-iteration.md#atomic-workflows)
and the [interface declarations](../start/cheat-sheet.md).

## Shared behaviour across all collections

- Each public method synchronizes. The original classes default to one lock per instance.
  [Striped sets](../guides/hash-set.md#striped-sets) use 16 partitions.
  Exact counts and manual tokens acquire all 16 locks.
  [Striped dictionaries](../guides/dictionary.md#striped-dictionary) take all 4–64 locks for exact counts and snapshots.
  Original dictionaries also support [adaptive locking](../guides/dictionary.md#adaptive-locking)
  in opt-in source builds.
- All four expose `Count` in O(1), `Clear` and `Lock`. Use `Count = 0` for the original Dictionary.
  The striped Dictionary and the other three families offer `IsEmpty`.
  Both concrete striped types support [threshold checks](../guides/lock-striping.md#exact-threshold-checks).
- Callers own stored class instances. Interface values use reference counting.
- A [lock token](../guides/lock-tokens.md) lets its owning thread call public
  methods on the same instance while other threads wait.

## Iteration model by collection

| Collection | Enumerator holds lock | Snapshot | Notes |
|---|---|---|---|
| List | yes | no | keep loop bodies short |
| Deque | yes | no | |
| Original hash set | yes | no | writers wait through the loop |
| Striped hash set | no | yes | copies members under all 16 locks |
| Dictionary | no | yes | snapshot of pairs at iteration start |

Snapshot loops release their own locks before the loop body. A caller’s
manual lock token remains effective. Copies are shallow.

## Choosing a collection

- Comparing collection costs? [Measure the trade-offs](../guides/performance-engineering.md).
- Need indexed access, sorting, or binary search? **List**.
- Producer/consumer queue or stack on both ends? **Deque**.
- Key/value lookup with custom keys? **Dictionary**.
- Uniqueness, membership, and set operations? **Hash set**.
- Compound operations that must be atomic together at the call site? Combine
  methods while holding a **Lock token**.

## Examples mapping

| Example | Collections used |
|---|---|
| `SimpleNumberList` | List |
| `SimpleDeque` | Deque |
| `SimpleHashSet`, `HashSetClientDemo` | Hash set |
| `DictionaryIterator`, `DictionaryIteratorRecord` | Dictionary |
| `DictionaryWithCustomType` | Dictionary with custom key |
| `SimpleShoppingCart`, `SimpleToDoList` | List with custom types |
| `ChatMessageQueue` | Deque in threads |
| `ListIterate`, `HashSetIterate`, `HashSetIterateRecord` | enumeration |
| `InterfaceTest` | interface forms and lock tokens |
| `Benchmark` | performance measurement |
