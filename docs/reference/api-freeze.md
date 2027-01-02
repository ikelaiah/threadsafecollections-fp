# Public API freeze

**The native collection API is stable throughout 1.x.** v1.12.0 keeps
the declarations frozen in v0.9.0. Applications using the four native
collections in v0.8.11, v0.9.0, v1.0.x, v1.1.0, v1.2.0, v1.3.x, v1.4.0, v1.5.0, v1.6.0, v1.7.0, v1.8.0, v1.9.0, v1.10.0 and v1.11.0 can
[rebuild without changing collection calls](../start/upgrading.md).
The benchmark CSV changed separately in v0.9.0. See the
[performance guide](../guides/performance.md).

## Which declarations can I rely on?

| Surface | What the freeze covers |
|---|---|
| Collections | List, Deque, Dictionary and HashSet generic classes, constructors, overloads, properties including [striped dictionaries](../guides/dictionary.md#striped-dictionary) and [striped hash sets](../guides/hash-set.md#striped-sets) |
| Interfaces | `ILockToken`, `IThreadSafeCollection<T>` and all four typed collection interfaces, including GUIDs, ancestors and method order |
| Helpers | Callback signatures, array and pair aliases, built-in comparers and hash helpers including all four `DefaultHash` overloads |
| Iteration | Concrete `GetEnumerator`, `MoveNext`, `Current` and the [documented lifetime and locking rules](../guides/thread-safety-and-iteration.md) |
| Failures | [Documented exception classes and edge cases](contracts-and-limitations.md#exception-and-edge-contracts), including missing keys and empty collections |

The [declaration snapshot](../../tests/api-v1.12.0.txt) lists the names and
signatures by unit. The [original snapshot](../../tests/api-v0.9.0.txt) remains available for comparison. The [cheat sheet](../start/cheat-sheet.md) groups common
operations by interface. For an example of code compiled against both
surfaces, see the [compatibility client](../../tests/PublicApi.lpr).

## Choosing a type for your variable

Use an interface to share ownership through reference counting. Keep a
concrete reference for the operations below. If both refer to one instance,
keep the interface alive while you use the concrete reference and let the
interface release it.

| You need | Declare or retain |
|---|---|
| Indexed list and dictionary access, `AddRange` or a lock token | The matching interface or concrete collection |
| A `for..in` loop | The concrete collection for each of the four families |
| [Exact threshold checks](../guides/lock-striping.md#exact-threshold-checks) with `HasAtLeast` | `TStripedDictionary<TKey, TValue>` or `TStripedHashSet<T>` |
| Dictionary `GetOrAdd`, `AddOrUpdate`, `TryUpdate`, `TryRemove` or set `Toggle`, `TryTake` | [Concrete classes](../guides/thread-safety-and-iteration.md#atomic-workflows) |
| [Sorted insertion, bounds and intervals](../guides/list.md#sorted-operations) | `TThreadSafeList<T>` |
| [Bounded batch pops](../guides/deque.md#bounded-batch-pops) | Concrete Deque |
| [Batch previews](../guides/deque.md#batch-previews) | Concrete Deque |
| [Dictionary key batches](../guides/dictionary-batches.md) | Concrete original and striped Dictionary |
| [Capacity planning](../guides/capacity.md) | Concrete Deque, original and striped Dictionary and HashSet, plus the `BucketsForEntries` global function |
| [Memory reclamation](../guides/memory.md) | Concrete Deque, original and striped Dictionary and HashSet |
| [Atomic batch claims](../guides/atomic-batches.md) | Concrete Deque, original HashSet or striped HashSet |
| Deque `ToArray` or `CopyTo` | `TThreadSafeDeque<T>` |
| Dictionary `First`, `Last`, `ResizeBuckets`, `GetBucketCount` or `BucketCount` | `TThreadSafeDictionary<TKey, TValue>` for diagnostics |

Use `THashSetEqualityComparer<T>` in new code. The legacy HashSet
`TEqualityComparer<T>` alias remains available through 1.0. It shares a
name with the RTL comparer class, so qualify the unit in mixed code.
The list callback `TComparer<T>` comes from `ThreadSafeCollections.List`.

## Boundaries

The snapshot also records advanced and incidental exports so changes
receive review. Dictionary bucket diagnostics, `TDictionaryEntry`,
`RoundedCollectionCapacity`, `TRecursiveCriticalSection` and the concrete
`TLockToken` implementation are outside the 1.0 core guarantee.

Recompile when switching compiler or library versions. The freeze makes no
binary compatibility promise for compiled units or private storage. Hash
values, bucket order, growth policy, exact error text and benchmark timings
may change. Read `Current` only after `MoveNext` returns `True`.

## How changes are reviewed

Run both commands from the repository root with Python 3 and FPC on PATH.

```text
python tools/check_api.py
python tools/test_api.py
```

The first command shows a diff against the reviewed declarations. The second
compiles and runs a client that exercises all four families, typed and buffer
hashes, lock tokens, overloads, properties and enumeration. CI runs both on
Windows and Linux. The scanner follows this project's Pascal declaration
style. The client and FPCUnit tests check binding and behavior independently.

Keep the original caller fixture to expose source breaks. Review each
declaration change alongside regression tests and migration instructions.

| Change to the stable API | Release |
|---|---|
| Fix a bug while preserving compatibility | Patch, such as 1.0.1 |
| Add a backward-compatible operation | Minor, such as 1.1.0 |
| Break an existing contract | Major, such as 2.0.0 |
