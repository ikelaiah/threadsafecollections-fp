# Contracts & Limitations

This page collects the behavioural contracts that matter when you rely on a
thread-safe collection, and the limitations that are intentionally out of scope.
The authoritative discussion lives in
[Thread-Safety and Iteration](../guides/thread-safety-and-iteration.md).

## Thread-safety contract

The [striped Dictionary](../guides/dictionary.md#striped-dictionary) has 4 to 64 independent locks.
The original classes default to one lock. [Striped sets](../guides/hash-set.md#striped-sets) use 16 recursive locks. The optional
[adaptive dictionary build](../guides/dictionary.md#adaptive-locking) can
use four recursive critical sections per eligible dictionary. Both builds
provide the guarantees below.

- **Single operations.** Use `TryAdd`, `AddOrSetValue` or `TryPopFront` to
  check and update in one call. A separate check can become stale. Operations
  spanning two collections do not provide a joint snapshot.
- **Deque previews.** [Batch peeks](../guides/deque.md#batch-previews) copy one consistent group under the lock. They reserve no items.
- **Bounded pops.** [Deque pops with a maximum](../guides/deque.md#bounded-batch-pops) remove the available group up to that limit. A negative limit raises `EArgumentOutOfRangeException`.
- **Batch claims.** [Exact batch methods](../guides/atomic-batches.md)
  keep the collection unchanged on shortage. Copy and cleanup hooks must
  avoid re-entry. Cleanup must never raise.
- **Iteration is either lock-holding or snapshot.** List, deque, and original hash-set
  `for..in` enumerators hold the collection lock for the enumerator's lifetime;
  dictionary and striped set iteration take a snapshot first.
- **Lifetime.** A collection must outlive every thread, enumerator, and lock
  token that uses it.
- **Structure, not contents.** Synchronization protects collection structure.
  Mutable objects referenced by stored pointers, classes, or interfaces are not
  protected, and class instances stored as elements are never freed by the
  collection.

The implementation uses mutual exclusion; it is not lock-free and does not use
reader/writer locks.

## Manual locking policy

A `Lock` token excludes other threads from the same instance. The owning
thread can call public methods and acquire nested tokens. Release each on
its creating thread. A token cannot prevent deadlocks across instances or
undo changes if a later operation raises.

See [Lock Tokens (RAII)](../guides/lock-tokens.md) and the
[thread-safety guide](../guides/thread-safety-and-iteration.md).

## Exception and edge contracts

- Invalid indices/ranges, List capacity assignments below `Count`, and `ResizeBuckets` below
  the current load raise `EArgumentOutOfRangeException`.
- Empty list `First`/`Last` and empty deque `Pop*`/`Peek*` (non-`Try` variants)
  raise `EListError`.
- [Dictionary key batches](../guides/dictionary-batches.md) take all locks
  for a nonempty request. A missing key fails either ordered operation
  with an empty result. Equivalent requests are allowed for reads and
  rejected for claims. A hash, comparison or value copy exception before
  removal leaves an exact claim and its previous output untouched.
  `RemoveRange` keeps earlier removals on a callback failure.
- Indexed dictionary reads of a missing key raise `EKeyNotFoundException`; adding a
  duplicate key raises `EArgumentException`.
- `Try*` variants (`TryPop*`, `TryPeek*`, `TryGetValue`, `TryAdd`) return
  `False` and never raise for the empty/missing cases they exist for.
- Reading `Current` before the first `MoveNext` raises `EInvalidOperation` on
  every enumerator.
- A generic hash set rejects a missing hash function or equality comparer
  during construction.
- The deque, dictionary and hash set round capacities up to powers of two
  with a minimum of four slots. Requests above `2^30` raise
  `EArgumentOutOfRangeException`. Allocation can fail below that bound.
- [`EnsureCapacity`](../guides/capacity.md) only grows storage. Passing a
  smaller target never shrinks it. Negative targets and requests above
  1,073,741,824 Deque slots or 805,306,368 hash entries raise
  `EArgumentOutOfRangeException`. The hash limit applies to the total
  reservation hint even on striped instances.
- An empty source adds nothing. Set intersection with a nil source clears
  the receiving set. List, dictionary and set bulk transfers snapshot the
  source before applying changes.
- [Set equality](../guides/hash-set.md#comparing-sets-with-different-comparers)
  requires both comparers to accept every match. The built-in real set groups
  signed zeros together and treats all NaNs as one member.
- Successful earlier changes survive a callback failure. See
  [list comparer exceptions](../guides/list.md#if-a-comparer-raises)
  for the behavior of in-place sorting.

## Complexity

The collection guides annotate every public operation:

- List indexing, first/last, replace: O(1). Insert/delete/shift operations:
  O(n). Sort: O(n log n) average. Searching: O(n) unsorted, O(log n) after
  `Sort`.
- Deque push/pop/peek at both ends: O(1) amortized. Range operations: O(m).
- Dictionary and hash set single-item operations: O(1) average, O(n) during a
  resize. Dictionary key/value snapshots: O(n). Hash-set set algebra:
  O(n + m).

Reservation holds the collection lock or all stripes. Growing a Deque
copies the logical sequence. Growing a hash index visits its old buckets
and entries. Both need space for the new array.

[Memory reclamation](../guides/memory.md) holds the collection lock or all
stripes. Deque trimming can visit the old capacity for managed values.
Hash compaction can scan all buckets and allocated entry slots and needs
temporary space for a replacement table. Existing Dictionary `TrimExcess`
only shrinks buckets. Avoid mutation during live enumeration.

## Supported and verified environments

v1.11.0 supports Free Pascal 3.2.2 in `objfpc` mode
with long strings, on Windows and Linux x86-64. The Lazarus column applies
only to the optional package build. A direct `-Fu` build needs FPC with
`fcl-base` and `rtl-generics`.

| Verified host | Target | Free Pascal | Lazarus | Evidence |
|---|---|---|---|---|
| Windows Server 2025 | x86_64-win64 | 3.2.2 | 4.0 (Chocolatey 4.0.0) | Windows CI |
| Ubuntu 26.04.1 LTS | x86_64-linux | 3.2.2 | 4.4 | Linux CI |
| Windows 11 build 26300 | x86_64-win64 | 3.2.2 | 4.8 | Local package consumer, API client, tests and [timings](../guides/performance.md) |

Both CI targets compile all 16 examples, verify 19 documented outputs,
check the frozen API client and benchmark accounting, run the FPCUnit
suite with HeapTrc and build a Lazarus package consumer. Linux also checks
the documentation and the published benchmark tables.

The [CI runs](https://github.com/ikelaiah/threadsafecollections-fp/actions/workflows/ci.yml)
identify the host image under **Set up job**. Each package job prints its
FPC version, target and Lazarus version. Runner aliases can move. Review
the matrix against these logs on each release. Other operating systems,
32-bit and ARM targets, Delphi and other compiler versions remain unverified.

## Known limitations

- No atomic compound operations above the method level; combine operations
  yourself or hold a lock token (see the [lock policy](#manual-locking-policy)).
- Iteration boundary differences between collections are intentional and
  tested; do not assume a dictionary snapshot reflects later updates.
- `Count` takes every stripe on striped collections and constant time for fixed stripe counts. `ContainsValue` on a dictionary is O(n).
- A dictionary's `Add` raises on an existing key; use `TryAdd` or
  `AddOrSetValue` for upsert workflows.
- Hash-set equality/hash functions must be consistent; violations degrade
  correctness.
- Original Dictionary `First`/`Last`, `BucketCount`, and `ResizeBuckets` are concrete-only
  API (not on `IThreadSafeDictionary`). They are deliberately kept as
  diagnostics/advanced tuning: `First`/`Last` return an implementation-dependent
  pair, and the bucket members expose the internal hash table. They are not a
  v1.0 interface promise.
- The library is learning-focused. Evaluate behaviour, performance, and test
  coverage against your application's requirements before production use.

## What is not guaranteed

- Lock-free or wait-free progress guarantees.
- Cross-thread re-entrancy of a manual lock token.
- Automatic memory management of stored object elements.
- Automatic lifecycle management: the collection must outlive its users.
- Platform coverage beyond the environments listed above.