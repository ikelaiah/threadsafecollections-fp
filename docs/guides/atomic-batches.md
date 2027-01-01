# From lock striping to atomic batch processing

Two workers each need 32 jobs. A set contains 40. Both workers can
observe `HasAtLeast(32)` before either removes an item. If they then
alternate single takes, each may finish with 20 jobs. A threshold check
answers a question about the present. A batch claim also transfers the
items to the caller.

With `TryTakeBatch(32, Jobs)`, one worker gets 32 jobs. The other gets
an empty array and a false result. Eight jobs remain available. At the
end of a stream, decide how to handle those eight. A worker that always
asks for 32 can leave a short final batch behind.

## Choose the operation

When a short group is useful, [bounded deque pops](deque.md#bounded-batch-pops) take the available items up to a maximum. The exact methods below require the full amount.

For a read-only look at either end of a deque, use a [batch preview](deque.md#batch-previews). Its result can become stale before the next call.

Use the concrete types and an output of type `specialize TArray<T>`
in ObjFPC mode. Existing interfaces keep their original members.

| Collection | Method | Order of the returned items |
|---|---|---|
| [Deque](deque.md) | `TryPopFrontBatch(Amount, Items)` | Same as repeated front pops under one lock |
| Deque | `TryPopBackBatch(Amount, Items)` | Same as repeated back pops under one lock |
| [HashSet](hash-set.md) or [striped HashSet](hash-set.md#striped-sets) | `TryTakeBatch(Amount, Items)` | Arbitrary stored representatives, without duplicates |

All three methods return a Boolean. A positive request succeeds with
exactly that many items or returns false with an empty array and leaves
the collection unchanged. Zero succeeds with an empty array. A negative
amount raises `EArgumentOutOfRangeException`. The output replaces any
previous array in the variable. Check the result before processing it.

For a deque containing `[build, test, publish]`, popping two from
the back returns `[publish, test]` and leaves `[build]`. Use a
set instead when uniqueness matters more than order.

## Run it

Build [ClaimBatch.pas](../../examples/documentation/ClaimBatch.pas)
from the repository root on Linux.

```sh
mkdir -p build-temp/batch
fpc -B -Cr -Co -Fusrc -FUbuild-temp/batch -FEbuild-temp/batch examples/documentation/ClaimBatch.pas
./build-temp/batch/ClaimBatch
```

The program takes two jobs from the front, tries to take two more
when only one remains, then claims two unique IDs from a striped set.

```text
build
test
remaining: 1
claimed: 2
```

Process the returned array after the call, outside any manual lock.
A claim removes work from this collection. If a worker fails later,
the collection cannot retry that work automatically. Plan acknowledgements
or retries separately when jobs must survive worker failure.

## Keep exactly the locks needed

The [striped set](lock-striping.md) owns 16 tables. Suppose four of
them start with the counts below. A worker requests 32 items.

| Stripe | Count before | Taken | Count after | Lock |
|---|---:|---:|---:|---|
| 0 | 12 | 12 | 0 | First acquired, last released |
| 1 | 0 | 0 | 0 | Held until commit |
| 2 | 25 | 20 | 5 | Last acquired, first released |
| 3 | 3 | 0 | 3 | Untouched |

1. Lock stripes in ascending order. Subtract each count from the amount
   still needed. Keep the earlier locks so no worker can move or claim
   those items while the scan continues.
2. Stop at stripe 2. The locked tables now contain enough entries.
   If the last stripe were reached with too few, release every lock
   and return false before allocating an output buffer.
3. Copy all 32 values while keeping the same locks. Only after every
   copy succeeds, unlink the selected entries and recycle their storage.
4. Release the acquired locks in reverse order. A worker accessing stripe
   3 alone can proceed throughout. A competing batch worker starts at
   stripe 0 and may wait.

Single `TryTake` follows the same lock order and stops at the first
occupied stripe. It needs no array. An empty result still requires all
16 locks. Prefix locking offers no fairness guarantee. A continuously
refilled early stripe can delay selection from later stripes.

## Why remember a bucket?

After emptying buckets 0 through 999, a search starting at zero examines
the same thousand empty buckets again. Repeating that pattern while
draining an ordinary set can make the total work quadratic as both the
table and item count grow.

Each table now remembers the last bucket used by a take. It visits the
rest of a collision chain before advancing and wraps around at the end.
An insertion behind the cursor is reachable on the next trip around.
Growth and clearing reset the cursor. A single take can still scan an
entire sparse table. For a fixed table with no intervening writes, a
complete drain by single takes takes O(buckets + entries) work.

A batch uses a local cursor for the copy pass and follows the same
chains again for removal. It does not call the key hash or equality
function. The Deque instead walks the circular buffer in pop order,
copies the values, clears the vacated slots and advances the chosen
end. This works across the wrap point without shifting remaining items.

## Ownership and cost

A successful claim allocates O(Amount) result storage. Deque work is
O(Amount). A set can also scan all buckets in the selected partitions.
Allocation and copying happen before removal. If a copy raises, disregard
the output. The [failure test](../../tests/BatchTests.pas) checks that
the source entries remain available. Managed value hooks must avoid
re-entering the collection, and cleanup must not raise. Arrays are
shallow copies. The collection never frees stored class instances.

Batching spreads synchronization costs over more items. Larger batches
also spend longer copying under locks and can leave other workers idle.
In the [four-worker study](../../benchmarks/batches/README.md), draining
8,192 integers from a striped set in groups of 32 took 0.703 ms compared
with 8.183 ms using v1.5.0 and an outer token. The cursor and shorter
lock sequence both contribute. Compare several sizes on your workload,
including failed requests, and record how long the slowest worker waits.

Use [exact threshold checks](lock-striping.md#exact-threshold-checks)
when you only need a size decision. Use [TryRemove](thread-safety-and-iteration.md#atomic-workflows)
for one known dictionary key or [TryRemoveBatch](dictionary-batches.md)
for several specific keys that must be claimed together.
