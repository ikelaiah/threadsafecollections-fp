# Lock striping in a Free Pascal HashSet

A reader pauses halfway through looking up key `1`. Can another worker
finish adding key `2` before the reader resumes?

In the original `TThreadSafeHashSetInteger`, a reader inside the equality
callback owns the set's only lock. The writer waits. In
`TStripedHashSetInteger`, those two keys reach independent tables. The
writer can finish. Change the keys to `9` and `17` and the writer waits
again, even though those keys land in different buckets.

This article follows that difference through the [Free Pascal implementation](../../src/ThreadSafeCollections.HashSet.pas)
introduced in v1.2.0. For constructors and the full operation table, see
[Using striped sets](hash-set.md#striped-sets).

For key/value storage see [striped Dictionary routing](dictionary.md#striped-dictionary). It uses a 31-bit hash and a configurable stripe count.

## What the name means

**Lock contention** occurs when workers compete for a lock and one has to
wait. **Lock striping** assigns portions of a shared data structure to
different locks. Each portion is a stripe. The hash determines which
workers might have to wait for one another.

A documented use of the term is Brian Goetz, Tim Peierls, Joshua Bloch,
Joseph Bowbeer, David Holmes and Doug Lea, [Java Concurrency in Practice](https://jcip.net/),
Addison-Wesley, 2006, chapter 11, “Reducing lock contention,” subsection
“Lock striping.” Another example is [Google Guava's Striped class](https://github.com/google/guava/blob/v13.0/guava/src/com/google/common/util/concurrent/Striped.java).
These references establish published usage. They leave the origin of the
term open.

## Choose what each lock protects

Suppose we put a separate lock on each bucket in the original table.
Two workers could then change different chains while racing to reuse the
same free entry. They could also update the same count or resize the
bucket array while another worker traverses it. Every mutable field needs
an owner.

Our solution gives each stripe an entire ordinary set. Each has a
recursive critical section, buckets, entry allocator and count. The outer
set keeps a fixed array of 16 such sets. No global counter is written on
each successful insertion.

```text
                            TStripedHashSet<Integer>
                         +---------------------------+
  Add(1)  -------------> |  9   lock, buckets, pool, count
  Add(2)  -------------> |  3   lock, buckets, pool, count
  Add(9)  ----+          |
  Add(17) ----+--------> |  8   lock, buckets, pool, count
                         |  ... 13 other sets
                         +---------------------------+
```

Three plausible designs answer different questions.

| Design | Where it helps | What still competes |
|---|---|---|
| One exclusive lock | Small sets and frequent whole-set operations | All readers and writers |
| A reader/writer lock | Concurrent readers of one table | A writer needs exclusive access |
| Independent striped tables | Unrelated reads and writes | Same-stripe calls and whole-set work |

The [scaling study](../../benchmarks/scaling/README.md) used an RTL
`THashSet` for the reader/writer comparison. Both the table and the lock
changed, so the measurements cannot isolate the cost of that lock alone.

## Trace a real integer hash

The default total capacity hint is 256. That gives 16 initial buckets in
each of 16 stripes. For a 32-bit hash, the first hexadecimal digit selects
the stripe. The last digit selects the initial bucket.

```pascal
H := IntegerHash(Key);
Stripe := H shr 28;
Bucket := H and (BucketCount - 1);
```

The mask works because each bucket count is a power of two. The stripe
calculation stays fixed when a table grows. Here are four actual outputs
from [TraceStripes.pas](../../examples/documentation/TraceStripes.pas).

| Key | Hash in hex | Stripe | Initial bucket |
|---:|---|---:|---:|
| 1 | 9E3779B9 | 9 | 9 |
| 2 | 3C6EF372 | 3 | 2 |
| 9 | 8FF34781 | 8 | 1 |
| 17 | 81AF1549 | 8 | 9 |

Keys 1 and 17 both use bucket 9, in different tables. Keys 9 and 17
share a lock, in spite of using different buckets. **A bucket collision
and lock contention are separate events.** The latter also requires
overlap in time.

Run the trace from the repository root on Linux with Free Pascal. It
prints the key, hash, stripe and initial bucket for keys 1 through 17.

```sh
mkdir -p build-temp/stripes
fpc -B -Cr -Co -Fusrc -FUbuild-temp/stripes -FEbuild-temp/stripes examples/documentation/TraceStripes.pas
build-temp/stripes/TraceStripes
```

Try replacing `IntegerHash(Key)` with `Cardinal(Key)` in a scratch copy.
Every key in the example now selects stripe zero. The low bits still
spread the keys over buckets. A custom hash can therefore perform well
in the original set and lose parallelism in the striped one. Equal keys
must hash identically or two workers could insert equivalent values
under different locks.

## Hash once and keep the critical section short

The body of `TStripedHashSet.Add` shows where synchronization begins.

```pascal
Hash := FHash(Item);
P := Part(Hash);
P.FLock.Acquire;
try
  Result := P.AddHashed(Item, Hash);
finally
  P.FLock.Release;
end;
```

Calling the partition's public `Add` after routing would hash the item
again. Instead, `AddHashed` accepts the computed hash. The original set
uses the same helper through `InternalAdd`. The helper checks the chain
for an equal key and links the new entry under the same lock. If two
workers race to add the same absent key, only one can return true unless
someone removes it in between.

The callback runs before the partition lock is acquired. A custom hash
must be safe to call concurrently, even for two copies of the same key.
Equality checks on different partitions may also overlap. Keep callbacks
deterministic, avoid reentering the set and keep key fields stable while
stored. A lock around the table cannot protect unrelated callback state.

## Grow only the busy table

Suppose stripe 9 starts with 16 buckets and reaches 12 entries. The
load factor is exactly 0.75. The thirteenth distinct entry takes it above
the threshold. `CheckLoadFactor` doubles that table to 32 buckets.

```text
  Key 1, cached hash $9E3779B9
  Before    stripe 9       hash AND $0F  =  9
  After     stripe 9       hash AND $1F  = 25
```

`Resize` relinks entries using their stored hashes. It does not call the
user's hash function again. Other stripes retain their own bucket counts.
A caller on stripe 9 can still experience a long pause, and a global
operation waiting on stripe 9 may already hold earlier locks.

## Why 16 stripes?

Sixteen is the fixed choice in this implementation. Four high bits give
a direct array index, and the default capacity divides evenly. The
published runs compared the original set with 16 stripes. They did not
sweep stripe counts, so there is no measured optimum.

A small model helps estimate the trade-off. Suppose four simultaneous
operations independently choose uniformly distributed stripes. With
16 stripes, the chance all four choose different ones is

```text
  16/16 × 15/16 × 14/16 × 13/16 = 66.65%
```

About one group in three shares at least one stripe. This is a routing
probability. Actual waiting depends on scheduling and how long each
operation holds its lock. A popular key can dominate both.

More stripes cost more locks, allocators and minimum bucket storage.
Every exact count also has more locks to acquire. To test another
stripe count, change the array length and routing shift together in an
experimental build. Update the benchmark's hot-stripe filter too. Keep
total capacity, seeds and worker counts fixed, record actual bucket
counts after rounding, and compare lookup, update, count and memory costs.

## Exact threshold checks

A batch worker may only need to know whether 32 items are available.
On a concrete striped Dictionary or HashSet, `HasAtLeast(32)` gives
an exact answer at one instant. Both types also expose `IsEmpty`,
equivalent to `not HasAtLeast(1)`. A zero or negative minimum always
succeeds without taking a lock.

Suppose four stripes contain 12, 25, 0 and 8 entries.

| Step | Locks held | Entries still needed | Decision |
|---|---|---:|---|
| Start | None | 32 | Inspect stripe 0 |
| Read 12 | 0 | 20 | Keep lock 0 and acquire lock 1 |
| Read 25 | 0 and 1 | 0 | Return true and release 1 then 0 |

The 37 entries in the locked stripes exist together. Changes to stripes
2 and 3 cannot invalidate that observation. For a minimum of 46, the
reader must hold all four locks to prove that 45 is too few. The code
subtracts each count from a positive remaining minimum, so it never
needs to store the total. With S stripes the worst case is O(S) time
excluding lock waits and O(1) extra storage. No shared counter changes
on insertion or removal.

The result can go stale immediately. To reserve an exact set batch,
use [TryTakeBatch](atomic-batches.md) in a single call. Use a successful `TryRemove` or
`TryTake` to claim an item. For a compound operation on one collection,
hold its `Lock` token across the check and changes. That takes every
stripe up front. Keep processing outside the token.

[Run the batch example](../../examples/documentation/BatchReady.pas) ·
[Compare early returns and full scans](../../benchmarks/thresholds/README.md)

## Why exact counts need all the locks

Imagine counting stripe 3, unlocking it and then counting stripe 9.
All other stripes are empty.

| Step | Stripe 3 | Stripe 9 | What the counter sees |
|---|---:|---:|---|
| Start | 1 | 0 | Reads 1 from stripe 3 |
| A worker removes the only item | 0 | 0 | |
| A worker adds a different item | 0 | 1 | |
| Finish | 0 | 1 | Reads 1 from stripe 9 |

The counter reports two. At no instant did two items exist together.
`AcquireAll` takes locks 0 through 15 and retains them until the sum is
complete. The instant the last lock is acquired gives a consistent view.
`ReleaseAll` releases in reverse order. If acquisition raises, the code
unwinds the locks already acquired.

A common order also prevents two whole-set callers from taking the same
pair in opposite orders. It cannot protect an application that holds a
token on set A while requesting set B as another thread does the reverse.
For `A.IntersectWith(B)`, the library snapshots B and builds a private
index using A's equality rules before locking A. The result uses a
snapshot of B, without promising one simultaneous view of A and B.

A striped `for..in` loop also takes all locks for the copy, then visits a
shallow snapshot. Another worker may remove an item before you reach it.
Use the return value of `Remove` to decide who claimed it, as in
[StripedJobs.pas](../../examples/documentation/StripedJobs.pas). An outer
manual token keeps writers waiting. Release it on its owning thread.

## Prove progress before measuring speed

The [striped set tests](../../tests/StripedHashSetTests.pas) turn the
opening question into a controlled experiment. `TestIndependentStripes`
uses events to pause a reader inside equality on key 1. Only then does
it start the writer for key 2. The test requires the writer to finish
before the reader resumes. This deliberately blocking callback is a
test instrument. Production callbacks should avoid waiting.

Other cases race workers for the same keys, force growth, nest lock
tokens, verify snapshots during batch changes and run opposing operations
on two sets. These tests cover specific schedules. The implementation
offers no FIFO guarantee or upper bound on wait time.

## Read the results by workload

These are median throughputs in millions of operations per second from
the [v1.2.0 Linux run](../../benchmarks/scaling/summary.csv) with four
workers, 40,000 operations per trial and a four-CPU quota.

| Workload | Original set | Striped set |
|---|---:|---:|
| Integer hits | 8.400 | 21.574 |
| String hits | 2.524 | 13.345 |
| Integer hits confined to stripe zero | 9.795 | 9.775 |
| Exact count with integer keys | 13.701 | 1.069 |

For integer hits, the striped set completed about 2.57 times as many
operations per second. Confining hits to one stripe erased that advantage.
The exact count paid for all 16 locks on every call. Even a constant
number of locks can have a large cost.

Start with the original set. Try striping when unrelated keys compete
under load. To evaluate a switch, record a histogram of the top four
hash bits for the **operations** your application issues. Counting only
distinct stored keys can hide one key queried a million times. Replay
that mix with both sets and include whole-set calls, writer delay and
memory in the comparison.

[Reproduce the scaling study](../../benchmarks/scaling/README.md) ·
[Performance engineering](performance-engineering.md) ·
[HashSet API](hash-set.md#striped-sets)
