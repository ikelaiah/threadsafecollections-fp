# Performance engineering

[Dictionary key batches](dictionary-batches.md) show why a loop under a lock
can still spend time synchronizing. Follow an exact claim through validation,
copying and removal, then compare it with the same work on v1.8.0.

[Capacity planning](capacity.md) follows an import from its row count
to its bucket array. It shows how to separate the cost of reserving
space from the cost of filling it, then test both together.

How much memory does a worker keep after draining its queue?
[Reclaiming memory](memory.md) follows the bytes from the allocator to
the next refill and explains when to leave the queue alone.

For a worked example of removal performance, see
[From lock striping to atomic batch processing](atomic-batches.md).

A dictionary import finishes sooner after you switch to batches of 256.
Should you ship it? In our [writer-only experiment](../../benchmarks/contention/README.md)
that size gave the shortest median time with four workers. When we added
readers, the [broad latency run](../../benchmarks/reader-latency/README.md)
showed the cost. With integer keys and default locking, the 99th percentile
of read latency rose from **18.66 µs to 2,741 µs**. Both studies used the
v1.0.1-rc.1 candidate. A background import and a live service need different
answers.

Start with the operation a user waits for. Choose a second measurement
that would tell you if making it faster hurt someone else.

| Goal | Measure first | Also check |
|---|---|---|
| Import a file | Time to insert all rows | Reader p99 and duplicate policy |
| Serve lookups | Successful queries per second | Misses, hot keys and exact counts |
| Process a leaderboard | Comparisons to find a score | Items moved during insertion |
| Walk a collection | Time to finish a loop | Writer delay and peak memory |

## How the library evolved

### Avoid repeated work

If you know the size of an incoming array, try a capacity hint before
inserting. A growing List sometimes has to allocate more storage and copy
elements. Reserving space can avoid growth at the cost of unused memory.
Measure the peak allocation as well as elapsed time. A capacity hint is
useful even when you must keep one call per item.

Batching changes a different cost. In the [v0.9.0 Windows baseline](performance.md#reading-the-results),
adding 100,000 integers to a HashSet took 10.30 ms with separate calls and
3.72 ms with one array call. The array already existed. Include its
construction in your timer if your application must build it first.

For a Dictionary, check the contract before trying this change. `Add`
rejects duplicates and the array overload of `AddRange` replaces values.
Readers can see changes between batches. For a live import, start with
one item and two items per call. Increase the size only while readers
still meet their latency target.

### Find the source of contention

A hash determines where to look. Equality decides whether a candidate
matches. Different keys can share a bucket. Each extra candidate can
mean another comparison. Equal keys must always produce equal hashes.

```text
Original HashSet, eight buckets
  hash 13  -->  13 AND 7 = 5  -->  bucket 5
  hash 21  -->  21 AND 7 = 5  -->  bucket 5
                                   |
                                   v
                              entry --> entry --> end
```

The [hashing guide](hashing.md) traces the string hash and the four
independent accumulators introduced in v0.8.2. For a custom key, try
common prefixes, sequential IDs and the actual production distribution.
A good bucket distribution alone cannot remove a shared lock.

```text
Default Dictionary                 Eligible adaptive Dictionary
  worker A --+                       starts with one active lock
             +--> lock --> table     under contention, for eligible calls
  worker B --+                         hash AND 3 --> group 0, 1, 2 or 3
                                       resize     --> all four locks
```

The [Linux Dictionary study](../../benchmarks/dictionary/README.md) measured
revision `7b94bad`. Four workers completed 100,000 successful short-string
lookups in a median 18.14 ms with adaptive locking and 67.84 ms with the
default. Mixed integer rankings changed on repeat. Adaptive locking remains
an [opt-in source build](dictionary.md#adaptive-locking) for specific key
and value types. Unsupported combinations retain the ordinary lock.
Check both builds with your own mixture of inserts, reads and updates.

The v1.1.0 [atomic operations](thread-safety-and-iteration.md#atomic-workflows)
also address a correctness problem. Two workers can both see a key before
either removes it. Use `TryRemove` to claim the value in one call. Test
that exactly one worker wins before timing competing consumers.

### Partition independent work

[Trace four keys through the striped HashSet](lock-striping.md) to see how routing, growth and exact counts interact.

The [v1.2.0 striped set](hash-set.md#striped-sets) uses 16 independent
tables. The top four hash bits select a partition. Low bits select a
bucket inside it. Two keys can use different buckets but still wait for
the same partition lock.

```text
  worker A   hash $20000005 --> lock  2 --> table  2
  worker B   hash $90000005 --> lock  9 --> table  9
  exact Count               --> locks 0 through 15 --> sum
```

In the [four-worker Linux results](../../benchmarks/scaling/README.md),
integer lookup throughput rose from 8.40 to 21.57 million operations per
second. Exact counts fell from 13.70 to 1.07 million per second.
Concentrating lookups on one partition reduced the paired time saving to
about 3%. Try the original set first for frequent counts or a single worker.
For partitioned access, ensure callbacks can run concurrently and never
reenter the set.

Iteration also changes where writers wait. With no surrounding manual
token, the difference looks like this.

```text
                         Time -->
  List, Deque, original set  [lock | visit items ........... | unlock]
  Dictionary, striped set    [lock | copy | unlock] visit copied items
```

A snapshot needs extra storage and can be stale by the first visit.
It copies object references shallowly. Keep referenced objects alive.
For an expensive loop over a List, try `ToArray` and process the copy
after the call returns. Measure memory and writer delay in both versions.

### Separate searching from moving data

The [v1.3.0 List](list.md#sorted-operations) uses two binary searches for
an inclusive range. In descending order, the larger endpoint comes first
in storage. Pass the smaller argument first to `CountBetween` in either
direction.

```text
  Index                 0    1    2    3
  Score                91   88   88   72
  LowerBound(88)             ^         ^ UpperBound(88)
  AddSorted(88)        91   88   88   88   72
                                           ^ shifted
```

With 1,024 entries, an ascending range count averaged 20.05 comparisons.
At 1,048,576 entries it averaged 40.00. The [experiment](../../benchmarks/sorted-list/README.md)
counts comparer calls. A middle insertion still shifts the suffix while
holding the lock. Compare repeated `AddSorted` calls with appending and
sorting once if readers can wait for a complete batch and tie order is
unimportant.

## A repeatable Free Pascal experiment

First reproduce the comparison counts. From the repository root on Linux
with FPC 3.2.2, run the same program as the Linux examples job.

```sh
mkdir -p build-temp/sorted
fpc -B -O3 -Cr -Co -Fusrc -FUbuild-temp/sorted -FEbuild-temp/sorted benchmarks/sorted-list/SortedRanges.pas
build-temp/sorted/SortedRanges >build-temp/sorted/comparisons.csv
diff benchmarks/sorted-list/comparisons.csv build-temp/sorted/comparisons.csv
```

A successful comparison prints no differences. Read the first data row.
10,265 calls divided by 512 range queries gives 20.05 calls per query.
Try changing the distribution of duplicate keys in a separate copy.
Update the reference calculation to match your input before trusting a
new result. Keep the original CSV as your control.

For elapsed time, use the [benchmark runner](performance.md#reproduce-and-compare)
or adapt the [scaling driver](../../benchmarks/scaling/Scaling.pas).
Use these steps for your own Pascal collection.

1. **Define one question.** For example, can four writers finish sooner
   without raising reader p99? Write down a latency budget and the minimum
   useful gain before you see any results.
2. **Check correctness.** Use the same seeded keys, hits, misses and
   duplicate policy for both implementations. Check every operation and
   verify final membership, counts and worker errors. Use range and
   overflow checks and HeapTrc in a separate validation build.
3. **Control the machine.** Record CPU quota, OS, compiler, flags, revision,
   worker count and seed. Rebuild both variants into separate unit
   directories with the same optimization level. Keep other jobs idle.
4. **Define the timed region.** Prebuild inputs, prefill the collection
   and park workers at a gate. Start a monotonic timer, release the gate
   and stop at the last finish. Keep printing and final validation outside
   that interval. Include setup if startup is the question.
5. **Repeat and alternate.** Discard a warm-up, alternate which build runs
   first and pair identical seeds. Save individual results. Compare the
   median and spread, then repeat surprising results on a fresh process.
6. **Check the cost elsewhere.** Sample latency in separate runs. Sort the
   samples and take the value at one-based position ceil(0.99 × sample
   count) for p99. Count completed reads too. A stalled reader contributes
   few samples. Record allocation totals separately from peak resident
   memory.
7. **Decide and publish.** State the workload, trade-off and cases where
   the original wins. Share the commands, raw data and revision. Keep an
   optimization optional when its benefit depends on workload shape.

For 40,000 operations in 2 ms, throughput is 20 million operations per
second. For a paired change from 5 ms to 2 ms, elapsed time falls by
60% and throughput rises by a factor of 2.5. The median of paired
percentage changes may differ from the ratio of two medians. The
[scaling report](../../benchmarks/scaling/report.py) computes both
throughput and paired time changes from the raw trials.

## Check the published evidence

Run these checks with Python 3 from the repository root. They verify
saved results without re-timing the workloads.

```sh
python3 tools/check_baseline.py
python3 benchmarks/dictionary/report.py --check
python3 benchmarks/scaling/report.py --check
```

For the complete timing method, see the [baseline and release rechecks](performance.md).
For a concrete example of a trade-off that changed a recommendation,
compare [writer contention](../../benchmarks/contention/README.md) with
[reader latency](../../benchmarks/reader-latency/README.md).
