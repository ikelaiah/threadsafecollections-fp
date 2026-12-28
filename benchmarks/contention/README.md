# Insertion contention

For bulk imports of unique keys, try the existing array overload of
`AddRange`. Give each writer its own buffer. When the map also serves readers, see the
[reader latency experiment](../reader-latency/README.md) before choosing
a batch size. For four workers, 256 was fastest among the tested median times
with both locking modes and both key types.

**Keep individual calls when duplicate handling or visibility matters.**
`Add` rejects duplicates. `AddRange` updates an existing key, including
duplicates within the batch. It holds the destination lock for the batch.
Other threads may wait longer per call. These measurements cover overall
completion time for writers. They do not establish reader latency, fairness
or rollback on errors.

## Published candidate

Median milliseconds for 100,000 unique keys on four workers from a fresh
dictionary at default capacity. Times include creating, filling and releasing
the per-worker buffers. Timings use ordinary builds without trace probes.

| Key | Locking | Add | 16 | 64 | 256 | 256 faster than Add |
|---|---|---:|---:|---:|---:|---:|
| Integer | Default | 23.48 | 13.25 | 10.76 | 7.77 | 12/12 |
| Integer | Adaptive | 19.66 | 13.89 | 11.67 | 8.97 | 11/12 |
| String | Default | 47.51 | 29.70 | 22.73 | 16.58 | 12/12 |
| String | Adaptive | 51.00 | 29.73 | 21.77 | 17.02 | 12/12 |

Batching 25,000 entries per worker in groups of 256 reduces public insertion
calls across all workers from 100,000 to 392. The array overload also plans
capacity for each batch. Pre-sizing avoids resize calls entirely, yet the
bulk advantage persisted. The two APIs use different internal paths, so
this test cannot attribute the whole improvement to locking.

## Where time went

On the candidate with four workers and default locking, instrumented
individual adds averaged 2.22 µs to acquire the integer dictionary lock
and 3.08 µs for strings (medians of per-trial averages). Ordinary inserts
held it for 199 ns and 385 ns on average. The 14 inserts that grew the
table held it for a combined 3.78 ms and 4.50 ms per run, respectively.
Only 2.91% and 2.63% of summed acquisition time overlapped those measured
growth holds. The corresponding ordinary overlaps were 17.68% and 24.34%.

Overlap measures time coincidence. The remainder includes unobserved
lock entry and exit, scheduling, handoff and clock overhead. Do not infer
that the remainder was idle or attribute it all to one cause. Long growth
holds can still matter for individual requests. Pure adds start in
single-lock mode and do not exercise lookup-triggered striping.

- [Candidate tables](rc.md), [batch samples](rc-batches.csv) and
  [lock summaries](rc-locks.csv) use v1.0.1-rc.1 at 4e798a7.
- [Experimental tables](branch.md), [batch samples](branch-batches.csv)
  and [lock summaries](branch-locks.csv) use the resize change at cd3c1ed.
  Both builds showed the batching benefit. They ran in separate sessions.
  Use paired comparisons within each build. Differences between builds
  do not isolate the effect of the resize change.

## How to read each report

The first table gives milliseconds per 100,000 operations. Each cell is a
median over 12 trials after discarding trial zero. Wins compare 256 and Add
in the same trial. Reserved 0 uses default capacity. Reserved 1 requests
200,000 buckets before timing, rounded to 262,144. Width 1 calls Add.
Wider batches call AddRange with a shorter final batch as needed.

The second table uses a separate instrumented executable. Cells are medians
of seven trial summaries after trial zero. Acquire and ordinary hold are
per-trial means. p99 is the 99th percentile of acquisition time. Growth ms
is summed hold time of growth-triggering calls. Overlap columns give the
fraction of total acquisition time spent inside the corresponding measured
hold intervals, counting concurrent waiters separately. Raw CSV columns
ending in ns are nanoseconds. Wait and hold totals sum across workers.

The trace build copies source to a fresh directory, inserts monotonic clock
probes immediately around primary acquisition and just before release, and
records bucket growth. The probes perturb contention. Each worker writes
its own preallocated slice after release. The analyzer checks that holds are
disjoint and that growth follows the expected sequence of doublings.
It integrates the time intersections with every acquisition interval.
Only the CSV summaries are checked in. Binary event buffers are reused.

## Reproduce

Linux x86-64, FPC 3.2.2 with FCL, Bash, coreutils and Python 3.10+. Only
the diagnostic and its tests need NumPy. The original host had a four-CPU
quota. Both executables use `-B -O3 -XX`, with separate compiler output
directories per key type and locking mode. Use a quiet machine and run the
two commands sequentially. Each prints its own output directory.

```bash
bash benchmarks/contention/run.sh
python3 benchmarks/contention/trace.py
python3 benchmarks/contention/report.py PATH_TO_BATCHES/batches.csv PATH_TO_LOCKS/locks.csv
python3 benchmarks/contention/test_report.py
```

To repeat a historical run, copy this benchmark directory into a clean
export of the desired revision alongside its src directory. The driver
shuffles integer keys 0–99,999 or prebuilt strings key-100000 through
key-199999 with seed 137. Values are integers. Each worker gets a disjoint
slice of that same permutation. The driver rotates worker, capacity and
width order by trial. Each trial launches a new process per mode and key
type. Time runs from gate release to last worker completion, excluding
thread creation, map construction, verification and destruction. Each
case verifies the count and every value after timing.
