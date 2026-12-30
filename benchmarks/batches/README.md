# Batch consumption measurements

When a worker needs exactly 32 items, use a batch claim. When it can
use one item, keep the single call. Both paths are measured separately.
See [the algorithm and examples](../../docs/guides/atomic-batches.md).

## Four workers draining 8,192 integers

Median elapsed milliseconds over 12 pairs. A batch of 32 means 256
successful calls across the workers. For that case v1.5.0 uses a lock
token, checks the count, allocates the output and takes 32 items before
releasing the token. Single calls have no outer token in either version.

| Operation | v1.5.0 ms | v1.6.0 ms | Throughput ratio | Faster trials |
|---|---:|---:|---:|---:|
| HashSet, one | 86.809 | 1.306 | 66.45× | 12/12 |
| Striped HashSet, one | 17.433 | 5.052 | 3.45× | 12/12 |
| HashSet, 32 | 51.597 | 0.580 | 89.04× | 12/12 |
| Striped HashSet, 32 | 8.183 | 0.703 | 11.63× | 12/12 |
| Deque front, 32 | 0.746 | 0.255 | 2.93× | 12/12 |
| Deque back, 32 | 0.792 | 0.271 | 2.93× | 12/12 |

The large ordinary set ratio depends on repeatedly draining a bucket
array. In the candidate, switching from single calls to 32 at a time
reduced that median from 1.306 to 0.580 ms, about 2.25× throughput.
The rest of the historical comparison includes the bucket cursor.
In a separate build we forced the candidate's single take to restart at
bucket zero. The striped median rose from 5.052 to 15.301 ms with the
same prefix locking. This isolates the effect of scanning in this run.

## Costs and controls

- Holding one lock across a large batch can make competing workers wait.
  For a striped batch of 32, the median of the per-trial sampled p95s
  was 135 µs and the median gap between first and last worker finishes
  was 0.436 ms. That p95 uses just 32 samples per trial. Avoid extrapolating
  it to service latency. Large batches can have as few as one sample per worker.
- In that case the empty and populated striped set used 136,384 and
  297,376 bytes respectively in both builds. The cursor adds an Integer
  per table. Allocator rounding can hide field changes. Successful batches
  need a fresh result array. Heap deltas exclude workers and results.
- Short trials are noisy. In the 65,536-key four-worker lookup the striped
  candidate took about 9% longer. The front single-pop run was also slower.
  The first [longer check](guard.csv) used 262,144 operations with 1 and 4
  workers. Four-worker striped lookup went from 15.575 to 15.157 ms
  over 24 pairs. Across this first set of longer lookup and insertion workloads,
  median elapsed time increased by at most 2.4%. This does not establish
  a speedup for unrelated operations.
- The [managed-value run](payloads.csv) used a single worker, 32,768
  items and batches of 32, retaining outputs for verification. Striped
  strings took 62.05 vs 1.99 ms. Records containing an integer and string
  took 74.06 vs 2.08 ms on the striped set and 2.76 vs 1.16 ms on the
  front of the Deque.

## Checking the 5% regression target

We ran the longer check [a second time](repeat.csv). Four-worker ordinary
set lookups took 15.2% longer by the ratio of medians in that run.
We then restricted both processes to CPUs 0–3 and compiled both benchmark
drivers with the same v1.5.0 calling code for a [48-pair control](control.csv).
This controls the caller and eligible CPUs without pinning each thread.
The library still comes from the respective checkout. The x86-64
`Contains` instructions matched after normalizing addresses.

Each percentage below is candidate median time divided by baseline
median time minus one, except the final column, which takes the median
of individual paired changes. Positive values mean longer elapsed time.

| Set | Work | Workers | Run 1 | Run 2 | Control | Control paired |
|---|---|---:|---:|---:|---:|---:|
| Plain | Lookup | 1 | +2.4% | +2.9% | +1.9% | +1.2% |
| Plain | Lookup | 4 | -4.8% | +15.2% | +2.3% | -0.1% |
| Plain | InsertKeys | 1 | +1.6% | -0.8% | +0.2% | -0.3% |
| Plain | InsertKeys | 4 | -8.3% | +3.1% | -2.5% | -1.1% |
| Striped | Lookup | 1 | +0.3% | +7.1% | -4.9% | -4.0% |
| Striped | Lookup | 4 | -2.7% | +2.8% | -4.0% | +3.7% |
| Striped | InsertKeys | 1 | -8.3% | +3.4% | +7.0% | +3.5% |
| Striped | InsertKeys | 4 | +1.0% | -3.4% | -1.5% | -3.5% |

The 5% target did not hold in every run. Single-worker striped insertion
in the control was 7.0% slower by the ratio of medians and 3.5% slower
by median paired change. The largest differences varied by workload and
run. We cannot rule out regressions on other hosts. Recheck insertion and
lookup on the target machine before adopting solely for performance.

## Dictionary decision

The striped Dictionary stores strings under distinct integer keys in
the managed-value run. On the candidate, removing known keys individually
took 2.18 ms. Checking all 32 keys and removing them inside a whole-map
token took 2.98 ms. They offer different guarantees. This test has no
competing writers, missing keys or equivalent keys. It cannot predict
a specialized implementation. We kept the existing key-based API until
a workload defines duplicate, failure and callback requirements.

## Reproduce

Use Linux x86-64, FPC 3.2.2, Python 3.10+, Git with the v1.5.0 tag
and tar. The host used an AMD EPYC 9V74 with a four-CPU quota. From
this directory run the following commands.

```sh
python3 report.py --check
mkdir -p /tmp/tsc-batches
python3 run.py > /tmp/tsc-batches/raw.csv
python3 run.py --guard > /tmp/tsc-batches/guard.csv
python3 run.py --guard > /tmp/tsc-batches/repeat.csv
taskset -c 0-3 python3 run.py --control > /tmp/tsc-batches/control.csv
python3 run.py --payloads > /tmp/tsc-batches/payloads.csv
python3 report.py /tmp/tsc-batches
```

- [Driver](run.py) builds fresh executables with `-B -O3 -XX` from
  tagged sources and the current checkout. Rotate version order between
  trials. Discard trial zero. [Raw data](raw.csv) includes the restart
  variant for single set drains, sparse sets and exchanges. The restart
  variant changes only the single-take starting position and case selection.
- [Integer workload](Claims.pas) runs drains at 1, 2, 4 and 8 workers
  with sizes 1, 8, 32, 128 and 512. Use integer keys starting at zero
  and twice the item count as the capacity hint. Sparse uses 16 times
  the item count. Collision uses 1,024 keys with the same hash. Empty
  attempts 8,192 divided by batch size unsuccessful claims. Exchange
  replaces every claimed batch with fresh keys, one insertion per item.
  Lookup and InsertKeys partition distinct keys across workers.
- Time gate release through last worker finish with a monotonic clock.
  Include success checks, copying integers into worker output and clock
  reads around every eighth call starting with the first. Exchange samples
  exclude reinsertion, while elapsed time includes it. Check final size,
  duplicates and coverage outside timing. Heap samples are FPC
  CurrHeapUsed deltas at construction and just before the timed phase.
- [Payload workload](Payloads.pas) times just the loops and verifies
  identities, values and ordered results afterwards. [Summary](summary.csv)
  reports baseline median divided by candidate median, faster paired
  trials, median paired time change in percent, worker finish spread and
  median per-trial nearest-rank p95. Negative time changes mean less time.
  No ordering or fairness guarantee follows from the measurements.
