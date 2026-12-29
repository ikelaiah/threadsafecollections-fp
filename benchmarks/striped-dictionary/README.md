# Striped Dictionary measurements for v1.4.0

For concurrent operations on unrelated keys, try 16 stripes first. Recheck
exact counts and hot keys before switching. See the [API and locking
rules](../../docs/guides/dictionary.md#striped-dictionary).

## Four workers

Median throughput in millions of operations per second, computed from
median elapsed time in the [18-trial repeat](repeat.csv). The comparison
is against the original v1.3.2 default, with identical inputs and total
initial capacity hints.

| Operation | v1.3.2 | 16 stripes | Throughput ratio |
|---|---:|---:|---:|
| Integer hit | 7.287 | 21.278 | 2.92× |
| String hit | 1.716 | 11.396 | 6.64× |
| Integer mixed | 5.478 | 18.633 | 3.40× |
| String mixed | 1.505 | 10.936 | 7.27× |
| Integer insert | 5.015 | 10.232 | 2.04× |
| Independent integer increments | 3.455 | 13.064 | 3.78× |
| Increments on one integer key | 3.517 | 4.002 | 1.14× |
| Exact count of integer map | 11.533 | 0.904 | 0.08× |

The striped implementation won all 18 paired four-worker hit and mixed
trials for each key type. Exact counts lost all 18. Contended updates
on one integer key won 13, with little benefit compared with independent
increments. Workloads that call Count after every insertion can give up
the gains from concurrent insertion.

## How many stripes?

[Full sweep](raw.csv), four workers, integer keys. Times are median
milliseconds for 40,000 operations. Empty bytes are the FPC heap delta
for one dictionary before inserting anything.

| Variant | Hit | Mixed | Exact count | Empty bytes |
|---|---:|---:|---:|---:|
| v1.3.2 default | 6.37 | 7.43 | 3.64 | 2,368 |
| v1.3.2 adaptive | 3.33 | 8.56 | 9.08 | 2,592 |
| v1.4.0 original | 6.46 | 7.11 | 3.39 | 2,368 |
| 4 stripes | 3.45 | 3.45 | 13.74 | 3,328 |
| 8 stripes | 2.74 | 2.90 | 24.65 | 4,512 |
| 16 stripes | 1.84 | 1.95 | 34.48 | 6,880 |
| 32 stripes | 1.72 | 1.92 | 70.98 | 11,616 |
| 64 stripes | 1.68 | 1.93 | 140.68 | 21,088 |

For this workload, moving from 16 to 64 barely changed mixed time while
quadrupling count time. At eight workers, 64 stripes reduced integer
mixed time from 2.52 to 1.93 ms. The host has a four-CPU quota.
The default of 16 for the new class balances these costs on this host.

The goal of less than 10% additional single-worker time was not met
uniformly. With 16 stripes the sweep showed +10.62% on integer inserts,
+10.74% on string hits and +19.70% on string mixed operations. In the
repeat the corresponding median paired changes were +2.52%, −2.99%
and −9.21%. Exact counts consistently took about eleven times as long
with one worker. Short trials vary with scheduling. Keep the original
class for frequent whole-map calls and test your actual hardware.

## Reproduce

The checked-in trials use [90ef3e1](https://github.com/ikelaiah/threadsafecollections-fp/commit/90ef3e1a3df92db421a20d0e644026f6abefcb65) for the v1.4.0 implementations. A later constructor change removes an FPC warning during specialization. The timed regions exclude construction.

Use a checkout with tag v1.3.2, Linux x86-64, Python 3 and FPC 3.2.2.
Run from this directory. Each command prints a new build directory first.

```sh
python3 run.py --baseline
python3 run.py
python3 run.py --repeat
python3 report.py --check
```

The final command verifies the checked-in [summary](summary.csv).
To summarize fresh measurements, copy each generated raw.csv into an
empty directory as baseline.csv, raw.csv and repeat.csv respectively,
then pass that directory to `python3 report.py` as the positional argument.

- AMD EPYC 9V74, five visible logical CPUs, four CPU quota, -B -O3 -XX.
  [Baseline](baseline.csv) uses v1.3.2 default and adaptive locks.
  The sweep adds the current original class and five stripe counts.
  The repeat compares v1.3.2 default, current original and 16 stripes.
  Only the adaptive variant defines TSC_ADAPTIVE_DICTIONARY.
- Each variant starts with a 256-bucket hint. Trials use separate
  processes per variant and key type. Discard the first trial per run.
  Baseline and sweep use trials 0–8. Repeat uses 9–27. Rotate variant
  and worker order, alternate key order and shuffle with seed 137 + trial.
- Each case starts with a fresh map, prefilled except for InsertNew.
  Split 40,000 operations evenly over 1, 4 or 8 workers. String queries
  use separate buffers. Hit reads each key. Mixed reads 50%, replaces
  25% and removes 25% on distinct keys. Increment calls AddOrUpdate
  once per key. HotKey increments the same key 40,000 times. ExactCount
  repeatedly reads the exact size of a stable map.
- Measure gate release to last finish using the monotonic clock, including
  per-operation checks. Verify final count and every key/value after timing.
  Spread is the gap between first and last finish, not a latency percentile
  or a fairness guarantee. Heap columns measure CurrHeapUsed after warming
  the allocator, with input buffers already allocated. They exclude peak
  RSS and thread stacks.
- The summary compares each time with the default in the same run and
  trial. Negative paired percentages mean less time. The median of paired
  changes may differ from the ratio of medians. This study makes no claim
  about tail latency, other architectures or arbitrary key distributions.
