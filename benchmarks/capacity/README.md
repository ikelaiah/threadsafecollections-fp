# Capacity planning and import costs

Does reserving space pay for itself? Compare the entire first import,
including the time spent reserving. See [capacity planning](../../docs/guides/capacity.md)
for the API, sizing rules and limitations.

## Upgrading without changing the caller

This [control](control-summary.csv) uses the same calls with the v1.7.0
tag and the proposed v1.8.0 source. The table shows median bulk import
time in milliseconds across 36 matched pairs. Negative changes mean less
elapsed time. The last column takes the median of the changes within pairs.

| Keys | Collection | Entries | v1.7.0 | v1.8.0 | Change | Paired change |
|---|---|---:|---:|---:|---:|---:|
| Integer | Striped Dictionary | 65,536 | 3.650 | 2.297 | −37.07% | −37.89% |
| String | Striped Dictionary | 65,536 | 6.853 | 5.326 | −22.27% | −17.94% |
| Integer | Dictionary | 49,152 | 1.319 | 0.876 | −33.53% | −29.64% |
| Integer | HashSet | 49,152 | 0.957 | 0.693 | −27.60% | −27.65% |
| Integer | HashSet | 65,536 | 1.309 | 1.318 | +0.67% | +2.03% |

The striped Dictionary can reuse the locks it holds during `AddRange`.
At 49,152 entries the ordinary tables can fit the import into 65,536
buckets exactly at 75% load. The earlier bulk calculation used 131,072.
In both full captures the integer Dictionary went from 2,234,688 to
1,710,400 heap bytes and the integer HashSet from 1,841,472 to
1,317,184 bytes. Each saved 512 KiB on this 64-bit system.

**Read trade-off.** Three of the 90 control comparisons exceeded a 5%
slowdown by ratio of medians. All were string lookups after bulk imports.
The 49,152-entry Dictionary took 6.81% longer (6.37% paired) and HashSet
6.96% longer (3.86% paired). Denser buckets can mean more comparisons.
The 65,536-entry HashSet also took 5.59% longer despite unchanged bucket
capacity (0.78% faster paired). The paired Deque snapshot at 65,536 strings
took 5.56% longer (4.59% by ratio of medians). Scheduling and allocator
noise matter. The separate captures below include larger swings in both
directions. There is no uniform 5% regression guarantee.

## When reservation helps

Times below include `EnsureCapacity` in the reserve column and use the
same current binary with and without that call. Each cell shows the
first and second capture, in milliseconds, for 65,536 entries.

| Keys | Operation | Default | Reserve |
|---|---|---:|---:|
| Integer | Dictionary single adds | 5.379 / 5.038 | 4.510 / 4.481 |
| String | Deque single pushes | 3.799 / 3.546 | 3.059 / 2.888 |
| String | Striped HashSet range | 5.180 / 5.228 | 3.251 / 3.900 |
| Integer | Deque range | 0.197 / 0.188 | 0.189 / 0.190 |
| String | HashSet range | 2.732 / 3.408 | 3.168 / 3.105 |

The first three workloads benefited in both captures. A range call on
a single table or Deque already plans its own growth. The extra call can
cost more than it saves. A reserved table allocates its index earlier.
It still allocates entry blocks on demand. Both captures agreed on all
90 combinations of median planned and filled heap bytes.

## Method

- Linux x86-64, AMD EPYC 9V74, four-CPU quota, pinned to logical CPU 2,
  FPC 3.2.2 with `-B -O3 -XX`, default locks and constructors, 16 stripes.
  This is a single-worker study. It does not measure waiting time under contention.
- [Workload](Capacity.pas) with prebuilt consecutive integers or
  `AnsiString` keys like `job-123`. Dictionary values are integers.
  Use individual adds or one range at 65,536 and one range at 49,152.
  A read checks all keys and values or copies and checks the whole Deque.
  Remove every entry, refill with the same calls without trimming or
  reserving again, then check contents again.
- `planned_bytes` and `full_bytes` are deltas in FPC `CurrHeapUsed` since
  just before construction. They exclude input preparation, peak memory
  and OS residency. `plan_ns` includes dispatch and timer overhead, even
  without reservation. `total_ms` is the median of the per-trial sum of
  planning and initial fill. Construction, heap sampling, validation,
  removal and refill are outside that sum. `bulk=1` denotes range calls.
- [Runner](run.py) launches a fresh process per trial, key type and
  mode, rotating mode order and alternating key order. Drop trial zero.
  Each [capture](raw.csv) and [repeat](repeat.csv) has 18 measured trials
  per cell across three modes. `v170` uses the tagged library, `default`
  and `reserve` use the current tree. The [control](control.csv) omits
  reservation and alternates baseline and default across 36 pairs.
  Consult the [summary](summary.csv), [repeat summary](repeat-summary.csv)
  and [control summary](control-summary.csv) before generalizing.

## Reproduce

Use a Linux checkout with tag v1.7.0, FPC, Python 3, Git and tar.
Choose an available CPU or omit `taskset -c 2` on other hosts.

```sh
out=$(mktemp -d)
taskset -c 2 python3 benchmarks/capacity/run.py > "$out/raw.csv"
taskset -c 2 python3 benchmarks/capacity/run.py > "$out/repeat.csv"
taskset -c 2 python3 benchmarks/capacity/run.py --control > "$out/control.csv"
python3 benchmarks/capacity/report.py "$out" --all
python3 benchmarks/capacity/report.py --all --check
```

The last command validates the checked-in samples. The [reporter](report.py)
also accepts a single capture named `raw.csv` when you omit `--all`.
