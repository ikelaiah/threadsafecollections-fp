# Dictionary key batches against v1.8.0

How much time does one dictionary call save when a worker needs several
specific keys together? The baseline takes a public `Lock` token for each
group and uses the v1.8.0 public methods under that token. A loop without
a token would allow other workers to change the group between calls.

## Four workers, 32 keys per group

Times are median milliseconds for 32,768 keys in the first default build
run. Both builds use the same dictionary type and key sequence in each
row. The speedup is the old median divided by the new median.

| Dictionary | Keys | Operation | v1.8.0 | v1.9.0 | Speedup |
|---|---|---|---:|---:|---:|
| Original | Integer | Read | 3.024 | 1.470 | 2.06× |
| Original | Integer | Claim | 4.521 | 2.117 | 2.14× |
| Original | Integer | Cleanup | 3.285 | 1.863 | 1.76× |
| Striped | Integer | Read | 3.305 | 2.154 | 1.53× |
| Striped | Integer | Claim | 6.071 | 3.044 | 1.99× |
| Striped | Integer | Cleanup | 4.230 | 2.665 | 1.59× |
| Original | String | Read | 4.054 | 2.466 | 1.64× |
| Original | String | Claim | 6.489 | 3.606 | 1.80× |
| Original | String | Cleanup | 4.706 | 2.556 | 1.84× |
| Striped | String | Read | 4.118 | 3.144 | 1.31× |
| Striped | String | Claim | 6.754 | 4.026 | 1.68× |
| Striped | String | Cleanup | 4.107 | 3.739 | 1.10× |

The repeat put the four claim ratios between 1.83× and 2.06×. All four
claim comparisons favored the batch in every measured pair of both runs.
Across the three standard captures, batch medians were faster in 215 of
216 grouped comparisons. The exception was striped cleanup of eight
strings with four workers in the first run, 6.676 versus 6.639 ms.
The small difference changed direction in the repeat.

Each batch acquires the whole dictionary once. Striped batch operations
serialize even disjoint requests. These measurements compare two ways
to obtain that guarantee. Single calls on unrelated keys can use
different stripes independently. Measure tail latency separately if that
matters to your application.

## Check existing single-key calls

Some short single-key cases were slower. The largest paired slowdown
was 16.99% for four workers removing integers on the original dictionary
in the adaptive build. In the larger controls that case measured 1.21%
slower by paired change. Across all 32 larger controls the median paired
changes ranged from 5.14% faster to 1.50% slower. For four workers removing
strings on the original default dictionary, the ratio of medians was
0.936× even though the paired change was −0.41% and each version won
16 pairs. The single-key results vary with the workload and statistic.
These runs cannot rule out smaller regressions.

## Reproduce on Linux

Use an x86-64 Linux checkout with the v1.8.0 tag, Free Pascal 3.2.2,
Python 3 and four available logical CPUs. The recorded machine exposed
an AMD EPYC 9V74 and had a four-CPU quota. Adjust affinity for your host.
Run from this directory and save new captures separately when comparing
with the checked-in files.

```sh
taskset -c 0-3 python3 run.py > default.csv
taskset -c 0-3 python3 run.py --adaptive > adaptive.csv
taskset -c 0-3 python3 run.py > repeat.csv
taskset -c 0-3 python3 run.py --controls > controls-default.csv
taskset -c 0-3 python3 run.py --controls --adaptive > controls-adaptive.csv
python3 report.py
python3 report.py --check
```

[run.py](run.py) compiles [KeyBatches.pas](KeyBatches.pas) against
`git archive v1.8.0 src` and the current source with `-B -O3 -XX`.
`--adaptive` defines `TSC_ADAPTIVE_DICTIONARY` in both builds. This
changes the eligible original dictionary. The striped class retains its
independent locks in both builds.

- Each case starts with a fresh default dictionary (16 stripes for
  striped), consecutive integer or prebuilt `job-N` string keys and
  integer values. One or four workers each get a contiguous, disjoint
  slice. All requests hit. Sizes are 8, 32 and 256.
- Timing uses the monotonic clock from opening the start gate to the
  latest worker finish. Construction, prefill and thread setup occur
  beforehand. Workers copy returned values to their output buffers
  inside the timed loop. The driver checks each worker's results after
  it finishes and verifies the final count.
- `ReadGroup` compares a fresh array and repeated `TryGetValue` calls
  with `TryGetValues`. `Claim` adds a second pass of `Remove` calls
  to that baseline and compares it with `TryRemoveBatch`. The baseline
  relies on the generator for uniqueness and has weaker exception
  guarantees. `Cleanup` counts successful removals versus `RemoveRange`.
- `ReadOne` and `EraseOne` compare individual `TryGetValue` and `Remove`
  calls without an outer token in either build. The additional controls
  compile the same single-key driver in both builds, quadruple the key
  count to 131,072 and double the trial count.
- The driver alternates version order and varies the order of key types.
  [report.py](report.py) validates the grid and discards trial zero.
  [summary.csv](summary.csv) reports 16 pairs per standard case or 32
  per additional control. `paired_pct` is the median of the individual
  percentage changes in elapsed time. Negative means faster. `wins`
  counts pairs with lower elapsed time on the new build. The ratio of
  independent medians can differ from the median paired change.

The captures do not establish performance for missed keys, retries,
expensive callbacks, hot keys, large managed values or other machines.
See the [guide](../../docs/guides/dictionary-batches.md) for correctness,
space costs and the reasons to keep batch sizes bounded.
