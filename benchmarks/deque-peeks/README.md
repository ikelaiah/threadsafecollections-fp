# Deque previews versus full snapshots

How much does it cost to inspect the next group of jobs? This comparison
uses one worker and a full, wrapped deque. Both paths take one lock.
`ToArray` copies all N items. The caller can then read either end of that
array. A batch peek copies only K items into a new array in pop order.

Median nanoseconds per call, rounded on Linux x86-64, AMD EPYC 9V74,
Free Pascal 3.2.2 with `-B -O3 -XX`. Each pair of numbers is front / back.

| Type | N | K | ToArray | Batch peek |
|---|---:|---:|---:|---:|
| Integer | 64 | 8 | 166 / 163 | 57 / 57 |
| Integer | 64 | 64 | 163 / 164 | 163 / 163 |
| Integer | 4096 | 32 | 8110 / 7980 | 101 / 101 |
| Integer | 4096 | 4096 | 7976 / 8024 | 7833 / 7790 |
| AnsiString | 64 | 8 | 625 / 621 | 120 / 120 |
| AnsiString | 64 | 64 | 627 / 609 | 590 / 592 |
| AnsiString | 4096 | 32 | 36083 / 36080 | 320 / 330 |
| AnsiString | 4096 | 4096 | 36159 / 35650 | 36940 / 36785 |

The dominant difference is how many items get copied. At full length
the string preview on the larger queue took up to 3.2% longer. This
compares two calls on the same build. It does not measure a change in
`ToArray` between releases or predict waiting time for concurrent workers.

## Reproduce

From this directory on Linux, select an available CPU and run the following.

```sh
taskset -c 0 bash run.sh > results.csv
python3 report.py
```

[Peek.pas](Peek.pas) alternates the order of the calls by trial. It uses
a monotonic clock and reuses the output variable within each timed loop.
Setup, final array disposal and verification of the last result are outside
the timer. For back reads the verifier indexes the full array in reverse.
[report.py](report.py) checks all 416 samples in [results.csv](results.csv),
drops the warm-up pair and takes the median of 12 per-call averages.
Each average covers 20,000 calls at N = 64 or 1,000 calls at N = 4096.
