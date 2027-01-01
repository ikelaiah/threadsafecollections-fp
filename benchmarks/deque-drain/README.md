# Taking up to a maximum from a deque

A worker draining 65,541 items in groups of 32 will take 2,048 full
groups and one group of five. One way to do this safely is to hold a
`Lock` token, read `Count`, select the smaller amount and call the exact
pop method. A bounded pop checks the count directly under its own lock.
It saves a token and avoids re-entering the lock for each public call.

## Results

Median milliseconds per complete drain. Each cell lists front / back.
Both paths use the same build and return arrays in the same order.

| Type | Maximum | Token and exact pop | Bounded pop |
|---|---:|---:|---:|
| Integer | 1 | 8.424 / 8.348 | 3.865 / 4.031 |
| Integer | 8 | 1.270 / 1.262 | 0.765 / 0.774 |
| Integer | 32 | 0.603 / 0.596 | 0.487 / 0.481 |
| Integer | 128 | 0.432 / 0.424 | 0.408 / 0.403 |
| AnsiString | 1 | 9.534 / 9.604 | 4.999 / 4.941 |
| AnsiString | 8 | 2.075 / 2.130 | 1.512 / 1.538 |
| AnsiString | 32 | 1.357 / 1.348 | 1.204 / 1.182 |
| AnsiString | 128 | 1.151 / 1.163 | 1.120 / 1.119 |

With groups of eight the bounded call saved about 40% of elapsed time
for integers and 27% for strings. At 128 the difference fell to 3–6%.
Larger batches already spread the token cost over more jobs. The
one-item row compares two array APIs. For one job use the scalar pop.

## Reproduce

Run from this directory on Linux with an available CPU. The original run
used AMD EPYC 9V74, x86-64 and Free Pascal 3.2.2 with `-B -O3 -XX`.

```sh
taskset -c 0 bash run.sh > results.csv
python3 report.py
```

[Drain.pas](Drain.pas) prebuilds the input and fills a fresh deque before
each measurement. A single worker times the drain with a monotonic clock,
including output checks, reference handling and the final empty call.
[report.py](report.py) validates all 544 [measurements](results.csv),
drops the warm-up pair, and compares medians of 16 trials with alternating
order. This isolates two ways to implement the same operation. It does
not measure contention, waiting time or changes across compiler versions.
