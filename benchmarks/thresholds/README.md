# Exact threshold checks on striped collections

For a small batch in a populated collection, use `HasAtLeast` when
you only need a yes or no. For the total, keep using `Count`.
See [how the locks work](../../docs/guides/lock-striping.md#exact-threshold-checks).

With four readers, checking for 32 entries took 3.17 ms per 40,000
queries on the striped Dictionary, down from 34.09 ms. On the striped
HashSet it took 3.04 ms, down from 29.68 ms. Each won all 12 pairs.
Checking an empty Dictionary took 34.90 ms, up from 31.10 ms. A full
scan has no locks to skip. Treat small differences with mixed wins
as uncertain.

## Method

- Linux x86-64, AMD EPYC 9V74, four CPU quota, FPC 3.2.2, `-B -O3 -XX`.
  Both classes use 16 stripes, default hashes and integer keys 0–4095
  except for the empty case. Keys concentrated in the last stripe can
  force full scans even for small thresholds.
- NonEmpty and Empty ask whether any entry exists. The v1.4.0 baseline
  uses `Count >= 1` for the Dictionary and `not IsEmpty` for the HashSet.
  v1.5.0 uses `not IsEmpty` for both. SmallBatch, HalfFull and TooFew
  compare `Count >= N` with `HasAtLeast(N)` for 32, 2048 and 4097.
- Divide 40,000 queries evenly across the readers. Measure gate release
  to last finish with a monotonic clock, checking each Boolean and
  verifying the final size outside timing. No writers run in this study.
  The results describe read throughput, not latency or writer fairness.
- Alternate version order, discard trial 0, report median milliseconds
  over 12 pairs and divide baseline median by candidate median. Wins
  count faster candidate trials. Each row is a separate workload.

From this directory with the v1.4.0 Git tag available, run
`python3 run.py > fresh.csv` to repeat. Run `python3 report.py` to
validate the [recorded trials](raw.csv) and regenerate the table.

| Collection | Query | Readers | v1.4 ms | v1.5 ms | Speed ratio | Wins |
|---|---|---:|---:|---:|---:|---:|
| Dictionary | NonEmpty | 1 | 15.666 | 1.549 | 10.11× | 12/12 |
| Dictionary | NonEmpty | 4 | 37.665 | 3.009 | 12.52× | 12/12 |
| Dictionary | SmallBatch | 1 | 15.601 | 1.499 | 10.41× | 12/12 |
| Dictionary | SmallBatch | 4 | 34.091 | 3.168 | 10.76× | 12/12 |
| Dictionary | HalfFull | 1 | 15.825 | 7.881 | 2.01× | 12/12 |
| Dictionary | HalfFull | 4 | 31.770 | 18.995 | 1.67× | 12/12 |
| Dictionary | TooFew | 1 | 15.748 | 14.967 | 1.05× | 11/12 |
| Dictionary | TooFew | 4 | 31.101 | 32.915 | 0.94× | 6/12 |
| Dictionary | Empty | 1 | 15.733 | 15.092 | 1.04× | 10/12 |
| Dictionary | Empty | 4 | 31.098 | 34.903 | 0.89× | 5/12 |
| HashSet | NonEmpty | 1 | 15.198 | 1.533 | 9.91× | 12/12 |
| HashSet | NonEmpty | 4 | 30.336 | 2.595 | 11.69× | 12/12 |
| HashSet | SmallBatch | 1 | 15.146 | 1.460 | 10.37× | 12/12 |
| HashSet | SmallBatch | 4 | 29.680 | 3.041 | 9.76× | 12/12 |
| HashSet | HalfFull | 1 | 15.132 | 7.788 | 1.94× | 12/12 |
| HashSet | HalfFull | 4 | 30.291 | 19.207 | 1.58× | 12/12 |
| HashSet | TooFew | 1 | 15.510 | 14.788 | 1.05× | 11/12 |
| HashSet | TooFew | 4 | 35.112 | 37.894 | 0.93× | 5/12 |
| HashSet | Empty | 1 | 15.621 | 14.813 | 1.05× | 11/12 |
| HashSet | Empty | 4 | 33.033 | 35.516 | 0.93× | 6/12 |
