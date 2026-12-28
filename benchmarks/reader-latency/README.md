# Batch size and reader latency

## Choosing a starting point

- **Default locking with active readers.** Try batches of two if duplicate
  keys can be replaced. On the release candidate, integer writer time fell
  26% with a 2% higher reader p99. For strings, writer time fell 46% and
  reader p99 fell 12%. Four improved writer time further at the cost of
  fewer reads per second.
- **Adaptive locking with active readers.** Keep individual adds when
  reader latency matters. The array overload takes all locks. Batches
  of two slowed both writers and readers in the adaptive follow-up.
- **Writer-only imports.** See the [writer-only comparison](../contention/README.md).
  Batches of 256 performed well there. With concurrent readers, that size
  raised default integer reader p99 from 18.66 µs to 2,741 µs in the broad
  candidate run, while completed reads fell from 1.39 million to 26,314 per
  second. In one trial a reader completed only 19 calls.
- **Duplicates.** Add rejects duplicates. AddRange replaces existing values
  and exposes changes a batch at a time. Use Add or TryAdd when callers
  depend on individual insertion semantics.

### Small batches on v1.0.1-rc.1

These are within-run comparisons at default capacity with default locking.

| Key | Batch | Writer ms | Reads/s | Reader p99 µs |
|---|---:|---:|---:|---:|
| Integer | 1 | 31.22 | 1,405,188 | 18.60 |
| Integer | 2 | 23.18 | 1,340,120 | 19.03 |
| Integer | 4 | 19.30 | 1,136,049 | 21.96 |
| String | 1 | 134.12 | 592,045 | 32.96 |
| String | 2 | 72.58 | 612,363 | 29.13 |
| String | 4 | 56.34 | 465,492 | 36.09 |

[Small-batch results](fine/results.md) · [Candidate samples](fine/rc.csv) ·
[Branch samples](fine/branch.csv). This follow-up repeats 1 and 8 as
controls. Compare widths within each run because host scheduling differs.

### Does the resize change help?

In the broad run at default capacity, the branch finished writing sooner
in 190 of 392 matched cases and had a lower reader p99 in 173. Across
pairs, median relative change was +0.8% for writer time and +4.3% for p99.
These are descriptive totals across seven widths, two key types, two
locking modes and 14 trials. The pairs share a host and are correlated.
Pre-sized controls, which skip resizing, also varied. These results do
not show a consistent application benefit from merging the resize change.

## Reading the tables

[Broad run, 112 configurations](results.md) · [Candidate samples](rc.csv) ·
[Branch samples](branch.csv) · [Pascal driver](Readers.pas)

Each row summarizes 14 measured trials after excluding trial 0. A smaller
writer time means higher insertion throughput. A higher read rate means
readers completed more calls per second during the import. Compare these
with the tail and gap measures before choosing a batch size.

- Writer ms spans gate release through completion of the last writer.
  Wins count trials faster than individual Add calls in the same trial.
- Reads/s combines completed lookups from both readers divided by writer
  time. Read counts alone favor longer imports.
- p50, p95 and p99 are nearest-rank call latencies. Each trial uses the
  larger of the two readers' percentiles to avoid hiding a slow reader.
  Timings include monotonic clock overhead and scheduling delays.
- Gap is the longest interval with no completed read for either individual
  reader, including gate release to first completion and last completion to
  writer finish. A reader with no completions has a gap equal to writer time.
- Time, rate, percentile and gap columns show medians of per-trial values.
  Worst gap is the largest observed across all trials. Fewest reads is the
  minimum number completed by one reader in any measured trial. When a
  reader starts fewer than 100 calls, its p99 is its maximum. Check gaps
  and throughput especially carefully for large batches.

## Method

Two writers insert 50,000 distinct keys each. Two readers continuously look
up a separate set of 16,384 existing keys. All four workers share a map and
start behind one gate. Reader sequences use different starting offsets and
cover all prefilled keys before repeating. Integer keys or short AnsiStrings
map to integers. Inputs use a fixed writer shuffle (seed 137). String queries
are built separately. The driver verifies every lookup and checks the count
and every value after each run.

Width 1 uses Add. Other widths use the array overload of AddRange with
a shorter final batch if needed. Time includes preparing and freeing each
worker's batch buffer. It excludes thread creation, input generation,
construction, prefill, sorting and verification. Default capacity grows
during insertion. Pre-sized maps start with 262,144 buckets. Readers use a
closed loop, issuing the next call after the previous call returns. They do
not model an external queue of requests arriving at a fixed rate.

Each reader records timestamps to its own preallocated buffer. It checks
the stop flag every 32 lookups. Calls starting after the writer window are
discarded. A lookup straddling the end contributes its full latency but
does not count toward completed reads. The gap is clipped to the window.
There is no claim that a gap measures lock wait alone.

Each trial runs both builds sequentially in alternating order for each key
type and mode. Width and capacity order rotate. The driver uses fresh maps
per case. The host was Linux x86-64 with a four-CPU quota and FPC 3.2.2
using -B -O3 -XX. Scheduling varies on this shared host. These are local
measurements, not service guarantees.

## Reproduce

Use a Git checkout with the v1.0.1-rc.1 tag (4e798a7) and the resize
experiment (cd3c1ed), Linux, Bash, coreutils, FPC with FCL and Python 3.10+.
The experiment lives on a separate branch. If the commit or tag is missing,
fetch it before running the benchmark from the repository root.

```bash
git fetch origin perf/dictionary-insertion tag v1.0.1-rc.1
```

```bash
bash benchmarks/reader-latency/run.sh
bash benchmarks/reader-latency/run.sh fine
python3 benchmarks/reader-latency/test_report.py
```

The runner exports each revision's src directory, builds with separate unit
directories and writes CSVs and tables under a fresh build-temp directory.
Tests validate the checked-in samples and tables. To regenerate the tables
for another run, pass its directory to report.py and append `fine` for the small-batch run.
