# Dictionary scaling on Linux

At four workers, **adaptive locking led on successful lookups** in this
run. For short strings, the five adaptive batches took 13.1–28.0 ms versus
51.1–99.5 ms by default and 61.2–93.5 ms for locked TDictionary. For
integers, adaptive took 7.8–26.1 ms versus 13.1–32.5 ms by default and
8.4–28.8 ms for locked TDictionary. Those integer ranges overlap. Even
the fastest four-worker integer median exceeded its one-worker time.

**Mixed access changes the ranking.** With four workers, locked TDictionary
led on integers at 13.95 ms versus 20.72 ms adaptive and 21.18 ms default.
On strings, adaptive led at 50.70 ms. Removals still require exclusive
access. The mixed workload changes two variables at once, so it cannot
isolate the cost of deletion.

**Insertion remains a separate bottleneck.** The primary lock serializes
allocation. Pure inserts start in single-lock mode and never trigger
lookup-driven striping. With one worker, pre-sizing cut the default string
insertion median from 27.44 to 19.72 ms. With two workers, it rose from
55.08 to 61.18 ms. Moving allocation outside the timer and avoiding
rehashes can both affect the outcome. Profile allocation and lock wait time
separately before changing the growth policy.

**Memory matters for small maps.** Adaptive added 224 bytes per eligible
dictionary, about 54% extra when empty and 0.005% at 100,000 keys.
SortedFGL used the least heap here. The default dictionary used more heap
than locked TDictionary for integers and less for strings.

Keep the default for general use. Try adaptive for contended read-heavy
maps and compare both builds using the [validation policy](../../docs/guides/performance.md#maintainer-led-performance-validation).
These samples cover one Linux host and five measured batches per case in each run.

## Repeat run at four workers

The [repeat samples](repeat.csv) come from rebuilding the same driver from
the candidate ZIP on this host. Each cell gives the first and repeat medians
in ms per 100,000 operations. Adaptive led both lookup workloads and mixed
string access twice. **Mixed integer rankings reversed**, as did the
default versus adaptive ranking for fresh string inserts. No consistent
winner emerged for those cases. Heap measurements were identical.

| Key | Workload | Default | Adaptive | Locked TDictionary | Sorted TFPGMap |
|---|---|---:|---:|---:|---:|
| integer | Hit | 20.76 / 21.28 | 10.36 / 7.79 | 14.00 / 15.65 | 58.33 / 57.57 |
| integer | Mixed | 21.18 / 25.37 | 20.72 / 14.92 | 13.95 / 17.34 | 150.36 / 146.39 |
| integer | InsertNew | 22.50 / 25.09 | 21.58 / 17.43 | 21.60 / 22.60 | — |
| integer | Presized | 23.69 / 18.83 | 26.27 / 17.55 | — | — |
| string | Hit | 67.84 / 70.79 | 18.14 / 17.70 | 71.35 / 84.86 | 197.15 / 180.91 |
| string | Mixed | 66.16 / 58.03 | 50.70 / 47.99 | 85.68 / 86.54 | 397.38 / 391.04 |
| string | InsertNew | 57.23 / 47.66 | 53.80 / 61.17 | 169.20 / 139.69 | — |
| string | Presized | 37.97 / 45.37 | 62.31 / 53.83 | — | — |

## Method

This [Free Pascal map comparison](https://www.benibela.de/fpc-map-benchmark_en.html)
inspired the choice of workloads. All timings here come from one machine and
the same local driver. Published scores from other machines are excluded.

- Debian 13, x86-64, Linux 6.18.64, AMD EPYC 9V74, FPC 3.2.2, `-B -O3 -XX`.
  Five logical CPUs were visible to the process. The cgroup allowed 400 ms of
  CPU per 100 ms. Eight and sixteen workers exceed that quota.
- Library sources at [7b94bad](https://github.com/ikelaiah/threadsafecollections-fp/commit/7b94badce08e609ff155a1cca0ddc6bdbeb72816).
  DefaultMap uses the standard build. Adaptive adds `-dTSC_ADAPTIVE_DICTIONARY`.
  Locked wraps Generics.Collections.TDictionary in a TCriticalSection.
  SortedFGL does the same for sorted fgl.TFPGMap. Each operation takes the
  wrapper lock once. SortedFGL also maintains key order, which costs extra
  when inserts or deletes shift entries. Only one worker runs its random
  insertion test. Dashes mark skipped cells.
- Each trial starts a new process per map and key type. The driver rotates
  map and worker order. Trial zero is discarded. Each reported time is the
  median of five batches. Each batch starts with a fresh map. Worker count
  changes how the same 100,000 operations are divided among threads.
- The keys are 0 through 99,999 or separately allocated short AnsiStrings
  such as `key-100000` through `key-199999`. Values are integers. Lookups
  and mixed tests start with ascending keys. A seeded shuffle (137) visits
  each key once. Mixed batches do 90,000 successful reads, 5,000 existing-key
  updates and 5,000 removals on disjoint keys. No hot keys or misses are timed.
- A monotonic clock measures gate release through the last worker finishing.
  This includes dispatch and checking each read. Thread creation, prefill,
  map construction, final verification and destruction are excluded.
  Fresh inserts use Add in shuffled order. Pre-sized inserts request 200,000
  initial buckets in the constructor, rounded to 262,144. These figures
  exclude the initial allocation cost and do not measure total startup time.
- Heap deltas use GetFPCHeapStatus.CurrHeapUsed before construction, after
  construction and after sequential fill on the main thread, following a
  one-key warmup. They include wrapper locks and exclude prebuilt key
  buffers, worker stacks, peak resize allocations and process overhead.
  Every timed batch checks the final count and all expected values or absences.

## Reproduce

Run from the repository root on Linux with Bash, coreutils, Python 3.10+
and Free Pascal with FCL installed.

```bash
bash benchmarks/dictionary/run.sh
python3 benchmarks/dictionary/report.py --check
```

The script writes a fresh directory under build-temp with separate compiler
outputs, raw.csv and results.md. The second command validates the checked-in
[raw samples](raw.csv) and tables. To summarize another run, pass its CSV path
to [report.py](report.py). See [Scaling.pas](Scaling.pas) for the driver.

## First run results

Times are **milliseconds per 100,000 operations**, lower is faster. Column
headings are worker counts. Compare across rows at a fixed worker count to
choose a map, then across a row to see how contention affects elapsed time.

### Successful lookups

| Key | Map | 1 | 2 | 4 | 8 | 16 |
|---|---|---:|---:|---:|---:|---:|
| integer | DefaultMap | 5.81 | 14.66 | 20.76 | 15.49 | 19.78 |
| integer | Adaptive | 5.37 | 7.85 | 10.36 | 10.13 | 10.32 |
| integer | Locked | 4.34 | 10.01 | 14.00 | 17.10 | 16.12 |
| integer | SortedFGL | 20.79 | 53.62 | 58.33 | 41.49 | 45.49 |
| string | DefaultMap | 28.38 | 84.25 | 67.84 | 59.58 | 60.55 |
| string | Adaptive | 29.17 | 16.73 | 18.14 | 24.51 | 21.60 |
| string | Locked | 37.81 | 84.99 | 71.35 | 74.07 | 64.51 |
| string | SortedFGL | 87.20 | 222.79 | 197.15 | 152.60 | 114.51 |

### Reads, updates and deletes

| Key | Map | 1 | 2 | 4 | 8 | 16 |
|---|---|---:|---:|---:|---:|---:|
| integer | DefaultMap | 5.76 | 14.70 | 21.18 | 20.37 | 17.35 |
| integer | Adaptive | 5.56 | 17.86 | 20.72 | 18.98 | 18.11 |
| integer | Locked | 4.25 | 18.93 | 13.95 | 16.86 | 16.55 |
| integer | SortedFGL | 82.80 | 139.33 | 150.36 | 112.08 | 99.07 |
| string | DefaultMap | 28.75 | 76.92 | 66.16 | 58.05 | 56.40 |
| string | Adaptive | 22.50 | 39.14 | 50.70 | 48.37 | 42.34 |
| string | Locked | 40.98 | 94.33 | 85.68 | 64.91 | 66.42 |
| string | SortedFGL | 240.67 | 389.48 | 397.38 | 276.72 | 255.32 |

### Fresh inserts

| Key | Map | 1 | 2 | 4 | 8 | 16 |
|---|---|---:|---:|---:|---:|---:|
| integer | DefaultMap | 9.41 | 20.82 | 22.50 | 20.97 | 20.75 |
| integer | Adaptive | 8.41 | 18.76 | 21.58 | 20.29 | 22.45 |
| integer | Locked | 9.53 | 19.90 | 21.60 | 24.15 | 19.83 |
| integer | SortedFGL | 596.80 | — | — | — | — |
| string | DefaultMap | 27.44 | 55.08 | 57.23 | 53.80 | 49.79 |
| string | Adaptive | 31.78 | 74.91 | 53.80 | 48.78 | 48.85 |
| string | Locked | 91.04 | 131.58 | 169.20 | 129.53 | 111.05 |
| string | SortedFGL | 1073.80 | — | — | — | — |

### Pre-sized inserts

| Key | Map | 1 | 2 | 4 | 8 | 16 |
|---|---|---:|---:|---:|---:|---:|
| integer | DefaultMap | 8.77 | 26.52 | 23.69 | 23.76 | 22.78 |
| integer | Adaptive | 8.27 | 21.15 | 26.27 | 24.36 | 23.32 |
| string | DefaultMap | 19.72 | 61.18 | 37.97 | 49.61 | 41.69 |
| string | Adaptive | 16.24 | 69.46 | 62.31 | 48.07 | 47.90 |

### Live FPC heap in bytes

| Key | Map | Empty | 100,000 entries |
|---|---|---:|---:|
| integer | DefaultMap | 416 | 4,512,288 |
| integer | Adaptive | 640 | 4,512,512 |
| integer | Locked | 192 | 3,145,984 |
| integer | SortedFGL | 192 | 838,400 |
| string | DefaultMap | 416 | 4,512,288 |
| string | Adaptive | 640 | 4,512,512 |
| string | Locked | 192 | 6,291,712 |
| string | SortedFGL | 192 | 1,257,504 |
