# Performance baseline

Start with [Performance engineering](performance-engineering.md) for
the design decisions, trade-offs and a hands-on experiment. Each study
below records a particular revision and workload. The [v1.3.2 lock striping guide](lock-striping.md) explains the existing v1.2.0 measurements.

## Maintainer-led performance validation

Maintainers decide which optimizations to merge, when to change defaults
and when to release. Community feedback is welcome and optional. These
decisions require no outside review, approval or minimum number of reports.

We apply the same standard to our own measurements and contributed results,
whether they show a speedup, a slowdown or no change.

1. **Define a fair comparison.** Record the revisions, OS, CPU and available
   cores, compiler and flags, workload, input types, worker counts and key
   distribution. Compare equivalent operations on the same machine using
   clean builds. Change one factor at a time where practical.
2. **Check correctness first.** Run the relevant tests and verify benchmark
   outputs. Use Windows and Linux CI to check compatibility and correctness.
   Passing CI alone cannot establish a speedup.
3. **Repeat and preserve the evidence.** Maintainers reproduce the comparison
   with the project benchmarks or a minimal test case. Retain the commands,
   raw samples and baseline. Report the number of trials, variation, trade-offs
   and limitations. Link published charts to the underlying data and method.
4. **Decide within the limits of the evidence.** Before changing a locking
   default, check representative workloads, including low contention and hot
   keys, and consider latency and memory alongside throughput. Keep the
   existing default when the evidence is inconclusive. Record the rationale
   with the study or change.

A report can prompt investigation immediately. If we cannot reproduce a
performance claim, we describe it as unverified and keep it out of official
benchmarks and release claims. We investigate possible correctness failures,
including hangs and lost updates, separately from timing results.

To report a specific problem, [open an issue](https://github.com/ikelaiah/threadsafecollections-fp/issues/new)
with the smallest example you can share, the expected and observed behavior
and any available setup details. Remove private data first.

## Studies by revision

The [v1.12.0 concurrency study](../../benchmarks/concurrency/README.md)
compares integer FIFO transfers with v1.11.0 and measures the effects of
key distribution on default, adaptive and striped dictionaries.

[Download the interactive dashboard](https://github.com/ikelaiah/threadsafecollections-fp/releases/download/v1.12.0/v1.12.0-results.html)
and open the HTML file offline to compare throughput and latency by
worker count, batch size and key distribution.

The [v1.11.0 drain study](../../benchmarks/deque-drain/README.md) compares a bounded pop with a lock token, count check and exact pop on the same build.

The [v1.10.0 deque study](../../benchmarks/deque-peeks/README.md) compares copying a requested group with copying every item, including full-length controls.

The [v1.9.0 key batch study](../../benchmarks/dictionary-batches/README.md)
compares a v1.8.0 lock token and loop with one call per group. Read
[how a claim works](dictionary-batches.md) before choosing a batch size.

The [v1.8.0 capacity study](../../benchmarks/capacity/README.md) measures
both the cost of reserving space and the subsequent import. See
[capacity planning](capacity.md) for sizing striped and ordinary tables.

The [v1.7.0 retention study](../../benchmarks/retention/README.md)
compares heap usage after a burst with the time to rebuild capacity.
See [reclaiming memory](memory.md) for the packing algorithm.

The [v1.6.0 removal study](../../benchmarks/batches/README.md) compares
a full drain with repeated single takes and manual batches. Read
[From lock striping to atomic batch processing](atomic-batches.md)
for the cursor design and the final short batch problem.

The [v1.5.0 threshold study](../../benchmarks/thresholds/README.md)
compares small batches, half-full batches, unmet thresholds and empty
collections. See [why early exit is safe](lock-striping.md#exact-threshold-checks).

The [v1.4.0 striped Dictionary study](../../benchmarks/striped-dictionary/README.md)
compares five stripe counts with the original and adaptive modes. See
[configuration and trade-offs](dictionary.md#striped-dictionary).

The [v1.3.0 sorted List study](../../benchmarks/sorted-list/README.md) measures comparer calls for insertion and range counts. An array insertion may still shift every element.

See the [v1.2.0 scaling study](../../benchmarks/scaling/README.md) for
partitioned sets, concentrated keys, count overhead, latency and memory.

For v1.0.1-rc.1, compare [writer contention](../../benchmarks/contention/README.md)
with [reader latency](../../benchmarks/reader-latency/README.md) before selecting a batch size.

The [Linux Dictionary study](../../benchmarks/dictionary/README.md) used revision `7b94bad`.
Across 100,000 successful short-string lookups with four workers, the
experimental build took a median 18.14 ms versus 67.84 ms by default and
71.35 ms for a locked FPC TDictionary. In a repeat run, adaptive again led on
lookups. Mixed integer rankings changed between runs. See the [adaptive locking guide](dictionary.md#adaptive-locking)
for supported types and build flags.

## Windows baseline for v0.9.0

The **v0.9.0 Windows x86-64 reference run** covers 42 workloads
at three input sizes. Use the results to select a workload that resembles
your application, then repeat it on the machine you care about.

[Raw samples](../../benchmarks/v0.9.0/samples.csv) ·
[Build and machine details](../../benchmarks/v0.9.0/environment.json) ·
[Benchmark source](../../examples/Benchmark/Benchmark.lpr)

## Reading the results

For 100,000 integers, inserting an array into a hash set in one call took
**3.72 ms**. Calling `Add` per item took **10.30 ms**. The array was ready
before both timers started. If the input already exists as an array,
`AddRange` is worth trying.

```text
HashSet · 100,000 integers · elapsed milliseconds
AddRange   ███████                 3.72
Add        █████████████████████  10.30
```

A list search illustrates why workload size matters. At 10,000 elements
the benchmark makes 100 successful linear searches. At 100,000 it makes
1,000 searches over a list ten times as long. The whole batch grew from
3.15 ms to 331 ms. For frequent membership tests, also measure a hash set.

**Expect variation.** The three launches for 100,000 random dictionary reads
ranged from 31.7 to 115.9 ms. Their median was 38.3 ms. Repeat a suspicious
result on an idle machine before drawing a conclusion.

## Stable release recheck

For v1.0.0, three fresh runs on the same Windows machine added **5,670 timings**.
Each run covers 42 workloads at three sizes, with three launches and five
samples per launch. We kept the compiler, flags, worker count and seed
fixed and ran the comparisons before the test suites. The measured
[revision](https://github.com/ikelaiah/threadsafecollections-fp/commit/3d5d5a166497588003120a1cd0287821fae1b477)
has the same library and benchmark sources as v1.0.0.

Each cell shows elapsed microseconds for the whole batch. Lower is faster.

| Workload | v0.9.0 | First | Repeat | Confirm |
|---|---:|---:|---:|---:|
| List · concurrent Add · 10,000 | 1,693 | 2,064 | 2,447 | 1,696 |
| List · concurrent Add · 100,000 | 26,986 | 26,253 | 25,865 | 29,008 |
| Dictionary · sequential reads · 100,000 | 10,880 | 10,181 | 10,625 | 10,582 |
| Deque · concurrent PushBack · 100,000 | 26,300 | 26,510 | 27,567 | 25,390 |
| Hash set · concurrent Add · 100,000 | 39,503 | 38,234 | 40,523 | 39,500 |
| Hash set · 50% intersection · 10,000 | 378 | 402 | 475 | 454 |

The 10,000-item list run took 45% longer on the second pass, then returned
to within 0.2% of the baseline. The original three launches ranged from
1,641 to 2,623 µs. The intersection case stayed slower across all three
runs, by 24 to 97 µs. The collection code is unchanged. Thread scheduling
and host load can vary, and these measurements cannot isolate the cause.

| Run | Raw timings | Build and host |
|---|---|---|
| First | [Samples](../../benchmarks/v1.0.0/first/samples.csv) | [Environment](../../benchmarks/v1.0.0/first/environment.json) |
| Repeat | [Samples](../../benchmarks/v1.0.0/repeat/samples.csv) | [Environment](../../benchmarks/v1.0.0/repeat/environment.json) |
| Confirm | [Samples](../../benchmarks/v1.0.0/confirm/samples.csv) | [Environment](../../benchmarks/v1.0.0/confirm/environment.json) |

## Candidate recheck

These results cover v1.0.0-rc.1.

We repeated all 126 comparisons three times on the same Windows host with
the original compiler, flags, seed and workload sizes. That adds 5,670 raw
timings. Each cell below is the median of three launch averages in
**microseconds**. Lower means less elapsed time.

| Workload | v0.9.0 | First | Repeat | Confirm |
|---|---:|---:|---:|---:|
| Dictionary · sequential reads · 100,000 | 10,880 | 18,913 | 10,276 | 10,529 |
| Dictionary · 8-character keys · 100,000 | 9,879 | 16,287 | 10,720 | 10,476 |
| Dictionary · TryGetValue · 100,000 | 11,309 | 17,029 | 10,506 | 10,499 |
| List · concurrent Add · 10,000 | 1,693 | 2,584 | 1,624 | 1,624 |
| Deque · concurrent PushBack · 10,000 | 2,273 | 2,544 | 3,105 | 2,359 |

Sequential reads took 74% longer on the first pass. Within that pass,
individual launch averages ranged from 10,205 to 19,341 µs. Both repeat
medians were below the baseline. Concurrent deque pushes varied too,
returning to within 4% of the baseline on the final run.

The first pass used the v0.9.0 tag and the next two used the candidate
package commit. Both have identical library and benchmark sources. Only
two complexity comments differ from the original measured revision.
No workload ran more than 7% slower in **all three** passes. The large
differences did not persist. Repeat your workload on a controlled host
before drawing conclusions about smaller differences.

| Run | Timings | Machine and build |
|---|---|---|
| First | [Samples](../../benchmarks/v1.0.0-rc.1/first/samples.csv) | [Environment](../../benchmarks/v1.0.0-rc.1/first/environment.json) |
| Repeat | [Samples](../../benchmarks/v1.0.0-rc.1/repeat/samples.csv) | [Environment](../../benchmarks/v1.0.0-rc.1/repeat/environment.json) |
| Confirm | [Samples](../../benchmarks/v1.0.0-rc.1/confirm/samples.csv) | [Environment](../../benchmarks/v1.0.0-rc.1/confirm/environment.json) |

## Reproduce and compare

Check out the [measured revision](https://github.com/ikelaiah/threadsafecollections-fp/commit/a23402333ebb570601018254a27d2c24d9643ed8)
for the exact inputs, or run the following in the v0.9.0 checkout for
a comparison. Use Python 3.10 or later, Git and FPC on PATH. Choose a
new output directory for each run.

```text
python tools/benchmark.py build-temp/my-run --compare benchmarks/v0.9.0
```

The runner compiles a fresh executable, checks each CSV, saves
`samples.csv` and `environment.json`, then compares all 126 rows.
A positive percentage means the new run took longer. Check warnings
about different hardware, compiler settings and workload source before
comparing results. To verify the published data without timing anything,
run `python tools/check_baseline.py`.

| Setting | Reference value |
|---|---|
| Host | Windows 11 build 26300, Intel Core i7-11800H, 8 cores and 16 logical processors |
| Compiler | Free Pascal 3.2.2, x86_64-win64, `-B -MObjFPC -Sh -O3 -XX -Fusrc` |
| Input | 1,000, 10,000 and 100,000 items, shuffle seed 42 |
| Scheduling | Default affinity, four workers for MT workloads |
| Timer | Windows performance counter, elapsed microseconds |
| Sampling | Three fresh launches per size, five samples per scenario per launch |

## What the timer includes

- **Single thread.** Input generation, initial collection construction,
  preloading and teardown happen outside the timer. Reads include a
  result check. Iteration advances the enumerator without processing
  values. Dictionary iteration includes its snapshot.
- **Multiple threads (MT).** Elapsed time includes collection construction,
  worker startup, contention, joins, count checks and teardown. Mixed
  workloads insert even positions and look up missing odd positions.
  The producer/consumer case uses two of each and counts both successful
  pushes and pops.
- **Counting.** `items` is the input size. `operations` is the number of
  logical items processed, including one per element for bulk calls and
  sorting. List Contains uses at least one search or 1% of the input,
  rounded down. Producer/consumer counts twice the input.
- **Statistics.** Drop each launch's fastest and slowest sample and take
  the integer mean of the other three. The tables report the median of
  those three launch means. The CSV rate is operations per second for
  that launch, rounded to the nearest integer. A zero duration and rate
  indicate a measurement below timer resolution.

Earlier CSVs used different timing boundaries and counts. Start a fresh
comparison series with this version. CI checks accounting and sample
arithmetic without imposing speed thresholds on shared runners.

## All workloads

Each cell is **elapsed microseconds for the entire batch**. Smaller values
mean less time. Compare the same row and input size between runs.

### List

| Scenario | 1,000 | 10,000 | 100,000 |
|---|---:|---:|---:|
| Add | 50 | 420 | 4,298 |
| Contains (1%) | 27 | 3,147 | 331,133 |
| Read sequential | 39 | 390 | 3,932 |
| Read random | 39 | 394 | 4,437 |
| Sort | 128 | 1,673 | 20,296 |
| Iterate | 4 | 34 | 370 |
| Delete (all) | 40 | 401 | 4,191 |
| MT Add | 1,610 | 1,693 | 26,986 |

### Dictionary

| Scenario | 1,000 | 10,000 | 100,000 |
|---|---:|---:|---:|
| Add (~10 char keys) | 134 | 1,266 | 18,257 |
| AddRange (collection) | 128 | 1,650 | 31,283 |
| AddOrSetValue (new) | 103 | 1,363 | 18,150 |
| TryGetValue | 64 | 702 | 11,309 |
| Read sequential | 63 | 685 | 10,880 |
| Read random | 66 | 906 | 38,321 |
| Add (8 char keys) | 107 | 1,146 | 18,685 |
| Read (8 char keys) | 61 | 677 | 9,879 |
| Add (200 char keys) | 160 | 1,758 | 25,370 |
| Read (200 char keys) | 114 | 1,357 | 18,424 |
| Iterate | 61 | 854 | 16,930 |
| Remove | 952 | 9,228 | 100,215 |
| MT Add | 1,607 | 5,345 | 58,797 |
| MT Add+TryGet | 1,353 | 4,955 | 43,981 |

### HashSet

| Scenario | 1,000 | 10,000 | 100,000 |
|---|---:|---:|---:|
| Add (int) | 189 | 848 | 10,299 |
| AddRange (array) | 17 | 167 | 3,724 |
| Intersect (50%) | 37 | 378 | 6,910 |
| Contains (int) | 44 | 443 | 5,252 |
| Contains random | 44 | 445 | 7,651 |
| Iterate | 10 | 71 | 1,420 |
| Remove | 50 | 498 | 6,177 |
| Add (8 char) | 105 | 1,162 | 17,548 |
| Contains (8 char) | 55 | 615 | 9,198 |
| Add (200 char) | 159 | 1,694 | 25,405 |
| Contains (200 char) | 116 | 1,319 | 17,333 |
| MT Add | 1,430 | 4,202 | 39,503 |
| MT Add+Contains | 1,405 | 3,971 | 34,170 |

### Deque

| Scenario | 1,000 | 10,000 | 100,000 |
|---|---:|---:|---:|
| PushBack | 150 | 491 | 4,894 |
| PushFront | 42 | 428 | 4,615 |
| PopFront | 42 | 429 | 4,260 |
| PopBack | 43 | 429 | 4,235 |
| Iterate | 4 | 38 | 384 |
| MT PushBack | 1,311 | 2,273 | 26,300 |
| MT Producer/Consumer | 1,326 | 9,213 | 60,638 |
