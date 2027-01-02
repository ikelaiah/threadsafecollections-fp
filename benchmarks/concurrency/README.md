# Concurrency in v1.12.0

When several workers share a queue, how long does each worker keep
the others waiting? When several workers share a dictionary, how often
do they need the same lock? The two experiments below measure call
latency and total throughput. Neither measures lock hold time directly.

[Download the interactive dashboard](https://github.com/ikelaiah/threadsafecollections-fp/releases/download/v1.12.0/v1.12.0-results.html)
and open the HTML file offline to compare throughput and latency by
worker count, batch size and key distribution.

The [standalone HTML file](v1.12.0-results.html) includes all 340 summary rows.

## Moving work through a Deque

A producer calls `PushRangeBack`. A consumer calls `PopFrontUpTo`.
Each run transfers 262,144 items. The rows show median elapsed
milliseconds for v1.11.0 and v1.12.0, followed by a second run of the
same experiment. Four workers means two producers and two consumers.

| Type | Batch | Workers | Before | After | Repeat before | Repeat after |
|---|---:|---:|---:|---:|---:|---:|
| Integer | 8 | 4 | 17.718 | 14.175 | 17.197 | 16.010 |
| Integer | 64 | 4 | 7.061 | 2.368 | 6.434 | 2.228 |
| AnsiString | 8 | 4 | 36.911 | 34.169 | 42.733 | 37.097 |
| AnsiString | 64 | 4 | 19.057 | 16.322 | 18.658 | 16.132 |

The 64-integer case used 65–66% less time across the two runs.
In the first run, throughput went from 37.13 to 110.69 million items/s.
The p99 successful pop fell from 32.22 to 12.47 microseconds.
For eight integers the elapsed time saving ranged from 7% to 20%.
Prefer the smaller batch if a worker needs to leave work for its peers.
The experiment starts all workers together and does not measure
how long a job waits for a batch to fill.

### What changed inside the lock

The [Deque](../../src/ThreadSafeCollections.Deque.pas) stores items
in a ring. Consider writing six integers to an eight-slot ring with
the next free slot at position six. With enough space, two integers
fit at positions six and seven and the other four go at the beginning.
Previously each write advanced the tail and incremented the count.
Now the code copies each contiguous span with `Move` and publishes
the tail and count once, still under the same lock.

Front reads use the same split. Previews leave the head alone.
Pops advance it and retire the old slots without clearing them.
Those integer bytes can persist until overwritten. Do not rely on
popping an item to erase sensitive data. No scratch buffer is required.
The result array still allocates as before.

Only FPC's `tkInteger` specializations use this path. A raw copy of
a string reference would bypass reference counting. Strings and records
keep typed assignments, including copying all results before clearing
removed values. Treat string results as a control. For example, in the
first run with eight workers and batches of eight, string transfers
took longer in the candidate. Scheduling and code layout can affect
these short trials. Back reads and front pushes retain their old paths.

### Worker limits

The Linux VM exposes five CPUs with a four-CPU quota. We used CPUs
0–3. One worker alternates push and pop. Two or more split evenly
between the two roles. Eight and sixteen oversubscribe the available
CPUs. The first run with batches of 64 integers illustrates the limit.

| Workers | v1.11.0 million items/s | v1.12.0 million items/s |
|---:|---:|---:|
| 1 | 68.14 | 110.55 |
| 2 | 32.94 | 106.93 |
| 4 | 37.13 | 110.69 |
| 8 | 44.33 | 103.40 |
| 16 | 40.77 | 89.33 |

Each producer owns a disjoint range of IDs. The preallocated queue
can hold the entire input. Every push supplies one full batch, so
successful pops also take full batches. Consumers save results into
private arrays. After timing we check every ID exactly once, batch
alignment, order within each batch and an empty queue. Empty polls
yield and count toward elapsed time. Percentiles cover each push and
successful pop separately. They exclude retries and saving the result.
Both rows of a trial share one throughput figure. Count items once.

## Choosing dictionary locks

Four workers, nominally half reads and half updates, on v1.11.0.
The dictionary implementation stays the same in v1.12.0. Each cell
shows million calls/s followed by p99 call latency in microseconds.

| Keys | Default | Adaptive | 16 stripes |
|---|---:|---:|---:|
| Uniform Integer | 9.92 / 10.82 | 13.32 / 3.22 | 21.54 / 0.58 |
| Hot Integer | 9.18 / 12.65 | 11.11 / 7.36 | 11.20 / 10.31 |
| Uniform AnsiString | 6.60 / 12.87 | 11.73 / 2.05 | 18.72 / 0.66 |

With uniform integers, striping spread independent calls across locks.
With 90% of requests directed to one key, those requests still had to
serialize. Adaptive and striped throughput were close in this case,
and adaptive had a lower p99. At 95% reads on hot integers, adaptive
delivered 10.87 million calls/s against 10.96 for the default.
Keep the default unless measurements of your own workload justify
a change. See [lock striping](../../docs/guides/lock-striping.md)
and the [performance validation policy](../../docs/guides/performance.md#maintainer-led-performance-validation)
for guidance on reproducing results.

Each worker generates 32,768 deterministic requests over 8,192 existing
keys with 5%, 50% or 95% nominal reads. Uniform requests use the high
13 bits of the generator. Hot requests redirect about nine in ten to
key zero. Updates write the original integer value. This exercises the
existing-key path without measuring insertions, resizing or value churn.
We check every lookup and the final contents. Idempotent writes cannot
detect a dropped update. Every 32nd call is timed, including the read
check. The adaptive build enables `TSC_ADAPTIVE_DICTIONARY`. Explicit
striping uses the default 16 stripes. No promotion state is inferred.

## Reproduce on Linux

Use Free Pascal 3.2.2, Python 3 and a checkout with v1.11.0 available.
The recorded host was an AMD EPYC 9V74 x86-64. Run from this directory
and adjust CPU affinity to your machine. The driver builds separate
units with `-B -O3 -XX`. Keep the original CSVs when comparing hosts.

```sh
base=$(mktemp -d)
git -C ../.. archive v1.11.0 src | tar -xC "$base"
taskset -c 0-3 python3 run.py "$base/src" map > "$base/map.csv"
taskset -c 0-3 python3 run.py "$base/src" queue > "$base/queue.csv"
taskset -c 0-3 python3 run.py "$base/src" queue > "$base/repeat.csv"
cp report.py "$base/"
python3 "$base/report.py"
```

[Driver](run.py) · [Workloads](Contention.pas) · [Dictionary](map.csv) ·
[Deque](queue.csv) · [Repeat](repeat.csv) · [Report](report.py)

Each case runs in a fresh process. A shared event releases ready workers.
The monotonic interval ends when the last worker finishes. Input creation,
thread startup, final checks and console output are outside this interval.
Scheduling, sampling and array handling contribute to the measured time.
Trial zero is discarded. Six measured trials rotate mode order within
each case, with shuffled case order per round. The report validates
the grid and summarizes median elapsed time and median per-trial
nearest-rank p50, p95 and p99 in nanoseconds. Throughput divides work
by median time. Short synthetic trials on one VM cannot predict
production latency or guarantee speedups across machines.
