# Retained heap after a burst

How much storage survives a drain, and how much work does it save on
the next fill? See the [guide](../../docs/guides/memory.md) for choosing
a maintenance policy.

## Results

Median collection heap bytes with **1,024 of 65,536 integer entries**
remaining. The percentage compares the heap immediately before and
after v1.7.0 maintenance. The v1.6.0 column uses the best available
in-place trim in that version. No entries were discarded by maintenance.

| Collection | v1.6.0 | v1.7.0 reuse | v1.7.0 compact | Released | Pause (ms) | Refill reuse / compact (ms) |
|---|---:|---:|---:|---:|---:|---:|
| Dictionary | 1,597,760 | 2,629,952 | 41,408 | 98.43% | 0.554 | 3.501 / 4.936 |
| Striped Dictionary | 1,646,016 | 2,678,208 | 120,544 | 95.50% | 0.616 | 5.197 / 5.714 |
| HashSet | 2,105,664 | 2,105,664 | 33,216 | 98.42% | 0.539 | 3.299 / 4.141 |
| Striped HashSet | 2,127,200 | 2,127,200 | 87,744 | 95.88% | 0.577 | 4.917 / 4.667 |
| Deque | 262,432 | 262,432 | 4,384 | 98.33% | 0.038 | 2.336 / 2.619 |

The integer Dictionary bucket trim recovered 39.25% of its storage.
The additional savings come from repacking entries. Each nonempty stripe
needs its own block, so striped tables can cost more when sparse. With
all 65,536 integers still present, none of the five released any bytes.
Rebuilding capacity can cost additional time. The striped set refill was
slightly faster in this sample, so measure before drawing timing conclusions.

## Method

- Linux x86-64, AMD EPYC 9V74, four-CPU quota, FPC 3.2.2 with
  `-B -O3 -XX`. One thread, default constructors and locking, 16 stripes.
- Prebuild integer keys or `AnsiString` keys such as `job-123` and
  warm up the constructors. Maps store integer values. Insert 65,536
  items, remove a prefix to leave 0, 1,024, 16,384 or 65,536, run
  maintenance twice, check the survivors, refill and check all items.
  A change in retained heap on the second call fails the run.
- `v160` builds tagged v1.6.0, trims buckets on both dictionaries and
  does nothing on sets and Deque. `reuse` skips maintenance on current
  source. `compact` invokes `Compact` or Deque `TrimExcess` on current source.
- Each trial uses a separate process per mode and key type. Rotate mode
  order and alternate key order. Drop trial zero, then take medians of
  twelve samples per cell. Timing uses the monotonic clock. Sub-microsecond
  samples include clock and dispatch overhead.
- `full`, `before` and `after` are deltas in `GetFPCHeapStatus.CurrHeapUsed`
  from immediately before construction. Prebuilt key data is excluded.
  The test measures retained heap, without measuring peak allocation,
  OS resident memory, lock contention or tail latency.

## Reproduce

Use a Linux checkout with the v1.6.0 tag, FPC, Python 3, Git and tar.
Run from the repository root. Keep new samples separate from the originals.

```sh
out=$(mktemp -d)
python3 benchmarks/retention/run.py > "$out/raw.csv"
python3 benchmarks/retention/report.py "$out"
python3 benchmarks/retention/report.py --check
```

The final command checks the committed [raw trials](raw.csv) against
the [summary](summary.csv). Pass the output directory with `--check`
to verify a fresh capture. [Pascal workload](Retention.pas) ·
[Runner](run.py) · [Report](report.py)
