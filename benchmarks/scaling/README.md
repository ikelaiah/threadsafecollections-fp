# Concurrent collection scaling in v1.2.0

Try the [striped set](../../docs/guides/hash-set.md#striped-sets) for independent
key operations under contention. Keep the default for frequent exact counts
or a single worker. Test the key distribution and operation mix you ship.

## Four workers

Median throughput in millions of operations per second. The last column
gives the median of paired elapsed-time changes from the v1.2 default.

| Keys | Operation | Default | Striped | Time change |
| --- | --- | ---: | ---: | ---: |
| Integer | Lookup | 8.40 | 21.57 | -62% |
| String | Lookup | 2.52 | 13.35 | -80% |
| Integer | 50% reads | 6.36 | 16.55 | -59% |
| String | 50% reads | 2.01 | 10.40 | -81% |
| Integer | Exact count | 13.70 | 1.07 | +1136% |

Striping reduced the sampled integer 50% read p99 from 14,772 to 811 ns.
With all integer queries targeting one stripe the paired time saving fell
to 3%. A single worker took 8% longer on striped integer lookups. At eight
workers striped integer lookup throughput fell to 18.63 Mops/s on this
CPU quota. Exact counts acquire all 16 locks.

For four workers and 50% reads, the default set took 5% less time on integers
and 7% more on strings than v1.0. It won only five and three trials respectively.
The RTL reader/writer comparison reached 0.39 and 0.20 Mops/s. Both its
table and locking implementation differ. The adaptive dictionary took 23%
more paired time on integers and 8% less on strings than the default
dictionary. Short runs vary with scheduling. These results support keeping
both choices optional. They cannot rank unrelated workloads or hardware.

## Reproduce

On Linux with Python 3 and FPC, fetch tags v1.0.0 and v1.1.0 and run
from this directory. The runner prints a new output directory first.

```sh
python3 run.py
python3 report.py scaling-XXXXXXXX
python3 report.py --check
```

The last command verifies the checked-in [summary](summary.csv) against
[raw trials](raw.csv) and checks [memory data](memory.csv) for completeness.
Replace scaling-XXXXXXXX with the printed path to summarize a fresh run.

* Linux x86-64, AMD EPYC 9V74, five visible logical CPUs, four CPU quota,
  FPC 3.2.2 with -B -O3 -XX. One host. No dedicated cores.
* set10, set11 and set12 use the standard set at v1.0.0, v1.1.0 and this
  revision. striped uses 16 partitions. rw wraps RTL THashSet in
  TMultiReadExclusiveWriteSynchronizer. map10 and map12 use the default
  dictionary at v1.0.0 and this revision. adaptive enables
  TSC_ADAPTIVE_DICTIONARY on this revision.
* Each fresh collection starts with 40,000 members. Shuffle using seed
  137 + trial. Split 40,000 operations among 1, 4 or 8 workers. Lookup
  hits all keys. Read90 and Read50 replace one key with a new one per
  20 or 4 operations respectively, with all other operations hits.
  RemoveAll deletes each key. HotStripe repeats lookups on the subset
  whose top four hash bits are zero. SizeRead requests the exact count.
  String queries use separate AnsiString buffers.
* Time from gate release until the last worker finishes, including result
  checks. Exclude setup and final size and membership verification.
  spread_ns measures the gap between first and last finish. Rotate order,
  discard timing trial zero, then use eight trials. Throughput uses median
  elapsed time. Compare each trial against the corresponding set10 or
  map10 and set12 or map12. Negative percentages mean less elapsed time.
  wins_vs_10 counts strictly faster trials.
* Three separate latency runs sample one random operation per 32 operations
  (1,250 samples per run). Report medians of per-run nearest-rank percentiles
  in nanoseconds including clock overhead. Tail estimates are noisy.
* Read50 memory measurements cover whole processes including setup and
  checks. HeapTrc counts all allocations and bytes requested and requires
  zero unfreed blocks. A separate optimized run reports peak resident KiB
  from VmHWM. For four integer workers striping raised allocations from
  278 to 458 and bytes from 1,717,457 to 1,732,772. Single RSS readings
  (3,832 and 3,704 KiB respectively) cannot establish a memory saving.
