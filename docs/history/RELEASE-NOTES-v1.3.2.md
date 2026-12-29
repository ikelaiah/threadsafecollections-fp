# ThreadSafeCollections-FP v1.3.2

Why can two keys in different buckets still compete for the same lock?
[Lock striping in depth](../guides/lock-striping.md) follows four integer
keys through the striped HashSet. It explains how the set reuses a hash,
resizes individual partitions and acquires locks in a consistent order
for exact counts and snapshots.

Run [TraceStripes.pas](../../examples/documentation/TraceStripes.pas)
to see which keys share a stripe. The [scaling study](../../benchmarks/scaling/README.md)
shows when striping helps and when a single lock costs less.

This patch updates the documentation, example and package metadata.
Library code, public APIs and locking defaults are unchanged from v1.3.1.
