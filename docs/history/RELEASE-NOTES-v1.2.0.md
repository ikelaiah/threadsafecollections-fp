# ThreadSafeCollections-FP v1.2.0

Use [striped sets](../guides/hash-set.md#striped-sets) when multiple workers
check or update unrelated keys. Choose `TStripedHashSetInteger`,
`TStripedHashSetString` or the generic `TStripedHashSet<T>` with thread-safe
hash and equality functions. All three use the existing HashSet unit.

Each key uses one of 16 independently growing partitions. Whole-set calls
including exact counts and manual tokens acquire every partition. A loop
copies the members before iteration, so concurrent writers can proceed
after the copy. Custom callbacks must be safe to run concurrently and
must not reenter the set.

Existing classes and interfaces retain their synchronization and iteration
policies. Adaptive dictionary locking remains opt-in. Rebuild compiled units
when upgrading.

[Upgrade guide](../start/upgrading.md) ·
[Runnable example](../guides/recipes.md#claim-jobs-from-a-striped-set) ·
[Benchmarks](../../benchmarks/scaling/README.md)
