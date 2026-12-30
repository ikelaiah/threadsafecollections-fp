# ThreadSafeCollections-FP v1.6.0

Use `TryTakeBatch` on either concrete HashSet or `TryPopFrontBatch`
and `TryPopBackBatch` on the concrete Deque to claim exactly the
requested number of entries. A shortage returns false with an empty
array and leaves the collection unchanged. [Run the example](../../examples/documentation/ClaimBatch.pas).

HashSet takes now remember where the previous bucket scan ended.
Striped sets stop locking partitions once enough entries are protected.
Set order remains unspecified. Existing source interfaces are unchanged.
Rebuild compiled units when upgrading.

The [batch guide](../guides/atomic-batches.md) explains ordering,
ownership, exception behavior and sizing. The [benchmark](../../benchmarks/batches/README.md)
compares full drains, mixed workloads, empty collections and managed values.

[Upgrade guide](../start/upgrading.md) · [Change summary](PR_v1.6.0.md)
