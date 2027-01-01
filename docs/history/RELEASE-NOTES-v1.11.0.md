# ThreadSafeCollections-FP v1.11.0

Use `PopFrontUpTo` and `PopBackUpTo` on the concrete Deque when a
worker can process a shorter group. Both take up to the requested
maximum in pop order and return the actual count. A negative maximum
raises `EArgumentOutOfRangeException`. A zero or empty result leaves
the deque untouched. Use the existing exact batch calls when you need
the full group.

In a [single-worker Linux study](../../benchmarks/deque-drain/README.md),
draining integers in groups of eight took about 40% less time than
holding a token for each count check and exact pop. The difference
was smaller with larger groups.

Rebuild from clean units. Existing interfaces and locking defaults
are unchanged.

[Guide](../guides/deque.md#bounded-batch-pops) · [Example](../../examples/documentation/DrainBatch.pas) ·
[Upgrade](../start/upgrading.md) · [Change summary](PR_v1.11.0.md)
