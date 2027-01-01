# ThreadSafeCollections-FP v1.10.0

Use `TryPeekFrontBatch` or `TryPeekBackBatch` on the concrete Deque to
inspect a group in pop order. Both calls return false with an empty
array on shortage. A preview holds one lock and leaves every item
available. Use the corresponding pop method to claim work.

In the [Linux study](../../benchmarks/deque-peeks/README.md), inspecting
eight integers at the front of a 64-item deque took 57 ns versus 166 ns
for copying all 64. Full-length string previews could take slightly longer
than a snapshot. Use `ToArray` when you need the entire contents.

Rebuild from clean units. Existing interfaces and locking defaults stay
unchanged.

[Guide](../guides/deque.md#batch-previews) · [Example](../../examples/documentation/PreviewBatch.pas) ·
[Upgrade](../start/upgrading.md) · [Change summary](PR_v1.10.0.md)
