# ThreadSafeCollections-FP v1.4.0

Try the [striped Dictionary](../guides/dictionary.md#striped-dictionary)
for concurrent lookups and updates on independent keys. Choose 4, 8,
16, 32 or 64 stripes. Each table grows independently. The new class
defaults to 16 and uses the existing Dictionary interface.

Keep the original class for frequent exact counts or small, mostly
single-worker maps. Check custom callback safety before switching.
The [study](../../benchmarks/striped-dictionary/README.md) reports
throughput, memory and the cost of locking every partition.

[Counter example](../../examples/documentation/StripedCounts.pas) ·
[Upgrade guide](../start/upgrading.md) · [Change summary](PR_v1.4.0.md)
