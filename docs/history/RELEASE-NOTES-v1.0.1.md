# ThreadSafeCollections-FP v1.0.1

The library source matches v1.0.1-rc.1. The default dictionary keeps a single
recursive lock. To evaluate adaptive locking, follow the
[build instructions](../guides/dictionary.md#adaptive-locking) and use
separate compiled unit directories. The Lazarus package remains on the
default path.

The [batch-size study](../../benchmarks/reader-latency/README.md) compares
writer completion times with reader latency. Keep individual inserts for
duplicate rejection. AddRange replaces existing values.

See the [upgrade guide](../start/upgrading.md) and [change summary](PR_v1.0.1.md).
