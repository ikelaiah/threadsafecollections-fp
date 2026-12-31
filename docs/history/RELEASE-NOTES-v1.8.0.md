# ThreadSafeCollections-FP v1.8.0

Call `EnsureCapacity(Total)` to reserve space on a concrete Deque,
Dictionary or HashSet, including striped tables. Supply the expected
total entry count. Stripes share the hint evenly and can grow separately.
Hash tables reserve buckets and allocate entry blocks on demand.
Use `BucketsForEntries` from `ThreadSafeCollections.Interfaces` to size a
constructor that accepts a bucket count.

In the [36-pair Linux comparison](../../benchmarks/capacity/README.md),
striped Dictionary `AddRange` took 37% less time for 65,536 integer pairs
and 22% less for string keys. The loop now uses the locks it already holds.
These improvements required no reservation call.

At 49,152 entries the original Dictionary and HashSet used 512 KiB less
bucket memory each on x86-64. **Three string lookup comparisons exceeded
the 5% slowdown target**, reaching 6.96%. Measure reads after imports and
consider extra headroom for lookup-heavy workloads.

Rebuild from clean units. Existing interfaces, constructors and default
locking are unchanged. A bulk insert can now use fewer buckets at exactly
75% load. Hash iteration order remains unspecified.

[Capacity guide](../guides/capacity.md) · [Import example](../../examples/documentation/PlanImport.pas) ·
[Upgrade](../start/upgrading.md) · [Change summary](PR_v1.8.0.md)
