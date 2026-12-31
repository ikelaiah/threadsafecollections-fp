# ThreadSafeCollections-FP v1.7.0

Applications can return spare storage to the Free Pascal heap after a
large workload. Call `Compact` on either concrete Dictionary or HashSet,
including striped variants. On the concrete Deque, read `Capacity` and
use `TrimExcess` to shrink the buffer without changing item order.

Existing interfaces, locking defaults and removal behavior stay the same.
Dictionary `TrimExcess` still reduces only bucket storage. **Copy all of
`src`, including `ThreadSafeCollections.Compact.inc`, and rebuild cleanly.**

With 1,024 of 65,536 integer entries remaining, these calls released
95.5% to 98.4% of the heap bytes retained by the five collections in
the [Linux study](../../benchmarks/retention/README.md). Results depend
on occupancy and the allocator. Process memory may stay high. Schedule
maintenance during quiet periods because it locks the entire collection,
can allocate temporary storage and may slow the next refill.

[Guide](../guides/memory.md) · [Example](../../examples/documentation/AfterBurst.pas) ·
[Upgrade](../start/upgrading.md) · [Change summary](PR_v1.7.0.md)
