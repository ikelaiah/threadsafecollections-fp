# ThreadSafeCollections-FP v1.5.0

When a worker needs a batch of 32 jobs, call `Jobs.HasAtLeast(32)`
on a striped Dictionary or HashSet. The check can finish before it
reaches the last partition. Both concrete types now offer `IsEmpty`.
Existing striped HashSet callers get the early exit after rebuilding.

A positive result does not reserve jobs. The [batch example](../../examples/documentation/BatchReady.pas)
checks the result of `TryRemove` before processing a job. The
[locking guide](../guides/lock-striping.md#exact-threshold-checks)
explains why a moving item cannot be counted twice.

[Measurements](../../benchmarks/thresholds/README.md) show the largest
benefit for low thresholds in populated collections. Empty collections
and unmet positive thresholds require a full scan. Exact `Count`,
interfaces, lock defaults and write paths retain their existing behavior.

[Upgrade guide](../start/upgrading.md) · [Change summary](PR_v1.5.0.md)
