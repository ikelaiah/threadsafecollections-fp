# ThreadSafeCollections-FP v1.3.0

Use [sorted List operations](../guides/list.md#sorted-operations) to keep
a leaderboard in order as scores arrive. `AddSorted` inserts after ties.
`LowerBound` and `UpperBound` locate their boundaries. Use `CountBetween`,
`CopyBetween` or `DeleteBetween` for a complete interval under one lock.

Keep the lower value first even in descending order. Both endpoints are
included. Call `Sort` after unordered edits. These methods raise
`EInvalidOperation` if the list cannot guarantee its order. The existing
List interface, ordinary insertion and locking defaults remain unchanged.

[Upgrade guide](../start/upgrading.md) ·
[Runnable example](../../examples/documentation/SortedScores.pas) ·
[Comparison counts](../../benchmarks/sorted-list/README.md)
