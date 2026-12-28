# ThreadSafeCollections-FP v1.1.0

A worker can now claim a job and retrieve its value in one call. Use
`TryRemove` for a known dictionary key and `TryTake` for any set member.
`Toggle` changes set membership in one step.

Use `GetOrAdd` to initialize a dictionary entry, `TryUpdate` for a
conditional write and `AddOrUpdate` for a retryable calculation. The update
function can run multiple times. Keep it free of side effects. Use
`TReadOnlySnapshot<T>` to keep a shallow, indexed view of a copied array.

[Run the example](../guides/recipes.md#claim-work-and-update-counts) and
review [atomicity and callback rules](../guides/thread-safety-and-iteration.md#atomic-workflows).

[Rebuild from source or Lazarus](../start/upgrading.md). Existing interfaces
and synchronization defaults are unchanged. Keep a concrete reference
to call the new methods. Experimental dictionary locking remains opt-in.
