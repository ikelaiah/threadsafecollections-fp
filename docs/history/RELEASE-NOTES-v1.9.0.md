# ThreadSafeCollections-FP v1.9.0

Both concrete dictionaries now support three operations on a group of
keys. Use `TryGetValues` for an ordered read, `TryRemoveBatch` to claim
every requested entry together, and `RemoveRange` to remove whichever
entries still exist and count them.

A missing key fails the whole read or claim and clears the result.
Reads allow repeated keys. Claims reject duplicates according to the
dictionary's equality policy. Cleanup skips missing entries and keeps
earlier removals if a callback raises. A nonempty group locks the entire
dictionary, including all stripes.

In the [Linux comparison](../../benchmarks/dictionary-batches/README.md),
four workers claiming groups of 32 keys achieved 1.68× to 2.14× the
throughput of a v1.8.0 locked loop in the first default build run.
Small string cleanups could break even. Some single-key measurements
were slower. Check your workload before changing how you group keys.

Rebuild from clean units. The public interfaces, existing calls and
locking defaults are unchanged. Use `TValueArray` from
`ThreadSafeCollections.Interfaces` for ordered results.

[Guide](../guides/dictionary-batches.md) · [Example](../../examples/documentation/ClaimKeys.pas) ·
[Upgrade](../start/upgrading.md) · [Change summary](PR_v1.9.0.md)
