# ThreadSafeCollections-FP v1.0.1-rc.1

This preview keeps the public API and the default single lock per dictionary.
The Lazarus package reports numeric version 1.0.1. Stable users can stay on v1.0.0.

## Trying adaptive locking

Rebuild all units from source with `-B -dTSC_ADAPTIVE_DICTIONARY`.
Use separate unit output directories for each mode. To revert, rebuild
without the define. See the [locking guide](../guides/dictionary.md#adaptive-locking)
for eligibility and limits.

## Performance and feedback

The [Linux comparison](../../benchmarks/dictionary/README.md) measures
100,000 operations across one to sixteen workers. With four workers,
adaptive short-string lookups took a median 18.14 ms versus 67.84 ms by
default. The mixed integer winner changed in a repeat run. Adaptive
locking added 224 bytes of live heap per eligible dictionary on this host.

The original [feedback request](https://github.com/ikelaiah/threadsafecollections-fp/issues/25) is archived. See the [current validation policy](../guides/performance.md#maintainer-led-performance-validation).

See the [change summary](PR_v1.0.1-rc.1.md) for test coverage.
