# v1.12.0 change summary

The [Deque](../../src/ThreadSafeCollections.Deque.pas) now splits
forward integer batches at the ring boundary under the existing lock.
[Tests](../../tests/BatchTests.pas) cover all 16 starting offsets,
exact fills, wraparound, growth, byte-sized elements and reuse.
The [public snapshot](../../tests/api-v1.12.0.txt) matches v1.11.0.

The [study](../../benchmarks/concurrency/README.md) includes two
comparisons against the tagged source and a separate dictionary
experiment. CI validates trial coverage and runs concurrent workloads
without imposing machine-specific timing thresholds.

[Release notes](RELEASE-NOTES-v1.12.0.md)
