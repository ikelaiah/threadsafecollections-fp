# ThreadSafeCollections-FP v1.3.1

Learn how to measure a change to a concurrent collection in the new
[performance engineering guide](../guides/performance-engineering.md).
Follow the experiments from batching and lock contention to striped sets
and sorted List ranges. Reproduce the comparison counts with Free Pascal
and review the reader latency cost of optimizing for writers.

The [feature matrix](../reference/feature-matrix.md) now distinguishes
lock-holding and snapshot iteration and lists the concrete atomic methods.
The [performance baseline](../guides/performance.md) identifies the versions
and revisions behind the measurements.

This patch updates the manual and release metadata. The library sources,
public API and locking defaults are unchanged from v1.3.0.
