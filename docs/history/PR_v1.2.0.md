# v1.2.0 change summary

The [striped HashSet](../guides/hash-set.md#striped-sets) adds parallel
single-key access while keeping a consistent whole-set lock order. The
original set and striped set share precomputed-hash insertion and removal
helpers. No changes to existing collection interfaces are required.

[Tests](../../tests/StripedHashSetTests.pas) cover partition independence,
manual exclusion, resizing, simultaneous claims, opposing set operations,
snapshot iteration, managed values and callback exceptions. The
[scaling study](../../benchmarks/scaling/README.md) records timing, latency,
allocations and peak resident memory. See the
[release notes](RELEASE-NOTES-v1.2.0.md) for adoption guidance.
