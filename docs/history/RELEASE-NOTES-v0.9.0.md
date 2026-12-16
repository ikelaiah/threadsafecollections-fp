# ThreadSafeCollections-FP v0.9.0

16 December 2026 · [Change summary](PR_v0.9.0.md) · [Changelog](../../CHANGELOG.md)

## What this release freezes

The [public API](../reference/api-freeze.md) of the four native collection
families is frozen for the 1.0 release candidate. v0.8.11 applications can
rebuild without changing collection calls. CI compares declarations and
compiles a client on both maintained platforms. The freeze covers source
compatibility. Rebuild compiled units when changing versions.

The [support matrix](../reference/contracts-and-limitations.md#supported-and-verified-environments)
covers Free Pascal 3.2.2 on Windows and Linux x86-64. It lists the tested
Lazarus versions for package users.

## Measure your workload

The [performance guide](../guides/performance.md) reports 42 scenarios at
1,000, 10,000 and 100,000 items. It includes the benchmark environment,
all samples and a command for comparing your own run.

CSV consumers should read columns by name. Use `items` for the input size,
`operations` for the throughput denominator and `sample_1_us` through
`sample_5_us` for individual timings. Previous runs included different
setup costs and omitted some work for uneven sizes. Use v0.9.0 as the
start of the new series.

## Upgrading

If you are upgrading from v0.8.10 or earlier, also review the
[hash helper migration](RELEASE-NOTES-v0.8.11.md).
The next milestone is the [1.0 release candidate](../../ROADMAP.md).
