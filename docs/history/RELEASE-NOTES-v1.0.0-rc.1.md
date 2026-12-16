# ThreadSafeCollections-FP v1.0.0-rc.1

**17 December 2026 · First release candidate**

The four collection families keep the v0.9.0 source API. This release
tests what happens when you bring an existing application to a fresh
checkout. The library sources are unchanged.

[Try the candidate](../start/upgrading.md) · [Review the API](../reference/api-freeze.md) · [See the change summary](PR_v1.0.0-rc.1.md)

## Release gates

| Gate | Evidence | Decision |
|---|---|---|
| Install and upgrade | A clean FPC build and an isolated Lazarus package both run the same caller from the v0.9.0 tag. A separate check covers the v0.8.10 hash migration. | Local checks passed. Both package jobs repeat them. |
| Source compatibility | Frozen declarations and a compiled caller cover List, Deque, Dictionary and HashSet. | No API changes. |
| Concurrency and leaks | [Local results](../../tests/LatestTestOutput.md) cover 193 standard and 95 additional executions. Each process reported zero unfreed blocks. | Repeat on both supported CI hosts. |
| Examples and manual | CI compiles 16 examples, verifies seven outputs and checks manual links, recipes and metadata. | Require green [CI](https://github.com/ikelaiah/threadsafecollections-fp/actions/workflows/ci.yml) before publication. |
| Performance | [Repeat measurements](../guides/performance.md#candidate-recheck) include the raw samples and environment. | Review noisy workloads before promising throughput. |
| Defects | No known critical or high correctness, deadlock, corruption or leak defect at review. | Triage candidate reports before promotion. |

## What to try in an application

Rebuild your existing application with the same compiler and compare
the results on a representative workload. Pay particular attention to
custom key comparisons, object lifetimes and writes during iteration.
For a failure, include a small reproducer and the compiler and OS versions
in an [issue](https://github.com/ikelaiah/threadsafecollections-fp/issues).

## Before v1.0.0

Keep v0.9.0 as the default manual during testing. Review feedback, resolve
blocking defects and rerun the [release gates](../../ROADMAP.md#release-gates)
on the final revision. The [support matrix](../reference/contracts-and-limitations.md#supported-and-verified-environments)
continues to cover Windows and Linux x86-64 with FPC 3.2.2.
