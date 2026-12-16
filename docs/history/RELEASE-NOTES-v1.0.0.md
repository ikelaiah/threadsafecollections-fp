# ThreadSafeCollections-FP v1.0.0

**17 December 2026 · First stable release**

The native List, Deque, Dictionary and HashSet now have a stable
[source API](../reference/api-freeze.md). Applications using v0.9.0 or
v1.0.0-rc.1 can rebuild without changing their collection calls. The
collection implementations are unchanged.

[Run the first example](../start/quick-start.md) · [Upgrade an application](../start/upgrading.md) · [Check platform support](../reference/contracts-and-limitations.md#supported-and-verified-environments)

## What stable means for your application

| You can rely on | Your application still manages |
|---|---|
| Each collection synchronizes its individual operations. | Hold a [lock token](../guides/lock-tokens.md) when multiple calls on one collection must act together. |
| A dictionary loop reads a snapshot. List, deque and set loops hold the lock. | Keep locked loops short. Keep each collection alive until its users finish. |
| The documented native API stays source compatible during 1.x. | Rebuild compiled units when you change the library or compiler. |
| The collections protect their own structure. | Manage the lifetime and synchronization of stored objects. |

## Upgrading from the candidate

The Lazarus package and the candidate both use numeric version `1.0.0`.
Check out the `v1.0.0` tag, confirm the package description and rebuild in
a clean directory. The [upgrade guide](../start/upgrading.md) includes
a separate migration for applications using the old untyped hash helper.

## Release review

| Gate | Evidence |
|---|---|
| Public API | [Frozen declarations](../../tests/api-v0.9.0.txt) and the original v0.9.0 caller cover all four families. |
| Fresh install and upgrade | [Six checks](../../tools/check_upgrade.py) cover old and migrated hashes, three source builds and the compiled package. |
| Concurrency and leaks | Each supported CI host runs 193 tests and 95 additional executions, including 12 stress seeds. Every process must report zero unfreed blocks. |
| Examples and documentation | Release checks cover 16 example builds, seven output checks and validated versioned manuals. |
| Performance | [Three repeat runs](../guides/performance.md#stable-release-recheck) cover 126 workload and size combinations. Results vary even with identical library code. |
| Defects | No open issue or pull request identified a release blocker at review. The candidate had a short feedback window. |

[Tagged CI runs](https://github.com/ikelaiah/threadsafecollections-fp/actions/workflows/ci.yml?query=branch%3Av1.0.0) · [Release checklist](../../ROADMAP.md#release-gates) · [Change summary](PR_v1.0.0.md)

## Reporting a problem

Include a small reproducer, target OS, FPC version and the stress seed
when relevant in a [GitHub issue](https://github.com/ikelaiah/threadsafecollections-fp/issues).
Compatible fixes ship as 1.0.x patches. The next planned feature milestone
focuses on atomic operations.
