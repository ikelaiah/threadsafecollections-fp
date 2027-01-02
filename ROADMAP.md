# ThreadSafeCollections-FP roadmap

[Documentation home](docs/start/index.md) · [Project README](README.md) · [Changelog](CHANGELOG.md)

**v1.12.0 improves [integer FIFO batches](benchmarks/concurrency/README.md).**
The next compatibility milestone depends on a demonstrated migration need. The
[API contract](docs/reference/api-freeze.md) defines what you can rely on today.

## Product direction and sequencing

The stable native core has four families.

- `TThreadSafeList<T>`
- `TThreadSafeDeque<T>`
- `TThreadSafeDictionary<TKey, TValue>`
- `TThreadSafeHashSet<T>`

The 1.x series preserves the documented source API while adding compatible
operations. Rebuild when changing versions. The compiler's unit files are
specific to a build.

The long-term direction has two complementary surfaces:

- **Native API** — the `TThreadSafe*` types and modern operations designed for
  concurrent programs.
- **Compatibility API** — familiar names and signatures, backed by the same
  tested storage engines, to make accepted migrations predictable.

The compatibility program is a **post-1.0 decision gate**, not a release gate
for 1.0. It starts only after a concrete migration use case or demonstrated user
demand is accepted and a machine-readable manifest defines the intended surface.
This preserves the 2.0 direction without making speculative breadth compete
with the quality of the native core.

### What “drop-in” means if the compatibility gate is accepted

Accepted compatibility-profile programs should be able to compile by selecting
the façade package or adjusting the relevant `uses` entry, without renaming
collection types or rewriting algorithms. Compatibility must cover documented
signatures, results, exceptions, ownership, notifications, capacity, and
enumeration behavior. Each intentional difference must appear in a generated
report.

This is source-level compatibility on supported Free Pascal compilers; it does
not promise binary compatibility with precompiled units or private layouts.

### Compatibility profiles

The accepted manifest will classify each public item as Core, Extended, an
intentional difference, or out of scope.

- **Core:** array algorithms; enumerable/enumerator and pair foundations;
  lists, queues, stacks, dictionaries, hash sets; object-owning variants;
  thread-safe lists; and bounded threaded queues.
- **Extended:** sorted and ordered families, tree maps and sets, indexed trees,
  additional hash-map strategies, and safe collection views.

Private, deprecated, and experimental helpers are excluded unless the manifest
explicitly includes them.

## Guiding principles

- **Correctness before cleverness.** Managed types, ownership, exceptions, and
  concurrency edge cases must be correct before an optimization is retained.
- **Tests are part of the product.** Important claims run in CI, rather than
  existing only as historical local results.
- **Thread safety has precise boundaries.** Individual operations, atomic
  compound operations, and multi-operation workflows are documented separately.
- **Deadlocks are correctness bugs.** Lock ordering, iteration, callbacks,
  bulk operations, and destruction require deliberate regression coverage.
- **Performance claims are reproducible.** Measurements include the workload,
  environment, configuration, and regression budget.
- **Documentation is part of the API.** Public behavior includes complexity,
  concurrency, iterators, ownership, and exceptions.
- **Depth before breadth.** Existing collections become excellent before new
  families are committed.
- **Compatibility is tested, not inferred.** A similar method name is not a
  compatibility guarantee.

## Historical baseline — 0.8.5

The 0.8.5 roadmap recorded a solid correctness and performance foundation:

- `TThreadSafeList<T>`, `TThreadSafeDeque<T>`,
  `TThreadSafeDictionary<TKey, TValue>`, and `TThreadSafeHashSet<T>`;
- array, circular-buffer, and chained-hash-table storage;
- managed-type-safe List and Deque operations;
- slab allocation for Dictionary and HashSet entries;
- optimized hashing and average O(n+m) HashSet intersection;
- bulk operations designed to avoid cross-collection lock-order deadlocks;
- lock-holding iteration for List, Deque, and HashSet, and snapshot iteration
  for Dictionary;
- 118 FPCUnit tests with no reported HeapTrc leaks on the recorded Win64 run;
- Windows and Linux example builds; and
- generated API cheat sheets, collection guides, examples, and benchmarks.

The principal limitations identified at 0.8.5 were one exclusive
`TCriticalSection` per collection, unsafe re-entry through manual `Lock()`
tokens, inconsistent iterator behavior, non-uniform default construction and
comparer integration, incomplete compatibility coverage, incomplete CI gates,
and point-in-time rather than regression-controlled benchmarks.

## Historical baseline — 0.8.6

The 0.8.6 release reworked onboarding and accuracy: a shorter README with a
verified five-minute first run, a documentation home and building guide, a
roadmap to 2.0, current guides separated from historical snapshots, and
corrected dependency, platform, locking, benchmark, and hash guidance. It was
documentation-only and did not change the Pascal API or runtime behavior.

The remaining weaknesses at 0.8.6 were primarily verification and contract
maturity:

- CI did not run the complete FPCUnit suite on any environment;
- concurrency, leak, portability, and benchmark results were not continuous
  release gates;
- iterator behavior differed between collection families;
- `Lock()` had important re-entry limitations;
- comparer, hashing, and construction defaults were not fully uniform; and
- package metadata (still 0.8.5) and documentation versions could drift.

## Historical baseline — 0.8.7

The project contains generic, per-instance-synchronized List, Deque,
Dictionary, and HashSet implementations; array, circular-buffer, and
chained-hash-table storage; managed-type-aware operations; optimized hashing;
bulk-operation lock-order protections; lock-holding enumeration for List,
Deque, and HashSet; and snapshot enumeration for Dictionary.

0.8.7 delivered the CI and verification milestone:

- the full practical FPCUnit suite, with HeapTrc leak verification, runs
  automatically on Windows CI and on Linux CI through `run-tests.ps1` and
  `run-tests.sh`, and the test runner links `cthreads` on Unix;
- a package smoke build verifies version, source inclusion, `lazbuild`
  compilation, and a tiny consumer, automated on Linux CI and reproducibly
  documented on Windows;
- documentation checks verify local links, heading fragments, code fences,
  example paths, and stale cheat sheets, and release-metadata checks keep
  README badges, package metadata, changelog, release notes, documentation
  home, and generated cheat sheet on one version;
- CI jobs are separated by concern so reports identify examples, tests,
  packaging, or documentation failures; and
- package metadata was brought to 0.8.7 and the misdated v0.8.6 release
  record was corrected.

## Release under review — 1.12.0

The four native collections have 276 FPCUnit tests. Windows and Linux CI
run the suite with leak checks, compile the examples, verify beginner
output and build a Lazarus package consumer.

| Release | What changed |
|---|---|
| [0.8.9](docs/history/RELEASE-NOTES-v0.8.9.md) | Re-entrant lock tokens, consistent exceptions and documented construction rules |
| [0.8.10](docs/history/RELEASE-NOTES-v0.8.10.md) | Safer list edits, deque lifetimes and capacity checks, with verified versioned manuals |
| [0.8.11](docs/history/RELEASE-NOTES-v0.8.11.md) | Type-aware dictionary hashing, full-precision floating-point keys and symmetric set equality |
| [0.9.0](docs/history/RELEASE-NOTES-v0.9.0.md) | Frozen native source API, measured Windows baseline and verified support matrix |
| [1.0.0-rc.1](docs/history/RELEASE-NOTES-v1.0.0-rc.1.md) | Clean installs, tagged upgrades, extended stress and repeat measurements |
| [1.0.0](docs/history/RELEASE-NOTES-v1.0.0.md) | Stable native contracts, verified candidate upgrades and the default 1.0 manual |
| [1.0.1-rc.1](docs/history/RELEASE-NOTES-v1.0.1-rc.1.md) | Opt-in adaptive dictionary locking |
| [1.0.1](docs/history/RELEASE-NOTES-v1.0.1.md) | Verified upgrade paths, batch-size guidance and leak-free XML discovery |
| [1.1.0](docs/history/RELEASE-NOTES-v1.1.0.md) | Atomic dictionary and set workflows and read-only snapshots |
| [1.2.0](docs/history/RELEASE-NOTES-v1.2.0.md) | Opt-in striped sets with snapshot iteration |
| [1.3.0](docs/history/RELEASE-NOTES-v1.3.0.md) | Sorted List insertion, bounds and inclusive ranges |
| [1.3.1](docs/history/RELEASE-NOTES-v1.3.1.md) | Performance engineering tutorial and reference corrections |
| [1.3.2](docs/history/RELEASE-NOTES-v1.3.2.md) | Lock striping guide and hash trace |
| [1.4.0](docs/history/RELEASE-NOTES-v1.4.0.md) | Opt-in striped Dictionary |
| [1.5.0](docs/history/RELEASE-NOTES-v1.5.0.md) | Exact threshold checks |
| [1.6.0](docs/history/RELEASE-NOTES-v1.6.0.md) | Atomic batch consumption |
| [1.7.0](docs/history/RELEASE-NOTES-v1.7.0.md) | Memory reclamation |
| [1.8.0](docs/history/RELEASE-NOTES-v1.8.0.md) | Capacity planning |
| [1.9.0](docs/history/RELEASE-NOTES-v1.9.0.md) | Dictionary key batches |
| [1.10.0](docs/history/RELEASE-NOTES-v1.10.0.md) | Deque batch previews |
| [1.11.0](docs/history/RELEASE-NOTES-v1.11.0.md) | Bounded batch pops |
| [1.12.0](docs/history/RELEASE-NOTES-v1.12.0.md) | Concurrent FIFO performance |

### What v1.12.0 guarantees

- The [source contract](docs/reference/api-freeze.md) preserves earlier calls.
  CI checks declarations and a compiled caller on Windows and Linux.
- The [performance baseline](docs/guides/performance.md) covers 42 scenarios
  at three sizes with reproducible inputs, raw timings and a comparison tool.
- The [support matrix](docs/reference/contracts-and-limitations.md#supported-and-verified-environments)
  records the exact compiler, Lazarus, OS and architecture combinations.

### Release review

The [upgrade guide](docs/start/upgrading.md) covers clean builds from
source and Lazarus, upgrades from v1.0.x through v1.11.0, and the legacy
byte-buffer hash migration. The [performance review](docs/guides/performance.md#stable-release-recheck)
compares three runs on the baseline machine.

### After 1.0

1. Triage reports from real applications, especially custom comparers,
   object lifetimes and iteration under contention. Ship compatible fixes
   in 1.0.x and repeat the [release gates](#release-gates) for each patch.
2. Keep callback and locking contracts covered by race tests and runnable examples.
3. Recheck throughput on representative hardware before changing locking
   or storage. Retain the original samples for comparison.

## Milestones at a glance

| Version | Theme | Primary outcome |
|---|---|---|
| 0.8.7 | CI and verification | Existing correctness claims become automated checks |
| 0.8.8 | Concurrency hardening | Races, deadlocks, iteration, resize, and lifetime behavior are exercised |
| 0.8.9 | API consistency and 1.0 preparation | **Delivered** (2026-08-24); pre-1.0 inconsistencies resolved, `Lock()` finalized, contracts documented |
| 0.8.10 | Correctness and documentation | **Delivered** — bounds, ownership, callback and manual publishing fixes |
| 0.8.11 | Hashing and set equality | **Delivered** — key distribution, real values and mixed comparers |
| 0.9.0 | API freeze | **Delivered** — source contract, reproducible baseline and support matrix |
| 1.0.0-rc.1 | Release candidate | **Delivered** — clean builds, upgrade checks and extended stress |
| 1.0.0 | Stable native core | **Delivered** — stable contracts for four collection families |
| 1.0.1 | Dictionary locking and measurement | **Delivered** — adaptive locking stays opt-in |
| 1.1.0 | Atomic concurrent workflows | **Delivered** — compound operations for common check-then-act races |
| 1.2.0 | Read scalability | **Delivered** — opt-in striped sets and measured contention |
| 1.3.0 | Native sorted List operations | **Delivered** — atomic insertion and inclusive ranges |
| 1.3.1 | Performance engineering | **Delivered** — documentation and reference corrections |
| 1.3.2 | Lock striping in depth | **Delivered** — guide and runnable example |
| 1.4.0 | Native striped Dictionary | **Delivered** — independent tables and atomic updates |
| 1.5.0 | Striped thresholds | **Delivered** — early exit for size checks |
| 1.6.0 | Atomic batch consumption | **Delivered** — Deque and HashSet batch claims |
| 1.7.0 | Memory reclamation | **Delivered** — explicit compaction and Deque trimming |
| 1.8.0 | Capacity planning | **Delivered** — explicit reservation and bulk insertion |
| 1.9.0 | Dictionary key batches | **Delivered** — ordered reads, exact claims and cleanup |
| 1.10.0 | Deque batch previews | **Delivered** — inspect either end in pop order |
| 1.11.0 | Bounded batch pops | **Delivered** — consume short groups from either end |
| 1.12.0 | Concurrent FIFO performance | **Under review** — integer ring copies and dictionary measurements |
| Future | Conditional compatibility breadth | Ordered/advanced families only after the compatibility gate |
| Future | Conditional 2.0 preview | Feature-complete façade, migration tooling, and validation |
| 2.0.0 | Conditional compatibility guarantee | Release-gated replacement surface for accepted profiles |

## 0.8.7 — CI and verification

> **Delivered in v0.8.7 (2026-08-16).** See the
> [v0.8.7 release notes](docs/history/RELEASE-NOTES-v0.8.7.md) for what was automated.

- Run the practical FPCUnit suite in CI, separating fast unit, long stress,
  leak, benchmark, and example jobs where appropriate.
- Establish Windows and Linux runtime coverage and clearly document any scope
  that cannot yet run on a platform.
- Preserve HeapTrc verification where applicable and document its limits.
- Add a Lazarus/package smoke build that verifies paths, dependencies, unit
  compilation, version, source inclusion, and, where practical, a tiny consumer.
- Check release metadata across README badges, `CHANGELOG.md`, package metadata,
  generated documentation, and release notes.
- Automate inexpensive documentation checks: local links, referenced files,
  example paths, stale generated cheat sheets, and compilable examples.

### Exit criteria

- Full practical FPCUnit coverage runs automatically on the primary Windows
  environment, with Linux scope established and documented.
- Examples compile on Windows and Linux; package smoke verification is automated
  or reproducibly documented.
- Leak-verification scope and actual CI coverage are accurately documented.
- CI reports identify whether examples, tests, packaging, or documentation failed.

## 0.8.8 — Concurrency hardening

> **Delivered in v0.8.8 (2026-08-17).** See the
> [v0.8.8 release notes](docs/history/RELEASE-NOTES-v0.8.8.md) for what was hardened.

- Add deterministic, barrier/event-coordinated tests for List, Deque,
  Dictionary, and HashSet under concurrent add, remove, lookup, resize,
  enumeration, collision, and bulk-operation workloads.
- Maintain bounded-completion deadlock regressions for opposite lock order,
  cross-collection input, lock-holding enumeration, manual lock tokens,
  callbacks, and lifetime/destruction boundaries.
- Decide whether the current lock-holding versus snapshot iterator difference
  remains intentional or converges toward a common policy; measure safety,
  compatibility, memory, and performance before changing it.
- Exercise valid and invalid boundaries for worker threads, enumerators,
  snapshots, interfaces, and lock tokens that refer to a collection.
- Add randomized stress tests for add, remove, contains, clear, resize,
  enumeration, ranges, and poor hashes. Record seed, iterations, thread count,
  collection type, and operation mix for reproduction.

### Exit criteria

- Every core collection has intentional multi-thread stress coverage.
- Lock-order, collision, resize, iterator, and lifetime regressions have direct tests.
- Randomized failures report reproducible seeds.
- No known high-severity race, deadlock, corruption, or managed-memory defect remains open.

## 0.8.9 — API consistency and 1.0 preparation

> **Delivered in v0.8.9 (2026-08-24).** See the
> [v0.8.9 release notes](docs/history/RELEASE-NOTES-v0.8.9.md) for what was
> finalized.

- Normalize or deliberately document default construction, custom comparers,
  equality/hash functions, built-in specializations, and invalid callback behavior.
- Review related List, Deque, Dictionary, and HashSet names and contracts without
  renaming merely for visual symmetry.
- Specify and test duplicate keys, missing keys, indexes, empty deque operations,
  capacities, callback exceptions, partial bulk failures, and allocation failures
  where practical.
- Document how the owning thread can use `Lock()` for a sequence of public
  calls on one collection, including nested tokens and release order.
- Document purpose, complexity, atomicity, blocking, iterator implications,
  ownership, and exceptions for public core methods.
- Review the candidate 1.0 public surface, final pre-1.0 deprecations, direct
  `-Fu` use, Lazarus installation, clean-checkout builds, and version consistency.

### Exit criteria

- Construction, comparer, and hash behavior are consistent or intentionally documented.
- Iterator and manual-lock policies are finalized for 1.0.
- Core APIs have concurrency and ownership documentation, and known breaking
  inconsistencies are resolved.
- The candidate 1.0 surface, package metadata, and release metadata are reviewed.

## 1.0.0 — Stable native core

1.0 marks stable, tested contracts for the four native core families. It does
not claim that every possible concurrent collection exists, nor does it depend
on the compatibility program.

### Guarantees

- Stable public core APIs under Semantic Versioning.
- Documented synchronization, iterator, ownership, exception, and lifetime rules.
- Automated unit, multi-platform, stress, leak, package, and example verification.
- Reproducible benchmark tooling and useful complexity expectations.
- A published support matrix naming the Free Pascal, Windows, Linux, Lazarus,
  and other targets actually exercised.

Thread-safe individual operations do not automatically make a sequence such as
`if Contains(X) then Remove(X);` atomic. Users need a documented compound API,
an explicitly supported scoped-access mechanism, or external synchronization.

### Release gates

The [v1.0.0 review](docs/history/RELEASE-NOTES-v1.0.0.md) records the
evidence and remaining limits. Repeat these gates on every release.

- Normal CI and supported-environment FPCUnit tests pass.
- Concurrency stress and package smoke verification pass.
- No known critical/high correctness, deadlock, corruption, or leak defect remains.
- All core families have tested examples, reviewed stable APIs, and documentation
  that matches actual behavior.

## 1.1.0 — Atomic concurrent workflows

The [atomicity table](docs/guides/thread-safety-and-iteration.md#atomic-workflows)
and [runnable example](examples/documentation/AtomicJobs.pas) cover four
Dictionary methods, two HashSet methods, and read-only snapshots.
Use existing scoped lock tokens for exclusive multi-step access.
The bounded queue façade has not been accepted, so cancellation, drain,
shutdown and queue metrics remain outside this release.

### Exit criteria

- Concurrent claims, contended increments and randomized operation histories pass.
- Tests cover callback retries, reentry, exceptions and snapshot lifetimes.
- The existing caller still compiles and all four typed interfaces remain unchanged.

## 1.2.0 — Read scalability

[Striped sets](docs/guides/hash-set.md#striped-sets) give each partition its
own storage and lock. Single-key operations can proceed in parallel.
Ordered acquisition protects exact counts, consistent snapshots and scoped
access. Each partition resizes independently. Intersection prepares its
source index before acquiring the destination locks.

The [scaling study](benchmarks/scaling/README.md) evaluates single locks,
reader/writer synchronization, partitioning and adaptive dictionary locks.
Keep existing defaults. Defer lock-free paths and approximate counts.
No fairness guarantee is added.

### Exit criteria

- Read-heavy workloads show a material, reproducible gain over the 1.0 baseline.
- Write-heavy and mixed workloads have no unexplained material regression.
- Race, starvation, resize, destruction, and cross-collection stress suites pass.
- The selected lock policy and fairness guarantees are public documentation.

## 1.3.0 — Sorted List operations

The [native List](docs/guides/list.md#sorted-operations) supports insertion
after ties, rank boundaries and inclusive ranges under the existing lock.
[Model tests](tests/SortedListTests.pas) check both directions, duplicate
keys, managed values, failures and concurrent access. The [scaling
study](benchmarks/sorted-list/README.md) counts comparisons separately
from array movement. This release makes no drop-in compatibility claim.

## 1.4.0 — Striped Dictionary

[Independent dictionaries](docs/guides/dictionary.md#striped-dictionary)
reduce contention for unrelated keys. The [experiment](benchmarks/striped-dictionary/README.md)
compares five partition counts with the original and adaptive modes.
Keep striping optional because whole-map operations take every lock.

### Ordered collection evaluation

Iteration in hash order cannot provide sorted ranges. For occasional reports,
sort a snapshot outside the lock. For frequent ordered updates, a sorted List
provides binary search but moves a suffix on insertion. A balanced tree could
reduce movement, at the cost of node allocation and synchronization during
rebalancing. A concurrent ordered map or set needs a concrete range workload,
rules for duplicate ordering and snapshots, and differential tests before
adoption. Leave both families outside v1.4.0.

## 1.6.0 — Atomic batch consumption

Claim exact batches from either end of a Deque or from an unordered set.
The [study](benchmarks/batches/README.md) separates cursor reuse from
striped locking and reports lookup and insertion checks. Dictionary
claims follow in v1.9.0 with explicit rules for equivalent and missing keys.

## 1.7.0 — Memory reclamation

After a burst, applications can release unused entry blocks and shrink
tables or Deque buffers. The [retention study](benchmarks/retention/README.md)
measures the trade-off between keeping storage and paying to regrow.
Removal still leaves capacity available for reuse by default.

## 1.8.0 — Capacity planning

Reserve space when the next import size becomes known. The
[capacity study](benchmarks/capacity/README.md) compares incremental and
bulk imports, including reservation time, memory and refills. Striped
instances divide the hint evenly. A busy partition can still grow.

## 1.9.0 — Dictionary key batches

A worker can now request specific keys. An exact claim fails if any key
is missing or equivalent to another requested key. Cleanup skips missing
keys. The [comparison](benchmarks/dictionary-batches/README.md) measures
both operations and ordered reads against a v1.8.0 loop under one token.

## 1.10.0 — Deque batch previews

Inspect the next group of jobs without consuming it. The
[preview study](benchmarks/deque-peeks/README.md) compares the cost of
copying a short group with copying the whole queue.

## 1.11.0 — Bounded batch pops

Drain a queue in groups even when the final group is short. The
[drain study](benchmarks/deque-drain/README.md) compares a single call
with a lock token, count check and exact pop.

## 1.12.0 — Concurrent FIFO performance

Copy integer batches across the ring boundary in at most two spans.
The [concurrency study](benchmarks/concurrency/README.md) also examines
adaptive and striped dictionaries under skewed access.

## Compatibility decision gate

Before committing the proposed compatibility track, the project must have a
concrete migration use case or demonstrated demand, maintainers willing to own
the long-term contract, and an approved manifest. The discovery work then:

- defines pair, enumerable, enumerator, comparer, equality, notification,
  exception, and collection-view contracts;
- separates storage engines from native and compatibility façades;
- adds compile fixtures in `objfpc` and `delphi` modes and behavioral fixtures
  for duplicates, missing keys, ranges, capacity, managed values, enumeration,
  notification ordering, and ownership; and
- chooses façade unit names, namespace behavior, package search order,
  deprecation policy, API-diff automation, and the iterator/locking contract.

No compatibility type is promised until it appears in the reviewed manifest.

## Future work — Conditional compatibility breadth

If the gate is accepted:

- Add sorted List behavior, ordered Dictionary variants, sorted sets, balanced
  tree maps/sets, indexed variants, range queries, ordering policies, and
  object-owning/notification behavior required by the Extended manifest.
- Complete accepted advanced hash-map strategies and collection views. Borrowed
  or pointer views must not silently outlive mutation; safety exceptions are
  documented as intentional incompatibilities.
- Complete the Extended manifest; test Windows x86-64 and Linux on x86-64 and
  ARM64 where infrastructure permits; keep macOS out of scope for now; add
  32-bit overflow/capacity tests.
- Ship versioned archives, checksums, package metadata, clean install/uninstall
  checks, and reproducible documentation generation.

### Exit criteria

- Every accepted item is implemented or has a reviewed, documented safety exception.
- Ordered/tree differential tests verify insert, remove, search, rank, range,
  and enumeration; complexity claims match scaling benchmarks.
- Primary platform/compiler combinations pass unit, stress, leak, example,
  packaging, and compatibility fixtures.

## Future work — Conditional 2.0 compatibility preview

- Mark the accepted façade feature-complete and freeze the proposed 2.0 surface.
- Publish API-diff and compatibility reports, precise native-API deprecations,
  migration guidance, release candidates, and benchmark results.
- Validate representative applications using managed records, interfaces,
  ownership, custom comparers, packages, and multi-threaded producer/consumer
  workloads.

### Exit criteria

- Core and Extended profiles have no accidental gaps.
- Representative applications compile without collection-level rewrites beyond
  selecting the façade.
- Critical/high preview findings are closed with regression tests, and release
  packages, documentation, and benchmarks are ready.

## 2.0.0 — Conditional compatibility and performance guarantee

2.0 is released only when the accepted profiles have a 100% pass rate for their
compile and behavioral fixtures, with no unlisted differences in signatures,
exceptions, ownership, notifications, views, or enumeration.

The release also requires no known critical/high correctness, deadlock, race,
use-after-free, double-free, or leak defect; passing unit, differential, stress,
cancellation, collision, allocation-failure, and cross-collection suites; and
complete atomicity, blocking, fairness, iterator, callback, and destruction
documentation.

Benchmark reports must cover scalar, string, record, interface, and object
payloads; normal/adversarial hashes; bulk operations; and contention mixes. CI
flags median regressions above 5% and blocks unexplained regressions above 10%
against the frozen 1.5 baseline on controlled runners.

## Cross-cutting test, documentation, and release discipline

All milestones build on compile contracts, behavior contracts, model/differential
tests, deterministic and randomized concurrency histories, managed-memory and
leak tests, performance tests with recorded metadata, and clean package tests.
Fast checks run on pull requests; expensive stress, platform, memory-tooling,
and benchmark jobs may run nightly or before releases.

Maintain a five-minute quick start; installation/build guide; collection guides;
generated reference and cheat sheet; concurrency/atomicity, iterator,
comparer/hashing, ownership/lifetime, benchmark, and migration guides. Examples
claimed as supported should compile in CI.

Every release updates the changelog, package/version metadata, generated docs,
and relevant migration notes; runs the checks appropriate to its milestone; and
publishes reproducible performance evidence for material changes. From 1.0,
patch releases are compatible fixes, minor releases add compatible capability,
and breaking public changes require strong justification and an appropriate
major version.

## Explicit non-goals

- Preserving private layout or undocumented implementation accidents.
- Promising undocumented iteration order or invalid-after-mutation pointer views.
- Calling a feature lock-free without demonstrated safety and performance value.
- Sacrificing managed-type safety, ownership correctness, or deadlock freedom
  for a microbenchmark result.
- Claiming support for platforms, profiles, or types that are not tested and
  accepted by the published contract.
- Making multiple independent method calls automatically atomic.

## How to read progress

Progress is measured by automated verification, prevented regressions, verified
platform coverage, documentation that matches implementation, reproducible
performance results, and fewer ambiguous API behaviors—not by the number of
type names. Release notes should link to the relevant test, API-diff, benchmark,
and compatibility reports.

The immediate success criterion is a modest, evidence-backed 1.0 claim: these
are the collections provided, these are their concurrency guarantees, and these
are the environments continuously verified. The 2.0 claim becomes available
only after the compatibility decision gate and its release criteria are met.
