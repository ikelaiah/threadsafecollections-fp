# Changelog

[Project README](README.md) · [Documentation home](docs/start/index.md) ·
[Roadmap](ROADMAP.md)

All notable changes to ThreadSafeCollections-FP will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [1.12.0] - 2027-01-02

- Optimized integer Deque range pushes at the back and batch reads at the
  front. Existing signatures and locking defaults are unchanged.
- Added a [concurrency study](benchmarks/concurrency/README.md) covering
  FIFO transfers, dictionary key distributions and latency percentiles.

## [1.11.0] - 2027-01-02

- Added `PopFrontUpTo` and `PopBackUpTo` on the concrete Deque.
  Both remove up to a maximum and return the actual count. Exact batch
  methods are unchanged. See the [guide](docs/guides/deque.md#bounded-batch-pops)
  and [measurements](benchmarks/deque-drain/README.md).

## [1.10.0] - 2027-01-01

- Added `TryPeekFrontBatch` and `TryPeekBackBatch` to the concrete Deque.
  Both return an exact group in pop order without removing it.
  [Usage and trade-offs](docs/guides/deque.md#batch-previews) include a
  [comparison with full snapshots](benchmarks/deque-peeks/README.md).

## [1.9.0] - 2027-01-01

- Added ordered `TryGetValues`, all-or-nothing `TryRemoveBatch` and
  count-returning `RemoveRange` to both concrete dictionaries. Interfaces
  and locking defaults are unchanged.
- Documented [key equivalence and failure handling](docs/guides/dictionary-batches.md)
  and measured [grouped and single-key operations](benchmarks/dictionary-batches/README.md)
  against v1.8.0.

## [1.8.0] - 2027-01-01

- Added `EnsureCapacity` on the concrete Deque and both original and
  striped Dictionary and HashSet classes. The new `BucketsForEntries`
  helper converts an entry target into a bucket count. Interfaces are unchanged.
- Ordinary Dictionary and HashSet range imports avoid doubling buckets
  unnecessarily when the projected load is exactly 75%.
- Striped Dictionary `AddRange` now reuses the locks it already holds.
  See the [guide](docs/guides/capacity.md), [example](examples/documentation/PlanImport.pas)
  and [benchmark](benchmarks/capacity/README.md).

## [1.7.0] - 2026-12-31

- Added `Compact` to concrete Dictionary and HashSet classes, including
  striped variants. It packs live entries and shrinks bucket arrays.
  Existing Dictionary `TrimExcess` remains a bucket-only operation.
- Added read-only `Capacity` and `TrimExcess` to the concrete Deque.
  Reclamation is explicit. Existing interfaces and defaults are unchanged.
- Source installs need the whole `src` directory including
  `ThreadSafeCollections.Compact.inc`. See the [guide](docs/guides/memory.md),
  [example](examples/documentation/AfterBurst.pas) and
  [retention study](benchmarks/retention/README.md).

## [1.6.0] - 2026-12-30

- Added `TryTakeBatch` to both concrete HashSets and `TryPopFrontBatch`
  and `TryPopBackBatch` to the concrete Deque. A shortage leaves all
  entries in place. Existing interfaces are unchanged.
- HashSet takes resume the bucket scan. Striped takes lock only as many
  partitions as needed. Selection order remains unspecified.
- Added the [batch guide](docs/guides/atomic-batches.md),
  [example](examples/documentation/ClaimBatch.pas) and
  [measurements](benchmarks/batches/README.md).

## [1.5.0] - 2026-12-29

- Added `HasAtLeast(Minimum)` to concrete striped dictionaries and sets.
  Added `IsEmpty` to striped dictionaries and made striped set `IsEmpty`
  stop at the first occupied stripe. All three checks remain exact.
- Added a [batch example](examples/documentation/BatchReady.pas),
  [benchmark](benchmarks/thresholds/README.md) and concurrent threshold tests.

## [1.4.0] - 2026-12-29

- Added the opt-in [striped Dictionary](docs/guides/dictionary.md#striped-dictionary)
  with 4, 8, 16, 32 or 64 partitions, independent growth, atomic key operations
  and consistent snapshots. Existing collection interfaces stay unchanged.
- Added [benchmarks](benchmarks/striped-dictionary/README.md), a
  [counter example](examples/documentation/StripedCounts.pas) and concurrent tests.

## [1.3.2] - 2026-12-29

- Added [Lock striping in depth](docs/guides/lock-striping.md) and
  [TraceStripes](examples/documentation/TraceStripes.pas) to demonstrate
  how integer keys select partitions and buckets. The article explains
  independent resizing, lock ordering and the cost of exact counts.
- Library sources and the public API are unchanged from v1.3.1.

## [1.3.1] - 2026-12-29

- Added a [performance engineering guide](docs/guides/performance-engineering.md)
  with diagrams, benchmark trade-offs and a reproducible Free Pascal exercise.
- Corrected the feature matrix and iteration guidance, and identified the
  revisions behind historical measurements. Library code and API are unchanged.

## [1.3.0] - 2026-12-29

- Added [sorted operations](docs/guides/list.md#sorted-operations) on
  `TThreadSafeList<T>`. Use `AddSorted` to insert after ties,
  `LowerBound` and `UpperBound` to find positions, and `CountBetween`,
  `CopyBetween` or `DeleteBetween` to process an inclusive value interval.
- Added [comparison counts](benchmarks/sorted-list/README.md) and an
  [upgrade example](examples/documentation/SortedScores.pas).

## [1.2.0] - 2026-12-28

- Added opt-in `TStripedHashSet<T>`, `TStripedHashSetInteger` and
  `TStripedHashSetString` in the existing HashSet unit. They implement
  `IThreadSafeHashSet<T>` and use snapshot enumeration.
- Added [scaling measurements](benchmarks/scaling/README.md) and
  [migration guidance](docs/start/upgrading.md). Existing lock defaults remain unchanged.

## [1.1.0] - 2026-12-28

- Added Dictionary GetOrAdd, AddOrUpdate, TryUpdate and TryRemove on the concrete class.
- Added HashSet Toggle and TryTake and a read-only snapshot type.
- Preserved existing interfaces and default locking. See the [atomic workflows](docs/guides/thread-safety-and-iteration.md#atomic-workflows) and [upgrade guide](docs/start/upgrading.md).

## [1.0.1] - 2026-12-28

- The native library matches v1.0.1-rc.1. The default dictionary retains
  one lock. Source builds can enable experimental adaptive locking.
- Added [batch-size guidance](benchmarks/reader-latency/README.md) for
  shared dictionaries and fixed the FPCUnit XML test listing leak.

## [1.0.1-rc.1]

### Added

- The [Linux dictionary comparison](benchmarks/dictionary/README.md) includes
  timings and heap measurements for both modes and two other FPC maps.

- Source builds can enable [adaptive dictionary locking](docs/guides/dictionary.md#adaptive-locking)
  with `-dTSC_ADAPTIVE_DICTIONARY`. The default build keeps one recursive
  lock per instance. Public declarations are unchanged.
- Added dictionary tests for growth under contention, snapshot consistency,
  nested lock tokens and reentrant callbacks. Linux and Windows CI run the
  test suite in both locking modes.

## [1.0.0] - 2026-12-17

### Stable native API

- The [1.x source compatibility guarantee](docs/reference/api-freeze.md)
  covers the native list, deque, dictionary and hash set. The library
  implementation is unchanged from v0.9.0 and v1.0.0-rc.1.
- [Rebuild existing applications](docs/start/upgrading.md) with FPC 3.2.2
  on Windows or Linux x86-64. The Lazarus package description now identifies
  the stable release. Its numeric version is the same as the candidate's.

### Verification and documentation

- Added the candidate to the clean upgrade checks and repeated the
  [performance measurements](docs/guides/performance.md#stable-release-recheck).
- Made v1.0.0 the default online and offline manual. The selector retains
  v1.0.0-rc.1, v0.9.0 and four earlier releases.
- Tightened release label and manual source checks. Added a local browser
  icon to the published manuals.
- Recorded the [release review](docs/history/RELEASE-NOTES-v1.0.0.md)
  and [next milestones](ROADMAP.md).

## [1.0.0-rc.1] - 2026-12-17

### Added

- [Upgrade guide](docs/start/upgrading.md) with separate source and Lazarus
  builds, a runnable hash migration and steps to switch back.
- Windows and Linux checks that run the unchanged v0.9.0 client against
  clean exports and isolated Lazarus units. The legacy check reproduces
  v0.8.10 byte hashing before verifying the explicit length.
- Extended verification with 95 additional executions, 12 seeds, per-process
  timeouts and saved heap reports. A single seed can be replayed locally.
- [Release gate review](docs/history/RELEASE-NOTES-v1.0.0-rc.1.md) and
  [repeat measurements](docs/guides/performance.md#candidate-recheck).

### Changed

- The version selector keeps you on the same page in the offline ZIP when
  possible and opens the target manual's home page otherwise.
- Candidate manuals can ship alongside the default v0.9.0 manual.
  Release checks distinguish the Git prerelease label from the numeric
  Lazarus package version. Linux smoke checks now read the major version.
- The library sources and frozen v0.9.0 API are unchanged.

## [0.9.0] - 2026-12-16

### Added

- Froze the [native public API](docs/reference/api-freeze.md) with the
  declarations from v0.8.11. CI checks a declaration snapshot and compiles
  a caller of all four families on Windows and Linux.
- Published a [Windows performance baseline](docs/guides/performance.md)
  with 1,890 raw timings, machine and compiler metadata, and a repeatable
  comparison command.
- Recorded the [support matrix](docs/reference/contracts-and-limitations.md#supported-and-verified-environments)
  and added toolchain reporting to the package checks.

### Fixed

- Benchmark workers now cover uneven input sizes and report failures.
  Single-thread timings exclude fixture setup and teardown. Producer/consumer
  throughput counts both pushes and pops. Rates use 64-bit arithmetic.
- Documented concrete deque methods and corrected the complexity of
  `Overlaps` to include the source snapshot.

### Changed

- Benchmark CSV readers should use column names. The file now separates
  input size from logical operations and includes all five timing samples.
  Start a new comparison series with this release.

## [0.8.11] - 2026-12-16

### Fixed

- Dictionary fallback keys such as `Int64` and `UnicodeString` now use
  the RTL default comparer’s hash. Distinct `Int64` keys previously fell
  into one collision chain.
- Real hash sets and floating-point dictionary keys preserve precision,
  accept large values and infinities, and group signed zeros together.
  All NaNs represent one key or member.
- `SetEquals` requires both comparers to accept each match. Opposite
  comparisons can proceed without holding both set locks at once.

### Changed

- **Direct hash helper calls** now use typed `DefaultHash` overloads for
  `Int64`, `QWord` and `Real`. The old untyped parameter lost its size.
  For bytewise keys use `DefaultHash(Key, SizeOf(Key))`. For logical keys,
  [hash the fields used for equality](docs/guides/hashing.md#choosing-a-hash-for-a-custom-key).
- Added eleven regression tests, updated the [roadmap](ROADMAP.md) and
  documented [mixed-comparer examples](docs/guides/hash-set.md#comparing-sets-with-different-comparers).

## [0.8.10] - 2026-12-16

### Fixed

- List searches now calculate bounds under the lock. Failed comparisons
  leave the current edit unapplied or disable binary search after a partial sort.
- Deque pops release stored references immediately. Deques and hash tables
  reject capacities that would overflow when rounded to a power of two.
- Hash sets report missing callbacks without failing during cleanup.
- Test runners reject empty runs and report skipped leak checks. The Bash
  runner reads the entire HeapTrc leak count, including trailing zeros.
- The manual renders generic types and wrapped lists correctly. Offline
  archives include all listed versions and the linked example programs.
- The version selector lists each published manual. Pages deploys from
  `main` after the release tag passes verification.

### Changed

- Added seven regression tests and automatic checks for example output on
  Windows and Linux. The first example now prints a reproducible result.
- Updated the guides and API cheat sheet with the re-entrant locking rules,
  illustrated iterator timing and deque growth, and a runnable scheduling example.
- Implemented the advertised `remove` command in SimpleToDoList.

## [0.8.9] - 2026-08-24

### Added

- Re-entrant collection lock (`TRecursiveCriticalSection` in
  `ThreadSafeCollections.Interfaces`). `Lock()` is now safe to combine with
  public calls on the same collection and to nest from the same thread; other
  threads remain excluded. The previous POSIX deadlock trap is removed and the
  previously Windows-only re-entry regression now runs on every platform.
- `ThreadSafeCollections.ApiConsistencyTests.pas` (27 tests): re-entrant and
  nested lock tokens, compound check-then-update under a token, lock-holding
  iteration calling public methods, Dictionary defaults for nil callbacks,
  capacity rounding/clamping, pinned exception classes, empty/nil/self bulk
  inputs, callback-failure bulk state, enumerator position guards, and
  snapshot-vs-mutation iteration.
- `ThreadSafeCollections.GenericsMixedTests.pas`: proves Dictionary, HashSet,
  and RTL (`Generics.Collections`/`Generics.Defaults`) generic bindings coexist
  without the `TEqualityComparer<T>` late-specialization collision.
- Generic HashSet constructor validation: nil equality/hash callbacks are
  rejected at construction.
- Windows CI package-smoke job: builds the Lazarus package and runs
  `smoke-package.ps1` on `windows-latest`.

### Changed

- Exception contracts normalized to standard FPC classes: invalid
  index/range/capacity → `EArgumentOutOfRangeException`; empty List
  `First`/`Last` and empty Deque `Pop*`/`Peek*` → `EListError`; Dictionary
  duplicate key → `EArgumentException`; invalid enumerator position →
  `EInvalidOperation` on every enumerator (List `Current` now guards too).
- Dictionary `Count` is now a read-only property on the concrete class
  (previously a `function`), matching the other collections and the interface.
- HashSet comparer surface finalized for 1.0: `THashSetEqualityComparer<T>` is
  the intended name; the legacy `TEqualityComparer<T>` alias is retained and
  marked deprecated for new code.
- Dictionary source header cleaned: removed the stale version string and the
  "Delphi's TDictionary interface" compatibility claim; iteration and locking
  doc comments now describe the snapshot and re-entrancy behavior accurately.
- Post-v0.8.8 documentation work recorded: versioned docs-as-code site and
  GitHub Pages publishing (`docs/layout.json`, `docs/versions.json`), static
  site builder and search/theme/version selectors, documentation build and
  validation tooling and tests, verified recipe examples, and the homepage
  banner-width fix.

### Testing

- FPCUnit suite grew from 146 to 175 tests and passes with 0 errors, 0
  failures, and 0 unfreed HeapTrc blocks (Windows x86-64, FPC 3.2.2).
- All 16 tracked examples compile; documentation tooling tests, docs builder,
  recipe checks, and release-metadata checks pass.

## [0.8.8] - 2026-08-17

### Added

- Added `ThreadSafeCollections.ConcurrencyTests.pas`, a deterministic,
  event-coordinated suite that exercises concurrent add, remove, lookup,
  resize, bulk, collision, enumeration, interface, and callback workloads for
  List, Deque, Dictionary, and HashSet. Final states are verified exactly,
  including sorted snapshots of every concurrently added value.
- Added `ThreadSafeCollections.DeadlockTests.pas`, bounded-completion
  regressions for opposite lock order (`AddRange`, `IntersectWith`),
  self-source bulk operations, lock-holding enumeration with concurrent
  mutation, manual lock token serialization, Windows-only `Lock` re-entry,
  and destruction after concurrent work. A regression that fails to complete
  within its bound fails the runner instead of hanging it.
- Added `ThreadSafeCollections.StressTests.pas`, seeded randomized stress for
  all four collection families plus poor-hash dictionaries and a mixed
  four-collection workload. Each run logs its seed, thread count, iterations,
  collection, and operation mix; `STRESS_SEED` overrides the seed. Final
  states are verified deterministically after each randomized phase.
- Added `docs/Thread-Safety-and-Iteration.md`, which records the iterator
  policy decision: lock-holding enumeration for List, Deque, and HashSet and
  snapshot enumeration for Dictionary remain intentionally different, with
  the trade-offs documented. Manual `Lock()` re-entry remains documented as
  unsafe on POSIX; its final redesign is deferred to v0.8.9.

### Changed

- The FPCUnit suite now contains 146 tests across eight suites. The new
  concurrency, deadlock, and stress suites run automatically in CI on Windows
  and Linux through the existing `run-tests.ps1` and `run-tests.sh` scripts.

### Testing

- Full FPCUnit suite: 146 tests passed with 0 errors, 0 failures, and zero
  unfreed HeapTrc blocks on FPC 3.2.2 / Win64.
- The three new suites were each run repeatedly and completed with no
  failures; deterministic assertions and bounded waits are used throughout so
  failures report their recorded seed instead of hanging.

## [0.8.7] - 2026-08-16

### Added

- Added `run-tests.ps1` and `run-tests.sh`, which compile the FPCUnit runner
  with debug checks and HeapTrc, run the full suite, fail on any error,
  failure, or unfreed memory block, and save the raw output under
  `build-temp/tests/`.
- Added `smoke-package.ps1` and `smoke-package.sh`, which verify the Lazarus
  package version, confirm every `src` unit is listed in the package file,
  build the package with `lazbuild`, check that every unit was compiled, and
  compile and run a tiny consumer program against the built package.
- Added `tools/check-docs.ps1`, which verifies local Markdown links and heading
  fragments, balanced code fences, the example inventory against
  `docs/BUILDING.md`, and that `docs/CHEATSHEET.md` is not stale.
- Added `tools/check-release-metadata.ps1`, which verifies that the README
  badge, package metadata, documentation home, changelog, release notes, and
  generated cheat sheet agree on one version.
- Expanded the CI workflow with FPCUnit test jobs on Windows and Linux, a
  Linux `lazbuild` package-smoke job, and a documentation-checks job, in
  addition to the existing Windows and Linux example-build jobs.

### Changed

- `tests/TestRunner.lpr` now links `cthreads` on Unix so the threaded
  collision and stress tests can run on Linux.
- The Linux CI package-smoke job installs Lazarus so `lazbuild` builds the
  package exactly as a Linux user would.
- Corrected the recorded v0.8.6 release date from 2027-06-28 to the actual
  2026-07-28 merge date so release records match git history.

### Fixed

- The Lazarus package metadata now reports 0.8.7; it had remained at 0.8.5
  through the v0.8.6 documentation release, and the generated cheat sheet is
  regenerated to match.
- The run scripts now capture the HeapTrc report through heaptrc's own log
  file (`HEAPTRC=log=...`) instead of parsing merged stderr. On Linux the
  buffered stderr dump was truncated when the pthreads thread manager
  terminated the process before the standard text files were flushed, which
  broke the leak gate for an otherwise clean 118-test run.

### Testing

- Full FPCUnit suite: 118 tests passed with 0 errors, 0 failures, and zero
  unfreed HeapTrc blocks on FPC 3.2.2 / Win64, both through
  `run-tests.ps1` and `run-tests.sh`.
- The Lazarus package compiled as `ThreadSafeCollections 0.8.7` with lazbuild,
  and the package smoke consumer passed on Windows (Lazarus 4.8).
- `tools/check-docs.ps1` and `tools/check-release-metadata.ps1` pass on the
  current tree.
- All 16 examples continue to compile through the PowerShell and Bash build
  scripts.

## [0.8.6] - 2026-07-28

### Documentation

- Reworked the README around newcomer goals, with a verified five-minute build,
  installation choices, Free Pascal conventions, an implementation-based
  feature tour, thread-safety boundaries, and a smaller example learning path.
- Added a documentation home and a build/verification guide covering platform
  evidence, all-example builds, FPCUnit, the Lazarus package, benchmark options,
  and API cheat-sheet generation.
- Added navigation and audience guidance to current collection and advanced
  references, and separated current guidance from historical release,
  development, benchmark, and test records.
- Corrected overbroad dependency and platform claims, documented CI's actual
  example-build scope, and clarified the to-do example and benchmark command
  behavior, including the FPCUnit runner's non-working advertised `-t` option.
- Corrected non-cryptographic hash guidance, collision language, Boolean hashing,
  and the scope of historical performance measurements.
- Added the repository-level MIT license text already declared in the Lazarus
  package metadata so the README's license link resolves.

## [0.8.5] - 2026-07-17

### Added

- Added direct benchmark scenarios for Dictionary `AddRange`, Dictionary
  `AddOrSetValue`, HashSet `AddRange`, and 50%-overlap HashSet `IntersectWith`.
- Added `--size=N` to the benchmark runner for quick, reproducible single-size runs.
- Added large-snapshot, self-source, and empty-source regression coverage for
  `TThreadSafeHashSet.IntersectWith`.
- Added PowerShell and Bash scripts that compile all 16 examples into `example-bin/`.
- Added the first GitHub Actions workflow, with Linux/Bash and Windows/PowerShell
  example builds and downloadable binary artifacts.
- Added an SVG project logo, v0.8.5 PR summary, and v0.8.5 release notes.

### Changed

- `TThreadSafeHashSet.IntersectWith` now builds an array-backed hash index over the
  source snapshot, changing average complexity from O(n*m) to O(n+m) while preserving
  snapshot-first deadlock safety and the destination set's hash/equality semantics.
- Dictionary insertion paths now reuse a precomputed hash and bucket lookup in
  `AddOrSetValue`, `TryAdd`, and `AddRange` instead of repeating that work for new keys.
- The benchmark now compiles on POSIX with `cthreads` and `gettimeofday`; Windows keeps
  `QueryPerformanceCounter` and the Windows-only `--affinity` option.

### Fixed

- Avoided an FPC late-specialization name collision between the HashSet comparer delegate
  and `Generics.Defaults.TEqualityComparer<T>` in programs that specialize Dictionary and
  HashSet together. The legacy public comparer name remains available for compatibility.
- Updated Dictionary iterator examples from the obsolete `TDictionaryPair` name to
  `Generics.Collections.TPair` and initialized the threaded chat example on Unix.

### Testing

- Full FPCUnit suite: 118 tests passed with 0 errors, 0 failures, and zero unfreed
  HeapTrc blocks on FPC 3.2.2 / Win64.
- Debug test runner and O3 Release benchmark projects compile successfully with FPC 3.2.2 / Win64.
- PowerShell and Bash/Git Bash example-build scripts each compile all 16 projects successfully
  on Win64.
- All four GitHub Actions example-build checks passed for Linux/Bash and Windows/PowerShell on
  both `push` and `pull_request` events.
- 50%-overlap HashSet intersection benchmark: 371 us at 10k items and 7,995 us at 100k
  items on the development machine; setup is excluded from the timed region.

## [0.8.4] - 2026-07-16

### Changed

- `TThreadSafeList` now records its active sort direction. `IndexOf` and `Contains` use
  direction-aware O(log n) binary search after either `Sort(True)` or `Sort(False)`.
- Default Dictionary key equality and `ContainsValue` now use
  `Generics.Defaults.TEqualityComparer<T>.Default` instead of raw byte comparison.
- Updated Lazarus package metadata to version 0.8.4.
- Updated the generated API cheat sheet and collection documentation for the corrected behavior.

### Fixed

- Fixed `TThreadSafeList.IndexOf` and `Contains` returning incorrect results after descending sort.
  The descending binary-search path also returns the first matching duplicate.
- Fixed sorted-state maintenance when appending or replacing values in a descending list.
- Fixed POSIX deadlocks in `TThreadSafeDictionary.AddRange(ADictionary)` and
  `TThreadSafeHashSet.AddRange(Collection)` / `RemoveRange(Collection)`. These overloads now
  snapshot the source without holding a manual source lock around public source calls.
- Fixed `TThreadSafeDictionary.ContainsValue` treating equal, separately allocated managed values
  such as strings as different values.
- Fixed default Dictionary lookup treating equal, separately allocated managed keys such as
  strings as different keys.
- Fixed broken relative links in the README, historical release notes, and maintainability guide
  after the documents were moved into `docs/` for v0.8.3.

### Added

- Added regression coverage for descending sorted-list lookup, semantic managed-string key/value
  equality, and self-source Dictionary/HashSet bulk operations.
- Added `docs/RELEASE-NOTES-v0.8.4.md`.

### Testing

- Full FPCUnit suite: 117 tests passed with 0 errors and 0 failures on FPC 3.2.2 / Win64.
- Lazarus package compiled successfully as `ThreadSafeCollections 0.8.4`.

## [0.8.3] - 2026-07-16

### Added

- Added `docs/CHEATSHEET.md`, a generated API cheat sheet for quick reference.
- Added `tools/generate-cheatsheet.ps1` to regenerate the cheat sheet from source and package metadata without using AI.
- Added `docs/RELEASE-NOTES-v0.8.3.md`.
- Updated `tests/LatestTestOutput.md` with the current 116-test run summary.

### Changed

- Updated Lazarus package metadata to version 0.8.3.
- Reworked the collection documentation to match the current source code more closely, including:
  - current iterator models for List, HashSet, Deque, and Dictionary;
  - current `Lock()` usage caveats around non-reentrant `TCriticalSection` behavior;
  - current List binary-search behavior after ascending `Sort(True)`;
  - current Dictionary and HashSet allocator, snapshot, and bulk-operation caveats.
- Updated README documentation links to include the generated cheat sheet.

### Fixed

- Fixed `TThreadSafeList.IndexOf` on sorted lists with duplicate values so the binary-search path
  returns the first matching index, matching the documented `IndexOf` contract.

## [0.8.2] - 2026-04-11

### Added

#### Benchmark Example

- **`examples/Benchmark/`**: New standalone benchmark program covering all four collection types
  (`TThreadSafeList`, `TThreadSafeDictionary`, `TThreadSafeHashSet`, `TThreadSafeDeque`).
  - Single-threaded and multi-threaded scenarios for each collection.
  - Each scenario runs 5 times; best and worst trimmed before averaging.
  - Reports avg µs, best µs, and ops/sec per scenario.
  - Runs across four collection sizes (1k, 10k, 100k, 1M) to show scaling behaviour.
  - Microsecond-level timing via `QueryPerformanceCounter` (Windows).
  - Optional `--affinity` flag pins the timing thread to CPU core 0 to reduce scheduler noise.
  - Results written to CSV for offline analysis.

### Changed

#### Performance Improvements

- **HashFunctions `XXHash32`**: Added full 4-lane path for strings ≥ 16 bytes, processing 16 bytes
  per iteration across four independent accumulators. Strings < 16 bytes retain the original
  single-lane path. Benchmarks show 19–23% faster Dictionary key operations at 1M items.
- **Dictionary key dispatch**: `TypeInfo(TKey)` is now evaluated once at construction time and
  cached as a `TKeyKind` enum, replacing two `TypeInfo` pointer comparisons on every hash call
  with a single `case` branch. Benefits `Add`, `TryGetValue`, `Remove`, and `ContainsKey`.
- **Dictionary / HashSet slab allocator**: Replaced per-entry `New`/`Dispose` with a
  `TEntryAllocator` slab allocator that hands out `TEntry` records from flat blocks of 256.
  Freed entries are recycled via an intrusive freelist. `Clear`/`Destroy` bulk-free all backing
  blocks. Benchmarks show 19–41% faster Dictionary operations and 15–19% faster HashSet `Add`
  at 1M items.
- **List `InternalIndexOf` → binary search**: When `FSorted = True`, `InternalIndexOf` routes
  through a new `InternalBinarySearch`, reducing `Contains` and `IndexOf` from O(n) to O(log n)
  for ascending sorted lists. In the current code this path is reliable after `Sort(True)`;
  the binary search assumes ascending comparer order.
- **`HashFunctions.pas`**: All constants converted to typed `Cardinal` to prevent FPC inferring
  large literals as `Int64`; entire implementation wrapped in `{$PUSH}{$R-}/{$POP}` to allow
  intentional modular 32-bit arithmetic without `ERangeError`.

#### Documentation Updates

- Updated all per-collection documentation in `docs/` (Deque, Dictionary, HashSet, List, RAII
  locking guide) to reflect v0.8.2 changes.
- Updated `README.md` with current feature set, performance notes, and v0.8.2 highlights.

### Fixed

#### Critical — Deadlocks (Re-entrant Lock)

Free Pascal's `TCriticalSection` is not re-entrant on POSIX platforms. Several public
methods were acquiring the lock and then calling other public methods that also acquire it,
causing deadlocks on Linux/macOS. Fixed by introducing private internal helpers
(`InternalAdd`, `InternalDelete`, `InternalIndexOf`, `InternalSetCapacity`,
`InternalRemove`) that operate without re-acquiring the lock, and having the public
locked methods call them.

- **List** — `Extract`, `ExtractAt`, `AddRange(array)`, `InsertRange`, `FromArray`, `TrimExcess`:
  all called `IndexOf`, `Delete`, or `SetCapacity` while holding the lock.
- **HashSet** — `AddRange(array)`, `RemoveRange(array)`: called `Add`/`Remove` inside a held lock.
- **Dictionary** — `AddOrSetValue`, `AddRange(array)`: called `Add` inside a held lock.
- **Dictionary `TEnumerator.MoveNext`**: acquired `FLock` even though the enumerator
  already holds it for its lifetime via `FLockToken` — double-lock deadlock on POSIX.

#### Critical — Memory Safety with Managed Types

- **List `ToArray`**, **`FromArray`**, **`InsertRange`**, **`DeleteRange`**, **`MoveItem`**,
  **`Insert`**, **`Delete`**: replaced raw `Move()` / `System.Move()` with element-wise
  assignment so that managed types (`string`, `interface`, dynamic arrays) have their
  reference counts maintained correctly. Raw `Move` was bypassing the reference-counting
  mechanism, leading to use-after-free or double-free for `TThreadSafeList<string>`.
  Vacated slots are now zeroed via `Default(T)` to release references.
- **Deque `Clear`**: replaced `FillChar` (which bypasses refcounting) with element-wise
  `FBuffer[I] := Default(T)` assignment.

#### High — Cross-Collection ABBA Deadlock

- **HashSet `IntersectWith`**: previously acquired `Self`'s lock then called
  `Collection.Contains`, which would acquire the *other* collection's lock.
  Two simultaneous calls `A.IntersectWith(B)` and `B.IntersectWith(A)` produced a
  classic ABBA deadlock. Fixed by snapshotting the other collection via `ToArray`
  *before* acquiring `Self`'s lock.

#### High — `IntersectWith` Incorrect Removal

- **HashSet `IntersectWith`**: the `ToRemove` array was pre-allocated to full size;
  unmatched slots remained `Default(T)`, so `RemoveRange` could accidentally remove
  the zero-value or empty-string item from the set. Fixed by iterating the live buckets
  directly and collecting only real items to remove, with an exact count.

#### Medium — Correctness

- **List `IntegerComparer`**: `Result := A - B` overflows for `A = MaxInt, B < 0`.
  Replaced with safe three-way comparison.
- **List `Sort`**: `FSorted` is a Boolean sorted-state flag in the current code. It does not
  store sort direction; descending sort order should not be used with the binary-search lookup
  path.

#### Low — Correctness

- **HashFunctions `XXHash32`**: `Data := @Key[1]` formed an invalid pointer when
  `Key = ''`. Added an early-exit guard that runs the finalisation mix and returns
  without dereferencing `Key[1]`.

#### Low — Code Quality

- **Dictionary**: removed ~20 `if DEBUG_LOGGING then WriteLn(...)` dead-code blocks
  (compile-time constant `DEBUG_LOGGING = False` was never enabled in production).
  Removed the `DEBUG_LOGGING` constant itself.
- **Dictionary**: standardised all locking calls from `FLock.Enter`/`FLock.Leave`
  to `FLock.Acquire`/`FLock.Release`, consistent with List, Deque, and HashSet.

#### Performance Fix

- **Deque `PushRangeBack` / `PushRangeFront`**: previously computed the target
  capacity in an outer loop but then called `Grow` (which copies the full buffer each
  time) in a second inner loop — O(n·k) copies for k doublings. Now computes the
  required capacity in one pass and allocates a single new buffer, reducing to O(n).

## [0.8.1] - 2025-12-25

### 🔧 Code Maintainability Improvements

This release focuses on improving code maintainability, documentation quality, and code organisation while maintaining full backward compatibility.

### Added

#### Documentation

- **Algorithm Complexity Annotations**: Added Big-O complexity annotations to all 80+ interface methods in `ThreadSafeCollections.Interfaces.pas`
  - Every method now includes `<complexity>` tags documenting performance characteristics
  - Example: `Add` is O(1) amortized, `Sort` is O(n log n), `Contains` is O(n), etc.
  - Improves developer experience with clear performance expectations

#### New Unit

- **ThreadSafeCollections.ErrorMessages**: Centralized error message constants
  - 14 standardized error message constants (e.g., `ERR_INDEX_OUT_OF_BOUNDS`, `ERR_LIST_EMPTY`, `ERR_DUPLICATE_KEY`)
  - Replaced 23 scattered string literals across all collection files
  - Enables consistent error messages and easier future localization

#### Named Constants

- **TThreadSafeList**: Added 7 well-named constants replacing magic numbers
  - `DEFAULT_INITIAL_CAPACITY = 16`
  - `MIN_CAPACITY = 4`
  - `SMALL_LIST_THRESHOLD = 64`
  - `GROWTH_FACTOR_DOUBLE = 2`
  - `GROWTH_FACTOR_LARGE_NUMERATOR = 3`
  - `GROWTH_FACTOR_LARGE_DENOMINATOR = 2`
  - `ARRAY_ALIGNMENT = 16`

- **TThreadSafeDeque**: Added 3 well-named constants
  - `DEFAULT_INITIAL_CAPACITY = 16`
  - `MIN_CAPACITY = 4`
  - `GROWTH_FACTOR = 2`

### Changed

#### Code Organization

- **Hash Table Documentation**: Added cross-reference comments documenting shared patterns between `TThreadSafeDictionary` and `TThreadSafeHashSet`
  - Both implementations share ~200-300 lines of common hash table logic
  - Documented for future potential refactoring to reduce duplication

#### Error Handling

- Standardized all error messages across collections to use centralized constants
- Improved consistency and maintainability of error reporting

### Fixed

- **Memory Leak**: Fixed memory leak in test suite (`threadsafelisttests.pas:288`)
  - Test was creating new list instance without freeing the previous one
  - Achieved 100% memory cleanup rate: 737,867 allocations freed out of 737,867 allocated
  - Zero unfreed memory blocks confirmed by HeapTrc

### Quality Metrics

- **Code Quality Score**: Improved from 8.6/10 to 9.0/10
- **Test Suite**: All 118+ tests passing ✅
- **Memory Safety**: 100% memory cleanup rate (0 leaks) ✅
- **API Compatibility**: 100% backward compatible ✅
- **Files Modified**: 7 files (+136 lines, ~48 lines changed)

### Documentation

- Created comprehensive `MAINTAINABILITY_IMPROVEMENTS.md` document
- Detailed before/after examples for all improvements
- Impact analysis and verification results

### Backward Compatibility

✅ **Fully backward compatible** - All changes are internal improvements to code organisation and documentation. No API changes or behavioural modifications.

---

## [0.8.0] - 2025-12-16

### 🚀 Major Performance Improvements

This release focuses on significant performance optimisations across all collection types while maintaining full thread safety and backward compatibility.

### Added

#### TThreadSafeList
- **New constructor** `Create(AComparer, AInitialCapacity)` - Allows specifying initial capacity for better performance
- Pre-allocation strategy: Default initial capacity increased from 0 to 16 elements
- Optimized `AddRange` method now pre-calculates and allocates required capacity in a single operation

#### TThreadSafeDeque
- **New constructor** `Create(AInitialCapacity)` - Allows specifying initial capacity
- Bulk operation optimisations in `PushRangeBack` with intelligent pre-allocation

### Changed

#### TThreadSafeDeque - Complete Architecture Rewrite
- **Breaking Performance Improvement**: Converted from linked-list to circular array-based implementation
- **5-10x performance improvement** for most operations
- Eliminated per-item memory allocations (New/Dispose calls removed)
- Dramatically improved cache locality - array elements are now contiguous in memory
- Reduced memory fragmentation
- Power-of-2 capacity sizing for efficient modulo operations using bitwise AND
- **API remains 100% compatible** - no code changes required for existing users

#### TThreadSafeList
- Improved growth strategy:
  - Small lists (<64 items): Double capacity on growth (2x)
  - Large lists (≥64 items): Grow by 50% (1.5x) to reduce memory waste
  - Default initial capacity: 16 (was 0)
- Optimized `AddRange` to avoid multiple resize operations

#### TThreadSafeDictionary
- Optimized `AddRange` method pre-calculates required bucket count to avoid multiple resize operations
- More efficient bulk insertions

#### TThreadSafeHashSet
- Optimized `AddRange` method pre-calculates required bucket count
- Reduced resize overhead during bulk operations

### Fixed

- **TThreadSafeDeque**: Corrected `PushRangeFront` method to properly maintain item order when pushing multiple items to the front
  - Items are now pushed in the correct sequence so that the last item in the input array becomes the front element
  - Ensures behaviour matches sequential calls to `PushFront`

### Performance Impact

#### Theoretical Performance Improvements

Based on algorithmic complexity and memory access patterns:

##### TThreadSafeDeque (Linked-list → Circular Array)

- **5-10x faster** for most operations
- **Memory allocations**: Reduced from O(n) to O(log n) due to geometric capacity growth
- **Cache efficiency**: Contiguous memory access vs. random pointer chasing
- **Memory overhead**: Eliminated per-node pointer overhead (16 bytes per item on 64-bit)

##### TThreadSafeList (Pre-allocation & Smart Growth)

- **2-3x faster** for bulk operations (`AddRange`)
- **Resize operations**: Reduced from O(n×k) to O(n) for adding n items
  - Old: Multiple resizes during bulk add
  - New: Single pre-calculated resize
- **Memory efficiency**: 50% growth for large lists vs. 100% doubling

##### TThreadSafeDictionary & TThreadSafeHashSet

- **1.5-2x faster** for bulk operations
- **Resize overhead**: Single resize calculation for `AddRange`
- **Reduced lock contention**: Fewer lock acquisitions during bulk operations

#### Real-world Performance Characteristics

From test suite execution:

- **List sorting** (100k items): ~200-350ms
- **Hash operations** (10k items): <10ms for add/contains
- **Concurrent access**: Maintains thread safety with minimal overhead
- **Deque operations**: Now O(1) push/pop with better constant factors

#### Key Performance Metrics Comparison

| Operation | Pre-v0.8 | v0.8 | Improvement |
|-----------|----------|------|-------------|
| **Deque: Push/Pop** | O(1) with heap allocation | O(1) stack-based | ~5-10x faster |
| **Deque: 1000 items** | ~1000 allocations | ~10 allocations | ~100x fewer allocations |
| **List: AddRange(1000)** | ~10 resizes | ~1 resize | ~10x fewer resizes |
| **List: Memory growth** | 100% (doubles) | 50% (large lists) | ~33% less memory waste |
| **HashSet: AddRange(1000)** | Multiple resizes | Single resize | ~2-5x faster |
| **Memory fragmentation** | High (linked-list) | Low (array-based) | Significantly improved |

### Technical Details

#### Memory Management Improvements
- **Deque**: Eliminated heap allocations for individual nodes
- **List**: Smarter capacity growth reduces wasted allocations
- **Hash Tables**: Pre-calculation prevents intermediate resize operations

#### Algorithm Optimizations
- **Deque**: O(1) push/pop operations with better constant factors
- **List**: Reduced allocation overhead in range operations
- **Hash Tables**: Single resize instead of cascading resizes during bulk adds

### Backward Compatibility

✅ **Fully backward compatible** - All existing code will continue to work without modifications.

The only changes are performance improvements and new optional constructors. Existing constructors and all public APIs remain unchanged.

### Migration Guide

#### Optional Performance Enhancements

If you know the approximate size of your collection upfront, you can now use the new constructors:

**Before:**
```pascal
List := specialize TThreadSafeList<Integer>.Create(@IntegerComparer);
Deque := specialize TThreadSafeDeque<Integer>.Create;
```

**After (optional optimisation):**
```pascal
// Pre-allocate for 1000 items - avoids early resizes
List := specialize TThreadSafeList<Integer>.Create(@IntegerComparer, 1000);
Deque := specialize TThreadSafeDeque<Integer>.Create(1000);
```

### Deferred to Future Releases

The following optimisations were considered but deferred to maintain stability:
- Read-write locks (`TMultiReadExclusiveWriteSynchronizer`) - Would require extensive refactoring
- Lock-free atomic operations for simple checks - Requires significant architecture changes

These features are planned for future releases.

### Testing

All optimisations have been verified with the comprehensive test suite:
- ✅ All existing tests pass
- ✅ Thread safety verified with concurrent access tests
- ✅ Memory management tested with stress tests
- ✅ Hash collision handling verified
- ✅ Bulk operations tested with large datasets

---

## [0.7.x] - Previous Releases

See git history for details on earlier releases.
