# Test results

## v1.0.0 · Stable release

The [upgrade checks](../tools/check_upgrade.py) passed on Windows 11
x86-64 with FPC 3.2.2 and Lazarus 4.8 on 17 December 2026.

| Fixture | Successful builds |
|---|---|
| Byte-buffer hash | Legacy v0.8.10 call and migrated call with an explicit length |
| Unchanged v0.9.0 application | v0.9.0 source, v1.0.0-rc.1 source, stable source and isolated package units |

See the [tagged CI jobs](https://github.com/ikelaiah/threadsafecollections-fp/actions/workflows/ci.yml?query=branch%3Av1.0.0)
for platform reports and the [verification guide](../docs/start/upgrading.md#reproduce-the-checks)
to replay the same checks.

## v1.0.0-rc.1 · Release candidate

**17 December 2026** · Windows 11 x86-64 · FPC 3.2.2 · Lazarus 4.8

```text
PASS  193 tests | 0 errors | 0 failures | 0 unfreed blocks
PASS  11 concurrency + 12 deadlock + 72 seeded executions
PASS  14 extended processes | 0 unfreed blocks in each
PASS  5 upgrade checks and the Lazarus package smoke consumer
```

The 95 additional executions repeat selected tests. See the
[upgrade guide](../docs/start/upgrading.md) for commands and seed replay.
The [CI jobs](https://github.com/ikelaiah/threadsafecollections-fp/actions/workflows/ci.yml)
publish separate logs for Windows and Linux.

## v0.8.11 · Hashing and set equality

**11 focused tests passed** · 16 December 2026 · Win64 · Free Pascal 3.2.2

```text
PASS  11 tests | 0 errors | 0 failures | 0 unfreed blocks
```

| Suite | New tests | Coverage |
|---|---:|---|
| [Dictionary](ThreadSafeDictionaryTests.pas) | 5 | Every byte of an Int64, high-bit distribution, Unicode buffers, byte counts and floating-point keys |
| [Hash set](ThreadSafeHashSetTests.pas) | 5 | Mixed comparers, distribution, precision, signed zero, large values, infinities and NaN |
| [Deadlock](ThreadSafeCollections.DeadlockTests.pas) | 1 | Comparisons in both directions while each set changes |

The full suite contains 193 tests. The [release CI jobs](https://github.com/ikelaiah/threadsafecollections-fp/actions/workflows/ci.yml?query=branch%3Av0.8.11)
include Windows and Linux results, with test logs and HeapTrc reports.

## v0.8.10 · Full local run

**182 passed across 10 suites** · 16 December 2026 · Win64 · Free Pascal 3.2.2

```text
PASS  182 tests | 0 errors | 0 failures | 0 unfreed blocks
```

HeapTrc recorded 5,641,834 allocations and the same number of frees.
The debug build enabled range and overflow checks. The compiler reported
zero warnings. These results describe this checkout on one machine.

## What passed

| Suite | Passed | What it exercises |
|---|---:|---|
| [List](threadsafelisttests.pas) | 47 | Sorting, first matches, bounds, ranges and managed elements |
| [Student records](ThreadSafeListStudentTests.pas) | 2 | List operations with a custom record |
| [Dictionary](ThreadSafeDictionaryTests.pas) | 38 | Key equality, bucket growth, updates and snapshots |
| [Hash set](ThreadSafeHashSetTests.pas) | 21 | Uniqueness, set algebra and 100,000 deliberately colliding keys |
| [Deque](ThreadSafeDequeTests.pas) | 11 | Both ends, bulk insertion and concurrent workers |
| [Concurrency](ThreadSafeCollections.ConcurrencyTests.pas) | 11 | Coordination between readers and writers |
| [Deadlock](ThreadSafeCollections.DeadlockTests.pas) | 11 | Lock order, nested calls and bounded completion |
| [Randomized stress](ThreadSafeCollections.StressTests.pas) | 6 | Mixed workloads with seeds 20260817 through 20260822 |
| [API consistency](ThreadSafeCollections.ApiConsistencyTests.pas) | 34 | Lock tokens, exceptions, capacity limits and reference lifetimes |
| [Mixed generics](ThreadSafeCollections.GenericsMixedTests.pas) | 1 | Library types alongside RTL generics |

## Reproduce the run

From the repository root, run `./run-tests.ps1` in PowerShell or
`bash ./run-tests.sh` in Bash. The collision test can take several minutes.

| If you need… | Open |
|---|---|
| Individual results and stress seeds | `build-temp/tests/bin/test-output.txt` |
| Allocation totals and leak traces | `build-temp/tests/bin/heaptrc.log` |
| Build flags and single-suite commands | [Building and verification](../docs/project/building.md#running-the-tests) |

The 175-test baseline passed on the same machine. The seven added cases
check failed comparisons during edits and sorting, extreme search bounds,
missing hash-set callbacks, capacity overflow, wrapped deque growth and
release of popped interface values.

---

## Historical snapshot · 17 August 2026

[Documentation home](../docs/index.md) ·
[Current test instructions](../docs/project/building.md#running-the-tests)

> **Historical test snapshot.** These results describe one FPC 3.2.2 Win64 run
> on 17 August 2026. Run the current checkout to establish its present status.

### Recorded environment

Environment:

- Free Pascal Compiler 3.2.2 for x86_64
- Target OS: Win64 for x64

Build command (from `run-tests.ps1`):

```powershell
fpc -B -MObjFPC -Sh -gl -gh -Cr -Co -Fusrc -Futests -FUbuild-temp\tests\units -FEbuild-temp\tests\bin tests\TestRunner.lpr
```

Test command:

```powershell
.\build-temp\tests\bin\TestRunner.exe --all --format=plain
```

Summary:

```text
Number of run tests: 146
Number of errors:    0
Number of failures:  0
```

HeapTrc summary (from `build-temp/tests/bin/heaptrc.log`):

```text
5597246 memory blocks allocated : 787123238/818082736
5597246 memory blocks freed     : 787123238/818082736
0 unfreed memory blocks : 0
```

Suite summary:

| Suite | Tests | Errors | Failures |
|---|---:|---:|---:|
| `TThreadSafeListTest` | 47 | 0 | 0 |
| `TThreadSafeListStudentTest` | 2 | 0 | 0 |
| `TThreadSafeDictionaryTest` | 38 | 0 | 0 |
| `TThreadSafeHashSetTest` | 20 | 0 | 0 |
| `TThreadSafeDequeTests` | 11 | 0 | 0 |
| `TThreadSafeConcurrencyTests` | 11 | 0 | 0 |
| `TThreadSafeDeadlockTests` | 11 | 0 | 0 |
| `TThreadSafeRandomizedStressTests` | 6 | 0 | 0 |

Notes:

- `TThreadSafeListTest.Test47_DescendingSearch` covers direction-aware binary search, first-match
  duplicate behavior, and sorted-state maintenance after descending sort.
- Dictionary coverage verifies semantic key/value equality for separately allocated strings and
  self-source `AddRange` behavior.
- HashSet coverage verifies self-source `AddRange` and `RemoveRange` behavior.
- `TThreadSafeHashSetTest.Test20_IntersectWithLargeSnapshot` covers a 10,000-item,
  half-overlapping intersection plus legacy comparer, self-intersection, and empty-source behavior.
- The full suite includes long-running lock and collision stress tests, including the
  100,000-item aggressive-collision thread pool test.
- The v0.8.8 concurrency hardening suites are included: deterministic
  event-coordinated concurrency tests, bounded-completion deadlock
  regressions, and seeded randomized stress tests (seed, threads, iterations,
  collection, and mix are logged; `STRESS_SEED` overrides the seed). See
  [the iteration guide](../docs/guides/thread-safety-and-iteration.md) for the contracts they enforce.
- The same suite runs automatically on Windows and Linux CI through
  `run-tests.ps1` and `run-tests.sh`, which also fail the job if HeapTrc
  reports any unfreed memory block.
