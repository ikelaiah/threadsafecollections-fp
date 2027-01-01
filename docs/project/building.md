# Building and verification

[Documentation home](../index.md) · [Project README](../../README.md) ·
[API cheat sheet](../start/cheat-sheet.md)

**Audience:** developers building the project for the first time, contributors,
and maintainers reproducing example, test, benchmark, package, or generated-doc
workflows.

Run every command from the repository root unless a section says otherwise.
Build outputs below stay in `example-bin/`, `build-temp/`, or the Lazarus
package's configured `lib/` directory.

## Prerequisites and verified environments

Required for direct compiler builds:

- Free Pascal Compiler (`fpc`) on `PATH`
- The standard FPC units used by the source, including `SyncObjs` from
  `fcl-base` and `Generics.Collections` from `rtl-generics`

Optional tools:

- Lazarus and `lazbuild` for the package build
- Windows PowerShell 5.1 or PowerShell 7 (`pwsh`) for the PowerShell build and
  cheat-sheet generator
- Bash for `build-examples.sh`

The current documentation revision was verified with FPC 3.2.2 and Lazarus 4.8
on Win64, including the full FPCUnit suite, the Lazarus package build, and
the package smoke consumer. Current CI runs these jobs:

| Job | Platform | Command |
|---|---|---|
| Examples | Linux | `./build-examples.sh Release` with the distribution `fpc` package |
| Examples | Windows | `.\build-examples.ps1 -Configuration Release` with the FPC bundled in Lazarus 4.0.0 |
| Tests | Linux | `./run-tests.sh` with the distribution `fpc` package |
| Tests | Windows | `.\run-tests.ps1` with the FPC bundled in Lazarus 4.0.0 |
| Package smoke | Linux | `./smoke-package.sh 1.11.0` with Lazarus and `lazbuild` from `apt` |
| Package smoke | Windows | `./smoke-package.ps1 -ExpectedVersion 1.11.0` using Lazarus 4.0.0 |
| Documentation checks | Linux | `pwsh -File ./tools/check-docs.ps1` and `pwsh -File ./tools/check-release-metadata.ps1 -ExpectedVersion 1.11.0` |

On `windows-latest`, CI installs Lazarus 4.0.0. The examples and tests use
its bundled FPC. The package job runs `lazbuild` and the smoke consumer.
Both example jobs check the API snapshot, compile and execute its consumer,
and verify benchmark counts. Full timings run locally. See the
[support matrix](../reference/contracts-and-limitations.md#supported-and-verified-environments).

## Checking source compatibility

With Python 3.10 or later and FPC on PATH, run these from the repository root.

```text
python tools/check_api.py
python tools/test_api.py
python tools/check_baseline.py
```

The [API freeze](../reference/api-freeze.md) explains the review process.

`Generics.Collections` is not a newly introduced external package requirement.
The current implementation imports it in
`ThreadSafeCollections.Interfaces.pas` and
`ThreadSafeCollections.Dictionary.pas` for `TPair`; it ships with the tested
FPC distribution. Separately, `package/lazarus/ThreadSafeCollections.lpk`
declares Lazarus's `FCL` package as a requirement.

Check the tools available in your shell:

```powershell
fpc -iV
Get-Command fpc
```

```bash
fpc -iV
command -v fpc
```

## First build

The shortest verified path compiles one existing example without modifying
project files.

On Windows PowerShell:

```powershell
New-Item -ItemType Directory -Force build-temp\first-run\units, build-temp\first-run\bin | Out-Null
fpc -B -Fusrc -FUbuild-temp\first-run\units -FEbuild-temp\first-run\bin examples\SimpleNumberList\SimpleNumberList.lpr
.\build-temp\first-run\bin\SimpleNumberList.exe
```

On Linux with Bash:

```bash
mkdir -p build-temp/first-run/units build-temp/first-run/bin
fpc -B -Fusrc -FUbuild-temp/first-run/units -FEbuild-temp/first-run/bin examples/SimpleNumberList/SimpleNumberList.lpr
./build-temp/first-run/bin/SimpleNumberList
```

The example sorts five integers in both directions, reports the first index
of the value 10 and exits. [Compare the output](../start/quick-start.md#five-minute-first-run).

## Building all examples

On Windows PowerShell:

```powershell
.\build-examples.ps1 -Configuration Release
```

On Linux, macOS, or Git Bash:

```bash
./build-examples.sh Release
```

The scripts accept exactly two configurations:

- `Release` (the default): `-O3 -XX`
- `Debug`: `-O1 -gl -gh -Cr -Co`

Both use `-B -MObjFPC -Sh`. Programs are written to `example-bin/`; compiled
units are separated under `example-bin/units/<program>/`.

The scripts discover and compile these 16 tracked programs:

| Program | Focus |
|---|---|
| `Benchmark` | Single-thread and multi-thread collection measurements |
| `ChatMessageQueue` | Multi-threaded message queue; runs until Ctrl+C |
| `DequeWithCustomType` | Record values in a deque |
| `DictionaryIterator` | Snapshot iteration over basic key/value pairs |
| `DictionaryIteratorRecord` | Snapshot iteration with record values |
| `DictionaryWithCustomType` | Custom record-key hash and equality functions |
| `HashSetClientDemo` | Custom values, bulk operations, sets, and iteration |
| `HashSetIterate` | Locked iteration over integers |
| `HashSetIterateRecord` | Locked iteration over records |
| `InterfaceTest` | Interface-backed list and deque |
| `IterateList` | Locked list iteration |
| `SimpleDeque` | Front and back queue operations |
| `SimpleHashSet` | Specialized integer and string sets |
| `SimpleNumberList` | Snapshots, sorting and duplicate searches |
| `SimpleShoppingCart` | Records and a custom comparer |
| `SimpleToDoList` | Interactive add, list, and sort commands |

In `SimpleToDoList`, try `add ship`, `add build`, `sort`, `list`, then
`remove 2`. The remaining task is `build`. Enter `quit` to finish.

### Check the beginner examples

```console
python tools/check_docs.py
python tools/test_docs_examples.py
```

The first command compares each recipe with its source and expected output.
The second compiles and runs the recipes and `SimpleNumberList` and checks
what they print. CI runs the programs on Windows and Linux.

## Building the Lazarus package

Open `package/lazarus/ThreadSafeCollections.lpk` in Lazarus and choose
**Compile**. For a command-line package build:

```text
lazbuild --build-all package/lazarus/ThreadSafeCollections.lpk
```

The package points Lazarus at `src`, writes compiled units below
`package/lazarus/lib/<target-cpu>-<target-os>/`, and declares the standard FCL
package as a requirement. Lazarus stores the numeric version `1.11.0`. The package
description identifies this build as `v1.11.0`. Use the Git tag to pin it.

### Package smoke build

The smoke scripts verify everything CI needs from the package in one command:
the version, that every unit in `src/` is listed in the package file, that
`lazbuild --build-all` succeeds, that every listed unit was compiled, and that
a tiny consumer program compiles against the built package and runs.

```powershell
.\smoke-package.ps1 -ExpectedVersion 1.11.0
```

```bash
./smoke-package.sh 1.11.0
```

The consumer program is `tools/package-smoke-consumer.lpr`; its artifacts stay
under `build-temp/package-smoke/`. Both scripts fail with a non-zero exit code
on any verification problem, so they can be used as CI gates.

## Release checks

After the full suite, run `python tools/run_stress.py`. Both test jobs
archive the individual reports and heap logs. Both package jobs also run
`python tools/check_upgrade.py` using the repository tags and committed
`HEAD`. See [the upgrade guide](../start/upgrading.md) for prerequisites,
expected results and replay instructions.

## Running the tests

The test runner is an FPCUnit console application. The `run-tests.*` scripts
compile it with debug checks and HeapTrc, run the full suite, and fail the
command if any test errors, any test fails, or HeapTrc reports unfreed memory
blocks.

On Windows PowerShell:

```powershell
.\run-tests.ps1
```

On Linux, macOS, or Git Bash:

```bash
./run-tests.sh
```

CI runs both scripts in default and [adaptive dictionary](../guides/dictionary.md#adaptive-locking)
configurations on their respective platforms. The test scripts translate
`TSC_ADAPTIVE_DICTIONARY=1` into a compiler define. For an adaptive run in Bash,
use `TSC_ADAPTIVE_DICTIONARY=1 bash ./run-tests.sh`. In PowerShell use a scoped
environment setting.

```powershell
$PreviousMode = $env:TSC_ADAPTIVE_DICTIONARY
try {
    $env:TSC_ADAPTIVE_DICTIONARY = '1'
    .\run-tests.ps1
} finally {
    $env:TSC_ADAPTIVE_DICTIONARY = $PreviousMode
}
```

Run `python tools/run_stress.py` immediately after each build. It exercises the
most recently built runner. Run the two modes sequentially in a single checkout
because they share output paths.

Both save the raw test output to `build-temp/tests/bin/test-output.txt` and the
HeapTrc report to `build-temp/tests/bin/heaptrc.log` through the `HEAPTRC`
environment variable. Using heaptrc's own log file avoids a Linux-specific
truncation that occurs when the pthreads thread manager terminates the process
before the buffered stderr text file is flushed. To run the suite without
failing on HeapTrc results, pass `-SkipLeakCheck` (PowerShell) or
`--skip-leak-check` (Bash); this is not recommended for CI.

Manual compiler and runner commands keep the executable and newly compiled
units in `build-temp/tests/`:

```powershell
New-Item -ItemType Directory -Force build-temp\tests\units, build-temp\tests\bin | Out-Null
fpc -B -MObjFPC -Sh -gl -gh -Cr -Co -Fusrc -Futests -FUbuild-temp\tests\units -FEbuild-temp\tests\bin tests\TestRunner.lpr
.\build-temp\tests\bin\TestRunner.exe --all --format=plain
```

The equivalent compiler and runner syntax for Bash is:

```bash
mkdir -p build-temp/tests/units build-temp/tests/bin
fpc -B -MObjFPC -Sh -gl -gh -Cr -Co -Fusrc -Futests -FUbuild-temp/tests/units -FEbuild-temp/tests/bin tests/TestRunner.lpr
./build-temp/tests/bin/TestRunner --all --format=plain
```

`TestRunner.lpr` links `cthreads` on Unix so the threaded collision and stress
tests can run on Linux; the Linux CI test job runs the full suite. HeapTrc
output appears at normal program exit on both platforms; the run scripts
report the unfreed-block count and treat any unfreed block as a failure.
HeapTrc is a debug-build leak detector, not a replacement for memory-tooling
or long-running soak tests.

The FPCUnit console runner accepts:

- `-l` or `--list` — list registered tests
- `-a` or `--all` — run all tests
- `-p` or `--progress` — show progress while tests run
- `--suite=SuiteName` — run one registered suite
- `--format=plain`, `plainnotiming`, `xml`, or `latex` — select output format

To run the API checks after a full build, use the existing executable.

```console
./build-temp/tests/bin/TestRunner --suite=TThreadSafeApiConsistencyTests --format=plain
```

The full suite can take several minutes. Look for the final `PASS` line.
It reports the number of tests, errors, failures and unfreed blocks. A run
with leak verification disabled says so explicitly. A zero-test run fails.

See the [recorded Win64 results](../../tests/LatestTestOutput.md) for a breakdown by suite.

### The concurrency hardening suites

Three suites, added in v0.8.8, exercise the synchronization contracts described
in [Thread-safety, iteration, and lock policy](../guides/thread-safety-and-iteration.md):

| Suite | Contents |
|---|---|
| **TThreadSafeConcurrencyTests** | Deterministic, event-coordinated concurrent add, remove, lookup, resize, bulk, collision, enumeration, interface, and callback tests for all four collection families |
| **TThreadSafeDeadlockTests** | Bounded-completion regressions for opposite lock order, self-source bulk operations, lock-holding enumeration, manual lock tokens, and lifetime/destruction boundaries. A test that does not complete within its bound fails the process instead of hanging the runner. |
| **TThreadSafeRandomizedStressTests** | Seeded randomized stress with fixed defaults. Every run logs the seed, thread count, iterations, collection, and operation mix; set `STRESS_SEED` to override the seed. Final states are verified deterministically. |

Run one suite with:

```powershell
.\build-temp\tests\bin\TestRunner.exe --suite=TThreadSafeDeadlockTests --format=plain
```

## Running the benchmark

See the [performance guide](../guides/performance.md) for the versioned
baseline, CSV semantics and timing boundaries. To compile the benchmark
from scratch and compare all 126 workloads and sizes, run

```text
python tools/benchmark.py build-temp/my-run --compare benchmarks/v0.9.0
```

Build all examples in `Release` mode first, then run a small benchmark:

```powershell
.\example-bin\Benchmark.exe --size=1000
```

```bash
./example-bin/Benchmark --size=1000
```

The benchmark recognizes:

- `--size=N` — run one size from 1 through 1,000,000 instead of the default
  1,000, 10,000, 100,000, and 1,000,000 sizes
- `--affinity` — pin the timing thread to CPU core 0 on Windows; other platforms
  print a warning

There is no benchmark help flag. Unrecognized arguments are currently ignored.
Each run performs five timing samples per scenario, omits the fastest and
slowest, and writes a timestamped `benchmark_*.csv` file in the current working
directory. Treat benchmark results as measurements of that machine and build,
not universal performance guarantees.

## Regenerating the API cheat sheet

The generator reads public declarations and complexity annotations from the
source units plus the package version from the Lazarus package.

With Windows PowerShell:

```powershell
powershell -ExecutionPolicy Bypass -File .\tools\generate-cheatsheet.ps1
```

With PowerShell 7 on any supported PowerShell host:

```powershell
pwsh -File ./tools/generate-cheatsheet.ps1
```

The default output is `docs/start/cheat-sheet.md`. To check generation without
overwriting it:

```powershell
pwsh -File ./tools/generate-cheatsheet.ps1 -OutputPath build-temp/cheatsheet-check.md
```

A relative `-OutputPath` is resolved from the repository root, not from the
caller's current directory. The script creates a missing output directory.

## Running the documentation checks

Two inexpensive checks run in CI and can be run locally with PowerShell 7:

```powershell
pwsh -File ./tools/check-release-metadata.ps1 -ExpectedVersion 1.11.0
pwsh -File ./tools/check-docs.ps1
```

`check-release-metadata.ps1` verifies that the README version badge, the
Lazarus package version, the documentation home, the changelog, the release
notes, the pull-request summary, and the generated cheat sheet all agree on
`-ExpectedVersion`. Bump the expected version on every release.

`check-docs.ps1` verifies that local Markdown links resolve and heading
fragments match, that code fences are balanced, that every example in
`examples/` is listed in the `docs/project/building.md` inventory (and vice versa),
and that `docs/start/cheat-sheet.md` matches a fresh generator run. Compilability of
the examples themselves is covered by the example-build CI jobs.

Both scripts exit non-zero and list each problem; CI reports their failures as
a separate `Documentation / Checks` job.

## Before submitting a documentation change

At minimum:

1. Compile every command or complete example added to current documentation.
2. Run the relevant FPCUnit suites with `.\run-tests.ps1` (or
   `./run-tests.sh`).
3. Regenerate `docs/start/cheat-sheet.md` if source declarations or its generator
   changed.
4. Run `pwsh -File ./tools/check-docs.ps1` and
   `pwsh -File ./tools/check-release-metadata.ps1 -ExpectedVersion 1.11.0`.
5. Run `git diff --check`.

Historical results are evidence for that recorded checkout only; they do not
replace verification of the current tree.
