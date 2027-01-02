<p align="center">
  <img src="docs/assets/threadsafe-collections-fp-logo.svg" width="920" alt="ThreadSafeCollections-FP — concurrent collections for Free Pascal">
</p>

<h1 align="center">ThreadSafeCollections-FP</h1>

<p align="center">
  Thread-safe generic lists, deques, dictionaries, and hash sets for Free Pascal.
</p>

<p align="center">
  <a href="https://github.com/ikelaiah/threadsafecollections-fp/actions/workflows/ci.yml"><img alt="CI example builds" src="https://github.com/ikelaiah/threadsafecollections-fp/actions/workflows/ci.yml/badge.svg"></a>
  <a href="CHANGELOG.md"><img alt="Version 1.12.0" src="https://img.shields.io/badge/version-1.12.0-8B5CF6.svg"></a>
  <a href="LICENSE"><img alt="License: MIT" src="https://img.shields.io/badge/license-MIT-1E3A8A.svg"></a>
  <a href="#supported-and-verified-environments"><img alt="Free Pascal 3.2.2 verified" src="https://img.shields.io/badge/Free%20Pascal-3.2.2%20verified-3B82F6.svg"></a>
  <a href="#supported-and-verified-environments"><img alt="Example builds: Windows and Linux" src="https://img.shields.io/badge/example%20builds-Windows%20%7C%20Linux-F59E0B.svg"></a>
  <a href="https://ikelaiah.github.io/threadsafecollections-fp/"><img alt="Docs site" src="https://img.shields.io/badge/docs-site-10B981.svg"></a>
  <a href="https://ikelaiah.github.io/fp-toolkit/"><img alt="Part of FP Toolkit" src="https://img.shields.io/badge/part%20of-FP%20Toolkit-1D3EC2.svg"></a>
</p>

**v1.12.0** speeds up integer batches in the Deque. See the
[concurrency study](benchmarks/concurrency/README.md) for producer and consumer
throughput, latency and the effect of hot keys on dictionary locking.
Copy the whole `src` directory, including `ThreadSafeCollections.Compact.inc`.
Existing interfaces and locking defaults stay unchanged.
[Upgrade from v1.11.0](docs/start/upgrading.md) and read
the [release notes](docs/history/RELEASE-NOTES-v1.12.0.md).
See [what the 1.x API guarantees](docs/reference/api-freeze.md).

Choose a collection by the operation your program needs most. Each instance
synchronizes access to its own storage using standard Free Pascal units.

The original classes keep their default single lock. Source builds can opt into
[experimental adaptive dictionary locking](docs/guides/dictionary.md#adaptive-locking)
for workloads with competing readers and updates.

| I want to… | Start with | First calls to try |
|---|---|---|
| Sort scores and find the first match | [List](docs/guides/list.md) | `AddRange`, `Sort`, `IndexOf` |
| Hand jobs to the next available worker | [Deque](docs/guides/deque.md) | `PushBack`, `TryPopFront` |
| Look up a value by key | [Dictionary](docs/guides/dictionary.md) | `AddOrSetValue`, `TryGetValue` |
| Ignore duplicates or find shared values | [Hash set](docs/guides/hash-set.md) | `Add`, `IntersectWith` |

## Documentation

[Read the manual online](https://ikelaiah.github.io/threadsafecollections-fp/) ·
[Browse it here](docs/start/index.md) ·
[Run six recipes](docs/guides/recipes.md)

Review the
[concurrency and ownership rules](docs/reference/contracts-and-limitations.md)
before using it in production.

## Start Here

| Your goal | Best starting point |
|---|---|
| See it work in five minutes | [Five-minute first run](#five-minute-first-run) |
| Add it to a Free Pascal or Lazarus project | [Installation](#installation) |
| Learn the collection APIs | [Feature tour](#feature-tour) and [API cheat sheet](docs/start/cheat-sheet.md) |
| Understand locking and iteration | [Thread-safety model](#thread-safety-model) |
| Build examples, tests, or generated docs | [Building and verification](docs/project/building.md) |
| Browse guides, recipes, and the API reference | [Online documentation](https://ikelaiah.github.io/threadsafecollections-fp/) |
| See planned compatibility and API work | [Roadmap](ROADMAP.md) |

## Five-minute first run

You need Free Pascal (`fpc`) on your `PATH`. The commands below compile the
existing number-list example directly from source and keep all generated files
under `build-temp/`.

Clone the repository:

```text
git clone --branch v1.12.0 https://github.com/ikelaiah/threadsafecollections-fp.git
cd threadsafecollections-fp
```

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

The example exits automatically. Look for the two copies of `10`.

```text
Original    30  10  20  10  40
Ascending   10  10  20  30  40
First 10 at index 0
Descending  40  30  20  10  10
First 10 at index 3
```

`IndexOf` returns the first matching zero-based index in both directions.
[Walk through the result](docs/start/quick-start.md) or
[open the source](examples/SimpleNumberList/SimpleNumberList.lpr).

## Installation

### Requirements

- Free Pascal Compiler. FPC 3.2.2 is the version used for the maintained local
  test snapshot.
- A Free Pascal installation containing `SyncObjs` (from `fcl-base`) and
  `Generics.Collections` (from `rtl-generics`). Both are standard units included
  in the tested FPC 3.2.2 distribution; they are not third-party dependencies.
- The Lazarus package metadata separately declares the `FCL` package as a
  requirement.
- Lazarus is optional. The package build for this documentation revision was
  verified locally with Lazarus 4.8.
- Windows CI uses the FPC bundled with Lazarus 4.0.0 for the examples and tests.
  A separate job builds the package with `lazbuild` and runs a smoke test.
- Git and PowerShell are needed only for the corresponding clone, build, or
  documentation-generator workflows.

There are no required third-party Pascal packages.

### Use the source units directly

Add this repository's `src` directory to your compiler's unit search path.
From the repository root, create a fresh `build-temp/client` directory
and send compiled units there with `-FU`. Leaving them in `src` can cause
Lazarus to report an ambiguous unit when you build the package.

```text
fpc -B -Fusrc -FUbuild-temp/client -FEbuild-temp/client path/to/YourProgram.lpr
```

In Lazarus, add `src` to **Project Options > Compiler Options > Paths > Other
unit files**, or install/open
`package/lazarus/ThreadSafeCollections.lpk` and add the package as a project
requirement.

The library units use dotted names:

```pascal
uses
  ThreadSafeCollections.List,
  ThreadSafeCollections.Deque,
  ThreadSafeCollections.Dictionary,
  ThreadSafeCollections.HashSet;
```

Import only the units your program needs.

## Your first collection

This complete program creates an integer list, adds values, sorts them, and
prints the result:

```pascal
program FirstThreadSafeList;

{$mode objfpc}{$H+}{$J-}

uses
  ThreadSafeCollections.List;

var
  Numbers: specialize TThreadSafeList<Integer>;
  Number: Integer;
begin
  Numbers := specialize TThreadSafeList<Integer>.Create(@IntegerComparer);
  try
    Numbers.AddRange([30, 10, 20]);
    Numbers.Sort;

    for Number in Numbers do
      WriteLn(Number);
  finally
    Numbers.Free;
  end;
end.
```

Save it as `build-temp/first-run/FirstThreadSafeList.lpr`, then compile it with
the same `-Fusrc`, `-FU`, and `-FE` pattern used in the
[first-build commands](docs/project/building.md#first-build).

### Free Pascal orientation

If Free Pascal generics are new to you, these are the conventions used above:

- `{$mode objfpc}` selects the language mode used throughout this repository.
- `uses` imports units. Unit filenames and paths must keep their exact casing on
  case-sensitive filesystems.
- `specialize` turns a generic type such as `TThreadSafeList<T>` into a concrete
  type such as `TThreadSafeList<Integer>`.
- `@IntegerComparer` passes the comparison function needed for list searching
  and sorting. Custom element types need a comparer with the same signature.
- Classes are explicitly freed. `try..finally` ensures `Free` runs if an
  operation raises an exception.
- Interface-backed collections use reference counting instead; see
  `examples/InterfaceTest`.
- A threaded Unix program should place `cthreads` first in its program `uses`
  clause before it creates threads. The chat and benchmark examples demonstrate
  this pattern.

## Feature tour

### List

`TThreadSafeList<T>` is a resizable array with indexed access, add/insert/delete
operations, ranges, sorting, searching, reversing, moving, array conversion, and
capacity management. It requires a comparer at construction.

[List guide](docs/guides/list.md) ·
[Simple example](examples/SimpleNumberList/SimpleNumberList.lpr)

### Deque

`TThreadSafeDeque<T>` is a circular-buffer double-ended queue. It supports
push, pop, peek, and `Try*` operations at both ends, plus range and array
operations.

[Deque guide](docs/guides/deque.md) ·
[Simple example](examples/SimpleDeque/SimpleDeque.lpr)

### Dictionary

`TThreadSafeDictionary<TKey, TValue>` stores key/value pairs in chained hash
buckets. It supports add, update, lookup, removal, bulk operations, key/value
snapshots, and custom hash and equality functions.

Try `TStripedDictionary<TKey, TValue>` for concurrent key operations.
Exact counts and snapshots acquire every stripe. See the [counter example](examples/documentation/StripedCounts.pas)
and [benchmarks across five stripe counts](benchmarks/striped-dictionary/README.md).

[Dictionary guide](docs/guides/dictionary.md) ·
[Iterator example](examples/DictionaryIterator/DictionaryIterator.lpr)

### Hash set

`TThreadSafeHashSet<T>` stores unique values and supports single-item and bulk
updates, lookup, removal, intersection, union, difference, overlap checks, and
set equality. Specialized integer, string, Boolean, and real set classes provide
built-in hash/equality choices.

For concurrent workers accessing different keys, try `TStripedHashSetInteger`
or `TStripedHashSetString`. They use 16 independent partitions and snapshot
iteration. See the [measurements and tradeoffs](benchmarks/scaling/README.md).

[Hash-set guide](docs/guides/hash-set.md) ·
[Client example](examples/HashSetClientDemo/HashSetClientDemo.lpr)

### Interfaces and lock tokens

Each collection has an interface form. Since v0.8.9, the thread that holds a
`Lock` token can call public methods on the same instance. Use a token when
two operations must happen together. Release it on the acquiring thread.

[RAII-style locking guide](docs/guides/lock-tokens.md) ·
[Interface example](examples/InterfaceTest/InterfaceTest.lpr)

## Thread-safety model

A manual token gives re-entrant, exclusive access to the whole collection. Prefer one call such as
`TryPopFront` to checking `Count` and then popping. Another worker can take
the last item between those two calls.

![A list, deque or set blocks a writer through the loop. A dictionary blocks it only while copying pairs.](docs/assets/iteration.svg)

- Keep list, deque and original set loops short. Use `ToArray` before slow work.
- Dictionary and striped set loops use a snapshot taken at the start.
- Keep collections alive until all workers, tokens and enumerators finish.
  The collection protects its structure. You manage the lifetime and
  synchronization of any objects stored inside.

[Read the iteration guide](docs/guides/thread-safety-and-iteration.md) ·
[Schedule a job once](docs/guides/recipes.md#make-a-multi-step-update-atomic-with-a-lock-token)

## Supported and verified environments

The [stable source API](docs/reference/api-freeze.md) covers all four
native collections on **Free Pascal 3.2.2 for Windows and Linux x86-64**.
CI runs on Windows Server 2025 with Lazarus 4.0 and Ubuntu 26.04.1 with
Lazarus 4.4. The Windows 11 package build also runs with Lazarus 4.8.
See the [support matrix](docs/reference/contracts-and-limitations.md#supported-and-verified-environments)
for the exact scope. Lazarus is optional for direct compiler builds.

## Performance engineering

See [how maintainers validate performance claims](docs/guides/performance.md#maintainer-led-performance-validation) before changing defaults or publishing results.

[Follow the experiments](docs/guides/performance-engineering.md) from batching
and hash distribution to adaptive locking, striped sets and sorted List
queries. Learn when faster imports slow readers and how to reproduce the results.

Read [Lock striping in depth](docs/guides/lock-striping.md) to trace a key from its hash to its lock and see why exact counts cost more.

The [Linux dictionary comparison](benchmarks/dictionary/README.md) at revision `7b94bad` covers
1–16 workers, successful lookups, mixed reads and writes, insertion and heap
use with two FPC competitors. It includes the raw samples and build script.

The [performance guide](docs/guides/performance.md) reports 42 workloads at
three sizes. Reproduce the measurements or compare a change with the
checked-in v0.9.0 Windows baseline using Python 3.10+, Git and FPC.

```text
python tools/benchmark.py build-temp/my-run --compare benchmarks/v0.9.0
```

## Build, test, benchmark, and generated docs

The repository includes scripts to compile every example:

```powershell
.\build-examples.ps1 -Configuration Release
```

```bash
./build-examples.sh Release
```

Valid configurations are `Debug` and `Release`; omitting the value selects
`Release`. The scripts place programs in `example-bin/`.

The FPCUnit suite, benchmark options, Lazarus package build, and cheat-sheet
generator have separate commands and prerequisites. Follow
[Building and verification](docs/project/building.md) for their exact scope. The same
test, package-smoke, and documentation-check commands that CI runs are
available locally through `run-tests.*`, `smoke-package.*`, and
`tools/check-*.ps1`.

[View the latest recorded test results](tests/LatestTestOutput.md) for a
suite-by-suite breakdown and instructions to reproduce the run.

## Example learning path

1. [SimpleNumberList](examples/SimpleNumberList/SimpleNumberList.lpr) — generic
   specialization, a comparer, duplicate searches, and sorting.
2. [SimpleDeque](examples/SimpleDeque/SimpleDeque.lpr) — front/back queue
   operations and `TryPop`.
3. [SimpleHashSet](examples/SimpleHashSet/SimpleHashSet.lpr) — uniqueness,
   membership, removal, and specialized set types.
4. [DictionaryIterator](examples/DictionaryIterator/DictionaryIterator.lpr) —
   snapshot iteration with `Generics.Collections.TPair`.
5. [SimpleShoppingCart](examples/SimpleShoppingCart/SimpleShoppingCart.lpr) —
   records and a custom comparer.
6. [ChatMessageQueue](examples/ChatMessageQueue/ChatMessageQueue.lpr) —
   a multi-threaded queue demonstration; stop it with Ctrl+C.

All 16 tracked examples and their build status are listed in the
[building guide](docs/project/building.md#building-all-examples).

## Contributing

Bug reports, focused changes, tests, examples, and documentation improvements
are welcome. Before proposing a change, build the affected examples and run the
relevant tests described in [Building and verification](docs/project/building.md).

## License

ThreadSafeCollections-FP is available under the [MIT License](LICENSE).

## 🙏 Acknowledgments

- [Free Pascal Dev Team](https://www.freepascal.org/) for the Free Pascal compiler
- [Lazarus IDE Team](https://www.lazarus-ide.org/) for such an amazing IDE
- [Inkscape developers and contributors](https://inkscape.org/) for creating and maintaining an excellent open-source graphics editor, which helped me edit and refine the project logos and banner
- The helpful folks in various online communities:
  - [Unofficial Free Pascal Discord server](https://discord.com/channels/570025060312547359/570091337173696513)
  - [Free Pascal & Lazarus forum](https://forum.lazarus.freepascal.org/index.php)
  - [Tweaking4All Delphi, Lazarus, Free Pascal forum](https://www.tweaking4all.com/forum/delphi-lazarus-free-pascal/)
  - [Laz Planet - Blogspot](https://lazplanet.blogspot.com/) / [Laz Planet - GitLab](https://lazplanet.gitlab.io/)
  - [Delphi Basics](https://www.delphibasics.co.uk/index.html)
- Everyone who has helped make this project better
