# Installation

Already using the library? [Check the upgrade steps for your version](upgrading.md).

## Requirements

- **Free Pascal Compiler.** Use FPC 3.2.2 on Windows or Linux x86-64.
  Check the [support matrix](../reference/contracts-and-limitations.md#supported-and-verified-environments)
  for the tested operating systems and Lazarus versions.
- A Free Pascal installation containing `SyncObjs` (from `fcl-base`) and
  `Generics.Collections` (from `rtl-generics`). Both are standard units included
  in the tested FPC 3.2.2 distribution; they are not third-party dependencies.
- **Lazarus is optional.** The Lazarus package metadata separately declares the
  `FCL` package as a requirement. The package build for this documentation
  revision was verified locally with Lazarus 4.8.
- Windows CI uses the FPC bundled with Lazarus 4.0.0 for the examples and tests.
  A separate job builds the package with `lazbuild` and runs a smoke test.
- Git and PowerShell are needed only for the corresponding clone, build, or
  documentation-generator workflows.

There are no required third-party Pascal packages.

## Use the source units directly

If you copy files into a project, copy the entire `src` directory.
The Dictionary and HashSet units include `ThreadSafeCollections.Compact.inc` as of v1.7.0.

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

## Units

The library units use dotted names:

```pascal
uses
  ThreadSafeCollections.List,
  ThreadSafeCollections.Deque,
  ThreadSafeCollections.Dictionary,
  ThreadSafeCollections.HashSet;
```

Import only the units your program needs. `ThreadSafeCollections.Interfaces`
declares the shared interface forms and `ILockToken`; the concrete units import
it themselves, but import it explicitly if your own code names `ILockToken`
directly.

## Next steps

- [Quick Start](quick-start.md) — compile your first collection in five minutes.
- [API Overview](../reference/api-overview.md) — the public types and interfaces.
- [Building & Verification](../project/building.md) — examples, tests, package,
  and benchmark commands.
