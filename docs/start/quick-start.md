# Quick Start

You can have a thread-safe list compiled and running in about five minutes. You
need Free Pascal (`fpc`) on your `PATH`.

## Five-minute first run

The commands below compile the existing number-list example directly from source
and keep all generated files under `build-temp/`.

Clone the repository:

```console
git clone --branch v1.0.0-rc.1 https://github.com/ikelaiah/threadsafecollections-fp.git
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

[SimpleNumberList](../../examples/SimpleNumberList/SimpleNumberList.lpr)
sorts five integers twice. Look for the two copies of `10`.

```output
Original    30  10  20  10  40
Ascending   10  10  20  30  40
First 10 at index 0
Descending  40  30  20  10  10
First 10 at index 3
```

Indices start at zero. In ascending order the two tens occupy slots 0 and 1.
In descending order they occupy slots 3 and 4. **`IndexOf` finds the first
match in either direction.** It returns `-1` when the value is absent.

Try changing the final `40` in `AddRange` to another `10`. Predict the two
indices, then rerun the build. The ascending result stays at 0. In descending
order, the first ten moves from index 3 to index 2.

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

Save this program as `build-temp/first-run/FirstThreadSafeList.lpr`.
From the repository root, reuse the directories you created above.

```console
fpc -B -Fusrc -FUbuild-temp/first-run/units -FEbuild-temp/first-run/bin build-temp/first-run/FirstThreadSafeList.lpr
```

Run `./build-temp/first-run/bin/FirstThreadSafeList` (add `.exe` on Windows).

```output
10
20
30
```

The short loop here holds the list lock. In a shared program, use
`for Number in Numbers.ToArray do` to print a snapshot so another thread
can update the list while the terminal is busy.
[Compare the two iteration models](../guides/thread-safety-and-iteration.md).

## Free Pascal orientation

If Free Pascal generics are new to you, these are the conventions used by the
library and its examples:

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
  [Lock tokens (RAII)](../guides/lock-tokens.md) and
  `examples/InterfaceTest`.
- A threaded Unix program should place `cthreads` first in its program `uses`
  clause before it creates threads. The chat and benchmark examples demonstrate
  this pattern.

## Next steps

- [Learning Path](learning-path.md) — the recommended example order.
- [Installation](installation.md) — requirements and package setup.
- [List guide](../guides/list.md) — the full `TThreadSafeList<T>` story.