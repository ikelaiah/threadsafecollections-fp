# v0.8.10 change summary

[Release notes](RELEASE-NOTES-v0.8.10.md) · [Changelog](../../CHANGELOG.md)

## Collection internals

List search overloads now delegate range calculation to the locked method.
Single and bulk appends share one ordering check. Sorting clears the flag
that permits binary search before the first possible swap.

The deque uses one growth path for single and bulk pushes. The circular
buffer and both hash tables share a checked power-of-two calculation.
Dictionary enumeration takes its snapshot through `ToArray`.

## Regression coverage

The [API consistency tests](../../tests/ThreadSafeCollections.ApiConsistencyTests.pas)
cover extreme search bounds, failures during list edits and sorting,
oversized capacity requests, missing callbacks, wrapped deque growth and
reference lifetimes after a pop. Dictionary tests now check the specific
exception class and confirm that keys survive repeated growth.

## Documentation and release checks

The manual builder preserves Pascal generic types and wildcards in inline
code. It keeps wrapped instructions together and creates the offline archive
after building every version. CI compares the recipes, source programs and
expected output. The [build guide](../project/building.md) explains how to
repeat these checks locally.

Release verification compares the GitHub tag with the package version,
manual catalog and generated reference. The Pages workflow then runs from
the default branch and builds each version from its own tag.
