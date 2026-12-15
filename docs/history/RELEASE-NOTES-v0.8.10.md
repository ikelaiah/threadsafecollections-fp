# ThreadSafeCollections-FP v0.8.10

16 December 2026 · [Change summary](PR_v0.8.10.md) · [Changelog](../../CHANGELOG.md)

This patch fixes collection edge cases and makes the examples easier to
verify. Existing collection calls keep their signatures. Rebuild your project
against the updated units or Lazarus package.

## What changes for callers

- **Lists** calculate search bounds under the lock. If a comparison fails
  during an ordered append or replacement, the failing item stays out.
  Earlier successful appends remain. If an in-place sort fails, subsequent
  searches use a linear scan until the next successful sort.
- **Deques** release references in vacated slots as soon as an item is popped.
  A wrapped queue keeps its logical order when it grows at either end.
- **Deques, dictionaries and hash sets** reject capacity requests above
  `2^30` with `EArgumentOutOfRangeException` before rounding can overflow.
- **Hash sets** now report a missing hash or equality callback without
  raising an access violation during cleanup.

## Try the new examples

Run [SimpleNumberList](../start/quick-start.md) to see how a first match
moves when the sort order changes. The [scheduling recipe](../guides/recipes.md#make-a-multi-step-update-atomic-with-a-lock-token)
shows how to prevent two workers from adding the same job.
The [iteration timeline](../guides/thread-safety-and-iteration.md) shows
when another thread can write. The [deque diagram](../guides/deque.md#storage-model)
follows a wrapped buffer through a resize.

The offline manual includes linked Pascal examples and all three published
manuals, covering v0.8.8 through v0.8.10.

## Verification

Seven new regression cases bring the suite to 182 tests. The test runners
fail on empty runs and report whether HeapTrc checks were skipped. CI also
checks the printed output of seven beginner programs on Windows and Linux.

[Reproduce the checks](../project/building.md#running-the-tests) ·
[Read the test results](../../tests/LatestTestOutput.md)
