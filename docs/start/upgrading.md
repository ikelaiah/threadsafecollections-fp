# Upgrade to v1.12.0

**Using v1.0.x through v1.11.0? Rebuild with the same collection calls.**
v1.12.0 keeps the [frozen source API](../reference/api-freeze.md). Keep
your current build so you can run the same workload on both versions.

## Choose your starting point

| Starting point | First step | What to check |
|---|---|---|
| New project | Follow the [five-minute example](quick-start.md) | The first `10` moves from index 0 to 3 when you reverse the sort. |
| v1.11.0 | Rebuild from clean units | No API changes. See the [concurrency study](../../benchmarks/concurrency/README.md) before changing dictionary modes. |
| v1.10.0 | Rebuild from clean units | Use [bounded batch pops](../guides/deque.md#bounded-batch-pops) when a shorter group is useful. Exact requests keep their existing behavior. |
| v1.9.0 | Rebuild from clean units | [Deque batch previews](../guides/deque.md#batch-previews) are optional. A preview leaves items available to other consumers. |
| v1.8.0 | Rebuild from clean units | [Dictionary key batches](../guides/dictionary-batches.md) are optional. Use the concrete class and `TValueArray` for ordered results. |
| v1.7.0 | Rebuild from clean units | [Capacity planning](../guides/capacity.md) is optional. At exactly 75% load, a bulk insert can use fewer buckets. |
| v1.6.0 | Copy the entire `src` folder including `ThreadSafeCollections.Compact.inc` and rebuild | [Reclaiming memory](../guides/memory.md) is optional. Existing Dictionary `TrimExcess` still trims only buckets. |
| v1.5.0 | Rebuild from clean units | [Batch claims](../guides/atomic-batches.md) are optional. Avoid relying on which member `TryTake` returns. |
| v1.4.0 | Rebuild as usual | Use [threshold checks](../guides/lock-striping.md#exact-threshold-checks) on concrete striped types. Existing set `IsEmpty` calls can finish early. |
| v1.3.x | Keep the same calls | [Striped dictionaries](../guides/dictionary.md#striped-dictionary) require explicit construction. Check callback safety and whole-map costs before switching. |
| v1.2.0 | Rebuild with the same calls | Use the concrete List for [sorted operations](../guides/list.md#sorted-operations). Sort after unordered edits. |
| v1.1.0 | Rebuild with the same types to keep existing behavior | [Striped sets](../guides/hash-set.md#striped-sets) are optional. Review snapshot iteration and callback restrictions before switching. |
| v1.0.1 | Rebuild from source or the package | Use concrete classes to call the new [atomic operations](../guides/thread-safety-and-iteration.md#atomic-workflows). |
| v1.0.0 | Rebuild all units | The default lock is unchanged. Enable adaptive locking only for a separate source build. |
| v0.9.0 | Rebuild in an empty output directory | Run your existing tests and compare application results. |
| v0.8.11 | Recompile the same collection calls | If you parse benchmark results, check the [CSV changes](../guides/performance.md). |
| v0.8.10 or earlier | Review direct calls to `DefaultHash` below | Also review [set equality and numeric keys](../history/RELEASE-NOTES-v0.8.11.md). |

## Build side by side

Clone v1.12.0 into its own directory. These commands keep your current
checkout untouched and retain the tags needed for the upgrade check.

```console
git clone --branch v1.12.0 https://github.com/ikelaiah/threadsafecollections-fp.git tsc-1.12.0
cd tsc-1.12.0
```

Choose **one** route for your application. Both use FPC 3.2.2 on
[Windows or Linux x86-64](../reference/contracts-and-limitations.md#supported-and-verified-environments).

![Choose FPC with a separate unit directory or Lazarus package units, then rebuild the application and rerun its tests.](../assets/upgrade.svg)

- **FPC** — point `-Fu` at this checkout's `src`. Set `-FU` to a new
  directory for compiled units. [Installation](installation.md) has the command.
- **Lazarus** — open `package/lazarus/ThreadSafeCollections.lpk`, rebuild
  the package and add it to the project requirements. Lazarus displays a
  numeric version of `1.12.0`. Check that the description ends its first
  line with `v1.12.0`. Rebuild even if the version number looks unchanged.

If Lazarus reports an ambiguous unit, check for a stale `.ppu` in `src`
and for old versions in the search path. Rebuild from a clean checkout.
To roll back, restore the previous source path or package and rebuild in
a fresh directory. Compiled units are specific to the build.

## Migrate an untyped hash call

In v0.8.10, the untyped helper could not tell how many bytes the caller
had supplied. For the three bytes below it hashed an empty buffer.
Pass the length while the compiler still knows the array type.

```pascal
const
  Key: array[0..2] of Byte = (97, 98, 99);  { ASCII abc }
begin
  if DefaultHash(Key, SizeOf(Key)) <> FNV1aHash('abc') then Halt(1);
end.
```

[Runnable migration test](../../tests/UpgradeHash.lpr)

Use the one-argument overloads for `Int64`, `QWord` and `Real`. For text,
hash the contents with a string helper such as `FNV1aHash`. A managed
string variable holds a reference, so its `SizeOf` is not the text length.
Only pass a byte count you know is readable. For custom keys, equal values
must still produce equal hashes.

## Reproduce the checks

Use a full Git clone with the release tags, Python 3.10 or later and FPC.
The upgrade check also needs Lazarus. It exports committed sources from
`HEAD` and the tags, so uncommitted library edits stay out of the result.

```text
python tools/check_upgrade.py
python tools/check_api.py
```

Look for 47 passes. Two check the hash migration. Ten run a v0.9.0
client against earlier tags, current source and isolated package units.
Two run the v1.4.0 counter example against tagged and current source.
Two repeat this with the v1.5.0 threshold example.
Two repeat this with the v1.6.0 batch example.
Two repeat this with the v1.7.0 compaction example.
Two repeat this with the v1.8.0 import example.
Two repeat this with the v1.9.0 dictionary key example.
Two repeat this with the v1.10.0 deque preview example.
Two repeat this with the v1.11.0 bounded pop example.
The remaining nineteen checks run the
[v1.1.0 atomic jobs example](../../examples/documentation/AtomicJobs.pas),
[striped jobs](../../examples/documentation/StripedJobs.pas),
[sorted scores](../../examples/documentation/SortedScores.pas),
[striped counters](../../examples/documentation/StripedCounts.pas), [batch checks](../../examples/documentation/BatchReady.pas),
[batch claims](../../examples/documentation/ClaimBatch.pas),
[memory reclamation](../../examples/documentation/AfterBurst.pas),
[capacity planning](../../examples/documentation/PlanImport.pas),
[dictionary key batches](../../examples/documentation/ClaimKeys.pas),
[deque previews](../../examples/documentation/PreviewBatch.pas),
[bounded pops](../../examples/documentation/DrainBatch.pas) and Delphi-mode FPC consumers for
[bounded pops](../../tests/DrainDelphi.lpr),
[previews](../../tests/PeekDelphi.lpr),
[key batches](../../tests/DictionaryBatchDelphi.lpr),
[reservation](../../tests/CapacityDelphi.lpr),
[compaction](../../tests/CompactDelphi.lpr),
[batch operations](../../tests/BatchDelphi.lpr),
[List](../../tests/SortedListDelphi.lpr) and [Dictionary](../../tests/StripedDictionaryDelphi.lpr) against those units.

Build and run the [full suite](../project/building.md#running-the-tests)
with `.\run-tests.ps1` on Windows or `bash ./run-tests.sh` on Linux.
Then run the extended checks. The second command replays one seed.

```text
python tools/run_stress.py
python tools/run_stress.py --seed 7919
```

| Check | Executions | What a pass tells you |
|---|---:|---|
| Full suite | 276 | No errors, failures or unfreed blocks |
| Concurrent operations | 11 | Workers finish and the checked results agree |
| Striped thresholds | 4 | Boundary, growth, transfer and independent lock checks pass |
| Batch claims and previews | 17 | Exact and bounded removal, managed copies, wraparound and worker checks pass |
| Compaction | 8 | Managed values, copy failure, fragmentation, wrapping and concurrent access pass |
| Capacity planning | 8 | Growth, load limits, failures, ordering, hash callbacks and concurrency pass |
| Dictionary key batches | 10 | Equivalent keys, overlap, failures, aliasing and model checks pass |
| Deadlock tests | 12 | The tested lock sequences complete |
| Six stress cases × 12 seeds | 72 | Each process reports the requested seed and a clean heap |

**418 executions per locking mode and platform** include intentional repeats. Each extended
process has a four-minute timeout. Seeds repeat the generated input, while
thread scheduling can change. The poor-hash case uses a fixed workload.

If a check fails, keep the seed log, FPCUnit summary and heap log from
`build-temp/tests/bin/stress/`. Include the seed, OS, compiler and failing
test name in a [report](https://github.com/ikelaiah/threadsafecollections-fp/issues).
See the [v1.12.0 release notes](../history/RELEASE-NOTES-v1.12.0.md)
for the evidence behind the stable release.
