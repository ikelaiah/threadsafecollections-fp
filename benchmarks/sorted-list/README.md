# Sorted List comparison counts

A larger sorted List takes more comparisons to locate an interval. How
much more? On FPC 3.2.2, Linux x86-64, the [checked run](comparisons.csv)
gave these averages for ascending integer keys.

| Starting size | Comparisons per CountBetween | Comparisons per AddSorted |
| ---: | ---: | ---: |
| 1,024 | 20.05 | 10.36 |
| 1,048,576 | 40.00 | 20.00 |

The [program](SortedRanges.pas) starts fresh at each power of two in
both directions with four copies of each key. It checks 512 inclusive
counts against arithmetic predictions, then inserts 512 keys into the
same list, checking duplicate placement and the comparison budget.
The CSV records total calls to the comparer per phase. Divide by 512
for the mean. Ascending is 1 and descending is 0.

These are deterministic comparison counts. They exclude shifts, growth,
lock contention and elapsed time. Insertion can move the entire suffix.
For a large batch, consider appending and sorting once if readers can
wait for the complete batch. See [sorted operations](../../docs/guides/list.md#sorted-operations).

Run from the repository root on Linux.

```sh
mkdir -p build-temp/sorted
fpc -B -O3 -Cr -Co -Fusrc -FUbuild-temp/sorted -FEbuild-temp/sorted benchmarks/sorted-list/SortedRanges.pas
build-temp/sorted/SortedRanges >build-temp/sorted/comparisons.csv
diff benchmarks/sorted-list/comparisons.csv build-temp/sorted/comparisons.csv
```
