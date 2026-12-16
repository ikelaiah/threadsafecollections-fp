# v0.9.0 change summary

[Release notes](RELEASE-NOTES-v0.9.0.md) · [Changelog](../../CHANGELOG.md)

## Compatibility review

The six units in the [source snapshot](../../tests/api-v0.9.0.txt) have
the same reviewed declarations as v0.8.11. The diagnostic message unit
is outside the freeze. The [Pascal client](../../tests/PublicApi.lpr)
covers constructors, overloads, lock tokens, iteration, default properties,
generic callbacks and typed and byte-range hashes.

The generated cheat sheet now identifies concrete deque methods. The
`Overlaps` annotation includes the cost of copying the argument set.

## Measurement review

All worker groups now cover adjacent ranges with endpoints computed from
the full item count. For seven items and four workers the ranges contain
one, two, two and two items. A failed worker or incorrect final count
aborts the measurement.

The [benchmark checks](../../tools/test_benchmark.py) exercise one, seven
and 1,000 items, reject invalid sizes and recalculate throughput and timing
statistics. The [baseline check](../../tools/check_baseline.py) derives the
manual tables from all 378 CSV rows. Package checks print the actual
compiler, target and Lazarus versions to support future matrix reviews.
