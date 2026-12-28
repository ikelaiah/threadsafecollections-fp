# v1.3.0 change summary

The concrete [List](../guides/list.md#sorted-operations) adds six methods
using direction-aware binary searches and the existing recursive lock.
Insertion and range deletion share element-wise movement with positional
edits. See the [declaration snapshot](../../tests/api-v1.3.0.txt) and
[previous declarations](../../tests/api-v1.2.0.txt).

[Regression tests](../../tests/SortedListTests.pas) compare ascending and
descending lists with a linear model. They also cover callbacks, duplicate
order, managed values, growth and concurrent range removal.
The [package checks](../../tools/check_upgrade.py) include a narrow
Free Pascal Delphi-mode consumer of the native API. Broader compatibility
remains subject to the [roadmap decision](../../ROADMAP.md#compatibility-decision-gate).

[Release notes](RELEASE-NOTES-v1.3.0.md) ·
[Comparison counts](../../benchmarks/sorted-list/README.md)
