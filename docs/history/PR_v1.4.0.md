# v1.4.0 change summary

The [new Dictionary](../guides/dictionary.md#striped-dictionary)
uses one private table per stripe and passes the routing hash to
lookup, insertion and removal. Bulk copies snapshot the source first.
An ordered lock sequence protects whole-map operations. The original
and adaptive configurations remain available.

[Tests](../../tests/StripedDictionaryTests.pas) cover concurrent claims,
increments, growth, opposing transfers, writer progress, snapshots,
managed values and exception paths. Compare the [API snapshot](../../tests/api-v1.4.0.txt)
with [v1.3](../../tests/api-v1.3.0.txt) and review the
[scaling evidence](../../benchmarks/striped-dictionary/README.md).

[Release notes](RELEASE-NOTES-v1.4.0.md)
