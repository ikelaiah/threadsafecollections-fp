# v1.5.0 change summary

The [API snapshot](../../tests/api-v1.5.0.txt) adds three declarations
to [v1.4.0](../../tests/api-v1.4.0.txt). No interface members change.
Both striped classes acquire partitions in increasing order and release
the acquired prefix in reverse order, including on early return.

[Threshold tests](../../tests/ThresholdTests.pas) exercise integer
boundaries, all Dictionary stripe counts, nested tokens, growth, removal,
a writer moving one item and a reader skipping a busy partition.
The [upgrade check](../../tools/check_upgrade.py) rebuilds a tagged
v1.4.0 caller and runs the new example against compiled package units.

[Release notes](RELEASE-NOTES-v1.5.0.md) · [Raw timings](../../benchmarks/thresholds/raw.csv)
