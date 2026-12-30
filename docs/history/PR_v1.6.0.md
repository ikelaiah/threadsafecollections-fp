# v1.6.0 change summary

The [API snapshot](../../tests/api-v1.6.0.txt) adds four concrete
declarations to [v1.5.0](../../tests/api-v1.5.0.txt). The Deque copies
from a wrapped buffer in either direction. Each set stages the output
before unlinking entries. Striped set takes and threshold checks share
one ordered lock acquisition routine.

[Batch tests](../../tests/BatchTests.pas) cover invalid sizes, shortage,
wraparound, growth, collisions, managed records, copy failure, nested
locks and one producer racing four consumers. The [busy stripe test](../../tests/ThresholdTests.pas)
also checks single and batch removal. The [upgrade check](../../tools/check_upgrade.py)
rebuilds the tagged threshold example and runs ObjFPC and Delphi-mode
batch clients against isolated Lazarus package units.

[Release notes](RELEASE-NOTES-v1.6.0.md) · [Benchmark data](../../benchmarks/batches/summary.csv)
