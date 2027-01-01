# v1.11.0 change summary

The [Deque](../../src/ThreadSafeCollections.Deque.pas) now chooses
the amount to take under the same lock used for ring traversal.
Previews, exact claims and bounded claims share the copy path.
The [API snapshot](../../tests/api-v1.11.0.txt) adds two concrete
methods and retains the public interfaces.

[Batch tests](../../tests/BatchTests.pas) exercise negative, zero and
large maxima, wraparound, nested tokens, managed values, copy exceptions
and competing consumers at opposite ends. The package checks include
[ObjFPC](../../examples/documentation/DrainBatch.pas) and
[Delphi-mode FPC](../../tests/DrainDelphi.lpr) programs.

[Release notes](RELEASE-NOTES-v1.11.0.md) · [Measurements](../../benchmarks/deque-drain/README.md)
