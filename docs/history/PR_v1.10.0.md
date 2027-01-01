# v1.10.0 change summary

The [Deque](../../src/ThreadSafeCollections.Deque.pas) shares its ring
traversal between previews and claims. A preview exits before the clearing
pass. The [API snapshot](../../tests/api-v1.10.0.txt) adds two concrete
methods. The interface remains unchanged.

[Batch tests](../../tests/BatchTests.pas) cover all starting positions
of a 16-slot ring, nested locking, growth, managed strings, copy failures,
shortages and ordering during concurrent pushes and pops. The package
checks include [ObjFPC](../../examples/documentation/PreviewBatch.pas)
and [Delphi-mode FPC](../../tests/PeekDelphi.lpr) clients.

[Release notes](RELEASE-NOTES-v1.10.0.md) · [Measurements](../../benchmarks/deque-peeks/README.md)
