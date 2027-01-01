# v1.9.0 change summary

- Both concrete dictionaries gain `TryGetValues`, `TryRemoveBatch` and
  `RemoveRange`. Removing those six declarations from the
  [API snapshot](../../tests/api-v1.9.0.txt) reproduces the v1.8.0 snapshot.
- The original and striped dictionaries share validation and copying
  under the existing whole-dictionary locks. An exact claim checks for
  duplicate entries by identity. The removal pass needs no user hash
  or equality calls. Cleanup reuses the existing single-entry helper.
- [Ten tests](../../tests/DictionaryBatchTests.pas) cover ordering, the
  five stripe counts, collisions, equivalent keys, caller array aliasing,
  managed values, exceptions, model comparisons and competing workers.
- [Upgrade checks](../../tools/check_upgrade.py) build the v1.8.0 import
  example against both versions. New ObjFPC and Delphi-mode FPC programs
  exercise batches against isolated Lazarus package units.
- The [benchmark](../../benchmarks/dictionary-batches/README.md)
  compares locked loops with native batches. CI verifies the published
  summary from the raw timings.

[Release notes](RELEASE-NOTES-v1.9.0.md) · [Dictionary key batches](../guides/dictionary-batches.md)
