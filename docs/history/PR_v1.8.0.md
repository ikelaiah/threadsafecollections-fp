# v1.8.0 change summary

- Five concrete `EnsureCapacity` methods and the global `BucketsForEntries`
  function are the only additions to the [API snapshot](../../tests/api-v1.8.0.txt).
- The hash tables share checked integer sizing for reservation, ordinary
  bulk imports and compaction. Deque reservation uses the existing ring
  resize routine. Striped reservations lock all partitions in order.
- Striped Dictionary range insertion reuses the partition locks. The
  original and striped array loops share the same update helper.
- [Capacity tests](../../tests/CapacityTests.pas) cover overflow,
  boundaries, managed copies, wrapped queues, callback failures, skewed
  keys, duplicate updates and concurrent growth.
- The [upgrade checks](../../tools/check_upgrade.py) compile a tagged
  v1.7.0 client against both source versions and run new consumers against
  isolated package units in ObjFPC and Delphi modes.

See the [measurements](../../benchmarks/capacity/README.md) for the
trade-off between bucket storage and lookup time. An experimental change
to bucket allocation slowed ordinary bulk imports and was dropped.

[Release notes](RELEASE-NOTES-v1.8.0.md) · [Capacity guide](../guides/capacity.md)
