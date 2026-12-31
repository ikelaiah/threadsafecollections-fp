# v1.7.0 change summary

The concrete [source API](../../tests/api-v1.7.0.txt) adds four
`Compact` procedures plus Deque `TrimExcess` and read-only `Capacity`.
The original interfaces and the List stay unchanged.

- The Dictionary and HashSet share the packing routine in
  `src/ThreadSafeCollections.Compact.inc`. It uses cached hashes and copies
  entries only when the table can give up at least one allocation block.
- Striped instances hold all locks and process one table at a time.
- Deque growth and trimming share a routine that handles a wrapped ring
  and a full ring after shrinking.
- The [new tests](../../tests/CompactionTests.pas) exercise managed data,
  failing copies, collisions, scattered survivors, nested locking,
  concurrent modifications, full buffers and regrowth.
- The [upgrade check](../../tools/check_upgrade.py) replays the tagged
  v1.6.0 batch caller and compiles new consumers against isolated Lazarus units.

Read [the guide](../guides/memory.md) and [the measurements](../../benchmarks/retention/README.md)
before introducing a maintenance call in a latency-sensitive service.

[Release notes](RELEASE-NOTES-v1.7.0.md)
