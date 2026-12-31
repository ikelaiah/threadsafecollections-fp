# Reclaiming memory after a burst

A queue typically holds a few hundred jobs. An import pushes it to 65,536.
By lunchtime the queue is small again, yet the process still owns a large
buffer. Keeping that space saves work if another import starts in a minute.
If imports run once a night, the same space could serve other tasks for hours.

**Leave capacity alone for repeated bursts. Reclaim it once when the
working set has fallen for a sustained period.** Removal never triggers
automatic compaction. These are explicit maintenance calls on concrete
collections in v1.7.0.

| Situation | Call | Effect |
|---|---|---|
| Keep entries but shrink a Dictionary's bucket index | `D.TrimExcess` | Keeps entry blocks available for reuse |
| Keep entries and reclaim spare blocks in a Dictionary or HashSet | `D.Compact` or `S.Compact` | Shrinks buckets and packs entries when it saves blocks, including on striped types |
| Discard everything in a Dictionary or HashSet | `Clear` | Releases entry blocks and keeps the bucket index. Follow with `Compact` to shrink it too. |
| Shrink a Deque | `Q.TrimExcess` | Preserves order. Read `Q.Capacity` to see the slot count. `Clear` alone keeps the buffer. |
| Shrink a List | `L.TrimExcess` | Uses the existing [List](list.md) operation |

If you learn the size of the next import after trimming, you can
[reserve room](capacity.md) before the first worker starts.

## Try it

The [AfterBurst program](../../examples/documentation/AfterBurst.pas)
adds 8,192 jobs, removes the first 8,184 and reclaims storage on a
Deque, Dictionary and striped HashSet. From the repository root on Linux,
run the following commands.

```sh
mkdir -p build-temp/after-burst
fpc -B -Cr -Co -Fusrc -FUbuild-temp/after-burst -FEbuild-temp/after-burst examples/documentation/AfterBurst.pas
./build-temp/after-burst/AfterBurst
```

```text
queue slots before: 8192
queue slots after: 8
next job: 8185
saved value: 8192
pending IDs: 8
```

A Deque can wrap around the end of its array. Trimming copies the logical
front through back into a smaller ring, using the smallest power of two
that fits, with a minimum of four. Here every slot is occupied after the
copy. The next push must grow the ring unless a worker pops first.

## Why trimming buckets leaves memory behind

A hash table has two large allocations. A bucket array points to chains
of entries. The entries themselves live in blocks of 256 slots. Removing
a key releases its managed fields and puts the slot on a free list.
The block remains allocated. A smaller index alone cannot recover it.

Suppose each block has just one survivor. Even a policy that frees every
completely empty block would keep all four blocks.

```text
Before    [A · · …] [· B · …] [· · C …] [· · · D …]
After     [A B C D · …]
```

The order here is illustrative. The [scattered survivor test](../../tests/CompactionTests.pas)
creates this case with 1,024 entries. Packing reduces the storage needed
for four survivors to one block.

1. Compute how many blocks the live entries need. Walk that many block
   links. If no more blocks remain, only the buckets may need shrinking.
   This avoids adding counters to each insertion and removal.
2. Choose the smallest power of two with at least four buckets and room
   for the current count at a maximum load of 75%. Reuse cached hashes
   to select buckets without calling the user's hash or equality functions.
3. When packing saves blocks, build a replacement table with typed
   assignments, then swap it in and release the old blocks. Ordinary
   Pascal assignment rules apply. Referenced objects remain shared.

Calling `Compact` twice without intervening edits skips a second copy.
It still acquires the lock and checks the block list. A rebuild can scan
all old buckets and finalize all old slots, even with very few survivors.

## Locking, failures and iteration

- The operation holds the collection lock. A [striped table](lock-striping.md)
  acquires all stripes in order. It rebuilds one partition at a time to
  limit temporary space. Writers on other stripes still wait. Each
  nonempty partition retains at least one entry block.
- Allow room for old and replacement storage to coexist. An exception
  copying entries discards the staged table and preserves the original
  entries. Earlier stripes may already be smaller. Keep copy and cleanup
  hooks free of reentrant calls and make cleanup nonthrowing.
- Existing snapshots keep their values. Finish live iteration before
  reclaiming storage, even on the thread holding a lock token. Hash
  iteration and set take order are unspecified. Set compaction resets
  the bucket scan position.

## Measure both sides

In the [retention study](../../benchmarks/retention/README.md), a
Dictionary with 1,024 integer entries left after 65,536 inserts retained
2,629,952 bytes. The v1.6.0 bucket trim left 1,597,760 bytes. With
v1.7.0 `Compact`, only 41,408 bytes remained. The maintenance call took
0.55 ms. Refilling the compacted Dictionary took 4.94 ms compared with
3.50 ms when reusing capacity.

These are medians on one Linux machine. Free Pascal can reuse released
heap bytes while the OS still counts those pages in the process.
Measure heap usage, peak memory, the pause seen by waiting workers and
the next refill on your own workload before adding a scheduled call.
