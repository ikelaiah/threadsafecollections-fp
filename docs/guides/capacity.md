# Capacity planning

An import header arrives after a queue has started filling. It says
767 more jobs are coming. One is already waiting. Call
`Queue.EnsureCapacity(768)` to make room for the **total**. The existing
job stays at the front. Reserving ahead can move a resize out of a busy
loop. It still costs time and memory.

## Choose a call

| Situation | Starting point |
|---|---|
| You know the size when creating a Deque | Pass the slot count to its constructor. |
| You know the number of distinct keys when creating a hash table | Pass `BucketsForEntries(Total)` to a constructor that accepts a bucket hint. |
| You learn the size later, or plan to add entries one by one | Call `EnsureCapacity(Total)` once on the concrete collection. |
| You already have a complete array | Start with `AddRange` or a Deque range push. Ordinary tables and the Deque already plan growth for that call. |
| A striped table will receive many well-distributed keys | Try reserving once before a range import and time both calls together. |
| A burst has finished | Keep space for the next burst or [reclaim it](memory.md) during a quiet period. |

The existing List has its own writable `Capacity`. Raise it only if
needed. The new methods apply to the Deque, both dictionaries and both
sets. Existing interfaces remain unchanged.

## Run the import

[PlanImport.pas](../../examples/documentation/PlanImport.pas) reserves
space for a striped Dictionary, a HashSet and a Deque. From the repository
root on Linux, build and run it with these commands.

```sh
mkdir -p build-temp/plan
fpc -B -Cr -Co -Fusrc -FUbuild-temp/plan -FEbuild-temp/plan examples/documentation/PlanImport.pas
./build-temp/plan/PlanImport
```

```text
jobs: 768
pending: 768
queue slots: 1024
single-table bucket target: 1024
first job: first
```

## From entries to buckets

A Deque rounds up to a power of two, with a minimum of four slots.
Growth copies the current sequence in front-to-back order, including
a wrapped sequence. On a hash table the constructor takes **buckets**.
`EnsureCapacity` takes **entries** and allows for 75% maximum load.

| Entries | Minimum buckets before rounding | Bucket array |
|---:|---:|---:|
| 767 | 1,023 | 1,024 |
| 768 | 1,024 | 1,024 |
| 769 | 1,026 | 2,048 |

The helper `BucketsForEntries(Entries: Int64)` in
`ThreadSafeCollections.Interfaces` rounds up four thirds of the entry
count, then rounds up to a power of two. This matters at exactly 75%.
The old bulk calculation added one even when the division was exact.
That one extra bucket doubled the array. At 49,152 integer entries the
new calculation saved 512 KiB per ordinary table on Linux x86-64.

A smaller index can mean longer chains. If many lookups follow the
import, measure them too. For example, compare reserving 49,152 and
49,153 entries before loading the same 49,152 keys. The latter selects
the next larger index. Ordinary bulk operations count every incoming
row as a possible new key, so duplicates can still leave spare capacity.

## What happens under a lock

- Reservation never shrinks storage or changes the count. Zero is valid.
  A hash table reuses cached hashes. It reserves the bucket array and
  allocates blocks for entries as needed. Later inserts may still allocate.
- Striped collections lock all stripes in order and divide the bucket
  target evenly, with a minimum of four buckets per stripe. With 16
  stripes and 768 entries, each has room for at least 48 entries. A
  49th key on a full stripe can trigger growth even if other stripes are
  empty. A smaller hint can still grow an undersized stripe on a skewed
  table. The number of stripes stays fixed.
- A resize can visit every bucket and live entry. Allow room for the old
  and new arrays. On failure, earlier stripes may already have grown.
  A failed Deque copy leaves its prior buffer intact. Keep managed copy
  hooks free of reentrant calls and cleanup hooks nonthrowing.
- Other threads can change the collection after a call. A separate
  `Count` read only gives an estimate unless you hold a [lock token](lock-tokens.md).
  Finish live iteration first. Resizing can change hash traversal and take order.
- Negative targets and requests above 805,306,368 hash entries or
  1,073,741,824 Deque slots raise `EArgumentOutOfRangeException`.
  Actual allocations can fail below these limits.

## Separating the effects

In the [capacity study](../../benchmarks/capacity/README.md), importing
65,536 integer pairs with striped Dictionary `AddRange` took 3.650 ms on
v1.7.0 and 2.297 ms on v1.8.0 **without** explicit reservation. The
loop already holds every stripe lock. It now routes each key and updates
its partition directly, avoiding a second lock acquisition per pair.
Input order, last-value-wins updates and partial progress on a callback
exception stay the same.

Reservation is a separate choice. For 65,536 strings the striped set's
range import took 5.180 ms by default and 3.251 ms including reservation
in the first capture. Ordinary HashSet range timings moved in opposite
directions across runs. Compare planning plus fill, lookup time, retained
heap and the next refill before adopting a policy.
