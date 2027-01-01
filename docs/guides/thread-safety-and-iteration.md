# Thread-safety, iteration, and lock policy

[Documentation home](../index.md) · [Project README](../../README.md) ·
[Build and verify](../project/building.md)

Two workers see the last job in a queue. Both read `Count = 1`. The first
worker pops the job. What happens when the second one calls `PopFront`?

It gets `EListError`. Each call was safe, but the answer to the first call
was already out of date. Let one operation check and remove the item.

```pascal
if Jobs.TryPopFront(Job) then
  Process(Job);
```

One worker gets the job. The other gets `False`. Processing happens after
the deque releases its lock.

## Synchronization model

Each original collection normally owns a `TRecursiveCriticalSection`. A thread can
enter its own lock again. Other threads wait, including readers. Separate
collections have independent locks.

The [striped Dictionary](dictionary.md#striped-dictionary) takes one stripe for individual key operations and all stripes for snapshots and exact counts.

With [adaptive dictionary locking](dictionary.md#adaptive-locking), lookups
and updates in different groups of buckets can proceed concurrently.
A manual lock token still excludes other threads from the entire instance.
A dictionary snapshot takes all locks before copying any pairs.

| What you want | What to use |
|---|---|
| Take the next available job | `TryPopFront` |
| Store a value only if a key is absent | `TryAdd` |
| Insert or overwrite a value | `AddOrSetValue` |
| Check and then append to the same list | [Hold a token across both calls](#manual-lock-tokens) |
| Print a stable view without holding up writers | `ToArray` or a dictionary loop |

[Striped sets](hash-set.md#striped-sets) use 16 locks. A single-key call
locks one partition. An exact count, range update, snapshot or manual
token acquires all of them in the same order. No lock guarantees fairness.

## Atomic workflows

For a group of dictionary keys, use [one batch call](dictionary-batches.md).
A successful preview with `TryGetValues` leaves the keys available to
competing workers. Only a successful `TryRemoveBatch` claims them. These
operations and `RemoveRange` lock the entire dictionary for a nonempty request.

Use these methods on concrete classes starting in v1.1.0. The existing
interfaces remain unchanged. [Run the job example](recipes.md#claim-work-and-update-counts)
to see all six operations together.

| Call | What other threads observe | Result |
|---|---|---|
| Dictionary `GetOrAdd(Key, AddValue)` | One lookup and optional insertion under the relevant lock | Existing or newly stored value |
| Dictionary `TryUpdate(Key, NewValue, ExpectedValue)` | Compare and replace in one critical section | True only if present and equal to the expected value |
| Dictionary `AddOrUpdate(Key, AddValue, Update)` | Commits at a successful insertion or conditional replacement | Value committed by this call |
| Dictionary `TryRemove(Key, Value)` | Copies the value and removes that entry under one lock | True on removal, otherwise False and the default value |
| HashSet `Toggle(Item)` | One membership change under the key’s lock | True when added, False when removed |
| [Batch claims](atomic-batches.md) on Deque and both sets | Copy and remove exactly the requested number in one operation | A shortage returns false with an empty array and no removals |
| HashSet `TryTake(Item)` | Selects and removes an arbitrary member under exclusive access | True on removal, otherwise False and the default item |

An answer describes the instant of the operation. Another thread can
change it before you inspect the result. Use distinct variables for input
and output. Inputs such as `AddValue` are evaluated before the call, even
on a hit. Hash operations take expected constant time with well-distributed
keys, excluding growth, contention and callbacks. `TryTake` can scan the
entire bucket array and provides no ordering or fairness guarantee.

### Update functions

Pass a plain function with signature `function(const Current: T): T`.
A missing key takes the supplied initial value. On a hit the method copies
the value, releases its internal lookup lock, calls the function and tries
to replace the value. A conflict retries from lookup. Other threads can
invoke their own functions concurrently. Reentry is allowed. A lock token
you already hold remains in force.

Keep the function free of external side effects. It can run zero or more
times, even if this call eventually inserts. There is no retry limit or
progress guarantee if other writers keep winning or the function keeps
changing its own key. An exception propagates without committing that
attempt. Independent changes made by the callback remain visible. A nil
function raises `EArgumentException` even for a missing key.

Comparison uses the RTL default value equality used by `ContainsValue`.
An intervening change back to an equal value is indistinguishable from
no change. Use a versioned value if that matters. Use types with stable,
reflexive equality. `AddOrUpdate` rejects a current value that compares
unequal to itself with `EArgumentException`. Synchronize the lifetime of
objects separately. Value copies do not retain raw object pointers.
Hash and key equality callbacks still run inside collection operations.
They must be consistent and must not mutate the collection.

### Read-only snapshots

Use `specialize TReadOnlySnapshot<T>` from `ThreadSafeCollections.Interfaces`
with `Create(Collection.ToArray)`. For a dictionary, use its pair type as
the element. The record copies the array and exposes `Count` and a zero-based
read-only index. An invalid index raises `ERangeError`. Building the record
takes linear time and space in addition to producing the original array.
Changes to the array or collection do not change the snapshot. Referenced
objects and nested dynamic arrays are still shared. For multi-step changes,
use a [scoped lock token](#manual-lock-tokens).

## Iterator policy — decided in v0.8.8

![A writer waits through list, deque and set loops. During dictionary iteration it waits only for the copy.](../assets/iteration.svg)

A list, deque or original hash set reads directly from its storage. The enumerator
holds the lock from construction through destruction, using constant extra
storage. A striped set copies its members and a dictionary copies all pairs under the lock. Its loop then reads
the copy, which takes O(n) extra space. Writers can proceed during the loop
and their updates appear in the next snapshot.

### Rules for enumeration

- Keep a locked loop short. Calling a read method such as `Count` on the
  owning thread is safe. Changing the collection can invalidate the current
  position, skip items or extend the loop indefinitely.
- For slow work, copy first. A snapshot copies values and references. Objects
  reached through those references can still change.
- Never wait inside a locked loop for a worker that needs the same lock.
- Keep the enumerator on the thread that created it. A `for..in` loop takes
  care of cleanup, including on early exit.

```pascal
for Job in Jobs.ToArray do
  WriteLn(Job);
```

The loop above prints a view of the queue. It leaves every job in place.
Use `TryPopFront` to claim work.

## Manual lock tokens

Since v0.8.9 a thread holding a token can call public methods on the same
collection. Import `ThreadSafeCollections.Interfaces` for `ILockToken`.

```pascal
Token := Jobs.Lock;
try
  if not Jobs.Contains(Name) then
    Jobs.Add(Name);
finally
  Token.Release;
end;
```

Here `Jobs` is a list. Every worker scheduling jobs must follow the same
rule. [Run the complete example](recipes.md#make-a-multi-step-update-atomic-with-a-lock-token).

Releasing a token lets another thread in only when the last nested lock is
gone. A token cannot roll back an earlier change if a later call raises.
Keep callbacks short and avoid acquiring a second collection's lock inside
the first. If two threads acquire the same two locks in opposite order, each
can wait forever.

## Lifetime rules

- A collection must outlive every thread, enumerator, and lock token that
  uses it.
- Finish and join worker threads before freeing the collection they used.
  Destroying a collection while a worker still uses it is invalid.
- Class instances stored as elements are not owned by the collection and are
  not freed by it.
- Interface-backed collections are reference-counted; release the interface
  instead of calling `Free` once the interface owns the instance.

## How the guarantees are exercised

| Concern | Where it is tested |
|---|---|
| Concurrent add/remove/lookup per collection | `ThreadSafeCollections.ConcurrencyTests` |
| Resize and bulk operations under concurrency | `ThreadSafeCollections.ConcurrencyTests` |
| Collision and poor-hash lookups | `ThreadSafeCollections.ConcurrencyTests`, `ThreadSafeCollections.StressTests` |
| Lock-holding versus snapshot iteration | `ThreadSafeCollections.ConcurrencyTests` |
| Opposite lock order and self-source bulk ops | `ThreadSafeCollections.DeadlockTests` |
| Bounded completion for enumeration and locks | `ThreadSafeCollections.DeadlockTests` |
| Manual lock serialization, same-thread re-entry, and nested tokens | `ThreadSafeCollections.DeadlockTests`, `ThreadSafeCollections.ApiConsistencyTests` |
| Destruction after concurrent work | `ThreadSafeCollections.DeadlockTests` |
| Seeded randomized stress (seed recorded per run) | `ThreadSafeCollections.StressTests` |

All suites run in CI on Windows and Linux with HeapTrc leak verification; see
[Building and verification](../project/building.md#running-the-tests).
