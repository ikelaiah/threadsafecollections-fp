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

By default each instance owns a `TRecursiveCriticalSection`. A thread can
enter its own lock again. Other threads wait, including readers. Separate
collections have independent locks.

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

## Iterator policy — decided in v0.8.8

![A writer waits through list, deque and set loops. During dictionary iteration it waits only for the copy.](../assets/iteration.svg)

A list, deque or hash set reads directly from its storage. The enumerator
holds the lock from construction through destruction, using constant extra
storage. A dictionary copies all pairs under the lock. Its loop then reads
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
