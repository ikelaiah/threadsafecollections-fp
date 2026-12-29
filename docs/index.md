# ThreadSafeCollections-FP

[Learn how we measured and improved performance](guides/performance-engineering.md)
with diagrams, a repeatable experiment and examples of trade-offs.

[Explore lock striping](guides/lock-striping.md) with a runnable Free Pascal hash trace.

## One queue, two workers

A build job is waiting. Two workers reach for it. Which one gets it?

```pascal
if Jobs.TryPopFront(Job) then
  RunJob(Job);
```

The first worker to take the lock gets the job. The other finds an empty
deque and gets `False`. Each worker makes one call and the winner releases
the lock before doing the slow part.

[Try the queue recipe](guides/recipes.md#drain-tasks-front-to-back-with-a-deque) ·
[See when writers wait](guides/thread-safety-and-iteration.md)

## What you can do

| Task | Collection | Useful detail |
|---|---|---|
| Sort a leaderboard | [List](guides/list.md) | `IndexOf` finds the first tie in either direction |
| Share work in arrival order | [Deque](guides/deque.md) | Push at the back, take from the front |
| Count visits by page | [Dictionary](guides/dictionary.md) | A loop sees a snapshot of the pairs |
| Find tags common to two posts | [Hash set](guides/hash-set.md) | `IntersectWith` changes the receiving set |

## Where to start

- [Quick start](start/quick-start.md) compiles a list and explains every line of output.
- [Installation](start/installation.md) covers the compiler and Lazarus.
- [Cheat sheet](start/cheat-sheet.md) lists declarations and costs.
- [Building and verification](project/building.md) shows how to run the tests and reproduce results.

## What stays stable in 1.x

The [source API](reference/api-freeze.md) covers all four collections.
Read the [locking and ownership rules](reference/contracts-and-limitations.md)
before sharing objects across threads. If you already use v0.9.0 or the
candidate, follow the [upgrade guide](start/upgrading.md).
