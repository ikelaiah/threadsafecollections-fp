# Lock tokens

[Thread safety and iteration](thread-safety-and-iteration.md) ·
[Runnable example](recipes.md#make-a-multi-step-update-atomic-with-a-lock-token)

A token keeps one collection locked across several calls. Use it when a
decision depends on a value that another thread could change. For example,
two workers could both read a counter as 4 and both write 5.

## Manual Lock Usage

This procedure counts every visit, even when several threads update the
same key. Import `ThreadSafeCollections.Dictionary` and
`ThreadSafeCollections.Interfaces`.

```pascal
type
  TCounts = specialize TThreadSafeDictionary<string, Integer>;

procedure RecordVisit(Counts: TCounts; const Page: string);
var
  Token: ILockToken;
  Visits: Integer;
begin
  Token := Counts.Lock;
  try
    if not Counts.TryGetValue(Page, Visits) then
      Visits := 0;
    Counts.AddOrSetValue(Page, Visits + 1);
  finally
    Token.Release;
  end;
end;
```

If two workers call `RecordVisit` for the same page starting at 4, one
writes 5 and the other reads 5 before writing 6. Calls on unrelated keys
also wait because the lock belongs to the entire dictionary.

## How long is the lock held?

| Event | Lock depth on the owning thread | Can another worker enter? |
|---|---|---|
| Before the call | 0 | Yes |
| `Token := Counts.Lock` returns | 1 | No |
| Inside `TryGetValue` | 2 | No |
| Between the lookup and update | 1 | No |
| Inside `AddOrSetValue` | 2 | No |
| After returning from the update | 1 | No |
| After `Token.Release` | 0 | Yes |

This is **re-entrancy**. The owning thread can acquire the lock again.
Each acquisition needs a matching release. The depth table assumes there
was no outer token when the procedure began.

## Explicit release and automatic cleanup

An `ILockToken` is a reference-counted interface. Its lifetime controls a
resource, a pattern often called RAII.

- `Token.Release` unlocks that acquisition immediately. Calling it again has
  no effect.
- `Token := nil` drops one reference. Automatic unlocking happens when the
  last reference disappears. A copy of the interface can extend that time.
- `Other := Token` shares one token. `Other := Counts.Lock` acquires a
  second token, which needs a separate release.

Keep tokens on their creating thread. Release them before freeing the
collection, waiting for another worker, or doing slow I/O. In a loop, use
`try..finally` around each group of calls so the next iteration starts
without the previous lock.

## Current iteration models

A list, deque or original hash-set enumerator owns a token. Dictionary and
[striped set](hash-set.md#striped-sets) enumerators traverse a snapshot.
An outer token still holds every lock after the copy finishes.
[Compare writer timing](thread-safety-and-iteration.md).

## Follow the implementation

Read [the lock and token classes](../../src/ThreadSafeCollections.Interfaces.pas)
alongside [the same-thread and nesting tests](../../tests/ThreadSafeCollections.ApiConsistencyTests.pas).
The [deadlock tests](../../tests/ThreadSafeCollections.DeadlockTests.pas)
exercise contention between workers.
