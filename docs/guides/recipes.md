# Recipes

Every Pascal program below is compiled with FPC 3.2.2 and run against its
stated output by `tools/test_docs_examples.py`. The code blocks are checked
against the linked source files by `tools/check_docs.py`, so they cannot drift
from the programs that are actually built and run.

## Keep a list sorted and find an item

Sort three numbers and check whether 20 appears in the result.

```pascal
program KeepListSorted;

{$mode objfpc}{$H+}

uses
  ThreadSafeCollections.List;

var
  Numbers: specialize TThreadSafeList<Integer>;
  Number: Integer;
begin
  Numbers := specialize TThreadSafeList<Integer>.Create(@IntegerComparer);
  try
    Numbers.AddRange([30, 10, 20]);
    Numbers.Sort;

    for Number in Numbers do
      Writeln(Number);

    if Numbers.IndexOf(20) >= 0 then
      Writeln('found');
  finally
    Numbers.Free;
  end;
end.
```

```output
10
20
30
found
```

`IndexOf` uses binary search while `IsSorted` is true. The comparer defines
equality. Returning zero means the values match.
[Source program](../../examples/documentation/01_keep_a_list_sorted.pas).

## Drain tasks front-to-back with a deque

Take the oldest task, then inspect the next task without removing it.

```pascal
program DequeWorkQueue;

{$mode objfpc}{$H+}

uses
  SysUtils,
  ThreadSafeCollections.Deque;

var
  Tasks: specialize TThreadSafeDeque<string>;
  Task: string;
begin
  Tasks := specialize TThreadSafeDeque<string>.Create;
  try
    Tasks.PushBack('build');
    Tasks.PushBack('test');
    Tasks.PushBack('ship');

    if Tasks.TryPopFront(Task) then
      Writeln(Task);
    if Tasks.TryPeekFront(Task) then
      Writeln('next: ' + Task);
    Writeln('remaining: ' + IntToStr(Tasks.Count));
  finally
    Tasks.Free;
  end;
end.
```

```output
build
next: test
remaining: 2
```

`TryPopFront` returns `False` on an empty deque instead of raising.
`TryPeekFront` looks without removing.
[Source program](../../examples/documentation/02_deque_work_queue.pas).

## Add-or-update a dictionary value

Update the apple count from three to four. Print the new value from a
snapshot of the inventory.

```pascal
program DictionaryUpdateSnapshot;

{$mode objfpc}{$H+}

uses
  Generics.Collections,
  ThreadSafeCollections.Dictionary;

var
  Stock: specialize TThreadSafeDictionary<string, integer>;
  Pair: specialize TPair<string, integer>;
begin
  Stock := specialize TThreadSafeDictionary<string, integer>.Create;
  try
    Stock.Add('apples', 3);
    Stock.Add('pears', 5);
    Stock.AddOrSetValue('apples', 4);

    for Pair in Stock do
      if Pair.Key = 'apples' then
        Writeln(Pair.Key, '=', Pair.Value);
  finally
    Stock.Free;
  end;
end.
```

```output
apples=4
```

The loop sees the pairs captured at the start. Hash order is unspecified, so query by key instead
of relying on order.
[Source program](../../examples/documentation/03_dictionary_update_snapshot.pas).

## Intersect two integer sets

Keep only the numbers that appear in both sets.

```pascal
program HashSetAlgebra;

{$mode objfpc}{$H+}

uses
  ThreadSafeCollections.HashSet;

var
  A, B: TThreadSafeHashSetInteger;
begin
  A := TThreadSafeHashSetInteger.Create;
  B := TThreadSafeHashSetInteger.Create;
  try
    A.AddRange([1, 2, 3, 4]);
    B.AddRange([3, 4, 5]);
    A.IntersectWith(B);

    Writeln('count ', A.Count);
    if A.Contains(3) then
      Writeln('3 yes');
    if A.Contains(4) then
      Writeln('4 yes');
    if A.Contains(1) then
      Writeln('1 yes');
  finally
    A.Free;
    B.Free;
  end;
end.
```

```output
count 2
3 yes
4 yes
```

`IntersectWith` mutates `A` in place. Sets have no order, so test
membership instead of printing in iteration order.
[Source program](../../examples/documentation/04_hash_set_algebra.pas).

## Total a shopping cart of records

Store a product name and price together. Add up the prices and print the
number of items in the cart.

```pascal
program ShoppingCartTotal;

{$mode objfpc}{$H+}

uses
  SysUtils,
  ThreadSafeCollections.List;

type
  TItem = record
    Name: string;
    Price: Double;
  end;

function MakeItem(const AName: string; APrice: Double): TItem;
begin
  Result.Name := AName;
  Result.Price := APrice;
end;

function CompareItem(const A, B: TItem): Integer;
begin
  Result := CompareText(A.Name, B.Name);
end;

var
  Cart: specialize TThreadSafeList<TItem>;
  Total: Double;
  Item: TItem;
begin
  Cart := specialize TThreadSafeList<TItem>.Create(@CompareItem);
  try
    Cart.Add(MakeItem('eraser', 0.5));
    Cart.Add(MakeItem('pen', 1.25));
    Cart.Add(MakeItem('paper', 2.00));

    Total := 0;
    for Item in Cart do
      Total := Total + Item.Price;
    Writeln(Total:0:2);
    Writeln(Cart.Count);
  finally
    Cart.Free;
  end;
end.
```

```output
3.75
3
```

The comparer is required for construction and is used for ordering
and searching. Stored records are copied by value.
[Source program](../../examples/documentation/05_shopping_cart_total.pas).

## Make a multi-step update atomic with a lock token

Two workers want to schedule the same job. If both check the list before
either adds the job, the queue gets two copies. Keep the check and the
append under one lock to preserve arrival order and suppress duplicates.

```pascal
program LockTokenDemo;

{$mode objfpc}{$H+}

uses
  ThreadSafeCollections.Interfaces,
  ThreadSafeCollections.List;

type
  TJobs = specialize TThreadSafeList<string>;

procedure ScheduleOnce(Jobs: TJobs; const Name: string);
var
  Token: ILockToken;
begin
  Token := Jobs.Lock;
  try
    if not Jobs.Contains(Name) then
      Jobs.Add(Name);
  finally
    Token.Release;
  end;
end;

var
  Pending: TJobs;
  Job: string;
begin
  Pending := TJobs.Create(@StringComparer);
  try
    ScheduleOnce(Pending, 'build');
    ScheduleOnce(Pending, 'test');
    ScheduleOnce(Pending, 'build');
    for Job in Pending.ToArray do
      WriteLn(Job);
  finally
    Pending.Free;
  end;
end.
```

```output
build
test
```

The caller can enter the same lock again inside `Contains` and `Add`.
Other threads wait until the outer token is released. Printing happens
after release, using a snapshot. See [Lock tokens](lock-tokens.md).

[Source program](../../examples/documentation/06_lock_token_demo.pas).

## Related examples

Explore custom dictionary keys, interface forms and multi-threaded queues
in the 16 example projects.
See the [Learning Path](../start/learning-path.md) and
[Building & Verification](../project/building.md#building-all-examples).

## Claim work and update counts

Use a set to claim one job, then count it in a dictionary. Each operation
is atomic on its own collection. The snapshot preserves the earlier job
list after a worker claims the item.

```pascal
program AtomicJobs;

{$mode objfpc}{$H+}

uses
  ThreadSafeCollections.Interfaces, ThreadSafeCollections.Dictionary,
  ThreadSafeCollections.HashSet;

type
  TCounts = specialize TThreadSafeDictionary<string, Integer>;
  TView = specialize TReadOnlySnapshot<string>;

function Increment(const Current: Integer): Integer;
begin
  Result := Current + 1;
end;

var
  Counts: TCounts;
  Jobs: TThreadSafeHashSetString;
  Pending: TView;
  Job: string;
  Total: Integer;
begin
  Counts := TCounts.Create;
  Jobs := TThreadSafeHashSetString.Create;
  try
    if Jobs.Toggle('backup') then WriteLn('queued');
    Pending := TView.Create(Jobs.ToArray);
    if Jobs.TryTake(Job) then
    begin
      WriteLn(Counts.GetOrAdd(Job, 1));
      WriteLn(Counts.AddOrUpdate(Job, 1, @Increment));
      if Counts.TryUpdate(Job, 3, 2) then WriteLn('updated');
      if Counts.TryRemove(Job, Total) then WriteLn(Total);
    end;
    WriteLn('snapshot: ', Pending[0]);
  finally
    Jobs.Free;
    Counts.Free;
  end;
end.
```

```output
queued
1
2
updated
3
snapshot: backup
```

[Source program](../../examples/documentation/AtomicJobs.pas) ·
[Atomicity and retry rules](thread-safety-and-iteration.md#atomic-workflows)

## Claim jobs from a striped set

For a worker that needs an exact number of jobs, see the
[batch recipe](atomic-batches.md#run-it) and its
[runnable program](../../examples/documentation/ClaimBatch.pas).

Hold a token to add a job and inspect the exact size together. The loop
then visits a snapshot. Only the worker whose removal succeeds has
claimed that job. Keep the interface alive while using the concrete object.

```pascal
program StripedJobs;

{$mode objfpc}{$H+}

uses
  ThreadSafeCollections.Interfaces, ThreadSafeCollections.HashSet;

var
  Jobs: TStripedHashSetString;
  Shared: specialize IThreadSafeHashSet<string>;
  Token: ILockToken;
  Job: string;
  Visited: Integer;
begin
  Jobs := TStripedHashSetString.Create;
  Shared := Jobs;
  Shared.AddRange(['build', 'test', 'build']);
  Token := Shared.Lock;
  try
    Shared.Add('publish');
    WriteLn('queued: ', Shared.Count);
  finally
    Token.Release;
  end;

  Visited := 0;
  for Job in Jobs do
    if Shared.Remove(Job) then Inc(Visited);
  WriteLn('claimed: ', Visited);
  WriteLn('remaining: ', Shared.Count);
end.
```

```output
queued: 3
claimed: 3
remaining: 0
```

[Source program](../../examples/documentation/StripedJobs.pas) ·
[Locking and callback requirements](hash-set.md#striped-sets)
