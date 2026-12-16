program PublicApi;

{$mode objfpc}{$H+}{$J-}

{ An ordinary caller of the frozen API. Keep this source compatible with
  v0.9.0. Use interfaces for ownership and concrete references for iteration. }
uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils, Generics.Collections, Generics.Defaults, HashFunctions,
  ThreadSafeCollections.Interfaces, ThreadSafeCollections.Dictionary,
  ThreadSafeCollections.HashSet, ThreadSafeCollections.List, ThreadSafeCollections.Deque;

type
  TNumbers = specialize TThreadSafeList<Integer>;
  TQueue = specialize TThreadSafeDeque<Integer>;
  TLookup = specialize TThreadSafeDictionary<string, Integer>;
  TNames = specialize TThreadSafeHashSet<string>;

procedure Check(Condition: Boolean; const Operation: string);
begin
  if not Condition then
    raise Exception.Create('Public API check failed for ' + Operation);
end;

procedure CheckSequences;
var
  Numbers: TNumbers;
  List: specialize IThreadSafeList<Integer>;
  Queue: TQueue;
  Deque: specialize IThreadSafeDeque<Integer>;
  Token: ILockToken;
  Item, Sum: Integer;
  CopyOfQueue: array[0..2] of Integer;
begin
  Numbers := TNumbers.Create(@IntegerComparer, 4);
  List := Numbers;
  Token := List.Lock;
  List.AddRange([3, 1, 2]);
  List.Sort;
  Check((List[0] = 1) and (List.LastIndexOf(3) = 2), 'list sort and indexer');
  Token.Release;
  Token := nil;
  Sum := 0;
  for Item in Numbers do
    Inc(Sum, Item);
  Check(Sum = 6, 'list iteration');

  Queue := TQueue.Create;
  Deque := Queue;
  Deque.PushRangeBack(List.ToArray);
  Queue.CopyTo(CopyOfQueue);
  Check((CopyOfQueue[0] = 1) and (CopyOfQueue[2] = 3), 'concrete deque copy');
  Check(Deque.TryPopFront(Item) and (Item = 1), 'deque pop');
  Sum := 0;
  for Item in Queue do
    Inc(Sum, Item);
  Check(Sum = 5, 'deque iteration');
end;

procedure CheckAssociative;
var
  Lookup: TLookup;
  Dict: specialize IThreadSafeDictionary<string, Integer>;
  Pairs: specialize TPairArray<string, Integer>;
  Pair: specialize TPair<string, Integer>;
  Names: TNames;
  First, Second: specialize IThreadSafeHashSet<string>;
  Equal: specialize THashSetEqualityComparer<string>;
  Name: string;
  Total: Integer;
begin
  Lookup := TLookup.Create(8, @StringHash, @StringEquals);
  Dict := Lookup;
  Dict['one'] := 1;
  Check(Dict.TryAdd('two', 2), 'dictionary insert');
  Pairs := Dict.ToArray;
  Dict.Clear;
  Dict.AddRange(Pairs);
  Total := 0;
  for Pair in Lookup do
    Inc(Total, Pair.Value);
  Check((Total = 3) and (Dict['one'] = 1), 'dictionary snapshot');

  Equal := @StringEquals;
  Names := TNames.Create(Equal, @StringHash);
  First := Names;
  Second := TThreadSafeHashSetString.Create(@StringHash);
  First.AddRange(Dict.GetKeys);
  Second.AddRange(First);
  Check(First.SetEquals(Second), 'set equality');
  Total := 0;
  for Name in Names do
    Inc(Total, Dict[Name]);
  Check(Total = 3, 'set iteration');
end;

var
  Key: Int64;
  Bytes: array[0..2] of AnsiChar = ('a', 'b', 'c');
begin
  CheckSequences;
  CheckAssociative;
  Key := -17;
  Check(DefaultHash(Key) = DefaultHash(Key, SizeOf(Key)), 'typed hash');
  Check(DefaultHash(Bytes, SizeOf(Bytes)) = FNV1aHash('abc'), 'buffer hash');
  WriteLn('Public API consumer passed.');
end.
