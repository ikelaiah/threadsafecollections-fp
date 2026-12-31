program AfterBurst;
{$mode objfpc}{$H+}

uses ThreadSafeCollections.Deque, ThreadSafeCollections.Dictionary,
  ThreadSafeCollections.HashSet;

type
  TQueue = specialize TThreadSafeDeque<Integer>;
  TMap = specialize TThreadSafeDictionary<Integer,Integer>;
var
  Q: TQueue;
  D: TMap;
  S: TStripedHashSetInteger;
  I: Integer;
begin
  Q := TQueue.Create;
  D := TMap.Create;
  S := TStripedHashSetInteger.Create;
  try
    for I := 1 to 8192 do
    begin
      Q.PushBack(I);
      D.Add(I,I);
      S.Add(I);
    end;
    for I := 1 to 8184 do
    begin
      Q.PopFront;
      D.Remove(I);
      S.Remove(I);
    end;

    // The burst is over. The remaining work will stay small.
    WriteLn('queue slots before: ',Q.Capacity);
    Q.TrimExcess;
    D.Compact;
    S.Compact;
    WriteLn('queue slots after: ',Q.Capacity);
    WriteLn('next job: ',Q.PeekFront);
    WriteLn('saved value: ',D[8192]);
    WriteLn('pending IDs: ',S.Count);
  finally
    S.Free;
    D.Free;
    Q.Free;
  end;
end.
