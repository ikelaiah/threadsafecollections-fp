program ClaimBatch;
{$mode objfpc}{$H+}
uses SysUtils, ThreadSafeCollections.Deque, ThreadSafeCollections.HashSet;

type
  TQueue = specialize TThreadSafeDeque<string>;
var
  Queue: TQueue;
  Jobs: TStripedHashSetInteger;
  Names: specialize TArray<string>;
  Ids: specialize TArray<Integer>;
  Name: string;
begin
  Queue := TQueue.Create;
  Jobs := TStripedHashSetInteger.Create;
  try
    Queue.PushRangeBack(['build','test','publish']);
    if Queue.TryPopFrontBatch(2,Names) then
      for Name in Names do WriteLn(Name);
    if not Queue.TryPopBackBatch(2,Names) then
      WriteLn('remaining: ',Queue.Count);

    Jobs.Add(41);
    Jobs.Add(42);
    // Set order is unspecified. Process only a successful claim.
    if Jobs.TryTakeBatch(2,Ids) then WriteLn('claimed: ',Length(Ids));
  finally
    Jobs.Free;
    Queue.Free;
  end;
end.
