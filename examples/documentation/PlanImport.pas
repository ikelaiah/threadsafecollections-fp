program PlanImport;
{$mode objfpc}{$H+}

uses ThreadSafeCollections.Interfaces, ThreadSafeCollections.Dictionary,
  ThreadSafeCollections.HashSet, ThreadSafeCollections.Deque;

type
  TJobs = specialize TStripedDictionary<Integer,string>;
  TQueue = specialize TThreadSafeDeque<Integer>;
var
  Jobs: TJobs;
  Pending: TThreadSafeHashSetInteger;
  Queue: TQueue;
  I, Total: Integer;
begin
  Jobs := TJobs.Create;
  Pending := TThreadSafeHashSetInteger.Create;
  Queue := TQueue.Create;
  try
    Jobs.Add(0,'first');
    Pending.Add(0);
    Queue.PushBack(0);
    // The import header announces 767 more rows. Include the existing job.
    Total := Queue.Count + 767;
    Jobs.EnsureCapacity(Total);
    Pending.EnsureCapacity(Total);
    Queue.EnsureCapacity(Total);
    for I := 1 to Total-1 do
    begin
      Jobs.Add(I,'import');
      Pending.Add(I);
      Queue.PushBack(I);
    end;
    WriteLn('jobs: ',Jobs.Count);
    WriteLn('pending: ',Pending.Count);
    WriteLn('queue slots: ',Queue.Capacity);
    WriteLn('single-table bucket target: ',BucketsForEntries(Total));
    WriteLn('first job: ',Jobs[Queue.PopFront]);
  finally
    Queue.Free;
    Pending.Free;
    Jobs.Free;
  end;
end.
