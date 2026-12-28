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
