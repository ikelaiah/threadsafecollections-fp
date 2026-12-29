program BatchReady;
{$mode objfpc}{$H+}
uses ThreadSafeCollections.Dictionary, ThreadSafeCollections.HashSet;

type
  TJobs = specialize TStripedDictionary<Integer,string>;
var
  Jobs: TJobs;
  Seen: TStripedHashSetInteger;
  Job: string;
begin
  Jobs := TJobs.Create;
  Seen := TStripedHashSetInteger.Create;
  try
    Jobs.Add(1,'build');
    Jobs.Add(2,'test');
    if Jobs.HasAtLeast(2) then WriteLn('batch ready');
    // Another worker could take job 1 after the size check.
    if Jobs.TryRemove(1,Job) then
    begin
      WriteLn('claimed ',Job);
      Seen.Add(1);
    end;
    if Seen.HasAtLeast(1) and not Jobs.IsEmpty then WriteLn('more jobs');
  finally
    Seen.Free;
    Jobs.Free;
  end;
end.
