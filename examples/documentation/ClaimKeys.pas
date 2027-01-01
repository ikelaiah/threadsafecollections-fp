program ClaimKeys;
{$mode objfpc}{$H+}

uses ThreadSafeCollections.Interfaces, ThreadSafeCollections.Dictionary;

type
  TJobs = specialize TStripedDictionary<Integer,string>;
var
  Jobs: TJobs;
  Values: specialize TValueArray<string>;
begin
  Jobs := TJobs.Create;
  try
    Jobs.Add(1,'compile');
    Jobs.Add(2,'test');
    Jobs.Add(3,'archive');
    if Jobs.TryGetValues([2,1,2],Values) then
      WriteLn('preview: ',Values[0],' ',Values[1],' ',Values[2]);
    if not Jobs.TryRemoveBatch([1,4],Values) then
      WriteLn('still available: ',Jobs.Count);
    if Jobs.TryRemoveBatch([1,2],Values) then
      WriteLn('claimed: ',Values[0],' ',Values[1]);
    WriteLn('cleaned up: ',Jobs.RemoveRange([1,3,3]));
  finally
    Jobs.Free;
  end;
end.
