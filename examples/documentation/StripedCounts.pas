program StripedCounts;
{$mode objfpc}{$H+}

uses ThreadSafeCollections.Dictionary, ThreadSafeCollections.Interfaces;

type
  TCounters = specialize TStripedDictionary<string,Integer>;
  ICounts = specialize IThreadSafeDictionary<string,Integer>;

function Increment(const Current: Integer): Integer;
begin
  Result := Current + 1;
end;

var
  Counters: TCounters;
  Shared: ICounts;
  Total: Integer;
begin
  Counters := TCounters.Create(256, 16);
  Shared := Counters; // The interface keeps the instance alive.
  Counters.AddOrUpdate('build', 1, @Increment);
  Counters.AddOrUpdate('build', 1, @Increment);
  Shared.Add('test', 1);
  WriteLn('keys: ', Shared.Count);
  if Counters.TryRemove('build', Total) then
    WriteLn('builds: ', Total);
  WriteLn('tests: ', Shared['test']);
end.
