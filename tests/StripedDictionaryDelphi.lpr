program StripedDictionaryDelphi;
{$mode delphi}{$H+}
uses ThreadSafeCollections.Dictionary, ThreadSafeCollections.Interfaces;

var
  D: TStripedDictionary<string, Integer>;
  Shared: IThreadSafeDictionary<string, Integer>;
  V: Integer;
begin
  D := TStripedDictionary<string, Integer>.Create(64, 8);
  Shared := D;
  if D.GetOrAdd('key', 1) <> 1 then Halt(1);
  if not D.TryUpdate('key', 2, 1) then Halt(2);
  if Shared['key'] <> 2 then Halt(3);
  if not D.TryRemove('key', V) or (V <> 2) then Halt(4);
  if not D.IsEmpty or D.HasAtLeast(1) then Halt(6);
  if Shared.Count <> 0 then Halt(5);
end.
