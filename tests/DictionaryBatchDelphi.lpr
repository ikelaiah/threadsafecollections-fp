program DictionaryBatchDelphi;
{$mode delphi}{$H+}
uses ThreadSafeCollections.Interfaces, ThreadSafeCollections.Dictionary;

var
  D: TThreadSafeDictionary<Integer,string>;
  R: TStripedDictionary<Integer,string>;
  Values: TValueArray<string>;
  I: Integer;
begin
  D := TThreadSafeDictionary<Integer,string>.Create;
  R := TStripedDictionary<Integer,string>.Create;
  try
    for I := 1 to 3 do
    begin
      D.Add(I,'item');
      R.Add(I,'item');
    end;
    if not D.TryGetValues([1,1],Values) or (Values[1]<>'item') then Halt(1);
    if R.TryGetValues([1,4],Values) or (Length(Values)<>0) then Halt(2);
    if not D.TryRemoveBatch([1,3],Values) or (Length(Values)<>2) then Halt(3);
    if not R.TryRemoveBatch([3,1],Values) or (Values[0]<>'item') then Halt(4);
    if D.RemoveRange([1,2])<>1 then Halt(5);
    if R.RemoveRange([2,2])<>1 then Halt(6);
  finally
    R.Free;
    D.Free;
  end;
end.
