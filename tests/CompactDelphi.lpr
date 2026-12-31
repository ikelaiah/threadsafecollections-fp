program CompactDelphi;
{$mode delphi}{$H+}
uses ThreadSafeCollections.Deque, ThreadSafeCollections.Dictionary,
  ThreadSafeCollections.HashSet;

var
  Q: TThreadSafeDeque<string>;
  D: TThreadSafeDictionary<Integer,string>;
  R: TStripedDictionary<Integer,string>;
  S: TThreadSafeHashSetString;
  P: TStripedHashSetString;
begin
  Q := TThreadSafeDeque<string>.Create;
  D := TThreadSafeDictionary<Integer,string>.Create;
  R := TStripedDictionary<Integer,string>.Create;
  S := TThreadSafeHashSetString.Create;
  P := TStripedHashSetString.Create;
  try
    Q.PushBack('one');
    D.Add(1,'one');
    R.Add(1,'one');
    S.Add('one');
    P.Add('one');
    Q.TrimExcess;
    D.Compact;
    R.Compact;
    S.Compact;
    P.Compact;
    if (Q.Capacity<>4) or (Q.PopFront<>'one') then Halt(1);
    if (D[1]<>'one') or (R[1]<>'one') then Halt(2);
    if not S.Contains('one') or not P.Contains('one') then Halt(3);
  finally
    P.Free;
    S.Free;
    R.Free;
    D.Free;
    Q.Free;
  end;
end.
