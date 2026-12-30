program BatchDelphi;
{$mode delphi}{$H+}
uses SysUtils, ThreadSafeCollections.Deque, ThreadSafeCollections.HashSet;

var
  Q: TThreadSafeDeque<Integer>;
  S: TThreadSafeHashSetInteger;
  R: TStripedHashSetInteger;
  A: TArray<Integer>;
begin
  Q := TThreadSafeDeque<Integer>.Create;
  S := TThreadSafeHashSetInteger.Create;
  R := TStripedHashSetInteger.Create;
  try
    Q.PushRangeBack([1,2,3]);
    if not Q.TryPopBackBatch(2,A) or (A[0]<>3) or (A[1]<>2) then Halt(1);
    if not Q.TryPopFrontBatch(1,A) or (A[0]<>1) then Halt(2);
    S.Add(4);
    R.Add(5);
    if not S.TryTakeBatch(1,A) or (A[0]<>4) then Halt(3);
    if not R.TryTakeBatch(1,A) or (A[0]<>5) then Halt(4);
  finally
    R.Free;
    S.Free;
    Q.Free;
  end;
end.
