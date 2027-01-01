program PeekDelphi;
{$mode delphi}{$H+}
uses SysUtils, ThreadSafeCollections.Deque;
var
  Q: TThreadSafeDeque<Integer>;
  A: TArray<Integer>;
begin
  Q := TThreadSafeDeque<Integer>.Create;
  try
    Q.PushRangeBack([1,2,3]);
    if not Q.TryPeekFrontBatch(2,A) or (A[1]<>2) then Halt(1);
    if not Q.TryPeekBackBatch(2,A) or (A[0]<>3) then Halt(2);
    if Q.Count<>3 then Halt(3);
  finally
    Q.Free;
  end;
end.
