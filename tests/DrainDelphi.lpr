program DrainDelphi;
{$mode delphi}{$H+}
uses SysUtils, ThreadSafeCollections.Deque;
var
  Q: TThreadSafeDeque<string>;
  A: TArray<string>;
begin
  Q := TThreadSafeDeque<string>.Create;
  try
    Q.PushRangeBack(['a','b','c']);
    if (Q.PopBackUpTo(2,A)<>2) or (A[1]<>'b') then Halt(1);
    if (Q.PopFrontUpTo(2,A)<>1) or (A[0]<>'a') then Halt(2);
    if (Q.PopFrontUpTo(2,A)<>0) or (Length(A)<>0) then Halt(3);
  finally
    Q.Free;
  end;
end.
