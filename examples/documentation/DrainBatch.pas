program DrainBatch;
{$mode objfpc}{$H+}
uses SysUtils, ThreadSafeCollections.Deque;
type
  TJobs = specialize TThreadSafeDeque<Integer>;
var
  Q: TJobs;
  Items: specialize TArray<Integer>;
  N,I: Integer;
begin
  Q := TJobs.Create;
  try
    Q.PushRangeBack([1,2,3,4,5]);
    // All producers have finished, so an empty result ends this loop.
    repeat
      N := Q.PopFrontUpTo(3,Items);
      if N=0 then Break;
      Write('batch');
      for I := 0 to N-1 do Write(' ',Items[I]);
      WriteLn;
    until False;
  finally
    Q.Free;
  end;
end.
