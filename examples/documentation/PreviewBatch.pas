program PreviewBatch;
{$mode objfpc}{$H+}
uses SysUtils, ThreadSafeCollections.Deque;
type
  TJobs = specialize TThreadSafeDeque<string>;
var
  Q: TJobs;
  Items: specialize TArray<string>;
begin
  Q := TJobs.Create;
  try
    Q.PushRangeBack(['build','test','publish']);
    if Q.TryPeekFrontBatch(2,Items) then WriteLn('front: ',Items[0],' ',Items[1]);
    if Q.TryPeekBackBatch(2,Items) then WriteLn('back: ',Items[0],' ',Items[1]);
    WriteLn('available: ',Q.Count);
    if Q.TryPopFrontBatch(2,Items) then WriteLn('claimed: ',Items[0],' ',Items[1]);
  finally
    Q.Free;
  end;
end.
