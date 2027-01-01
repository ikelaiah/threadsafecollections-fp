program Drain;
{$mode objfpc}{$H+}
uses SysUtils, Linux, BaseUnix, ThreadSafeCollections.Interfaces, ThreadSafeCollections.Deque;
type
  TItem = {$ifdef Words}AnsiString{$else}Integer{$endif};
  TQueue = specialize TThreadSafeDeque<TItem>;
  TItems = specialize TArray<TItem>;
const Total = 65541;
var
  Source: TItems;
  Back: Boolean;
  Trial,Limit,I: Integer;

function ClockNs: Int64;
var T: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC,@T)<>0 then Halt(1);
  Result := T.tv_sec*1000000000+T.tv_nsec;
end;

function Take(Q: TQueue; Native: Boolean; out Items: TItems): Integer;
var Token: ILockToken;
begin
  if Native then
  begin
    if Back then Exit(Q.PopBackUpTo(Limit,Items));
    Exit(Q.PopFrontUpTo(Limit,Items));
  end;
  Token := Q.Lock;
  Result := Q.Count;
  if Result>Limit then Result := Limit;
  if Back then
  begin
    if not Q.TryPopBackBatch(Result,Items) then Halt(2);
  end
  else if not Q.TryPopFrontBatch(Result,Items) then Halt(3);
end;

procedure Measure(Native: Boolean);
var
  Q: TQueue;
  Items: TItems;
  N,J,Used,Index: Integer;
  Start,Elapsed: Int64;
begin
  Q := TQueue.Create;
  try
    Q.PushRangeBack(Source);
    Used := 0;
    Start := ClockNs;
    repeat
      N := Take(Q,Native,Items);
      if (N<>Length(Items)) or (N>Limit) then Halt(4);
      for J := 0 to N-1 do
      begin
        if Back then Index := Total-1-Used else Index := Used;
        if Items[J]<>Source[Index] then Halt(5);
        Inc(Used);
      end;
    until N=0;
    Elapsed := ClockNs-Start;
    if (Used<>Total) or not Q.IsEmpty then Halt(6);
    WriteLn({$ifdef Words}'string'{$else}'integer'{$endif},',',Limit,',',Ord(Back),',',Trial,',',Ord(Native),',',Elapsed);
  finally
    Q.Free;
  end;
end;

begin
  SetLength(Source,Total);
  for I := 0 to Total-1 do
    Source[I] := {$ifdef Words}'job-'+IntToStr(I){$else}I{$endif};
  for Back := False to True do
    for Limit in [1,8,32,128] do
      for Trial := 0 to 16 do
      begin
        Measure(Odd(Trial));
        Measure(not Odd(Trial));
      end;
end.
