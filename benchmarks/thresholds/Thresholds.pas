program Thresholds;
{$mode objfpc}{$H+}
uses cthreads, Classes, SysUtils, Linux, BaseUnix, SyncObjs,
  ThreadSafeCollections.Dictionary, ThreadSafeCollections.HashSet;

const
  Queries = 40000;
type
  TMap = specialize TStripedDictionary<Integer,Integer>;
  TCase = (NonEmpty, SmallBatch, HalfFull, TooFew, Empty);
  TReader = class(TThread)
    Finish: Int64;
    procedure Execute; override;
  end;
var
  D: TMap;
  S: TStripedHashSetInteger;
  Gate: TEvent;
  Scenario: TCase;
  Workers, Ready, Minimum, Size: Integer;
  IsMap: Boolean;

function ClockNs: Int64;
var T: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC,@T) <> 0 then Halt(2);
  Result := T.tv_sec * 1000000000 + T.tv_nsec;
end;

procedure TReader.Execute;
var I: Integer;
    Enough: Boolean;
begin
  InterlockedIncrement(Ready);
  if Gate.WaitFor(30000) <> wrSignaled then Halt(3);
  for I := 1 to Queries div Workers do
  begin
    if IsMap then
    begin
      {$ifdef Threshold}
      if Minimum = 1 then Enough := not D.IsEmpty
      else Enough := D.HasAtLeast(Minimum);
      {$else}
      Enough := D.Count >= Minimum;
      {$endif}
    end
    else if Minimum = 1 then Enough := not S.IsEmpty
    else
      {$ifdef Threshold}
      Enough := S.HasAtLeast(Minimum);
      {$else}
      Enough := S.Count >= Minimum;
      {$endif}
    if Enough <> (Size >= Minimum) then Halt(4);
  end;
  Finish := ClockNs;
end;

procedure Measure;
var Pool: array[0..3] of TReader;
    Start, Last: Int64;
    I: Integer;
begin
  Size := 4096;
  case Scenario of
    NonEmpty: Minimum := 1;
    SmallBatch: Minimum := 32;
    HalfFull: Minimum := 2048;
    TooFew: Minimum := 4097;
    Empty: begin Size := 0; Minimum := 1; end;
  end;
  D := TMap.Create;
  S := TStripedHashSetInteger.Create;
  for I := 0 to Size - 1 do
    if IsMap then D.Add(I,I) else S.Add(I);
  Ready := 0;
  Gate.ResetEvent;
  for I := 0 to Workers - 1 do
    Pool[I] := TReader.Create(False);
  while InterlockedCompareExchange(Ready,0,0) <> Workers do Sleep(1);
  Start := ClockNs;
  Gate.SetEvent;
  Last := Start;
  for I := 0 to Workers - 1 do
  begin
    while not Pool[I].Finished do Sleep(1);
    Pool[I].WaitFor;
    if Assigned(Pool[I].FatalException) or (Pool[I].Finish <= Start) then Halt(5);
    if Pool[I].Finish > Last then Last := Pool[I].Finish;
    Pool[I].Free;
  end;
  if D.Count + S.Count <> Size then Halt(6);
  if IsMap then Write('Dictionary,') else Write('HashSet,');
  WriteLn(Scenario,',',Workers,',',Last-Start);
  D.Free;
  S.Free;
end;

begin
  Gate := TEvent.Create(nil,True,False,'');
  for IsMap := False to True do
    for Scenario := Low(TCase) to High(TCase) do
      for Workers in [1,4] do Measure;
  Gate.Free;
end.
