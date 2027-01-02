program Contention;
{$mode objfpc}{$H+}
uses cthreads, Classes, SysUtils, Linux, BaseUnix, SyncObjs,
  ThreadSafeCollections.Deque, ThreadSafeCollections.Dictionary;

const
  KeyCount = 8192;
  Calls = 32768;
  Total = 262144;
type
  TItem = {$ifdef Words}AnsiString{$else}Integer{$endif};
  TQueue = specialize TThreadSafeDeque<TItem>;
  TItems = specialize TArray<TItem>;
  TMap = specialize {$ifdef Striped}TStripedDictionary{$else}TThreadSafeDictionary{$endif}<TItem,Integer>;
  TWorker = class(TThread)
    Id, Used: Integer;
    Stop: Int64;
    Samples: array of Int64;
    Received: TItems;
    procedure Execute; override;
    procedure RunMap;
    procedure RunQueue;
  end;
var
  Source: TItems;
  Q: TQueue;
  Dict: TMap;
  Gate: TEvent;
  Workers, Batch, Reads, Ready, Done, Share: Integer;
  Hot: Boolean;

function ClockNs: Int64;
var T: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC,@T) <> 0 then Halt(2);
  Result := T.tv_sec*1000000000 + T.tv_nsec;
end;

function Item(I: Integer): TItem;
begin
  Result := {$ifdef Words}IntToStr(I){$else}I{$endif};
end;

procedure TWorker.RunMap;
var I, K, V: Integer;
    State: LongWord;
    Tick: Int64;
begin
  State := 12345 + Id*7919;
  for I := 0 to Calls-1 do
  begin
    State := (QWord(State)*1664525+1013904223) and $FFFFFFFF;
    K := State shr 19;
    if Hot and (State mod 10 < 9) then K := 0;
    if I mod 32 = 0 then Tick := ClockNs;
    if (State shr 8) mod 100 < Reads then
    begin
      if not Dict.TryGetValue(Source[K],V) or (V<>K) then Halt(3);
    end
    else Dict.AddOrSetValue(Source[K],K);
    if I mod 32 = 0 then
    begin
      Samples[Used] := ClockNs-Tick;
      Inc(Used);
    end;
  end;
end;

procedure TWorker.RunQueue;
var I, J, N: Integer;
    A: TItems;
    Tick: Int64;
begin
  I := 0;
  while I < Share do
  begin
    if (Workers=1) or (Id mod 2=0) then
    begin
      Tick := ClockNs;
      Q.PushRangeBack(Source[Id div 2 * Share + I..Id div 2 * Share + I + Batch - 1]);
      Samples[Used] := ClockNs-Tick;
      Inc(Used);
    end;
    if (Workers=1) or (Id mod 2=1) then
    begin
      repeat
        Tick := ClockNs;
        N := Q.PopFrontUpTo(Batch,A);
        if N=0 then Sleep(0);
      until N<>0;
      Samples[Used] := ClockNs-Tick;
      Inc(Used);
      if N<>Batch then Halt(4);
      for J := 0 to N-1 do Received[I+J] := A[J];
    end;
    Inc(I,Batch);
  end;
end;

procedure TWorker.Execute;
begin
  InterlockedIncrement(Ready);
  if Gate.WaitFor(60000) <> wrSignaled then Halt(5);
  if Batch=0 then RunMap else RunQueue;
  Stop := ClockNs;
  InterlockedIncrement(Done);
end;

var
  Pool: array of TWorker;
  Seen: array of Boolean;
  I,J,K,V: Integer;
  First, Last: Int64;
begin
  Workers := StrToInt(ParamStr(1));
  Batch := StrToInt(ParamStr(2));
  Reads := StrToInt(ParamStr(3));
  Hot := ParamStr(4)='hot';
  if not (Workers in [1,2,4,8,16]) or not (Batch in [0,8,64]) then Halt(6);
  Gate := TEvent.Create(nil,True,False,'');
  if Batch=0 then
  begin
    Dict := TMap.Create(KeyCount*2);
    SetLength(Source,KeyCount);
    for I := 0 to High(Source) do
    begin
      Source[I] := Item(I);
      Dict.AddOrSetValue(Source[I],I);
    end;
  end
  else
  begin
    Q := TQueue.Create(Total);
    SetLength(Source,Total);
    for I := 0 to High(Source) do Source[I] := Item(I);
    Share := Total;
    if Workers>1 then Share := Total div (Workers div 2);
  end;
  SetLength(Pool,Workers);
  for I := 0 to Workers-1 do
  begin
    Pool[I] := TWorker.Create(True);
    Pool[I].Id := I;
    if Batch=0 then SetLength(Pool[I].Samples,Calls div 32)
    else
    begin
      SetLength(Pool[I].Samples,2*Share div Batch);
      if (Workers=1) or Odd(I) then SetLength(Pool[I].Received,Share);
    end;
    Pool[I].Start;
  end;
  while InterlockedCompareExchange(Ready,0,0)<>Workers do Sleep(1);
  First := ClockNs;
  Gate.SetEvent;
  while InterlockedCompareExchange(Done,0,0)<>Workers do Sleep(1);
  Last := First;
  SetLength(Seen,Total);
  for I := 0 to Workers-1 do
  with Pool[I] do
  begin
    WaitFor;
    if Stop>Last then Last := Stop;
    for J := 0 to High(Received) do
    begin
      K := {$ifdef Words}StrToInt(Received[J]){$else}Received[J]{$endif};
      if (K<0) or (K>=Total) or Seen[K] then Halt(7);
      Seen[K] := True;
      if (J mod Batch)<>(K mod Batch) then Halt(8);
      if (J mod Batch<>0) and (Received[J-1]<>Source[K-1]) then Halt(9);
    end;
    for J := 0 to Used-1 do Write(Samples[J],' ');
    WriteLn;
    Free;
  end;
  if Batch=0 then
  begin
    if Dict.Count<>KeyCount then Halt(10);
    for I := 0 to KeyCount-1 do
      if not Dict.TryGetValue(Source[I],V) or (V<>I) then Halt(11);
  end
  else
  begin
    if Q.Count<>0 then Halt(12);
    for I := 0 to High(Seen) do if not Seen[I] then Halt(13);
  end;
  WriteLn(Last-First);
  Dict.Free;
  Q.Free;
  Gate.Free;
end.
