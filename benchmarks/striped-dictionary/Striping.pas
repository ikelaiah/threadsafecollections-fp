program Striping;
{$mode objfpc}{$H+}
uses cthreads, Classes, SysUtils, Linux, BaseUnix, SyncObjs,
  ThreadSafeCollections.Dictionary;

const
  N = 40000;
type
  TKey = {$ifdef StringKeys}AnsiString{$else}Integer{$endif};
  {$ifdef Striped}
  TMap = specialize TStripedDictionary<TKey,Integer>;
  {$else}
  TMap = specialize TThreadSafeDictionary<TKey,Integer>;
  {$endif}
  TJob = (Hit, Mixed, InsertNew, Increment, HotKey, ExactCount);
  TWorker = class(TThread)
    Id: Integer;
    EndTime: Int64;
    procedure Execute; override;
  end;
var
  Map: TMap;
  Gate: TEvent;
  Keys, Queries: array[0..N-1] of TKey;
  Order: array[0..N-1] of Integer;
  Job: TJob;
  Ready, Workers, Trial, Stripes: Integer;

function ClockNs: Int64;
var T: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC,@T) <> 0 then Halt(2);
  Result := T.tv_sec * 1000000000 + T.tv_nsec
end;

function PlusOne(const V: Integer): Integer;
begin
  Result := V+1;
end;

procedure NewMap;
begin
  {$ifdef Striped}
  Map := TMap.Create(256, Stripes);
  {$else}
  Map := TMap.Create(256);
  {$endif}
end;

procedure Fill;
var I: Integer;
begin
  for I := 0 to N-1 do Map.Add(Keys[I],I);
end;

procedure CheckValue(K,Expected: Integer);
var V: Integer;
begin
  if not Map.TryGetValue(Queries[K],V) or (V<>Expected) then Halt(3);
end;

procedure TWorker.Execute;
var I,K: Integer;
begin
  InterlockedIncrement(Ready);
  if Gate.WaitFor(INFINITE)<>wrSignaled then Exit;
  for I := Id*(N div Workers) to (Id+1)*(N div Workers)-1 do
  begin
    K := Order[I];
    case Job of
      Hit: CheckValue(K,K);
      Mixed:
        case I mod 4 of
          0: Map.AddOrSetValue(Queries[K],-K-1);
          1: if not Map.Remove(Queries[K]) then Halt(4);
          else CheckValue(K,K);
        end;
      InsertNew: Map.Add(Keys[K],K);
      Increment: if Map.AddOrUpdate(Queries[K],1,@PlusOne)<>K+1 then Halt(5);
      HotKey: Map.AddOrUpdate(Queries[0],1,@PlusOne);
      ExactCount: if Map.Count<>N then Halt(6);
    end;
  end;
  EndTime := ClockNs;
end;

procedure Verify;
var I,K,V: Integer;
begin
  if Map.Count<>N-Ord(Job=Mixed)*(N div 4) then Halt(7);
  for I := 0 to N-1 do
  begin
    K := Order[I];
    if (Job=Mixed) and (I mod 4=1) then
    begin
      if Map.TryGetValue(Queries[K],V) then Halt(8);
    end
    else if (Job=Mixed) and (I mod 4=0) then CheckValue(K,-K-1)
    else if Job=Increment then CheckValue(K,K+1)
    else if (Job=HotKey) and (K=0) then CheckValue(0,N)
    else CheckValue(K,K);
  end;
end;

procedure Measure;
var Pool: array[0..7] of TWorker;
    Start,Last,First: Int64;
    I: Integer;
begin
  NewMap;
  if Job<>InsertNew then Fill;
  Ready := 0;
  Gate.ResetEvent;
  for I := 0 to Workers-1 do
  begin
    Pool[I] := TWorker.Create(True);
    Pool[I].Id := I;
    Pool[I].Start;
  end;
  while InterlockedCompareExchange(Ready,0,0)<>Workers do Sleep(1);
  Start := ClockNs;
  Gate.SetEvent;
  Last := Start;
  First := High(Int64);
  for I := 0 to Workers-1 do
  begin
    while not Pool[I].Finished do Sleep(1);
    Pool[I].WaitFor;
    if Assigned(Pool[I].FatalException) or (Pool[I].EndTime<=Start) then Halt(9);
    if Pool[I].EndTime>Last then Last := Pool[I].EndTime;
    if Pool[I].EndTime<First then First := Pool[I].EndTime;
    Pool[I].Free;
  end;
  Verify;
  WriteLn(Job,',',Workers,',',Last-Start,',',Last-First,',,');
  Map.Free;
end;

procedure Memory;
var Base,Empty,Full: Int64;
begin
  NewMap;
  Map.Add(Keys[0],0);
  Map.Free;
  Base := GetFPCHeapStatus.CurrHeapUsed;
  NewMap;
  Empty := GetFPCHeapStatus.CurrHeapUsed;
  Fill;
  Full := GetFPCHeapStatus.CurrHeapUsed;
  Writeln('Heap,0,,,',Empty-Base,',',Full-Base);
  Map.Free;
end;

var I,J,T,Step: Integer;
begin
  Trial := StrToInt(ParamStr(1));
  Stripes := StrToInt(ParamStr(2));
  Gate := TEvent.Create(nil,True,False,'');
  RandSeed := 137+Trial;
  for I := 0 to N-1 do
  begin
    {$ifdef StringKeys}
    Keys[I] := 'key-'+IntToStr(N+I);
    Queries[I] := 'key-'+IntToStr(N+I);
    if Pointer(Keys[I])=Pointer(Queries[I]) then Halt(10);
    {$else}
    Keys[I] := I;
    Queries[I] := I;
    {$endif}
    Order[I] := I;
  end;
  for I := N-1 downto 1 do
  begin
    J := Random(I+1);
    T := Order[I]; Order[I] := Order[J]; Order[J] := T;
  end;
  Memory;
  for Step := 0 to 2 do
  begin
    case (Trial+Step) mod 3 of
      0: Workers := 1;
      1: Workers := 4;
      2: Workers := 8;
    end;
    for Job := Hit to ExactCount do Measure;
  end;
  Gate.Free;
end.
