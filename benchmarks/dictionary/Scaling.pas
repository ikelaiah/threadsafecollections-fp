program Scaling;
{$mode objfpc}{$H+}
uses cthreads, Classes, SysUtils, Linux, BaseUnix, SyncObjs, fgl,
  Generics.Collections, ThreadSafeCollections.Dictionary;

const
  N = 100000;
  {$ifdef StringKeys}
  Kind = 'string';
  {$else}
  Kind = 'integer';
  {$endif}
type
  TKey = {$ifdef StringKeys}AnsiString{$else}Integer{$endif};
  TSafe = specialize TThreadSafeDictionary<TKey,Integer>;
  TNative = specialize TDictionary<TKey,Integer>;
  TSorted = specialize TFPGMap<TKey,Integer>;
  TMapKind = (DefaultMap, Adaptive, Locked, SortedFGL);
  TJob = (Hit, Mixed, InsertNew, Presized);
  TWorker = class(TThread)
    Id: Integer;
    EndTime: Int64;
    procedure Execute; override;
  end;
var
  Safe: TSafe;
  Native: TNative;
  Ordered: TSorted;
  Guard: TCriticalSection;
  Gate: TEvent;
  Keys, Queries: array[0..N-1] of TKey;
  Order: array[0..N-1] of Integer;
  Mode: TMapKind;
  Job: TJob;
  Ready, Workers, Trial: Integer;

function ClockNs: Int64;
var T: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC,@T) <> 0 then Halt(2);
  Result := T.tv_sec * 1000000000 + T.tv_nsec
end;

procedure NewMap(Reserve: Boolean);
begin
  case Mode of
    DefaultMap, Adaptive:
      if Reserve then Safe := TSafe.Create(2*N) else Safe := TSafe.Create;
    Locked: Native := TNative.Create;
    SortedFGL: begin
      Ordered := TSorted.Create;
      Ordered.Sorted := True
    end
  end;
  if Mode in [Locked,SortedFGL] then Guard := TCriticalSection.Create
end;

procedure FreeMap;
begin
  Safe.Free; Native.Free; Ordered.Free; Guard.Free
end;

procedure Put(const K: TKey; V: Integer; Replace: Boolean);
begin
  if Mode in [DefaultMap,Adaptive] then begin
    if Replace then Safe.AddOrSetValue(K,V) else Safe.Add(K,V);
    Exit
  end;
  Guard.Acquire;
  try
    if Mode = Locked then begin
      if Replace then Native.AddOrSetValue(K,V) else Native.Add(K,V)
    end else if Replace then Ordered.KeyData[K] := V else Ordered.Add(K,V)
  finally
    Guard.Release
  end
end;

function Lookup(const K: TKey; out V: Integer): Boolean;
var P: Integer;
begin
  if Mode in [DefaultMap,Adaptive] then Exit(Safe.TryGetValue(K,V));
  Guard.Acquire;
  try
    if Mode = Locked then Result := Native.TryGetValue(K,V)
    else begin
      Result := Ordered.Find(K,P);
      if Result then V := Ordered.Data[P]
    end
  finally
    Guard.Release
  end
end;

procedure Erase(const K: TKey);
begin
  if Mode in [DefaultMap,Adaptive] then begin
    if not Safe.Remove(K) then raise Exception.Create('Missing key');
    Exit
  end;
  Guard.Acquire;
  try
    if Mode = Locked then Native.Remove(K) else Ordered.Remove(K)
  finally
    Guard.Release
  end
end;

procedure Fill;
var I: Integer;
begin
  for I := 0 to N-1 do Put(Keys[I],I,False)
end;

procedure CheckValue(K,Expected: Integer);
var V: Integer;
begin
  if not Lookup(Queries[K],V) or (V<>Expected) then
    raise Exception.CreateFmt('Wrong value for %d',[K])
end;

// Each key appears exactly once, so no read races with a delete or update.
procedure TWorker.Execute;
var I,K: Integer;
begin
  InterlockedIncrement(Ready);
  if Gate.WaitFor(INFINITE)<>wrSignaled then Exit;
  for I := Id*(N div Workers) to (Id+1)*(N div Workers)-1 do begin
    K := Order[I];
    if Job in [InsertNew,Presized] then Put(Keys[K],K,False)
    else if (Job=Mixed) and (I mod 20=19) then Erase(Queries[K])
    else if (Job=Mixed) and (I mod 20=18) then Put(Queries[K],-K-1,True)
    else CheckValue(K,K)
  end;
  EndTime := ClockNs
end;

procedure Verify;
var I,K,V,Size: Integer;
begin
  case Mode of
    DefaultMap,Adaptive: Size := Safe.Count;
    Locked: Size := Native.Count;
    SortedFGL: Size := Ordered.Count
  end;
  if Size <> N-Ord(Job=Mixed)*(N div 20) then Halt(3);
  for I := 0 to N-1 do begin
    K := Order[I];
    if (Job=Mixed) and (I mod 20=19) then begin
      if Lookup(Queries[K],V) then Halt(4)
    end else if (Job=Mixed) and (I mod 20=18) then CheckValue(K,-K-1)
    else CheckValue(K,K)
  end
end;

procedure Measure;
var Pool: array[0..15] of TWorker;
    Start,Last: Int64;
    I: Integer;
begin
  NewMap(Job=Presized);
  if Job in [Hit,Mixed] then Fill;
  Ready := 0;
  Gate.ResetEvent;
  for I := 0 to Workers-1 do begin
    Pool[I] := TWorker.Create(True);
    Pool[I].Id := I;
    Pool[I].Start
  end;
  while InterlockedCompareExchange(Ready,0,0)<>Workers do Sleep(1);
  Start := ClockNs;
  Gate.SetEvent;
  Last := Start;
  for I := 0 to Workers-1 do begin
    while not Pool[I].Finished do Sleep(1);
    Pool[I].WaitFor;
    if Assigned(Pool[I].FatalException) then
      raise Exception.Create(Exception(Pool[I].FatalException).Message);
    if Pool[I].EndTime<=Start then Halt(5);
    if Pool[I].EndTime>Last then Last := Pool[I].EndTime;
    Pool[I].Free
  end;
  Verify;
  Writeln(Trial,',',Kind,',',Mode,',',Job,',',Workers,',',N,',',Last-Start,',,');
  Flush(Output);
  FreeMap
end;

procedure Memory;
var Base,Empty,Full: Int64;
begin
  NewMap(False);
  Put(Keys[0],0,False);
  FreeMap;
  Base := GetFPCHeapStatus.CurrHeapUsed;
  NewMap(False);
  Empty := GetFPCHeapStatus.CurrHeapUsed;
  Fill;
  Full := GetFPCHeapStatus.CurrHeapUsed;
  Writeln(Trial,',',Kind,',',Mode,',Heap,0,',N,',,',Empty-Base,',',Full-Base);
  FreeMap
end;

var I,J,T,Step: Integer;
begin
  Trial := StrToInt(ParamStr(1));
  Mode := TMapKind(StrToInt(ParamStr(2)));
  {$ifdef TSC_ADAPTIVE_DICTIONARY}
  if Mode<>Adaptive then Halt(6);
  {$else}
  if Mode=Adaptive then Halt(6);
  {$endif}
  Gate := TEvent.Create(nil,True,False,'');
  RandSeed := 137;
  for I := 0 to N-1 do begin
    {$ifdef StringKeys}
    Keys[I] := 'key-'+IntToStr(N+I);
    Queries[I] := 'key-'+IntToStr(N+I);
    {$else}
    Keys[I] := I;
    Queries[I] := I;
    {$endif}
    Order[I] := I
  end;
  for I := N-1 downto 1 do begin
    J := Random(I+1);
    T := Order[I]; Order[I] := Order[J]; Order[J] := T
  end;
  Memory;
  for Step := 0 to 4 do begin
    Workers := 1 shl ((Trial+Step) mod 5);
    for Job := Hit to Presized do begin
      if (Job=Presized) and (Mode in [Locked,SortedFGL]) then Continue;
      if (Mode=SortedFGL) and (Job=InsertNew) and (Workers>1) then Continue;
      Measure
    end
  end;
  Gate.Free
end.
