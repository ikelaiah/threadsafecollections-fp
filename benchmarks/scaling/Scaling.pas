program Scaling;
{$mode objfpc}{$H+}
uses cthreads, Classes, SysUtils, Linux, BaseUnix, SyncObjs, Generics.Collections,
  ThreadSafeCollections.HashSet, ThreadSafeCollections.Dictionary;
const
  N = 40000;
  Step = 32;
type
  {$ifdef StringKeys}
  TKey = AnsiString;
  {$ifdef Striped}
  TSet = TStripedHashSetString;
  {$else}
  TSet = TThreadSafeHashSetString;
  {$endif}
  {$else}
  TKey = Integer;
  {$ifdef Striped}
  TSet = TStripedHashSetInteger;
  {$else}
  TSet = TThreadSafeHashSetInteger;
  {$endif}
  {$endif}
  TMap = specialize TThreadSafeDictionary<TKey, Integer>;
  TPlain = specialize THashSet<TKey>;
  TOp = (Hit, Erase, Insert);
  TWork = (Lookup, Read90, Read50, RemoveAll, HotStripe, SizeRead);
  TWorker = class(TThread)
    Id: Integer;
    Finish: Int64;
    procedure Execute; override;
  end;
var
  S: TSet;
  D: TMap;
  Plain: TPlain;
  RW: TMultiReadExclusiveWriteSynchronizer;
  Gate: TEvent;
  Stored, Query: array[0..2*N-1] of TKey;
  Order, Keys: array[0..N-1] of Integer;
  Actions: array[0..N-1] of TOp;
  Deleted, Sample: array[0..N-1] of Boolean;
  Latency: array of Int64;
  Trial, Workers, Ready: Integer;
  Work: TWork;
  Mode, Variant: string;

function ClockNs: Int64; inline;
var T: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC, @T) <> 0 then Halt(2);
  Result := T.tv_sec * 1000000000 + T.tv_nsec;
end;

function Perform(K: Integer; Op: TOp): Boolean;
var V: Integer;
begin
  {$ifdef MapCase}
  case Op of
    Hit: Result := D.TryGetValue(Query[K], V) and (V = K);
    Erase: Result := D.Remove(Query[K]);
    Insert: Result := D.TryAdd(Stored[K], K);
  end;
  {$else}
  {$ifdef ReadWrite}
  if Op = Hit then
  begin
    RW.BeginRead;
    try Result := Plain.Contains(Query[K]); finally RW.EndRead; end;
  end
  else
  begin
    RW.BeginWrite;
    try
      if Op = Insert then Result := Plain.Add(Stored[K])
      else Result := Plain.Remove(Query[K]);
    finally
      RW.EndWrite;
    end;
  end;
  {$else}
  case Op of
    Hit: Result := S.Contains(Query[K]);
    Erase: Result := S.Remove(Query[K]);
    Insert: Result := S.Add(Stored[K]);
  end;
  {$endif}
  {$endif}
end;

function ReadCount: Integer;
begin
  {$ifdef MapCase}
  Result := D.Count;
  {$else}
  {$ifdef ReadWrite}
  RW.BeginRead;
  try Result := Plain.Count; finally RW.EndRead; end;
  {$else}
  Result := S.Count;
  {$endif}
  {$endif}
end;

procedure TWorker.Execute;
var I: Integer; SampledAt: Int64;
begin
  InterlockedIncrement(Ready);
  if Gate.WaitFor(30000) <> wrSignaled then Halt(3);
  for I := Id*(N div Workers) to (Id+1)*(N div Workers)-1 do
  begin
    if Sample[I] then SampledAt := ClockNs;
    if Work = SizeRead then
    begin
      if ReadCount <> N then Halt(4);
    end
    else if not Perform(Keys[I], Actions[I]) then Halt(4);
    if Sample[I] then Latency[I div Step] := ClockNs - SampledAt;
  end;
  Finish := ClockNs;
end;

procedure Prepare;
var I, Period, J: Integer;
begin
  FillChar(Deleted, SizeOf(Deleted), 0);
  Period := 20;
  if Work = Read50 then Period := 4;
  J := 0;
  for I := 0 to N-1 do
  begin
    Keys[I] := Order[I];
    Actions[I] := Hit;
    if Work = SizeRead then Continue;
    if Work = HotStripe then
    begin
      // Reuse only keys whose high hash bits select stripe zero.
      repeat
        Keys[I] := Order[J];
        J := (J+1) mod N;
        {$ifdef StringKeys}
      until StringHash(Query[Keys[I]]) shr 28 = 0;
        {$else}
      until IntegerHash(Query[Keys[I]]) shr 28 = 0;
        {$endif}
    end
    else if (Work = RemoveAll) or ((Work <> Lookup) and (I mod Period = 0)) then
    begin
      Actions[I] := Erase;
      Deleted[Keys[I]] := True;
    end
    else if (Work <> Lookup) and (I mod Period = 1) then
    begin
      Actions[I] := Insert;
      Keys[I] := Order[I-1]+N;
    end;
  end;
end;

procedure Measure;
var
  Pool: array[0..7] of TWorker;
  I, Size: Integer;
  Start, Last, First: Int64;
begin
  {$ifdef MapCase}
  D := TMap.Create;
  {$else}
  {$ifdef ReadWrite}
  Plain := TPlain.Create;
  RW := TMultiReadExclusiveWriteSynchronizer.Create;
  {$else}
  S := TSet.Create;
  {$endif}
  {$endif}
  for I := 0 to N-1 do if not Perform(I, Insert) then Halt(5);
  Ready := 0;
  Gate.ResetEvent;
  for I := 0 to Workers-1 do
  begin
    Pool[I] := TWorker.Create(True);
    Pool[I].Id := I;
    Pool[I].Start;
  end;
  while InterlockedCompareExchange(Ready, 0, 0) <> Workers do Sleep(1);
  First := High(Int64);
  Start := ClockNs;
  Gate.SetEvent;
  Last := Start;
  for I := 0 to Workers-1 do
  begin
    while not Pool[I].Finished do Sleep(1);
    Pool[I].WaitFor;
    if Assigned(Pool[I].FatalException) or (Pool[I].Finish <= Start) then Halt(6);
    if Pool[I].Finish > Last then Last := Pool[I].Finish;
    if Pool[I].Finish < First then First := Pool[I].Finish;
    Pool[I].Free;
  end;
  Size := ReadCount;
  if Size <> Ord(Work <> RemoveAll)*N then Halt(7);
  for I := 0 to N-1 do
  begin
    if Perform(I, Hit) = Deleted[I] then Halt(8);
    if Perform(I+N, Hit) <> (Deleted[I] and (Work <> RemoveAll)) then Halt(9);
  end;
  Write(Trial, ',', Variant, ',', Work, ',', Workers, ',', Last-Start, ',', Last-First);
  if Mode = 'latency' then
  begin
    specialize TArrayHelper<Int64>.Sort(Latency);
    Write(',', Latency[(Length(Latency)*50+99) div 100-1],
          ',', Latency[(Length(Latency)*95+99) div 100-1],
          ',', Latency[(Length(Latency)*99+99) div 100-1]);
  end
  else Write(',,,');
  WriteLn;
  S.Free; D.Free; Plain.Free; RW.Free;
end;

var A, B, I, J, T: Integer;
    StatusFile: Text; Line: string;
begin
  Trial := StrToInt(ParamStr(1));
  Variant := ParamStr(2);
  Mode := ParamStr(3);
  Gate := TEvent.Create(nil, True, False, '');
  {$ifdef StringKeys}
  for I := 0 to 2*N-1 do
  begin
    Stored[I] := 'key-'+IntToStr(I+N);
    Query[I] := 'key-'+IntToStr(I+N);
    if Pointer(Stored[I]) = Pointer(Query[I]) then Halt(10);
  end;
  {$else}
  for I := 0 to 2*N-1 do
  begin
    Stored[I] := I;
    Query[I] := I;
  end;
  {$endif}
  RandSeed := 137 + Trial;
  for I := 0 to N-1 do Order[I] := I;
  for I := N-1 downto 1 do
  begin
    J := Random(I+1); T := Order[I]; Order[I] := Order[J]; Order[J] := T;
  end;
  if Mode = 'latency' then
  begin
    SetLength(Latency,N div Step);
    for I := 0 to High(Latency) do Sample[I*Step+Random(Step)] := True;
  end;
  for A := 0 to Ord(High(TWork)) do
  begin
    Work := TWork((A+Trial) mod (Ord(High(TWork))+1));
    if (Mode = 'memory') and (Work <> Read50) then Continue;
    Prepare;
    for B := 0 to 2 do
    begin
      case (B+Trial) mod 3 of
        0: Workers := 1;
        1: Workers := 4;
        2: Workers := 8;
      end;
      if (Mode = 'memory') and (Workers <> StrToInt(ParamStr(4))) then Continue;
      Measure;
    end;
  end;
  Gate.Free;
  if Mode = 'memory' then
  begin
    Assign(StatusFile, '/proc/self/status');
    Reset(StatusFile);
    while not EOF(StatusFile) do
    begin
      ReadLn(StatusFile, Line);
      if Pos('VmHWM:', Line) = 1 then WriteLn(Line);
    end;
    Close(StatusFile);
  end;
end.
