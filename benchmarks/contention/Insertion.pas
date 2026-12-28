program Insertion;
{$mode objfpc}{$H+}
uses cthreads, Classes, SysUtils, Linux, BaseUnix, SyncObjs,
  ThreadSafeCollections.Interfaces, ThreadSafeCollections.Dictionary;

const
  N = 100000;
  Widths: array[0..3] of Integer = (1, 16, 64, 256);
  {$ifdef StringKeys}
  Kind = 'string';
  {$else}
  Kind = 'integer';
  {$endif}
  {$ifdef TSC_ADAPTIVE_DICTIONARY}
  Mode = 'adaptive';
  {$else}
  Mode = 'default';
  {$endif}
type
  TKey = {$ifdef StringKeys}AnsiString{$else}Integer{$endif};
  TMap = specialize TThreadSafeDictionary<TKey, Integer>;
  TBatch = specialize TPairArray<TKey, Integer>;
  TWorker = class(TThread)
    Id: Integer;
    Last: Int64;
    procedure Execute; override;
  end;
var
  Map: TMap;
  Gate: TEvent;
  Keys: array[0..N-1] of TKey;
  Order: array[0..N-1] of Integer;
  Ready, Workers, Width, Trial: Integer;
  Reserved: Boolean;

function ClockNs: Int64;
var T: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC,@T) <> 0 then Halt(2);
  Result := T.tv_sec * 1000000000 + T.tv_nsec
end;

procedure TWorker.Execute;
var
  I, K, J, Limit, Size: Integer;
  Batch: TBatch;
begin
  I := Id * (N div Workers);
  Limit := I + N div Workers;
  {$ifdef TraceLocks}
  TraceIndex := I;
  {$endif}
  InterlockedIncrement(Ready);
  if Gate.WaitFor(INFINITE) <> wrSignaled then Exit;
  if Width = 1 then
    while I < Limit do
    begin
      K := Order[I];
      Map.Add(Keys[K], K);
      Inc(I);
    end
  else
  begin
    // Include allocating, populating and releasing the worker's buffer.
    SetLength(Batch, Width);
    while I < Limit do
    begin
      Size := Limit - I;
      if Size > Width then Size := Width;
      if Size <> Length(Batch) then SetLength(Batch, Size);
      for J := 0 to Size - 1 do
      begin
        K := Order[I+J];
        Batch[J].Key := Keys[K];
        Batch[J].Value := K;
      end;
      Map.AddRange(Batch);
      Inc(I, Size);
    end;
    Batch := nil;
  end;
  Last := ClockNs;
  {$ifdef TraceLocks}
  if TraceIndex <> Limit then Halt(8);
  {$endif}
end;

procedure Measure;
var
  Pool: array[0..3] of TWorker;
  Start, Last: Int64;
  I, V: Integer;
  {$ifdef TraceLocks}
  TraceFile: file of TInsertTrace;
  {$endif}
begin
  if Reserved then Map := TMap.Create(2*N) else Map := TMap.Create;
  {$ifdef TraceLocks}
  FillChar(InsertTrace, SizeOf(InsertTrace), 0);
  {$endif}
  Gate.ResetEvent;
  Ready := 0;
  for I := 0 to Workers-1 do
  begin
    Pool[I] := TWorker.Create(True);
    Pool[I].Id := I;
    Pool[I].Start;
  end;
  while InterlockedCompareExchange(Ready,0,0) <> Workers do Sleep(1);
  Start := ClockNs;
  Gate.SetEvent;
  Last := Start;
  for I := 0 to Workers-1 do
  begin
    while not Pool[I].Finished do Sleep(1);
    Pool[I].WaitFor;
    if Assigned(Pool[I].FatalException) then
      raise Exception.Create(Exception(Pool[I].FatalException).Message);
    if Pool[I].Last <= Start then Halt(3);
    if Pool[I].Last > Last then Last := Pool[I].Last;
    Pool[I].Free;
  end;
  if Map.Count <> N then Halt(4);
  for I := 0 to N-1 do
    if not Map.TryGetValue(Keys[I], V) or (V <> I) then Halt(5);
  Writeln(Trial,',',Kind,',',Mode,',',Workers,',',Ord(Reserved),',',Width,',',N,',',Last-Start);
  {$ifdef TraceLocks}
  AssignFile(TraceFile, ParamStr(2)+'-'+IntToStr(Workers)+'-'+IntToStr(Ord(Reserved))+'.bin');
  Rewrite(TraceFile);
  BlockWrite(TraceFile, InsertTrace, N);
  CloseFile(TraceFile);
  {$endif}
  Map.Free;
end;

var I,J,T,Step,Test: Integer;
begin
  Trial := StrToInt(ParamStr(1));
  Gate := TEvent.Create(nil, True, False, '');
  RandSeed := 137;
  for I := 0 to N-1 do
  begin
    {$ifdef StringKeys}
    Keys[I] := 'key-' + IntToStr(N+I);
    {$else}
    Keys[I] := I;
    {$endif}
    Order[I] := I;
  end;
  for I := N-1 downto 1 do
  begin
    J := Random(I+1);
    T := Order[I]; Order[I] := Order[J]; Order[J] := T;
  end;
  for Step := 0 to 3 do
  begin
    Workers := 1 shl (2*((Trial+Step) mod 2));
    Reserved := ((Trial+Step) mod 4) >= 2;
    {$ifdef TraceLocks}
    Width := 1;
    Measure;
    {$else}
    for Test := 0 to High(Widths) do
    begin
      Width := Widths[(Test+Trial) mod Length(Widths)];
      Measure;
    end;
    {$endif}
  end;
  Gate.Free;
end.
