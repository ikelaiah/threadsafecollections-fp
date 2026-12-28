program Readers;
{$mode objfpc}{$H+}
uses cthreads, Classes, SysUtils, Linux, BaseUnix, SyncObjs, Generics.Collections,
  ThreadSafeCollections.Interfaces, ThreadSafeCollections.Dictionary;

const
  Existing = 16384;
  Inserts = 100000;
  MaxSamples = 1048576;
  {$ifdef FineWidths}
  LastStep = 0;
  Widths: array[0..3] of Integer = (1, 2, 4, 8);
  {$else}
  LastStep = 1;
  Widths: array[0..6] of Integer = (1, 8, 16, 32, 64, 128, 256);
  {$endif}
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
  TMap = specialize TThreadSafeDictionary<TKey,Integer>;
  TBatch = specialize TPairArray<TKey,Integer>;
  TSample = record
    Requested, Completed: Int64;
  end;
  TWorker = class(TThread)
    Id, Taken: Integer;
    Last: Int64;
    procedure ReadKeys;
    procedure WriteKeys;
    procedure Execute; override;
  end;
var
  Map: TMap;
  Gate: TEvent;
  Keys, Queries: array[0..Existing+Inserts-1] of TKey;
  Order: array[0..Inserts-1] of Integer;
  Samples: array[0..1,0..MaxSamples-1] of TSample;
  Done, Ready, Width, Trial: Integer;
  Reserved: Boolean;

function ClockNs: Int64; inline;
var T: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC,@T) <> 0 then Halt(2);
  Result := T.tv_sec * 1000000000 + T.tv_nsec
end;

procedure TWorker.ReadKeys;
var K,V,I: Integer; Found: Boolean;
begin
  K := Id * 8191;
  I := 0;
  repeat
    // A full-period sequence over the prefilled keys, independent per reader.
    K := (K * 16645 + 10139) and (Existing-1);
    Samples[Id,I].Requested := ClockNs;
    Found := Map.TryGetValue(Queries[K],V);
    Samples[Id,I].Completed := ClockNs;
    if not Found or (V<>K) then Halt(3);
    Inc(I);
    if I = MaxSamples then Halt(4);
    // Discard calls starting after the last writer's timestamp in Report.
  until (I mod 32 = 0) and (InterlockedCompareExchange(Done,0,0) = 2);
  Taken := I
end;

procedure TWorker.WriteKeys;
var I,K,J,Limit,Size: Integer; Batch: TBatch;
begin
  I := (Id-2)*(Inserts div 2);
  Limit := I + Inserts div 2;
  if Width=1 then
    while I<Limit do
    begin
      K := Order[I];
      Map.Add(Keys[K],K);
      Inc(I)
    end
  else
  begin
    SetLength(Batch,Width);
    while I<Limit do
    begin
      Size := Limit-I;
      if Size>Width then Size := Width;
      if Length(Batch)<>Size then SetLength(Batch,Size);
      for J := 0 to Size-1 do
      begin
        K := Order[I+J];
        Batch[J].Key := Keys[K];
        Batch[J].Value := K
      end;
      Map.AddRange(Batch);
      Inc(I,Size)
    end;
    Batch := nil
  end;
  Last := ClockNs
end;

procedure TWorker.Execute;
begin
  InterlockedIncrement(Ready);
  if Gate.WaitFor(INFINITE) <> wrSignaled then Halt(5);
  if Id<2 then ReadKeys
  else
    try
      WriteKeys
    finally
      InterlockedIncrement(Done)
    end
end;

procedure Report(Reader: TWorker; Start,Stop: Int64);
var
  Latency: array of Int64;
  I,Used,Completed: Integer;
  Previous,Gap: Int64;
  S: TSample;
  function Quantile(Percent: Integer): Int64;
  begin
    if Used=0 then Exit(0);
    Result := Latency[(Used*Percent+99) div 100-1]
  end;
begin
  Previous := Start;
  Gap := 0;
  Completed := 0;
  Used := 0;
  SetLength(Latency,Reader.Taken);
  for I := 0 to Reader.Taken-1 do
  begin
    S := Samples[Reader.Id,I];
    if S.Requested>=Stop then Break;
    Latency[Used] := S.Completed-S.Requested;
    Inc(Used);
    if S.Completed>Stop then Break;
    Inc(Completed);
    if S.Completed-Previous>Gap then Gap := S.Completed-Previous;
    Previous := S.Completed
  end;
  if Stop-Previous>Gap then Gap := Stop-Previous;
  SetLength(Latency,Used);
  if Used>0 then specialize TArrayHelper<Int64>.Sort(Latency);
  Writeln(Trial,',',Kind,',',Mode,',',Ord(Reserved),',',Width,',',Reader.Id,',',
    Stop-Start,',',Used,',',Completed,',',Quantile(50),',',Quantile(95),',',
    Quantile(99),',',Quantile(100),',',Gap)
end;

procedure Measure;
var Pool: array[0..3] of TWorker; Start,Stop: Int64; I,V: Integer;
begin
  if Reserved then Map := TMap.Create(2*(Existing+Inserts)) else Map := TMap.Create;
  for I := 0 to Existing-1 do Map.Add(Keys[I],I);
  Gate.ResetEvent;
  Ready := 0;
  Done := 0;
  for I := 0 to 3 do
  begin
    Pool[I] := TWorker.Create(True);
    Pool[I].Id := I;
    Pool[I].Start
  end;
  while InterlockedCompareExchange(Ready,0,0)<>4 do Sleep(1);
  Start := ClockNs;
  Gate.SetEvent;
  Stop := Start;
  for I := 0 to 3 do
  begin
    while not Pool[I].Finished do Sleep(1);
    Pool[I].WaitFor;
    if Assigned(Pool[I].FatalException) then Halt(6);
    if Pool[I].Last>Stop then Stop := Pool[I].Last
  end;
  if (Stop<=Start) or (Map.Count<>Length(Keys)) then Halt(7);
  for I := 0 to High(Keys) do
    if not Map.TryGetValue(Queries[I],V) or (V<>I) then Halt(8);
  for I := 0 to 1 do Report(Pool[I],Start,Stop);
  for I := 0 to 3 do Pool[I].Free;
  Map.Free;
  Flush(Output)
end;

var I,J,T,Step,Test: Integer;
begin
  Trial := StrToInt(ParamStr(1));
  Gate := TEvent.Create(nil,True,False,'');
  FillChar(Samples,SizeOf(Samples),0);
  RandSeed := 137;
  for I := 0 to High(Keys) do
  begin
    {$ifdef StringKeys}
    Keys[I] := 'key-'+IntToStr(100000+I);
    Queries[I] := 'key-'+IntToStr(100000+I);
    {$else}
    Keys[I] := I;
    Queries[I] := I;
    {$endif}
  end;
  for I := 0 to High(Order) do Order[I] := Existing+I;
  for I := High(Order) downto 1 do
  begin
    J := Random(I+1);
    T := Order[I]; Order[I] := Order[J]; Order[J] := T
  end;
  for Step := 0 to LastStep do
  begin
    Reserved := (LastStep=1) and Odd(Step+Trial);
    for Test := 0 to High(Widths) do
    begin
      Width := Widths[(Trial+Test) mod Length(Widths)];
      Measure
    end
  end;
  Gate.Free
end.
