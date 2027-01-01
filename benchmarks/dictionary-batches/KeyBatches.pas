program KeyBatches;
{$mode objfpc}{$H+}
uses cthreads, Classes, SysUtils, Linux, BaseUnix, SyncObjs,
  ThreadSafeCollections.Interfaces, ThreadSafeCollections.Dictionary;

const N = {$ifdef Controls}131072{$else}32768{$endif};
type
  TKey = {$ifdef Words}AnsiString{$else}Integer{$endif};
  TMap = specialize TThreadSafeDictionary<TKey,Integer>;
  TStriped = specialize TStripedDictionary<TKey,Integer>;
  TValues = specialize TValueArray<Integer>;
  TJob = (ReadOne, EraseOne, ReadGroup, Claim, Cleanup);
  TWorker = class(TThread)
    Id: Integer;
    Finish: Int64;
    Output: TValues;
    function Group(const Request: array of TKey; var Values: TValues): Boolean;
    procedure Execute; override;
  end;

var
  Keys: array[0..N-1] of TKey;
  D: TMap;
  R: TStriped;
  Striped: Boolean;
  Size,Workers,Ready: Integer;
  Job: TJob;
  Gate: TEvent;

function ClockNs: Int64;
var T: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC,@T)<>0 then Halt(2);
  Result := T.tv_sec*1000000000+T.tv_nsec;
end;

function Lookup(const Key: TKey; out V: Integer): Boolean;
begin
  if Striped then Result := R.TryGetValue(Key,V)
  else Result := D.TryGetValue(Key,V);
end;

function Erase(const Key: TKey): Boolean;
begin
  if Striped then Result := R.Remove(Key)
  else Result := D.Remove(Key);
end;

function TWorker.Group(const Request: array of TKey; var Values: TValues): Boolean;
{$ifdef Baseline}
var
  I,Removed: Integer;
  Token: ILockToken;
  Pending: TValues;
begin
  if Striped then Token := R.Lock else Token := D.Lock;
  if Job=Cleanup then
  begin
    Removed := 0;
    for I := 0 to High(Request) do
      if Erase(Request[I]) then Inc(Removed);
    Exit(Removed=Length(Request));
  end;
  SetLength(Pending,Length(Request));
  for I := 0 to High(Request) do
    if not Lookup(Request[I],Pending[I]) then Exit(False);
  // The input generator guarantees distinct present keys for each worker.
  if Job=Claim then
    for I := 0 to High(Request) do
      if not Erase(Request[I]) then Halt(3);
  Values := Pending;
  Result := True;
{$else}
begin
  if Striped then
    case Job of
      ReadGroup: Result := R.TryGetValues(Request,Values);
      Claim: Result := R.TryRemoveBatch(Request,Values);
      Cleanup: Result := R.RemoveRange(Request)=Length(Request);
      else Halt(4);
    end
  else
    case Job of
      ReadGroup: Result := D.TryGetValues(Request,Values);
      Claim: Result := D.TryRemoveBatch(Request,Values);
      Cleanup: Result := D.RemoveRange(Request)=Length(Request);
      else Halt(5);
    end;
{$endif}
end;

procedure TWorker.Execute;
var
  I,J,Offset: Integer;
  Values: TValues;
begin
  Offset := Id*(N div Workers);
  InterlockedIncrement(Ready);
  if Gate.WaitFor(30000)<>wrSignaled then Halt(6);
  I := 0;
  while I<N div Workers do
  begin
    case Job of
      ReadOne: if not Lookup(Keys[Offset+I],Output[I]) then Halt(7);
      EraseOne: if not Erase(Keys[Offset+I]) then Halt(8);
      else begin
        if not Group(Keys[Offset+I..Offset+I+Size-1],Values) then Halt(9);
        if Job<>Cleanup then
        begin
          if Length(Values)<>Size then Halt(10);
          for J := 0 to Size-1 do Output[I+J] := Values[J];
        end;
      end;
    end;
    Inc(I,Size);
  end;
  Finish := ClockNs;
end;

procedure Measure;
var
  Threads: array[0..3] of TWorker;
  I,J,Count: Integer;
  Start,Last: Int64;
begin
  Gate := TEvent.Create(nil,True,False,'');
  if Striped then R := TStriped.Create else D := TMap.Create;
  for I := 0 to N-1 do
    if Striped then R.Add(Keys[I],I) else D.Add(Keys[I],I);
  Ready := 0;
  for I := 0 to Workers-1 do
  begin
    Threads[I] := TWorker.Create(True);
    Threads[I].Id := I;
    SetLength(Threads[I].Output,N div Workers);
    Threads[I].Start;
  end;
  while InterlockedCompareExchange(Ready,0,0)<>Workers do Sleep(1);
  Start := ClockNs;
  Gate.SetEvent;
  Last := 0;
  for I := 0 to Workers-1 do
  begin
    while not Threads[I].Finished do Sleep(1);
    Threads[I].WaitFor;
    if Threads[I].FatalException<>nil then Halt(11);
    if Threads[I].Finish>Last then Last := Threads[I].Finish;
    if Job in [ReadOne,ReadGroup,Claim] then
      for J := 0 to N div Workers-1 do
        if Threads[I].Output[J]<>I*(N div Workers)+J then Halt(12);
    Threads[I].Free;
  end;
  if Striped then Count := R.Count else Count := D.Count;
  if Job in [ReadOne,ReadGroup] then
  begin
    if Count<>N then Halt(13);
  end
  else if Count<>0 then Halt(14);
  WriteLn(Ord(Striped),',',Workers,',',Job,',',Size,',',Last-Start);
  D.Free; D := nil;
  R.Free; R := nil;
  Gate.Free;
end;

var I: Integer;
begin
  for I := 0 to N-1 do
    Keys[I] := {$ifdef Words}'job-'+IntToStr(I){$else}I{$endif};
  for Striped := False to True do
    for Workers in [1,4] do
      for Job := Low(TJob) to {$ifdef Controls}EraseOne{$else}High(TJob){$endif} do
        if Job in [ReadOne,EraseOne] then
        begin
          Size := 1;
          Measure;
        end
        else
        begin
          Size := 8; Measure;
          Size := 32; Measure;
          Size := 256; Measure;
        end;
end.
