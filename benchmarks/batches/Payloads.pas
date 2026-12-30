program Payloads;
{$mode objfpc}{$H+}
uses cthreads, SysUtils, Linux, BaseUnix, ThreadSafeCollections.Interfaces,
  ThreadSafeCollections.Dictionary, ThreadSafeCollections.HashSet,
  ThreadSafeCollections.Deque;

const
  N = 32768;
  Size = 32;
type
  TJob = (Words, Records, Queue, KnownKeys, CheckedKeys);
  TPayload = record
    Id: Integer;
    Text: string;
  end;
  TRecords = specialize TStripedHashSet<TPayload>;
  TQueue = specialize TThreadSafeDeque<TPayload>;
  TMap = specialize TStripedDictionary<Integer,string>;
  TWords = specialize TArray<string>;
  TBatch = specialize TArray<TPayload>;

function Same(const A,B: TPayload): Boolean;
begin
  Result := A.Id=B.Id;
end;

function Hash(const A: TPayload): Cardinal;
begin
  Result := IntegerHash(A.Id);
end;

function ClockNs: Int64;
var T: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC,@T)<>0 then Halt(2);
  Result := T.tv_sec * 1000000000 + T.tv_nsec;
end;

procedure Measure(Job: TJob);
var
  R: TRecords;
  S: TStripedHashSetString;
  Q: TQueue;
  D: TMap;
  V: TPayload;
  I,J,K: Integer;
  Start,Elapsed: Int64;
  Token: ILockToken;
  Strings: array of TWords;
  Batches: array of TBatch;
  Seen: array of Boolean;
begin
  R := TRecords.Create(@Same,@Hash);
  S := TStripedHashSetString.Create;
  Q := TQueue.Create;
  D := TMap.Create;
  SetLength(Strings,N div Size);
  SetLength(Batches,N div Size);
  for I := 0 to N-1 do
  begin
    V.Id := I;
    V.Text := IntToStr(I);
    case Job of
      Words: S.Add(V.Text);
      Records: R.Add(V);
      Queue: Q.PushBack(V);
      KnownKeys,CheckedKeys: D.Add(I,V.Text);
    end;
  end;
  Start := ClockNs;
  for I := 0 to N div Size-1 do
  begin
    if Job in [KnownKeys,CheckedKeys] then
    begin
      // Distinct keys supplied by the caller. All are present in this test.
      SetLength(Strings[I],Size);
      if Job=CheckedKeys then
      begin
        Token := D.Lock;
        for J := 0 to Size-1 do if not D.ContainsKey(I*Size+J) then Halt(3);
      end;
      for J := 0 to Size-1 do if not D.TryRemove(I*Size+J,Strings[I][J]) then Halt(4);
      Token := nil;
      Continue;
    end;
    {$ifdef Baseline}
    case Job of
      Words: begin Token := S.Lock; if S.Count<Size then Halt(5); end;
      Records: begin Token := R.Lock; if R.Count<Size then Halt(6); end;
      Queue: begin Token := Q.Lock; if Q.Count<Size then Halt(7); end;
    end;
    if Job=Words then SetLength(Strings[I],Size) else SetLength(Batches[I],Size);
    for J := 0 to Size-1 do
      case Job of
        Words: if not S.TryTake(Strings[I][J]) then Halt(8);
        Records: if not R.TryTake(Batches[I][J]) then Halt(9);
        Queue: if not Q.TryPopFront(Batches[I][J]) then Halt(10);
      end;
    Token := nil;
    {$else}
    case Job of
      Words: if not S.TryTakeBatch(Size,Strings[I]) then Halt(11);
      Records: if not R.TryTakeBatch(Size,Batches[I]) then Halt(12);
      Queue: if not Q.TryPopFrontBatch(Size,Batches[I]) then Halt(13);
    end;
    {$endif}
  end;
  Elapsed := ClockNs-Start;
  if D.Count+Q.Count+R.Count+S.Count<>0 then Halt(14);
  SetLength(Seen,N);
  for I := 0 to N div Size-1 do
    for J := 0 to Size-1 do
    begin
      if Job in [Records,Queue] then
      begin
        K := Batches[I][J].Id;
        if Batches[I][J].Text<>IntToStr(K) then Halt(15);
      end
      else K := StrToInt(Strings[I][J]);
      if (K<0) or (K>=N) or Seen[K] then Halt(16);
      Seen[K] := True;
      if (Job in [Queue,KnownKeys,CheckedKeys]) and (K<>I*Size+J) then Halt(17);
    end;
  WriteLn(Job,',',Elapsed);
  D.Free;
  Q.Free;
  S.Free;
  R.Free;
end;

var Job: TJob;
begin
  for Job := Low(TJob) to High(TJob) do Measure(Job);
end.
