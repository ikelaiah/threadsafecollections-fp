program Claims;
{$mode objfpc}{$H+}
uses cthreads, Classes, SysUtils, Linux, BaseUnix, SyncObjs,
  ThreadSafeCollections.Interfaces, ThreadSafeCollections.HashSet,
  ThreadSafeCollections.Deque;

type
  TKind = (Plain, Striped, Front, Back);
  TJob = (Drain, Sparse, Collision, Empty, Exchange, Lookup, InsertKeys);
  TSet = specialize TThreadSafeHashSet<Integer>;
  TStriped = specialize TStripedHashSet<Integer>;
  TQueue = specialize TThreadSafeDeque<Integer>;
  TIntArray = specialize TArray<Integer>;
  TWorker = class(TThread)
    Id: Integer;
    Finish: Int64;
    Values: TIntArray;
    Samples: array of Int64;
    function Take(out V: Integer): Boolean;
    function Claim(out A: TIntArray): Boolean;
    procedure Execute; override;
  end;
var
  S: TSet;
  R: TStriped;
  Q: TQueue;
  Kind: TKind;
  Job: TJob;
  Gate: TEvent;
  Ready, Workers, N, Size: Integer;

function ClockNs: Int64;
var T: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC,@T) <> 0 then Halt(2);
  Result := T.tv_sec * 1000000000 + T.tv_nsec;
end;

function SameBucket(const V: Integer): Cardinal;
begin
  Result := High(Cardinal);
end;

procedure Put(V: Integer);
begin
  case Kind of
    Plain: if not S.Add(V) then Halt(3);
    Striped: if not R.Add(V) then Halt(4);
    Front,Back: Q.PushBack(V);
  end;
end;

function Total: Integer;
begin
  case Kind of
    Plain: Result := S.Count;
    Striped: Result := R.Count;
    Front,Back: Result := Q.Count;
  end;
end;

function TWorker.Take(out V: Integer): Boolean;
begin
  case Kind of
    Plain: Result := S.TryTake(V);
    Striped: Result := R.TryTake(V);
    Front: Result := Q.TryPopFront(V);
    Back: Result := Q.TryPopBack(V);
  end;
end;

function TWorker.Claim(out A: TIntArray): Boolean;
{$ifdef Baseline}
var Token: ILockToken;
    I: Integer;
begin
  case Kind of
    Plain: Token := S.Lock;
    Striped: Token := R.Lock;
    Front,Back: Token := Q.Lock;
  end;
  if Total < Size then Exit(False);
  SetLength(A,Size);
  for I := 0 to Size-1 do
    if not Take(A[I]) then Halt(5);
  Result := True;
{$else}
begin
  case Kind of
    Plain: Result := S.TryTakeBatch(Size,A);
    Striped: Result := R.TryTakeBatch(Size,A);
    Front: Result := Q.TryPopFrontBatch(Size,A);
    Back: Result := Q.TryPopBackBatch(Size,A);
  end;
{$endif}
end;

procedure TWorker.Execute;
var
  I,J,V: Integer;
  A: TIntArray;
  T: Int64;
begin
  InterlockedIncrement(Ready);
  if Gate.WaitFor(30000) <> wrSignaled then Halt(6);
  for I := 0 to N div Workers div Size - 1 do
  begin
    if I mod 8 = 0 then T := ClockNs;
    if Job = InsertKeys then Put(Id*(N div Workers)+I)
    else if Job = Lookup then
    begin
      V := Id*(N div Workers)+I;
      if Kind = Plain then begin if not S.Contains(V) then Halt(7); end
      else if not R.Contains(V) then Halt(8);
    end
    else if Size = 1 then
    begin
      if Take(V) <> (Job<>Empty) then Halt(9);
      Values[I] := V;
    end
    else
    begin
      if Claim(A) <> (Job<>Empty) then Halt(10);
      if Job<>Empty then
      begin
        if Length(A)<>Size then Halt(11);
        for J := 0 to Size-1 do Values[I*Size+J] := A[J];
      end;
    end;
    if I mod 8 = 0 then Samples[I div 8] := ClockNs-T;
    if Job = Exchange then
      for J := 0 to Size-1 do Put(N+Id*(N div Workers)+I*Size+J);
  end;
  Finish := ClockNs;
end;

procedure Measure;
var
  P: array[0..7] of TWorker;
  Seen: array of Boolean;
  I,J,V,Capacity,Expected: Integer;
  Start,First,Last,T: Int64;
  H,EmptyBytes: Int64;

  procedure Mark(Value: Integer);
  begin
    if (Value<0) or (Value>=Length(Seen)) or Seen[Value] then Halt(12);
    Seen[Value] := True;
  end;

begin
  {$ifdef Singles}
  if (Size<>1) or not (Kind in [Plain,Striped]) or not (Job in [Drain,Sparse,Exchange]) then Exit;
  {$endif}
  N := 8192;
  if Job=Collision then N := 1024;
  if Job in [Lookup,InsertKeys] then N := 65536;
  if ParamStr(1) = 'guard' then N := 262144;
  Capacity := 2*N;
  if Job=Sparse then Capacity := N*16;
  H := GetFPCHeapStatus.CurrHeapUsed;
  case Kind of
    Plain: if Job=Collision then S := TSet.Create(@IntegerEquals,@SameBucket,Capacity)
           else S := TThreadSafeHashSetInteger.Create(Capacity);
    Striped: if Job=Collision then R := TStriped.Create(@IntegerEquals,@SameBucket,Capacity)
             else R := TStripedHashSetInteger.Create(Capacity);
    Front,Back: Q := TQueue.Create(Capacity);
  end;
  EmptyBytes := Int64(GetFPCHeapStatus.CurrHeapUsed)-H;
  if not (Job in [Empty,InsertKeys]) then
    for I := 0 to N-1 do Put(I);
  H := Int64(GetFPCHeapStatus.CurrHeapUsed)-H;
  Ready := 0;
  Gate.ResetEvent;
  for I := 0 to Workers-1 do
  begin
    P[I] := TWorker.Create(True);
    P[I].Id := I;
    SetLength(P[I].Values,N div Workers);
    SetLength(P[I].Samples,(N div Workers div Size+7) div 8);
    P[I].Start;
  end;
  while InterlockedCompareExchange(Ready,0,0)<>Workers do Sleep(1);
  Start := ClockNs;
  Gate.SetEvent;
  Last := Start;
  First := High(Int64);
  for I := 0 to Workers-1 do
  begin
    while not P[I].Finished do Sleep(1);
    P[I].WaitFor;
    if Assigned(P[I].FatalException) or (P[I].Finish<=Start) then Halt(13);
    if P[I].Finish>Last then Last := P[I].Finish;
    if P[I].Finish<First then First := P[I].Finish;
  end;
  Expected := 0;
  if Job in [Exchange,Lookup,InsertKeys] then Expected := N;
  if Total<>Expected then Halt(14);
  SetLength(Seen,N+Ord(Job=Exchange)*N);
  if not (Job in [Empty,InsertKeys,Lookup]) then
    for I := 0 to Workers-1 do
      for J := 0 to High(P[I].Values) do Mark(P[I].Values[J]);
  if Expected>0 then
    case Kind of
      Plain: for V in S.ToArray do Mark(V);
      Striped: for V in R.ToArray do Mark(V);
      Front,Back: for V in Q.ToArray do Mark(V);
    end;
  if Job<>Empty then
    for I := 0 to High(Seen) do if not Seen[I] then Halt(15);
  Write(Kind,',',Job,',',Workers,',',Size,',',N,',',Last-Start,',',Last-First,',',EmptyBytes,',',H);
  for I := 0 to Workers-1 do
  begin
    for T in P[I].Samples do Write(',',T);
    P[I].Free;
  end;
  WriteLn;
  S.Free; S := nil;
  R.Free; R := nil;
  Q.Free; Q := nil;
end;

begin
  Gate := TEvent.Create(nil,True,False,'');
  if ParamStr(1) = 'guard' then
  begin
    Size := 1;
    for Kind := Low(TKind) to High(TKind) do
      for Workers in [1,4] do
        if Kind in [Plain,Striped] then
        begin
          Job := Lookup;
          Measure;
          Job := InsertKeys;
          Measure;
        end
        else
        begin
          Job := Drain;
          Measure;
        end;
  end
  else for Kind := Low(TKind) to High(TKind) do
  begin
    Job := Drain;
    for Workers in [1,2,4,8] do
    begin
      for Size in [1,8,32,128] do Measure;
      Size := 512;
      Measure;
    end;
    Workers := 4;
    for Job := Sparse to InsertKeys do
    begin
      if (Kind in [Front,Back]) and not (Job in [Empty,Exchange]) then Continue;
      Size := 1;
      Measure;
      if not (Job in [Lookup,InsertKeys]) then
      begin
        Size := 32;
        Measure;
      end;
    end;
  end;
  Gate.Free;
end.
