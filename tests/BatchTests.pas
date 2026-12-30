unit BatchTests;
{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses fpcunit;

type
  TBatchTests = class(TTestCase)
  published
    procedure TestSizeContract;
    procedure TestWrappedDeque;
    procedure TestCursorAndGrowth;
    procedure TestStripeBoundaries;
    procedure TestManagedValues;
    procedure TestCopyFailure;
    procedure TestNestedClaims;
    procedure TestConcurrentQueues;
    procedure TestConcurrentSets;
  end;

implementation

uses Classes, SysUtils, SyncObjs, testregistry, ThreadSafeCollections.Interfaces,
  ThreadSafeCollections.Deque, ThreadSafeCollections.HashSet;

type
  TQueue = specialize TThreadSafeDeque<Integer>;
  TKeys = specialize TThreadSafeHashSet<Integer>;
  TParts = specialize TStripedHashSet<Integer>;
  TIntArray = specialize TArray<Integer>;

procedure TBatchTests.TestSizeContract;
var
  Q: TQueue;
  S: TKeys;
  R: TParts;
  A: TIntArray;
  I: Integer;

  function Claim(N: Integer): Boolean;
  begin
    case I of
      0: Result := Q.TryPopFrontBatch(N,A);
      1: Result := Q.TryPopBackBatch(N,A);
      2: Result := S.TryTakeBatch(N,A);
      3: Result := R.TryTakeBatch(N,A);
    end;
  end;

begin
  Q := TQueue.Create;
  S := TThreadSafeHashSetInteger.Create;
  R := TStripedHashSetInteger.Create;
  try
    Q.PushBack(42);
    S.Add(42);
    R.Add(42);
    for I := 0 to 3 do
    begin
      SetLength(A,3);
      AssertFalse(Claim(High(Integer)));
      AssertEquals(0,Length(A));
      AssertTrue(Claim(0));
      AssertEquals(0,Length(A));
      try
        Claim(-1);
        Fail('Negative amount accepted');
      except
        on EArgumentOutOfRangeException do ;
      end;
      AssertTrue(Claim(1));
      AssertEquals(1,Length(A));
      AssertEquals(42,A[0]);
      AssertFalse(Claim(1));
      AssertEquals(0,Length(A));
      if I=0 then Q.PushBack(42);
    end;
  finally
    R.Free;
    S.Free;
    Q.Free;
  end;
end;

procedure TBatchTests.TestWrappedDeque;
var
  Q: TQueue;
  A: TIntArray;
  I: Integer;
begin
  Q := TQueue.Create(16);
  try
    for I := 0 to 15 do Q.PushBack(I);
    AssertTrue(Q.TryPopFrontBatch(13,A));
    for I := 0 to 12 do AssertEquals(I,A[I]);
    for I := 16 to 28 do Q.PushBack(I);
    AssertFalse(Q.TryPopBackBatch(17,A));
    AssertTrue(Q.TryPopBackBatch(15,A));
    for I := 0 to 14 do AssertEquals(28-I,A[I]);
    AssertEquals(13,Q.PopFront);
    for I := 0 to 63 do Q.PushFront(I);
    AssertTrue(Q.TryPopFrontBatch(64,A));
    for I := 0 to 63 do AssertEquals(63-I,A[I]);
    AssertTrue(Q.IsEmpty);
    Q.PushBack(7);
    AssertEquals(7,Q.PopBack);
  finally
    Q.Free;
  end;
end;

function Bucket(const V: Integer): Cardinal;
begin
  // Two chains on opposite sides of the mask, even after growth.
  if Odd(V) then Result := High(Cardinal) else Result := 0;
end;

procedure TBatchTests.TestCursorAndGrowth;
var
  S: TKeys;
  A: TIntArray;
  Seen: array[0..999] of Boolean;
  I,V: Integer;
  procedure Mark(K: Integer);
  begin
    AssertFalse(Seen[K]);
    Seen[K] := True;
    AssertFalse(S.Contains(K));
  end;
begin
  S := TKeys.Create(@IntegerEquals,@Bucket,16);
  try
    FillChar(Seen,SizeOf(Seen),0);
    S.Add(1);
    AssertTrue(S.TryTake(V));
    Mark(V);
    for I := 0 to 999 do if I<>1 then S.Add(I);
    AssertTrue(S.TryTakeBatch(510,A));
    for V in A do Mark(V);
    AssertFalse(S.TryTakeBatch(490,A));
    while S.TryTake(V) do Mark(V);
    for I := 0 to 999 do AssertTrue(Seen[I]);
    S.Add(3);
    S.Clear;
    S.Add(4);
    AssertTrue(S.TryTake(V));
    AssertEquals(4,V);
  finally
    S.Free;
  end;
end;

function Route(const V: Integer): Cardinal;
begin
  Result := Cardinal(V mod 16) shl 28;
end;

procedure TBatchTests.TestStripeBoundaries;
var
  R: TParts;
  A: TIntArray;
  Seen: array[0..63] of Boolean;
  I,V: Integer;
begin
  R := TParts.Create(@IntegerEquals,@Route);
  try
    FillChar(Seen,SizeOf(Seen),0);
    for I := 0 to 63 do R.Add(I);
    for I := 1 to 3 do
    begin
      AssertTrue(R.TryTakeBatch(19,A));
      AssertEquals(19,Length(A));
      for V in A do
      begin
        AssertFalse(Seen[V]);
        AssertFalse(R.Contains(V));
        Seen[V] := True;
      end;
      AssertEquals(64-I*19,R.Count);
    end;
    AssertFalse(R.TryTakeBatch(8,A));
    for I := 0 to 63 do AssertEquals(not Seen[I],R.Contains(I));
    AssertTrue(R.TryTakeBatch(7,A));
    AssertTrue(R.IsEmpty);
    V := 99;
    AssertFalse(R.TryTake(V));
    AssertEquals(0,V);
  finally
    R.Free;
  end;
end;

type
  TPayload = record
    Id: Integer;
    Text: string;
    Ref: IInterface;
  end;
  TPayloads = specialize TArray<TPayload>;
  TRecords = specialize TStripedHashSet<TPayload>;
  TBuffer = specialize TThreadSafeDeque<TPayload>;

function SameId(const A,B: TPayload): Boolean;
begin
  Result := A.Id=B.Id;
end;

function ById(const A: TPayload): Cardinal;
begin
  Result := Route(A.Id);
end;

procedure TBatchTests.TestManagedValues;
var
  S: TThreadSafeHashSetString;
  R: TRecords;
  Q: TBuffer;
  A,B: TPayloads;
  Words: specialize TArray<string>;
  V: TPayload;
  I: Integer;
begin
  S := TThreadSafeHashSetString.Create;
  R := TRecords.Create(@SameId,@ById);
  Q := TBuffer.Create;
  try
    for I := 0 to 63 do
    begin
      V.Id := I;
      V.Text := 'job-'+IntToStr(I);
      V.Ref := TInterfacedObject.Create;
      S.Add(V.Text);
      R.Add(V);
      Q.PushBack(V);
    end;
    AssertTrue(R.TryTakeBatch(64,A));
    AssertTrue(Q.TryPopBackBatch(64,B));
    AssertTrue(S.TryTakeBatch(64,Words));
  finally
    Q.Free;
    R.Free;
    S.Free;
  end;
  for I := 0 to 63 do
  begin
    V := A[I];
    AssertEquals('job-'+IntToStr(V.Id),V.Text);
    AssertTrue(V.Ref=B[63-V.Id].Ref);
    AssertTrue(Assigned(V.Ref));
    AssertEquals(63-I,B[I].Id);
    AssertTrue(Length(Words[I])>4);
  end;
end;

type
  ECopyFailure = class(Exception);
  TChecked = record
    Id: Integer;
    class operator Copy(constref Source: TChecked; var Dest: TChecked);
  end;
  TCheckedSet = specialize TStripedHashSet<TChecked>;
  TCheckedQueue = specialize TThreadSafeDeque<TChecked>;

var
  FailCopy: Boolean;

class operator TChecked.Copy(constref Source: TChecked; var Dest: TChecked);
begin
  if FailCopy and (Source.Id=2) then raise ECopyFailure.Create('Copy failed');
  Dest.Id := Source.Id;
end;

function CheckedEqual(const A,B: TChecked): Boolean;
begin
  Result := A.Id=B.Id;
end;

function CheckedHash(const A: TChecked): Cardinal;
begin
  Result := Route(A.Id);
end;

procedure TBatchTests.TestCopyFailure;
var
  S: TCheckedSet;
  Q: TCheckedQueue;
  V: TChecked;
  A: specialize TArray<TChecked>;
  I: Integer;
begin
  S := TCheckedSet.Create(@CheckedEqual,@CheckedHash);
  Q := TCheckedQueue.Create;
  try
    for I := 1 to 3 do
    begin
      V.Id := I;
      S.Add(V);
      Q.PushBack(V);
    end;
    FailCopy := True;
    try
      S.TryTakeBatch(3,A);
      Fail('Missing set copy exception');
    except
      on ECopyFailure do ;
    end;
    try
      Q.TryPopFrontBatch(3,A);
      Fail('Missing deque copy exception');
    except
      on ECopyFailure do ;
    end;
    FailCopy := False;
    AssertEquals(3,S.Count);
    AssertEquals(3,Q.Count);
    AssertTrue(S.TryTakeBatch(3,A));
    AssertTrue(Q.TryPopFrontBatch(3,A));
    for I := 0 to 2 do AssertEquals(I+1,A[I].Id);
  finally
    FailCopy := False;
    S.Free;
    Q.Free;
  end;
end;

procedure TBatchTests.TestNestedClaims;
var
  R: TParts;
  Token: ILockToken;
  A: TIntArray;
  I: Integer;
begin
  R := TStripedHashSetInteger.Create;
  try
    Token := R.Lock;
    for I := 1 to 80 do R.Add(I);
    AssertTrue(R.TryTakeBatch(32,A));
    AssertTrue(R.HasAtLeast(48));
    AssertFalse(R.TryTakeBatch(49,A));
    AssertTrue(R.TryTakeBatch(48,A));
    AssertTrue(R.IsEmpty);
  finally
    Token := nil;
    R.Free;
  end;
end;

const
  Total = 4096;
  Consumers = 4;
  BatchSize = 16;

type
  TMode = (Queue, Plain, Striped);
  TWorker = class(TThread)
    Q: TQueue;
    R: TParts;
    S: TKeys;
    Gate,Done: TEvent;
    Id: Integer;
    Values: array[0..Total div Consumers-1] of Integer;
    procedure Execute; override;
  end;

procedure TWorker.Execute;
var
  A: TIntArray;
  I,J: Integer;
  Ok: Boolean;
  Deadline: QWord;
begin
  try
    if Gate.WaitFor(15000)<>wrSignaled then raise Exception.Create('Start timeout');
    if Id=Consumers then
    begin
      for I := 0 to Total-1 do
        if Assigned(Q) then Q.PushBack(I)
        else if Assigned(S) then S.Add(I)
        else R.Add(I);
      Exit;
    end;
    Deadline := GetTickCount64+15000;
    I := 0;
    while I<Length(Values) do
    begin
      if Assigned(Q) then
      begin
        if Odd(Id) then Ok := Q.TryPopBackBatch(BatchSize,A)
        else Ok := Q.TryPopFrontBatch(BatchSize,A);
      end
      else if Assigned(S) then Ok := S.TryTakeBatch(BatchSize,A)
      else Ok := R.TryTakeBatch(BatchSize,A);
      if Ok then
      begin
        if Length(A)<>BatchSize then raise Exception.Create('Partial claim');
        for J := 0 to High(A) do Values[I+J] := A[J];
        Inc(I,BatchSize);
      end
      else
      begin
        if Length(A)<>0 then raise Exception.Create('Nonempty failed claim');
        if GetTickCount64>Deadline then raise Exception.Create('Worker stalled');
        Sleep(1);
      end;
    end;
  finally
    Done.SetEvent;
  end;
end;

procedure RunWorkers(Mode: TMode);
var
  Q: TQueue;
  R: TParts;
  S: TKeys;
  Workers: array[0..Consumers] of TWorker;
  Gate: TEvent;
  I,V: Integer;
  Seen: array[0..Total-1] of Boolean;
begin
  Q := nil;
  R := nil;
  S := nil;
  case Mode of
    Queue: Q := TQueue.Create;
    Plain: S := TThreadSafeHashSetInteger.Create;
    Striped: R := TStripedHashSetInteger.Create;
  end;
  Gate := TEvent.Create(nil,True,False,'');
  FillChar(Seen,SizeOf(Seen),0);
  for I := 0 to Consumers do
  begin
    Workers[I] := TWorker.Create(True);
    Workers[I].Id := I;
    Workers[I].Q := Q;
    Workers[I].S := S;
    Workers[I].R := R;
    Workers[I].Gate := Gate;
    Workers[I].Done := TEvent.Create(nil,True,False,'');
    Workers[I].Start;
  end;
  try
    Gate.SetEvent;
    for I := 0 to Consumers do
    begin
      if Workers[I].Done.WaitFor(30000)<>wrSignaled then Halt(92);
      Workers[I].WaitFor;
    end;
    for I := 0 to Consumers do
      if Workers[I].FatalException<>nil then
        raise Exception.Create(Exception(Workers[I].FatalException).Message);
    for I := 0 to Consumers-1 do
      for V in Workers[I].Values do
      begin
        if Seen[V] then raise Exception.Create('Duplicate claim');
        Seen[V] := True;
      end;
    if (Assigned(Q) and not Q.IsEmpty) or (Assigned(R) and not R.IsEmpty)
      or (Assigned(S) and not S.IsEmpty) then raise Exception.Create('Unclaimed item');
  finally
    for I := 0 to Consumers do
    begin
      Workers[I].Done.Free;
      Workers[I].Free;
    end;
    Gate.Free;
    Q.Free;
    R.Free;
    S.Free;
  end;
end;

procedure TBatchTests.TestConcurrentQueues;
begin
  RunWorkers(Queue);
end;

procedure TBatchTests.TestConcurrentSets;
begin
  RunWorkers(Plain);
  RunWorkers(Striped);
end;

initialization
  RegisterTest(TBatchTests);
end.
