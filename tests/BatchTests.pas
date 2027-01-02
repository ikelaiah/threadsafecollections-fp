unit BatchTests;
{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses fpcunit;

type
  TBatchTests = class(TTestCase)
  published
    procedure TestUpToLimits;
    procedure TestUpToWrap;
    procedure TestIntegerSpans;
    procedure TestUpToManaged;
    procedure TestUpToConcurrent;
    procedure TestPeekSizes;
    procedure TestPeekWrap;
    procedure TestPeekLifetime;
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

procedure TBatchTests.TestUpToLimits;
var
  Q: TQueue;
  A: TIntArray;
begin
  Q := TQueue.Create;
  try
    AssertEquals(0,Q.PopFrontUpTo(High(Integer),A));
    Q.PushRangeBack([1,2,3]);
    AssertFalse(Q.TryPopBackBatch(4,A));
    AssertEquals(1,Q.PopFrontUpTo(1,A));
    AssertEquals(1,A[0]);
    AssertEquals(0,Q.PopBackUpTo(0,A));
    AssertEquals(0,Length(A));
    try
      Q.PopFrontUpTo(-1,A);
      Fail('negative maximum');
    except on EArgumentOutOfRangeException do ; end;
    try
      Q.PopBackUpTo(Low(Integer),A);
      Fail('negative maximum');
    except on EArgumentOutOfRangeException do ; end;
    AssertEquals(2,Q.PopBackUpTo(High(Integer),A));
    AssertEquals(2,Length(A));
    AssertEquals(3,A[0]);
    AssertEquals(2,A[1]);
    AssertEquals(0,Q.PopBackUpTo(1,A));
    AssertEquals(0,Length(A));
  finally
    Q.Free;
  end;
end;

procedure TBatchTests.TestUpToWrap;
var
  Q: TQueue;
  A: TIntArray;
  Offset,Limit,I,N: Integer;
  Back: Boolean;
  Token: ILockToken;
begin
  for Back := False to True do
    for Offset := 0 to 15 do
      for Limit := 0 to 18 do
      begin
        Q := TQueue.Create(16);
        try
          Token := Q.Lock;
          for I := 1 to Offset do Q.PushBack(-1);
          for I := 1 to Offset do Q.PopFront;
          for I := 0 to 15 do Q.PushBack(I);
          if Back then N := Q.PopBackUpTo(Limit,A)
          else N := Q.PopFrontUpTo(Limit,A);
          if Limit>16 then AssertEquals(16,N) else AssertEquals(Limit,N);
          AssertEquals(N,Length(A));
          for I := 0 to N-1 do
            if Back then AssertEquals(15-I,A[I]) else AssertEquals(I,A[I]);
          AssertEquals(16,Q.Capacity);
          AssertEquals(16-N,Q.Count);
          Q.PushFront(-1);
          Q.PushBack(16);
          AssertEquals(-1,Q.PopFront);
          for I := 0 to 15-N do
            if Back then AssertEquals(I,Q.PopFront) else AssertEquals(I+N,Q.PopFront);
          AssertEquals(16,Q.PopFront);
        finally
          Token := nil;
          Q.Free;
        end;
      end;
end;

procedure TBatchTests.TestIntegerSpans;
var
  Q: TQueue;
  Input, A: TIntArray;
  Offset, N, I: Integer;
  Small: specialize TThreadSafeDeque<Byte>;
  Bytes: specialize TArray<Byte>;
begin
  for Offset := 0 to 15 do
    for N := 0 to 18 do
    begin
      Q := TQueue.Create(16);
      try
        for I := 1 to Offset do Q.PushBack(-1);
        for I := 1 to Offset do AssertEquals(-1,Q.PopFront);
        SetLength(Input,N);
        for I := 0 to N-1 do Input[I] := Low(Integer)+I;
        Q.PushRangeBack(Input);
        AssertEquals(N,Q.Count);
        AssertTrue(Q.TryPeekFrontBatch(N,A));
        for I := 0 to N-1 do AssertEquals(Input[I],A[I]);
        AssertTrue(Q.TryPopFrontBatch(N,A));
        for I := 0 to N-1 do AssertEquals(Input[I],A[I]);
        AssertEquals(0,Q.Count);
        Q.PushFront(7);
        Q.PushRangeBack(Input);
        AssertEquals(7,Q.PopFront);
        for I := N-1 downto 0 do AssertEquals(Input[I],Q.PopBack);
      finally
        Q.Free;
      end;
    end;
  Small := specialize TThreadSafeDeque<Byte>.Create(4);
  try
    Small.PushRangeBack([1,2,3]);
    AssertEquals(2,Small.PopFrontUpTo(2,Bytes));
    Small.PushRangeBack([4,5,255]);
    AssertEquals(4,Small.PopFrontUpTo(5,Bytes));
    AssertEquals(3,Bytes[0]);
    AssertEquals(4,Bytes[1]);
    AssertEquals(5,Bytes[2]);
    AssertEquals(255,Bytes[3]);
  finally
    Small.Free;
  end;
end;

procedure TBatchTests.TestUpToManaged;
var
  Q: specialize TThreadSafeDeque<string>;
  A,B: specialize TArray<string>;
begin
  Q := specialize TThreadSafeDeque<string>.Create;
  try
    Q.PushRangeBack([IntToStr(123),IntToStr(456),IntToStr(789)]);
    AssertEquals(1,Q.PopFrontUpTo(1,A));
    AssertEquals(2,Q.PopBackUpTo(4,B));
    Q.PushBack('again');
    Q.TrimExcess;
  finally
    Q.Free;
  end;
  AssertEquals('123',A[0]);
  AssertEquals('789',B[0]);
  AssertEquals('456',B[1]);
end;

procedure TBatchTests.TestPeekSizes;
var
  Q: TQueue;
  A: TIntArray;
begin
  Q := TQueue.Create;
  try
    AssertTrue(Q.TryPeekBackBatch(0,A));
    AssertFalse(Q.TryPeekFrontBatch(1,A));
    Q.PushBack(42);
    AssertTrue(Q.TryPeekFrontBatch(1,A));
    AssertEquals(42,A[0]);
    AssertFalse(Q.TryPeekBackBatch(High(Integer),A));
    AssertEquals(0,Length(A));
    AssertTrue(Q.TryPeekFrontBatch(0,A));
    try
      Q.TryPeekFrontBatch(-1,A);
      Fail('Negative amount');
    except on EArgumentOutOfRangeException do ; end;
    try
      Q.TryPeekBackBatch(-1,A);
      Fail('Negative amount');
    except on EArgumentOutOfRangeException do ; end;
    AssertEquals(42,Q.PopBack);
  finally
    Q.Free;
  end;
end;

procedure TBatchTests.TestPeekWrap;
var
  Q: TQueue;
  A,B: TIntArray;
  I,J,K: Integer;
  Token: ILockToken;
begin
  Q := TQueue.Create(16);
  try
    Token := Q.Lock;
    for I := 0 to 15 do Q.PushBack(I);
    for I := 0 to 31 do
    begin
      for K := 0 to 16 do
      begin
        AssertTrue(Q.TryPeekFrontBatch(K,A));
        AssertTrue(Q.TryPeekBackBatch(K,B));
        AssertEquals(K,Length(A));
        AssertEquals(K,Length(B));
        for J := 0 to K-1 do
        begin
          AssertEquals(I+J,A[J]);
          AssertEquals(I+15-J,B[J]);
        end;
      end;
      AssertEquals(16,Q.Count);
      AssertEquals(16,Q.Capacity);
      AssertEquals(I,Q.PopFront);
      Q.PushBack(I+16);
    end;
    Q.PushFront(-1);
    AssertTrue(Q.TryPeekBackBatch(17,A));
    AssertTrue(Q.TryPopBackBatch(17,B));
    for I := 0 to 16 do AssertEquals(A[I],B[I]);
  finally
    Token := nil;
    Q.Free;
  end;
end;

procedure TBatchTests.TestPeekLifetime;
var
  Q: specialize TThreadSafeDeque<string>;
  A,B: specialize TArray<string>;
begin
  Q := specialize TThreadSafeDeque<string>.Create;
  try
    Q.PushRangeBack(['first',IntToStr(123),'last']);
    AssertTrue(Q.TryPeekBackBatch(2,A));
    A[0] := 'changed';
    AssertEquals('last',Q.PopBack);
    AssertTrue(Q.TryPeekFrontBatch(2,B));
    Q.Clear;
  finally
    Q.Free;
  end;
  AssertEquals('123',A[1]);
  AssertEquals('first',B[0]);
  AssertEquals('123',B[1]);
end;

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
      Q.PopBackUpTo(8,A);
      Fail('missing copy exception on short batch');
    except on ECopyFailure do ; end;
    AssertEquals(3,Q.Count);
    AssertTrue(Q.TryPeekFrontBatch(1,A));
    AssertTrue(Q.TryPeekBackBatch(1,A));
    try
      Q.TryPeekBackBatch(2,A);
      Fail('Missing peek copy exception');
    except on ECopyFailure do ; end;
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
  TMode = (Queue, Plain, Striped, Bounded);
  TWorker = class(TThread)
    Q: TQueue;
    R: TParts;
    S: TKeys;
    Gate,Done: TEvent;
    Id: Integer;
    UpTo: Boolean;
    Values: array[0..Total div Consumers-1] of Integer;
    procedure Execute; override;
  end;

procedure TWorker.Execute;
var
  A: TIntArray;
  I,J,N: Integer;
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
      N := BatchSize;
      if UpTo then
      begin
        N := 23;
        if Length(Values)-I<N then N := Length(Values)-I;
        if Odd(Id) then N := Q.PopBackUpTo(N,A)
        else N := Q.PopFrontUpTo(N,A);
        Ok := N>0;
      end
      else if Assigned(Q) then
      begin
        // A preview is consistent but can go stale before the claim.
        if Odd(Id) then Ok := Q.TryPeekBackBatch(BatchSize,A)
        else Ok := Q.TryPeekFrontBatch(BatchSize,A);
        if Ok then
        begin
          if Length(A)<>BatchSize then raise Exception.Create('Partial preview');
          for J := 1 to High(A) do
            if (Odd(Id) and (A[J]>=A[J-1])) or
               (not Odd(Id) and (A[J]<=A[J-1])) then
              raise Exception.Create('Out of order preview');
        end
        else if Length(A)<>0 then raise Exception.Create('Nonempty failed preview');
        if Odd(Id) then Ok := Q.TryPopBackBatch(BatchSize,A)
        else Ok := Q.TryPopFrontBatch(BatchSize,A);
      end
      else if Assigned(S) then Ok := S.TryTakeBatch(BatchSize,A)
      else Ok := R.TryTakeBatch(BatchSize,A);
      if Ok then
      begin
        if Length(A)<>N then raise Exception.Create('Partial claim');
        for J := 0 to High(A) do Values[I+J] := A[J];
        Inc(I,N);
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
    Queue,Bounded: Q := TQueue.Create;
    Plain: S := TThreadSafeHashSetInteger.Create;
    Striped: R := TStripedHashSetInteger.Create;
  end;
  Gate := TEvent.Create(nil,True,False,'');
  FillChar(Seen,SizeOf(Seen),0);
  for I := 0 to Consumers do
  begin
    Workers[I] := TWorker.Create(True);
    Workers[I].Id := I;
    Workers[I].UpTo := Mode=Bounded;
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

procedure TBatchTests.TestUpToConcurrent;
begin
  RunWorkers(Bounded);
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
