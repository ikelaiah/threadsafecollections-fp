unit CompactionTests;
{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses fpcunit;

type
  TCompactionTests = class(TTestCase)
  published
    procedure TestBlockAndLoadBoundaries;
    procedure TestCachedHashes;
    procedure TestStripedGrowth;
    procedure TestWrappedDeque;
    procedure TestManagedValues;
    procedure TestCopyFailure;
    procedure TestScatteredSurvivors;
    procedure TestConcurrentCompaction;
  end;

implementation

uses Classes, SysUtils, SyncObjs, testregistry, ThreadSafeCollections.Interfaces,
  ThreadSafeCollections.Deque, ThreadSafeCollections.Dictionary, ThreadSafeCollections.HashSet;

type
  TMap = specialize TThreadSafeDictionary<Integer,Integer>;
  TStriped = specialize TStripedDictionary<Integer,Integer>;
  TSet = specialize TThreadSafeHashSet<Integer>;
  TParts = specialize TStripedHashSet<Integer>;
  TQueue = specialize TThreadSafeDeque<Integer>;
  TInts = specialize TArray<Integer>;

procedure TCompactionTests.TestBlockAndLoadBoundaries;
const
  Counts: array[0..11] of Integer = (0,1,3,4,191,192,193,255,256,257,512,513);
var
  D: TMap;
  S: TSet;
  I,N: Integer;
  A: TInts;
  Token: ILockToken;
begin
  D := TMap.Create;
  S := TThreadSafeHashSetInteger.Create;
  try
    for N in Counts do
    begin
      for I := 0 to 768 do
      begin
        D.Add(I,-I);
        S.Add(I);
      end;
      for I := N to 768 do
      begin
        D.Remove(I);
        S.Remove(I);
      end;
      Token := D.Lock;
      D.Compact;
      D.Compact;
      Token := nil;
      Token := S.Lock;
      S.Compact;
      S.Compact;
      Token := nil;
      AssertEquals(RoundedCollectionCapacity((N*4+2) div 3),D.BucketCount);
      AssertEquals(N,D.Count);
      AssertEquals(N,S.Count);
      for I := 0 to N-1 do
      begin
        AssertEquals(-I,D[I]);
        AssertTrue(S.Contains(I));
      end;
      AssertTrue(S.TryTakeBatch(N,A));
      D.Clear;
    end;
  finally
    Token := nil;
    S.Free;
    D.Free;
  end;
end;

var
  RejectCallbacks: Boolean;

function Collision(const V: Integer): Cardinal;
begin
  if RejectCallbacks then raise Exception.Create('unexpected hash');
  Result := High(Cardinal);
end;

function Same(const A,B: Integer): Boolean;
begin
  if RejectCallbacks then raise Exception.Create('unexpected comparison');
  Result := A=B;
end;

procedure TCompactionTests.TestCachedHashes;
var
  D: TStriped;
  S: TParts;
  I,V: Integer;
  A: TInts;
begin
  D := TStriped.Create(@Collision,@Same);
  S := TParts.Create(@Same,@Collision);
  try
    for I := 0 to 599 do
    begin
      D.Add(I,I);
      S.Add(I);
    end;
    AssertTrue(S.TryTake(V)); // leave the take cursor at the old high bucket
    D.Remove(V);
    for I := 30 to 599 do
    begin
      D.Remove(I);
      S.Remove(I);
    end;
    RejectCallbacks := True;
    D.Compact;
    S.Compact;
    AssertTrue(S.TryTakeBatch(D.Count,A));
    RejectCallbacks := False;
    AssertTrue(S.IsEmpty);
    for V in A do AssertTrue(D.Remove(V));
    AssertTrue(D.IsEmpty);
  finally
    RejectCallbacks := False;
    S.Free;
    D.Free;
  end;
end;

procedure TCompactionTests.TestStripedGrowth;
var
  D: TStriped;
  N,I: Integer;
  Token: ILockToken;
begin
  for N in [4,8,16,32,64] do
  begin
    D := TStriped.Create(256,N);
    try
      for I := 1 to 20000 do D.Add(I,I);
      for I := 1 to 19900 do D.Remove(I);
      Token := D.Lock;
      D.Compact;
      AssertEquals(N,D.StripeCount);
      AssertEquals(100,D.Count);
      Token := nil;
      for I := 1 to 19900 do D.Add(I,I);
      for I := 1 to 20000 do AssertEquals(I,D[I]);
      D.Clear;
      D.Compact;
      AssertTrue(D.TryAdd(1,2));
    finally
      Token := nil;
      D.Free;
    end;
  end;
end;

procedure TCompactionTests.TestWrappedDeque;
var
  Q: TQueue;
  A: TInts;
  I: Integer;
  Token: ILockToken;
begin
  Q := TQueue.Create(32);
  try
    for I := 0 to 31 do Q.PushBack(I);
    AssertTrue(Q.TryPopFrontBatch(29,A));
    for I := 32 to 36 do Q.PushBack(I);
    Token := Q.Lock;
    Q.TrimExcess;
    AssertEquals(8,Q.Capacity);
    AssertEquals(36,Q.PeekBack);
    AssertEquals(29,Q.PopFront);
    Q.PushBack(37); // full ring, tail must have wrapped to zero
    Q.PushFront(29);
    AssertEquals(16,Q.Capacity);
    Q.TrimExcess;
    Token := nil;
    for I := 29 to 37 do AssertEquals(I,Q.PopFront);
    Q.TrimExcess;
    AssertEquals(4,Q.Capacity);
    Q.PushFront(9);
    AssertEquals(9,Q.PopBack);
  finally
    Token := nil;
    Q.Free;
  end;
end;

type
  TPayload = record
    Text: string;
    Owner: IInterface;
  end;
  TRecords = specialize TThreadSafeDictionary<string,TPayload>;
  TStrings = specialize TThreadSafeDeque<string>;

procedure TCompactionTests.TestManagedValues;
var
  D: TRecords;
  S: TStripedHashSetString;
  Q: TStrings;
  I: Integer;
  V: TPayload;
  A: specialize TPairArray<string,TPayload>;
  B: specialize TArray<string>;
begin
  D := TRecords.Create;
  S := TStripedHashSetString.Create;
  Q := TStrings.Create(8192);
  try
    for I := 1 to 8192 do
    begin
      V.Text := 'key-'+IntToStr(I);
      V.Owner := TInterfacedObject.Create;
      D.Add(V.Text,V);
      S.Add(V.Text);
      Q.PushBack(V.Text);
    end;
    for I := 1 to 8150 do
    begin
      D.Remove(Q.PeekFront);
      S.Remove(Q.PopFront);
    end;
    A := D.ToArray;
    B := S.ToArray;
    D.Compact;
    S.Compact;
    Q.TrimExcess;
    for I := 0 to 41 do
    begin
      AssertTrue(D[A[I].Key].Owner=A[I].Value.Owner);
      AssertEquals(A[I].Key,D[A[I].Key].Text);
      AssertTrue(S.Contains(B[I]));
      AssertEquals('key-'+IntToStr(8151+I),Q.PopFront);
    end;
  finally
    Q.Free;
    S.Free;
    D.Free;
  end;
  AssertTrue(Assigned(A[0].Value.Owner));
  AssertTrue(Length(B[0])>0);
end;

type
  EInjected = class(Exception);
  TChecked = record
    Id: Integer;
    Text: string;
    class operator Copy(constref Source: TChecked; var Dest: TChecked);
  end;
  TCheckedMap = specialize TThreadSafeDictionary<Integer,TChecked>;
  TCheckedQueue = specialize TThreadSafeDeque<TChecked>;

var
  CopiesLeft: Integer = -1;

class operator TChecked.Copy(constref Source: TChecked; var Dest: TChecked);
begin
  if CopiesLeft=0 then raise EInjected.Create('copy failure');
  if CopiesLeft>0 then Dec(CopiesLeft);
  Dest.Id := Source.Id;
  Dest.Text := Source.Text;
end;

procedure TCompactionTests.TestCopyFailure;
var
  D: TCheckedMap;
  Q: TCheckedQueue;
  V: TChecked;
  I,Before: Integer;
begin
  D := TCheckedMap.Create;
  Q := TCheckedQueue.Create(1024);
  try
    for I := 1 to 600 do
    begin
      V.Id := I;
      V.Text := IntToStr(I);
      D.Add(I,V);
      if I<=300 then Q.PushBack(V);
    end;
    for I := 301 to 600 do D.Remove(I);
    Before := D.BucketCount;
    CopiesLeft := 270;
    try
      D.Compact;
      Fail('missing copy failure in second block');
    except
      on EInjected do ;
    end;
    CopiesLeft := 2;
    try
      Q.TrimExcess;
      Fail('missing deque copy failure');
    except
      on EInjected do ;
    end;
    CopiesLeft := -1;
    AssertEquals(Before,D.BucketCount);
    AssertEquals(1024,Q.Capacity);
    AssertEquals(300,D.Count);
    D.Compact;
    Q.TrimExcess;
    for I := 1 to 300 do
    begin
      AssertEquals(IntToStr(I),D[I].Text);
      AssertEquals(I,Q.PopFront.Id);
    end;
  finally
    CopiesLeft := -1;
    Q.Free;
    D.Free;
  end;
end;

function ById(const V: TChecked): Cardinal;
begin
  Result := IntegerHash(V.Id);
end;

function EqualId(const A,B: TChecked): Boolean;
begin
  Result := A.Id=B.Id;
end;

procedure TCompactionTests.TestScatteredSurvivors;
type
  TCheckedSet = specialize TThreadSafeHashSet<TChecked>;
var
  S: TCheckedSet;
  I: Integer;
  V: TChecked;
begin
  S := TCheckedSet.Create(@EqualId,@ById);
  try
    for I := 0 to 1023 do
    begin
      V.Id := I;
      V.Text := IntToStr(I);
      S.Add(V);
    end;
    // Keep one entry in each block. No block is wholly unused.
    for I := 0 to 1023 do
      if I mod 256<>0 then
      begin
        V.Id := I;
        S.Remove(V);
      end;
    CopiesLeft := 1;
    try
      S.Compact;
      Fail('expected set copy failure');
    except
      on EInjected do ;
    end;
    AssertEquals(4,S.Count);
    CopiesLeft := -1;
    S.Compact;
    CopiesLeft := 0;
    S.Compact; // already packed, must not copy again
    CopiesLeft := -1;
    for I := 0 to 3 do
    begin
      V.Id := I*256;
      AssertTrue(S.Contains(V));
    end;
    for I := 1 to 4 do
    begin
      AssertTrue(S.TryTake(V));
      AssertEquals(IntToStr(V.Id),V.Text);
    end;
  finally
    CopiesLeft := -1;
    S.Free;
  end;
end;

type
  TWorker = class(TThread)
    D: TMap;
    R: TStriped;
    S: TParts;
    Q: TQueue;
    Id: Integer;
    Gate,Done: TEvent;
    procedure Execute; override;
  end;

procedure TWorker.Execute;
var
  I,J,K: Integer;
begin
  try
    if Gate.WaitFor(15000)<>wrSignaled then raise Exception.Create('Start timeout');
    if Id=0 then
      for I := 1 to 100 do
      begin
        D.Compact;
        R.Compact;
        S.Compact;
        Q.TrimExcess;
        Sleep(1);
      end
    else
      for I := 1 to 12 do
      begin
        for J := 1 to 1024 do
        begin
          K := Id*1024+J;
          D.Add(K,J);
          R.Add(K,J);
          S.Add(K);
          Q.PushBack(K);
        end;
        for J := 1 to 1024 do
        begin
          K := Id*1024+J;
          if (D[K]<>J) or (R[K]<>J) or not S.Remove(K) or
            not D.Remove(K) or not R.Remove(K) then
            raise Exception.Create('lost entry');
          Q.PopFront;
        end;
      end;
  finally
    Done.SetEvent;
  end;
end;

procedure TCompactionTests.TestConcurrentCompaction;
var
  D: TMap;
  R: TStriped;
  S: TParts;
  Q: TQueue;
  Gate: TEvent;
  Workers: array[0..3] of TWorker;
  I: Integer;
begin
  D := TMap.Create;
  R := TStriped.Create;
  S := TStripedHashSetInteger.Create;
  Q := TQueue.Create;
  Gate := TEvent.Create(nil,True,False,'');
  for I := 0 to High(Workers) do
  begin
    Workers[I] := TWorker.Create(True);
    Workers[I].D := D;
    Workers[I].R := R;
    Workers[I].S := S;
    Workers[I].Q := Q;
    Workers[I].Gate := Gate;
    Workers[I].Done := TEvent.Create(nil,True,False,'');
    Workers[I].Id := I;
    Workers[I].Start;
  end;
  try
    Gate.SetEvent;
    for I := 0 to High(Workers) do
    begin
      if Workers[I].Done.WaitFor(30000)<>wrSignaled then Halt(93);
      Workers[I].WaitFor;
    end;
    for I := 0 to High(Workers) do AssertNull(Workers[I].FatalException);
    AssertEquals(0,D.Count);
    AssertTrue(R.IsEmpty and S.IsEmpty and Q.IsEmpty);
  finally
    for I := 0 to High(Workers) do
    begin
      Workers[I].Done.Free;
      Workers[I].Free;
    end;
    Gate.Free;
    Q.Free;
    S.Free;
    R.Free;
    D.Free;
  end;
end;

initialization
  RegisterTest(TCompactionTests);
end.
