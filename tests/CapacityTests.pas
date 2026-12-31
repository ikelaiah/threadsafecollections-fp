unit CapacityTests;
{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses fpcunit;

type
  TCapacityTests = class(TTestCase)
  published
    procedure TestLimits;
    procedure TestExactLoad;
    procedure TestWrappedDeque;
    procedure TestFailedCopy;
    procedure TestCachedHashes;
    procedure TestStripedRange;
    procedure TestManagedValues;
    procedure TestConcurrentGrowth;
  end;

implementation

uses Classes, SysUtils, Generics.Collections, SyncObjs, testregistry,
  ThreadSafeCollections.Interfaces, ThreadSafeCollections.Deque,
  ThreadSafeCollections.Dictionary, ThreadSafeCollections.HashSet;

type
  TMap = specialize TThreadSafeDictionary<Integer,Integer>;
  TStriped = specialize TStripedDictionary<Integer,Integer>;
  TPairs = specialize TPairArray<Integer,Integer>;
  TSet = specialize TThreadSafeHashSet<Integer>;
  TParts = specialize TStripedHashSet<Integer>;
  TQueue = specialize TThreadSafeDeque<Integer>;
  EInjected = class(Exception);

procedure TCapacityTests.TestLimits;
var
  D: TMap;
  R: TStriped;
  S: TSet;
  P: TParts;
  Q: TQueue;
  I, N: Integer;
begin
  AssertEquals(4, BucketsForEntries(0));
  AssertEquals(4, BucketsForEntries(3));
  AssertEquals(8, BucketsForEntries(4));
  AssertEquals(1 shl 30, BucketsForEntries(805306368));
  try
    BucketsForEntries(High(Int64));
    Fail('overflow');
  except on EArgumentOutOfRangeException do ; end;
  D := TMap.Create;
  R := TStriped.Create;
  S := TThreadSafeHashSetInteger.Create;
  P := TStripedHashSetInteger.Create;
  Q := TQueue.Create;
  try
    D.Add(7,8);
    R.Add(7,8);
    S.Add(7);
    P.Add(7);
    Q.PushFront(7);
    for I := 0 to 4 do
    begin
      if I=4 then N := (1 shl 30)+1 else N := 805306369;
      repeat
        try
          case I of
            0: D.EnsureCapacity(N);
            1: R.EnsureCapacity(N);
            2: S.EnsureCapacity(N);
            3: P.EnsureCapacity(N);
            4: Q.EnsureCapacity(N);
          end;
          Fail('invalid capacity accepted');
        except on EArgumentOutOfRangeException do ; end;
        if N=-1 then Break;
        N := -1;
      until False;
    end;
    AssertEquals(8,D[7]);
    AssertEquals(8,R[7]);
    AssertTrue(S.Contains(7) and P.Contains(7));
    AssertEquals(7,Q.PopBack);
  finally
    Q.Free;
    P.Free;
    S.Free;
    R.Free;
    D.Free;
  end;
end;

procedure TCapacityTests.TestExactLoad;
var
  D: TMap;
  A: TPairs;
  I: Integer;
  Token: ILockToken;
begin
  D := TMap.Create(4);
  try
    Token := D.Lock;
    D.EnsureCapacity(192);
    AssertEquals(256,D.BucketCount);
    D.EnsureCapacity(0);
    D.EnsureCapacity(12);
    AssertEquals(256,D.BucketCount);
    D.Add(0,0);
    SetLength(A,191);
    for I := 0 to High(A) do
    begin
      A[I].Key := I+1;
      A[I].Value := -I-1;
    end;
    D.AddRange(A);
    AssertEquals(192,D.Count);
    AssertEquals(256,D.BucketCount);
    D.Add(192,-192);
    AssertEquals(512,D.BucketCount);
    D.EnsureCapacity(10000);
    AssertEquals(16384,D.BucketCount);
    for I := 0 to 192 do AssertEquals(-I,D[I]);
    D.Compact;
    AssertEquals(512,D.BucketCount);
    D.Clear;
    D.Compact;
    D.AddRange(A);
    AssertEquals(256,D.BucketCount);
  finally
    Token := nil;
    D.Free;
  end;
end;

procedure TCapacityTests.TestWrappedDeque;
var
  Q: TQueue;
  I: Integer;
  Token: ILockToken;
begin
  Q := TQueue.Create(4);
  try
    Token := Q.Lock;
    Q.PushRangeBack([1,2,3,4]);
    AssertEquals(1,Q.PopFront);
    AssertEquals(2,Q.PopFront);
    Q.PushRangeBack([5,6]);
    Q.EnsureCapacity(4);
    Q.EnsureCapacity(9);
    Q.EnsureCapacity(0);
    AssertEquals(16,Q.Capacity);
    Q.PushFront(2);
    for I := 7 to 17 do Q.PushBack(I);
    AssertEquals(16,Q.Capacity);
    for I := 2 to 17 do AssertEquals(I,Q.PopFront);
    Q.TrimExcess;
    AssertEquals(4,Q.Capacity);
  finally
    Token := nil;
    Q.Free;
  end;
end;

type
  TManaged = record
    Text: string;
    class operator Copy(constref Src: TManaged; var Dest: TManaged);
  end;
  TManagedQueue = specialize TThreadSafeDeque<TManaged>;

var CopiesLeft: Integer = -1;

class operator TManaged.Copy(constref Src: TManaged; var Dest: TManaged);
begin
  if CopiesLeft=0 then raise EInjected.Create('copy failed');
  if CopiesLeft>0 then Dec(CopiesLeft);
  Dest.Text := Src.Text;
end;

procedure TCapacityTests.TestFailedCopy;
var
  Q: TManagedQueue;
  I: Integer;
  V: TManaged;
begin
  Q := TManagedQueue.Create(4);
  try
    for I := 1 to 4 do
    begin
      V.Text := IntToStr(I);
      Q.PushBack(V);
    end;
    CopiesLeft := 1;
    try
      Q.EnsureCapacity(100);
      Fail('copy failure expected');
    except on EInjected do ; end;
    AssertEquals(4,Q.Capacity);
    AssertEquals(4,Q.Count);
    CopiesLeft := -1;
    Q.EnsureCapacity(100);
    CopiesLeft := 0;
    Q.EnsureCapacity(128);
    CopiesLeft := -1;
    for I := 1 to 4 do
    begin
      V := Q.PopFront;
      AssertEquals(IntToStr(I),V.Text);
    end;
  finally
    CopiesLeft := -1;
    Q.Free;
  end;
end;

var
  HashCalls: Integer;
  Reject: Boolean;
  ForbiddenKey: Integer = -1;

function Collide(const Key: Integer): Cardinal;
begin
  if Reject or (Key=ForbiddenKey) then raise EInjected.Create('unexpected hash');
  Inc(HashCalls);
  Result := 0;
end;

function Same(const A,B: Integer): Boolean;
begin
  if Reject then raise EInjected.Create('unexpected equality call');
  Result := A=B;
end;

procedure TCapacityTests.TestCachedHashes;
var
  D: TMap;
  R: TStriped;
  S: TSet;
  P: TParts;
  I: Integer;
  Token: ILockToken;
begin
  D := TMap.Create(@Collide,@Same);
  R := TStriped.Create(@Collide,@Same);
  S := TSet.Create(@Same,@Collide);
  P := TParts.Create(@Same,@Collide);
  try
    for I := 0 to 127 do
    begin
      D.Add(I,I);
      R.Add(I,I);
      S.Add(I);
      P.Add(I);
    end;
    Reject := True;
    D.EnsureCapacity(16384);
    R.EnsureCapacity(16384);
    Token := S.Lock;
    S.EnsureCapacity(16384);
    Token := nil;
    Token := P.Lock;
    P.EnsureCapacity(16384);
    Token := nil;
    Reject := False;
    for I := 0 to 127 do
    begin
      AssertEquals(I,D[I]);
      AssertEquals(I,R[I]);
      AssertTrue(S.Remove(I) and P.Remove(I));
    end;
    AssertTrue(S.IsEmpty and P.IsEmpty);
  finally
    Reject := False;
    Token := nil;
    P.Free;
    S.Free;
    R.Free;
    D.Free;
  end;
end;

procedure TCapacityTests.TestStripedRange;
var
  R: TStriped;
  A: TPairs;
  I,N: Integer;
  Token: ILockToken;
begin
  SetLength(A,301);
  for I := 0 to 300 do
  begin
    A[I].Key := I mod 200;
    A[I].Value := I;
  end;
  for N in [4,8,16,32,64] do
  begin
    R := TStriped.Create(@Collide,@Same,16,N);
    try
      Token := R.Lock;
      R.EnsureCapacity(200);
      R.EnsureCapacity(0);
      Token := nil;
      ForbiddenKey := 17;
      try
        R.AddRange(A);
        Fail('hash failure expected');
      except on EInjected do ; end;
      AssertEquals(17,R.Count);
      ForbiddenKey := -1;
      HashCalls := 0;
      R.AddRange(A);
      AssertEquals(301,HashCalls);
      AssertEquals(200,R.Count);
      for I := 0 to 199 do
        if I<=100 then AssertEquals(I+200,R[I]) else AssertEquals(I,R[I]);
    finally
      ForbiddenKey := -1;
      Token := nil;
      R.Free;
    end;
  end;
end;

procedure TCapacityTests.TestManagedValues;
type
  TStrings = specialize TStripedDictionary<string,IInterface>;
  TItems = specialize TPairArray<string,IInterface>;
var
  R: TStrings;
  A,B: TItems;
  P: TStripedHashSetString;
  I: Integer;
begin
  R := TStrings.Create;
  P := TStripedHashSetString.Create;
  try
    SetLength(A,1024);
    for I := 0 to High(A) do
    begin
      A[I].Key := 'item-'+IntToStr(I);
      A[I].Value := TInterfacedObject.Create;
      P.Add(A[I].Key);
    end;
    R.AddRange(A);
    B := R.ToArray;
    R.EnsureCapacity(8192);
    P.EnsureCapacity(8192);
    R.AddRange(A);
    for I := 0 to High(B) do
    begin
      AssertTrue(B[I].Value=R[B[I].Key]);
      AssertTrue(P.Contains(B[I].Key));
    end;
  finally
    P.Free;
    R.Free;
  end;
end;

type
  TWorker = class(TThread)
    D: TMap;
    R: TStriped;
    S: TSet;
    P: TParts;
    Q: TQueue;
    Id: Integer;
    Gate,Done: TEvent;
    procedure Execute; override;
  end;

procedure TWorker.Execute;
var
  I,K: Integer;
begin
  try
    if Gate.WaitFor(15000)<>wrSignaled then raise Exception.Create('start timeout');
    if Id=0 then
      for I := 5 to 15 do
      begin
        D.EnsureCapacity(1 shl I);
        R.EnsureCapacity(1 shl I);
        S.EnsureCapacity(1 shl I);
        P.EnsureCapacity(1 shl I);
        Q.EnsureCapacity(1 shl I);
        Sleep(1);
      end
    else
      for I := 0 to 4095 do
      begin
        K := (Id-1)*4096+I;
        D.Add(K,K);
        R.Add(K,K);
        S.Add(K);
        P.Add(K);
        Q.PushBack(K);
        if (D[K]<>K) or (R[K]<>K) or not S.Contains(K) or not P.Contains(K) then
          raise Exception.Create('missing entry');
      end;
  finally
    Done.SetEvent;
  end;
end;

procedure TCapacityTests.TestConcurrentGrowth;
var
  D: TMap;
  R: TStriped;
  S: TSet;
  P: TParts;
  Q: TQueue;
  Gate: TEvent;
  Workers: array[0..3] of TWorker;
  I,K: Integer;
begin
  D := TMap.Create;
  R := TStriped.Create;
  S := TThreadSafeHashSetInteger.Create;
  P := TStripedHashSetInteger.Create;
  Q := TQueue.Create;
  Gate := TEvent.Create(nil,True,False,'');
  for I := 0 to High(Workers) do
  begin
    Workers[I] := TWorker.Create(True);
    Workers[I].D := D;
    Workers[I].R := R;
    Workers[I].S := S;
    Workers[I].P := P;
    Workers[I].Q := Q;
    Workers[I].Id := I;
    Workers[I].Gate := Gate;
    Workers[I].Done := TEvent.Create(nil,True,False,'');
    Workers[I].Start;
  end;
  try
    Gate.SetEvent;
    for I := 0 to High(Workers) do
    begin
      if Workers[I].Done.WaitFor(30000)<>wrSignaled then Halt(94);
      Workers[I].WaitFor;
    end;
    for I := 0 to High(Workers) do AssertNull(Workers[I].FatalException);
    AssertEquals(12288,Q.Count);
    AssertEquals(32768,Q.Capacity);
    for I := 1 to 12288 do
    begin
      K := Q.PopFront;
      AssertTrue((K>=0) and (K<12288));
      AssertTrue(S.Remove(K) and P.Remove(K));
      AssertTrue(D.Remove(K) and R.Remove(K));
    end;
  finally
    for I := 0 to High(Workers) do
    begin
      Workers[I].Done.Free;
      Workers[I].Free;
    end;
    Gate.Free;
    Q.Free;
    P.Free;
    S.Free;
    R.Free;
    D.Free;
  end;
end;

initialization
  RegisterTest(TCapacityTests);
end.
