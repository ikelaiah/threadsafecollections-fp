unit StripedHashSetTests;
{$mode objfpc}{$H+}

interface

uses fpcunit;

type
  TStripedTests = class(TTestCase)
  published
    procedure TestManagedSnapshotAndLifetime;
    procedure TestSetAlgebraAndComparers;
    procedure TestCallbacksAndFailedConstruction;
    procedure TestIndependentStripes;
    procedure TestNestedTokensExcludeWriters;
    procedure TestResizeAndContendedClaims;
    procedure TestAtomicSnapshotsAndWriterProgress;
    procedure TestOppositeOrder;
  end;

implementation

uses Classes, SysUtils, SyncObjs, testregistry, ThreadSafeCollections.HashSet,
  ThreadSafeCollections.Interfaces;

type
  TIntSet = specialize IThreadSafeHashSet<Integer>;
  TCustom = specialize TStripedHashSet<Integer>;
  TJob = (ReadOne, AddOne, RaceAdd, RaceRemove, ReplaceBatch, Observe, Exchange);
  TWorker = class(TThread)
    Target, Source: TIntSet;
    Job: TJob;
    Id, Wins: Integer;
    Started, Done: TEvent;
    Gate: TEvent;
    constructor Create(const ATarget: TIntSet; AJob: TJob; AId: Integer);
    destructor Destroy; override;
    procedure Execute; override;
  end;

const
  Keys = 4096;
  Batch: array[0..15] of Integer = (0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15);

constructor TWorker.Create(const ATarget: TIntSet; AJob: TJob; AId: Integer);
begin
  inherited Create(True);
  Target := ATarget;
  Job := AJob;
  Id := AId;
  Started := TEvent.Create(nil, True, False, '');
  Done := TEvent.Create(nil, True, False, '');
end;

destructor TWorker.Destroy;
begin
  inherited Destroy;
  Started.Free;
  Done.Free;
end;

procedure TWorker.Execute;
var
  I, K, Size: Integer;
  Items: specialize TArray<Integer>;
begin
  try
    Started.SetEvent;
    if Assigned(Gate) and (Gate.WaitFor(10000) <> wrSignaled) then
      raise Exception.Create('start gate timeout');
    case Job of
      ReadOne: Wins := Ord(Target.Contains(Id));
      AddOne: Wins := Ord(Target.Add(Id));
      RaceAdd, RaceRemove:
        for I := 0 to Keys-1 do
        begin
          K := (I + Id*19) mod Keys;
          if Job = RaceAdd then Inc(Wins, Ord(Target.Add(K)))
          else Inc(Wins, Ord(Target.Remove(K)));
        end;
      ReplaceBatch:
        for I := 1 to 300 do
        begin
          Target.AddRange(Batch);
          if Target.RemoveRange(Batch) <> Length(Batch) then
            raise Exception.Create('incomplete removal');
          Inc(Wins);
        end;
      Observe:
        for I := 1 to 300 do
        begin
          Size := Target.Count;
          Items := Target.ToArray;
          if not (Size in [0,16]) or not (Length(Items) in [0,16]) then
            raise Exception.Create('partial batch visible');
          Inc(Wins);
        end;
      Exchange:
        for I := 1 to 40 do
        begin
          Target.UnionWith(Source);
          Target.IntersectWith(Source);
          if not Target.SetEquals(Source) then raise Exception.Create('mismatch');
          Inc(Wins);
        end;
    end;
  finally
    Done.SetEvent;
  end;
end;

procedure Join(Worker: TWorker);
begin
  if Worker.Done.WaitFor(60000) <> wrSignaled then
  begin
    // Waiting in a destructor would mask a deadlock. Fail this process.
    WriteLn(StdErr, 'Striped worker timed out: ', Worker.Job);
    Halt(91);
  end;
  Worker.WaitFor;
  if Worker.FatalException <> nil then
    raise Exception.Create('worker failed: ' + Exception(Worker.FatalException).Message);
end;

procedure TStripedTests.TestManagedSnapshotAndLifetime;
var
  S: TStripedHashSetString;
  V: string;
  Count: Integer;
begin
  S := TStripedHashSetString.Create;
  try
    S.AddRange(['first','second','third','first']);
    AssertEquals(3, S.Count);
    Count := 0;
    for V in S do
    begin
      AssertTrue(S.Remove(V));
      Inc(Count);
    end;
    AssertEquals(3, Count);
    AssertTrue(S.IsEmpty);
    AssertTrue(S.Toggle('x'));
    AssertFalse(S.Toggle('x'));
    AssertTrue(S.Add('last'));
    AssertTrue(S.TryTake(V));
    AssertEquals('last', V);
    AssertFalse(S.TryTake(V));
    AssertEquals('', V);
  finally
    S.Free;
  end;
end;

function ModHash(const V: Integer): Cardinal;
begin
  Result := 0;
end;

function ModEqual(const A, B: Integer): Boolean;
begin
  Result := A mod 10 = B mod 10;
end;

procedure TStripedTests.TestSetAlgebraAndComparers;
var
  A, B, C: TIntSet;
  V: Integer;
begin
  A := TStripedHashSetInteger.Create;
  B := TThreadSafeHashSetInteger.Create;
  C := TCustom.Create(@ModEqual, @ModHash);
  C.AddRange([1,11,2,3]);
  AssertTrue(C.TryGetValue(11,V));
  AssertEquals(1,V);
  A.AddRange([11,2,3]);
  AssertFalse(A.SetEquals(C));
  AssertFalse(C.SetEquals(A));
  B.AddRange([1,2,3]);
  AssertTrue(B.SetEquals(C));
  AssertTrue(C.SetEquals(B));
  AssertTrue(A.Overlaps(B));
  A.IntersectWith(B);
  AssertEquals(2,A.Count);
  A.UnionWith(B);
  AssertTrue(A.SetEquals(B));
  A.ExceptWith(B);
  AssertTrue(A.IsEmpty);
  A.AddRange(B);
  A.AddRange(A);
  A.IntersectWith(A);
  AssertEquals(3,A.RemoveRange(A));
  AssertEquals(0,A.RemoveRange(B));
  AssertFalse(A.Overlaps(nil));
  AssertFalse(A.SetEquals(nil));
  C.IntersectWith(nil);
  AssertTrue(C.IsEmpty);
end;

function FailingHash(const V: Integer): Cardinal;
begin
  if V = 42 then raise EArgumentException.Create('expected');
  Result := IntegerHash(V);
end;

procedure TStripedTests.TestCallbacksAndFailedConstruction;
var
  S: TIntSet;
  W: TWorker;
begin
  try
    S := TCustom.Create(nil, @IntegerHash);
    Fail('nil comparer accepted');
  except
    on E: Exception do if E is EAssertionFailedError then raise;
  end;
  try
    S := TCustom.Create(@IntegerEquals, nil);
    Fail('nil hash accepted');
  except
    on E: Exception do if E is EAssertionFailedError then raise;
  end;
  S := TCustom.Create(@IntegerEquals, @FailingHash);
  try
    S.AddRange([1,42]);
    Fail('callback exception swallowed');
  except
    on EArgumentException do ;
  end;
  W := TWorker.Create(S, Observe, 0);
  S.Clear;
  try
    W.Start;
    Join(W);
    AssertEquals(300, W.Wins);
  finally
    W.Free;
  end;
end;

var
  Entered, ResumeReader: TEvent;

function BlockingEqual(const A, B: Integer): Boolean;
begin
  if A = 1 then
  begin
    Entered.SetEvent;
    if ResumeReader.WaitFor(15000) <> wrSignaled then
      raise Exception.Create('reader timed out');
  end;
  Result := A = B;
end;

procedure TStripedTests.TestIndependentStripes;
var
  S: TIntSet;
  Reader, Writer: TWorker;
begin
  Entered := TEvent.Create(nil,True,False,'');
  ResumeReader := TEvent.Create(nil,True,False,'');
  S := TCustom.Create(@BlockingEqual, @IntegerHash);
  S.Add(1);
  Reader := TWorker.Create(S, ReadOne, 1);
  Writer := TWorker.Create(S, AddOne, 2);
  try
    Reader.Start;
    try
      AssertTrue(Entered.WaitFor(5000) = wrSignaled);
      Writer.Start;
      AssertTrue(Writer.Done.WaitFor(5000) = wrSignaled);
    finally
      ResumeReader.SetEvent;
    end;
    Join(Reader);
    Join(Writer);
    AssertEquals(1, Reader.Wins);
    AssertEquals(1, Writer.Wins);
  finally
    Writer.Free;
    Reader.Free;
    Entered.Free;
    ResumeReader.Free;
  end;
end;

procedure TStripedTests.TestNestedTokensExcludeWriters;
var
  S: TIntSet;
  W: TWorker;
  Outer, Inner: ILockToken;
begin
  S := TStripedHashSetInteger.Create;
  W := TWorker.Create(S, AddOne, 52);
  try
    Outer := S.Lock;
    try
      Inner := S.Lock;
      S.AddRange(Batch);
      Inner.Release;
      Inner.Release;
      W.Start;
      AssertTrue(W.Started.WaitFor(5000) = wrSignaled);
      AssertTrue(W.Done.WaitFor(40) = wrTimeout);
      AssertEquals(16, Length(S.ToArray));
    finally
      Outer := nil;
    end;
    Join(W);
    AssertEquals(17,S.Count);
  finally
    W.Free;
  end;
end;

procedure RunGroup(const S: TIntSet; Job: TJob; Expected: Integer);
var
  Pool: array[0..5] of TWorker;
  Gate: TEvent;
  I, Total: Integer;
begin
  FillChar(Pool, SizeOf(Pool), 0);
  Gate := TEvent.Create(nil,True,False,'');
  try
    for I := 0 to High(Pool) do
    begin
      Pool[I] := TWorker.Create(S, Job, I);
      if (Job = Observe) and (I = 0) then Pool[I].Job := ReplaceBatch;
      Pool[I].Gate := Gate;
      Pool[I].Start;
    end;
    Total := 0;
    Gate.SetEvent;
    for I := 0 to High(Pool) do
    begin
      Join(Pool[I]);
      Inc(Total, Pool[I].Wins);
    end;
    TAssert.AssertEquals(Expected, Total);
  finally
    Gate.SetEvent;
    for I := 0 to High(Pool) do Pool[I].Free;
    Gate.Free;
  end;
end;

procedure TStripedTests.TestResizeAndContendedClaims;
var
  S: TIntSet;
  I, Round: Integer;
begin
  S := TStripedHashSetInteger.Create(4);
  for Round := 1 to 2 do
  begin
    RunGroup(S, RaceAdd, Keys);
    AssertEquals(Keys, S.Count);
    for I := 0 to Keys-1 do AssertTrue(S.Contains(I));
    RunGroup(S, RaceRemove, Keys);
    AssertTrue(S.IsEmpty);
  end;
end;

procedure TStripedTests.TestAtomicSnapshotsAndWriterProgress;
var S: TIntSet;
begin
  S := TStripedHashSetInteger.Create;
  RunGroup(S, Observe, 1800);
  AssertTrue(S.IsEmpty);
end;

procedure TStripedTests.TestOppositeOrder;
var
  A, B: TIntSet;
  AB, BA: TWorker;
begin
  A := TStripedHashSetInteger.Create;
  B := TStripedHashSetInteger.Create;
  A.AddRange(Batch);
  B.AddRange(Batch);
  AB := TWorker.Create(A, Exchange, 0);
  BA := TWorker.Create(B, Exchange, 1);
  try
    AB.Source := B;
    BA.Source := A;
    AB.Start;
    BA.Start;
    Join(AB);
    Join(BA);
    AssertEquals(80, AB.Wins + BA.Wins);
  finally
    AB.Free;
    BA.Free;
  end;
end;

initialization
  RegisterTest(TStripedTests);
end.
