unit AtomicWorkflowTests;

{$mode objfpc}{$H+}

interface

uses fpcunit;

type
  TAtomicWorkflowTests = class(TTestCase)
  published
    procedure TestDictionaryManagedValues;
    procedure TestRetryReentryAndException;
    procedure TestSetAndReadOnlySnapshot;
    procedure TestConcurrentClaimsAndIncrements;
    procedure TestRandomizedHistories;
    procedure TestOverlappingHistories;
  end;

implementation

uses Classes, SysUtils, SyncObjs, testregistry, ThreadSafeCollections.Interfaces,
  ThreadSafeCollections.Dictionary, ThreadSafeCollections.HashSet;

type
  TMap = specialize TThreadSafeDictionary<Integer, Integer>;
  TWords = specialize TThreadSafeDictionary<string, string>;
  TSnapshot = specialize TReadOnlySnapshot<string>;
  EUpdateError = class(Exception);

function IncrementValue(const Current: Integer): Integer;
begin
  Result := Current + 1;
end;

function AppendMark(const Current: string): string;
begin
  Result := Current + '!';
end;

procedure TAtomicWorkflowTests.TestDictionaryManagedValues;
var
  D: TWords;
  V: string;
begin
  D := TWords.Create;
  try
    AssertEquals('one', D.GetOrAdd('k', 'one'));
    AssertEquals('one', D.GetOrAdd('k', 'two'));
    AssertFalse(D.TryUpdate('missing', 'new', ''));
    AssertFalse(D.TryUpdate('k', 'new', 'wrong'));
    AssertTrue(D.TryUpdate('k', 'new', 'one'));
    AssertEquals('new!', D.AddOrUpdate('k', 'first', @AppendMark));
    AssertTrue(D.TryRemove('k', V));
    AssertEquals('new!', V);
    AssertFalse(D.TryRemove('k', V));
    AssertEquals('', V);
    AssertEquals('first', D.AddOrUpdate('k', 'first', @AppendMark));
    AssertEquals(1, D.Count);
  finally
    D.Free;
  end;
end;

var
  CallbackMap: TMap;
  Calls: Integer;

function ChangeOnce(const Current: Integer): Integer;
begin
  Inc(Calls);
  if Calls = 1 then CallbackMap.AddOrSetValue(1, 40);
  if Calls > 2 then raise Exception.Create('unexpected retry');
  Result := Current + 1;
end;

function FailUpdate(const Current: Integer): Integer;
begin
  Result := Current;
  raise EUpdateError.Create('expected');
end;

procedure TAtomicWorkflowTests.TestRetryReentryAndException;
var
  Token: ILockToken;
  V: Integer;
begin
  CallbackMap := TMap.Create;
  try
    Calls := 0;
    AssertEquals(5, CallbackMap.AddOrUpdate(1, 5, @ChangeOnce));
    AssertEquals(0, Calls);
    AssertEquals(41, CallbackMap.AddOrUpdate(1, 0, @ChangeOnce));
    AssertEquals(2, Calls);
    try
      CallbackMap.AddOrUpdate(1, 0, @FailUpdate);
      Fail('exception swallowed');
    except
      on EUpdateError do ;
    end;
    try
      CallbackMap.AddOrUpdate(2, 0, nil);
      Fail('nil updater accepted');
    except
      on EArgumentException do ;
    end;
    Token := CallbackMap.Lock;
    try
      AssertEquals(1, CallbackMap.Count);
      AssertTrue(CallbackMap.TryRemove(1, V));
      AssertEquals(41, V);
      AssertFalse(CallbackMap.TryRemove(1, V));
      AssertEquals(0, V);
    finally
      Token.Release;
    end;
  finally
    FreeAndNil(CallbackMap);
  end;
end;

procedure TAtomicWorkflowTests.TestSetAndReadOnlySnapshot;
var
  S: TThreadSafeHashSetString;
  View: TSnapshot;
  Data: specialize TArray<string>;
  V: string;
begin
  S := TThreadSafeHashSetString.Create;
  try
    AssertTrue(S.Toggle('job'));
    AssertFalse(S.Toggle('job'));
    AssertTrue(S.Toggle('work'));
    Data := S.ToArray;
    View := TSnapshot.Create(Data);
    Data[0] := 'changed';
    AssertTrue(S.TryTake(V));
    AssertEquals('work', V);
    AssertFalse(S.TryTake(V));
    AssertEquals('', V);
    AssertEquals(0, S.Count);
  finally
    S.Free;
  end;
  AssertEquals(1, View.Count);
  AssertEquals('work', View[0]);
  try
    V := View[1];
    Fail('invalid index accepted');
  except
    on ERangeError do ;
  end;
end;

const
  WorkerCount = 6;
  Iterations = 500;
type
  TWorker = class(TThread)
    Gate: TEvent;
    D: TMap;
    S: TThreadSafeHashSetInteger;
    Id, Winner, Removed, Taken, Changes: Integer;
    History: array[0..Iterations-1] of Integer;
    procedure Execute; override;
  end;

procedure TWorker.Execute;
var
  I, V: Integer;
begin
  if Gate.WaitFor(10000) <> wrSignaled then raise Exception.Create('gate');
  Winner := D.GetOrAdd(1, Id);
  if D.TryRemove(2, V) then Removed := V;
  if S.TryTake(V) then Taken := V;
  if D.TryUpdate(3, Id, 0) then Inc(Changes);
  for I := 0 to High(History) do
    History[I] := D.AddOrUpdate(4, 1, @IncrementValue);
end;

procedure TAtomicWorkflowTests.TestConcurrentClaimsAndIncrements;
var
  Pool: array[1..WorkerCount] of TWorker;
  Seen: array[1..WorkerCount * Iterations] of Boolean;
  I, J, R, T, U, V: Integer;
  D: TMap;
  S: TThreadSafeHashSetInteger;
  Gate: TEvent;
begin
  D := TMap.Create;
  S := TThreadSafeHashSetInteger.Create;
  Gate := TEvent.Create(nil, True, False, '');
  FillChar(Pool, SizeOf(Pool), 0);
  try
    D.Add(2, 7);
    D.Add(3, 0);
    S.Add(11);
    for I := 1 to WorkerCount do
    begin
      Pool[I] := TWorker.Create(True);
      Pool[I].Id := I;
      Pool[I].D := D;
      Pool[I].S := S;
      Pool[I].Gate := Gate;
      Pool[I].Start;
    end;
    Gate.SetEvent;
    R := 0;
    T := 0;
    U := 0;
    FillChar(Seen, SizeOf(Seen), 0);
    for I := 1 to WorkerCount do
    begin
      Pool[I].WaitFor;
      AssertTrue(Pool[I].FatalException = nil);
      AssertEquals(D[1], Pool[I].Winner);
      Inc(R, Pool[I].Removed);
      Inc(T, Pool[I].Taken);
      Inc(U, Pool[I].Changes);
      for J := 0 to Iterations - 1 do
      begin
        V := Pool[I].History[J];
        AssertTrue((V >= 1) and (V <= High(Seen)));
        AssertFalse(Seen[V]);
        Seen[V] := True;
        if J > 0 then AssertTrue(V > Pool[I].History[J-1]);
      end;
    end;
    AssertEquals(7, R);
    AssertEquals(11, T);
    AssertEquals(1, U);
    AssertEquals(High(Seen), D[4]);
    AssertTrue(S.IsEmpty);
  finally
    Gate.SetEvent;
    for I := 1 to WorkerCount do Pool[I].Free;
    Gate.Free;
    S.Free;
    D.Free;
  end;
end;

procedure TAtomicWorkflowTests.TestRandomizedHistories;
var
  D: TMap;
  S: TThreadSafeHashSetInteger;
  Values: array[0..31] of Integer;
  Present, Members: array[0..31] of Boolean;
  I, K, V, Expected: Integer;
  Seed: Cardinal;
begin
  D := TMap.Create;
  S := TThreadSafeHashSetInteger.Create;
  try
    FillChar(Present, SizeOf(Present), 0);
    FillChar(Members, SizeOf(Members), 0);
    FillChar(Values, SizeOf(Values), 0);
    Seed := 137;
    for I := 1 to 5000 do
    begin
      Seed := (QWord(Seed) * 48271) mod 2147483647;
      K := Seed mod 32;
      case (Seed shr 8) mod 6 of
        0: begin
          if not Present[K] then Values[K] := I;
          AssertEquals(Values[K], D.GetOrAdd(K, I));
          Present[K] := True;
        end;
        1: begin
          if Present[K] then Inc(Values[K]) else Values[K] := 1;
          AssertEquals(Values[K], D.AddOrUpdate(K, 1, @IncrementValue));
          Present[K] := True;
        end;
        2: begin
          Expected := Values[K] + (I mod 2);
          AssertEquals(Present[K] and (Expected = Values[K]), D.TryUpdate(K, I, Expected));
          if Present[K] and (Expected = Values[K]) then Values[K] := I;
        end;
        3: begin
          AssertEquals(Present[K], D.TryRemove(K, V));
          if Present[K] then AssertEquals(Values[K], V) else AssertEquals(0, V);
          Present[K] := False;
        end;
        4: begin
          Members[K] := not Members[K];
          AssertEquals(Members[K], S.Toggle(K));
        end;
        5: if S.TryTake(V) then
        begin
          AssertTrue(Members[V]);
          Members[V] := False;
        end else AssertEquals(0, S.Count);
      end;
      AssertEquals(Members[K], S.Contains(K));
      AssertEquals(Present[K], D.TryGetValue(K, V));
      if Present[K] then AssertEquals(Values[K], V);
    end;
  finally
    S.Free;
    D.Free;
  end;
end;

type
  TOperation = (ReadOrInsert, Increment, ReplaceOne, Take);
  TCall = class(TThread)
    Gate: TEvent;
    D: TMap;
    Clock: PInteger;
    Op: TOperation;
    Arg, Answer, StartedAt, FinishedAt: Integer;
    procedure Execute; override;
  end;
  TCalls = array[0..2] of TCall;

procedure TCall.Execute;
begin
  if Gate.WaitFor(10000) <> wrSignaled then raise Exception.Create('history gate');
  StartedAt := InterlockedIncrement(Clock^);
  case Op of
    ReadOrInsert: Answer := D.GetOrAdd(1, Arg);
    Increment: Answer := D.AddOrUpdate(1, Arg, @IncrementValue);
    ReplaceOne: Answer := Ord(D.TryUpdate(1, Arg, 1));
    Take: if not D.TryRemove(1, Answer) then Answer := 0;
  end;
  FinishedAt := InterlockedIncrement(Clock^);
end;

// Zero denotes absence. Accept only a serial history that also respects
// every response that occurred before the next invocation.
function Matches(const Ops: TCalls; A, B, C, Initial, Final: Integer): Boolean;
var
  Order: array[0..2] of Integer;
  I, J, State, Reply: Integer;
  Call: TCall;
begin
  Order[0] := A;
  Order[1] := B;
  Order[2] := C;
  State := Initial;
  for I := 0 to 2 do
  begin
    Call := Ops[Order[I]];
    for J := 0 to I - 1 do
      if Call.FinishedAt < Ops[Order[J]].StartedAt then Exit(False);
    case Call.Op of
      ReadOrInsert: begin
        if State = 0 then State := Call.Arg;
        Reply := State;
      end;
      Increment: begin
        if State = 0 then State := Call.Arg else Inc(State);
        Reply := State;
      end;
      ReplaceOne: begin
        Reply := Ord(State = 1);
        if State = 1 then State := Call.Arg;
      end;
      Take: begin
        Reply := State;
        State := 0;
      end;
    end;
    if Call.Answer <> Reply then Exit(False);
  end;
  Result := State = Final;
end;

procedure TAtomicWorkflowTests.TestOverlappingHistories;
var
  D: TMap;
  Gate: TEvent;
  Ops: TCalls;
  Trial, Clock, I, A, B, Initial, Final: Integer;
  Seed: Cardinal;
  Valid: Boolean;
begin
  Seed := 941;
  D := TMap.Create;
  Gate := TEvent.Create(nil, True, False, '');
  try
    for Trial := 1 to 32 do
    begin
      D.Clear;
      Initial := Trial mod 2;
      if Initial = 1 then D.Add(1, 1);
      Clock := 0;
      Gate.ResetEvent;
      FillChar(Ops, SizeOf(Ops), 0);
      try
        for I := 0 to 2 do
        begin
          Seed := (QWord(Seed) * 48271) mod 2147483647;
          Ops[I] := TCall.Create(True);
          Ops[I].Op := TOperation(Seed mod 4);
          Ops[I].Arg := I + 1;
          Ops[I].Gate := Gate;
          Ops[I].Clock := @Clock;
          Ops[I].D := D;
          Ops[I].Start;
        end;
        Gate.SetEvent;
        for I := 0 to 2 do
        begin
          while not Ops[I].Finished do Sleep(1);
          Ops[I].WaitFor;
          AssertTrue(Ops[I].FatalException = nil);
        end;
        if not D.TryGetValue(1, Final) then Final := 0;
        Valid := False;
        for A := 0 to 2 do
          for B := 0 to 2 do
            if A <> B then
              Valid := Valid or Matches(Ops, A, B, 3 - A - B, Initial, Final);
        AssertTrue('No legal history in trial ' + IntToStr(Trial), Valid);
      finally
        Gate.SetEvent;
        for I := 0 to 2 do Ops[I].Free;
      end;
    end;
  finally
    Gate.Free;
    D.Free;
  end;
end;

initialization
  RegisterTest(TAtomicWorkflowTests);
end.
