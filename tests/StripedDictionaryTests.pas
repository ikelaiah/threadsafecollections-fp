unit StripedDictionaryTests;
{$mode objfpc}{$H+}

interface

uses fpcunit;

type
  TStripedDictionaryTests = class(TTestCase)
  published
    procedure TestConfiguration;
    procedure TestInterfaceAndSnapshot;
    procedure TestCollisionsAndHashCalls;
    procedure TestManagedValues;
    procedure TestRetryAndExceptions;
    procedure TestModel;
    procedure TestIndependentStripes;
    procedure TestNestedTokens;
    procedure TestProgressUnderReaders;
    procedure TestRacingClaimsAndIncrements;
    procedure TestSnapshotsAndOppositeCopies;
  end;

implementation

uses Classes, SysUtils, Generics.Collections, SyncObjs, testregistry, ThreadSafeCollections.Interfaces,
  ThreadSafeCollections.Dictionary;

type
  TMap = specialize TStripedDictionary<Integer,Integer>;
  IMap = specialize IThreadSafeDictionary<Integer,Integer>;
  TPairs = specialize TPairArray<Integer,Integer>;
  TWords = specialize TStripedDictionary<string,string>;
  EInjected = class(Exception);

procedure TStripedDictionaryTests.TestConfiguration;
var
  D: TMap;
  N: Integer;
begin
  for N in [4,8,16,32,64] do
  begin
    D := TMap.Create(0,N);
    try
      AssertEquals(N, D.StripeCount);
      AssertEquals(0, D.Count);
      D.Add(3,4);
      AssertEquals(4, D[3]);
    finally
      D.Free;
    end;
  end;
  for N in [0,1,3,12,128] do
    try
      TMap.Create(256,N).Free;
      Fail('invalid stripe count accepted');
    except
      on E: EArgumentOutOfRangeException do ;
    end;
  try
    TMap.Create(High(Integer)).Free;
    Fail('oversized capacity accepted');
  except
    on E: EArgumentOutOfRangeException do ;
  end;
end;

procedure TStripedDictionaryTests.TestInterfaceAndSnapshot;
var
  D: TMap;
  Shared: IMap;
  P: specialize TPair<Integer,Integer>;
  I, Sum: Integer;
begin
  D := TMap.Create;
  Shared := D;
  AssertEquals(16, D.StripeCount);
  for I := 1 to 256 do Shared[I] := I;
  AssertFalse(Shared.TryAdd(1, -1));
  try
    Shared.Add(2,-1);
    Fail('expected duplicate');
  except
    on E: EArgumentException do ;
  end;
  try
    Sum := Shared[0];
    Fail('expected missing key');
  except
    on E: EKeyNotFoundException do ;
  end;
  Shared.AddRange(Shared);
  AssertEquals(256, Length(Shared.GetKeys));
  AssertEquals(256, Length(Shared.GetValues));
  AssertTrue(Shared.ContainsValue(17));
  AssertFalse(Shared.ContainsValue(-1));
  Sum := 0;
  for P in D do
  begin
    Shared.Clear;
    AssertEquals(P.Key,P.Value);
    Inc(Sum,P.Value);
  end;
  AssertEquals(32896,Sum);
  AssertEquals(0,Shared.Count);
end;

var
  Calls: Integer;

function Collision(const K: Integer): Cardinal;
begin
  Inc(Calls);
  if K = -1 then raise EInjected.Create('hash');
  Result := $FFFFFFFF;
end;

function SameMod(const A,B: Integer): Boolean;
begin
  if B = -2 then raise EInjected.Create('compare');
  Result := (A mod 1000) = (B mod 1000);
end;

procedure TStripedDictionaryTests.TestCollisionsAndHashCalls;
var
  D: TMap;
  I,V: Integer;
begin
  D := TMap.Create(@Collision,@SameMod,4,64);
  try
    Calls := 0;
    for I := 0 to 299 do D.Add(I,I);
    AssertEquals(300,Calls);
    AssertFalse(D.TryAdd(1002,0));
    AssertEquals(2,D[1002]);
    AssertEquals(302,Calls);
    try
      D.Add(-1,0);
      Fail('expected hash error');
    except
      on E: EInjected do ;
    end;
    try
      D.Add(-2,0);
      Fail('expected equality error');
    except
      on E: EInjected do ;
    end;
    for I := 0 to 299 do
    begin
      AssertTrue(D.TryRemove(1000+I,V));
      AssertEquals(I,V);
    end;
    D.TrimExcess;
    AssertFalse(D.TryRemove(0,V));
    AssertEquals(0,V);
    AssertEquals(6,D.GetOrAdd(1,6));
  finally
    D.Free;
  end;
end;

function AppendMark(const Value: string): string;
begin
  Result := Value+'!';
end;

procedure TStripedDictionaryTests.TestManagedValues;
var
  D: TWords;
  I: Integer;
  Value: string;
  Entries: specialize TPairArray<string,string>;
begin
  D := TWords.Create;
  try
    for I := 1 to 1000 do D.Add(IntToStr(I),'row'+IntToStr(I));
    AssertEquals('row1', D.GetOrAdd('1','new'));
    AssertTrue(D.TryUpdate('1','next','row1'));
    AssertFalse(D.TryUpdate('1','bad','row1'));
    AssertEquals('next!',D.AddOrUpdate('1','new',@AppendMark));
    AssertTrue(D.TryRemove('1',Value));
    AssertEquals('next!',Value);
    Entries := D.ToArray;
    D.Clear;
    D.AddRange(Entries);
    AssertEquals(999,D.Count);
    AssertEquals('row999',D['999']);
  finally
    D.Free;
  end;
  for I := 0 to High(Entries) do
    AssertEquals('row'+Entries[I].Key,Entries[I].Value);
end;

var
  RetryMap: TMap;

function Retry(const Current: Integer): Integer;
begin
  Inc(Calls);
  if Calls=1 then RetryMap[5] := 8;
  Result := Current+1;
end;

function RaiseUpdate(const Current: Integer): Integer;
begin
  Result := Current;
  raise EInjected.Create('update');
end;

procedure TStripedDictionaryTests.TestRetryAndExceptions;
begin
  RetryMap := TMap.Create;
  try
    Calls := 0;
    AssertEquals(1,RetryMap.AddOrUpdate(5,1,@Retry));
    AssertEquals(9,RetryMap.AddOrUpdate(5,1,@Retry));
    AssertEquals(2,Calls);
    try
      RetryMap.AddOrUpdate(5,1,@RaiseUpdate);
      Fail('expected updater error');
    except
      on E: EInjected do ;
    end;
    try
      RetryMap.AddOrUpdate(6,1,nil);
      Fail('nil updater accepted');
    except
      on E: EArgumentException do ;
    end;
    AssertFalse(RetryMap.ContainsKey(6));
    AssertEquals(9,RetryMap[5]);
  finally
    FreeAndNil(RetryMap);
  end;
end;

procedure TStripedDictionaryTests.TestModel;
var
  D: TMap;
  Values: array[0..250] of Integer;
  I,K,Seed,N,V,Size: Integer;
begin
  for N in [4,8,16,32,64] do
  begin
    Seed := 42;
    Size := 0;
    FillChar(Values,SizeOf(Values),0);
    D := TMap.Create(4,N);
    try
      for I := 1 to 5000 do
      begin
        Seed := (Seed * 25173 + 13849) mod 65536;
        K := Seed mod Length(Values);
        case (Seed shr 8) mod 4 of
          0: begin
            AssertEquals(Values[K]<>0,D.TryRemove(K,V));
            AssertEquals(Values[K],V);
            if V<>0 then Dec(Size);
            Values[K] := 0;
          end;
          1: begin
            AssertEquals(Values[K]=0,D.TryAdd(K,I));
            if Values[K]=0 then
            begin
              Inc(Size);
              Values[K] := I;
            end;
          end;
          2: begin
            if Values[K]=0 then Inc(Size);
            D[K] := I;
            Values[K] := I;
          end;
          3: begin
            AssertEquals(Values[K]<>0,D.TryGetValue(K,V));
            if Values[K]<>0 then AssertEquals(Values[K],V);
          end;
        end;
        if I mod 101=0 then
        begin
          D.TrimExcess;
          AssertEquals(Size,D.Count);
        end;
      end;
      AssertEquals(Size,D.Count);
      for K := 0 to High(Values) do
      begin
        AssertEquals(Values[K]<>0,D.ContainsKey(K));
        if Values[K]<>0 then AssertEquals(Values[K],D[K]);
      end;
    finally
      D.Free;
    end;
  end;
end;

type
  TJob = (ReadOne, WriteOne, Claim, Take, Bump, Publish, Observe, Exchange, ReadLoop);
  TWorker = class(TThread)
    Map: TMap;
    Source: IMap;
    Started, Done, Gate: TEvent;
    Job: TJob;
    Wins, StopFlag: Integer;
    constructor Create(D: TMap; AJob: TJob);
    destructor Destroy; override;
    procedure Execute; override;
  end;

const
  KeyCount = 2048;

constructor TWorker.Create(D: TMap; AJob: TJob);
begin
  inherited Create(True);
  Map := D;
  Job := AJob;
  Started := TEvent.Create(nil,True,False,'');
  Done := TEvent.Create(nil,True,False,'');
end;

destructor TWorker.Destroy;
begin
  inherited Destroy;
  Started.Free;
  Done.Free;
end;

function PlusOne(const V: Integer): Integer;
begin
  Result := V+1;
end;

procedure TWorker.Execute;
var
  I,J,V: Integer;
  Batch: TPairs;
begin
  try
    Started.SetEvent;
    if (Job<>ReadLoop) and Assigned(Gate) and (Gate.WaitFor(10000)<>wrSignaled) then
      raise Exception.Create('start gate timeout');
    case Job of
      ReadLoop: repeat
        if not Map.ContainsKey(0) then raise Exception.Create('lost key');
        if Wins=0 then Gate.SetEvent;
        Inc(Wins);
      until InterlockedCompareExchange(StopFlag,0,0)<>0;
      ReadOne: Wins := Ord(Map.ContainsKey(0));
      WriteOne: Wins := Ord(Map.TryAdd(1,1));
      Claim: for I := 1 to KeyCount do
        if Map.TryAdd(I,I) then Inc(Wins);
      Take: for I := 1 to KeyCount do
        if Map.TryRemove(I,V) then
        begin
          if I<>V then raise Exception.Create('wrong claim');
          Inc(Wins);
        end;
      Bump: for I := 1 to KeyCount do Map.AddOrUpdate(0,1,@PlusOne);
      Publish: begin
        SetLength(Batch,32);
        for I := 1 to 250 do
        begin
          for J := 0 to High(Batch) do
          begin
            Batch[J].Key := J;
            Batch[J].Value := I;
          end;
          Map.AddRange(Batch);
        end;
      end;
      Observe: for I := 1 to 250 do
      begin
        Batch := Map.ToArray;
        if (Length(Batch)<>0) and (Length(Batch)<>32) then
          raise Exception.Create('partial batch');
        for J := 1 to High(Batch) do
          if Batch[0].Value<>Batch[J].Value then raise Exception.Create('mixed batch');
      end;
      Exchange: for I := 1 to 250 do Map.AddRange(Source);
    end;
  finally
    Done.SetEvent;
  end;
end;

procedure Join(W: TWorker);
begin
  TAssert.AssertTrue('worker timeout', W.Done.WaitFor(30000)=wrSignaled);
  W.WaitFor;
  if Assigned(W.FatalException) then TAssert.Fail(Exception(W.FatalException).Message);
end;

var
  Entered, ResumeReader: TEvent;

function RouteHash(const K: Integer): Cardinal;
begin
  // Adjacent upper-bit stripes in a 64-way dictionary.
  Result := Cardinal(K) shl 25;
end;

function PauseReader(const A,B: Integer): Boolean;
begin
  Entered.SetEvent;
  if ResumeReader.WaitFor(15000)<>wrSignaled then raise Exception.Create('reader timeout');
  Result := A=B;
end;

procedure TStripedDictionaryTests.TestIndependentStripes;
var
  D: TMap;
  Reader,Writer: TWorker;
begin
  D := TMap.Create(@RouteHash,@PauseReader,256,64);
  D.Add(0,0);
  Entered := TEvent.Create(nil,True,False,'');
  ResumeReader := TEvent.Create(nil,True,False,'');
  Reader := TWorker.Create(D,ReadOne);
  Writer := TWorker.Create(D,WriteOne);
  try
    Reader.Start;
    try
      AssertTrue(Entered.WaitFor(5000)=wrSignaled);
      Writer.Start;
      AssertTrue(Writer.Done.WaitFor(5000)=wrSignaled);
    finally
      ResumeReader.SetEvent;
    end;
    Join(Reader);
    Join(Writer);
    AssertEquals(1,Reader.Wins);
    AssertEquals(1,Writer.Wins);
  finally
    Writer.Free;
    Reader.Free;
    ResumeReader.Free;
    Entered.Free;
    D.Free;
  end;
end;

procedure TStripedDictionaryTests.TestProgressUnderReaders;
var
  D: TMap;
  Readers: array[0..3] of TWorker;
  Writer,W: TWorker;
  I: Integer;
begin
  D := TMap.Create;
  D.Add(0,0);
  Writer := TWorker.Create(D,Publish);
  FillChar(Readers, SizeOf(Readers), 0);
  try
    for I := 0 to High(Readers) do
    begin
      Readers[I] := TWorker.Create(D,ReadLoop);
      Readers[I].Gate := TEvent.Create(nil,True,False,'');
      Readers[I].Start;
      AssertTrue(Readers[I].Gate.WaitFor(5000)=wrSignaled);
    end;
    Writer.Start;
    Join(Writer);
    for W in Readers do InterlockedExchange(W.StopFlag,1);
    for W in Readers do Join(W);
    AssertEquals(250,D[0]);
  finally
    for W in Readers do
      if Assigned(W) then InterlockedExchange(W.StopFlag,1);
    for W in Readers do
      if Assigned(W) then
      begin
        W.WaitFor;
        W.Gate.Free;
        W.Free;
      end;
    Writer.Free;
    D.Free;
  end;
end;

procedure TStripedDictionaryTests.TestNestedTokens;
var
  D: TMap;
  W: TWorker;
  Outer,Inner: ILockToken;
begin
  D := TMap.Create;
  W := TWorker.Create(D,WriteOne);
  try
    Outer := D.Lock;
    try
      Inner := D.Lock;
      Inner.Release;
      Inner.Release;
      D.Add(0,1);
      W.Start;
      AssertTrue(W.Started.WaitFor(5000)=wrSignaled);
      AssertTrue(W.Done.WaitFor(40)=wrTimeout);
      AssertEquals(1,Length(D.ToArray));
    finally
      Outer := nil;
    end;
    Join(W);
    AssertEquals(2,D.Count);
  finally
    W.Free;
    D.Free;
  end;
end;

function Race(D: TMap; Job: TJob): Integer;
var
  Gate: TEvent;
  Pool: array[0..3] of TWorker;
  I: Integer;
begin
  Gate := TEvent.Create(nil,True,False,'');
  FillChar(Pool, SizeOf(Pool), 0);
  try
    for I := 0 to High(Pool) do
    begin
      Pool[I] := TWorker.Create(D,Job);
      if (Job=Observe) and (I=0) then Pool[I].Job := Publish;
      Pool[I].Gate := Gate;
      Pool[I].Start;
    end;
    Gate.SetEvent;
    Result := 0;
    for I := 0 to High(Pool) do
    begin
      Join(Pool[I]);
      Inc(Result,Pool[I].Wins);
    end;
  finally
    Gate.SetEvent;
    for I := 0 to High(Pool) do Pool[I].Free;
    Gate.Free;
  end;
end;

procedure TStripedDictionaryTests.TestRacingClaimsAndIncrements;
var
  D: TMap;
  I: Integer;
begin
  D := TMap.Create(4,8);
  try
    for I := 1 to 2 do
    begin
      AssertEquals(KeyCount,Race(D,Claim));
      AssertEquals(KeyCount,D.Count);
      AssertEquals(KeyCount,Race(D,Take));
      AssertEquals(0,D.Count);
    end;
    Race(D,Bump);
    AssertEquals(4*KeyCount,D[0]);
  finally
    D.Free;
  end;
end;

procedure TStripedDictionaryTests.TestSnapshotsAndOppositeCopies;
var
  A,B: TMap;
  KeepA,KeepB: IMap;
  AB,BA: TWorker;
begin
  A := TMap.Create;
  KeepA := A;
  B := TMap.Create;
  KeepB := B;
  Race(A,Observe);
  AssertEquals(32,A.Count);
  B.Add(33,33);
  AB := TWorker.Create(A,Exchange);
  BA := TWorker.Create(B,Exchange);
  try
    AB.Source := KeepB;
    BA.Source := KeepA;
    AB.Start;
    BA.Start;
    Join(AB);
    Join(BA);
    AssertEquals(33,A.Count);
    AssertEquals(33,B.Count);
  finally
    AB.Free;
    BA.Free;
  end;
end;

initialization
  RegisterTest(TStripedDictionaryTests);
end.
