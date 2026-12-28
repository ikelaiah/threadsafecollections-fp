unit ThreadSafeCollections.DictionaryLockTests;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, SysUtils, SyncObjs, fpcunit, testregistry,
  ThreadSafeCollections.Dictionary, ThreadSafeCollections.Interfaces;

type
  TDictionaryLockTests = class(TTestCase)
  published
    procedure TestConcurrentGrowthAndSnapshots;
    procedure TestNestedTokenExcludesReaders;
    procedure TestReentrantHashException;
  end;

implementation

type
  TStringMap = specialize TThreadSafeDictionary<string, Integer>;
  TIntMap = specialize TThreadSafeDictionary<Integer, Integer>;

  TGrowthWorker = class(TThread)
    Map: TStringMap;
    Gate: TEvent;
    Index, Wins: Integer;
    procedure Execute; override;
  end;

  TReader = class(TThread)
    Map: TIntMap;
    Started, Done: TEvent;
    Value: Integer;
    procedure Execute; override;
  end;

const
  KeyCount = 2048;

procedure TGrowthWorker.Execute;
var
  I, K, V: Integer;
  Key: string;
  Snapshot: specialize TPairArray<string, Integer>;
begin
  Gate.WaitFor(INFINITE);
  case Index of
    0..2:
      // Each worker competes for every key in a different order.
      for I := 0 to KeyCount - 1 do
      begin
        K := (I + Index * 997) mod KeyCount;
        Key := IntToStr(K);
        if Map.TryAdd(Key, K) then Inc(Wins);
        if not Map.TryGetValue(Key, V) or (V <> K) then
          raise Exception.Create('Missing or changed key ' + Key);
      end;
    3:
      for I := KeyCount to 2 * KeyCount - 1 do
      begin
        Key := IntToStr(I);
        Map.Add(Key, I);
        Map.AddOrSetValue(Key, -I);
      end;
    4:
      for I := 1 to 12 do
      begin
        Map.TrimExcess;
        Snapshot := Map.ToArray;
        for K := 0 to High(Snapshot) do
          if Snapshot[K].Key <> IntToStr(Abs(Snapshot[K].Value)) then
            raise Exception.Create('Inconsistent dictionary snapshot');
        Sleep(1);
      end;
  end;
end;

procedure TDictionaryLockTests.TestConcurrentGrowthAndSnapshots;
var
  Workers: array[0..4] of TGrowthWorker;
  Map: TStringMap;
  Gate: TEvent;
  I, V, Wins: Integer;
begin
  Map := TStringMap.Create(4);
  Gate := TEvent.Create(nil, True, False, '');
  FillChar(Workers, SizeOf(Workers), 0);
  try
    for I := 0 to High(Workers) do
    begin
      Workers[I] := TGrowthWorker.Create(True);
      Workers[I].Map := Map;
      Workers[I].Gate := Gate;
      Workers[I].Index := I;
      Workers[I].Start;
    end;
    Gate.SetEvent;
    Wins := 0;
    for I := 0 to High(Workers) do
    begin
      Workers[I].WaitFor;
      if Assigned(Workers[I].FatalException) then
        Fail(Exception(Workers[I].FatalException).Message);
      Inc(Wins, Workers[I].Wins);
    end;
    AssertEquals(KeyCount, Wins);
    AssertEquals(2 * KeyCount, Map.Count);
    for I := 0 to 2 * KeyCount - 1 do
    begin
      AssertTrue(Map.TryGetValue(IntToStr(I), V));
      if I < KeyCount then AssertEquals(I, V) else AssertEquals(-I, V);
    end;
  finally
    Gate.SetEvent;
    for I := 0 to High(Workers) do Workers[I].Free;
    Gate.Free;
    Map.Free;
  end;
end;

procedure TReader.Execute;
begin
  Started.SetEvent;
  if not Map.TryGetValue(1, Value) then
    raise Exception.Create('Reader lost key 1');
  Done.SetEvent;
end;

procedure TDictionaryLockTests.TestNestedTokenExcludesReaders;
var
  Map: TIntMap;
  Reader: TReader;
  Started, Done: TEvent;
  Outer, Inner: ILockToken;
  V, I: Integer;
begin
  Map := TIntMap.Create;
  Reader := TReader.Create(True);
  Reader.Map := Map;
  Started := TEvent.Create(nil, True, False, '');
  Done := TEvent.Create(nil, True, False, '');
  Reader.Started := Started;
  Reader.Done := Done;
  try
    Outer := Map.Lock;
    Inner := Map.Lock;
    Map.Add(1, 10);
    AssertTrue(Map.TryGetValue(1, V));
    Inner.Release;
    Inner.Release;
    Reader.Start;
    AssertTrue(Reader.Started.WaitFor(5000) = wrSignaled);
    AssertTrue(Reader.Done.WaitFor(30) = wrTimeout);
    Map.AddOrSetValue(1, 20);
    Outer := nil;
    AssertTrue(Reader.Done.WaitFor(5000) = wrSignaled);
    Reader.WaitFor;
    AssertEquals(20, Reader.Value);
    // Cross the insertion batch boundary after contention and several resizes.
    for I := 2 to 70 do Map.Add(I, I);
    AssertFalse(Map.TryAdd(1, 30));
    AssertTrue(Map.TryGetValue(1, V));
    AssertEquals(20, V);
  finally
    Inner := nil;
    Outer := nil;
    Reader.Free;
    Started.Free;
    Done.Free;
    Map.Free;
  end;
end;

threadvar
  CallbackMap: TIntMap;

function ReentrantHash(const Key: Integer): Cardinal;
begin
  if (CallbackMap.Count > 0) and (Key = 2) then
    raise EAbort.Create('Hash callback failed');
  Result := Cardinal(Key);
end;

procedure TDictionaryLockTests.TestReentrantHashException;
var
  V: Integer;
begin
  CallbackMap := TIntMap.Create(@ReentrantHash, nil);
  try
    CallbackMap.Add(1, 42);
    try
      CallbackMap.TryGetValue(2, V);
      Fail('Missing callback exception');
    except
      on EAbort do ;
    end;
    AssertTrue(CallbackMap.TryGetValue(1, V));
    AssertEquals(42, V);
  finally
    FreeAndNil(CallbackMap);
  end;
end;

initialization
  RegisterTest(TDictionaryLockTests);
end.
