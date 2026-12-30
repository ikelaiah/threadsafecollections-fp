unit ThresholdTests;
{$mode objfpc}{$H+}

interface

uses fpcunit;

type
  TThresholdTests = class(TTestCase)
  published
    procedure TestBoundaries;
    procedure TestGrowthAndRemoval;
    procedure TestMovingItem;
    procedure TestSkipBusyStripe;
  end;

implementation

uses Classes, SysUtils, SyncObjs, testregistry, ThreadSafeCollections.Interfaces,
  ThreadSafeCollections.Dictionary, ThreadSafeCollections.HashSet;

type
  TMap = specialize TStripedDictionary<Integer,Integer>;
  TKeys = specialize TStripedHashSet<Integer>;

function Same(const A,B: Integer): Boolean;
begin
  Result := A=B;
end;

function Route(const K: Integer): Cardinal;
begin
  if K=0 then Result := 0 else Result := High(Cardinal);
end;

procedure TThresholdTests.TestBoundaries;
var
  D: TMap;
  S: TKeys;
  N: Integer;
  Token: ILockToken;
begin
  for N in [4,8,16,32,64] do
  begin
    D := TMap.Create(@Route,@Same,256,N);
    S := TKeys.Create(@Same,@Route);
    try
      AssertTrue(D.HasAtLeast(Low(Integer)) and S.HasAtLeast(Low(Integer)));
      AssertTrue(D.HasAtLeast(0) and S.HasAtLeast(0));
      AssertTrue(D.IsEmpty and S.IsEmpty);
      D.Add(1,1);
      S.Add(1);
      AssertFalse(D.IsEmpty or S.IsEmpty);
      AssertFalse(D.HasAtLeast(2) or S.HasAtLeast(2));
      D.Add(0,0);
      S.Add(0);
      Token := D.Lock;
      AssertTrue(D.HasAtLeast(2));
      AssertFalse(D.HasAtLeast(High(Integer)));
      Token := nil;
      Token := S.Lock;
      AssertTrue(S.HasAtLeast(2));
      AssertFalse(S.HasAtLeast(High(Integer)));
      Token := nil;
      D.Clear;
      S.Clear;
      AssertTrue(D.IsEmpty and S.IsEmpty);
    finally
      Token := nil;
      S.Free;
      D.Free;
    end;
  end;
end;

procedure TThresholdTests.TestGrowthAndRemoval;
var
  D: TMap;
  S: TStripedHashSetInteger;
  I,J: Integer;
begin
  D := TMap.Create(4);
  S := TStripedHashSetInteger.Create(4);
  try
    for I := 1 to 1024 do
    begin
      D.Add(I,I);
      S.Add(I);
      AssertTrue(D.HasAtLeast(I) and S.HasAtLeast(I));
      AssertFalse(D.HasAtLeast(I+1) or S.HasAtLeast(I+1));
    end;
    for I := 1024 downto 1 do
    begin
      D.Remove(I);
      S.Remove(I);
      J := I div 2;
      AssertEquals(D.Count>=J,D.HasAtLeast(J));
      AssertEquals(S.Count>=J,S.HasAtLeast(J));
      AssertFalse(D.HasAtLeast(I) or S.HasAtLeast(I));
    end;
  finally
    S.Free;
    D.Free;
  end;
end;

type
  TTask = (MoveItem, HoldLast, QueryFirst);
  TWorker = class(TThread)
    D: TMap;
    S: TKeys;
    Task: TTask;
    Done: TEvent;
    constructor Create(AD: TMap; ASets: TKeys; ATask: TTask);
    destructor Destroy; override;
    procedure Execute; override;
  end;

var
  Entered, Resume: TEvent;

function Pause(const A,B: Integer): Boolean;
begin
  Entered.SetEvent;
  if Resume.WaitFor(15000) <> wrSignaled then raise Exception.Create('Pause timeout');
  Result := Same(A,B);
end;

constructor TWorker.Create(AD: TMap; ASets: TKeys; ATask: TTask);
begin
  inherited Create(True);
  D := AD;
  S := ASets;
  Task := ATask;
  Done := TEvent.Create(nil,True,False,'');
end;

destructor TWorker.Destroy;
begin
  inherited Destroy;
  Done.Free;
end;

procedure TWorker.Execute;
var
  Token: ILockToken;
  I,K: Integer;
  Items: specialize TArray<Integer>;
begin
  try
    case Task of
      MoveItem:
        for I := 0 to 3999 do
        begin
          K := I mod 2;
          Token := D.Lock;
          D.Remove(K);
          D.Add(1-K,I);
          Token := nil;
          Token := S.Lock;
          S.Remove(K);
          S.Add(1-K);
          Token := nil;
        end;
      HoldLast:
        if D<>nil then D.ContainsKey(1) else S.Contains(1);
      QueryFirst:
        if D<>nil then
        begin
          if D.IsEmpty or not D.HasAtLeast(1) then raise Exception.Create('Missing key');
        end
        else
        begin
          if S.IsEmpty or not S.HasAtLeast(1) then raise Exception.Create('Missing item');
          // The last stripe is blocked. Taking from the first must still finish.
          if not S.TryTake(K) or (K<>0) then raise Exception.Create('Single take');
          S.Add(0);
          if not S.TryTakeBatch(1,Items) or (Items[0]<>0) then
            raise Exception.Create('Batch take');
        end;
    end;
  finally
    Done.SetEvent;
  end;
end;

procedure TThresholdTests.TestMovingItem;
var
  D: TMap;
  S: TKeys;
  Writer: TWorker;
  I: Integer;
begin
  D := TMap.Create(@Route,@Same);
  S := TKeys.Create(@Same,@Route);
  D.Add(0,1);
  S.Add(0);
  Writer := TWorker.Create(D,S,MoveItem);
  try
    Writer.Start;
    for I := 1 to 4000 do
    begin
      AssertFalse(D.IsEmpty or S.IsEmpty);
      AssertFalse(D.HasAtLeast(2) or S.HasAtLeast(2));
    end;
    AssertTrue(Writer.Done.WaitFor(15000)=wrSignaled);
    Writer.WaitFor;
    AssertNull(Writer.FatalException);
    AssertEquals(1,D.Count);
    AssertEquals(1,S.Count);
  finally
    Writer.Free;
    S.Free;
    D.Free;
  end;
end;

procedure TThresholdTests.TestSkipBusyStripe;
var
  D: TMap;
  S: TKeys;
  Holder,Reader: TWorker;
  UseMap: Boolean;
begin
  for UseMap := False to True do
  begin
    D := nil;
    S := nil;
    Entered := TEvent.Create(nil,True,False,'');
    Resume := TEvent.Create(nil,True,False,'');
    if UseMap then
    begin
      D := TMap.Create(@Route,@Pause);
      D.Add(0,0);
      D.Add(1,1);
    end
    else
    begin
      S := TKeys.Create(@Pause,@Route);
      S.Add(0);
      S.Add(1);
    end;
    Holder := TWorker.Create(D,S,HoldLast);
    Reader := TWorker.Create(D,S,QueryFirst);
    try
      Holder.Start;
      AssertTrue(Entered.WaitFor(5000)=wrSignaled);
      Reader.Start;
      AssertTrue(Reader.Done.WaitFor(5000)=wrSignaled);
      Reader.WaitFor;
      AssertNull(Reader.FatalException);
    finally
      Resume.SetEvent;
      Holder.WaitFor;
      Reader.Free;
      Holder.Free;
      S.Free;
      D.Free;
      Resume.Free;
      Entered.Free;
    end;
  end;
end;

initialization
  RegisterTest(TThresholdTests);
end.
