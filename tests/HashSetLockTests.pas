unit HashSetLockTests;
{$mode objfpc}{$H+}
interface
uses fpcunit;
type
  THashSetLockTests = class(TTestCase)
  published
    procedure TestReentryAndContendedUpdates;
  end;

implementation
uses testregistry, Classes, SysUtils, SyncObjs, ThreadSafeCollections.HashSet,
     ThreadSafeCollections.Interfaces;
type
  TIntSet=specialize TThreadSafeHashSet<Integer>;
  EProbe=class(Exception);
  TWriter=class(TThread)
    procedure Execute; override;
  end;
  TRacer=class(TThread)
    Id:Integer;
    Wins:Integer;
    procedure Execute; override;
  end;
const N=10000;
var S:TIntSet;
    Started,Done,Gate:TEvent;
    FailAt,HashCalls,EqualCalls:Integer;
    Racing,Removing:Boolean;

procedure Check(Ok:Boolean; const Msg:string);
begin
  if not Ok then raise Exception.Create(Msg)
end;

function Hash(const V:Integer):Cardinal;
begin
  if not Racing then begin
    Inc(HashCalls);
    Check(S.Count>=0,'nested count');
    if FailAt=1 then raise EProbe.Create('hash')
  end;
  Result:=Cardinal(V)
end;

function Equal(const A,B:Integer):Boolean;
var Token:ILockToken;
begin
  if not Racing then begin
    Inc(EqualCalls);
    Token:=S.Lock;
    Check(S.Count>0,'nested equality');
    if FailAt=2 then raise EProbe.Create('equal');
    Token.Release
  end;
  Result:=A=B
end;

procedure TWriter.Execute;
begin
  Started.SetEvent;
  Check(S.Add(42),'writer add');
  Done.SetEvent
end;

procedure CheckTokens;
var Outer,Inner:ILockToken; W:TWriter; I:Integer; Caught:Boolean;
begin
  Outer:=S.Lock;
  Inner:=S.Lock;
  Check(S.Add(7) and S.Contains(7),'recursive call');
  for I:=1 to 2 do begin
    FailAt:=I; Caught:=False;
    try S.Contains(7) except on E:EProbe do Caught:=True end;
    Check(Caught,'callback exception missed')
  end;
  FailAt:=0;
  Check((HashCalls>=4) and (EqualCalls>=2),'callbacks');
  W:=TWriter.Create(False);
  Check(Started.WaitFor(3000)=wrSignaled,'writer start');
  Inner.Release; Inner.Release; Inner:=nil;
  Check(Done.WaitFor(50)=wrTimeout,'early entry');
  Check(S.Count=1,'premature mutation');
  Outer:=nil;
  Check(Done.WaitFor(3000)=wrSignaled,'writer blocked after release');
  W.WaitFor;
  Check(W.FatalException=nil,'writer exception');
  W.Free;
  Check(S.Contains(42) and (S.Count=2),'writer result');
  S.Clear
end;

procedure TRacer.Execute;
var I,K:Integer; Won:Boolean;
begin
  Check(Gate.WaitFor(3000)=wrSignaled,'gate');
  for I:=0 to N-1 do begin
    K:=(I+Id*37) mod N;
    if Removing then Won:=S.Remove(K) else Won:=S.Add(K);
    if Won then Inc(Wins)
  end
end;

procedure Race;
var Pool:array[0..7] of TRacer; I,Total:Integer;
begin
  Gate.ResetEvent;
  for I:=0 to High(Pool) do begin
    Pool[I]:=TRacer.Create(True); Pool[I].Id:=I; Pool[I].Start
  end;
  Gate.SetEvent; Total:=0;
  for I:=0 to High(Pool) do begin
    Pool[I].WaitFor;
    Check(Pool[I].FatalException=nil,'racer exception');
    Inc(Total,Pool[I].Wins); Pool[I].Free
  end;
  Check(Total=N,'winner count');
  Check(S.Count=Ord(not Removing)*N,'set size');
  for I:=0 to N-1 do Check(S.Contains(I)<>Removing,'membership')
end;
procedure THashSetLockTests.TestReentryAndContendedUpdates;
var Round:Integer;
begin
  Racing:=False; HashCalls:=0; EqualCalls:=0; FailAt:=0;
  S:=TIntSet.Create(@Equal,@Hash);
  Started:=TEvent.Create(nil,True,False,'');
  Done:=TEvent.Create(nil,True,False,'');
  Gate:=TEvent.Create(nil,True,False,'');
  CheckTokens;
  Racing:=True;
  for Round:=1 to 3 do begin
    Removing:=False; Race;
    Removing:=True; Race
  end;
  S.Free; Started.Free; Done.Free; Gate.Free
end;

initialization
  RegisterTest(THashSetLockTests);
end.
