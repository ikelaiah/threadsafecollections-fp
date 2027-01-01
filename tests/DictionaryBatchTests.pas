unit DictionaryBatchTests;
{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses fpcunit;

type
  TDictionaryBatchTests = class(TTestCase)
  published
    procedure TestReadOrder;
    procedure TestClaims;
    procedure TestEquivalentKeys;
    procedure TestCleanup;
    procedure TestCallbackFailures;
    procedure TestAliasing;
    procedure TestCopyFailure;
    procedure TestModel;
    procedure TestRacingClaims;
    procedure TestConsistentReads;
  end;

implementation

uses Classes, SysUtils, SyncObjs, Generics.Collections, testregistry,
  ThreadSafeCollections.Interfaces, ThreadSafeCollections.Dictionary;

type
  TMap = specialize TThreadSafeDictionary<Integer,Integer>;
  TStriped = specialize TStripedDictionary<Integer,Integer>;
  TValues = specialize TValueArray<Integer>;
  TPairs = specialize TPairArray<Integer,Integer>;
  EInjected = class(Exception);

procedure TDictionaryBatchTests.TestReadOrder;
var
  D: TMap;
  R: TStriped;
  A,B: TValues;
  I: Integer;
begin
  D := TMap.Create;
  R := TStriped.Create;
  try
    for I := 1 to 2 do
    begin
      D.Add(I,I*10);
      R.Add(I,I*10);
    end;
    AssertTrue(D.TryGetValues([2,1,2],A));
    AssertTrue(R.TryGetValues([2,1,2],B));
    AssertEquals(3,Length(A));
    AssertEquals(3,Length(B));
    AssertEquals(20,A[0]);
    AssertEquals(10,A[1]);
    AssertEquals(20,A[2]);
    for I := 0 to 2 do AssertEquals(A[I],B[I]);
    AssertFalse(D.TryGetValues([2,3],A));
    AssertFalse(R.TryGetValues([3,1],B));
    AssertEquals(0,Length(A)+Length(B));
    AssertTrue(D.TryGetValues([],A));
    AssertTrue(R.TryGetValues([],B));
    AssertEquals(0,Length(A)+Length(B));
    AssertEquals(2,D.Count);
    AssertEquals(2,R.Count);
  finally
    R.Free;
    D.Free;
  end;
end;

procedure TDictionaryBatchTests.TestClaims;
var
  D: TMap;
  R: TStriped;
  A,B: TValues;
  Token: ILockToken;
  N,I: Integer;
begin
  for N in [4,8,16,32,64] do
  begin
    D := TMap.Create;
    R := TStriped.Create(256,N);
    try
      AssertTrue(D.TryRemoveBatch([],A));
      AssertTrue(R.TryRemoveBatch([],B));
      AssertEquals(0,Length(A)+Length(B));
      for I := 0 to 4 do
      begin
        D.Add(I,-I);
        R.Add(I,-I);
      end;
      AssertFalse(D.TryRemoveBatch([1,2,99],A));
      AssertFalse(R.TryRemoveBatch([1,2,99],B));
      AssertFalse(D.TryRemoveBatch([3,3],A));
      AssertFalse(R.TryRemoveBatch([3,3],B));
      AssertEquals(5,D.Count);
      AssertEquals(5,R.Count);
      Token := D.Lock;
      AssertTrue(D.TryRemoveBatch([4,0,2],A));
      Token := nil;
      Token := R.Lock;
      AssertTrue(R.TryRemoveBatch([4,0,2],B));
      Token := nil;
      AssertEquals(3,Length(A));
      AssertEquals(3,Length(B));
      for I := 0 to 2 do AssertEquals(A[I],B[I]);
      AssertEquals(-4,B[0]);
      AssertEquals(0,B[1]);
      AssertEquals(-2,B[2]);
      AssertFalse(D.TryRemoveBatch([1,2,3],A));
      AssertFalse(R.TryRemoveBatch([1,2,3],B));
      AssertEquals(0,Length(A)+Length(B));
      AssertEquals(2,D.RemoveRange([1,3]));
      AssertEquals(2,R.RemoveRange([1,3]));
    finally
      Token := nil;
      R.Free;
      D.Free;
    end;
  end;
end;

var Calls: Integer;

function Collision(const Key: Integer): Cardinal;
begin
  if Key=-1 then raise EInjected.Create('hash');
  Inc(Calls);
  Result := High(Cardinal);
end;

function SameMod(const Left,Right: Integer): Boolean;
begin
  if Right=-2 then raise EInjected.Create('equality');
  Result := Left mod 1000 = Right mod 1000;
end;

procedure TDictionaryBatchTests.TestEquivalentKeys;
var
  D: TMap;
  R: TStriped;
  A,B,K: TValues;
  I: Integer;
begin
  D := TMap.Create(@Collision,@SameMod);
  R := TStriped.Create(@Collision,@SameMod);
  try
    for I := 0 to 511 do
    begin
      D.Add(I,I);
      R.Add(I,I);
    end;
    AssertFalse(D.TryRemoveBatch([1,1001],A));
    AssertFalse(R.TryRemoveBatch([1,1001],B));
    AssertTrue(D.TryGetValues([1,1001],A));
    AssertEquals(1,A[1]);
    AssertTrue(R.TryGetValues([1,1001],B));
    AssertEquals(1,B[0]);
    SetLength(K,512);
    for I := 0 to 511 do K[I] := 1000+(I*37 mod 512);
    Calls := 0;
    AssertTrue(D.TryRemoveBatch(K,A));
    AssertTrue(R.TryRemoveBatch(K,B));
    AssertEquals(1024,Calls);
    for I := 0 to 511 do
    begin
      AssertEquals(K[I]-1000,A[I]);
      AssertEquals(A[I],B[I]);
      D.Add(I,1);
      R.Add(I,2);
    end;
    AssertEquals(512,D.RemoveRange(K));
    AssertEquals(512,R.RemoveRange(K));
  finally
    R.Free;
    D.Free;
  end;
end;

procedure TDictionaryBatchTests.TestCleanup;
var
  D: TMap;
  R: TStriped;
  I: Integer;
begin
  D := TMap.Create(@Collision,@SameMod);
  R := TStriped.Create(@Collision,@SameMod);
  try
    for I := 1 to 4 do
    begin
      D.Add(I,I);
      R.Add(I,I);
    end;
    AssertEquals(0,D.RemoveRange([]));
    AssertEquals(0,R.RemoveRange([]));
    AssertEquals(2,D.RemoveRange([2,2,1002,12,3]));
    AssertEquals(2,R.RemoveRange([2,2,1002,12,3]));
    AssertEquals(0,D.RemoveRange([2,3]));
    AssertEquals(0,R.RemoveRange([2,3]));
    AssertEquals(1,D[1]);
    AssertEquals(4,R[4]);
    AssertEquals(2,D.Count);
    AssertEquals(2,R.Count);
  finally
    R.Free;
    D.Free;
  end;
end;

procedure TDictionaryBatchTests.TestCallbackFailures;
var
  D: TMap;
  R: TStriped;
  A: TValues;
  I,K: Integer;
begin
  D := TMap.Create(@Collision,@SameMod);
  R := TStriped.Create(@Collision,@SameMod);
  try
    for I := 1 to 5 do
    begin
      D.Add(I,I);
      R.Add(I,I);
    end;
    SetLength(A,1);
    A[0] := 77;
    for K := -2 to -1 do
    begin
      try D.TryRemoveBatch([1,2,K],A); Fail('missing exception');
      except on EInjected do ; end;
      try R.TryRemoveBatch([1,2,K],A); Fail('missing exception');
      except on EInjected do ; end;
      try R.TryGetValues([2,K],A); Fail('missing exception');
      except on EInjected do ; end;
      AssertEquals(77,A[0]);
      AssertEquals(5,D.Count);
      AssertEquals(5,R.Count);
    end;
    try D.RemoveRange([1,-1,2]); Fail('missing hash exception');
    except on EInjected do ; end;
    try R.RemoveRange([1,-2,2]); Fail('missing comparison exception');
    except on EInjected do ; end;
    AssertFalse(D.ContainsKey(1) or R.ContainsKey(1));
    AssertTrue(D.TryRemoveBatch([2,3,4,5],A));
    AssertTrue(R.TryRemoveBatch([2,3,4,5],A));
  finally
    R.Free;
    D.Free;
  end;
end;

procedure TDictionaryBatchTests.TestAliasing;
type
  TWords = specialize TThreadSafeDictionary<string,string>;
  TParts = specialize TStripedDictionary<string,string>;
  TStrings = specialize TValueArray<string>;
var
  D: TWords;
  R: TParts;
  A,Old: TStrings;
  I: Integer;
begin
  D := TWords.Create;
  R := TParts.Create;
  try
    SetLength(A,600);
    for I := 0 to 599 do
    begin
      A[I] := 'item-'+IntToStr(I);
      D.Add(A[I],'value-'+IntToStr(I));
      R.Add('value-'+IntToStr(I),A[I]);
    end;
    AssertTrue(D.TryGetValues(A,A));
    Old := A;
    AssertTrue(R.TryRemoveBatch(A,A));
    AssertTrue(D.TryRemoveBatch(A,A));
    D.Compact;
    R.Compact;
    for I := 0 to 599 do
    begin
      AssertEquals('value-'+IntToStr(I),Old[I]);
      AssertEquals(Old[I],A[I]);
    end;
    AssertFalse(R.TryGetValues(A,A));
    AssertEquals(0,Length(A));
    AssertEquals(600,Length(Old));
  finally
    R.Free;
    D.Free;
  end;
end;

type
  TChecked = record
    Id: Integer;
    Text: string;
    Owner: IInterface;
    class operator Copy(constref Src: TChecked; var Dest: TChecked);
  end;

var Remaining: Integer = -1;

class operator TChecked.Copy(constref Src: TChecked; var Dest: TChecked);
begin
  if Remaining=0 then raise EInjected.Create('copy');
  if Remaining>0 then Dec(Remaining);
  Dest.Id := Src.Id;
  Dest.Text := Src.Text;
  Dest.Owner := Src.Owner;
end;

procedure TDictionaryBatchTests.TestCopyFailure;
type
  TRecords = specialize TThreadSafeDictionary<Integer,TChecked>;
  TParts = specialize TStripedDictionary<Integer,TChecked>;
  TResults = specialize TValueArray<TChecked>;
var
  D: TRecords;
  R: TParts;
  V: TChecked;
  A,B: TResults;
  I: Integer;
begin
  D := TRecords.Create;
  R := TParts.Create;
  try
    for I := 1 to 5 do
    begin
      V.Id := I;
      V.Text := IntToStr(I);
      V.Owner := TInterfacedObject.Create;
      D.Add(I,V);
      R.Add(I,V);
    end;
    AssertTrue(D.TryGetValues([5],A));
    Remaining := 2;
    try D.TryRemoveBatch([1,2,3],A); Fail('copy exception');
    except on EInjected do ; end;
    Remaining := 1;
    try R.TryRemoveBatch([2,3,4],A); Fail('copy exception');
    except on EInjected do ; end;
    Remaining := 0;
    AssertFalse(D.TryGetValues([1,2,6],B));
    AssertFalse(R.TryRemoveBatch([1,1],B));
    try R.TryGetValues([2],B); Fail('copy exception');
    except on EInjected do ; end;
    Remaining := -1;
    AssertEquals(1,Length(A));
    AssertEquals(5,A[0].Id);
    AssertEquals(5,D.Count);
    AssertEquals(5,R.Count);
    AssertTrue(D.TryRemoveBatch([5,4,3,2,1],A));
    AssertTrue(R.TryRemoveBatch([5,4,3,2,1],B));
  finally
    Remaining := -1;
    R.Free;
    D.Free;
  end;
  for I := 0 to 4 do
  begin
    AssertTrue(Assigned(A[I].Owner));
    AssertTrue(A[I].Owner=B[I].Owner);
    AssertEquals(IntToStr(5-I),B[I].Text);
  end;
end;

procedure TDictionaryBatchTests.TestModel;
var
  D: TMap;
  R: TStriped;
  Model: array[0..96] of Integer;
  Keys,A,B: TValues;
  Seed,Step,I,J,K,Removed,Total: Integer;
  Expected,Claim: Boolean;

  function Next: Integer;
  begin
    Seed := (Seed*25173+13849) mod 65536;
    Result := Seed;
  end;

begin
  Seed := 190;
  FillChar(Model,SizeOf(Model),0);
  D := TMap.Create;
  R := TStriped.Create;
  try
    for Step := 1 to 1500 do
    begin
      for J := 1 to 4 do
      begin
        K := Next mod 97;
        Model[K] := Step;
        D.AddOrSetValue(K,Step);
        R.AddOrSetValue(K,Step);
      end;
      SetLength(Keys,(Next shr 8) mod 17);
      Claim := Step mod 3=1;
      Expected := True;
      for I := 0 to High(Keys) do
      begin
        Keys[I] := Next mod 97;
        if Model[Keys[I]]=0 then Expected := False;
        if Claim then
          for J := 0 to I-1 do
            if Keys[I]=Keys[J] then Expected := False;
      end;
      if Step mod 3=0 then
      begin
        Removed := 0;
        for K in Keys do
        begin
          if Model[K]<>0 then Inc(Removed);
          Model[K] := 0;
        end;
        AssertEquals(Removed,D.RemoveRange(Keys));
        AssertEquals(Removed,R.RemoveRange(Keys));
      end
      else
      begin
        if Claim then
        begin
          AssertEquals(Expected,D.TryRemoveBatch(Keys,A));
          AssertEquals(Expected,R.TryRemoveBatch(Keys,B));
        end
        else
        begin
          AssertEquals(Expected,D.TryGetValues(Keys,A));
          AssertEquals(Expected,R.TryGetValues(Keys,B));
        end;
        if Expected then
        begin
          AssertEquals(Length(Keys),Length(A));
          AssertEquals(Length(A),Length(B));
          for I := 0 to High(Keys) do
          begin
            K := Keys[I];
            AssertEquals(Model[K],A[I]);
            AssertEquals(Model[K],B[I]);
            if Claim then Model[K] := 0;
          end;
        end
        else AssertEquals(0,Length(A)+Length(B));
      end;
      Total := 0;
      for I := 0 to High(Model) do
        if Model[I]<>0 then Inc(Total);
      AssertEquals(Total,D.Count);
      AssertEquals(Total,R.Count);
    end;
  finally
    R.Free;
    D.Free;
  end;
end;

type
  TBatchWorker = class(TThread)
    D: TMap;
    R: TStriped;
    Gate: TEvent;
    First: Integer;
    Racing,Won: Boolean;
    Values: TValues;
    procedure Execute; override;
  end;

procedure TBatchWorker.Execute;
var
  Pairs: TPairs;
  I: Integer;
begin
  if Gate.WaitFor(30000)<>wrSignaled then raise Exception.Create('start timeout');
  if Racing then
  begin
    if Assigned(D) then Won := D.TryRemoveBatch([First,First+1],Values)
    else Won := R.TryRemoveBatch([First,First+1],Values);
  end
  else if First=1 then
  begin
    SetLength(Pairs,2);
    Pairs[0].Key := 1;
    Pairs[1].Key := 2;
    for I := 1 to 3000 do
    begin
      Pairs[0].Value := I;
      Pairs[1].Value := I;
      if Assigned(D) then D.AddRange(Pairs) else R.AddRange(Pairs);
    end;
  end
  else
    for I := 1 to 3000 do
    begin
      if Assigned(D) then Won := D.TryGetValues([2,1],Values)
      else Won := R.TryGetValues([2,1],Values);
      if not Won or (Length(Values)<>2) or (Values[0]<>Values[1]) then
        raise Exception.Create('inconsistent batch');
    end;
end;

procedure CheckWorkers(Racing,Striped: Boolean);
var
  D: TMap;
  R: TStriped;
  Gate: TEvent;
  Workers: array[1..2] of TBatchWorker;
  I,Winner,Remaining: Integer;
begin
  D := nil;
  R := nil;
  Gate := TEvent.Create(nil,True,False,'');
  Workers[1] := nil;
  Workers[2] := nil;
  try
    if Striped then R := TStriped.Create else D := TMap.Create;
    for I := 1 to 3 do
    begin
      if Striped then R.Add(I,Ord(Racing)*I) else D.Add(I,Ord(Racing)*I);
    end;
    for I := 1 to 2 do
    begin
      Workers[I] := TBatchWorker.Create(True);
      Workers[I].First := I;
      Workers[I].D := D;
      Workers[I].R := R;
      Workers[I].Gate := Gate;
      Workers[I].Racing := Racing;
      Workers[I].Start;
    end;
    Gate.SetEvent;
    for I := 1 to 2 do
    begin
      Workers[I].WaitFor;
      TAssert.AssertNull('worker failed',Workers[I].FatalException);
    end;
    if Racing then
    begin
      TAssert.AssertTrue(Workers[1].Won xor Workers[2].Won);
      Winner := 1+Ord(Workers[2].Won);
      TAssert.AssertEquals(0,Length(Workers[3-Winner].Values));
      TAssert.AssertEquals(2,Length(Workers[Winner].Values));
      TAssert.AssertEquals(Winner,Workers[Winner].Values[0]);
      TAssert.AssertEquals(Winner+1,Workers[Winner].Values[1]);
      Remaining := 5-2*Winner;
      if Striped then
      begin
        TAssert.AssertEquals(1,R.Count);
        TAssert.AssertEquals(Remaining,R[Remaining]);
      end
      else
      begin
        TAssert.AssertEquals(1,D.Count);
        TAssert.AssertEquals(Remaining,D[Remaining]);
      end;
    end;
  finally
    Gate.SetEvent;
    for I := 1 to 2 do Workers[I].Free;
    Gate.Free;
    R.Free;
    D.Free;
  end;
end;

procedure TDictionaryBatchTests.TestRacingClaims;
begin
  CheckWorkers(True,False);
  CheckWorkers(True,True);
end;

procedure TDictionaryBatchTests.TestConsistentReads;
begin
  CheckWorkers(False,False);
  CheckWorkers(False,True);
end;

initialization
  RegisterTest(TDictionaryBatchTests);
end.
