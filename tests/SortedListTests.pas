unit SortedListTests;
{$mode objfpc}{$H+}

interface

uses fpcunit;

type
  TSortedListTests = class(TTestCase)
  published
    procedure TestEdges;
    procedure TestDescending;
    procedure TestManagedTies;
    procedure TestInvalidatedOrder;
    procedure TestFailedComparison;
    procedure TestDifferential;
    procedure TestComparisonBudget;
    procedure TestConcurrentRanges;
  end;

implementation

uses Classes, SysUtils, testregistry, ThreadSafeCollections.List,
  ThreadSafeCollections.Interfaces;

type
  TIntList = specialize TThreadSafeList<Integer>;
  TWords = specialize TThreadSafeList<string>;
  EComparison = class(Exception);

var
  Calls, FailAt: Integer;

function CheckedCompare(const A, B: Integer): Integer;
begin
  Inc(Calls);
  if Calls = FailAt then raise EComparison.Create('injected');
  if A < B then Exit(Low(Integer));
  if A > B then Exit(High(Integer));
  Result := 0;
end;

procedure TSortedListTests.TestEdges;
var
  L: TIntList;
begin
  L := TIntList.Create(@IntegerComparer);
  try
    L.TrimExcess;
    AssertEquals(0, L.LowerBound(0));
    AssertEquals(0, L.UpperBound(0));
    AssertEquals(0, Length(L.CopyBetween(-1, 1)));
    AssertEquals(0, L.DeleteBetween(-1, 1));
    AssertEquals(0, L.AddSorted(High(Integer)));
    AssertEquals(0, L.AddSorted(Low(Integer)));
    AssertEquals(1, L.AddSorted(0));
    AssertEquals(2, L.AddSorted(0));
    AssertEquals(1, L.LowerBound(0));
    AssertEquals(3, L.UpperBound(0));
    AssertEquals(3, L.LowerBound(1));
    AssertEquals(4, L.UpperBound(High(Integer)));
    AssertEquals(0, L.DeleteBetween(1, -1));
    AssertEquals(4, L.DeleteBetween(Low(Integer), High(Integer)));
    AssertTrue(L.IsSorted and L.IsEmpty);
  finally
    L.Free;
  end;
end;

procedure TSortedListTests.TestDescending;
var
  L: TIntList;
  Token: ILockToken;
  A: specialize TArray<Integer>;
begin
  L := TIntList.Create(@CheckedCompare);
  try
    Token := L.Lock;
    try
      L.Sort(False);
      L.AddRange([8, 6, 6, 4, 1]);
      AssertEquals(1, L.LowerBound(6));
      AssertEquals(3, L.UpperBound(6));
      AssertEquals(3, L.AddSorted(6));
      AssertEquals(0, L.LowerBound(9));
      AssertEquals(6, L.UpperBound(0));
      A := L.CopyBetween(4, 6);
      AssertEquals(4, Length(A));
      AssertEquals(6, A[0]);
      AssertEquals(4, A[3]);
      AssertEquals(0, L.CountBetween(6, 4));
      AssertEquals(4, L.DeleteBetween(4, 6));
      AssertEquals(1, L.IndexOf(1));
      AssertEquals(0, L.AddSorted(9));
      L.Clear;
      L.AddSorted(2);
      AssertEquals(1, L.AddSorted(9));
    finally
      Token.Release;
    end;
  finally
    L.Free;
  end;
end;

function ByLength(const A, B: string): Integer;
begin
  Result := IntegerComparer(Length(A), Length(B));
end;

procedure TSortedListTests.TestManagedTies;
var
  L: TWords;
  A: specialize TArray<string>;
  I: Integer;
begin
  L := TWords.Create(@ByLength);
  try
    L.AddSorted('long');
    for I := 10 to 99 do AssertEquals(I-10, L.AddSorted(IntToStr(I)));
    L.AddSorted('x');
    A := L.CopyBetween('aa', 'bb');
    AssertEquals(90, L.DeleteBetween('00', '99'));
    AssertEquals('x', L.First);
    AssertEquals('long', L.Last);
    L.TrimExcess;
  finally
    L.Free;
  end;
  AssertEquals(90, Length(A));
  for I := 10 to 99 do AssertEquals(IntToStr(I), A[I-10]);
end;

procedure TSortedListTests.TestInvalidatedOrder;
var
  L: TIntList;
  I: Integer;
begin
  L := TIntList.Create(@IntegerComparer);
  try
    L.AddRange([2, 1]);
    for I := 0 to 5 do
      try
        case I of
          0: L.LowerBound(1);
          1: L.UpperBound(1);
          2: L.AddSorted(1);
          3: L.CountBetween(1, 2);
          4: L.CopyBetween(1, 2);
          5: L.DeleteBetween(1, 2);
        end;
        Fail('Unsorted operation accepted');
      except
        on E: EInvalidOperation do ;
      end;
    AssertEquals(2, L.Count);
    AssertEquals(2, L.First);
    L.Sort;
    AssertEquals(1, L.AddSorted(1));
    L.Insert(0, 1);
    AssertFalse(L.IsSorted);
    L.Sort;
    AssertEquals(3, L.CountBetween(1, 1));
  finally
    L.Free;
  end;
end;

procedure TSortedListTests.TestFailedComparison;
var
  L: TIntList;
begin
  L := TIntList.Create(@CheckedCompare);
  try
    L.AddRange([1, 2, 3, 4]);
    Calls := 0;
    FailAt := 1;
    try
      L.AddSorted(2);
      Fail('Expected comparer failure');
    except
      on E: EComparison do ;
    end;
    Calls := 0;
    FailAt := 4; // First comparison of the second bound
    try
      L.DeleteBetween(1, 3);
      Fail('Expected comparer failure');
    except
      on E: EComparison do ;
    end;
    FailAt := 0;
    AssertTrue(L.IsSorted);
    AssertEquals(4, L.CountBetween(1, 4));
    AssertEquals(2, L.AddSorted(2));
  finally
    FailAt := 0;
    L.Free;
  end;
end;

procedure TSortedListTests.TestDifferential;
var
  L: TIntList;
  Model: array[0..1999] of Integer;
  A: specialize TArray<Integer>;
  Ascending: Boolean;
  N, I, J, V, MinKey, MaxKey, FirstPos, LastPos, K, Seed: Integer;
  function NextKey: Integer;
  begin
    Seed := (Seed * 25173 + 13849) mod 65536;
    Result := (Seed shr 6) mod 61 - 30;
  end;
begin
  for Ascending := False to True do
  begin
    Seed := 391;
    N := 0;
    L := TIntList.Create(@IntegerComparer);
    try
      L.Sort(Ascending);
      for I := 1 to 2000 do
      begin
        V := NextKey;
        FirstPos := 0;
        while (FirstPos < N) and
          ((Ascending and (Model[FirstPos] < V)) or
           (not Ascending and (Model[FirstPos] > V))) do Inc(FirstPos);
        LastPos := FirstPos;
        while (LastPos < N) and (Model[LastPos] = V) do Inc(LastPos);
        AssertEquals(FirstPos, L.LowerBound(V));
        AssertEquals(LastPos, L.UpperBound(V));
        AssertEquals(LastPos, L.AddSorted(V));
        for J := N downto LastPos+1 do Model[J] := Model[J-1];
        Model[LastPos] := V;
        Inc(N);
        AssertEquals(FirstPos, L.IndexOf(V));
        MinKey := NextKey;
        MaxKey := NextKey;
        A := L.CopyBetween(MinKey, MaxKey);
        K := 0;
        for J := 0 to N-1 do
          if (Model[J] >= MinKey) and (Model[J] <= MaxKey) then
          begin
            AssertTrue(K < Length(A));
            AssertEquals(Model[J], A[K]);
            Inc(K);
          end;
        AssertEquals(K, Length(A));
        AssertEquals(K, L.CountBetween(MinKey, MaxKey));
        if I mod 7 = 0 then
        begin
          AssertEquals(K, L.DeleteBetween(MinKey, MaxKey));
          K := 0;
          for J := 0 to N-1 do
            if (Model[J] < MinKey) or (Model[J] > MaxKey) then
            begin
              Model[K] := Model[J];
              Inc(K);
            end;
          N := K;
        end;
        AssertEquals(N, L.Count);
        J := 0;
        for V in L do
        begin
          AssertEquals(Model[J], V);
          Inc(J);
        end;
        AssertEquals(N, J);
      end;
    finally
      L.Free;
    end;
  end;
end;

procedure TSortedListTests.TestComparisonBudget;
var
  L: TIntList;
  I: Integer;
begin
  L := TIntList.Create(@CheckedCompare);
  try
    for I := 1 to 65536 do L.Add(I div 2);
    Calls := 0;
    AssertEquals(202, L.CountBetween(100, 200));
    AssertTrue(Calls <= 34);
  finally
    L.Free;
  end;
end;

type
  TWriter = class(TThread)
    List: TIntList;
    procedure Execute; override;
  end;

procedure TWriter.Execute;
var
  I: Integer;
begin
  for I := 1 to 1024 do List.AddSorted(I mod 16);
end;

procedure TSortedListTests.TestConcurrentRanges;
var
  L: TIntList;
  Writers: array[0..3] of TWriter;
  W: TWriter;
  I, Removed: Integer;
  A: specialize TArray<Integer>;
begin
  L := TIntList.Create(@IntegerComparer);
  try
    L.Sort(False);
    for I := 0 to High(Writers) do
    begin
      Writers[I] := TWriter.Create(True);
      Writers[I].List := L;
    end;
    try
      for W in Writers do W.Start;
      Removed := 0;
      for I := 1 to 128 do
      begin
        A := L.CopyBetween(3, 9);
        if Length(A) > 0 then
        begin
          AssertTrue((A[0] <= 9) and (A[High(A)] >= 3));
          AssertTrue(A[0] >= A[High(A)]);
        end;
        Inc(Removed, L.DeleteBetween(3, 9));
      end;
      for W in Writers do
      begin
        W.WaitFor;
        AssertTrue(W.FatalException = nil);
      end;
      AssertEquals(4096, L.Count + Removed);
      AssertEquals(7 * 256, Removed + L.CountBetween(3, 9));
      A := L.ToArray;
      for I := 1 to High(A) do AssertTrue(A[I-1] >= A[I]);
    finally
      for W in Writers do W.Free;
    end;
  finally
    L.Free;
  end;
end;

initialization
  RegisterTest(TSortedListTests);
end.
