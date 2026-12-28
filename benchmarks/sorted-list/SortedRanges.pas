program SortedRanges;
{$mode objfpc}{$H+}
uses SysUtils, ThreadSafeCollections.List;
type
  TNumbers = specialize TThreadSafeList<Integer>;
const
  Queries = 512;
var
  L: TNumbers;
  Calls: Int64;

function Compare(const A, B: Integer): Integer;
begin
  Inc(Calls);
  Result := IntegerComparer(A, B);
end;

procedure Measure(N: Integer; Ascending: Boolean);
var
  I, J, Key, Expected, StartPos, LastPos, Width, Budget, V: Integer;
  Comparisons, InsertComparisons: Int64;
begin
  L := TNumbers.Create(@Compare, N+Queries);
  try
    L.Sort(Ascending);
    for I := 0 to N-1 do
      if Ascending then L.Add(I div 4) else L.Add((N-1-I) div 4);
    Budget := 0;
    V := N;
    while V > 0 do
    begin
      Inc(Budget);
      V := V div 2;
    end;
    Comparisons := 0;
    InsertComparisons := 0;
    for I := 0 to Queries-1 do
    begin
      Key := ((I * 7919) mod (N div 4 + 20)) - 10;
      Width := I mod 23;
      StartPos := 4*Key;
      LastPos := 4*(Key+Width+1);
      if StartPos < 0 then StartPos := 0;
      if LastPos > N then LastPos := N;
      Expected := LastPos - StartPos;
      if Expected < 0 then Expected := 0;
      Calls := 0;
      if L.CountBetween(Key, Key+Width) <> Expected then Halt(1);
      if Calls > 2*Budget then Halt(2);
      Inc(Comparisons, Calls);
    end;
    for I := 0 to Queries-1 do
    begin
      Key := (I * 7919) mod (N div 4);
      Calls := 0;
      J := L.AddSorted(Key);
      if Calls > Budget then Halt(3);
      Inc(InsertComparisons, Calls);
      if (J < 4) or (L[J] <> Key) or (L[J-1] <> Key) then Halt(4);
      if (J+1 < L.Count) and (L[J+1] = Key) then Halt(5);
    end;
    if not L.IsSorted or (L.Count <> N+Queries) then Halt(6);
    WriteLn(N, ',', Ord(Ascending), ',', Queries, ',', Comparisons, ',', InsertComparisons);
  finally
    L.Free;
  end;
end;

var Power: Integer;
begin
  WriteLn('size,ascending,operations_each,count_comparisons,insert_comparisons');
  for Power := 10 to 20 do
  begin
    Measure(1 shl Power, True);
    Measure(1 shl Power, False);
  end;
end.
