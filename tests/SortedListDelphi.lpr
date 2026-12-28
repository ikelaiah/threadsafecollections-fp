program SortedListDelphi;
{$mode delphi}{$H+}

// Compile a native List consumer in FPC's Delphi mode.
uses ThreadSafeCollections.List;

var
  Scores: TThreadSafeList<Integer>;
  Values: TArray<Integer>;
begin
  Scores := TThreadSafeList<Integer>.Create(IntegerComparer);
  try
    Scores.Sort(False);
    Scores.AddSorted(1);
    Scores.AddSorted(2);
    if Scores.AddSorted(2) <> 1 then Halt(1);
    if Scores.LowerBound(2) <> 0 then Halt(2);
    if Scores.UpperBound(2) <> 2 then Halt(3);
    if Scores.CountBetween(1, 2) <> 3 then Halt(4);
    Values := Scores.CopyBetween(1, 2);
    if Scores.DeleteBetween(2, 2) <> 2 then Halt(5);
    if (Scores.Count <> 1) or (Scores.First <> 1) then Halt(6);
  finally
    Scores.Free;
  end;
  if (Length(Values) <> 3) or (Values[0] <> 2) or (Values[2] <> 1) then Halt(7);
end.
