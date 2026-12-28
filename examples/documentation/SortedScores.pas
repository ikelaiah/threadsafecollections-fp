program SortedScores;
{$mode objfpc}{$H+}
uses ThreadSafeCollections.List;
var
  Scores: specialize TThreadSafeList<Integer>;
  Score: Integer;
begin
  Scores := specialize TThreadSafeList<Integer>.Create(@IntegerComparer);
  try
    Scores.AddRange([72, 88, 91, 88]);
    Scores.Sort(False);
    WriteLn('inserted at ', Scores.AddSorted(88));
    WriteLn('tied scores: ', Scores.CountBetween(88, 88));
    for Score in Scores.CopyBetween(80, 100) do
      WriteLn(Score);
    WriteLn('removed: ', Scores.DeleteBetween(0, 79));
  finally
    Scores.Free;
  end;
end.
