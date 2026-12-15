program SimpleNumberList;

{$mode objfpc}{$H+}{$J-}

uses
  ThreadSafeCollections.List;

type
  TNumbers = specialize TThreadSafeList<Integer>;

procedure ShowNumbers(const Caption: string; Numbers: TNumbers);
var
  Value: Integer;
begin
  Write(Caption);
  for Value in Numbers.ToArray do
    Write(Value:4);
  WriteLn;
end;

var
  Numbers: TNumbers;
begin
  Numbers := TNumbers.Create(@IntegerComparer);
  try
    Numbers.AddRange([30, 10, 20, 10, 40]);
    ShowNumbers('Original  ', Numbers);

    Numbers.Sort;
    ShowNumbers('Ascending ', Numbers);
    WriteLn('First 10 at index ', Numbers.IndexOf(10));

    Numbers.Sort(False);
    ShowNumbers('Descending', Numbers);
    WriteLn('First 10 at index ', Numbers.IndexOf(10));
  finally
    Numbers.Free;
  end;
end.
