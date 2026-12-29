program TraceStripes;
{$mode objfpc}{$H+}
uses SysUtils, ThreadSafeCollections.HashSet;

var
  Key: Integer;
  H: Cardinal;
begin
  for Key := 1 to 17 do
  begin
    H := IntegerHash(Key);
    WriteLn(Key:2, '  ', IntToHex(H, 8), '  ', H shr 28:2, '  ', H and 15:2);
  end;
end.
