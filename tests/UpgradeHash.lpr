program UpgradeHash;

{$mode objfpc}{$H+}{$J-}

uses HashFunctions;

const
  Key: array[0..2] of Byte = (97, 98, 99);  { ASCII abc }

begin
  {$IFDEF LEGACY}
  { v0.8.10 cannot recover the array length from an untyped parameter. }
  if DefaultHash(Key) <> FNV1aHash('') then Halt(1);
  {$ELSE}
  if DefaultHash(Key, SizeOf(Key)) <> FNV1aHash('abc') then Halt(1);
  {$ENDIF}
end.
