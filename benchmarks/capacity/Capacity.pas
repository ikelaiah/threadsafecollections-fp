program Capacity;
{$mode objfpc}{$H+}
uses cthreads, SysUtils, Linux, BaseUnix, Generics.Collections, ThreadSafeCollections.Interfaces,
  ThreadSafeCollections.Dictionary, ThreadSafeCollections.HashSet, ThreadSafeCollections.Deque;

const MaxItems = 65536;
type
  TKey = {$ifdef Words}AnsiString{$else}Integer{$endif};
  TMap = specialize TThreadSafeDictionary<TKey,Integer>;
  TStriped = specialize TStripedDictionary<TKey,Integer>;
  TSet = {$ifdef Words}TThreadSafeHashSetString{$else}TThreadSafeHashSetInteger{$endif};
  TParts = {$ifdef Words}TStripedHashSetString{$else}TStripedHashSetInteger{$endif};
  TQueue = specialize TThreadSafeDeque<TKey>;
  TKind = (Dictionary, StripedMap, HashSet, StripedSet, Deque);
var
  Keys: array of TKey;
  Pairs: specialize TPairArray<TKey,Integer>;
  N: Integer;
  D: TMap;
  R: TStriped;
  S: TSet;
  P: TParts;
  Q: TQueue;
  Kind: TKind;
  Mode: string;

function ClockNs: Int64;
var T: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC,@T)<>0 then Halt(2);
  Result := T.tv_sec * 1000000000 + T.tv_nsec;
end;

function Heap: Int64;
begin
  Result := GetFPCHeapStatus.CurrHeapUsed;
end;

procedure Add(I: Integer);
begin
  case Kind of
    Dictionary: D.Add(Keys[I],I);
    StripedMap: R.Add(Keys[I],I);
    HashSet: if not S.Add(Keys[I]) then Halt(3);
    StripedSet: if not P.Add(Keys[I]) then Halt(4);
    Deque: Q.PushBack(Keys[I]);
  end;
end;

procedure Reserve;
begin
  {$ifndef Baseline}
  case Kind of
    Dictionary: D.EnsureCapacity(N);
    StripedMap: R.EnsureCapacity(N);
    HashSet: S.EnsureCapacity(N);
    StripedSet: P.EnsureCapacity(N);
    Deque: Q.EnsureCapacity(N);
  end;
  {$endif}
end;

procedure Fill(Bulk: Boolean);
var I: Integer;
begin
  if Bulk then
    case Kind of
      Dictionary: D.AddRange(Pairs);
      StripedMap: R.AddRange(Pairs);
      HashSet: S.AddRange(Keys);
      StripedSet: P.AddRange(Keys);
      Deque: Q.PushRangeBack(Keys);
    end
  else
    for I := 0 to N-1 do Add(I);
end;

procedure Check;
var I,V: Integer;
    A: specialize TArray<TKey>;
begin
  case Kind of
    Dictionary: if D.Count<>N then Halt(5);
    StripedMap: if R.Count<>N then Halt(6);
    HashSet: if S.Count<>N then Halt(7);
    StripedSet: if P.Count<>N then Halt(8);
    Deque: A := Q.ToArray;
  end;
  if (Kind=Deque) and (Length(A)<>N) then Halt(9);
  for I := 0 to N-1 do
    case Kind of
      Dictionary: if not D.TryGetValue(Keys[I],V) or (V<>I) then Halt(10);
      StripedMap: if not R.TryGetValue(Keys[I],V) or (V<>I) then Halt(11);
      HashSet: if not S.Contains(Keys[I]) then Halt(12);
      StripedSet: if not P.Contains(Keys[I]) then Halt(13);
      Deque: if A[I]<>Keys[I] then Halt(14);
    end;
end;

procedure Measure(Bulk: Boolean);
var Base,Start,Planned,FillNs,Full,ReadNs,RefillNs,Reserved: Int64;
    I: Integer;
begin
  Base := Heap;
  case Kind of
    Dictionary: D := TMap.Create;
    StripedMap: R := TStriped.Create;
    HashSet: S := TSet.Create;
    StripedSet: P := TParts.Create;
    Deque: Q := TQueue.Create;
  end;
  Start := ClockNs;
  if Mode='reserve' then Reserve;
  Planned := ClockNs-Start;
  Reserved := Heap-Base;
  Start := ClockNs;
  Fill(Bulk);
  FillNs := ClockNs-Start;
  Full := Heap-Base;
  Start := ClockNs;
  Check;
  ReadNs := ClockNs-Start;
  for I := 0 to N-1 do
    case Kind of
      Dictionary: if not D.Remove(Keys[I]) then Halt(15);
      StripedMap: if not R.Remove(Keys[I]) then Halt(16);
      HashSet: if not S.Remove(Keys[I]) then Halt(17);
      StripedSet: if not P.Remove(Keys[I]) then Halt(18);
      Deque: if Q.PopFront<>Keys[I] then Halt(19);
    end;
  Start := ClockNs;
  Fill(Bulk);
  RefillNs := ClockNs-Start;
  Check;
  WriteLn(Kind,',',N,',',Ord(Bulk),',',Reserved,',',Full,',',Planned,',',FillNs,',',ReadNs,',',RefillNs);
  D.Free; D := nil;
  R.Free; R := nil;
  S.Free; S := nil;
  P.Free; P := nil;
  Q.Free; Q := nil;
end;

var I,Pass: Integer;
begin
  Mode := ParamStr(1);
  for Pass := 1 to 2 do
  begin
    if Pass=1 then N := MaxItems else N := MaxItems*3 div 4;
    SetLength(Keys,N);
    SetLength(Pairs,N);
    for I := 0 to N-1 do
    begin
      Keys[I] := {$ifdef Words}'job-'+IntToStr(I){$else}I{$endif};
      Pairs[I].Key := Keys[I];
      Pairs[I].Value := I;
    end;
    for Kind := Low(TKind) to High(TKind) do
    begin
      if Pass=1 then Measure(False);
      Measure(True);
    end;
  end;
end.
