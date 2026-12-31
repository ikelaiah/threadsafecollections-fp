program Retention;
{$mode objfpc}{$H+}
uses cthreads, SysUtils, Linux, BaseUnix,
  ThreadSafeCollections.Dictionary, ThreadSafeCollections.HashSet, ThreadSafeCollections.Deque;

const N = 65536;
type
  TKey = {$ifdef Words}AnsiString{$else}Integer{$endif};
  TMap = specialize TThreadSafeDictionary<TKey,Integer>;
  TStriped = specialize TStripedDictionary<TKey,Integer>;
  TSet = {$ifdef Words}TThreadSafeHashSetString{$else}TThreadSafeHashSetInteger{$endif};
  TParts = {$ifdef Words}TStripedHashSetString{$else}TStripedHashSetInteger{$endif};
  TQueue = specialize TThreadSafeDeque<TKey>;
  TKind = (Dictionary, StripedMap, HashSet, StripedSet, Deque);
var
  Keys: array[0..N-1] of TKey;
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

procedure Remove(I: Integer);
begin
  case Kind of
    Dictionary: if not D.Remove(Keys[I]) then Halt(5);
    StripedMap: if not R.Remove(Keys[I]) then Halt(6);
    HashSet: if not S.Remove(Keys[I]) then Halt(7);
    StripedSet: if not P.Remove(Keys[I]) then Halt(8);
    Deque: if Q.PopFront<>Keys[I] then Halt(9);
  end;
end;

procedure Reclaim;
begin
  {$ifdef Baseline}
  case Kind of
    Dictionary: D.TrimExcess;
    StripedMap: R.TrimExcess;
  end;
  {$else}
  if Mode='reuse' then Exit;
  case Kind of
    Dictionary: D.Compact;
    StripedMap: R.Compact;
    HashSet: S.Compact;
    StripedSet: P.Compact;
    Deque: Q.TrimExcess;
  end;
  {$endif}
end;

procedure Check(Live: Integer);
var I,V,Count: Integer;
    A: specialize TArray<TKey>;
begin
  case Kind of
    Dictionary: Count := D.Count;
    StripedMap: Count := R.Count;
    HashSet: Count := S.Count;
    StripedSet: Count := P.Count;
    Deque: Count := Q.Count;
  end;
  if Count<>Live then Halt(10);
  if Kind=Deque then A := Q.ToArray;
  for I := N-Live to N-1 do
    case Kind of
      Dictionary: if not D.TryGetValue(Keys[I],V) or (V<>I) then Halt(11);
      StripedMap: if not R.TryGetValue(Keys[I],V) or (V<>I) then Halt(12);
      HashSet: if not S.Contains(Keys[I]) then Halt(13);
      StripedSet: if not P.Contains(Keys[I]) then Halt(14);
      Deque: if A[I-N+Live]<>Keys[I] then Halt(15);
    end;
end;

procedure Measure(Live: Integer);
var I: Integer;
    Start,FillTime,Base,Full,Before,After,Pause,Again,Refill: Int64;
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
  for I := 0 to N-1 do Add(I);
  FillTime := ClockNs-Start;
  Full := Heap-Base;
  for I := 0 to N-Live-1 do Remove(I);
  Before := Heap-Base;
  Start := ClockNs;
  Reclaim;
  Pause := ClockNs-Start;
  After := Heap-Base;
  Start := ClockNs;
  Reclaim;
  Again := ClockNs-Start;
  if Heap-Base<>After then Halt(16);
  Check(Live);
  Start := ClockNs;
  for I := 0 to N-Live-1 do Add(I);
  Refill := ClockNs-Start;
  if Kind=Deque then
  begin
    for I := 0 to N-1 do
      if Q.PopFront<>Keys[(N-Live+I) mod N] then Halt(17);
  end
  else Check(N);
  WriteLn(Kind,',',Live,',',Full,',',Before,',',After,',',FillTime,',',Pause,',',Again,',',Refill);
  D.Free; D := nil;
  R.Free; R := nil;
  S.Free; S := nil;
  P.Free; P := nil;
  Q.Free; Q := nil;
end;

var I: Integer;
begin
  Mode := ParamStr(1);
  for I := 0 to N-1 do Keys[I] := {$ifdef Words}'job-'+IntToStr(I){$else}I{$endif};
  // Warm up managed types, clock and generic comparers before taking deltas.
  D := TMap.Create;
  R := TStriped.Create;
  S := TSet.Create;
  P := TParts.Create;
  Q := TQueue.Create;
  D.Free; D := nil;
  R.Free; R := nil;
  S.Free; S := nil;
  P.Free; P := nil;
  Q.Free; Q := nil;
  ClockNs;
  for Kind := Low(TKind) to High(TKind) do
  begin
    Measure(0);
    Measure(1024);
    Measure(16384);
    Measure(N);
  end;
end.
