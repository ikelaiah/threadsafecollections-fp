program Peek;
{$mode objfpc}{$H+}
uses SysUtils, Linux, BaseUnix, ThreadSafeCollections.Deque;
type
  TItem = {$ifdef Words}AnsiString{$else}Integer{$endif};
  TQueue = specialize TThreadSafeDeque<TItem>;
  TItems = specialize TArray<TItem>;
var
  Q: TQueue;
  N, K, Reps, Trial, I: Integer;
  Back: Boolean;

function ClockNs: Int64;
var T: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC,@T)<>0 then Halt(1);
  Result := T.tv_sec*1000000000+T.tv_nsec;
end;

function Item(I: Integer): TItem;
begin
  Result := {$ifdef Words}'item-'+IntToStr(I){$else}I{$endif};
end;

procedure Measure(Partial: Boolean);
var
  A: TItems;
  Start,Elapsed: Int64;
  J,Idx: Integer;
begin
  Start := ClockNs;
  for J := 1 to Reps do
  begin
    if Partial then
    begin
      if Back then
      begin
        if not Q.TryPeekBackBatch(K,A) then Halt(2);
      end
      else if not Q.TryPeekFrontBatch(K,A) then Halt(3);
    end
    else A := Q.ToArray;
  end;
  Elapsed := ClockNs-Start;
  for J := 0 to K-1 do
  begin
    if Back then Idx := N-1-J else Idx := J;
    if Partial then
    begin
      if A[J]<>Item(Idx) then Halt(4);
    end
    else if A[Idx]<>Item(Idx) then Halt(5);
  end;
  WriteLn({$ifdef Words}'string'{$else}'integer'{$endif},',',N,',',K,',',Ord(Back),',',Trial,',',Ord(Partial),',',Reps,',',Elapsed);
end;

procedure Compare(Size,Amount,Calls: Integer);
begin
  N := Size;
  K := Amount;
  Reps := Calls;
  Q := TQueue.Create(N);
  try
    for I := 1 to N div 2 do Q.PushBack(Item(-I));
    for I := 1 to N div 2 do Q.PopFront;
    for I := 0 to N-1 do Q.PushBack(Item(I));
    for Back := False to True do
      for Trial := 0 to 12 do
      begin
        Measure(Odd(Trial));
        Measure(not Odd(Trial));
      end;
    if Q.Count<>N then Halt(6);
  finally
    Q.Free;
  end;
end;

begin
  Compare(64,8,20000);
  Compare(64,64,20000);
  Compare(4096,32,1000);
  Compare(4096,4096,1000);
end.
