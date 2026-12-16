program Benchmark;

{$mode objfpc}{$H+}{$J-}

{
  Benchmark for ThreadSafeCollections-FP
  =======================================
  Measures throughput (ops/sec) for the four collections across the core
  operations.  Each scenario is run RUNS times; the best and worst runs are
  dropped and the remaining times are averaged (trimmed mean).

  Collections benchmarked
    - TThreadSafeList<Integer>
    - TThreadSafeDictionary<string, Integer>
    - TThreadSafeHashSet<Integer>
    - TThreadSafeDeque<Integer>

  Scenarios per collection
    Single-threaded
      Add / PushBack        GItemCount items
      Contains / TryGetValue / Peek
      Remove / PopFront
      Iterate (for-in)
      Sort (List only)

    Multi-threaded  (THREAD_COUNT concurrent threads, GItemCount total)
      Concurrent Add
      Concurrent mixed read+write

  Output
    One line per scenario:
      [Collection] [Scenario]  N items  avg X us  best Y us  ops/s Z

  Options
    --size=N       run only one size (1..MAX_ITEMS)
    --affinity     pin the timing thread to CPU core 0 (Windows only)
}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils, Classes, DateUtils, Math, SyncObjs,
  {$IFDEF MSWINDOWS}Windows,{$ELSE}BaseUnix, Unix,{$ENDIF}
  {$IFDEF LINUX}Linux,{$ENDIF}
  ThreadSafeCollections.List,
  ThreadSafeCollections.Dictionary,
  ThreadSafeCollections.HashSet,
  ThreadSafeCollections.Deque,
  HashFunctions;

const
  MAX_ITEMS    = 1000000;  // maximum collection size (pre-allocates data arrays)
  THREAD_COUNT = 4;        // threads for multi-threaded scenarios
  RUNS         = 5;        // total runs per scenario (best+worst trimmed)
  TRIM         = 1;        // runs to drop from each end before averaging

  SIZES: array[0..3] of Integer = (1000, 10000, 100000, 1000000);

var
  GItemCount:     Integer;  // active size for current pass
  GContainsCount: Integer;  // 1% of GItemCount for O(n) Contains

{ ============================================================
  Helpers
  ============================================================ }

type
  TTimings = array[0..RUNS - 1] of Int64;

var
  Samples: TTimings;  // microseconds, in measurement order

{ Run AProc RUNS times, return trimmed-mean microseconds and best microseconds. }
{$IFDEF MSWINDOWS}
var
  GPerfFreq: Int64;  // counts per second, initialised once in main block
{$ENDIF}

function ReadTimestamp: Int64;
{$IFDEF MSWINDOWS}
begin
  QueryPerformanceCounter(Result);
end;
{$ELSE}
var
  {$IFDEF LINUX}
  CurrentTime: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC, @CurrentTime) <> 0 then
    RaiseLastOSError;
  Result := Int64(CurrentTime.tv_sec) * 1000000 + CurrentTime.tv_nsec div 1000;
  {$ELSE}
  CurrentTime: TTimeVal;
begin
  fpgettimeofday(@CurrentTime, nil);
  Result := Int64(CurrentTime.tv_sec) * 1000000 + CurrentTime.tv_usec;
  {$ENDIF}
end;
{$ENDIF}

procedure RunScenario(AProc: TProcedure; out AvgUs, BestUs: Int64;
  ASetup: TProcedure = nil; ATeardown: TProcedure = nil);
var
  Sorted: TTimings;
  I, J, K: Integer;
  C0, C1: Int64;
  Sum, Tmp: Int64;
begin
  for I := 0 to RUNS - 1 do
  begin
    try
      if Assigned(ASetup) then
        ASetup;
      C0 := ReadTimestamp;
      AProc;
      C1 := ReadTimestamp;
    finally
      if Assigned(ATeardown) then
        ATeardown;
    end;
    {$IFDEF MSWINDOWS}
    Samples[I] := Round((C1 - C0) * 1000000.0 / GPerfFreq);
    {$ELSE}
    Samples[I] := C1 - C0;
    {$ENDIF}
  end;

  // simple insertion sort for RUNS elements
  Sorted := Samples;
  for J := 1 to High(Sorted) do
  begin
    Tmp := Sorted[J];
    K := J - 1;
    while (K >= 0) and (Sorted[K] > Tmp) do
    begin
      Sorted[K + 1] := Sorted[K];
      Dec(K);
    end;
    Sorted[K + 1] := Tmp;
  end;

  BestUs := Sorted[0];
  Sum := 0;
  for I := TRIM to RUNS - 1 - TRIM do
    Sum := Sum + Sorted[I];
  AvgUs := Sum div (RUNS - 2 * TRIM);
end;

var
  GCsvFile: TextFile;
  GTimestamp: string;

procedure PrintResult(const Collection, Scenario: string;
                      Operations: Integer; AvgUs, BestUs: Int64);
var
  OpsPerSec: Int64;
  I: Integer;
begin
  if AvgUs > 0 then
    OpsPerSec := (Int64(Operations) * 1000000 + AvgUs div 2) div AvgUs
  else
    OpsPerSec := 0;
  WriteLn(Format('  %-14s  %-32s  %7d ops  avg %7d us  best %7d us  %12d ops/s',
    [Collection, Scenario, Operations, AvgUs, BestUs, OpsPerSec]));

  Write(GCsvFile, Format('%s,%s,%s,%d,%d,%d,%d,%d',
    [GTimestamp, Collection, Scenario, GItemCount, Operations, AvgUs, BestUs, OpsPerSec]));
  for I := Low(Samples) to High(Samples) do
    Write(GCsvFile, ',', Samples[I]);
  WriteLn(GCsvFile);
end;

procedure Separator(const Title: string);
begin
  WriteLn;
  WriteLn('--- ', Title, ' ', StringOfChar('-', 60 - Length(Title)));
end;

{ ============================================================
  Integer comparison helper (required by TThreadSafeList)
  ============================================================ }

function CmpInt(const A, B: Integer): Integer;
begin
  if A < B then Result := -1
  else if A > B then Result := 1
  else Result := 0;
end;

{ ============================================================
  Pre-generated data (built once, reused across runs)
  ============================================================ }

type
  TIntList    = specialize TThreadSafeList<Integer>;
  TStrIntDict = specialize TThreadSafeDictionary<string, Integer>;
  TIntSet     = TThreadSafeHashSetInteger;
  TIntDeque   = specialize TThreadSafeDeque<Integer>;

const
  SHORT_STR_LEN = 8;
  LONG_STR_LEN  = 200;

var
  GIntegers:     array[0..MAX_ITEMS - 1] of Integer;
  GStrings:      array[0..MAX_ITEMS - 1] of string;
  GShortStrings: array[0..MAX_ITEMS - 1] of string;
  GLongStrings:  array[0..MAX_ITEMS - 1] of string;
  GRandomOrder:  array[0..MAX_ITEMS - 1] of Integer;
  GBulkIntegers: array of Integer;
  GOverlapIntegers: array of Integer;

function MakeString(const Prefix: string; Index, TotalLen: Integer): string;
var
  S: string;
begin
  S := Prefix + IntToStr(Index);
  while Length(S) < TotalLen do
    S := S + 'x';
  SetLength(S, TotalLen);
  Result := S;
end;

procedure BuildData(N: Integer);
var
  I, J, Tmp: Integer;
begin
  GItemCount     := N;
  GContainsCount := Max(1, N div 100);  // 1% of N, minimum 1
  SetLength(GBulkIntegers, N);
  SetLength(GOverlapIntegers, N);
  RandSeed := 42;
  for I := 0 to N - 1 do
  begin
    GIntegers[I]     := I;
    GStrings[I]      := 'key_' + IntToStr(I);
    GShortStrings[I] := MakeString('k', I, SHORT_STR_LEN);
    GLongStrings[I]  := MakeString('key_', I, LONG_STR_LEN);
    GRandomOrder[I]  := I;
    GBulkIntegers[I] := I;
    GOverlapIntegers[I] := I + N div 2;
  end;
  // Shuffle integers (for Sort benchmark)
  for I := N - 1 downto 1 do
  begin
    J := Random(I + 1);
    Tmp := GIntegers[I];
    GIntegers[I] := GIntegers[J];
    GIntegers[J] := Tmp;
  end;
  // Shuffle GRandomOrder (for random-read benchmarks)
  for I := N - 1 downto 1 do
  begin
    J := Random(I + 1);
    Tmp := GRandomOrder[I];
    GRandomOrder[I] := GRandomOrder[J];
    GRandomOrder[J] := Tmp;
  end;
end;

{ ============================================================
  TThreadSafeList<Integer> benchmarks
  ============================================================ }

var
  GList: TIntList;

procedure EmptyList;
begin
  GList := TIntList.Create(@CmpInt);
end;

procedure FreeList;
begin
  FreeAndNil(GList);
end;

procedure ListAdd;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    GList.Add(GIntegers[I]);
end;

// List.Contains is a linear scan (O(n)) — use GContainsCount (1% of GItemCount)
// to avoid an O(n^2) benchmark that takes minutes.

procedure FilledList;
var I: Integer;
begin
  EmptyList;
  for I := 0 to GItemCount - 1 do
    GList.Add(GIntegers[I]);
end;

procedure ListContains;
var I: Integer;
begin
  for I := 0 to GContainsCount - 1 do
    if not GList.Contains(GIntegers[GRandomOrder[I]]) then
      raise Exception.Create('Expected a successful lookup');
end;

procedure ListSort;
begin
  GList.Sort;
end;

procedure ListIterate;
var
  Iter: TIntList.TEnumerator;
begin
  Iter := GList.GetEnumerator;
  try
    while Iter.MoveNext do ;
  finally
    Iter.Free;
  end;
end;

procedure ListDelete;
var I: Integer;
begin
  for I := GItemCount - 1 downto 0 do
    GList.Delete(I);
end;

procedure ListReadSequential;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    if GList[I] <> GIntegers[I] then
      raise Exception.Create('Sequential list read failed');
end;

procedure ListReadRandom;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    if GList[GRandomOrder[I]] <> GIntegers[GRandomOrder[I]] then
      raise Exception.Create('Random list read failed');
end;

type
  TRangeWorker = class(TThread)
  protected
    FStart, FCount: Integer;
  public
    constructor Create(AStart, ACount: Integer);
  end;
  TWorkerClass = class of TRangeWorker;

constructor TRangeWorker.Create(AStart, ACount: Integer);
begin
  inherited Create(True);
  FStart := AStart;
  FCount := ACount;
end;

procedure RunWorkers(Worker: TWorkerClass; Consumer: TWorkerClass = nil);
var
  Threads: array[0..THREAD_COUNT - 1] of TRangeWorker;
  GroupSize, I, First, Limit: Integer;
  WorkerType: TWorkerClass;
begin
  // Each group covers [0, GItemCount) once, even for fewer items than
  // workers. Producer and consumer groups each process the whole input.
  GroupSize := THREAD_COUNT;
  if Assigned(Consumer) then
    GroupSize := THREAD_COUNT div 2;

  FillChar(Threads, SizeOf(Threads), 0);
  try
    for I := 0 to High(Threads) do
    begin
      First := (I mod GroupSize) * GItemCount div GroupSize;
      Limit := (I mod GroupSize + 1) * GItemCount div GroupSize;
      if I < GroupSize then
        WorkerType := Worker
      else
        WorkerType := Consumer;
      Threads[I] := WorkerType.Create(First, Limit - First);
    end;
    for I := 0 to High(Threads) do
      Threads[I].Start;
    for I := 0 to High(Threads) do
    begin
      Threads[I].WaitFor;
      if Assigned(Threads[I].FatalException) then
        raise Exception.CreateFmt('%s failed with %s',
          [Threads[I].ClassName, Threads[I].FatalException.ClassName]);
    end;
  finally
    // If a producer fails, consumers must stop waiting for missing items.
    for I := 0 to High(Threads) do
      if Assigned(Threads[I]) then
        Threads[I].Terminate;
    for I := 0 to High(Threads) do
      Threads[I].Free;
  end;
end;

procedure CheckCount(Actual, Expected: Integer);
begin
  if Actual <> Expected then
    raise Exception.CreateFmt('Expected %d items, got %d', [Expected, Actual]);
end;

{ Multi-threaded List add }

type
  TListAddThread = class(TRangeWorker)
    procedure Execute; override;
  end;

procedure TListAddThread.Execute;
var I: Integer;
begin
  for I := FStart to FStart + FCount - 1 do
    GList.Add(GIntegers[I]);
end;

procedure ListMTAdd;
begin
  EmptyList;
  try
    RunWorkers(TListAddThread);
    CheckCount(GList.Count, GItemCount);
  finally
    FreeList;
  end;
end;


{ ============================================================
  TThreadSafeDictionary<string,Integer> benchmarks
  ============================================================ }

var
  GDict: TStrIntDict;

procedure EmptyDict;
begin
  GDict := TStrIntDict.Create;
end;

procedure FreeDict;
begin
  FreeAndNil(GDict);
end;

procedure DictAdd;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    GDict.Add(GStrings[I], I);
end;

var
  GDictSource: TStrIntDict;

procedure SetupDictAddRange;
var I: Integer;
begin
  GDict := TStrIntDict.Create;
  try
    GDictSource := TStrIntDict.Create(GItemCount);
    for I := 0 to GItemCount - 1 do
      GDictSource.Add(GStrings[I], I);
  except
    GDictSource.Free;
    GDictSource := nil;
    GDict.Free;
    GDict := nil;
    raise;
  end;
end;

procedure DictAddRange;
begin
  GDict.AddRange(GDictSource);
end;

procedure TeardownDictAddRange;
begin
  GDictSource.Free;
  GDictSource := nil;
  GDict.Free;
  GDict := nil;
end;

procedure DictAddOrSet;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    GDict.AddOrSetValue(GStrings[I], I);
end;

procedure FilledDict;
var I: Integer;
begin
  EmptyDict;
  for I := 0 to GItemCount - 1 do
    GDict.Add(GStrings[I], I);
end;

procedure DictTryGet;
var I, V: Integer;
begin
  for I := 0 to GItemCount - 1 do
    if not GDict.TryGetValue(GStrings[I], V) then
      raise Exception.Create('Expected a successful lookup');
end;

procedure DictRemove;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    GDict.Remove(GStrings[I]);
end;

procedure DictShortStringAdd;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    GDict.Add(GShortStrings[I], I);
end;

procedure ShortDict;
var I: Integer;
begin
  EmptyDict;
  for I := 0 to GItemCount - 1 do
    GDict.Add(GShortStrings[I], I);
end;

procedure DictShortStringRead;
var I, V: Integer;
begin
  for I := 0 to GItemCount - 1 do
    if not GDict.TryGetValue(GShortStrings[I], V) then
      raise Exception.Create('Expected a successful lookup');
end;

procedure DictLongStringAdd;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    GDict.Add(GLongStrings[I], I);
end;

procedure LongDict;
var I: Integer;
begin
  EmptyDict;
  for I := 0 to GItemCount - 1 do
    GDict.Add(GLongStrings[I], I);
end;

procedure DictLongStringRead;
var I, V: Integer;
begin
  for I := 0 to GItemCount - 1 do
    if not GDict.TryGetValue(GLongStrings[I], V) then
      raise Exception.Create('Expected a successful lookup');
end;

procedure DictReadSequential;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    if GDict[GStrings[I]] <> I then
      raise Exception.Create('Dictionary read failed');
end;

procedure DictReadRandom;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    if GDict[GStrings[GRandomOrder[I]]] <> GRandomOrder[I] then
      raise Exception.Create('Dictionary read failed');
end;

procedure DictIterate;
var
  Iter: TStrIntDict.TEnumerator;
begin
  Iter := GDict.GetEnumerator;
  try
    while Iter.MoveNext do ;
  finally
    Iter.Free;
  end;
end;

{ Multi-threaded Dictionary add }

type
  TDictAddThread = class(TRangeWorker)
    procedure Execute; override;
  end;

procedure TDictAddThread.Execute;
var I: Integer;
begin
  for I := FStart to FStart + FCount - 1 do
    GDict.Add(GStrings[I], I);
end;

procedure DictMTAdd;
begin
  EmptyDict;
  try
    RunWorkers(TDictAddThread);
    CheckCount(GDict.Count, GItemCount);
  finally
    FreeDict;
  end;
end;

{ Multi-threaded Dictionary mixed read+write }

type
  TDictMixedThread = class(TRangeWorker)
    procedure Execute; override;
  end;

procedure TDictMixedThread.Execute;
var I, V: Integer;
begin
  for I := FStart to FStart + FCount - 1 do
  begin
    if I mod 2 = 0 then
      GDict.Add(GStrings[I], I)
    else if GDict.TryGetValue(GStrings[I], V) then
      raise Exception.Create('Expected a missing dictionary key');
  end;
end;

procedure DictMTMixed;
begin
  EmptyDict;
  try
    RunWorkers(TDictMixedThread);
    CheckCount(GDict.Count, (GItemCount + 1) div 2);
  finally
    FreeDict;
  end;
end;

{ ============================================================
  TThreadSafeHashSet<Integer> benchmarks
  ============================================================ }

var
  GSet: TIntSet;

procedure EmptySet;
begin
  GSet := TIntSet.Create;
end;

procedure FreeSet;
begin
  FreeAndNil(GSet);
end;

procedure SetAdd;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    GSet.Add(GIntegers[I]);
end;

procedure SetAddRange;
begin
  GSet.AddRange(GBulkIntegers);
end;

var
  GIntersectOtherSet: TIntSet;

procedure SetupSetIntersect;
begin
  GSet := TIntSet.Create(GItemCount);
  try
    GIntersectOtherSet := TIntSet.Create(GItemCount);
    GSet.AddRange(GBulkIntegers);
    GIntersectOtherSet.AddRange(GOverlapIntegers);
  except
    GIntersectOtherSet.Free;
    GIntersectOtherSet := nil;
    GSet.Free;
    GSet := nil;
    raise;
  end;
end;

procedure SetIntersectHalf;
begin
  GSet.IntersectWith(GIntersectOtherSet);
end;

procedure TeardownSetIntersect;
begin
  GIntersectOtherSet.Free;
  GIntersectOtherSet := nil;
  GSet.Free;
  GSet := nil;
end;

procedure FilledSet;
var I: Integer;
begin
  EmptySet;
  for I := 0 to GItemCount - 1 do
    GSet.Add(GIntegers[I]);
end;

procedure SetContains;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    if not GSet.Contains(GIntegers[I]) then
      raise Exception.Create('Expected a successful lookup');
end;

procedure SetRemove;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    GSet.Remove(GIntegers[I]);
end;

procedure SetIterate;
var
  Iter: specialize TThreadSafeHashSet<Integer>.TEnumerator;
begin
  Iter := GSet.GetEnumerator;
  try
    while Iter.MoveNext do ;
  finally
    Iter.Free;
  end;
end;

procedure SetReadRandom;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    if not GSet.Contains(GRandomOrder[I]) then
      raise Exception.Create('Expected a successful lookup');
end;

var
  GStrSet: TThreadSafeHashSetString;

procedure EmptyStrSet;
begin
  GStrSet := TThreadSafeHashSetString.Create;
end;

procedure FreeStrSet;
begin
  FreeAndNil(GStrSet);
end;

procedure SetShortStringAdd;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    GStrSet.Add(GShortStrings[I]);
end;

procedure ShortStrSet;
var I: Integer;
begin
  EmptyStrSet;
  for I := 0 to GItemCount - 1 do
    GStrSet.Add(GShortStrings[I]);
end;

procedure SetShortStringContains;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    if not GStrSet.Contains(GShortStrings[I]) then
      raise Exception.Create('Expected a successful lookup');
end;

procedure SetLongStringAdd;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    GStrSet.Add(GLongStrings[I]);
end;

procedure LongStrSet;
var I: Integer;
begin
  EmptyStrSet;
  for I := 0 to GItemCount - 1 do
    GStrSet.Add(GLongStrings[I]);
end;

procedure SetLongStringContains;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    if not GStrSet.Contains(GLongStrings[I]) then
      raise Exception.Create('Expected a successful lookup');
end;

{ Multi-threaded HashSet add }

type
  TSetAddThread = class(TRangeWorker)
    procedure Execute; override;
  end;

procedure TSetAddThread.Execute;
var I: Integer;
begin
  for I := FStart to FStart + FCount - 1 do
    GSet.Add(GIntegers[I]);
end;

procedure SetMTAdd;
begin
  EmptySet;
  try
    RunWorkers(TSetAddThread);
    CheckCount(GSet.Count, GItemCount);
  finally
    FreeSet;
  end;
end;

{ Multi-threaded HashSet mixed read+write }

type
  TSetMixedThread = class(TRangeWorker)
    procedure Execute; override;
  end;

procedure TSetMixedThread.Execute;
var I: Integer;
begin
  for I := FStart to FStart + FCount - 1 do
  begin
    if I mod 2 = 0 then
      GSet.Add(GIntegers[I])
    else if GSet.Contains(GIntegers[I]) then
      raise Exception.Create('Expected a missing set member');
  end;
end;

procedure SetMTMixed;
begin
  EmptySet;
  try
    RunWorkers(TSetMixedThread);
    CheckCount(GSet.Count, (GItemCount + 1) div 2);
  finally
    FreeSet;
  end;
end;

{ ============================================================
  TThreadSafeDeque<Integer> benchmarks
  ============================================================ }

var
  GDeque: TIntDeque;

procedure EmptyDeque;
begin
  GDeque := TIntDeque.Create;
end;

procedure FreeDeque;
begin
  FreeAndNil(GDeque);
end;

procedure DequePushBack;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    GDeque.PushBack(GIntegers[I]);
end;

procedure DequePushFront;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    GDeque.PushFront(GIntegers[I]);
end;

procedure FilledDeque;
var I: Integer;
begin
  EmptyDeque;
  for I := 0 to GItemCount - 1 do
    GDeque.PushBack(GIntegers[I]);
end;

procedure DequePopBack;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    if GDeque.PopBack <> GIntegers[GItemCount - I - 1] then
      raise Exception.Create('Unexpected value popped from deque');
end;

procedure DequePopFront;
var I: Integer;
begin
  for I := 0 to GItemCount - 1 do
    if GDeque.PopFront <> GIntegers[I] then
      raise Exception.Create('Unexpected value popped from deque');
end;

procedure DequeIterate;
var
  Iter: TIntDeque.TEnumerator;
begin
  Iter := GDeque.GetEnumerator;
  try
    while Iter.MoveNext do ;
  finally
    Iter.Free;
  end;
end;

{ Multi-threaded Deque push/pop }

type
  TDequePushThread = class(TRangeWorker)
    procedure Execute; override;
  end;

procedure TDequePushThread.Execute;
var I: Integer;
begin
  for I := FStart to FStart + FCount - 1 do
    GDeque.PushBack(GIntegers[I]);
end;

procedure DequeMTPush;
begin
  EmptyDeque;
  try
    RunWorkers(TDequePushThread);
    CheckCount(GDeque.Count, GItemCount);
  finally
    FreeDeque;
  end;
end;

{ Multi-threaded Deque mixed producer/consumer }

type
  TDequeProducerThread = class(TRangeWorker)
    procedure Execute; override;
  end;

  TDequeConsumerThread = class(TRangeWorker)
    procedure Execute; override;
  end;

procedure TDequeProducerThread.Execute;
var I: Integer;
begin
  for I := FStart to FStart + FCount - 1 do
    GDeque.PushBack(GIntegers[I]);
end;

procedure TDequeConsumerThread.Execute;
var I, V: Integer;
begin
  for I := 0 to FCount - 1 do
  begin
    while not GDeque.TryPopFront(V) do
    begin
      if Terminated then
        Exit;
      Sleep(0);
    end;
  end;
end;

procedure DequeMTProducerConsumer;
begin
  EmptyDeque;
  try
    RunWorkers(TDequeProducerThread, TDequeConsumerThread);
    CheckCount(GDeque.Count, 0);
  finally
    FreeDeque;
  end;
end;

{ ============================================================
  RunAllScenarios — runs every benchmark at current GItemCount
  ============================================================ }

procedure RunAllScenarios;
var
  Avg, Best: Int64;  // microseconds
  T: string;
begin
  T := IntToStr(GItemCount);
  WriteLn;
  WriteLn('════════════════════════════════════════════════════');
  WriteLn('  N = ', GItemCount, ' items');
  WriteLn('════════════════════════════════════════════════════');

  { ---- List ---- }
  Separator('TThreadSafeList<Integer>  —  single-threaded');
  RunScenario(@ListAdd, Avg, Best, @EmptyList, @FreeList);
  PrintResult('List', 'Add',             GItemCount,     Avg, Best);
  RunScenario(@ListContains, Avg, Best, @FilledList, @FreeList);
  PrintResult('List', 'Contains (1%)',   GContainsCount, Avg, Best);
  RunScenario(@ListReadSequential, Avg, Best, @FilledList, @FreeList);
  PrintResult('List', 'Read sequential', GItemCount,     Avg, Best);
  RunScenario(@ListReadRandom, Avg, Best, @FilledList, @FreeList);
  PrintResult('List', 'Read random',     GItemCount,     Avg, Best);
  RunScenario(@ListSort, Avg, Best, @FilledList, @FreeList);
  PrintResult('List', 'Sort',            GItemCount,     Avg, Best);
  RunScenario(@ListIterate, Avg, Best, @FilledList, @FreeList);
  PrintResult('List', 'Iterate',         GItemCount,     Avg, Best);
  RunScenario(@ListDelete, Avg, Best, @FilledList, @FreeList);
  PrintResult('List', 'Delete (all)',    GItemCount,     Avg, Best);

  Separator('TThreadSafeList  —  MT ' + T + ' items / ' + IntToStr(THREAD_COUNT) + ' threads');
  RunScenario(@ListMTAdd, Avg, Best);
  PrintResult('List', 'MT Add', GItemCount, Avg, Best);

  { ---- Dictionary ---- }
  Separator('TThreadSafeDictionary  —  single-threaded');
  RunScenario(@DictAdd, Avg, Best, @EmptyDict, @FreeDict);
  PrintResult('Dictionary', 'Add (~10 char keys)',  GItemCount, Avg, Best);
  RunScenario(@DictAddRange, Avg, Best, @SetupDictAddRange, @TeardownDictAddRange);
  PrintResult('Dictionary', 'AddRange (collection)', GItemCount, Avg, Best);
  RunScenario(@DictAddOrSet, Avg, Best, @EmptyDict, @FreeDict);
  PrintResult('Dictionary', 'AddOrSetValue (new)',   GItemCount, Avg, Best);
  RunScenario(@DictTryGet, Avg, Best, @FilledDict, @FreeDict);
  PrintResult('Dictionary', 'TryGetValue',          GItemCount, Avg, Best);
  RunScenario(@DictReadSequential, Avg, Best, @FilledDict, @FreeDict);
  PrintResult('Dictionary', 'Read sequential',      GItemCount, Avg, Best);
  RunScenario(@DictReadRandom, Avg, Best, @FilledDict, @FreeDict);
  PrintResult('Dictionary', 'Read random',          GItemCount, Avg, Best);
  RunScenario(@DictShortStringAdd, Avg, Best, @EmptyDict, @FreeDict);
  PrintResult('Dictionary', 'Add (8 char keys)',    GItemCount, Avg, Best);
  RunScenario(@DictShortStringRead, Avg, Best, @ShortDict, @FreeDict);
  PrintResult('Dictionary', 'Read (8 char keys)',   GItemCount, Avg, Best);
  RunScenario(@DictLongStringAdd, Avg, Best, @EmptyDict, @FreeDict);
  PrintResult('Dictionary', 'Add (200 char keys)',  GItemCount, Avg, Best);
  RunScenario(@DictLongStringRead, Avg, Best, @LongDict, @FreeDict);
  PrintResult('Dictionary', 'Read (200 char keys)', GItemCount, Avg, Best);
  RunScenario(@DictIterate, Avg, Best, @FilledDict, @FreeDict);
  PrintResult('Dictionary', 'Iterate',              GItemCount, Avg, Best);
  RunScenario(@DictRemove, Avg, Best, @FilledDict, @FreeDict);
  PrintResult('Dictionary', 'Remove',               GItemCount, Avg, Best);

  Separator('TThreadSafeDictionary  —  MT ' + T + ' items / ' + IntToStr(THREAD_COUNT) + ' threads');
  RunScenario(@DictMTAdd,   Avg, Best);
  PrintResult('Dictionary', 'MT Add',        GItemCount, Avg, Best);
  RunScenario(@DictMTMixed, Avg, Best);
  PrintResult('Dictionary', 'MT Add+TryGet', GItemCount, Avg, Best);

  { ---- HashSet ---- }
  Separator('TThreadSafeHashSet<Integer>  —  single-threaded');
  RunScenario(@SetAdd, Avg, Best, @EmptySet, @FreeSet);
  PrintResult('HashSet', 'Add (int)',           GItemCount, Avg, Best);
  RunScenario(@SetAddRange, Avg, Best, @EmptySet, @FreeSet);
  PrintResult('HashSet', 'AddRange (array)',    GItemCount, Avg, Best);
  RunScenario(@SetIntersectHalf, Avg, Best, @SetupSetIntersect, @TeardownSetIntersect);
  PrintResult('HashSet', 'Intersect (50%)', GItemCount, Avg, Best);
  RunScenario(@SetContains, Avg, Best, @FilledSet, @FreeSet);
  PrintResult('HashSet', 'Contains (int)',       GItemCount, Avg, Best);
  RunScenario(@SetReadRandom, Avg, Best, @FilledSet, @FreeSet);
  PrintResult('HashSet', 'Contains random',      GItemCount, Avg, Best);
  RunScenario(@SetIterate, Avg, Best, @FilledSet, @FreeSet);
  PrintResult('HashSet', 'Iterate',              GItemCount, Avg, Best);
  RunScenario(@SetRemove, Avg, Best, @FilledSet, @FreeSet);
  PrintResult('HashSet', 'Remove',               GItemCount, Avg, Best);

  Separator('TThreadSafeHashSet<string>  —  single-threaded');
  RunScenario(@SetShortStringAdd, Avg, Best, @EmptyStrSet, @FreeStrSet);
  PrintResult('HashSet', 'Add (8 char)',        GItemCount, Avg, Best);
  RunScenario(@SetShortStringContains, Avg, Best, @ShortStrSet, @FreeStrSet);
  PrintResult('HashSet', 'Contains (8 char)',   GItemCount, Avg, Best);
  RunScenario(@SetLongStringAdd, Avg, Best, @EmptyStrSet, @FreeStrSet);
  PrintResult('HashSet', 'Add (200 char)',       GItemCount, Avg, Best);
  RunScenario(@SetLongStringContains, Avg, Best, @LongStrSet, @FreeStrSet);
  PrintResult('HashSet', 'Contains (200 char)',  GItemCount, Avg, Best);

  Separator('TThreadSafeHashSet  —  MT ' + T + ' items / ' + IntToStr(THREAD_COUNT) + ' threads');
  RunScenario(@SetMTAdd,   Avg, Best);
  PrintResult('HashSet', 'MT Add',          GItemCount, Avg, Best);
  RunScenario(@SetMTMixed, Avg, Best);
  PrintResult('HashSet', 'MT Add+Contains', GItemCount, Avg, Best);

  { ---- Deque ---- }
  Separator('TThreadSafeDeque<Integer>  —  single-threaded');
  RunScenario(@DequePushBack, Avg, Best, @EmptyDeque, @FreeDeque);
  PrintResult('Deque', 'PushBack',  GItemCount, Avg, Best);
  RunScenario(@DequePushFront, Avg, Best, @EmptyDeque, @FreeDeque);
  PrintResult('Deque', 'PushFront', GItemCount, Avg, Best);
  RunScenario(@DequePopFront, Avg, Best, @FilledDeque, @FreeDeque);
  PrintResult('Deque', 'PopFront',  GItemCount, Avg, Best);
  RunScenario(@DequePopBack, Avg, Best, @FilledDeque, @FreeDeque);
  PrintResult('Deque', 'PopBack',   GItemCount, Avg, Best);
  RunScenario(@DequeIterate, Avg, Best, @FilledDeque, @FreeDeque);
  PrintResult('Deque', 'Iterate',   GItemCount, Avg, Best);

  Separator('TThreadSafeDeque  —  MT ' + T + ' items / ' + IntToStr(THREAD_COUNT) + ' threads');
  RunScenario(@DequeMTPush,             Avg, Best);
  PrintResult('Deque', 'MT PushBack',          GItemCount, Avg, Best);
  RunScenario(@DequeMTProducerConsumer, Avg, Best);
  PrintResult('Deque', 'MT Producer/Consumer',  2 * GItemCount, Avg, Best);
end;

{ ============================================================
  Main
  ============================================================ }

var
  CsvFilename:  string;
  SizeIdx:      Integer;
  I:            Integer;
  AffinityMode: Boolean;
  RequestedSize: Integer;
  Arg: string;

begin
  {$IFDEF MSWINDOWS}
  QueryPerformanceFrequency(GPerfFreq);
  {$ENDIF}
  GTimestamp  := FormatDateTime('yyyymmdd_hhnnss', Now);
  CsvFilename := 'benchmark_' + GTimestamp + '.csv';

  // Parse --affinity flag: pins the main (timing) thread to CPU core 0 only.
  // Worker threads for MT scenarios remain free to run on any core so that
  // multi-threaded scenarios still exercise real parallelism.
  AffinityMode := False;
  RequestedSize := 0;
  for I := 1 to ParamCount do
  begin
    Arg := LowerCase(ParamStr(I));
    if Arg = '--affinity' then
      AffinityMode := True
    else if Pos('--size=', Arg) = 1 then
    begin
      if (not TryStrToInt(Copy(Arg, 8, MaxInt), RequestedSize)) or
         (RequestedSize < 1) or (RequestedSize > MAX_ITEMS) then
      begin
        WriteLn(Format('Invalid --size value. Expected 1..%d.', [MAX_ITEMS]));
        Halt(2);
      end;
    end;
  end;

  if AffinityMode then
  begin
    {$IFDEF MSWINDOWS}
    if SetThreadAffinityMask(GetCurrentThread, 1) = 0 then
      WriteLn(Format('Warning: SetThreadAffinityMask failed (error %d)', [GetLastError]));
    {$ELSE}
    WriteLn('Warning: --affinity is currently supported on Windows only.');
    AffinityMode := False;
    {$ENDIF}
  end;

  AssignFile(GCsvFile, CsvFilename);
  Rewrite(GCsvFile);
  Write(GCsvFile, 'timestamp,collection,scenario,items,operations,avg_us,best_us,ops_per_sec');
  for I := 1 to RUNS do
    Write(GCsvFile, ',sample_', I, '_us');
  WriteLn(GCsvFile);

  WriteLn('ThreadSafeCollections-FP Benchmark');
  WriteLn('====================================');
  if RequestedSize > 0 then
    WriteLn(Format('  Size          : %d', [RequestedSize]))
  else
    WriteLn(Format('  Sizes         : 1k / 10k / 100k / 1M', []));
  WriteLn(Format('  Runs per size : %d  (trimming best+worst %d each)', [RUNS, TRIM]));
  WriteLn(Format('  Threads (MT)  : %d', [THREAD_COUNT]));
  {$IFDEF MSWINDOWS}
  if AffinityMode then
    WriteLn('  CPU affinity  : main thread pinned to core 0')
  else
    WriteLn('  CPU affinity  : not pinned (use --affinity to stabilise 1M results)');
  {$ELSE}
  WriteLn('  CPU affinity  : not pinned (--affinity is Windows-only)');
  {$ENDIF}
  WriteLn(Format('  CSV output    : %s', [CsvFilename]));

  if RequestedSize > 0 then
  begin
    BuildData(RequestedSize);
    RunAllScenarios;
  end
  else
  begin
    for SizeIdx := 0 to High(SIZES) do
    begin
      BuildData(SIZES[SizeIdx]);
      RunAllScenarios;
    end;
  end;

  WriteLn;
  WriteLn('Done. Results saved to: ', CsvFilename);
  CloseFile(GCsvFile);
end.
