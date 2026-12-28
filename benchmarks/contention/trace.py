"""Measure TryAdd lock intervals in a temporary source copy on Linux x86-64."""
import csv
import itertools
import shutil
import subprocess
import tempfile
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
HEADER = ("trial,key,mode,workers,reserved,operations,growth_count,wait_ns,"
          "wait_p99_ns,ordinary_hold_ns,ordinary_p99_ns,growth_hold_ns,"
          "growth_max_ns,overlap_growth_ns,overlap_ordinary_ns,elapsed_ns")


def instrument(directory):
    src = directory / "src"
    shutil.copytree(ROOT / "src", src)
    path = src / "ThreadSafeCollections.Dictionary.pas"
    unit = path.read_text()
    start = unit.index("function TThreadSafeDictionary.TryAdd(")
    end = unit.index("procedure TThreadSafeDictionary.InternalInsertNew", start)
    body = unit[start:end].replace("\nvar\n", """
var
  Requested, Entered, Leaving: Int64;
  Capacity: Integer;
""")
    for lock in ("FLock", "FLock.Slots[0]"):
        acquire = f"  {lock}.Acquire;\n  try"
        release = f"  finally\n    {lock}.Release;"
        if body.count(acquire) != 1 or body.count(release) != 1:
            raise ValueError("TryAdd locking changed. Review instrumentation.")
        body = body.replace(acquire, f"""  Requested := TraceClock;
  {lock}.Acquire;
  try
    Entered := TraceClock;
    Capacity := Length(FBuckets);""")
        body = body.replace(release, f"""  finally
    Capacity := Length(FBuckets) - Capacity;
    Leaving := TraceClock;
    {lock}.Release;
    InsertTrace[TraceIndex].Requested := Requested;
    InsertTrace[TraceIndex].Entered := Entered;
    InsertTrace[TraceIndex].Leaving := Leaving;
    InsertTrace[TraceIndex].Growth := Capacity;
    Inc(TraceIndex);""")
    unit = unit[:start] + body + unit[end:]
    unit = unit.replace("  Generics.Collections;", """  Generics.Collections, Linux, BaseUnix;
type
  TInsertTrace = packed record
    Requested, Entered, Leaving, Growth: Int64;
  end;
var
  InsertTrace: array[0..99999] of TInsertTrace;
threadvar
  TraceIndex: Integer;
function TraceClock: Int64;
""", 1)
    unit = unit.replace("uses Math;", """uses Math;
function TraceClock: Int64;
var T: TTimeSpec;
begin
  if clock_gettime(CLOCK_MONOTONIC,@T) <> 0 then Halt(9);
  Result := T.tv_sec * 1000000000 + T.tv_nsec
end;""", 1)
    path.write_text(unit)
    return src


def covered(starts, ends, times):
    """Cumulative ns inside disjoint hold intervals up to each timestamp."""
    if not len(starts):
        return np.zeros_like(times)
    prefix = np.r_[0, np.cumsum(ends - starts)]
    count = np.searchsorted(ends, times, side="right")
    partial = np.maximum(0, times - np.r_[starts, np.iinfo(np.int64).max][count])
    return prefix[count] + partial


def summarize(path, row):
    trial, key, mode, workers, reserved, width, n, elapsed = row
    if (width, n) != ("1", "100000"):
        raise ValueError(row)
    raw = np.fromfile(path, dtype="<i8").reshape(100000, 4)
    requested, entered, leaving, growth = raw[raw[:, 1].argsort()].T
    wait = entered - requested
    hold = leaving - entered
    grew = growth != 0
    expected = [] if int(reserved) else [16 << i for i in range(14)]
    if growth[grew].tolist() != expected:
        raise ValueError("Unexpected growth sequence")
    if min(wait) < 0 or min(hold) < 0 or np.any(leaving[:-1] > entered[1:]):
        raise ValueError("Invalid or overlapping critical sections")
    overlaps = []
    for select in (grew, ~grew):
        args = entered[select], leaving[select]
        overlaps.append(int((covered(*args, entered) - covered(*args, requested)).sum()))
    if sum(overlaps) > wait.sum() or (workers == "1" and sum(overlaps)):
        raise ValueError("Invalid overlap")
    ordinary = hold[~grew]
    return [trial, key, mode, workers, reserved, n, grew.sum(), wait.sum(),
            np.percentile(wait, 99), ordinary.sum(), np.percentile(ordinary, 99),
            hold[grew].sum(), hold[grew].max(initial=0), *overlaps, elapsed]


def run(out):
    src = instrument(out)
    builds = {}
    for key, mode in itertools.product(("integer", "string"), ("default", "adaptive")):
        dest = out / f"{key}-{mode}"
        dest.mkdir()
        flags = ["-dTraceLocks"]
        if key == "string":
            flags.append("-dStringKeys")
        if mode == "adaptive":
            flags.append("-dTSC_ADAPTIVE_DICTIONARY")
        with (dest / "build.log").open("w") as log:
            subprocess.run(["fpc", "-O3", "-B", "-XX", *flags, f"-Fu{src}",
                            f"-FU{dest}", f"-FE{dest}", HERE / "Insertion.pas"],
                           cwd=dest, stdout=log, check=True)
        builds[key, mode] = dest / "Insertion"
    with (out / "locks.csv").open("w", newline="") as output:
        writer = csv.writer(output, lineterminator="\n")
        writer.writerow(HEADER.split(","))
        for trial in range(8):
            for key, mode in (reversed(builds) if trial % 2 else builds):
                result = subprocess.check_output(
                    [builds[key, mode], str(trial), out / "events"], cwd=out,
                    timeout=90, text=True)
                for row in csv.reader(result.splitlines()):
                    if row[:3] != [str(trial), key, mode]:
                        raise ValueError(row)
                    writer.writerow(summarize(out / f"events-{row[3]}-{row[4]}.bin", row))
                output.flush()


if __name__ == "__main__":
    (ROOT / "build-temp").mkdir(exist_ok=True)
    output = Path(tempfile.mkdtemp(prefix="locks-", dir=ROOT / "build-temp"))
    print(output, flush=True)
    run(output)
