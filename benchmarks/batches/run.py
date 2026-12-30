"""Run from a checkout with v1.5.0 and redirect stdout to a new CSV."""
import csv
import math
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]


def build(work, mode):
    src = ROOT / "src"
    flags = ["-dBaseline"] if control else []
    if mode == "v150":
        archive = subprocess.check_output(["git", "archive", "v1.5.0", "src"], cwd=ROOT)
        subprocess.run(["tar", "-x", "-C", work], input=archive, check=True)
        src = work / "src"
        flags = ["-dBaseline"]
    elif mode == "restart":
        # Ablation for single takes only. Keep prefix locking but restart at zero.
        src = work / "restart-src"
        shutil.copytree(ROOT / "src", src)
        unit = src / "ThreadSafeCollections.HashSet.pas"
        text = unit.read_text()
        line = "FTakeBucket := OccupiedBucket(FTakeBucket);"
        if text.count(line) != 2:
            raise ValueError("Check the cursor implementation")
        unit.write_text(text.replace(line, "FTakeBucket := OccupiedBucket(0);", 1))
        flags = ["-dSingles"]
    subprocess.run(["fpc", "-B", "-O3", "-XX", *flags, f"-Fu{src}", f"-FU{work}",
                    f"-o{work / mode}", HERE / ("Payloads.pas" if payloads else "Claims.pas")], cwd=work, check=True,
                   stdout=sys.stderr)


payloads = sys.argv[1:] == ["--payloads"]
control = sys.argv[1:] == ["--control"]
guard = control or sys.argv[1:] == ["--guard"]
if sys.argv[1:] and not (guard or payloads):
    raise SystemExit("Usage: python3 run.py [--guard | --payloads | --control]")

with tempfile.TemporaryDirectory() as folder:
    work = Path(folder)
    modes = ["v150", "candidate"] + ([] if guard or payloads else ["restart"])
    for mode in modes:
        build(work, mode)
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow("trial mode job ns".split() if payloads else
                    "trial mode kind job workers size n ns spread_ns empty_bytes filled_bytes samples p95_ns".split())
    for trial in range(49 if control else 25 if guard else 13):
        for mode in modes:
            rows = subprocess.check_output([work / mode] + (["guard"] if guard else []), timeout=150, text=True)
            for row in csv.reader(rows.splitlines()):
                if payloads:
                    writer.writerow([trial, mode, *row])
                    continue
                times = sorted(map(int, row[9:]))
                writer.writerow([trial, mode, *row[:9], len(times), times[math.ceil(.95*len(times))-1]])
            sys.stdout.flush()
        modes = modes[1:] + modes[:1]
