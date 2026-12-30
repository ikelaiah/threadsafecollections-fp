"""Validate complete paired matrices and summarize elapsed time and worker samples."""
import argparse
import csv
import io
from pathlib import Path
from statistics import median


def cases(name):
    if name == "payloads":
        for job in ("Words", "Records", "Queue", "KnownKeys", "CheckedKeys"):
            yield "Managed", job, 1, 32, 32768
        return
    for kind in ("Plain", "Striped", "Front", "Back"):
        is_set = kind in ("Plain", "Striped")
        if name in ("guard", "repeat", "control"):
            for w in (1, 4):
                for job in (("Lookup", "InsertKeys") if is_set else ("Drain",)):
                    yield kind, job, w, 1, 262144
            continue
        for w in (1, 2, 4, 8):
            for size in (1, 8, 32, 128, 512):
                yield kind, "Drain", w, size, 8192
        for job in ("Sparse", "Collision", "Empty", "Exchange", "Lookup", "InsertKeys"):
            if is_set or job in ("Empty", "Exchange"):
                guard = job in ("Lookup", "InsertKeys")
                for size in ((1,) if guard else (1, 32)):
                    yield kind, job, 4, size, 65536 if guard else 1024 if job == "Collision" else 8192


def summarize(folder, name, writer):
    data = {}
    with (folder / f"{name}.csv").open(newline="") as file:
        for row in csv.DictReader(file):
            key = (row.get("kind", "Managed"), row["job"], int(row.get("workers", 1)),
                   int(row.get("size", 32)), int(row.get("n", 32768)), row["mode"], int(row["trial"]))
            if key in data or int(row["ns"]) <= 0:
                raise ValueError(key)
            if name != "payloads":
                _, _, workers, size, n, _, _ = key
                if (int(row["samples"]) != workers * ((n // workers // size + 7) // 8)
                        or not 0 <= int(row["spread_ns"]) < int(row["ns"])
                        or not 0 < int(row["empty_bytes"]) <= int(row["filled_bytes"])):
                    raise ValueError(row)
            data[key] = row

    trials = {"guard": 24, "repeat": 24, "control": 48}.get(name, 12)
    for case in cases(name):
        kind, job, workers, size, n = case
        modes = ["v150", "candidate"]
        if (name == "raw" and kind in ("Plain", "Striped") and size == 1
                and job in ("Drain", "Sparse", "Exchange")):
            modes.append("restart")
        for mode in modes:
            rows = [data.pop((*case, mode, i)) for i in range(trials + 1)][1:]
            times = [int(row["ns"]) for row in rows]
            if mode == "v150":
                baseline = times
            stats = []
            for field in ("spread_ns", "samples", "p95_ns", "empty_bytes", "filled_bytes"):
                stats.append(median(int(row[field]) for row in rows) if field in rows[0] else "")
            writer.writerow([name, *case, mode, trials, f"{median(times)/1e6:.4f}",
                             f"{median(baseline)/median(times):.3f}",
                             sum(a < b for a, b in zip(times, baseline)),
                             f"{100*median(a/b-1 for a,b in zip(times,baseline)):.2f}", *stats])
    if data:
        raise ValueError(f"Unexpected row {next(iter(data))}")


parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("folder", nargs="?", type=Path, default=Path(__file__).resolve().parent)
parser.add_argument("--check", action="store_true")
args = parser.parse_args()
stream = io.StringIO()
writer = csv.writer(stream, lineterminator="\n")
writer.writerow("run kind job workers size n mode trials ms speedup wins paired_pct spread_ns samples p95_ns empty_bytes filled_bytes".split())
for source in ("raw", "guard", "repeat", "control", "payloads"):
    summarize(args.folder, source, writer)
output = args.folder / "summary.csv"
if args.check:
    if output.read_text() != stream.getvalue():
        raise SystemExit("Regenerate summary.csv with report.py")
else:
    output.write_text(stream.getvalue())
