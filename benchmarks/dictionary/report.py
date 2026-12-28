"""Validate the Linux dictionary matrix and print its Markdown tables."""
import csv
import sys
from pathlib import Path
from statistics import median

MAPS = ("DefaultMap", "Adaptive", "Locked", "SortedFGL")
KEYS = ("integer", "string")
WORKERS = (1, 2, 4, 8, 16)
TRIALS = range(6)
JOBS = ("Hit", "Mixed", "InsertNew", "Presized")
HEADER = "trial,key,map,job,workers,operations,elapsed_ns,empty_bytes,full_bytes"


def cases():
    for key in KEYS:
        for name in MAPS:
            yield key, name, "Heap", 0
            for job in JOBS:
                if job == "Presized" and name in MAPS[2:]:
                    continue
                for workers in WORKERS:
                    if name == "SortedFGL" and job == "InsertNew" and workers > 1:
                        continue
                    yield key, name, job, workers


def load(path):
    pending = {(trial, *case) for trial in TRIALS for case in cases()}
    samples = {}
    with path.open(newline="", encoding="utf-8") as stream:
        rows = csv.reader(stream)
        if next(rows, []) != HEADER.split(","):
            raise ValueError("Unexpected header")
        for trial, key, name, job, workers, ops, ns, empty, full in rows:
            case = key, name, job, int(workers)
            index = (int(trial), *case)
            if index not in pending or int(ops) != 100000:
                raise ValueError(f"Duplicate or invalid sample {index}")
            pending.remove(index)
            if job == "Heap":
                if ns or not 0 < int(empty) < int(full):
                    raise ValueError(f"Invalid heap sample {index}")
                value = (int(empty), int(full))
            else:
                if empty or full or int(ns) <= 0:
                    raise ValueError(f"Invalid timing {index}")
                value = int(ns)
            if int(trial) > 0:
                samples.setdefault(case, []).append(value)
    if pending:
        raise ValueError(f"Missing {len(pending)} samples")
    return samples


def render(samples):
    lines = []
    for job, title in zip(JOBS, ("Successful lookups", "Reads, updates and deletes",
                                "Fresh inserts", "Pre-sized inserts")):
        lines.extend([f"### {title}", "", "| Key | Map | 1 | 2 | 4 | 8 | 16 |",
                      "|---|---|---:|---:|---:|---:|---:|"])
        for key in KEYS:
            for name in MAPS:
                if (key, name, job, 1) not in samples:
                    continue
                cells = []
                for workers in WORKERS:
                    values = samples.get((key, name, job, workers))
                    cells.append(f"{median(values)/1e6:.2f}" if values else "—")
                lines.append(f"| {key} | {name} | " + " | ".join(cells) + " |")
        lines.append("")
    lines.extend(["### Live FPC heap in bytes", "",
                  "| Key | Map | Empty | 100,000 entries |", "|---|---|---:|---:|"])
    for key in KEYS:
        for name in MAPS:
            empty, full = map(median, zip(*samples[key, name, "Heap", 0]))
            lines.append(f"| {key} | {name} | {empty:,} | {full:,} |")
    return "\n".join(lines)


def comparison(first, repeat):
    lines = ["| Key | Workload | Default | Adaptive | Locked TDictionary | Sorted TFPGMap |",
             "|---|---|---:|---:|---:|---:|"]
    for key in KEYS:
        for job in JOBS:
            cells = []
            for name in MAPS:
                case = key, name, job, 4
                if case not in first:
                    cells.append("—")
                else:
                    cells.append(" / ".join(f"{median(run[case])/1e6:.2f}"
                                            for run in (first, repeat)))
            lines.append(f"| {key} | {job} | " + " | ".join(cells) + " |")
    return "\n".join(lines)


if __name__ == "__main__":
    root = Path(__file__).resolve().parent
    if sys.argv[1:] == ["--check"]:
        first = load(root / "raw.csv")
        repeat = load(root / "repeat.csv")
        if comparison(first, repeat) not in (root / "README.md").read_text(encoding="utf-8"):
            raise SystemExit("Repeat comparison differs from recorded samples")
        tables = render(first)
        if tables not in (root / "README.md").read_text(encoding="utf-8"):
            raise SystemExit("Rebuild the dictionary tables with report.py raw.csv")
        print("Dictionary matrix and tables verified.")
    else:
        print(render(load(Path(sys.argv[1]))))
