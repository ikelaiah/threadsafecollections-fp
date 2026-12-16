#!/usr/bin/env python3
"""Build, measure and compare the four-family benchmark using only the standard library."""

from __future__ import annotations

import argparse
import csv
import hashlib
import json
import os
import platform
import statistics
import subprocess
import tempfile
from collections import defaultdict
from datetime import datetime, timezone
from pathlib import Path

from test_benchmark import check_csv

ROOT = Path(__file__).resolve().parents[1]
SOURCE = "examples/Benchmark/Benchmark.lpr"
FLAGS = ["-B", "-MObjFPC", "-Sh", "-O3", "-XX", "-Fusrc"]
SIZES = (1000, 10000, 100000)
REPEATS = 3


def output(*args: str) -> str:
    return subprocess.check_output(args, cwd=ROOT, text=True).strip()


def cpu_model() -> str:
    if os.name == "nt":
        import winreg
        with winreg.OpenKey(winreg.HKEY_LOCAL_MACHINE, r"HARDWARE\DESCRIPTION\System\CentralProcessor\0") as key:
            return winreg.QueryValueEx(key, "ProcessorNameString")[0].strip()
    for line in Path("/proc/cpuinfo").read_text().splitlines():
        if line.startswith("model name"):
            return line.partition(":")[2].strip()
    return platform.processor()


def metadata() -> dict:
    changes = output("git", "status", "--porcelain", "--", "src", SOURCE, "tools/benchmark.py", "tools/test_benchmark.py")
    return {
        "started_utc": datetime.now(timezone.utc).isoformat(timespec="seconds"),
        "commit": output("git", "rev-parse", "HEAD"),
        "modified_inputs": changes.splitlines(),
        "source": SOURCE,
        "source_sha256": hashlib.sha256((ROOT / SOURCE).read_text().encode()).hexdigest(),
        "os": platform.platform(),
        "cpu": cpu_model(),
        "logical_cpus": os.cpu_count(),
        "compiler": output("fpc", "-iV"),
        "target": output("fpc", "-iTP") + "-" + output("fpc", "-iTO"),
        "flags": FLAGS,
        "sizes": SIZES,
        "launches_per_size": REPEATS,
        "samples_per_launch": 5,
        "seed": 42,
        "workers": 4,
        "affinity": "unrestricted",
    }


def measure(destination: Path) -> None:
    if destination.exists():
        raise SystemExit(f"Choose a new output directory, {destination} already exists")
    info = metadata()
    rows = []
    with tempfile.TemporaryDirectory() as temp:
        work = Path(temp)
        exe = work / ("Benchmark.exe" if os.name == "nt" else "Benchmark")
        subprocess.run(["fpc", *FLAGS, f"-FU{work}", f"-FE{work}", SOURCE], cwd=ROOT, check=True)
        for launch in range(1, REPEATS + 1):
            for size in SIZES:
                print(f"Launch {launch}/{REPEATS}, size {size}", flush=True)
                run = work / f"{launch}-{size}"
                run.mkdir()
                subprocess.run([str(exe), f"--size={size}"], cwd=run, timeout=600,
                               stdout=subprocess.DEVNULL, check=True)
                path, = run.glob("benchmark_*.csv")
                check_csv(path, size)
                with path.open(newline="") as stream:
                    rows.extend({"launch": launch, **row} for row in csv.DictReader(stream))
    destination.mkdir(parents=True)
    (destination / "environment.json").write_text(json.dumps(info, indent=2) + "\n", encoding="utf-8")
    with (destination / "samples.csv").open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=rows[0], lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)


def aggregate(folder: Path) -> dict:
    """Use the median of three independently launched trimmed means."""
    groups = defaultdict(dict)
    with (folder / "samples.csv").open(newline="") as stream:
        for row in csv.DictReader(stream):
            key = row["collection"], row["scenario"], int(row["items"])
            launch = int(row["launch"])
            if launch in groups[key]:
                raise ValueError(f"Duplicate launch for {key}")
            groups[key][launch] = int(row["avg_us"])
    if not groups or any(set(values) != set(range(1, REPEATS + 1)) for values in groups.values()):
        raise ValueError(f"Missing measurements in {folder}")
    return {key: statistics.median(values.values()) for key, values in groups.items()}


def compare(baseline: Path, current: Path) -> None:
    previous = aggregate(baseline)
    measured = aggregate(current)
    if previous.keys() != measured.keys():
        raise ValueError("Scenario names or sizes differ between runs")
    before, after = (json.loads((folder / "environment.json").read_text()) for folder in (baseline, current))
    for field in ("cpu", "os", "logical_cpus", "compiler", "target", "flags", "source_sha256",
                  "workers", "seed", "affinity", "samples_per_launch"):
        if before[field] != after[field]:
            print(f"Warning: {field} differs, timings may not be comparable")
    print("Collection    Scenario                       Items    Base us     New us   Time change")
    for (family, name, size), value in measured.items():
        old = previous[family, name, size]
        delta = f"{value / old - 1:+.1%}" if old else "n/a"
        print(f"{family:<13} {name:<28} {size:>8} {old:>10} {value:>10} {delta:>12}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="New folder for samples.csv and environment.json")
    parser.add_argument("--compare", type=Path, help="Existing baseline folder")
    args = parser.parse_args()
    measure(args.output)
    if args.compare:
        compare(args.compare, args.output)
