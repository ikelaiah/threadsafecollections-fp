#!/usr/bin/env python3
"""Check benchmark accounting without assuming a particular machine speed."""

from __future__ import annotations

import argparse
import csv
import subprocess
import tempfile
from pathlib import Path


SCENARIOS = {
    "List": (
        "Add", "Contains (1%)", "Read sequential", "Read random", "Sort",
        "Iterate", "Delete (all)", "MT Add",
    ),
    "Dictionary": (
        "Add (~10 char keys)", "AddRange (collection)", "AddOrSetValue (new)",
        "TryGetValue", "Read sequential", "Read random", "Add (8 char keys)",
        "Read (8 char keys)", "Add (200 char keys)", "Read (200 char keys)",
        "Iterate", "Remove", "MT Add", "MT Add+TryGet",
    ),
    "HashSet": (
        "Add (int)", "AddRange (array)", "Intersect (50%)", "Contains (int)",
        "Contains random", "Iterate", "Remove", "Add (8 char)", "Contains (8 char)",
        "Add (200 char)", "Contains (200 char)", "MT Add", "MT Add+Contains",
    ),
    "Deque": (
        "PushBack", "PushFront", "PopFront", "PopBack", "Iterate",
        "MT PushBack", "MT Producer/Consumer",
    ),
}


def check_csv(path: Path, size: int) -> None:
    remaining = {(family, name) for family, names in SCENARIOS.items() for name in names}
    exceptions = {
        ("List", "Contains (1%)"): max(1, size // 100),
        ("Deque", "MT Producer/Consumer"): 2 * size,
    }
    with path.open(encoding="utf-8-sig", newline="") as stream:
        rows = csv.DictReader(stream)
        required = {"collection", "scenario", "items", "operations", "avg_us", "best_us", "ops_per_sec"}
        missing = required.difference(rows.fieldnames or ())
        if missing:
            raise AssertionError(f"Missing CSV columns: {sorted(missing)}")
        for row in rows:
            key = row["collection"], row["scenario"]
            if key not in remaining:
                raise AssertionError(f"Unexpected or duplicate scenario: {key}")
            remaining.remove(key)
            operations = exceptions.get(key, size)
            if int(row["items"]) != size or int(row["operations"]) != operations:
                raise AssertionError(f"Expected {size} items and {operations} operations: {row}")
            average, best, rate = (int(row[field]) for field in ("avg_us", "best_us", "ops_per_sec"))
            samples = sorted(int(row[f"sample_{index}_us"]) for index in range(1, 6))
            if best != samples[0] or average != sum(samples[1:-1]) // 3:
                raise AssertionError(f"Best or trimmed mean disagrees with samples: {row}")
            if not 0 <= best <= average or rate < 0:
                raise AssertionError(f"Invalid timing or throughput: {row}")
            # Allow either direction of rounding at exactly half an operation.
            if average == 0:
                if rate != 0:
                    raise AssertionError(f"Expected zero rate below timer resolution: {row}")
            elif 2 * abs(rate * average - operations * 1_000_000) > average:
                raise AssertionError(f"Throughput disagrees with operation count: {row}")
    if remaining:
        raise AssertionError(f"Missing benchmark scenarios: {sorted(remaining)}")


def check_run(exe: Path, size: int, *, valid: bool) -> None:
    # Each run gets a fresh directory because CSV names have second resolution.
    with tempfile.TemporaryDirectory() as directory:
        result = subprocess.run(
            [str(exe), f"--size={size}"], cwd=directory, timeout=60,
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, errors="replace",
        )
        files = list(Path(directory).glob("benchmark_*.csv"))
        if not valid:
            if result.returncode != 2 or files:
                raise AssertionError(f"Expected argument rejection for size {size}: {result.stdout}")
        elif result.returncode or len(files) != 1:
            raise AssertionError(f"Benchmark failed for size {size}: {result.stdout}")
        else:
            check_csv(files[0], size)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--exe", type=Path, required=True, help="Compiled Benchmark executable")
    exe = parser.parse_args().exe.resolve(strict=True)
    for size in (7, 1, 1000):  # Uneven split, fewer items than workers, then high rates.
        check_run(exe, size, valid=True)
    for size in (0, -1, 1_000_001):
        check_run(exe, size, valid=False)
    print("Benchmark checks passed for uneven, single-item and invalid sizes.")


if __name__ == "__main__":
    main()
