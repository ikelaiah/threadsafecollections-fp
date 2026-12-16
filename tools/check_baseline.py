#!/usr/bin/env python3
"""Validate the published workload and rebuild the guide's tables from raw samples."""
import csv
import json
import sys
from collections import defaultdict

from benchmark import ROOT, REPEATS, SIZES, aggregate
from test_benchmark import SCENARIOS, check_rows

BASELINE = ROOT / "benchmarks/v0.9.0"
GUIDE = ROOT / "docs/guides/performance.md"


def validate_samples(folder):
    info = json.loads((folder / "environment.json").read_text())
    if (info["modified_inputs"] or info["launches_per_size"] != REPEATS or
            tuple(info["sizes"]) != SIZES or info["samples_per_launch"] != 5):
        raise ValueError("Expected a clean build and the published sampling schedule")
    runs = defaultdict(list)
    with (folder / "samples.csv").open(newline="") as stream:
        for row in csv.DictReader(stream):
            runs[int(row["launch"]), int(row["items"])].append(row)
    for launch in range(1, REPEATS + 1):
        for size in SIZES:
            check_rows(runs.pop((launch, size)), size)
    if runs:
        raise ValueError("Unexpected benchmark launches or sizes")

    return aggregate(folder)


def tables() -> str:
    times = validate_samples(BASELINE)
    lines = []
    for family, scenarios in SCENARIOS.items():
        lines.extend([f"### {family}", "", "| Scenario | 1,000 | 10,000 | 100,000 |",
                      "|---|---:|---:|---:|"])
        for scenario in scenarios:
            values = " | ".join(f"{times[family, scenario, n]:,}" for n in SIZES)
            lines.append(f"| {scenario} | {values} |")
        lines.append("")
    return "\n".join(lines)


if __name__ == "__main__":
    for release in ("v1.0.0-rc.1", "v1.0.0"):
        for run in ("first", "repeat", "confirm"):
            validate_samples(ROOT / "benchmarks" / release / run)
    rendered = tables()
    if sys.argv[1:] == ["--print"]:
        print(rendered)
    elif rendered not in GUIDE.read_text(encoding="utf-8"):
        raise SystemExit("Performance tables differ from recorded samples. See check_baseline.py --print.")
    else:
        print("Verified all benchmark samples, operation counts, rates and published tables.")
