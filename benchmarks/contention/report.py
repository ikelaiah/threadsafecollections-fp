"""Validate paired timing and trace summaries. Print Markdown for one run."""
import argparse
import csv
from itertools import product
from pathlib import Path
from statistics import median

KEYS = ("integer", "string")
MODES = ("default", "adaptive")
WIDTHS = (1, 16, 64, 256)
CASES = list(product(KEYS, MODES, (1, 4), (0, 1)))


def read(path, tracing):
    widths = (1,) if tracing else WIDTHS
    trials = range(8 if tracing else 13)
    pending = set(product(CASES, widths, trials))
    rows = {}
    with path.open(newline="") as stream:
        for row in csv.DictReader(stream):
            case = (row["key"], row["mode"], int(row["workers"]), int(row["reserved"]))
            width = 1 if tracing else int(row["width"])
            trial = int(row["trial"])
            index = case, width, trial
            elapsed = int(row["elapsed_ns"])
            if index not in pending or int(row["operations"]) != 100000 or elapsed <= 0:
                raise ValueError(f"Invalid or duplicate {index}")
            pending.remove(index)
            if tracing:
                grows = int(row["growth_count"])
                wait = int(row["wait_ns"])
                normal = int(row["ordinary_hold_ns"])
                growth = int(row["growth_hold_ns"])
                overlap = int(row["overlap_growth_ns"])
                other = int(row["overlap_ordinary_ns"])
                if (grows != (0 if case[3] else 14) or wait <= 0 or normal <= 0
                        or growth < 0 or bool(growth) != bool(grows)
                        or min(overlap, other) < 0 or overlap + other > wait
                        or (case[3] and overlap) or (case[2] == 1 and overlap + other)
                        or normal + growth > elapsed):
                    raise ValueError(f"Invalid intervals {index}")
                result = (wait / 100000, float(row["wait_p99_ns"]) / 1000,
                          normal / (100000 - grows), growth / 1e6,
                          overlap * 100 / wait, other * 100 / wait)
            else:
                result = elapsed / 1e6
            if trial:
                rows.setdefault((case, width), {})[trial] = result
    if pending:
        raise ValueError(f"Missing {len(pending)} rows")
    return rows


def report(batches, locks):
    timings = read(batches, False)
    traces = read(locks, True)
    print("| Key | Mode | Workers | Reserved | Add | 16 | 64 | 256 | 256 wins |")
    print("|---|---|---:|---|---:|---:|---:|---:|---:|")
    for case in CASES:
        one, large = timings[case, 1], timings[case, 256]
        wins = sum(large[t] < one[t] for t in one)
        cells = [f"{median(timings[case, w].values()):.2f}" for w in WIDTHS]
        print("| " + " | ".join([*map(str, case), *cells, f"{wins}/12"]) + " |")
    print("\n| Key | Mode | Workers | Reserved | Acquire ns | p99 µs | Ordinary ns | Growth ms | Growth overlap % | Ordinary overlap % |")
    print("|---|---|---:|---|---:|---:|---:|---:|---:|---:|")
    for case in CASES:
        stats = zip(*traces[case, 1].values())
        print("| " + " | ".join(map(str, case)) + " | " +
              " | ".join(f"{median(col):.2f}" for col in stats) + " |")


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("batches", type=Path)
    parser.add_argument("locks", type=Path)
    args = parser.parse_args()
    report(args.batches, args.locks)
