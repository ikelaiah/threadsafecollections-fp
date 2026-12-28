"""Validate trials and summarize the two readers separately before pairing."""
import csv
from itertools import product
from pathlib import Path
from statistics import median
import sys

WIDTHS = (1, 8, 16, 32, 64, 128, 256)
FINE = (1, 2, 4, 8)
CASES = list(product(("integer", "string"), ("default", "adaptive"), (0, 1)))
HEADER = "trial,key,mode,reserved,width,reader,elapsed_ns,started,completed,p50_ns,p95_ns,p99_ns,max_ns,gap_ns"


def load(path, fine=False):
    cases = [case for case in CASES if not fine or case[2] == 0]
    remaining = set(product(cases, FINE if fine else WIDTHS, range(15), (0, 1)))
    pairs = {}
    with path.open(newline="") as data:
        rows = csv.reader(data)
        if next(rows, None) != HEADER.split(","):
            raise ValueError("Unexpected header")
        for row in rows:
            trial, key, mode, *fields = row
            reserve, width, reader, ns, started, completed, p50, p95, p99, longest, gap = map(int, fields)
            case = (key, mode, reserve)
            index = (case, width, int(trial), reader)
            if index not in remaining:
                raise ValueError(f"Duplicate or unexpected case {index}")
            remaining.remove(index)
            if not (ns > 0 and 0 < gap <= ns and 0 <= completed <= started <= completed + 1
                    and 0 <= p50 <= p95 <= p99 <= longest and bool(started) == bool(longest)):
                raise ValueError(f"Invalid reader measurements {index}")
            pairs.setdefault(index[:-1], []).append((ns, started, completed, p50, p95, p99, longest, gap))
    if remaining:
        raise ValueError(f"Missing {len(remaining)} measurements")
    values = {}
    for (case, width, trial), readers in pairs.items():
        ns, starts, counts, p50, p95, p99, longest, gaps = zip(*readers)
        if ns[0] != ns[1]:
            raise ValueError("Reader windows differ")
        if not trial:
            continue
        if min(starts) == 0:
            raise ValueError(f"No reader samples for {case}, width {width}, trial {trial}")
        values.setdefault((case, width), {})[trial] = {
            "writer_ms": ns[0] / 1e6,
            "reads_per_sec": sum(counts) * 1e9 / ns[0],
            "p50_us": max(p50) / 1000,
            "p95_us": max(p95) / 1000,
            "p99_us": max(p99) / 1000,
            "max_call_ms": max(longest) / 1e6,
            "gap_ms": max(gaps) / 1e6,
            "min_reads": min(counts),
        }
    return values


def summarize(values, case, width):
    trials = values[case, width]
    result = {field: median(row[field] for row in trials.values()) for field in trials[1]}
    result["worst_gap_ms"] = max(row["gap_ms"] for row in trials.values())
    result["least_reads"] = min(row["min_reads"] for row in trials.values())
    result["wins"] = sum(row["writer_ms"] < values[case, 1][trial]["writer_ms"]
                         for trial, row in trials.items())
    return result


def render(rc, branch, fine=False):
    lines = []
    for name, values in (("Release candidate", rc), ("Resize experiment", branch)):
        lines.append(f"## {name}\n")
        for case in CASES:
            key, mode, reserved = case
            if fine and reserved:
                continue
            capacity = "pre-sized" if reserved else "default capacity"
            lines.extend([f"### {key.title()} keys, {mode} locking, {capacity}", "",
                          "| Batch | Writer ms | Wins | Reads/s | p50 µs | p95 µs | p99 µs | Gap ms | Worst gap ms | Fewest reads |",
                          "|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|"])
            for width in (FINE if fine else WIDTHS):
                x = summarize(values, case, width)
                wins = f"{x['wins']}/{len(values[case, width])}" if width > 1 else "—"
                lines.append(f"| {width} | {x['writer_ms']:.2f} | {wins} | {x['reads_per_sec']:,.0f} | "
                             f"{x['p50_us']:.2f} | {x['p95_us']:.2f} | {x['p99_us']:.2f} | "
                             f"{x['gap_ms']:.2f} | {x['worst_gap_ms']:.2f} | {x['least_reads']:,} |")
            lines.append("")
    return "\n".join(lines)


if __name__ == "__main__":
    root = Path(sys.argv[1]) if len(sys.argv) > 1 else Path(__file__).resolve().parent
    fine = sys.argv[2:] == ["fine"]
    print(render(load(root / "rc.csv", fine), load(root / "branch.csv", fine), fine), end="")
