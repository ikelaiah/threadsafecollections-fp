"""Check complete trials and summarize medians including the cost of reservation."""
import argparse
import csv
import io
from pathlib import Path
from statistics import median

KINDS = ("Dictionary", "StripedMap", "HashSet", "StripedSet", "Deque")
GROUPS = [(keys, kind, size, bulk)
          for keys in ("integer", "string") for kind in KINDS
          for size, bulk in ((65536, 0), (65536, 1), (49152, 1))]
MODES = ("v170", "default", "reserve")


def load(path, modes, count):
    samples = {}
    with path.open(newline="") as stream:
        for row in csv.DictReader(stream):
            key = (row["keys"], row["kind"], int(row["size"]), int(row["bulk"]),
                   row["mode"], int(row["trial"]))
            planned, full, plan, fill, read, refill = (int(row[k]) for k in
                ("planned_bytes", "full_bytes", "plan_ns", "fill_ns", "read_ns", "refill_ns"))
            if key in samples or not 0 < planned <= full or plan < 0 or min(fill, read, refill) <= 0:
                raise ValueError(row)
            samples[key] = (planned, full, plan, fill, plan + fill, read, refill)
    groups = {}
    for group in GROUPS:
        for mode in modes:
            key = (*group, mode)
            groups[key] = [samples.pop((*key, i)) for i in range(count+1)][1:]
        if "reserve" in modes:
            for old, new in zip(groups[(*group, "default")], groups[(*group, "reserve")]):
                if new[0] <= old[0]:
                    raise ValueError(f"Unexpected reservation footprint in {group}")
    if samples:
        raise ValueError("Unexpected trials")
    return groups


def write(path, header, rows, check):
    out = io.StringIO()
    writer = csv.writer(out, lineterminator="\n")
    writer.writerow(header.split())
    writer.writerows(rows)
    if check:
        if out.getvalue() != path.read_text():
            raise SystemExit(f"Regenerate {path.name} using report.py")
    else:
        path.write_text(out.getvalue())


def summary(groups):
    for key, trials in groups.items():
        planned, full, *times = map(median, zip(*trials))
        yield [*key, planned, full, *(f"{t/1e6:.6f}" for t in times)]


def controls(groups):
    for group in GROUPS:
        for metric, column in (("total", 4), ("read", 5), ("refill", 6)):
            before, after = ([t[column] for t in groups[(*group, mode)]] for mode in MODES[:2])
            ratio = median(after) / median(before)
            paired = median(b/a for a, b in zip(before, after))
            yield [*group, metric, f"{median(before)/1e6:.6f}", f"{median(after)/1e6:.6f}",
                   f"{100*(ratio-1):.2f}", f"{100*(paired-1):.2f}"]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("folder", nargs="?", type=Path, default=Path(__file__).resolve().parent)
    parser.add_argument("--check", action="store_true")
    parser.add_argument("--all", action="store_true", help="also require repeat.csv and control.csv")
    args = parser.parse_args()
    header = "keys kind size bulk mode planned_bytes full_bytes plan_ms fill_ms total_ms read_ms refill_ms"
    data = load(args.folder / "raw.csv", MODES, 18)
    write(args.folder / "summary.csv", header, summary(data), args.check)
    if args.all:
        repeat = load(args.folder / "repeat.csv", MODES, 18)
        for a, b in zip(summary(data), summary(repeat)):
            if a[:7] != b[:7]:
                raise ValueError(f"Heap medians disagree for {a[:5]}")
        write(args.folder / "repeat-summary.csv", header, summary(repeat), args.check)
        control = load(args.folder / "control.csv", MODES[:2], 36)
        write(args.folder / "control-summary.csv",
              "keys kind size bulk metric v170_ms default_ms delta_pct paired_pct",
              controls(control), args.check)


if __name__ == "__main__":
    main()
