"""Check the paired trial matrix and print median timing comparisons."""
import csv
import sys
from pathlib import Path
from statistics import median

times = {}
with Path(__file__).with_name("raw.csv").open(newline="") as stream:
    for row in csv.DictReader(stream):
        key = (row["collection"], row["scenario"], int(row["workers"]),
               row["mode"], int(row["trial"]))
        if key in times or int(row["ns"]) <= 0:
            raise ValueError(row)
        times[key] = int(row["ns"])

lines = []
lines.append("| Collection | Query | Readers | v1.4 ms | v1.5 ms | Speed ratio | Wins |")
lines.append("|---|---|---:|---:|---:|---:|---:|")
for name in ("Dictionary", "HashSet"):
    for case in ("NonEmpty", "SmallBatch", "HalfFull", "TooFew", "Empty"):
        for workers in (1, 4):
            old, new = ([times.pop((name, case, workers, mode, i)) for i in range(13)][1:]
                        for mode in ("v140", "threshold"))
            wins = sum(b < a for a, b in zip(old, new))
            lines.append(f"| {name} | {case} | {workers} | {median(old)/1e6:.3f} | "
                  f"{median(new)/1e6:.3f} | {median(old)/median(new):.2f}× | {wins}/12 |")
if times:
    raise ValueError("Unexpected benchmark rows")

table = "\n".join(lines)
if sys.argv[1:] == ["--check"]:
    if not Path(__file__).with_name("README.md").read_text(encoding="utf-8").rstrip().endswith(table):
        raise SystemExit("Regenerate the benchmark table with report.py")
elif sys.argv[1:]:
    raise SystemExit("Usage: python3 report.py [--check]")
else:
    print(table)
