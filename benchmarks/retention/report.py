"""Validate the matrix, report medians, and regenerate the benchmark tables."""
import argparse
import csv
import io
from pathlib import Path
from statistics import median

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("folder", nargs="?", type=Path, default=Path(__file__).resolve().parent)
parser.add_argument("--check", action="store_true")
args = parser.parse_args()

rows = {}
with (args.folder / "raw.csv").open(newline="") as stream:
    for row in csv.DictReader(stream):
        key = (row["keys"], row["kind"], int(row["live"]), row["mode"], int(row["trial"]))
        data = [int(row[field]) for field in ("full", "before", "after", "fill_ns",
                                              "reclaim_ns", "again_ns", "refill_ns")]
        if key in rows or min(data) < 0 or not 0 < data[2] <= data[1] <= data[0]:
            raise ValueError(row)
        if row["mode"] == "reuse" and data[1] != data[2]:
            raise ValueError(row)
        rows[key] = data

out = io.StringIO()
writer = csv.writer(out, lineterminator="\n")
writer.writerow("keys kind live mode full before after saved_pct fill_ms reclaim_ms again_ms refill_ms".split())
for keys in ("integer", "string"):
    for kind in ("Dictionary", "StripedMap", "HashSet", "StripedSet", "Deque"):
        for live in (0, 1024, 16384, 65536):
            for mode in ("v160", "reuse", "compact"):
                trials = [rows.pop((keys, kind, live, mode, i)) for i in range(13)][1:]
                full, before, after, *ns = map(median, zip(*trials))
                writer.writerow([keys, kind, live, mode, full, before, after,
                                 f"{100*(1-after/before):.2f}", *(f"{v/1e6:.6f}" for v in ns)])
if rows:
    raise ValueError("Unexpected rows")

summary = args.folder / "summary.csv"
if args.check:
    if out.getvalue() != summary.read_text():
        raise SystemExit("Regenerate summary.csv with report.py")
else:
    summary.write_text(out.getvalue())
