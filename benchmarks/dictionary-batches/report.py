"""Validate the complete timing grid and summarize paired runs."""
import argparse
import csv
import io
from itertools import product
from pathlib import Path
from statistics import median

HERE = Path(__file__).resolve().parent
JOBS = [(job, size) for job in ("ReadGroup", "Claim", "Cleanup") for size in (8, 32, 256)]
JOBS += [("ReadOne", 1), ("EraseOne", 1)]


def summarize(run, writer):
    controls = run.startswith("controls-")
    pairs = 32 if controls else 16
    jobs = [case for case in JOBS if case[1] == 1] if controls else JOBS
    locking = "adaptive" if run.endswith("adaptive") else "default"
    times = {}
    with (HERE / f"{run}.csv").open(encoding="utf-8") as stream:
        for row in csv.DictReader(stream):
            key = (row["keys"], int(row["striped"]), int(row["workers"]), row["job"],
                   int(row["size"]), int(row["trial"]), row["mode"])
            if (row["locking"] != locking
                    or key in times or int(row["ns"]) <= 0):
                raise ValueError(f"{run}: invalid or duplicate measurement {row}")
            times[key] = int(row["ns"])

    for keys, striped, workers, (job, size) in product(
            ("integer", "string"), (0, 1), (1, 4), jobs):
        case = (keys, striped, workers, job, size)
        # Validate trial zero too, but exclude that warm-up from every estimate.
        old, new = ([times.pop((*case, i, mode)) for i in range(pairs + 1)][1:]
                    for mode in ("v180", "batch"))
        a, b = median(old), median(new)
        ratios = [y / x for x, y in zip(old, new)]
        writer.writerow([run, *case, pairs, f"{a/1e6:.4f}", f"{b/1e6:.4f}", f"{a/b:.3f}",
                         f"{100*(median(ratios)-1):.2f}", sum(r < 1 for r in ratios)])
    if times:
        raise ValueError(f"{run}: unexpected measurements {list(times)[:3]}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args()
    data = io.StringIO()
    writer = csv.writer(data, lineterminator="\n")
    writer.writerow("run keys striped workers job size pairs v180_ms batch_ms speedup paired_pct wins".split())
    for run in ("default", "repeat", "adaptive", "controls-default", "controls-adaptive"):
        summarize(run, writer)
    path = HERE / "summary.csv"
    if args.check:
        if path.read_text(encoding="utf-8") != data.getvalue():
            raise SystemExit("Stale summary. Run report.py and review the changes.")
    else:
        path.write_bytes(data.getvalue().encode())
    print("Verified 5 runs, 296 comparisons and 5,248 timed pairs.")


if __name__ == "__main__":
    main()
