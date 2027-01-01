"""Check the complete measurement grid and compare median times per call."""
import csv
from itertools import product
from pathlib import Path
from statistics import median

times = {}
with Path(__file__).with_name("results.csv").open() as stream:
    for row in csv.DictReader(stream):
        n, k, back, trial, peek, calls, ns = map(int, list(row.values())[1:])
        key = (row["type"], n, k, back, trial, peek)
        if key in times or ns <= 0 or calls != (20000 if n == 64 else 1000):
            raise ValueError(row)
        times[key] = ns / calls

print("type count amount end snapshot_ns peek_ns ratio")
for kind, (n, k), back in product(("integer", "string"),
                                  [(64, 8), (64, 64), (4096, 32), (4096, 4096)], (0, 1)):
    full, peek = (median([times.pop((kind, n, k, back, i, mode))
                          for i in range(13)][1:]) for mode in (0, 1))
    print(kind, n, k, ("front", "back")[back], round(full), round(peek), round(full / peek, 2))
if times:
    raise ValueError("Unexpected samples")
