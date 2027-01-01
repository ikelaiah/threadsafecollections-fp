"""Validate the measurement grid and print median milliseconds per drain."""
import csv
from itertools import product
from pathlib import Path
from statistics import median

times = {}
with Path(__file__).with_name("results.csv").open() as stream:
    for row in csv.DictReader(stream):
        key = row['type'], *(int(row[k]) for k in ('limit', 'back', 'trial', 'native'))
        ns = int(row['ns'])
        if key in times or ns <= 0:
            raise ValueError(row)
        times[key] = ns

print("type limit end token_ms native_ms ratio")
for kind, limit, back in product(("integer", "string"), (1, 8, 32, 128), (0, 1)):
    old, new = (median([times.pop((kind, limit, back, trial, mode))
                        for trial in range(17)][1:]) for mode in (0, 1))
    print(kind, limit, ("front", "back")[back], round(old/1e6, 3),
          round(new/1e6, 3), round(old/new, 2))
if times:
    raise ValueError("Unexpected samples")
