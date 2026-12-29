"""Validate each independent run and summarize elapsed times and FPC heap usage."""
import argparse
import csv
import io
from itertools import product
from pathlib import Path
from statistics import median

KEYS = ['integer', 'string']
JOBS = ['Hit', 'Mixed', 'InsertNew', 'Increment', 'HotKey', 'ExactCount']
WORKERS = [1, 4, 8]
RUNS = {
    'baseline': (['default', 'adaptive'], range(9)),
    'raw': (['default', 'adaptive', 'current', '4', '8', '16', '32', '64'], range(9)),
    'repeat': (['default', 'current', '16'], range(9, 28)),
}


def load(path, variants, trials):
    cases = list(product(JOBS, WORKERS)) + [('Heap', 0)]
    missing = set(product(trials, KEYS, variants, cases))
    results = {}
    with path.open(newline='') as f:
        rows = csv.reader(f)
        if next(rows) != 'trial key variant job workers elapsed_ns spread_ns empty_bytes full_bytes'.split():
            raise ValueError(f'Unexpected header in {path}')
        for trial, key, variant, job, workers, elapsed, spread, empty, full in rows:
            case = int(trial), key, variant, (job, int(workers))
            if case not in missing:
                raise ValueError(f'Duplicate or unexpected row in {path}: {case}')
            missing.remove(case)
            if job == 'Heap':
                valid = not elapsed and not spread and 0 < int(empty) < int(full)
                values = int(empty), int(full)
            else:
                valid = (not empty and not full and 0 <= int(spread) < int(elapsed)
                         and (int(workers) > 1 or int(spread) == 0))
                values = int(elapsed), int(spread)
            if not valid:
                raise ValueError(f'Invalid measurement in {path}: {case}')
            results[case] = values
    if missing:
        raise ValueError(f'Missing {len(missing)} rows in {path}')
    return results


def report(directory):
    output = io.StringIO()
    writer = csv.writer(output, lineterminator='\n')
    writer.writerow('run key variant job workers trials ms Mops_s paired_pct_vs_132 wins_vs_132 spread_ms empty_bytes full_bytes'.split())
    for run, (variants, trials) in RUNS.items():
        data = load(directory / (run+'.csv'), variants, trials)
        measured = trials[1:]  # Independent warm-up for each run.
        for key, variant in product(KEYS, variants):
            heap = [data[i, key, variant, ('Heap', 0)] for i in measured]
            writer.writerow([run, key, variant, 'Heap', 0, len(measured), '', '', '', '', '',
                             *[int(median(column)) for column in zip(*heap)]])
            for case in product(JOBS, WORKERS):
                times, gaps = zip(*(data[i, key, variant, case] for i in measured))
                changes = [100*(t/data[i, key, 'default', case][0]-1)
                           for i, t in zip(measured, times)]
                ms = median(times)/1e6
                writer.writerow([run, key, variant, *case, len(measured), f'{ms:.4f}',
                                 f'{40/ms:.3f}', f'{median(changes):.2f}',
                                 sum(c < 0 for c in changes), f'{median(gaps)/1e6:.4f}', '', ''])
    return output.getvalue()


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('directory', type=Path, nargs='?', default=Path(__file__).resolve().parent)
    parser.add_argument('--check', action='store_true')
    args = parser.parse_args()
    result = report(args.directory)
    path = args.directory/'summary.csv'
    if args.check:
        if path.read_text() != result:
            raise SystemExit(f'Stale report in {path}')
    else:
        path.write_text(result)
