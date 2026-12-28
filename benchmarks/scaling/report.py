"""Validate the complete scaling matrix and regenerate summary.csv."""
import argparse
import csv
import io
from itertools import product
from pathlib import Path
from statistics import median

KEYS = ('integer', 'string')
WORKERS = ('1', '4', '8')
SETS = ('set10', 'set11', 'set12', 'striped', 'rw')
MAPS = ('map10', 'map12', 'adaptive')
WORK = ('Lookup', 'Read90', 'Read50', 'RemoveAll', 'HotStripe', 'SizeRead')


def rows(path, fields):
    with path.open(newline='') as f:
        reader = csv.reader(f)
        if next(reader) != fields.split():
            raise ValueError(f'Unexpected header in {path}')
        yield from reader


def summarize(directory):
    configs = list(product(KEYS, SETS + MAPS, WORKERS))
    missing = set(configs)
    for key, variant, workers, *values in rows(
            directory / 'memory.csv', 'key variant workers blocks allocated_bytes peak_rss_kib'):
        missing.remove((key, variant, workers))
        if len(values) != 3 or min(map(int, values)) <= 0:
            raise ValueError(values)
    if missing:
        raise ValueError(missing)

    cases = [(*c, work) for c in configs for work in WORK]
    missing = {(case, mode, i) for case in cases
               for mode, count in [('timing', 9), ('latency', 3)] for i in range(count)}
    timing, latency = {}, {}
    for key, mode, trial, variant, work, workers, ns, spread, *samples in rows(
            directory / 'raw.csv',
            'key mode trial variant work workers ns spread_ns p50_ns p95_ns p99_ns'):
        case = key, variant, workers, work
        trial = int(trial)
        missing.remove((case, mode, trial))
        if not 0 <= int(spread) < int(ns) or (workers == '1' and int(spread)):
            raise ValueError(case)
        if mode == 'timing':
            if samples != ['', '', '']:
                raise ValueError(case)
            timing[case, trial] = int(ns)
        else:
            p50, p95, p99 = map(int, samples)
            if not 0 < p50 <= p95 <= p99 <= int(ns):
                raise ValueError(case)
            latency[case, trial] = p50, p95, p99
    if missing:
        raise ValueError(missing)

    output = io.StringIO()
    writer = csv.writer(output, lineterminator='\n')
    writer.writerow('key variant workers work ms Mops_s vs_10_pct vs_default_pct wins_vs_10 p50_ns p95_ns p99_ns'.split())
    for case in cases:
        key, variant, workers, work = case
        base, default = ('map10', 'map12') if variant in MAPS else ('set10', 'set12')
        ms = median(timing[case, i] for i in range(1, 9)) / 1e6

        def changes(ref):
            other = key, ref, workers, work
            return [(timing[case, i] / timing[other, i] - 1) * 100 for i in range(1, 9)]

        delta = changes(base)
        percentiles = [median(latency[case, i][p] for i in range(3)) for p in range(3)]
        writer.writerow([*case, f'{ms:.4f}', f'{40/ms:.3f}', f'{median(delta):.2f}',
                         f'{median(changes(default)):.2f}', sum(d < 0 for d in delta), *percentiles])
    return output.getvalue()


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('directory', type=Path, nargs='?', default=Path(__file__).resolve().parent)
    parser.add_argument('--check', action='store_true')
    args = parser.parse_args()
    result = summarize(args.directory)
    path = args.directory / 'summary.csv'
    if args.check:
        if path.read_text() != result:
            raise SystemExit(f'Stale summary in {path}')
    else:
        path.write_text(result)
