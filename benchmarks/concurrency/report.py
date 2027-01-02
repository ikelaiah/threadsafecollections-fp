"""Validate the complete trial grid and summarize medians without timing gates."""
import csv
from itertools import product
from pathlib import Path
from statistics import median

ROOT = Path(__file__).resolve().parent

def summarize(filename):
    queue = filename != "map.csv"
    scenarios = [(8,0,"fifo"), (64,0,"fifo")] if queue else list(
        product([0], (95,50,5), ("uniform","hot")))
    modes = ("baseline","candidate") if queue else ("default","adaptive","striped")
    ops = ("push","pop") if queue else ("map",)
    groups = {key: {} for key in product(("integer","string"), (1,2,4,8,16),
                                         scenarios, modes, ops)}
    times = {}
    with (ROOT / filename).open() as source:
        for row in csv.DictReader(source):
            trial, workers, batch, reads, ns, samples, p50, p95, p99 = (
                int(row[k]) for k in ("trial","workers","batch","reads","elapsed_ns",
                                      "samples","p50_ns","p95_ns","p99_ns"))
            key = (row["type"], workers, (batch, reads, row["keys"]), row["mode"], row["op"])
            group = groups[key]
            if trial in group or samples != (262144//batch if queue else workers*1024):
                raise ValueError(row)
            if not 0 < p50 <= p95 <= p99 <= ns:
                raise ValueError(row)
            if times.setdefault((trial, key[:-1]), ns) != ns:
                raise ValueError("push and pop belong to the same trial")
            group[trial] = (ns, p50, p95, p99)
    for (kind, workers, (batch, reads, keys), mode, op), trials in groups.items():
        if set(trials) != set(range(7)):
            raise ValueError("missing trial")
        ns, *latency = map(median, zip(*(trials[i] for i in range(1,7))))
        count = 262144 if queue else workers*32768
        print(filename, kind, workers, batch, reads, keys, mode, op,
              f"{ns/1e6:.3f}", f"{count*1000/ns:.2f}", *latency, sep=",")

if __name__ == "__main__":
    print("study,type,workers,batch,reads,keys,mode,op,ms,millions_per_sec,p50_ns,p95_ns,p99_ns")
    for study in ("map.csv","queue.csv","repeat.csv"):
        summarize(study)
