"""Run from this folder with Python 3 and Linux FPC 3.2.2."""
import csv
import itertools
import random
import subprocess
import sys
import tempfile
from pathlib import Path

def build(folder, src, kind, mode):
    path = folder / (kind + mode)
    path.mkdir()
    flags = {"adaptive": ["-dTSC_ADAPTIVE_DICTIONARY"], "striped": ["-dStriped"]}.get(mode, [])
    if kind == "string":
        flags.append("-dWords")
    subprocess.run(["fpc", "-B", "-O3", "-XX", "-Fu"+str(src), "-FU"+str(path),
                    "-FE"+str(path), *flags, "Contention.pas"], stdout=sys.stderr, check=True)
    return path / "Contention"

def measure(binary, workers, batch, reads, keys):
    output = subprocess.check_output([binary, str(workers), str(batch), str(reads), keys],
                                     text=True, timeout=60).splitlines()
    elapsed = int(output.pop())
    if len(output) != workers or elapsed <= 0:
        raise ValueError("invalid worker output")
    groups = {"map": []} if not batch else {"push": [], "pop": []}
    for i, line in enumerate(output):
        samples = list(map(int, line.split()))
        if not batch:
            groups["map"].extend(samples)
        elif workers == 1:
            groups["push"].extend(samples[::2])
            groups["pop"].extend(samples[1::2])
        else:
            groups[("push", "pop")[i % 2]].extend(samples)
    for op, samples in groups.items():
        samples.sort()
        n = len(samples)
        if n != (262144//batch if batch else workers*1024) or samples[0] < 0:
            raise ValueError("incomplete samples")
        yield op, elapsed, n, *(samples[(n*p-1)//100] for p in (50,95,99))

def run(folder, baseline, workload):
    modes = ["default","adaptive","striped"] if workload == "map" else ["baseline","candidate"]
    builds = {(kind,mode): build(folder, baseline if mode != "candidate" else Path("../../src"), kind, mode)
              for kind in ("integer","string") for mode in modes}
    cases = list(itertools.product(("integer","string"), (1,2,4,8,16),
                 [0] if workload == "map" else [8,64],
                 [95,50,5] if workload == "map" else [0],
                 ["uniform","hot"] if workload == "map" else ["fifo"]))
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow("trial,type,workers,batch,reads,keys,mode,op,elapsed_ns,samples,p50_ns,p95_ns,p99_ns".split(","))
    for trial in range(7):
        random.Random(1210+trial).shuffle(cases)
        for kind, workers, batch, reads, keys in cases:
            offset = trial % len(modes)
            for mode in modes[offset:]+modes[:offset]:
                for row in measure(builds[kind,mode], workers,batch,reads,keys):
                    writer.writerow((trial,kind,workers,batch,reads,keys,mode,*row))
            sys.stdout.flush()

if __name__ == "__main__":
    if len(sys.argv) != 3 or sys.argv[2] not in ("map","queue"):
        sys.exit("usage: python3 run.py PATH_TO_V1.11.0_SRC map|queue")
    with tempfile.TemporaryDirectory() as tmp:
        run(Path(tmp), Path(sys.argv[1]).resolve(strict=True), sys.argv[2])
