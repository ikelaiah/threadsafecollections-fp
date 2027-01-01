#!/usr/bin/env python3
"""Repeat the debug build's concurrency suites with bounded, replayable runs."""
from __future__ import annotations

import argparse
import os
import re
import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
BIN = ROOT / "build-temp/tests/bin"
RUNNER = BIN / ("TestRunner.exe" if os.name == "nt" else "TestRunner")
SEEDS = (17, 137, 1009, 7919, 65537, 104729, 999983, 20261217,
         32452843, 49979687, 67867967, 982451653)


def validate(report: str, heap: str, expected: int, seed: int | None) -> None:
    for name, count in (("run tests", expected), ("errors", 0), ("failures", 0)):
        if re.findall(rf"Number of {name}:\s*(\d+)", report) != [str(count)]:
            raise ValueError(f"Expected {count} {name}")
    if re.findall(r"(\d+) unfreed memory blocks", heap) != ["0"]:
        raise ValueError("HeapTrc report missing or memory still allocated")
    if seed is not None and re.findall(r"Stress: seed=(\d+)", report) != [str(seed)] * expected:
        raise ValueError(f"Expected {expected} cases reporting seed {seed}")


def run(suite: str, expected: int, seed: int | None, logs: Path) -> None:
    label = suite if seed is None else f"stress-{seed}"
    output = logs / f"{label}.txt"
    # FPCUnit and Pascal Output buffer independently. Sharing stdout can
    # insert the summary in the middle of a seed on Linux.
    summary = logs / f"{label}.summary"
    summary.write_bytes(b"")
    heap = logs / f"{label}.heaptrc"
    # HeapTrc appends to its log. A fresh file prevents stale successes.
    heap.write_bytes(b"")
    env = dict(os.environ, HEAPTRC=f"log={heap}", STRESS_SEED=str(seed or ""))
    with output.open("wb") as stream:
        result = subprocess.run([RUNNER, "--format=plain", f"--suite={suite}", f"--file={summary}"],
                                cwd=ROOT, env=env, stdout=stream,
                                stderr=subprocess.STDOUT, timeout=240)
    report = output.read_text(errors="replace") + "\n" + summary.read_text(errors="replace")
    try:
        result.check_returncode()
        validate(report, heap.read_text(errors="replace"), expected, seed)
    except (ValueError, subprocess.CalledProcessError):
        print(report[-3000:])
        print(f"Inspect {output}, {summary} and {heap}")
        raise
    print(f"PASS {label} | {expected} tests | 0 unfreed blocks", flush=True)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--seed", type=int, help="Replay only the six randomized cases with one seed")
    args = parser.parse_args()
    if args.seed is not None and not 1 <= args.seed <= 2147483500:
        parser.error("Choose a seed between 1 and 2147483500 to allow for worker offsets")
    if not RUNNER.is_file():
        parser.error("Build the debug test runner first with run-tests.ps1 or run-tests.sh")
    logs = BIN / "stress"
    logs.mkdir(exist_ok=True)
    print(f"Logs: {logs}", flush=True)
    if args.seed is not None:
        run("TThreadSafeRandomizedStressTests", 6, args.seed, logs)
        return
    run("TThreadSafeConcurrencyTests", 11, None, logs)
    run("TThreadSafeDeadlockTests", 12, None, logs)
    run("TThresholdTests", 4, None, logs)
    run("TBatchTests", 16, None, logs)
    run("TCompactionTests", 8, None, logs)
    run("TCapacityTests", 8, None, logs)
    run("TDictionaryBatchTests", 10, None, logs)
    for seed in SEEDS:
        run("TThreadSafeRandomizedStressTests", 6, seed, logs)
    print(f"PASS extended verification | {69 + 6 * len(SEEDS)} tests | {len(SEEDS)} seeds")


if __name__ == "__main__":
    main()
