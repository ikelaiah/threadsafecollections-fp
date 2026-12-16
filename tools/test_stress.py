"""A stress run must prove it ran the expected cases with leak detection."""
import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

from run_stress import run, validate

REPORT = """Number of run tests: 6
Number of errors: 0
Number of failures: 0
""" + "Stress: seed=17 threads=4\n" * 6
HEAP = "0 unfreed memory blocks : 0"


class StressChecks(unittest.TestCase):
    def test_runner_separates_fpcunit_output_from_buffered_seed_lines(self):
        # On Linux a second writer inserted the summary midway through 104729.
        def simulate_runner(args, *, stdout, env, **kwargs):
            destination = next((arg[7:] for arg in args[1:] if arg.startswith("--file=")), None)
            self.assertIsNotNone(destination, "FPCUnit must have a separate output file")
            Path(destination).write_text(REPORT.split("Stress:")[0])
            stdout.write(b"Stress: seed=104729 threads=4\n" * 6)
            Path(env["HEAPTRC"].removeprefix("log=")).write_text(HEAP)
            return subprocess.CompletedProcess(args, 0)

        with tempfile.TemporaryDirectory() as logs, patch("run_stress.subprocess.run", simulate_runner):
            run("TThreadSafeRandomizedStressTests", 6, 104729, Path(logs))

    def test_valid(self):
        validate(REPORT, HEAP, 6, 17)

    def test_rejects_partial_wrong_seed_or_failed_run(self):
        for report in (REPORT.replace("6", "5"), REPORT.replace("17", "18", 1),
                       REPORT.replace("failures: 0", "failures: 1"), ""):
            with self.subTest(report=report), self.assertRaises(ValueError):
                validate(report, HEAP, 6, 17)

    def test_rejects_missing_or_nonzero_leak_count(self):
        for heap in ("", "10 unfreed memory blocks : 40"):
            with self.subTest(heap=heap), self.assertRaises(ValueError):
                validate(REPORT, heap, 6, 17)


if __name__ == "__main__":
    unittest.main()
