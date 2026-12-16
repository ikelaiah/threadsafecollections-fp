"""A stress run must prove it ran the expected cases with leak detection."""
import unittest

from run_stress import validate

REPORT = """Number of run tests: 6
Number of errors: 0
Number of failures: 0
""" + "Stress: seed=17 threads=4\n" * 6
HEAP = "0 unfreed memory blocks : 0"


class StressChecks(unittest.TestCase):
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
