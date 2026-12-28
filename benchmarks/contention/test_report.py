"""Regression checks for the published summaries and trace integration."""
import contextlib
import io
import tempfile
import unittest
from pathlib import Path

import numpy as np

from report import read, report
from trace import covered

HERE = Path(__file__).resolve().parent


class ContentionTests(unittest.TestCase):
    def test_coverage(self):
        times = np.arange(12)
        starts, ends = np.array([2, 7]), np.array([4, 10])
        totals = covered(starts, ends, times)
        np.testing.assert_array_equal(totals, [0, 0, 0, 1, 2, 2, 2, 2, 3, 4, 5, 5])
        np.testing.assert_array_equal(covered(starts[:0], ends[:0], times), times * 0)
        self.assertEqual(totals[9] - totals[3], 3)

    def test_tables(self):
        for label in ("rc", "branch"):
            with contextlib.redirect_stdout(io.StringIO()) as buf:
                report(HERE / f"{label}-batches.csv", HERE / f"{label}-locks.csv")
            self.assertEqual(buf.getvalue(), (HERE / f"{label}.md").read_text())

    def test_reject_corrupt_input(self):
        with tempfile.TemporaryDirectory() as folder:
            path = Path(folder) / "bad.csv"
            for name, tracing in (("locks", True), ("batches", False)):
                lines = (HERE / f"rc-{name}.csv").read_text().splitlines()
                for bad in (lines[:-1], lines + [lines[1]],
                            [s.replace(",100000,", ",99999,") for s in lines]):
                    path.write_text("\n".join(bad))
                    with self.assertRaises(ValueError):
                        read(path, tracing)


if __name__ == "__main__":
    unittest.main()
