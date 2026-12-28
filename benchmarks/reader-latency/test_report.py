"""Check the published results and reject incomplete or inconsistent runs."""
import tempfile
import unittest
from pathlib import Path

from report import load, render, summarize

ROOT = Path(__file__).resolve().parent


class ReportTests(unittest.TestCase):
    def test_reproduce(self):
        rc, branch = (load(ROOT / name) for name in ("rc.csv", "branch.csv"))
        self.assertEqual(render(rc, branch), (ROOT / "results.md").read_text())
        self.assertEqual(len(rc), 56)
        self.assertTrue(all(len(trials) == 14 for trials in rc.values()))

    def test_small_batches(self):
        root = ROOT / "fine"
        rc, branch = (load(root / name, True) for name in ("rc.csv", "branch.csv"))
        self.assertEqual(render(rc, branch, True), (root / "results.md").read_text())
        self.assertEqual(len(rc), 16)

    def test_branch_comparison(self):
        rc, branch = (load(ROOT / name) for name in ("rc.csv", "branch.csv"))
        pairs = [(trials[t], branch[case, width][t])
                 for (case, width), trials in rc.items() if case[2] == 0 for t in trials]
        self.assertEqual(len(pairs), 392)
        for field, count in (("writer_ms", 190), ("p99_us", 173)):
            self.assertEqual(sum(b[field] < a[field] for a, b in pairs), count)

    def test_pairing(self):
        # Each reader can have one call straddling the final writer timestamp.
        with tempfile.TemporaryDirectory() as d:
            lines = (ROOT / "rc.csv").read_text().splitlines()
            for index, line in enumerate(lines):
                if line.startswith("1,integer,default,0,1,"):
                    fields = line.split(",")
                    fields[6:] = ["1000000", "101", "100", "100", "200",
                                  "300" if fields[5] == "0" else "500", "900", "12000"]
                    lines[index] = ",".join(fields)
            p = Path(d) / "fixture.csv"
            p.write_text("\n".join(lines))
            case = ("integer", "default", 0)
            values = load(p)
            trial = values[case, 1][1]
            self.assertEqual(trial["reads_per_sec"], 200000)
            self.assertEqual(trial["p99_us"], 0.5)
            self.assertEqual(summarize(values, case, 1)["wins"], 0)

    def test_invalid_data(self):
        lines = (ROOT / "rc.csv").read_text().splitlines()
        with tempfile.TemporaryDirectory() as d:
            p = Path(d) / "bad.csv"
            for bad in (lines[:-1], lines + [lines[1]]):
                p.write_text("\n".join(bad))
                with self.assertRaises(ValueError):
                    load(p)
            for col, replacement in [(6, "987654321"), (8, "99999999"), (11, "-1"), (13, "0")]:
                row = lines[1].split(",")
                row[col] = replacement
                p.write_text("\n".join([lines[0], ",".join(row)] + lines[2:]))
                with self.assertRaises(ValueError):
                    load(p)


if __name__ == "__main__":
    unittest.main()
