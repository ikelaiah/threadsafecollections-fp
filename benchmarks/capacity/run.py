"""Run Linux capacity and refill comparisons. Redirect stdout to a fresh CSV."""
import argparse
import csv
from pathlib import Path
import subprocess
import sys
import tempfile

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--control", action="store_true", help="compare unchanged application calls in 36 pairs")
args = parser.parse_args()

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
with tempfile.TemporaryDirectory() as folder:
    work = Path(folder)
    archive = subprocess.check_output(["git", "archive", "v1.7.0", "src"], cwd=ROOT)
    subprocess.run(["tar", "-x", "-C", work], input=archive, check=True)
    for rev in ["v170", "new"]:
        for keys in ["integer", "string"]:
            flags = ["-dWords"] if keys == "string" else []
            if rev == "v170":
                flags.append("-dBaseline")
            src = (work if rev == "v170" else ROOT) / "src"
            subprocess.run(["fpc", "-B", "-O3", "-XX", *flags, f"-Fu{src}", f"-FU{work}",
                            f"-o{work / (rev + keys)}", HERE / "Capacity.pas"],
                           cwd=work, check=True, stdout=sys.stderr)
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow("trial keys mode kind size bulk planned_bytes full_bytes plan_ns fill_ns read_ns refill_ns".split())
    modes = ["v170", "default"] if args.control else ["v170", "default", "reserve"]
    for trial in range(37 if args.control else 19):
        for keys in (["integer", "string"] if trial % 2 == 0 else ["string", "integer"]):
            for mode in modes:
                exe = ("v170" if mode == "v170" else "new") + keys
                output = subprocess.check_output([work / exe, mode], text=True, timeout=120)
                for row in csv.reader(output.splitlines()):
                    writer.writerow([trial, keys, mode, *row])
                sys.stdout.flush()
        modes = modes[1:] + modes[:1]
