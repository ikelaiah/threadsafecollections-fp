"""Build the tagged and current sources, then emit paired trials on Linux."""
import argparse
import csv
from pathlib import Path
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--adaptive", action="store_true")
parser.add_argument("--controls", action="store_true",
                    help="Repeat only unchanged single calls with 4x the keys and identical drivers")
args = parser.parse_args()
with tempfile.TemporaryDirectory() as folder:
    work = Path(folder)
    archive = subprocess.check_output(["git", "archive", "v1.8.0", "src"], cwd=ROOT)
    subprocess.run(["tar", "-x", "-C", work], input=archive, check=True)
    for mode in ["v180", "batch"]:
        for keys in ["integer", "string"]:
            flags = ["-dWords"] if keys == "string" else []
            if args.adaptive:
                flags.append("-dTSC_ADAPTIVE_DICTIONARY")
            if args.controls:
                flags.append("-dControls")
            if mode == "v180" or args.controls:
                flags.append("-dBaseline")
            src = (work if mode == "v180" else ROOT) / "src"
            subprocess.run(["fpc", "-B", "-O3", "-XX", *flags, f"-Fu{src}", f"-FU{work}",
                            f"-o{work / (mode + keys)}", HERE / "KeyBatches.pas"],
                           cwd=work, check=True, stdout=sys.stderr)
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow("trial locking keys mode striped workers job size ns".split())
    locking = "adaptive" if args.adaptive else "default"
    for trial in range(33 if args.controls else 17):
        for keys in (["integer", "string"] if trial % 4 < 2 else ["string", "integer"]):
            for mode in (["v180", "batch"] if trial % 2 else ["batch", "v180"]):
                output = subprocess.check_output([work / (mode + keys)], text=True, timeout=90)
                for row in csv.reader(output.splitlines()):
                    writer.writerow([trial, locking, keys, mode, *row])
                sys.stdout.flush()
