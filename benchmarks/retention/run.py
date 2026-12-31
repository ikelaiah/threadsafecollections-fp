"""Run Linux memory and refill comparisons. Redirect stdout to a fresh CSV."""
import csv
from pathlib import Path
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
with tempfile.TemporaryDirectory() as folder:
    work = Path(folder)
    archive = subprocess.check_output(["git", "archive", "v1.6.0", "src"], cwd=ROOT)
    subprocess.run(["tar", "-x", "-C", work], input=archive, check=True)
    for rev in ["v160", "new"]:
        for keys in ["integer", "string"]:
            flags = ["-dWords"] if keys == "string" else []
            if rev == "v160":
                flags.append("-dBaseline")
            src = (work if rev == "v160" else ROOT) / "src"
            subprocess.run(["fpc", "-B", "-O3", "-XX", *flags, f"-Fu{src}", f"-FU{work}",
                            f"-o{work / (rev + keys)}", HERE / "Retention.pas"],
                           cwd=work, check=True, stdout=sys.stderr)
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow("trial keys mode kind live full before after fill_ns reclaim_ns again_ns refill_ns".split())
    modes = ["v160", "reuse", "compact"]
    for trial in range(13):
        for keys in (["integer", "string"] if trial % 2 == 0 else ["string", "integer"]):
            for mode in modes:
                exe = ("v160" if mode == "v160" else "new") + keys
                output = subprocess.check_output([work / exe, mode], text=True, timeout=120)
                for row in csv.reader(output.splitlines()):
                    writer.writerow([trial, keys, mode, *row])
                sys.stdout.flush()
        modes = modes[1:] + modes[:1]
