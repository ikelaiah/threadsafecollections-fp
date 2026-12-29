"""Emit paired raw CSV to stdout. Run from a checkout with v1.4.0."""
from pathlib import Path
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
with tempfile.TemporaryDirectory() as folder:
    work = Path(folder)
    archive = subprocess.check_output(["git", "archive", "v1.4.0", "src"], cwd=ROOT)
    subprocess.run(["tar", "-x", "-C", work], input=archive, check=True)
    modes = ["v140", "threshold"]
    for mode in modes:
        src = (ROOT if mode == "threshold" else work) / "src"
        flags = ["-dThreshold"] if mode == "threshold" else []
        subprocess.run(["fpc", "-B", "-O3", "-XX", *flags, f"-Fu{src}", f"-FU{work}",
                        f"-o{work / mode}", HERE / "Thresholds.pas"],
                       check=True, stdout=subprocess.DEVNULL, cwd=work)
    print("trial,mode,collection,scenario,workers,ns")
    for trial in range(13):
        for mode in modes:
            output = subprocess.check_output([work / mode], timeout=90, text=True)
            for line in output.splitlines():
                print(trial, mode, line, sep=",", flush=True)
        modes.reverse()
