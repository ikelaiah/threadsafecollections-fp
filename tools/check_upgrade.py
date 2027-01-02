"""Run external clients against clean exports of HEAD and earlier release tags."""
import io
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
from zipfile import ZipFile

ROOT = Path(__file__).resolve().parents[1]


def git(*args: str) -> bytes:
    return subprocess.check_output(["git", *args], cwd=ROOT)


def export(work: Path, revision: str, *paths: str) -> Path:
    tree = work / revision
    archive = git("archive", "--format=zip", revision, *paths)
    with ZipFile(io.BytesIO(archive)) as files:
        files.extractall(tree)
    return tree


def exercise(work: Path, name: str, client: bytes, units: Path, *flags: str) -> None:
    # Every build gets an empty directory. No previous .ppu can satisfy a use.
    output = work / name
    output.mkdir()
    (output / "Client.lpr").write_bytes(client)
    subprocess.run(["fpc", "-Cr", "-Co", "-FU.", *flags, f"-Fu{units}", "Client.lpr"],
                   cwd=output, check=True, timeout=120)
    binary = output / ("Client.exe" if os.name == "nt" else "Client")
    subprocess.run([binary], cwd=output, check=True, timeout=30)
    print(f"PASS {name}", flush=True)


def main() -> None:
    with tempfile.TemporaryDirectory(prefix="tsc-") as folder:
        work = Path(folder)
        old = export(work, "v0.8.10", "src")
        baseline = export(work, "v0.9.0", "src")
        first_candidate = export(work, "v1.0.0-rc.1", "src")
        stable = export(work, "v1.0.0", "src")
        candidate = export(work, "v1.0.1-rc.1", "src")
        previous = export(work, "v1.0.1", "src")
        atomic = export(work, "v1.1.0", "src")
        sets = export(work, "v1.2.0", "src")
        sorted_list = export(work, "v1.3.2", "src")
        striped_map = export(work, "v1.4.0", "src")
        threshold = export(work, "v1.5.0", "src")
        batch = export(work, "v1.6.0", "src")
        compact = export(work, "v1.7.0", "src")
        capacity = export(work, "v1.8.0", "src")
        keys = export(work, "v1.9.0", "src")
        peek = export(work, "v1.10.0", "src")
        drain = export(work, "v1.11.0", "src")
        current = export(work, "HEAD", "src", "package/lazarus")
        migration = (ROOT / "tests/UpgradeHash.lpr").read_bytes()
        exercise(work, "legacy-hash", migration, old / "src", "-B", "-dLEGACY")
        exercise(work, "explicit-length", migration, current / "src", "-B")

        # Read the caller from the tag so a local edit cannot hide a break.
        client = git("show", "v0.9.0:tests/PublicApi.lpr")
        exercise(work, "baseline-source", client, baseline / "src", "-B")
        exercise(work, "first-candidate-source", client, first_candidate / "src", "-B")
        exercise(work, "stable-source", client, stable / "src", "-B")
        exercise(work, "candidate-source", client, candidate / "src", "-B")
        exercise(work, "previous-source", client, previous / "src", "-B")
        exercise(work, "atomic-source", client, atomic / "src", "-B")
        exercise(work, "striped-source", client, sets / "src", "-B")
        exercise(work, "sorted-source", client, sorted_list / "src", "-B")
        counters = git("show", "v1.4.0:examples/documentation/StripedCounts.pas")
        exercise(work, "counters-source", counters, striped_map / "src", "-B")
        exercise(work, "counters-upgrade", counters, current / "src", "-B")
        ready = git("show", "v1.5.0:examples/documentation/BatchReady.pas")
        exercise(work, "threshold-source", ready, threshold / "src", "-B")
        exercise(work, "threshold-upgrade", ready, current / "src", "-B")
        claims = git("show", "v1.6.0:examples/documentation/ClaimBatch.pas")
        exercise(work, "batch-source", claims, batch / "src", "-B")
        exercise(work, "batch-upgrade", claims, current / "src", "-B")
        burst = git("show", "v1.7.0:examples/documentation/AfterBurst.pas")
        exercise(work, "compact-source", burst, compact / "src", "-B")
        exercise(work, "compact-upgrade", burst, current / "src", "-B")
        plan = git("show", "v1.8.0:examples/documentation/PlanImport.pas")
        exercise(work, "capacity-source", plan, capacity / "src", "-B")
        exercise(work, "capacity-upgrade", plan, current / "src", "-B")
        claim_keys = git("show", "v1.9.0:examples/documentation/ClaimKeys.pas")
        exercise(work, "keys-source", claim_keys, keys / "src", "-B")
        exercise(work, "keys-upgrade", claim_keys, current / "src", "-B")
        preview = git("show", "v1.10.0:examples/documentation/PreviewBatch.pas")
        exercise(work, "peek-source", preview, peek / "src", "-B")
        exercise(work, "peek-upgrade", preview, current / "src", "-B")
        bounded = git("show", "v1.11.0:examples/documentation/DrainBatch.pas")
        exercise(work, "drain-source", bounded, drain / "src", "-B")
        exercise(work, "drain-upgrade", bounded, current / "src", "-B")
        exercise(work, "upgrade-source", client, current / "src", "-B")

        package = current / "package/lazarus"
        lazbuild = shutil.which("lazbuild") or r"C:\lazarus\lazbuild.exe"
        subprocess.run([lazbuild, "--build-all", "ThreadSafeCollections.lpk"],
                       cwd=package, check=True, timeout=180)
        target, = (package / "lib").iterdir()
        # Move the compiled units away from the package and omit -Fusrc.
        units = work / "units"
        shutil.copytree(target, units, ignore=shutil.ignore_patterns("*.pas", "*.pp"))
        exercise(work, "upgrade-package", client, units)
        example = git("show", "v1.1.0:examples/documentation/AtomicJobs.pas")
        exercise(work, "atomic-package", example, units)
        striped = git("show", "v1.2.0:examples/documentation/StripedJobs.pas")
        exercise(work, "striped-package", striped, units)
        scores = git("show", "v1.3.2:examples/documentation/SortedScores.pas")
        exercise(work, "sorted-package", scores, units)
        exercise(work, "counters-package", counters, units)
        exercise(work, "threshold-package", ready, units)
        exercise(work, "batch-package", claims, units)
        exercise(work, "compact-package", burst, units)
        exercise(work, "capacity-package", plan, units)
        exercise(work, "keys-package", claim_keys, units)
        exercise(work, "peek-package", preview, units)
        exercise(work, "drain-package", git("show", "HEAD:examples/documentation/DrainBatch.pas"), units)
        exercise(work, "drain-delphi", git("show", "HEAD:tests/DrainDelphi.lpr"), units)
        exercise(work, "peek-delphi", git("show", "HEAD:tests/PeekDelphi.lpr"), units)
        exercise(work, "keys-delphi", git("show", "HEAD:tests/DictionaryBatchDelphi.lpr"), units)
        exercise(work, "capacity-delphi", git("show", "HEAD:tests/CapacityDelphi.lpr"), units)
        exercise(work, "compact-delphi", git("show", "HEAD:tests/CompactDelphi.lpr"), units)
        exercise(work, "batch-delphi", git("show", "HEAD:tests/BatchDelphi.lpr"), units)
        exercise(work, "striped-delphi", git("show", "HEAD:tests/StripedDictionaryDelphi.lpr"), units)
        exercise(work, "delphi-package", git("show", "v1.3.2:tests/SortedListDelphi.lpr"), units)


if __name__ == "__main__":
    main()
