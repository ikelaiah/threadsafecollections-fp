"""Check FPCUnit test discovery and HeapTrc in the compiled runner."""
import os
from pathlib import Path
import re
import subprocess
import sys
from tempfile import TemporaryDirectory
from xml.etree import ElementTree

BIN = Path(__file__).resolve().parents[1] / "build-temp/tests/bin"


def listing(runner, *args):
    with TemporaryDirectory() as folder:
        log = Path(folder) / "listing.log"
        result = subprocess.run([runner, *args], cwd=folder, check=True, timeout=30,
                                env={**os.environ, "HEAPTRC": "log=listing.log"},
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        data = result.stdout + b"\n" + (log.read_bytes() if log.exists() else b"")
        counts = re.findall(rb"(?m)^\s*(\d+) unfreed memory blocks", data)
        if not counts or any(int(count) for count in counts):
            raise SystemExit(f"{args} HeapTrc unfreed blocks: {counts or 'missing report'}")
        return result.stdout


def main(runner):
    xml = listing(runner, "--list")
    start, end = b"<TestSuites>", b"</TestSuites>"
    root = ElementTree.fromstring(xml[xml.index(start):xml.index(end) + len(end)])
    names = [suite.attrib["Name"] + "." + test.attrib["name"]
             for suite in root.iter("Suite") for test in suite.findall("Test")]
    plain = listing(runner, "-l", "--format=plain").decode()
    listed = [line.strip() for line in plain.splitlines() if line.startswith("  ") and "." in line]
    if not names or names != listed:
        raise SystemExit("Default XML and plain test lists differ or are empty")
    print(f"PASS  {len(names)} matching XML and plain tests, zero unfreed blocks")


if __name__ == "__main__":
    default = BIN / ("TestRunner.exe" if os.name == "nt" else "TestRunner")
    main(Path(sys.argv[1]).resolve() if len(sys.argv) > 1 else default)
