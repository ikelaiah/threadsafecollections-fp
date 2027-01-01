#!/usr/bin/env python3
"""Compare objfpc declarations with the reviewed 1.11.0 source contract.

This reads the declaration style used in src, not arbitrary Pascal. The
companion Pascal consumer checks real compiler binding on both platforms.
"""
from __future__ import annotations

import difflib
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
FREEZE = ROOT / "tests" / "api-v1.11.0.txt"
# Keep string literals (including interface GUIDs) intact when removing comments.
COMMENTS = re.compile(r"('(?:''|[^'])*')|//[^\n]*|\{.*?\}|\(\*.*?\*\)", re.S)
BLOCK = re.compile(r"^(.+?)\s*=\s*(class|interface|record)\b", re.I)


def declarations(source: str) -> str:
    clean = COMMENTS.sub(lambda match: match[1] or " ", source)
    body = re.split(r"\binterface\b", clean, maxsplit=1, flags=re.I)[1]
    body = re.split(r"\bimplementation\b", body, flags=re.I)[0]
    body = re.sub(r"^\s*uses\b[^;]+;", "", body, flags=re.I)
    # Each stack entry records whether a type and its current members are visible.
    scopes = [(True, True)]
    lines = []
    pending = ""
    for raw in body.splitlines():
        line = " ".join((pending + " " + raw).split())
        if not line or line.lower() in ("type", "const"):
            continue
        pending = ""
        visible, members = scopes[-1]
        indent = "  " * (len(scopes) - 1)
        if line.lower() in ("public", "published", "private", "protected", "strict private"):
            scopes[-1] = (visible, visible and line.lower() in ("public", "published"))
        elif line.lower() == "end;":
            scopes.pop()
            if visible:
                lines.append(indent[2:] + "end;")
        elif (block := BLOCK.match(line)) and not line.endswith(";"):
            if line.count("(") != line.count(")"):
                pending = line
                continue
            # The return type of GetEnumerator is used by for..in even when
            # the nested type lives in the class's private type section.
            exported = members or block[1].lower() == "tenumerator"
            scopes.append((exported, exported))
            if exported:
                lines.append(indent + line)
        elif line.count("(") != line.count(")") or not line.endswith((";", "]")):
            pending = line
        elif members or re.match(r"^(?:DEFAULT_INITIAL_CAPACITY|INITIAL_BUCKET_COUNT)\s*=", line):
            lines.append(indent + line)
    if pending or len(scopes) != 1 or not lines:
        raise ValueError(f"Unrecognized or incomplete Pascal declarations near {pending!r}")
    return "\n".join(lines) + "\n"


def snapshot() -> str:
    units = []
    for path in sorted((ROOT / "src").glob("*.pas")):
        if path.name == "ThreadSafeCollections.ErrorMessages.pas":
            continue  # Diagnostic strings are outside the compatibility contract.
        units.append(f"[{path.name}]\n" + declarations(path.read_text(encoding="utf-8-sig")))
    return "\n".join(units)


if __name__ == "__main__":
    current = snapshot()
    if sys.argv[1:] == ["--print"]:
        sys.stdout.write(current)
    elif sys.argv[1:]:
        raise SystemExit("Usage: python tools/check_api.py [--print]")
    else:
        expected = FREEZE.read_text(encoding="utf-8")
        if current != expected:
            sys.stderr.writelines(difflib.unified_diff(
                expected.splitlines(True), current.splitlines(True),
                fromfile=FREEZE.name, tofile="current declarations"))
            raise SystemExit("Public declarations changed. Review compatibility before changing the freeze.")
        print("Public declarations match v1.11.0.")
