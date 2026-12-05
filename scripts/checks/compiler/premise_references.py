"""Resolve premise references in tracked active sources against Lean's catalog."""

import re
import subprocess
import sys
from pathlib import Path

REFERENCE = re.compile(rb"\bP_[A-Za-z0-9_]+(?:\[[A-Za-z0-9_-]+\])?")
CATALOG = Path("Concrete/PremiseCatalog.lean")


def historical(path: Path) -> bool:
    return (
        path == CATALOG
        or path == Path("docs/proposals/MERGED.md")
        or path.parts[0] == "changelog.d"
        or path.parts[:2] == ("docs", "archive")
    )


def unresolved(path: Path, line: bytes, allowed: set[bytes]) -> set[bytes]:
    references = set(REFERENCE.findall(line))
    # These two records quote a Concrete method name, which the premise regex also matches.
    if (path == Path("docs/decisions.md") and line.startswith(b"| OD135 |")) or (
        path == Path("docs/archive/bugs-2026-11/bug_disposition.tsv")
        and line.startswith(b"239\t")
    ):
        references.discard(b"P_" + b"get")
    return references - allowed


def main(catalog: Path) -> int:
    active, discharged, retired, composed = set(), set(), set(), set()
    for line in catalog.read_bytes().splitlines():
        status, name = line.split()
        {b"active": active, b"discharged": discharged, b"retired": retired, b"composed": composed}[
            status
        ].add(name)
    if not active or active & discharged or (active | discharged) & retired:
        raise ValueError("invalid premise catalog inventory")
    # Composed theorems are proved results, never premise identifiers.
    if any(REFERENCE.fullmatch(name) for name in composed):
        raise ValueError("a composed theorem uses a premise identifier")

    for name in (b"P_print_scalar", b"P_toolchain[llvm]"):
        if unresolved(Path("Concrete/Backend/LLVM.lean"), name, active):
            raise ValueError(f"reference control rejected {name.decode()}")
    # Check the qualified spelling as a whole and reject retired IDs in active files.
    for name in (b"P_" + b"toolchain[missing]", b"P_" + b"missing", b"P_" + b"parse"):
        if unresolved(Path("Concrete/README.md"), name, active) != {name}:
            raise ValueError(f"reference control accepted {name.decode()}")

    files = subprocess.check_output(["git", "ls-files", "-z"]).split(b"\0")
    failed = False
    for filename in filter(None, files):
        path = Path(filename.decode())
        if path.parts[0] == "legacy":
            continue
        if (
            path.suffix not in {".lean", ".md"}
            and path.parts[0] not in {"docs", "scripts", "tests"}
            and path != Path("ISSUES.tsv")
        ):
            continue
        allowed = active | discharged
        if historical(path):
            allowed |= retired
        for number, line in enumerate(path.read_bytes().splitlines(), 1):
            for name in sorted(unresolved(path, line, allowed)):
                print(f"{path}:{number}: unknown or retired premise {name.decode()}", file=sys.stderr)
                failed = True
    if not failed:
        print("ok   catalog references in Lean sources, docs and scripts")
    return int(failed)


if __name__ == "__main__":
    sys.exit(main(Path(sys.argv[1])))
