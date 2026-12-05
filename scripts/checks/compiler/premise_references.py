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


def scanned(path: Path) -> bool:
    # Every tracked Lean, Markdown and TSV file (root ledgers such as ISSUES.tsv and
    # RETENTION.tsv included), and every file under docs/, scripts/ and tests/.
    return path.parts[0] != "legacy" and (
        path.suffix in {".lean", ".md", ".tsv"} or path.parts[0] in {"docs", "scripts", "tests"}
    )


def unresolved(path: Path, line: bytes, allowed: set[bytes], quoted: dict[bytes, set[Path]]) -> set[bytes]:
    return {
        name for name in REFERENCE.findall(line) if name not in allowed and path not in quoted.get(name, set())
    }


def main(catalog: Path) -> int:
    active, discharged, retired, composed = set(), set(), set(), set()
    quoted: dict[bytes, set[Path]] = {}
    for line in catalog.read_bytes().splitlines():
        status, *fields = line.split()
        if status == b"quoted":
            name, path = fields
            quoted.setdefault(name, set()).add(Path(path.decode()))
            continue
        (name,) = fields
        {b"active": active, b"discharged": discharged, b"retired": retired, b"composed": composed}[
            status
        ].add(name)
    if not active or active & discharged or (active | discharged) & retired:
        raise ValueError("invalid premise catalog inventory")
    if set(quoted) & (active | discharged | retired):
        raise ValueError("a quoted name is a catalog premise ID")
    # Composed theorems are proved results, never premise identifiers.
    if any(REFERENCE.fullmatch(name) for name in composed):
        raise ValueError("a composed theorem uses a premise identifier")

    for name in (b"P_print_scalar", b"P_toolchain[llvm]"):
        if unresolved(Path("Concrete/Backend/LLVM.lean"), name, active, quoted):
            raise ValueError(f"reference control rejected {name.decode()}")
    # Check the qualified spelling as a whole and reject retired IDs in active files.
    for name in (b"P_" + b"toolchain[missing]", b"P_" + b"missing", b"P_" + b"parse"):
        if unresolved(Path("Concrete/README.md"), name, active, quoted) != {name}:
            raise ValueError(f"reference control accepted {name.decode()}")
    # A quoted name resolves only in the file the catalog lists for it.
    for name, paths in quoted.items():
        for path in paths:
            if unresolved(path, name, active, quoted):
                raise ValueError(f"reference control rejected {name.decode()} in {path}")
        if unresolved(Path("Concrete/README.md"), name, active, quoted) != {name}:
            raise ValueError(f"reference control accepted {name.decode()} outside its file")
    if not scanned(Path("RETENTION.tsv")) or scanned(Path("legacy/README.md")):
        raise ValueError("scan scope control failed")

    files = subprocess.check_output(["git", "ls-files", "-z"]).split(b"\0")
    failed = False
    for filename in filter(None, files):
        path = Path(filename.decode())
        if not scanned(path):
            continue
        allowed = active | discharged
        if historical(path):
            allowed |= retired
        if path == CATALOG:
            allowed |= set(quoted)
        for number, line in enumerate(path.read_bytes().splitlines(), 1):
            for name in sorted(unresolved(path, line, allowed, quoted)):
                print(f"{path}:{number}: unknown or retired premise {name.decode()}", file=sys.stderr)
                failed = True
    # Refuse stale inventory: every quoted entry must still occur in its file.
    for name, paths in sorted(quoted.items()):
        for path in sorted(paths):
            if not path.is_file() or name not in REFERENCE.findall(path.read_bytes()):
                print(f"{CATALOG}: quoted name {name.decode()} no longer occurs in {path}", file=sys.stderr)
                failed = True
    if not failed:
        print("ok   catalog references in Lean sources, docs, scripts and TSV ledgers")
    return int(failed)


if __name__ == "__main__":
    sys.exit(main(Path(sys.argv[1])))
