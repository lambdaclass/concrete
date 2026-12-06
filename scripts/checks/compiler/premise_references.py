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


def unresolved(text: bytes, allowed: set[bytes]) -> list[tuple[int, bytes]]:
    """(line, name) for each premise-like name in text that is not allowed, in order. Every
    match of the premise pattern counts, whatever surrounds it: no quoting or markup exempts it."""
    return [
        (text.count(b"\n", 0, match.start()) + 1, match.group())
        for match in REFERENCE.finditer(text)
        if match.group() not in allowed
    ]


STATUSES = (b"active", b"discharged", b"retired", b"composed")


def main(catalog: Path) -> int:
    inventory: dict[bytes, set[bytes]] = {status: set() for status in STATUSES}
    for line in catalog.read_bytes().splitlines():
        # One `status name` row per identifier; any other row (an obsolete `quoted` row
        # included) is an invalid inventory, not an exemption.
        fields = line.split(b" ")
        if len(fields) != 2 or fields[0] not in inventory or not fields[1] or line != line.strip():
            raise ValueError(f"invalid premise catalog inventory row {line!r}")
        inventory[fields[0]].add(fields[1])
    active, discharged, retired, composed = (inventory[status] for status in STATUSES)
    if not active or active & discharged or (active | discharged) & retired:
        raise ValueError("invalid premise catalog inventory")
    # Composed theorems are proved results, never premise identifiers.
    if any(REFERENCE.fullmatch(name) for name in composed):
        raise ValueError("a composed theorem uses a premise identifier")

    def names_in(text: bytes, allowed: set[bytes]) -> set[bytes]:
        return {name for _, name in unresolved(text, allowed)}

    for name in (b"P_print_scalar", b"P_toolchain[llvm]"):
        if names_in(name, active):
            raise ValueError(f"reference control rejected {name.decode()}")
    # Check the qualified spelling as a whole and reject retired IDs in active files.
    for name in (b"P_" + b"toolchain[missing]", b"P_" + b"missing", b"P_" + b"parse"):
        if names_in(name, active | discharged) != {name}:
            raise ValueError(f"reference control accepted {name.decode()}")
    if names_in(b"P_" + b"parse", active | discharged | retired):
        raise ValueError("reference control rejected a retired ID in historical material")
    # Quoting does not hide a name: a code span, a quotation or a link destination still counts.
    for wrapped in (b"`P_" + b"missing`", b"'P_" + b"missing'", b"[x](#P_" + b"missing)"):
        if names_in(wrapped, active | discharged) != {b"P_" + b"missing"}:
            raise ValueError(f"reference control accepted {wrapped.decode()}")
    if not scanned(Path("RETENTION.tsv")) or scanned(Path("legacy/README.md")):
        raise ValueError("scan scope control failed")
    if not historical(Path("docs/archive/x.tsv")) or historical(Path("docs/decisions.md")):
        raise ValueError("historical scope control failed")

    files = subprocess.check_output(["git", "ls-files", "-z"]).split(b"\0")
    failed = False
    for path in sorted(Path(filename.decode()) for filename in files if filename):
        if not scanned(path):
            continue
        allowed = active | discharged
        if historical(path):
            allowed |= retired
        for number, name in unresolved(path.read_bytes(), allowed):
            print(f"{path}:{number}: unknown or retired premise {name.decode()}", file=sys.stderr)
            failed = True
    if not failed:
        print("ok   catalog references in Lean sources, docs, scripts and TSV ledgers")
    return int(failed)


if __name__ == "__main__":
    try:
        sys.exit(main(Path(sys.argv[1])))
    except ValueError as error:  # an invalid inventory or a failed built-in control
        print(f"{CATALOG}: {error}", file=sys.stderr)
        sys.exit(1)
