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


# (name, path) -> the quoted spans inside which that name is exempt in that file.
Quoted = dict[tuple[bytes, Path], list[bytes]]


def spans(line: bytes, context: bytes) -> list[tuple[int, int]]:
    found, start = [], line.find(context)
    while start >= 0:
        found.append((start, start + len(context)))
        start = line.find(context, start + len(context))
    return found


def unresolved(path: Path, line: bytes, allowed: set[bytes], quoted: Quoted) -> set[bytes]:
    names = set()
    for match in REFERENCE.finditer(line):
        name = match.group()
        if name in allowed:
            continue
        inside = (
            begin <= match.start() and match.end() <= end
            for context in quoted.get((name, path), [])
            for begin, end in spans(line, context)
        )
        if not any(inside):
            names.add(name)
    return names


def main(catalog: Path) -> int:
    active, discharged, retired, composed = set(), set(), set(), set()
    quoted: Quoted = {}
    counts: dict[tuple[bytes, Path, bytes], int] = {}
    for line in catalog.read_bytes().splitlines():
        if line.startswith(b"quoted\t"):
            _, name, path, count, context = line.split(b"\t")
            entry = (name, Path(path.decode()), context)
            delimited = len(context) > 2 and context[:1] in (b"`", b"'", b'"') and context[-1:] == context[:1]
            if entry in counts or not REFERENCE.fullmatch(name) or name not in context or not delimited:
                raise ValueError(f"invalid quoted name entry {line!r}")
            if entry[1].suffix == ".lean" or not scanned(entry[1]):
                raise ValueError(f"a quoted name must exempt a scanned non-Lean file, not {entry[1]}")
            counts[entry] = int(count)
            if counts[entry] <= 0:
                raise ValueError(f"a quoted name needs a positive count: {line!r}")
            quoted.setdefault(entry[:2], []).append(context)
            continue
        status, *fields = line.split()
        (name,) = fields
        {b"active": active, b"discharged": discharged, b"retired": retired, b"composed": composed}[
            status
        ].add(name)
    names = {name for name, _ in quoted}
    if not active or active & discharged or (active | discharged) & retired:
        raise ValueError("invalid premise catalog inventory")
    if names & (active | discharged | retired):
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
    # A quoted name resolves only inside its span and only in its file.
    for (name, path), contexts in quoted.items():
        for context in contexts:
            if unresolved(path, b"x " + context + b" y", active, quoted):
                raise ValueError(f"reference control rejected {context.decode()} in {path}")
            if unresolved(Path("Concrete/README.md"), context, active, quoted) != {name}:
                raise ValueError(f"reference control accepted {name.decode()} outside its file")
        if unresolved(path, b"x " + name + b" y", active, quoted) != {name}:
            raise ValueError(f"reference control accepted {name.decode()} outside its span")
    if not scanned(Path("RETENTION.tsv")) or scanned(Path("legacy/README.md")):
        raise ValueError("scan scope control failed")

    files = subprocess.check_output(["git", "ls-files", "-z"]).split(b"\0")
    seen = dict.fromkeys(counts, 0)
    failed = False
    for filename in filter(None, files):
        path = Path(filename.decode())
        if not scanned(path):
            continue
        allowed = active | discharged
        if historical(path):
            allowed |= retired
        if path == CATALOG:
            allowed |= names
        here = [entry for entry in seen if entry[1] == path]
        for number, line in enumerate(path.read_bytes().splitlines(), 1):
            for name in sorted(unresolved(path, line, allowed, quoted)):
                print(f"{path}:{number}: unknown or retired premise {name.decode()}", file=sys.stderr)
                failed = True
            for entry in here:
                seen[entry] += len(spans(line, entry[2]))
    # Refuse stale inventory: each span occurs in its tracked file exactly as often as listed,
    # so a removed quotation, an extra copy or an untracked file fails.
    for entry, expected in sorted(counts.items()):
        if seen[entry] != expected:
            name, path, context = (entry[0].decode(), entry[1], entry[2].decode())
            print(
                f"{CATALOG}: quoted name {name} span {context} occurs {seen[entry]} times in tracked {path}, "
                f"not {expected}",
                file=sys.stderr,
            )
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
