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


# ---- Quoted spans ------------------------------------------------------------------------------
# An inventory entry exempts a name only inside a real quoted span of its file, found by the
# grammar of the file's type. A file type without a grammar takes no entry.
#
# Markdown (.md): CommonMark 0.31 code spans, with GFM tables. Within one inline context a span
# opens at a maximal backtick run of length n and closes at the next maximal run of exactly n
# backticks; a run with no such closer is literal and scanning resumes after it. Outside spans
# a backslash escapes the next ASCII punctuation character, and raw HTML and autolinks are
# skipped (they bind before a span that would start inside them).
#
# The inline contexts (paragraphs, headings, table cells) depend on block structure, which this
# grammar does not reproduce. It relies on three facts instead. No inline context crosses a
# blank line, so the file splits into runs of non-blank lines. Every inline context within a run
# is a union of consecutive pieces, a piece being the text between line endings and pipes (GFM
# splits table cells at pipes). And when tokenizing the whole run yields exactly the spans of
# tokenizing each piece alone, with no raw HTML crossing a piece boundary, every opener either
# closes within its piece or has no closer anywhere later in the run, so every union of
# consecutive pieces yields those same spans. Such a run is stable and its spans are real
# whatever its block structure. An unstable run yields no spans. A run that may hold an HTML
# block yields none either (an HTML block renders its text, backticks included, as markup), and
# an HTML block of CommonMark types 1 to 5, which can hold blank lines, also silences each later
# run up to the one holding its end marker. Code blocks hold literal text, not spans: a run that
# may hold a fence or begins indented as code yields none, and a fence opener with no closer in
# its run silences each later run up to one holding a possible closer.
#
# TSV (.tsv): each tab-separated field of each line is one inline context with the same span
# rules (the ledgers write identifiers as Markdown code spans).

TICKS = re.compile(rb"`+")
PUNCTUATION = frozenset(b"!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~")
ATTRIBUTE = rb"""\s+[A-Za-z_:][A-Za-z0-9_.:-]*(?:\s*=\s*(?:[^\s"'=<>`]+|'[^']*'|"[^"]*"))?"""
INLINE_HTML = re.compile(
    rb"<[A-Za-z][A-Za-z0-9-]*(?:" + ATTRIBUTE + rb""")*\s*/?>"""
    rb"|</[A-Za-z][A-Za-z0-9-]*\s*>"
    rb"|<!-->|<!--->|<!--.*?-->"
    rb"|<\?.*?\?>"
    rb"|<![A-Za-z][^>]*>"
    rb"|<!\[CDATA\[.*?\]\]>"
    rb"|<[A-Za-z][A-Za-z0-9.+-]{1,31}:[^\x00-\x20<>]*>"
    rb"|<[A-Za-z0-9.!#$%&'*+/=?^_`{|}~-]+@[A-Za-z0-9](?:[A-Za-z0-9-]{0,61}[A-Za-z0-9])?"
    rb"(?:\.[A-Za-z0-9](?:[A-Za-z0-9-]{0,61}[A-Za-z0-9])?)*>",
    re.S,
)


def inline_tokens(text: bytes, begin: int, end: int) -> tuple[list[tuple[int, int]], list[tuple[int, int]]]:
    """The code spans (delimiters included) and raw HTML of the inline context text[begin:end]."""
    spans, html, i = [], [], begin
    while i < end:
        byte = text[i]
        if byte == 0x5C and i + 1 < end and text[i + 1] in PUNCTUATION:  # backslash escape
            i += 2
        elif byte == 0x3C and (tag := INLINE_HTML.match(text, i, end)):
            html.append(tag.span())
            i = tag.end()
        elif byte == 0x60:
            run = TICKS.match(text, i, end).end() - i
            closer = next((m for m in TICKS.finditer(text, i + run, end) if len(m.group()) == run), None)
            if closer:
                spans.append((i, closer.end()))
                i = closer.end()
            else:
                i += run
        else:
            i += 1
    return spans, html


def code_spans(text: bytes, begin: int, end: int) -> list[tuple[int, int]]:
    return inline_tokens(text, begin, end)[0]


PIECE = re.compile(rb"[^\n|]+")
BLANK_LINE = re.compile(rb"[ \t\r]*(?:\n|$)")
CONTAINERS = rb"[ \t>]*(?:(?:[-+*]|\d{1,9}[.)])[ \t>]*)*"  # any block quotation and list markers
HTML_START = re.compile(CONTAINERS + rb"<[A-Za-z/!?]")
HTML_RAW = re.compile(  # the start of an HTML block of types 1 to 5, and its end marker
    CONTAINERS + rb"<(?:(?P<raw>script|pre|style|textarea)(?:[ \t>]|$)|(?P<comment>!--)|(?P<pi>\?)"
    rb"|(?P<cdata>!\[CDATA\[)|(?P<decl>![A-Za-z]))",
    re.I,
)
FENCE = re.compile(CONTAINERS + rb"(`{3,}(?!.*`)|~{3,})")  # a backtick fence's info has no backtick
INDENTED_CODE = re.compile(rb"[ \t>]*?(?: {4}|\t)")
HTML_END = {"raw": re.compile(rb"</(?:script|pre|style|textarea)>", re.I), "comment": re.compile(rb"-->"),
            "pi": re.compile(rb"\?>"), "cdata": re.compile(rb"\]\]>"), "decl": re.compile(rb">")}


def closing(fence: bytes) -> re.Pattern:
    """A line that closes fence: the same fence character, at least as many, and nothing else."""
    return re.compile(CONTAINERS + re.escape(fence[:1]) + rb"{%d,}[ \t\r]*$" % len(fence))


def runs(text: bytes) -> list[tuple[int, int]]:
    """The maximal runs of non-blank lines of text, as (begin, end) without the final newline."""
    found, at, start = [], 0, None
    while at < len(text):
        newline = text.find(b"\n", at)
        stop = len(text) if newline < 0 else newline
        if BLANK_LINE.match(text, at):
            if start is not None:
                found.append((start, previous))
            start = None
        elif start is None:
            start = at
        previous, at = stop, stop + 1
    if start is not None:
        found.append((start, previous))
    return found


def markdown_spans(text: bytes) -> list[tuple[int, int]]:
    found = []
    fence: bytes | None = None  # the open fence, read as CommonMark fence openers and closers
    html_end: re.Pattern | None = None  # the end marker of an open HTML block of types 1 to 5
    for begin, end in runs(text):
        lines = text[begin:end].split(b"\n")
        silent = fence is not None or html_end is not None or INDENTED_CODE.match(lines[0]) is not None
        for line in lines:
            if html_end is not None:
                html_end = None if html_end.search(line) else html_end
            elif fence is not None:
                fence = None if closing(fence).match(line) else fence
            elif opener := FENCE.match(line):
                fence, silent = opener.group(1), True
            elif HTML_START.match(line):
                silent = True
                if (raw := HTML_RAW.match(line)) and not HTML_END[raw.lastgroup].search(line, raw.end()):
                    html_end = HTML_END[raw.lastgroup]
        if silent:
            continue
        spans, html = inline_tokens(text, begin, end)
        pieces = [span for piece in PIECE.finditer(text, begin, end) for span in code_spans(text, *piece.span())]
        if spans == pieces and not any(PIECE.fullmatch(text, *tag) is None for tag in html):
            found.extend(spans)
    return found


def tsv_spans(text: bytes) -> list[tuple[int, int]]:
    return [span for m in re.finditer(rb"[^\t\n]+", text) for span in code_spans(text, m.start(), m.end())]


GRAMMARS = {".md": markdown_spans, ".tsv": tsv_spans}


# (name, path) -> the span texts inside which that name is exempt in that file.
Quoted = dict[tuple[bytes, Path], set[bytes]]


def spans_of(path: Path, text: bytes) -> list[tuple[int, int]]:
    grammar = GRAMMARS.get(path.suffix)
    return grammar(text) if grammar else []


def unresolved(path: Path, text: bytes, allowed: set[bytes], quoted: Quoted) -> list[tuple[int, bytes]]:
    """(line, name) for each premise-like name in text that is not allowed, in order. A quoted
    name is exempt only inside a real span of its file whose exact text its entry lists."""
    exempt = spans_of(path, text) if any(key[1] == path for key in quoted) else []
    found = []
    for match in REFERENCE.finditer(text):
        name = match.group()
        if name in allowed:
            continue
        contexts = quoted.get((name, path), set())
        if not any(
            begin <= match.start() and match.end() <= end and text[begin:end] in contexts for begin, end in exempt
        ):
            found.append((text.count(b"\n", 0, match.start()) + 1, name))
    return found


def check_entry(path: Path, text: bytes, context: bytes) -> int:
    """The number of real spans of text whose exact text is context. Refuse the entry if the
    context also occurs anywhere that is not exactly one real span: across span boundaries,
    inside a larger span or outside any span."""
    real = [begin for begin, end in spans_of(path, text) if text[begin:end] == context]
    raw, at = [], text.find(context)
    while at >= 0:
        raw.append(at)
        at = text.find(context, at + 1)
    if raw != real:
        stray = sorted(set(raw) - set(real))
        lines = ", ".join(str(text.count(b"\n", 0, at) + 1) for at in stray)
        raise ValueError(
            f"quoted span {context.decode()} is not a whole {path.suffix} quoted span in {path} (line {lines})"
        )
    return len(real)


def main(catalog: Path) -> int:
    active, discharged, retired, composed = set(), set(), set(), set()
    quoted: Quoted = {}
    counts: dict[tuple[bytes, Path, bytes], int] = {}
    for line in catalog.read_bytes().splitlines():
        if line.startswith(b"quoted\t"):
            _, name, path, count, context = line.split(b"\t")
            entry = (name, Path(path.decode()), context)
            if entry[1].suffix not in GRAMMARS or not scanned(entry[1]):
                raise ValueError(f"a quoted name must exempt a scanned file with a quoted-span grammar, not {entry[1]}")
            # The entry is one whole span of its file's grammar and holds the name as a reference.
            whole = spans_of(entry[1], context) == [(0, len(context))]
            held = name in (m.group() for m in REFERENCE.finditer(context))
            if entry in counts or not REFERENCE.fullmatch(name) or not whole or not held:
                raise ValueError(f"invalid quoted name entry {line!r}")
            counts[entry] = int(count)
            if counts[entry] <= 0:
                raise ValueError(f"a quoted name needs a positive count: {line!r}")
            quoted.setdefault(entry[:2], set()).add(context)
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

    def names_in(path: Path, text: bytes) -> set[bytes]:
        return {name for _, name in unresolved(path, text, active, quoted)}

    for name in (b"P_print_scalar", b"P_toolchain[llvm]"):
        if names_in(Path("Concrete/Backend/LLVM.lean"), name):
            raise ValueError(f"reference control rejected {name.decode()}")
    # Check the qualified spelling as a whole and reject retired IDs in active files.
    for name in (b"P_" + b"toolchain[missing]", b"P_" + b"missing", b"P_" + b"parse"):
        if names_in(Path("Concrete/README.md"), name) != {name}:
            raise ValueError(f"reference control accepted {name.decode()}")
    # A quoted name resolves only inside its span and only in its file.
    for (name, path), contexts in quoted.items():
        for context in contexts:
            if names_in(path, b"x " + context + b" y"):
                raise ValueError(f"reference control rejected {context.decode()} in {path}")
            if names_in(Path("Concrete/README.md"), context) != {name}:
                raise ValueError(f"reference control accepted {name.decode()} outside its file")
            # Not inside a longer span, after an escaped delimiter, in a code block or an HTML block;
            # not where a backtick left open in a heading or table cell could pair across it.
            for wrapped in (
                b"``x " + context + b" y``",
                b"\\" + context,
                b"    " + context,
                b"```\n\n" + context + b"\n\n```",
                b"# x `\ny ` z " + context,
                b"| `x | " + context + b" |",
                b"<div>\n" + context,
            ):
                if path.suffix == ".md" and names_in(path, b"\n" + wrapped + b"\n") != {name}:
                    raise ValueError(f"reference control accepted {wrapped.decode()} in {path}")
        if names_in(path, b"x " + name + b" y") != {name}:
            raise ValueError(f"reference control accepted {name.decode()} outside its span")
    if not scanned(Path("RETENTION.tsv")) or scanned(Path("legacy/README.md")):
        raise ValueError("scan scope control failed")

    files = subprocess.check_output(["git", "ls-files", "-z"]).split(b"\0")
    tracked = {Path(filename.decode()) for filename in files if filename}
    # Refuse an entry whose span text occurs in its tracked file other than as whole real spans
    # (across a span boundary, inside a longer span, outside any span), before any scan.
    seen = dict.fromkeys(counts, 0)
    for entry in counts:
        if entry[1] in tracked:
            seen[entry] = check_entry(entry[1], entry[1].read_bytes(), entry[2])
    failed = False
    for path in sorted(tracked):
        if not scanned(path):
            continue
        allowed = active | discharged
        if historical(path):
            allowed |= retired
        if path == CATALOG:
            allowed |= names
        for number, name in unresolved(path, path.read_bytes(), allowed, quoted):
            print(f"{path}:{number}: unknown or retired premise {name.decode()}", file=sys.stderr)
            failed = True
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
