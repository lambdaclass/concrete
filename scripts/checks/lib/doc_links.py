#!/usr/bin/env python3
"""Every local Markdown link names a path that exists and, into Markdown, a heading that exists.

Usage: doc_links.py [--root DIR]
  --root  the tree to check (default: this repository); a test seam for the gate's controls

A LINK is an inline `[text](target)` / `![alt](target)` or a reference definition `[id]: target`,
outside fenced code and code spans (GitHub renders neither as a link). External targets
(http:, https:, mailto:, Zola's `@/`) are not checked.

THE PATH. A target resolves against the directory of the file that holds it, with two exceptions
that resolve against the repository root: a target with a leading `/` (GitHub reads it that way),
and any target in a changelog.d/ fragment, because fragments are folded verbatim into the root
CHANGELOG.md when a release is cut and their links are written for that place.

THE ANCHOR. `#frag` (same file) or `path.md#frag` must name an anchor of that Markdown file:
  - a heading's GitHub slug: the heading's rendered text, lowercased, every character that is not a
    letter, mark, digit, space, hyphen or underscore removed, each space turned into a hyphen; the
    second heading with one slug gets `-1`, the third `-2` (github-slugger, which GitHub uses);
  - an explicit HTML id (`<a id="REF-3"></a>`, `name=` too), matched exactly.
Into CHANGELOG.md, and from a fragment to its own `#frag`, the anchors are those of the pending
fragments (newest first: by date, then by slug) followed by CHANGELOG.md, as a fold would publish them.
Every file in changelog.d/ except its README.md must be named YYYY-MM-DD-<slug>.md, checked on
every run whether or not a link reaches the changelog.
HTML comments, fenced code and code spans hold no headings, ids or links.
A heading slug is compared case-insensitively (GitHub lowercases the fragment before its lookup);
a fragment is URL-decoded first. An anchor into a file that is not Markdown (`Foo.lean#L10`) or into
a directory is not checked: GitHub's line anchors are not headings.

POINTERS, NOT RESTATEMENTS (R-0754). The declarations in WATCHED (the launch premise of the
aarch64-linux image model, its catalog id, the write-loop theorem and its checks, the write-step
predicates) are each stated once, in their Lean documentation; prose that restated them drifted
from the Lean for four review rounds. So a line that names one of them, in a Markdown file or in a
Lean module header (`/-! ... -/`; declaration docstrings and `--` comments are not scanned), must
be exactly one of the POINTERS sentences once its formatting is stripped (`bare_line`: surrounding
whitespace, a Lean header's `/-!` and `-/`, blockquote `>` markers and one list marker); any other
text on the line, appended or prepended, fails. Each pointer cites a declaration as a code span
`Qualifier.name`, the qualifier being the last component of its namespace.

A pointer a scanned file uses must resolve, and "resolve" means a lexical check, not Lean's name
resolution (the build is what proves the cited names exist): the Lean file WATCHED names, read with
its comments and string literals removed (`lean_code`), has a declaration of the name at a point
where the open `namespace` blocks spell the namespace WATCHED gives (`declared_names`); for the
catalog id, the file holds it as a string literal outside comments.
"""

import argparse
import html
import re
import subprocess
import sys
import unicodedata
from pathlib import Path
from urllib.parse import unquote

DEFAULT_ROOT = Path(__file__).resolve().parents[3]
SKIP_PARTS = {".git", ".lake", ".cache", "node_modules"}
FRAGMENT_DIRS = ("changelog.d",)  # folded into the root CHANGELOG.md, so root-relative
INLINE = re.compile(r"!?\[(?:[^\[\]]|\[[^\[\]]*\])*\]\(\s*(<[^>\n]*>|[^)\s]+)(?:\s+[\"'(][^)\n]*)?\)")
IMAGE = re.compile(r"!\[[^\[\]]*\]\(\s*(<[^>\n]*>|[^)\s]+)(?:\s+[\"'(][^)\n]*)?\)")
REFDEF = re.compile(r"^ {0,3}\[[^\]\n]+\]:\s*(<[^>\n]*>|\S+)", re.MULTILINE)
EXTERNAL = re.compile(r"^(?:[a-zA-Z][a-zA-Z0-9+.-]*:|@/|//)")
FENCE = re.compile(r"^ {0,3}(`{3,}|~{3,})")
ATX = re.compile(r"^ {0,3}(#{1,6})(?:[ \t]+(.*?))?(?:[ \t]+#+)?[ \t]*$")
SETEXT = re.compile(r"^ {0,3}(=+|-+)[ \t]*$")
HTML_ID = re.compile(r"<[a-zA-Z][^>]*?\s(?:id|name)\s*=\s*[\"']([^\"']+)[\"']")
# A code span: a backtick run, then the same run again, never across a blank line (a paragraph ends).
CODE_SPAN = re.compile(r"(?<!`)(`+)(?!`)((?:(?!\n[ \t]*\n).)+?)(?<!`)\1(?!`)", re.DOTALL)
COMMENT = re.compile(r"<!--.*?-->", re.DOTALL)
LEAN_HEADER = re.compile(r"/-!.*?-/", re.DOTALL)

# name: (Lean file, the namespace that declares it, whether it is a catalog id string). A pointer
# cites a declaration with the namespace's last component as its qualifier.
RUN, WRITE_ALL = "Concrete.NativeImage.Arm64Run", "Concrete.NativeImage.Arm64WriteAll"
WATCHED = {
    "StderrReady": ("Concrete/NativeImage/Arm64Run.lean", RUN, False),
    "ShortWrite": ("Concrete/NativeImage/Arm64Run.lean", RUN, False),
    "FailedWrite": ("Concrete/NativeImage/Arm64Run.lean", RUN, False),
    "writeAllCall": ("Concrete/NativeImage/Arm64WriteAll.lean", WRITE_ALL, False),
    "writeAllCall_sound": ("Concrete/NativeImage/Arm64WriteAll.lean", WRITE_ALL, False),
    "callsWriteAll": ("Concrete/NativeImage/Arm64WriteAll.lean", WRITE_ALL, False),
    "ReadyVia": ("ConcreteChecks/NativeImage/RunControls.lean", "ConcreteChecks.NativeImage.RunControls",
                 False),
    "P_stderr_exit": ("Concrete/PremiseCatalog.lean", None, True),
}
# A Lean identifier character: a watched name is a whole identifier component (`FailedWrite.ret`
# names `FailedWrite`; `llvm_writeAll` and `callsWriteAll_step` name none).
WATCH = re.compile(r"(?<![A-Za-z0-9_'!?])(" + "|".join(sorted(WATCHED, key=len, reverse=True))
                   + r")(?![A-Za-z0-9_'!?])")
POINTERS = (
    "The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its"
    " documentation.",
    "The trap claim is conditional on the launch premise `Arm64Run.StderrReady` (catalog id"
    " `P_stderr_exit`), stated only in its documentation.",
    "The write loop's theorem is `Arm64WriteAll.writeAllCall_sound`, stated with its premises in its"
    " documentation.",
    "The entry of `write_all` is the target of the `bl` that `Arm64WriteAll.callsWriteAll` checks,"
    " stated in its documentation.",
    "The write steps `Arm64Run.ShortWrite` and `Arm64Run.FailedWrite` are stated in their"
    " documentation.",
    "The step predicate of a `RunControls.ReadyVia` control is in its statement.",
    # The trust report's premise line, generated from Concrete/TrustReport.lean (`pointerPremises`)
    # and checked equal to it by scripts/checks/compiler/trust_report.lean.
    "Continuing environment premise: `P_stderr_exit` (environment) stated in the catalog and at"
    " `Arm64Run.StderrReady`.",
    # The trusted-base table row, generated from Concrete/PremiseCatalog.lean and checked equal to
    # it by scripts/checks/compiler/slice0_trusted_base.sh.
    "| `P_stderr_exit` | environment | Concrete.ImageTheorem.RunReady;"
    " Concrete.NativeImage.Arm64Run.StderrReady | the stderrAndExitAvailable conjunct of"
    " Concrete.ImageTheorem.RunReady, the selected native models' predicate on the exact image and"
    " launch environment; separately, Concrete.NativeImage.Arm64Run.StderrReady, a page-size-indexed"
    " predicate on pairs of aarch64-linux machine states stated only in its documentation, restricts"
    " the executions that the aarch64-linux model's run controls stated with Runs, EveryReadyRun,"
    " ReadyPossible, ReadyStuck or ReadyVia in ConcreteChecks.NativeImage.RunControls quantify over or"
    " exhibit, not those of its controls stated with Possible or PossibleVia (the SIGPIPE and errno"
    " outcomes, over unrestricted steps); connecting the two is planned (R-0754), not"
    " implemented: Concrete.ImageTheorem.nativeReference has no aarch64-linux entry |"
    " Continuing environment premise | open on image-validated receipts |",
)


def _spaces(m):
    """The match with every character but a newline turned into a space (offsets and lines kept)."""
    return re.sub(r"[^\n]", " ", m.group(0))


def blank_blocks(text):
    """The text with fenced code blocks and HTML comments blanked: neither holds headings or links."""
    out, fence = [], None
    for line in text.split("\n"):
        m = FENCE.match(line)
        if fence is None and m:
            fence = (m.group(1)[0], len(m.group(1)))
            out.append(" " * len(line))
        elif fence is not None:
            if m and m.group(1)[0] == fence[0] and len(m.group(1)) >= fence[1] \
                    and not line.strip().strip(fence[0]):
                fence = None
            out.append(" " * len(line))
        else:
            out.append(line)
    return COMMENT.sub(_spaces, "\n".join(out))


def blank_code(text):
    """blank_blocks, and code spans blanked too (a span may cross lines within a paragraph)."""
    return CODE_SPAN.sub(_spaces, blank_blocks(text))


def _strip_emphasis(s):
    """Remove paired emphasis delimiters; an unpaired `_` or `*` is a literal character."""
    for pat in (r"(?<![^\W_])(__?)(?=\S)(.+?)(?<=\S)\1(?![^\W_])", r"(\*{1,3})(?=\S)(.+?)(?<=\S)\1"):
        while True:
            t = re.sub(pat, r"\2", s)
            if t == s:
                break
            s = t
    return s


def heading_text(raw):
    """The rendered text of a heading's inline Markdown (what GitHub slugs)."""
    parts, pos = [], 0
    for m in CODE_SPAN.finditer(raw):
        parts.append(("md", raw[pos:m.start()]))
        parts.append(("code", m.group(2).strip() if m.group(2).strip() else m.group(2)))
        pos = m.end()
    parts.append(("md", raw[pos:]))
    out = []
    for kind, s in parts:
        if kind == "md":
            s = re.sub(r"\\([!-/:-@\[-`{-~])", lambda e: "\x00%d\x00" % ord(e.group(1)), s)
            s = re.sub(r"!\[[^\]]*\]\([^)]*\)", "", s)
            s = re.sub(r"\[([^\]]*)\]\([^)]*\)", r"\1", s)
            s = re.sub(r"\[([^\]]*)\]\[[^\]]*\]", r"\1", s)
            s = re.sub(r"<[^>]+>", "", s)
            s = _strip_emphasis(s)
            s = html.unescape(s)
            s = re.sub(r"\x00(\d+)\x00", lambda e: chr(int(e.group(1))), s)
        out.append(s)
    return "".join(out).strip()


def slug(text):
    keep = []
    for ch in text.lower():
        cat = unicodedata.category(ch)
        if ch in "-_ " or cat[0] in "LMN":
            keep.append("-" if ch == " " else ch)
    return "".join(keep)


def anchors(text):
    """(heading slugs, explicit ids) of a Markdown file, as GitHub assigns them."""
    seen, slugs = {}, set()
    prev = ""
    for line in blank_blocks(text).split("\n"):
        m = ATX.match(line)
        heading = None
        if m:
            heading = m.group(2) or ""
        elif SETEXT.match(line) and prev.strip() and not re.match(r"^ {0,3}([-*+>|#]|\d+[.)])", prev) \
                and not SETEXT.match(prev):
            heading = prev.strip()
        if heading is not None:
            base = slug(heading_text(heading))
            s, n = base, seen.get(base, 0)
            while s in slugs:
                n += 1
                s = f"{base}-{n}"
            seen[base] = n
            slugs.add(s)
        prev = line if not m else ""
    ids = set(HTML_ID.findall(blank_code(text)))
    return slugs, ids


FRAGMENT_NAME = re.compile(r"(\d{4}-\d{2}-\d{2})-([a-z0-9][a-z0-9-]*)\.md")


def changelog_fragments(root):
    """The pending changelog fragments, newest first (descending date, then ascending slug), and
    the misnamed ones. Every file in the fragment directory except its README.md must be named
    YYYY-MM-DD-<slug>.md, whether or not any link reaches the folded changelog: the fold would
    otherwise skip it silently."""
    pending, misnamed = [], []
    directory = root / FRAGMENT_DIRS[0]
    for p in sorted(directory.iterdir()) if directory.is_dir() else []:
        if p.name == "README.md" or not p.is_file():
            continue
        m = FRAGMENT_NAME.fullmatch(p.name)  # the whole name: no trailing newline after .md
        if m:
            pending.append((m.group(1), m.group(2), p))
        else:
            misnamed.append(p.relative_to(root))
    pending.sort(key=lambda f: f[1])
    pending.sort(key=lambda f: f[0], reverse=True)
    return [p for _, _, p in pending], misnamed


def folded_changelog(root, pending):
    """CHANGELOG.md as it reads with the pending fragments folded in ahead of it, or None when the
    tree has no CHANGELOG.md."""
    path = root / "CHANGELOG.md"
    if not path.is_file():
        return None
    texts = [p.read_text(errors="replace").strip("\n") for p in pending]
    return "\n\n".join(texts + [path.read_text(errors="replace")])


def pointer_refs(pointer):
    """The (name, qualifier) of every watched name a pointer cites, or an error: each must be cited
    as a code span `Qualifier.name` (the generated table row, which renders the catalog's plain
    names, is exempt from the code-span form)."""
    if pointer.startswith("|"):
        return [(m.group(1), None) for m in WATCH.finditer(pointer)], None
    spans = [m.group(2) for m in CODE_SPAN.finditer(pointer)]
    bare = WATCH.search(CODE_SPAN.sub(_spaces, pointer))
    if bare:
        return [], f"names {bare.group(1)} outside a code span"
    refs = []
    for span in spans:
        for m in WATCH.finditer(span):
            name = m.group(1)
            _, namespace, is_id = WATCHED[name]
            want = name if is_id else f"{namespace.rsplit('.', 1)[-1]}.{name}"
            if span != want:
                return [], f"cites {name} as `{span}`, not `{want}`"
            refs.append((name, namespace))
    return refs, None


DECL = re.compile(r"^\s*(?:@\[[^\]]*\]\s*)?(?:(?:private|protected|noncomputable)\s+)*"
                  r"(?:def|theorem|structure|inductive|abbrev|class)\s+([A-Za-z_][A-Za-z0-9_'.]*)")
SCOPE = re.compile(r"^\s*(namespace|section|mutual|end)\b[ \t]*([A-Za-z_][A-Za-z0-9_'.]*)?")


def lean_code(text):
    """(code, strings): the Lean text with comments (`--` to the line's end, nested `/- -/`) and
    string literals blanked, newlines kept; and the contents of the string literals outside comments.
    A lexical approximation: character literals and raw strings are not recognized."""
    out, strings, i, n = [], [], 0, len(text)
    while i < n:
        if text.startswith("--", i):
            j = text.find("\n", i)
            j = n if j < 0 else j
        elif text.startswith("/-", i):
            depth, j = 1, i + 2
            while j < n and depth:
                if text.startswith("/-", j):
                    depth, j = depth + 1, j + 2
                elif text.startswith("-/", j):
                    depth, j = depth - 1, j + 2
                else:
                    j += 1
        elif text[i] == '"':
            j = i + 1
            while j < n and text[j] != '"':
                j += 2 if text[j] == "\\" else 1
            strings.append(text[i + 1:j])
            j = min(j + 1, n)
        else:
            out.append(text[i])
            i += 1
            continue
        out.append(re.sub(r"[^\n]", " ", text[i:j]))
        i = j
    return "".join(out), strings


def declared_names(code):
    """The full names `code` (comments and strings blanked) declares, from the open `namespace`
    blocks at each declaration; `section` and `mutual` open a scope that adds no namespace, `end`
    closes the innermost scope."""
    scopes, names = [], set()
    for line in code.split("\n"):
        m = SCOPE.match(line)
        if m and m.group(1) == "end":
            if scopes:
                scopes.pop()
        elif m:
            scopes.append(m.group(2) if m.group(1) == "namespace" and m.group(2) else "")
        d = DECL.match(line)
        if d:
            names.add(".".join([s for s in scopes if s] + [d.group(1)]))
    return names


def resolves(root, name):
    """Whether the Lean file WATCHED names declares `name` in its namespace (or, for a catalog id,
    holds it as a string literal), read lexically (`lean_code`)."""
    path, namespace, is_id = WATCHED[name]
    path = root / path
    if not path.is_file():
        return False
    code, strings = lean_code(path.read_text(errors="replace"))
    if is_id:
        return name in strings
    return f"{namespace}.{name}" in declared_names(code)


def bare_line(line):
    """A scanned line without its formatting: surrounding whitespace, a Lean module header's `/-!`
    and `-/`, blockquote `>` markers, and one list marker (`-`, `*`, `+`, `1.`, `1)`)."""
    s = line.strip()
    if s.startswith("/-!"):
        s = s[3:].strip()
    if s.endswith("-/"):
        s = s[:-2].strip()
    s = re.sub(r"^(?:>[ \t]*)+", "", s)
    return re.sub(r"^(?:[-*+]|\d{1,9}[.)])[ \t]+", "", s, count=1)


def restatements(root, md_files, lean_files):
    """Lines of Markdown files and Lean module headers that name a watched declaration and are not
    exactly an allow-listed pointer sentence (`bare_line`), and pointers used whose citations are
    malformed or unresolved."""
    failures, used = [], set()

    def scan(rel, lines):
        for line_no, line in lines:
            m = WATCH.search(line)
            if not m:
                continue
            bare = bare_line(line)
            if bare in POINTERS:
                used.add(POINTERS.index(bare))
                continue
            failures.append(f"{rel}:{line_no}: names {m.group(1)} on a line that is not exactly an"
                            " allow-listed pointer sentence (scripts/checks/lib/doc_links.py, POINTERS)")

    for path in md_files:
        text = path.read_text(errors="replace")
        scan(path.relative_to(root), enumerate(text.split("\n"), 1))
    for path in lean_files:
        text = path.read_text(errors="replace")
        lines = []
        for m in LEAN_HEADER.finditer(text):
            first = text.count("\n", 0, m.start()) + 1
            lines += list(enumerate(m.group(0).split("\n"), first))
        scan(path.relative_to(root), lines)
    for i in sorted(used):
        refs, err = pointer_refs(POINTERS[i])
        if err:
            failures.append(f"pointer {i + 1} {err}")
        for name, _ in refs:
            if not resolves(root, name):
                failures.append(f"pointer {i + 1} cites {name}, which {WATCHED[name][0]} does not"
                                f" declare in {WATCHED[name][1] or 'a string literal'}")
    return failures


def lean_files(root):
    """The Lean sources whose module headers are scanned: all but legacy/ and vendor/."""
    if (root / ".git").exists():
        r = subprocess.run(["git", "-C", str(root), "ls-files", "-z", "--cached", "--others",
                            "--exclude-standard", "--", "*.lean"], capture_output=True)
        if r.returncode == 0:
            names = [n for n in r.stdout.decode().split("\0") if n]
            return sorted(root / n for n in names if (root / n).is_file()
                          and not n.startswith(("legacy/", "vendor/")))
    return sorted(p for p in root.rglob("*.lean")
                  if not any(part in SKIP_PARTS | {"legacy", "vendor"}
                             for part in p.relative_to(root).parts))


def markdown_files(root):
    if (root / ".git").exists():
        r = subprocess.run(["git", "-C", str(root), "ls-files", "-z", "--cached", "--others",
                            "--exclude-standard", "--", "*.md"], capture_output=True)
        if r.returncode == 0:
            names = [n for n in r.stdout.decode().split("\0") if n]
            # legacy/ is frozen and was checked at the tag; its root-relative links point at the old root.
            return sorted(root / n for n in names if (root / n).is_file() and not n.startswith("legacy/"))
    return sorted(p for p in root.rglob("*.md")
                  if not any(part in SKIP_PARTS for part in p.relative_to(root).parts))


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("--root", type=Path, default=DEFAULT_ROOT)
    root = ap.parse_args().root.resolve()

    cache = {}
    changelog = (root / "CHANGELOG.md").resolve()
    pending, misnamed = changelog_fragments(root)

    def anchors_of(p):
        """The anchors a link into p lands on. CHANGELOG.md is read with the pending fragments folded
        in, since that is the document a fragment's link (or a link to the changelog) reaches."""
        if p not in cache:
            text = folded_changelog(root, pending) if p == changelog else None
            cache[p] = anchors(text if text is not None else p.read_text(errors="replace"))
        return cache[p]

    # Escape the name so a control character in it (a trailing newline) shows in the diagnostic.
    failures = [
        f"{str(rel).encode('unicode_escape').decode()}: a fragment is named YYYY-MM-DD-<slug>.md"
        for rel in misnamed
    ]
    md = markdown_files(root)
    failures += restatements(root, md, lean_files(root))
    links, frags = 0, 0
    for path in md:
        rel = path.relative_to(root)
        text = path.read_text(errors="replace")
        scan = blank_code(text)
        fragment = rel.parts[0] in FRAGMENT_DIRS and len(rel.parts) == 2 and rel.name != "README.md"
        base = root if fragment else path.parent
        # An image inside a link's text ([![badge](img)](target)) is a second link; key by position.
        found = {}
        for rx in (INLINE, IMAGE, REFDEF):
            for m in rx.finditer(scan):
                found.setdefault(m.start(1), m.group(1))
        for pos, target in sorted(found.items()):
            if target.startswith("<") and target.endswith(">"):
                target = target[1:-1]
            if EXTERNAL.match(target):
                continue
            local, _, frag = target.partition("#")
            local = unquote(local.split("?", 1)[0])
            line = text.count("\n", 0, pos) + 1
            if local.startswith("/"):  # GitHub reads a leading slash as the repository root
                dest = (root / local.lstrip("/")).resolve()
            elif local:
                dest = (base / local).resolve()
            else:  # same file; a fragment's own `#x` lands, once folded, in CHANGELOG.md
                dest = changelog if fragment and changelog.is_file() else path
            links += 1
            if local and not dest.exists():
                failures.append(f"{rel}:{line}: missing local link {target}")
                continue
            if not frag or not dest.is_file() or dest.suffix.lower() != ".md":
                continue
            frags += 1
            want = unquote(frag)
            slugs, ids = anchors_of(dest)
            if want in ids or want.lower() in slugs:
                continue
            where = dest.relative_to(root) if dest.is_relative_to(root) else dest
            failures.append(f"{rel}:{line}: no anchor #{want} in {where} (link {target})")

    for f in failures:
        print(f"FAIL {f}")
    if failures:
        print(f"DOC-LINKS: FAIL={len(failures)} CHECKED={links} ANCHORS={frags}")
        return 1
    print(f"DOC-LINKS: PASS CHECKED={links} ANCHORS={frags}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
