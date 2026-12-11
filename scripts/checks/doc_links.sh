#!/usr/bin/env bash
# Markdown-link gate: every local link in the repository's Markdown names a path that exists and,
# into a Markdown file, a heading or explicit id that exists (scripts/checks/lib/doc_links.py holds
# the rules: GitHub slugs, duplicate-heading suffixes, root-relative changelog.d/ fragments).
#
# WHY A GATE AND NOT A MAKE TARGET. The checker used to be a Makefile target only, reached by
# nothing in CI or the pre-push selection, and it checked the path of `file.md#anchor` and dropped
# the anchor. Links to headings renamed or moved to another file passed, and it resolved changelog.d/
# fragments against changelog.d/ although they are folded into the root CHANGELOG.md, so a correct
# fragment link read as broken. Nobody saw either, because nothing ran it (bug 252).
#
# The controls below run the same checker on throwaway trees, so a checker that accepts everything,
# skips anchors, or resolves fragments against the wrong directory fails here before the real run.
#
# POINTERS, NOT RESTATEMENTS (R-0754 round 12). Prose that restated the launch premise and the
# write-loop theorem drifted from the Lean for four review rounds. The checker also refuses a line
# of Markdown or of a Lean module header that names one of those declarations (WATCHED in
# lib/doc_links.py) unless the line, its list, blockquote or comment markers stripped, is exactly an
# allow-listed pointer sentence (POINTERS), and a pointer whose Lean file, read lexically, does not
# declare what it cites in the cited namespace. The pointer controls below plant restatements and
# unresolved citations and check that each fails.
set -uo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib/gate_env.sh" || exit 2
ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
cd "$ROOT_DIR"
CHECK="scripts/checks/lib/doc_links.py"
[ -f "$CHECK" ] || { echo "FATAL: $CHECK missing" >&2; exit 2; }

PASS=0; FAIL=0; INCOMPLETE=0
ok(){ echo "  ok   $1"; PASS=$((PASS+1)); }
no(){ echo "  FAIL $1"; FAIL=$((FAIL+1)); }
inc(){ echo "  INCOMPLETE $1"; INCOMPLETE=$((INCOMPLETE+1)); }
TMP="$(mktemp -d)" || { echo "FATAL: mktemp failed" >&2; exit 2; }
trap 'rm -rf "$TMP"' EXIT
BOUNDED_PARENT="$TMP"
source "$ROOT_DIR/scripts/checks/lib/bounded.sh"

# tree NAME: a fresh control tree with a target document carrying the anchors the controls use.
tree() {
  rm -rf "${TMP:?}/$1"; mkdir -p "$TMP/$1/docs" "$TMP/$1/changelog.d"
  cat > "$TMP/$1/docs/TARGET.md" <<'EOF'
# Target

## Phase 9: the `ledger` & its *views*

## Repeated

## Repeated

## A literal _ and __init__ and **bold**

<a id="REF-3"></a>

`<a id="in-code"></a>`

<!--
## Commented out
-->

```
## Not a heading
```
EOF
  printf '# Readme\n' > "$TMP/$1/README.md"
}
# expect NAME RC PATTERN DESCRIPTION: the checker on tree NAME exits RC and prints PATTERN.
expect() {
  local out rc
  out="$(bounded_run -i /dev/null 30 -- python3 -I "$CHECK" --root "$TMP/$1" 2>&1)"; rc=$?
  if bounded_is_incomplete "$rc"; then inc "$4: the checker timed out twice"; return; fi
  if [ "$rc" -eq "$2" ] && grep -qE -- "$3" <<<"$out"; then ok "$4"
  else no "$4 (exit $rc, wanted $2 and /$3/): $(awk 'NR<=3' <<<"$out" | tr '\n' ' ')"; fi
}

echo "=== controls: the checker on throwaway trees ==="
tree good
cat > "$TMP/good/docs/LINKS.md" <<'EOF'
[slug](TARGET.md#phase-9-the-ledger--its-views) [dup](TARGET.md#repeated-1) [id](TARGET.md#REF-3)
[case](TARGET.md#Repeated) [self](#local) [up](../README.md) [root](/README.md)
## Local
```
[inside a fence](MISSING.md)
```
`[inside a span](MISSING.md)` and `a span that
[crosses a line](MISSING.md)`
[literal](TARGET.md#a-literal-_-and-init-and-bold)
EOF
printf '### Entry\n\nSee [the target](docs/TARGET.md#repeated), [readme](README.md) and [the next](#second-entry).\n' \
  > "$TMP/good/changelog.d/2099-01-01-control.md"
printf '### Second Entry\n\nBody.\n' > "$TMP/good/changelog.d/2099-01-02-other.md"
printf '# Changelog\n\n## Major Milestones\n\n### Old Entry\n' > "$TMP/good/CHANGELOG.md"
expect good 0 'DOC-LINKS: PASS' "positive control: slugs (literal underscore, emphasis), duplicate suffix, explicit id, code skipped, root-relative fragment links and a sibling fragment's heading pass"

tree anchor
printf '[gone](TARGET.md#phase-8-renamed)\n' > "$TMP/anchor/docs/LINKS.md"
expect anchor 1 'no anchor #phase-8-renamed in docs/TARGET.md' "a link to a missing heading fails"

tree dup
printf '[third](TARGET.md#repeated-2)\n' > "$TMP/dup/docs/LINKS.md"
expect dup 1 'no anchor #repeated-2' "a duplicate suffix past the last repeated heading fails"

tree fenced
printf '[fenced](TARGET.md#not-a-heading)\n' > "$TMP/fenced/docs/LINKS.md"
expect fenced 1 'no anchor #not-a-heading' "a heading inside a code fence is not an anchor"

tree commented
printf '[ghost](TARGET.md#commented-out)\n' > "$TMP/commented/docs/LINKS.md"
expect commented 1 'no anchor #commented-out' "a heading inside an HTML comment is not an anchor"

tree codeid
printf '[ghost](TARGET.md#in-code)\n' > "$TMP/codeid/docs/LINKS.md"
expect codeid 1 'no anchor #in-code' "an id written inside a code span is not an anchor"

tree badge
printf '[![badge](NOPE.svg)](TARGET.md)\n' > "$TMP/badge/docs/LINKS.md"
expect badge 1 'missing local link NOPE.svg' "an image inside a link's text is checked"

tree missing
printf '[gone](NOPE.md)\n' > "$TMP/missing/docs/LINKS.md"
expect missing 1 'missing local link NOPE.md' "a link to a missing file fails"

tree outside
printf '[rel](docs/TARGET.md)\n' > "$TMP/outside/docs/LINKS.md"
expect outside 1 'missing local link docs/TARGET.md' "outside changelog.d/ a link resolves against its own directory"

tree fragrel
printf '### Entry\n\n[as if nested](../docs/TARGET.md)\n' > "$TMP/fragrel/changelog.d/2099-01-01-control.md"
expect fragrel 1 'missing local link ../docs/TARGET.md' "a changelog.d/ fragment resolves against the root, not changelog.d/"

tree fraganchor
printf '### Entry\n\n[renamed](docs/TARGET.md#gone)\n' > "$TMP/fraganchor/changelog.d/2099-01-01-control.md"
expect fraganchor 1 'no anchor #gone in docs/TARGET.md' "a fragment's anchor is checked too"

# The root changelog and its fragments follow no heading format: a free-form fragment's link to a
# sibling fragment's heading resolves through the fold, and a misnamed fragment fails.
tree freeform
printf 'Prose first, no heading.\n\nSee [the sibling](#sibling-entry).\n' > "$TMP/freeform/changelog.d/2099-01-01-prose.md"
printf '# Sibling Entry\n\nBody.\n' > "$TMP/freeform/changelog.d/2099-01-02-sibling.md"
printf '# Changelog\n\n## Old Entry\n' > "$TMP/freeform/CHANGELOG.md"
expect freeform 0 'DOC-LINKS: PASS' "a free-form fragment's link to a sibling fragment's heading resolves through the fold"

tree misnamed
printf '# Changelog\n' > "$TMP/misnamed/CHANGELOG.md"
printf 'Notes.\n' > "$TMP/misnamed/changelog.d/notes.md"
expect misnamed 1 'FAIL changelog.d/notes.md: a fragment is named YYYY-MM-DD-<slug>.md' \
  "a misnamed changelog fragment fails even when no link reaches the changelog"
# The whole name must match: a newline after .md ends the name in a line-anchored match.
tree newline
printf '# Changelog\n' > "$TMP/newline/CHANGELOG.md"
printf 'Notes.\n' > "$TMP/newline/changelog.d/2099-01-01-control.md
"
expect newline 1 'FAIL changelog.d/2099-01-01-control\.md\\n: a fragment is named YYYY-MM-DD-<slug>\.md' \
  "a fragment name with a trailing newline after .md fails"

# pointers NAME: a tree whose Lean files declare what the pointers cite.
pointers() {
  tree "$1"
  mkdir -p "$TMP/$1/Concrete/NativeImage"
  printf 'namespace Concrete.NativeImage.Arm64Run\ndef StderrReady : Prop := True\nend Concrete.NativeImage.Arm64Run\n' \
    > "$TMP/$1/Concrete/NativeImage/Arm64Run.lean"
  printf 'def c := "P_stderr_exit"\n' > "$TMP/$1/Concrete/PremiseCatalog.lean"
}
PREMISE='The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.'
pointers pointer
printf -- '- %s\n> 1. %s\n' "$PREMISE" "$PREMISE" > "$TMP/pointer/docs/LINKS.md"
printf '/-!\n# Header\n\n%s\n-/\n/-- `StderrReady` in a declaration docstring is not scanned. -/\ndef x := 0\n' \
  "$PREMISE" > "$TMP/pointer/Concrete/Header.lean"
expect pointer 0 'DOC-LINKS: PASS' \
  "positive control: the premise pointer as a list item, in a blockquote and in a Lean module header passes"

pointers restate
printf -- '- %s\n`Arm64Run.StderrReady` excludes `SIGPIPE` after a delivered prefix.\n' "$PREMISE" \
  > "$TMP/restate/docs/LINKS.md"
expect restate 1 'LINKS.md:2: names StderrReady on a line that is not exactly an allow-listed pointer sentence' \
  "a planted restatement citing the premise as a code reference fails"

pointers plain
printf 'Under P_stderr_exit every write returns.\n' > "$TMP/plain/docs/LINKS.md"
expect plain 1 'LINKS.md:1: names P_stderr_exit on a line' "a planted restatement naming the catalog id in plain text fails"

pointers tail
printf '%s It also excludes `EAGAIN` (`StderrReady`).\n' "$PREMISE" > "$TMP/tail/docs/LINKS.md"
expect tail 1 'LINKS.md:1: names StderrReady on a line' "a restatement appended to a pointer on its line fails"

# The appended sentence refers back to the premise without naming it: the whole line must be the pointer.
pointers appended
printf '%s Every write returns.\n' "$PREMISE" > "$TMP/appended/docs/LINKS.md"
expect appended 1 'LINKS.md:1: names StderrReady on a line' \
  "an appended sentence that does not name the premise fails on the pointer's line"

pointers prepended
printf 'Every write returns. %s\n' "$PREMISE" > "$TMP/prepended/docs/LINKS.md"
expect prepended 1 'LINKS.md:1: names StderrReady on a line' "a sentence before a pointer on its line fails"

pointers header
printf '/-!\n# Header\n\n`Arm64Run.FailedWrite` holds of every failed `write`.\n-/\n' \
  > "$TMP/header/Concrete/Header.lean"
expect header 1 'Header.lean:4: names FailedWrite on a line' "a planted restatement in a Lean module header fails"

pointers split
printf 'The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in\nits documentation.\n' \
  > "$TMP/split/docs/LINKS.md"
expect split 1 'LINKS.md:1: names StderrReady on a line' "a pointer broken across two lines fails"

pointers unresolved
printf 'def Other : Prop := True\n' > "$TMP/unresolved/Concrete/NativeImage/Arm64Run.lean"
printf -- '- %s\n' "$PREMISE" > "$TMP/unresolved/docs/LINKS.md"
expect unresolved 1 'cites StderrReady, which Concrete/NativeImage/Arm64Run.lean does not declare' \
  "a pointer whose Lean file does not declare what it cites fails"

pointers othernamespace
printf 'namespace Concrete.NativeImage.Other\ndef StderrReady : Prop := True\nend Concrete.NativeImage.Other\n' \
  > "$TMP/othernamespace/Concrete/NativeImage/Arm64Run.lean"
printf -- '- %s\n' "$PREMISE" > "$TMP/othernamespace/docs/LINKS.md"
expect othernamespace 1 'cites StderrReady, which Concrete/NativeImage/Arm64Run.lean does not declare in Concrete.NativeImage.Arm64Run' \
  "a pointer whose declaration sits in another namespace fails"

pointers commentedout
printf 'namespace Concrete.NativeImage.Arm64Run\n/-\ndef StderrReady : Prop := True\n-/\nend Concrete.NativeImage.Arm64Run\n' \
  > "$TMP/commentedout/Concrete/NativeImage/Arm64Run.lean"
printf -- '- %s\n' "$PREMISE" > "$TMP/commentedout/docs/LINKS.md"
expect commentedout 1 'cites StderrReady, which Concrete/NativeImage/Arm64Run.lean does not declare' \
  "a pointer whose declaration is only inside a block comment fails"

pointers idcomment
printf -- '-- def c := "P_stderr_exit"\n' > "$TMP/idcomment/Concrete/PremiseCatalog.lean"
printf -- '- %s\n' "$PREMISE" > "$TMP/idcomment/docs/LINKS.md"
expect idcomment 1 'cites P_stderr_exit, which Concrete/PremiseCatalog.lean does not declare in a string literal' \
  "a catalog id held only inside a comment fails"

echo "=== the repository ==="
out="$(bounded_run -i /dev/null 60 -- python3 -I "$CHECK" 2>&1)"; rc=$?
if bounded_is_incomplete "$rc"; then inc "the repository run timed out twice"
elif [ "$rc" -eq 0 ]; then ok "$(grep -m1 'DOC-LINKS' <<<"$out")"
else
  grep '^FAIL' <<<"$out"
  no "$(grep -m1 'DOC-LINKS' <<<"$out" || echo "the checker exited $rc")"
fi

bounded_summary
echo ""
echo "DOC-LINKS-GATE: PASS=$PASS FAIL=$FAIL INCOMPLETE=$INCOMPLETE"
[ "$FAIL" -eq 0 ] && [ "$INCOMPLETE" -eq 0 ]
