#!/usr/bin/env bash
# Slice-0 trusted-base golden (PROVISIONAL, Concrete/README.md gate 9). The trusted base, printed
# by scripts/checks/compiler/slice0_trusted_base.lean: the premise registry
# Concrete/Premises.lean (the one list of open premises), each headline theorem's axioms and each
# axiom's type, followed by the Lean toolchain and every Lake pin, must equal
# tests/golden/slice0_trusted_base.txt byte for byte. A premise added, removed or reworded (id,
# trust class, what retires it, statement), a headline theorem gaining an axiom (sorryAx
# included), an axiom restated, or a toolchain or pin change fails until the golden is updated.
# The stage-interface trusted-base table is a generated view: it must equal the registry's rendering
# (scripts/checks/compiler/slice0_premise_table.lean).
#
# Controls: the comparison must reject the golden with a premise line removed, reworded, or with an
# extra axiom; the printer must fail on a Lean file that prints and then errors; the report must
# list a theorem's own axiom with its type (a control file declaring one); the table check must
# reject a drifted table. The public facts command must print the same open trust boundaries.
# The premise reference scan must accept a quoted-name span at its count in a tracked file and
# reject a new unquoted use of the spelling, an extra copy of the span, an untracked file, a
# removed span and an entry for a Lean file.
#
# usage: slice0_trusted_base.sh [update]. Run inside the nix devshell, from the repository root;
# `update` rewrites the golden (review the diff before committing it).
set -euo pipefail
# shellcheck source=scripts/checks/lib/slice0_common.sh
source scripts/checks/lib/slice0_common.sh
golden=tests/golden/slice0_trusted_base.txt

# print_lean FILE OUT: elaborate FILE (bounded, capped) and write its stdout to OUT; fails (with
# the bounded diagnostics) when Lean fails, times out, or prints more than 1 MiB.
print_lean() {
  local rc=0
  bounded_run -i /dev/null 600 -- "${capped[@]}" lake lean "$1" >"$2.raw" 2>"$2.err" || rc=$?
  if [ "$rc" != 0 ]; then
    bounded_is_incomplete "$rc" && echo "slice0_trusted_base: $1: INCOMPLETE (timed out)" >&2
    head -c 20000 "$2.raw" "$2.err" >&2
    return 1
  fi
  cap_out <"$2.raw" >"$2"
}

# current OUT: the whole trusted base into OUT; fails if any step fails.
current() {
  print_lean scripts/checks/compiler/slice0_trusted_base.lean "$1.lean" || return 1
  [ -s "$1.lean" ] || { echo "slice0_trusted_base: the printer printed nothing" >&2; return 1; }
  { cat "$1.lean"; printf 'lean-toolchain %s\n' "$(head -c 200 lean-toolchain)"; } >"$1" || return 1
  python3 -I -c 'import json,sys
for p in json.load(open(sys.argv[1]))["packages"]: print("pin", p["name"], p["rev"])' \
    lake-manifest.json | cap_out >>"$1" || return 1
}

if ! current "$work/current"; then
  echo "FAIL slice0_trusted_base: printing the trusted base failed"
  exit 1
fi
if [ "${1:-}" = update ]; then
  mkdir -p "$(dirname "$golden")"
  cp "$work/current" "$golden"
  echo "slice0_trusted_base: golden updated; review: git diff -- $golden"
  exit 0
fi

fail=0
if cmp -s "$golden" "$work/current"; then
  echo "ok   trusted base equals $golden"
else
  echo "FAIL trusted base differs from $golden (run with update after review):"
  diff "$golden" "$work/current" | head -c 20000 || true
  fail=1
fi

# The stage-interface table must match the Lean registry's generated projection.
table_rows() {
  awk '/^\| Premise \| Trust class \| Lean boundary \| Statement \| Retired by \| Image-validated receipt \|$/{h=1; next}
       h==1 && /^\|---\|---\|---\|---\|---\|---\|$/{h=2; next}
       h==2 && /^\|/{print; n++; next}
       h==2{exit}
       END{if (n == 0) exit 1}' "$1"
}
stage_interfaces=docs/compiler/STAGE_INTERFACES.md
if ! print_lean scripts/checks/compiler/stage_coverage.lean "$work/coverage"; then
  echo "FAIL checking registry stage coverage"; fail=1
else
  cat "$work/coverage"
fi
if ! print_lean scripts/checks/compiler/slice0_premise_table.lean "$work/rows"; then
  echo "FAIL printing the registry's table rows"; fail=1
elif table_rows "$stage_interfaces" >"$work/doc_rows" && cmp -s "$work/rows" "$work/doc_rows"; then
  echo "ok   stage-interface trusted-base table equals the registry"
else
  echo "FAIL stage-interface trusted-base table differs from the registry:"
  diff "$work/doc_rows" "$work/rows" | head -c 20000 || true
  fail=1
fi

# The public command and the golden must expose the same registry entries.
sed '/^theorem /,$d' "$work/current.lean" >"$work/facts.expected"
if bounded 1800 lake build concrete >"$work/concrete-build.log" 2>&1 &&
   bounded 120 "$root/.lake/build/bin/concrete" facts >"$work/facts" &&
   cmp -s "$work/facts.expected" "$work/facts"; then
  echo "ok   concrete facts reports the Lean trusted base"
else
  echo "FAIL concrete facts differs from the Lean trusted base"
  if [ -f "$work/facts" ]; then
    diff "$work/facts.expected" "$work/facts" | head -c 20000 || true
  else
    tail -n 200 "$work/concrete-build.log"
  fi
  fail=1
fi

# The catalog resolves declarations against Lean (including the CLI's private
# boundary) and supplies the identifier inventory for the tracked-source scan.
if ! print_lean scripts/checks/compiler/premise_catalog.lean "$work/catalog" ||
   ! bounded 120 python3 -I scripts/checks/compiler/premise_references.py "$work/catalog"; then
  echo "FAIL checking premise catalog locations or references"; fail=1
fi
# Quoted-name controls. Each runs the same scanner and catalog inventory, with the quoted
# entries replaced, over a scratch git checkout, and requires exactly the one diagnostic its
# case targets. (The name is split so this script does not quote it.)
mkdir -p "$work/ctl"
quoted=P_'get'
scanner="$root/scripts/checks/compiler/premise_references.py"
grep -v "^quoted$(printf '\t')" "$work/catalog" >"$work/ctl/catalog-base"
span="\`fn $quoted()\`"
# quoted_case NAME PATH EXPECTED [git-add]: write the control catalog (one entry for PATH, one
# occurrence of the span ${entry:-$span}), run the scan in the scratch checkout, and require
# EXPECTED as its whole output (empty EXPECTED: the scan must pass).
quoted_case() {
  local dir="$work/ctl/repo-$1" rc=0
  { cat "$work/ctl/catalog-base"; printf 'quoted\t%s\t%s\t1\t%s\n' "$quoted" "$2" "${entry:-$span}"; } \
    >"$work/ctl/catalog-$1"
  [ "${4:-}" = git-add ] && git -C "$dir" add -- "$2"
  (cd "$dir" && bounded 120 python3 -I "$scanner" "$work/ctl/catalog-$1") \
    >"$work/ctl/$1.out" 2>"$work/ctl/$1.err" || rc=$?
  if [ -z "$3" ]; then
    [ "$rc" = 0 ] && [ ! -s "$work/ctl/$1.err" ]
  else
    [ "$rc" = 1 ] && [ ! -s "$work/ctl/$1.out" ] && [ "$(cat "$work/ctl/$1.err")" = "$3" ]
  fi
}
new_repo() { # new_repo NAME LINE...: a scratch checkout holding docs/q.md with the given lines
  local dir="$work/ctl/repo-$1"
  mkdir -p "$dir/docs" "$dir/scripts"
  git -C "$dir" -c init.defaultBranch=main init -q
  shift
  printf '%s\n' "$@" >"$dir/docs/q.md"
}
control() { # control DESCRIPTION CASE...: CASE must hold
  local what=$1; shift
  if "$@"; then echo "ok   control: the reference scan $what"
  else echo "FAIL control: the reference scan does not $what"; cat "$work/ctl/$2.err"; fail=1; fi
}
stale() { echo "Concrete/PremiseCatalog.lean: quoted name $quoted span $span occurs $1 times in tracked docs/q.md, not 1"; }
new_repo pass "a quoted $span here"
control "accepts a tracked span at its count" quoted_case pass docs/q.md "" git-add
new_repo unquoted "a quoted $span here" "the premise $quoted is assumed"
control "rejects a new unquoted use of an inventoried spelling in its file" \
  quoted_case unquoted docs/q.md "docs/q.md:2: unknown or retired premise $quoted" git-add
new_repo extra "a quoted $span here" "and again $span"
control "rejects an occurrence of the span beyond its count" quoted_case extra docs/q.md "$(stale 2)" git-add
new_repo untracked "a quoted $span here"
control "rejects an entry whose file is untracked" quoted_case untracked docs/q.md "$(stale 0)"
new_repo removed "the span was edited away"
control "rejects an entry whose span no longer occurs" quoted_case removed docs/q.md "$(stale 0)" git-add
new_repo sameline "a quoted $span and the premise $quoted on one line"
control "rejects an unquoted use beside its real span on the same line" \
  quoted_case sameline docs/q.md "docs/q.md:1: unknown or retired premise $quoted" git-add
# Codex's case: the entry pairs the closing delimiter of one code span with the opening
# delimiter of the next, so its text occurs once, at its count, but is no code span.
new_repo crosses "The \`checker\` assumes premise $quoted on \`Linux\`."
entry="\` assumes premise $quoted on \`" control "refuses an entry whose text crosses code span boundaries" \
  quoted_case crosses docs/q.md "Concrete/PremiseCatalog.lean: quoted span \` assumes premise $quoted on \` is not a whole .md quoted span in docs/q.md (line 1)" git-add
new_repo inner "a longer span \`\`x $span y\`\` here"
control "refuses an entry whose text lies inside a longer code span" quoted_case inner docs/q.md \
  "Concrete/PremiseCatalog.lean: quoted span $span is not a whole .md quoted span in docs/q.md (line 1)" git-add
for suffix in lean py; do
  new_repo "$suffix" "a quoted $span here"
  cp "$work/ctl/repo-$suffix/docs/q.md" "$work/ctl/repo-$suffix/scripts/q.$suffix"
  control "refuses an entry for a .$suffix file, which has no quoted-span grammar" quoted_case "$suffix" "scripts/q.$suffix" \
    "Concrete/PremiseCatalog.lean: a quoted name must exempt a scanned file with a quoted-span grammar, not scripts/q.$suffix" git-add
done

# Controls.
differs() { # differs NAME FILE: FILE must not equal the current trusted base
  if cmp -s "$2" "$work/current"; then echo "FAIL control: comparison accepts $1"; fail=1
  else echo "ok   control: comparison rejects $1"; fi
}
sed '1d' "$work/current" >"$work/c1"; differs "a premise removed" "$work/c1"
sed '1s/$/ (reworded)/' "$work/current" >"$work/c2"; differs "a premise reworded" "$work/c2"
# POSIX awk, not GNU sed's `0,/re/` range (BSD sed has none): the first theorem line gains an axiom.
awk '!done && /^theorem / { $0 = $0 ", sorryAx"; done = 1 } { print }' "$work/current" >"$work/c3"
differs "an extra axiom" "$work/c3"
mkdir -p "$work/ctl"
printf '#eval IO.println "premise"\n#eval (throw (IO.userError "control") : IO Unit)\n' >"$work/ctl/fails.lean"
if print_lean "$work/ctl/fails.lean" "$work/ctl/fails.out" 2>/dev/null; then
  echo "FAIL control: the printer accepts a Lean file that errors"; fail=1
else echo "ok   control: the printer fails on a Lean file that errors"; fi
cat >"$work/ctl/axiom.lean" <<'EOF'
import Lean.Elab.Command
import Concrete
axiom slice0_control_axiom : 1 = 2
theorem slice0_control : 1 = 2 := slice0_control_axiom
open Lean Elab Command in
#eval show CommandElabM Unit from do
  for l in ← liftCoreM (Concrete.Premises.report [``slice0_control]) do IO.println l
EOF
if print_lean "$work/ctl/axiom.lean" "$work/ctl/axiom.out" &&
   grep -qx 'theorem slice0_control axioms: slice0_control_axiom' "$work/ctl/axiom.out" &&
   grep -qx 'axiom slice0_control_axiom : 1 = 2' "$work/ctl/axiom.out"; then
  echo "ok   control: the report lists a theorem's axiom with its type"
else echo "FAIL control: the report misses a theorem's axiom: $(head -c 2000 "$work/ctl/axiom.out" 2>/dev/null)"; fail=1; fi

sed 's/^| `P_rt` | implementation | /| `P_rt` | toolchain | /' "$stage_interfaces" >"$work/ctl/table"
if table_rows "$work/ctl/table" >"$work/ctl/rows" && cmp -s "$work/rows" "$work/ctl/rows"; then
  echo "FAIL control: the table check accepts a drifted table"; fail=1
else echo "ok   control: the table check rejects a drifted table"; fi

[ "$fail" = 0 ] && echo "PASS slice0_trusted_base" || { echo "FAIL slice0_trusted_base"; exit 1; }
