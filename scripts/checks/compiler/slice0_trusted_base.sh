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
# list a theorem's own axiom with its type (a control file declaring one); no Lean file the gate
# elaborates may import a library root (`Concrete`, `ConcreteChecks`), and the import check must flag
# one; the table check must reject a drifted table. The public facts command must print the same open trust boundaries. The
# theorem-chain gate (scripts/checks/compiler/theorem_chain.lean) checks every registered chain
# against its proof terms and rejects a dropped, reordered, assumed or weakened stage.
# The premise reference scan must accept registered bare and qualified IDs and a retired ID in
# historical material; reject an unknown ID, an unknown qualifier, a retired ID in an active file
# and a premise-shaped name in Lean, prose, a code span, a link destination or an archive TSV
# field (no quoting exempts it); ignore an untracked file; and refuse an obsolete quoted row.
#
# usage: slice0_trusted_base.sh [update]. Run inside the nix devshell, from the repository root;
# `update` rewrites the golden (review the diff before committing it).
set -euo pipefail
# shellcheck source=scripts/checks/lib/slice0_common.sh
source scripts/checks/lib/slice0_common.sh
golden=tests/golden/slice0_trusted_base.txt

# print_lean FILE OUT [OPTION...]: elaborate FILE (bounded, capped) with the given Lean options and
# write its stdout to OUT; fails (with the bounded diagnostics) when Lean fails, times out, or prints
# more than 1 MiB.
print_lean() {
  local rc=0
  local file=$1
  local out=$2
  shift 2
  local options=()
  [ "$#" = 0 ] || options=(-- "$@")
  bounded_run -i /dev/null 600 -- "${capped[@]}" lake lean "$file" "${options[@]}" >"$out.raw" 2>"$out.err" || rc=$?
  if [ "$rc" != 0 ]; then
    bounded_is_incomplete "$rc" && echo "slice0_trusted_base: $file: INCOMPLETE (timed out)" >&2
    head -c 20000 "$out.raw" "$out.err" >&2
    return 1
  fi
  cap_out <"$out.raw" >"$out"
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
# Keep native builds outside the environment that `lake lean` prepares for elaboration.
audit=.lake/spawn-audit/bin/audit-spawn
build trusted:audit-tool "native audit tool" "$work/audit-tool" bounded 600 \
  lake -d scripts/checks/compiler/spawn-audit --no-cache build audit-spawn
build trusted:audit-link "recorded development link" "$work/audit-build" bounded 600 "$audit" build concrete
build trusted:audit-run "development CLI audit" "$work/audit" bounded 600 "$audit" Main --controls
cat "$work/audit"
# The theorem-chain gate (R-0743 step 7d.1): each registered route and backend derives its theorem
# from an ordered witness of its registered stage theorems; it runs its own negative controls.
if ! print_lean scripts/checks/compiler/theorem_chain.lean "$work/chain" \
    -DwarningAsError=true -DautoImplicit=false; then
  echo "FAIL checking the registered theorem chain"; fail=1
else
  cat "$work/chain"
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
# Reference scan controls. Each runs the production scanner with the Lean-emitted inventory over
# a bounded scratch git checkout and requires exactly the exit status and output its case
# targets. No quoting, markup or file type exempts a premise-shaped name. The unknown and retired
# names are built at runtime so this script passes the scan itself.
mkdir -p "$work/ctl"
scanner="$root/scripts/checks/compiler/premise_references.py"
former=P_'get'                  # the spelling the historical records were paraphrased to avoid
unknown=P_'unregistered'
family=P_'toolchain[missing]'   # a known family with an unknown qualifier
retired=P_'parse'
new_repo() { # new_repo NAME: an empty scratch checkout
  mkdir -p "$work/ctl/repo-$1"
  git -C "$work/ctl/repo-$1" -c init.defaultBranch=main init -q
}
put() { # put NAME PATH LINE...: write PATH in NAME's checkout with the given lines and track it
  local dir="$work/ctl/repo-$1"
  local path=$2
  shift 2
  mkdir -p "$(dirname "$dir/$path")"
  printf '%s\n' "$@" >"$dir/$path"
  git -C "$dir" add -- "$path"
}
scan_case() { # scan_case NAME EXPECTED [CATALOG]: empty EXPECTED: the scan passes; otherwise it
  # exits 1 with EXPECTED as its whole diagnostic output
  local rc=0
  (cd "$work/ctl/repo-$1" && bounded 120 python3 -I "$scanner" "${3:-$work/catalog}") \
    >"$work/ctl/$1.out" 2>"$work/ctl/$1.err" || rc=$?
  if [ -z "$2" ]; then
    [ "$rc" = 0 ] && [ ! -s "$work/ctl/$1.err" ] && grep -q '^ok   catalog references' "$work/ctl/$1.out"
  else
    [ "$rc" = 1 ] && [ ! -s "$work/ctl/$1.out" ] && [ "$(cat "$work/ctl/$1.err")" = "$2" ]
  fi
}
control() { # control DESCRIPTION CASE...: CASE must hold
  local what=$1; shift
  if "$@"; then echo "ok   control: the reference scan $what"
  else echo "FAIL control: the reference scan does not $what"; cat "$work/ctl/$2.err"; fail=1; fi
}
unknown_at() { echo "$1: unknown or retired premise $2"; }
new_repo registered
put registered docs/q.md "assumes P_print" "and \`P_toolchain[llvm]\` per toolchain"
put registered docs/archive/old.md "the retired premise $retired"
control "accepts registered bare and qualified IDs and a retired ID in historical material" \
  scan_case registered ""
new_repo unknown
put unknown docs/q.md "assumes P_print" "and $unknown"
control "rejects an unknown bare ID" scan_case unknown "$(unknown_at docs/q.md:2 "$unknown")"
new_repo family
put family docs/q.md "assumes $family"
control "rejects a known family with an unknown qualifier" scan_case family "$(unknown_at docs/q.md:1 "$family")"
new_repo retired
put retired Concrete/Q.lean "-- assumes $retired"
control "rejects a retired ID in an active file" scan_case retired "$(unknown_at Concrete/Q.lean:1 "$retired")"
# The former historical spelling in each place an exemption once covered or a review hid it:
# Lean, Markdown prose, a real inline code span, the round-three link destination that shifts
# backtick pairing, and an archived TSV field. Each occurrence gets its own diagnostic.
new_repo former
put former Concrete/Q.lean "-- the free function $former"
put former docs/q.md "a free $former here" "a span \`fn $former(a: Int) -> Int\` here" \
  "[x](/a\`b) \`real\` assumes premise $former on \`Linux\`."
put former docs/archive/bugs/b.tsv "$(printf '239\tso a free `%s` answered `p.get()`\tfixed' "$former")"
control "rejects the former historical spelling in Lean, prose, a code span, a link repro and an archive TSV field" \
  scan_case former "$(unknown_at Concrete/Q.lean:1 "$former"; unknown_at docs/archive/bugs/b.tsv:1 "$former"
    unknown_at docs/q.md:1 "$former"; unknown_at docs/q.md:2 "$former"; unknown_at docs/q.md:3 "$former")"
new_repo untracked
put untracked docs/q.md "assumes P_print"
printf '%s\n' "assumes $unknown" >"$work/ctl/repo-untracked/docs/untracked.md"
control "ignores an untracked file" scan_case untracked ""
# An obsolete quoted-name row is invalid inventory, even beside the span it once exempted.
new_repo quoted
put quoted docs/q.md "a span \`$former\` here"
{ cat "$work/catalog"; printf 'quoted\t%s\tdocs/q.md\t1\t`%s`\n' "$former" "$former"; } >"$work/ctl/catalog-quoted"
control "refuses an obsolete quoted row as invalid inventory" scan_case quoted \
  "Concrete/PremiseCatalog.lean: invalid premise catalog inventory row b'quoted\\t$former\\tdocs/q.md\\t1\\t\`$former\`'" \
  "$work/ctl/catalog-quoted"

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
import Concrete.Premises
axiom slice0_control_axiom : 1 = 2
theorem slice0_control : 1 = 2 := slice0_control_axiom
open Lean Elab Command in
#eval show CommandElabM Unit from do
  for l in ← liftCoreM (Concrete.Premises.report [``slice0_control]) do IO.println l
EOF
# Every Lean file the gate elaborates imports the modules it reads, never a library root: on a cold
# runner `lake lean` first builds the file's whole import closure, and a root (`Concrete`,
# `ConcreteChecks`) is the whole library, the native-image checker included (the macOS runner timed
# out on it). The check must flag a root import.
imports_root() { grep -qxE 'import (Concrete|ConcreteChecks)[[:space:]]*' "$@"; }
printf 'import Lean.Elab.Command\nimport Concrete\n' >"$work/ctl/root.lean"
if ! imports_root "$work/ctl/root.lean"; then
  echo "FAIL control: the import check misses a library-root import"; fail=1
elif imports_root scripts/checks/compiler/slice0_trusted_base.lean scripts/checks/compiler/stage_coverage.lean \
    scripts/checks/compiler/theorem_chain.lean scripts/checks/compiler/slice0_premise_table.lean \
    scripts/checks/compiler/premise_catalog.lean "$work/ctl/axiom.lean"; then
  echo "FAIL control: a Lean file of the gate imports a library root"; fail=1
else echo "ok   control: no Lean file of the gate imports a library root"; fi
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
