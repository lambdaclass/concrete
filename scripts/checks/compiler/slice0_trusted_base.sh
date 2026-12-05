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
# A quoted-name entry whose file no longer quotes it is stale inventory.
mkdir -p "$work/ctl"
# (The name is split so this script does not quote it.)
quoted=P_'get'
{ cat "$work/catalog"; echo "quoted $quoted docs/README.md"; } >"$work/ctl/catalog-stale"
if bounded 120 python3 -I scripts/checks/compiler/premise_references.py "$work/ctl/catalog-stale" \
    >"$work/ctl/stale.log" 2>&1 ||
   ! grep -Fqx "Concrete/PremiseCatalog.lean: quoted name $quoted no longer occurs in docs/README.md" \
    "$work/ctl/stale.log"; then
  echo "FAIL control: the reference scan accepts a stale quoted name"; fail=1
else echo "ok   control: the reference scan rejects a stale quoted name"; fi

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
