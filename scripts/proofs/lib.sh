#!/usr/bin/env bash
# Shared by the proof-integrity checks (scripts/proofs/*.sh). Sourced after gate_env.sh.
#
# These checks need Lean, which the gate shell does not carry: CI takes it from elan (lean-action),
# and a check started without `lake` on PATH refuses (exit 2), never passes. Each check reads the
# three libraries' built environments, so each first builds all three (a no-op when the
# build is current): `lake env lean` would otherwise read whatever .olean files are there, stale
# ones included, and judge a library other than the sources.
#
#   population MODE [CONTROL-FILE]  prints scripts/proofs/theorems.lean's view in MODE. With a
#                                   CONTROL-FILE, the enumerator runs on a temporary copy with that
#                                   file's declarations inserted at its marker (negative controls).
#   spec_modules                    every module the ConcreteSpec sources declare (from file paths).
#   PROOF_PKG=ConcreteChecks population …  the same on a copy of the enumerator that imports every
#                                   ConcreteChecks module (checks_enumerator).

PROOFS_DIR="$ROOT_DIR/scripts/proofs"
ENUMERATOR="$PROOFS_DIR/theorems.lean"
STANDARD_AXIOMS="Classical.choice Quot.sound propext"
PASS=0; FAIL=0
ok(){ echo "  ok   $1"; PASS=$((PASS+1)); }
no(){ echo "  FAIL $1"; FAIL=$((FAIL+1)); }
finish(){ echo "$CHECK_NAME: PASS=$PASS FAIL=$FAIL"; [ "$FAIL" = 0 ] && exit 0 || exit 1; }
TMP="$(mktemp -d)" || { echo "FATAL: mktemp failed" >&2; exit 2; }
# The enumerator's environment selectors, given per call by the checks that use them, never
# inherited: an ambient PROOF_EXPORT_ROOT would render another module's declarations, an ambient
# PROOF_MODULE_DIR would put another directory on the enumerator's search path.
unset PROOF_EXPORT_ROOT PROOF_MODULE_DIR
trap 'rm -rf "$TMP"' EXIT
export LC_ALL=C

if [ -n "${PROOF_PROJECT_PIN:-}" ]; then
  source "$PROOFS_DIR/project_toolchain.sh" || exit 2
  select_project_toolchain "$PROOF_PROJECT_PIN" || exit 2
else
  LAKE="$(type -P lake)" || { echo "error: $CHECK_NAME needs Lean's lake on PATH (elan)" >&2; exit 2; }
  PROOF_LEAN=lean
fi

source_modules() {
  { echo "$1.lean"; find "$1" -name '*.lean'; } | sed -E 's#\.lean$##; s#/#.#g' | sort -u
}
spec_modules() { source_modules ConcreteSpec; }
evidence_modules() { source_modules ConcreteSpecEvidence; }

"$LAKE" build ConcreteSpec ConcreteSpecEvidence Concrete > "$TMP/lake-build.log" 2>&1 \
  || { tail -20 "$TMP/lake-build.log" >&2; echo "error: $CHECK_NAME: lake build of specification, evidence and compiler failed" >&2; exit 2; }

MARKER='-- CONTROL DECLARATIONS (negative controls are inserted here, in a temporary copy only)'
[ "$(grep -cxF -- "$MARKER" "$ENUMERATOR")" = 1 ] \
  || { echo "error: $ENUMERATOR must carry the control marker line exactly once" >&2; exit 2; }

# Resolve the file's imports from the current Lake configuration and sources. Lean
# can fall back to its toolchain for core modules, but a retired library on the
# workspace search path must never satisfy an import missing from the setup.
run_enumerator() {
  local src=$1
  local setup
  setup=$(mktemp "$TMP/enumerator-setup.XXXXXX") || return 1
  "$LAKE" setup-file "$src" > "$setup" || return 1
  # PROOF_MODULE_DIR: a directory of modules elaborated outside the workspace (final_roots.lean's
  # reference and controls), the only search path besides the setup's.
  local path=(-u LEAN_PATH)
  [ -z "${PROOF_MODULE_DIR:-}" ] || path=(LEAN_PATH="$PROOF_MODULE_DIR")
  "$LAKE" env env "${path[@]}" PROOF_SETUP="$setup" "$PROOF_LEAN" --setup="$setup" "$src"
}

# checks_enumerator → a copy of the enumerator that also imports every ConcreteChecks source module,
# after building them: PROOF_PKG=ConcreteChecks reads its population from it (the library has no
# root module to import).
checks_enumerator() {
  local src="$TMP/checks-enumerator.lean"
  if [ ! -s "$src" ]; then
    "$LAKE" build ConcreteChecks.StageInterfaces > "$TMP/checks-build.log" 2>&1 \
      || { tail -20 "$TMP/checks-build.log" >&2; return 1; }
    find ConcreteChecks -name '*.lean' | sed -E 's#\.lean$##; s#/#.#g' | sort > "$TMP/checks-modules.txt" \
      && [ -s "$TMP/checks-modules.txt" ] && [ "$(grep -cx 'import Concrete' "$ENUMERATOR")" = 1 ] || return 1
    awk -v list="$TMP/checks-modules.txt" '{ print }
      $0 == "import Concrete" { while ((getline m < list) > 0) print "import " m }' "$ENUMERATOR" > "$src" || return 1
  fi
  echo "$src"
}

population() {
  local mode=$1
  local control=${2:-}
  local src=$ENUMERATOR
  if [ "${PROOF_PKG:-}" = ConcreteChecks ]; then src=$(checks_enumerator) || return 1; fi
  local base=$src
  if [ -n "$control" ]; then
    src="$TMP/control-$RANDOM-$RANDOM.lean"
    # The trust controls must elaborate deliberate sorry declarations to inspect their axioms.
    awk -v m="$MARKER" -v c="$control" '{ print } $0 == m {
      print "section\nset_option warningAsError false"; while ((getline l < c) > 0) print l; print "end"
    }' "$base" > "$src" || return 1
  fi
  PROOF_MODE=$mode run_enumerator "$src"
}

# closure_gap IMPORTED PACKAGE [SOURCES_OUT]: source modules absent from the environment or root.
closure_gap() {
  local pkg=$2
  local sources_out=${3:-"$TMP/closure-sources.txt"}
  if [ "$pkg" = SpecAndEvidence ]; then
    { spec_modules && evidence_modules; } | sort -u
  else
    source_modules "$pkg"
  fi > "$sources_out" || return 1
  sort -u "$1" > "$TMP/closure-imports.txt" || return 1
  comm -23 "$sources_out" "$TMP/closure-imports.txt"
}
