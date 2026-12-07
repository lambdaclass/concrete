#!/usr/bin/env bash
# Manifest-driven slice-0 test gate (Concrete/README.md gates 4 and 6).
# Hand-written BIR and accepted or unchecked source go through the LLVM path (clang) and the LCB path: the
# adapted body assembled by LCB in process (no text on the proved path), linked with the runtime
# entry, which LCB's command line assembles from QBE text. The manifest's bir: inventory must equal
# the emitter's list in both directions. CONCRETE_TEST_MANIFEST selects another manifest (controls).
# Each executable runs under bounded_run; its observation is its exit status (or "incomplete"),
# the exact bytes on descriptor 2, and descriptor 1, which must be empty. All three must equal the
# manifest expectation checked by the emitter (which writes the expected status and stderr bytes).
#
# Planted controls exercise typed observation mismatches, manifest inventory and exact byte
# comparison. The two native runtime controls exercise divergence and invalid result words.
# The dual-route harness (scripts/checks/compiler/dual_route_harness.sh) runs last; this gate is
# its only CI entry point.
# The emitter imports the narrow Concrete.Stages; every output it writes must equal the output of
# the same emitter under `import Concrete` (the library root), row by row.
#
# Shards (the CI Tests matrix, one job per platform and shard): `tests.sh gates` runs the builds
# and the standalone controls (rule registry through the lexer controls, import fidelity, stage
# interfaces, the CLI input and native split-build controls); `tests.sh rows` runs the manifest
# controls, every manifest row, the CLI publication and emitter-equality controls and the
# dual-route harness. The reserved-binder fixture comparison runs in `gates`, the manifest/emitter
# inventory check in `rows`. Both build the driver. With no argument (`all`) it runs both in one process.
# The two shards partition the gate: every check runs in exactly one of them.
set -euo pipefail
shard=${1:-all}
case "$shard" in
  all|gates|rows) ;;
  *) echo "usage: tests.sh [all|gates|rows]" >&2; exit 2 ;;
esac
# shellcheck source=scripts/checks/lib/slice0_common.sh
source scripts/checks/lib/slice0_common.sh
# shellcheck source=scripts/checks/lib/has_match.sh
source scripts/checks/lib/has_match.sh

# The trap row exercises exactly the expression masked by the reserved-binder refusal
# (gates shard).
fixture_dir=$(dirname "$test_manifest")
if [[ $shard != rows ]]; then
  sed 's/\bOption\b/number/g' "$fixture_dir/slice0/reserved_binder_trap.con" >"$work/legal-binder-trap.con"
  diff -u "$work/legal-binder-trap.con" "$fixture_dir/slice0/legal_binder_trap.con"
  echo "ok   reserved-binder trap fixture masks exactly the legal-binder expression"
fi

# Lake builds each control's imports from its header. For executable controls,
# Lean also needs the file as the argument to --run.
# Emit-only runs validate fixture expectations without building native executables.
if [[ ${CONCRETE_TEST_EMIT_ONLY:-0} != 1 ]]; then
  build "concrete driver" "$work/cli-build.log" bounded 1800 lake build concrete
fi
if [[ ${CONCRETE_TEST_EMIT_ONLY:-0} != 1 && $shard != rows ]]; then
  # The generator checks its mechanics before these cases enter the registered routes.
  fuzz_generator=scripts/checks/compiler/diff_fuzz/Slice0.lean
  build diff-fuzz-self-test "$work/diff-fuzz-self-test.log" bounded 60 \
    lake env lean -M 16000 --run "$fuzz_generator" self-test
  fuzz_cases="$work/diff-fuzz-cases"
  build diff-fuzz-generate "$work/diff-fuzz-generate.log" bounded 60 \
    lake env lean -M 16000 --run "$fuzz_generator" generate slice0-v2:20261207:0 103 "$fuzz_cases"

  fuzz_emit() {
    local index=$1
    shift
    local output="$work/diff-fuzz-output/$index"
    mkdir -p "$output"
    "${emitter[@]}" source "src/fuzz-$index.con" "$fuzz_cases/$index/source.con" "$output" "$target" "$@"
  }
  fuzz_reject() {
    local expected_status=$1
    shift
    local status=0
    fuzz_emit "$@" || status=$?
    if [[ $status != "$expected_status" ]]; then
      echo "FAIL diff-fuzz control: expected status $expected_status, got $status for $*" >&2
      return 1
    fi
  }

  fuzz_emit 10 exit 42
  fuzz_emit 11 llvm exit 42 lcb resource definitions 480 484
  fuzz_emit 12 llvm exit 42 lcb resource definitions 480 488
  fuzz_emit 13 llvm exit 42 lcb resource values 488 492
  fuzz_reject 15 12 llvm exit 42 lcb resource values 488 488

  fuzz_emit 14 source-literal-out-of-range
  fuzz_emit 15 scanner-digit-limit 1024
  fuzz_reject 13 14 scanner-digit-limit 1024
  fuzz_reject 13 15 source-literal-out-of-range

  fuzz_emit 45 exit 0
  fuzz_reject 10 45 exit 1
  fuzz_emit 37 pending-refusal 1 unsupported_form
  fuzz_emit 102 pending-refusal 1 syntax
  mkdir -p "$fuzz_cases/repaired-multiply" "$fuzz_cases/repaired-return"
  sed 's/ \* 1;$/;/' "$fuzz_cases/37/source.con" >"$fuzz_cases/repaired-multiply/source.con"
  sed 's/return v1 + v0$/&;/' "$fuzz_cases/102/source.con" >"$fuzz_cases/repaired-return/source.con"
  fuzz_emit repaired-multiply exit 7
  fuzz_emit repaired-return exit 3
  fuzz_reject 13 repaired-multiply pending-refusal 1 unsupported_form
  fuzz_reject 13 repaired-return pending-refusal 1 syntax
  echo "ok   differential corpus generator, scanner and LCB boundaries, and seeded mutations"

  # Exercise the standalone certificate before the census builds the full spec.
  build grammar-certificate "$work/grammar-certificate.log" bounded 240 \
    lake lean scripts/spec/grammar_certificate.lean -- --run scripts/spec/grammar_certificate.lean
  build rule-registry "$work/rule-registry.log" bounded 1800 \
    lake lean scripts/checks/compiler/rule_registry.lean
  echo "ok   slice-0 rule references and layout controls"
  build local-binders "$work/local-binders.log" bounded 120 \
    lake lean scripts/checks/compiler/local_binders.lean -- --run scripts/checks/compiler/local_binders.lean
  echo "ok   builtin type and trait binder refusals through lexing, parsing and elaboration"
  # Exercise one golden in independent process environments, with distinct cwd and TMPDIR.
  encoding_control="$root/scripts/checks/compiler/artifact_encoding.lean"
  for encoding_env in utc pacific; do
    encoding_dir="$work/artifact-$encoding_env"
    mkdir -p "$encoding_dir/tmp"
    cp "$root/lean-toolchain" "$encoding_dir/"
    if [[ $encoding_env == utc ]]; then
      encoding_tz=UTC0
    else
      encoding_tz=PST8
    fi
    build "artifact encoding ($encoding_env)" "$encoding_dir/vectors" bounded 120 \
      env "TMPDIR=$encoding_dir/tmp" "TZ=$encoding_tz" bash -c \
      'cd "$1" && exec lake -d "$2" lean "$3" -- --run "$3"' _ \
      "$encoding_dir" "$root" "$encoding_control"
  done
  test -s "$work/artifact-utc/vectors"
  cmp "$work/artifact-utc/vectors" "$work/artifact-pacific/vectors"
  echo "ok   canonical artifact bytes and SHA-256 goldens in two environments, payload substitutions"
  bash scripts/checks/compiler/f31_census.sh
  bash scripts/checks/compiler/import_fidelity.sh
  # Lake reuses each topic's checked olean. Allow for a cold native runner.
  stage_controls=(python3 -I "$root/scripts/checks/compiler/stage_controls.py")
  build stage-interface-controls "$work/stage-interface-controls.log" bounded 360 \
    "${stage_controls[@]}"
  # Use the real configuration for both the developer build and this CI gate.
  probe="$work/stage-interface-plant"
  mkdir -p "$probe/ConcreteChecks/StageInterfaces/Frontend" "$probe/.lake"
  cp lakefile.toml lake-manifest.json lean-toolchain "$probe/"
  ln -s "$root/.lake/packages" "$probe/.lake/packages"
  (
    cd "$probe"
    touch Concrete.lean ConcreteSpec.lean
    root_module=ConcreteChecks/StageInterfaces.lean
    good='example : (0 : Nat) = 0 := rfl'
    echo "$good" >"$root_module"
    nested=ConcreteChecks/StageInterfaces/Frontend/Planted
    placements=("$root_module" "$nested.lean" ConcreteChecks/Unlisted.lean)
    if [[ -f "$root/ConcreteChecks.lean" ]]; then
      echo "$good" >ConcreteChecks.lean
      placements+=(ConcreteChecks.lean)
    fi
    build stage-interface-plant-baseline "$work/plant-baseline.log" bounded 60 "${stage_controls[@]}"
    reject_false_control() {
      local module=$1
      local rc=0
      shift
      bounded 60 "$@" >"$work/plant.log" 2>&1 || rc=$?
      if [[ $rc != 1 ]] || ! has_match -F "$module:1:" <"$work/plant.log" ||
          ! has_match -F '0 = 1' <"$work/plant.log"; then
        cat "$work/plant.log" >&2
        echo "FAIL $*: expected a false equality in $module" >&2
        exit 1
      fi
    }
    # Change the cached root, then add fresh, unimported sources at two depths.
    for module in "${placements[@]}"; do
      echo 'example : (0 : Nat) = 1 := rfl' >"$module"
      reject_false_control "$module" lake build
      reject_false_control "$module" "${stage_controls[@]}"
      echo "$good" >"$module"
    done
    build stage-interface-plant-repaired "$work/plant-repaired.log" bounded 60 "${stage_controls[@]}"
    # Restore the old glob. The live root and sibling are still cached.
    test -s .lake/build/lib/lean/ConcreteChecks/StageInterfaces.olean
    test -s .lake/build/lib/lean/ConcreteChecks/Unlisted.olean
    sed -i 's/"ConcreteChecks\.+"/"ConcreteChecks.StageInterfaces.+"/' lakefile.toml
    rc=0
    bounded 60 "${stage_controls[@]}" >"$work/plant.log" 2>&1 || rc=$?
    if [[ $rc != 1 ]] || ! has_match -Fx "missing from ConcreteChecks.StageInterfaces: $root_module" <"$work/plant.log" ||
        ! has_match -Fx 'missing from ConcreteChecks.StageInterfaces: ConcreteChecks/Unlisted.lean' <"$work/plant.log"; then
      cat "$work/plant.log" >&2
      echo "FAIL stage-interface inventory: expected the old glob to omit the root and sibling" >&2
      exit 1
    fi
  )
  echo "ok   default and native builds reject false stage controls in the root, a new nested file and a sibling"
  echo "ok   stage-interface inventory detects omissions with a warm cache"
  build stage-end-to-end-audit "$work/stage-end-to-end-audit.log" bounded 60 \
    lake lean scripts/checks/compiler/stage_end_to_end_audit.lean -- -DwarningAsError=true -DautoImplicit=false
  metering="$work/ssa-metering.lean"
  metering_helper="$work/SSAMeteringFixture.lean"
  cat >"$metering_helper" <<'LEAN'
def SSAMeteringFixture.traverse (rows : List Nat) := rows.map Nat.succ
LEAN
  build ssa-metering-helper "$work/ssa-metering-helper.log" bounded 60 \
    lake env lean --root="$work" -o "$work/SSAMeteringFixture.olean" "$metering_helper"
  printf '%s\n' 'import Concrete.Memory.SSARenamingCheck.Program' 'import SSAMeteringFixture' >"$metering"
  cat scripts/checks/compiler/ssa_metering.lean >>"$metering"
  cat >>"$metering" <<'LEAN'

def meteredControl (site : Concrete.Interfaces.Occurrence) (rows : List Nat) :=
  Concrete.Memory.SSARenamingCheck.meteredMap site Nat.succ
    (Concrete.Memory.SSARenamingCheck.meteredSucc site) rows

def directTraversal (rows : List Nat) := rows.map Nat.succ
def traversalWrapper (rows : List Nat) := SSAMeteringFixture.traverse rows
def indirectTraversal (rows : List Nat) := traversalWrapper rows
def structuralEquality (left right : List Bool) := decide (left = right)
def listSum (rows : List Nat) := rows.sum
def listPermutation (left right : List Bool) := left.isPerm right
def natFold (n : Nat) := n.fold (fun i _ sum => sum + i) 0
def rawNatEquality (left right : Nat) := left == right
def natEqualityDictionary (left right : Nat) : Decidable (left = right) := inferInstance
def directNatDecision (left right : Nat) : Decidable (left = right) := Nat.decEq left right
def intEqualityDictionary (left right : Int) : Decidable (left = right) := inferInstance
def nameEquality (left right : Lean.Name) := left == right
def substringEquality (left right : Substring.Raw) := Substring.Raw.beq left right
def byteArrayDecision (left right : ByteArray) : Decidable (left = right) := ByteArray.decEq left right
def byteArrayEquality (left right : ByteArray) := ByteArray.beq left right
def stringEquality (left right : String) := left == right

def Concrete.Memory.SSARenamingCheck.walk.unmetered : List Nat → Nat
  | [] => 0
  | _ :: rest => 1 + Concrete.Memory.SSARenamingCheck.walk.unmetered rest


def listRecursion : List Nat → Nat
  | [] => 0
  | _ :: rest => listRecursion rest + 1

def wellFoundedRecursion (n : Nat) : Nat :=
  WellFounded.fix Nat.lt_wfRel.wf
    (fun k again => match k with
      | 0 => 0
      | k + 1 => 1 + again k (Nat.lt_succ_self k)) n

namespace Concrete.SSAMeteringFixture

inductive Rows where
  | nil
  | cons (head : Nat) (rest : Rows)
  deriving DecidableEq

def projectRecursion : Rows → Nat
  | .nil => 0
  | .cons _ rest => 1 + projectRecursion rest

def projectEquality (left right : Rows) := decide (left = right)

end Concrete.SSAMeteringFixture

LEAN
  metering_positive="$work/ssa-metering-positive.lean"
  cp "$metering" "$metering_positive"
  printf '%s\n' '#ssa_metering' '#ssa_metering_plant meteredControl' >>"$metering_positive"
  metering_lean=(lake env bash -c
    'LEAN_PATH="$1:$LEAN_PATH" lean -DwarningAsError=true -DautoImplicit=false "$2"' _ "$work")
  build ssa-metering "$work/ssa-metering.log" bounded 60 "${metering_lean[@]}" "$metering_positive"
  metering_plant() {
    local root=$1
    local operations=$2
    local file="$work/ssa-metering-$root.lean"
    local log="$work/ssa-metering-$root.log"
    local rc=0
    cp "$metering" "$file"
    printf '#ssa_metering_plant %s\n' "$root" >>"$file"
    bounded 60 "${metering_lean[@]}" "$file" >"$log" 2>&1 || rc=$?
    if [[ $rc != 1 ]] ||
        [[ $(awk '/error:/ { count++ } END { print count + 0 }' "$log") != 1 ]] ||
        ! has_match -E "unmetered SSA traversal in $root: $operations" <"$log"; then
      cat "$log" >&2
      echo "FAIL SSA metering control $root: expected only the planted diagnostic" >&2
      exit 1
    fi
  }
  metering_plant directTraversal 'List\.map'
  metering_plant indirectTraversal 'traversalWrapper → SSAMeteringFixture\.traverse → List\.map'
  metering_plant structuralEquality '(instDecidableEqList|.*List\.(hasDecEq|beq|decEq))'
  metering_plant listRecursion '.*List\.(brecOn|rec)'
  metering_plant wellFoundedRecursion '.*WellFounded\.fix'
  metering_plant Concrete.SSAMeteringFixture.projectRecursion '.*Rows\.(brecOn|rec)'
  metering_plant Concrete.SSAMeteringFixture.projectEquality '.*instDecidableEqRows'
  metering_plant listSum 'List\.sum'
  metering_plant listPermutation 'List\.isPerm'
  metering_plant natFold 'Nat\.fold'
  metering_plant rawNatEquality 'Nat\.beq'
  metering_plant natEqualityDictionary 'instDecidableEqNat → Nat\.decEq'
  metering_plant directNatDecision 'Nat\.decEq'
  metering_plant intEqualityDictionary 'Int\.instDecidableEq → Int\.decEq'
  metering_plant nameEquality '.*Lean\.Name\.beq'
  metering_plant substringEquality 'Substring\.Raw\.beq'
  metering_plant byteArrayDecision 'ByteArray\.decEq'
  metering_plant byteArrayEquality 'ByteArray\.beq'
  metering_plant stringEquality 'instDecidableEqString → String\.decEq'
  metering_plant Concrete.Memory.SSARenamingCheck.walk.unmetered 'List\.brecOn'
  # Compile the helper in the actual Work module so a module-wide exemption
  # would swallow the planted traversal. Keep the altered olean off the
  # positive checker's import path.
  work_plant="$work/work-plant"
  work_module=Concrete/Memory/SSARenamingCheck/Work
  mkdir -p "$work_plant"
  cp -as "$PWD/.lake/build/lib/lean/Concrete" "$work_plant/"
  rm -f "$work_plant/$work_module.olean" "$work_plant/$work_module.olean.private" \
    "$work_plant/$work_module.olean.server"
  cp "$work_module.lean" "$work_plant/$work_module.lean"
  cat >>"$work_plant/$work_module.lean" <<'LEAN'

def Concrete.Memory.SSARenamingCheck.underchargedHelper (rows : List Nat) :=
  rows.map Nat.succ
LEAN
  build ssa-metering-work-plant "$work/ssa-metering-work-plant.log" bounded 60 \
    lake env lean --root="$work_plant" -o "$work_plant/$work_module.olean" "$work_plant/$work_module.lean"
  metering="$work/ssa-metering-work.lean"
  printf '%s\n' 'import Concrete.Memory.SSARenamingCheck.Work' >"$metering"
  cat scripts/checks/compiler/ssa_metering.lean >>"$metering"
  cat >>"$metering" <<'LEAN'

def workWrapper (rows : List Nat) :=
  Concrete.Memory.SSARenamingCheck.underchargedHelper rows
LEAN
  metering_lean=(lake env bash -c
    'LEAN_PATH="$1:$LEAN_PATH" lean -DwarningAsError=true -DautoImplicit=false "$2"' _ "$work_plant")
  metering_plant workWrapper 'Concrete\.Memory\.SSARenamingCheck\.underchargedHelper → List\.map'
  echo "ok   SSA metering rejects planted traversals, recursive eliminators and structural equality"
  bash scripts/checks/compiler/ssa_work_budget.sh
  # The specification and interface mutation controls run no native code: they are the Linux-only
  # legs of scripts/checks/compiler/mutation_controls.sh (CI jobs "Mutation controls (Lean, shard K of 2)").
  missing_import="$work/missing_import.lean"
  printf '%s\n' 'import ConcreteSpec.NoSuchControlModule' >"$missing_import"
  missing_rc=0
  bounded 60 lake lean "$missing_import" >"$work/missing_import.log" 2>&1 || missing_rc=$?
  if [[ $missing_rc != 1 ]] ||
      ! has_match -F "bad import 'ConcreteSpec.NoSuchControlModule'" <"$work/missing_import.log"; then
    cat "$work/missing_import.log" >&2
    echo "FAIL stage interface controls: expected a missing import diagnostic" >&2
    exit 1
  fi
  echo "ok   Lean control rejects a nonexistent import"
  echo "ok   stage interface controls and end-to-end semantic parameter audit"
  build slice1-driver-controls "$work/slice1-driver-controls.log" bounded 120 \
    lake lean scripts/checks/compiler/slice1_driver.lean -- --run scripts/checks/compiler/slice1_driver.lean "$work/slice1-link"
  for case_name in answer trap; do
    case_dir="$work/slice1-link/$case_name"
    build "split LLVM $case_name" "$case_dir/build.log" bounded "$native_secs" \
      bash "$root/scripts/checks/lib/slice0_native.sh" bound "$case_dir" - llvm
    observe "$case_dir/llvm.exe" "$case_dir/native" 10 20
    test ! -s "$case_dir/native.stdout"
    if [ "$case_name" = answer ]; then
      test "$(cat "$case_dir/native.status")" = 42
      test ! -s "$case_dir/native.stderr"
    else
      test "$(cat "$case_dir/native.status")" = 134
      printf '%s\n' 'concrete: trap: overflow at tests/slice0/sum.con:3:12 (site 0)' |
        cmp -s - "$case_dir/native.stderr"
    fi
  done
  echo "ok   slice 1 driver controls"
  bounded 1800 lake lean scripts/checks/compiler/span_scaling.lean -- --run scripts/checks/compiler/span_scaling.lean
  build lexer-digit-limit "$work/lexer-digit-limit.log" bounded 120 \
    lake lean scripts/checks/compiler/lexer_digit_limit.lean -- --run scripts/checks/compiler/lexer_digit_limit.lean
  echo "ok   lexer digit limit controls"
  build lexer-stream "$work/lexer-stream.log" bounded 120 \
    lake lean scripts/checks/compiler/lexer_stream.lean -- --run scripts/checks/compiler/lexer_stream.lean
  echo "ok   lexer stream controls"
  # The LLVM printer mutants run native executables on every platform, in their own CI job
  # ("LLVM mutation controls (ARCH)": scripts/checks/compiler/mutation_controls.sh llvm).
fi

fail=0
count=0
examples=0
# check NAME DIR SECS RETRY: build both backends in DIR, run them and judge them.
check() {
  local name=$1
  local d=$2
  local backend
  build "$name" "$d/build.log" bounded "$native_secs" bash "$root/scripts/checks/lib/slice0_native.sh" "$d" "$lcb"
  for backend in llvm lcb; do
    observe "$d/$backend.exe" "$d/$backend" "$3" "$4"
    count=$((count + 1))
    if judge "$d" "$d/$backend"; then
      echo "ok   $name [$backend]: status $(cat "$d/$backend.status")"
    else
      echo "FAIL $name [$backend]: status $(cat "$d/$backend.status") (expected $(cat "$d/status"))," \
        "stderr $(od -An -c "$d/$backend.stderr" | tr -s ' ' | head -c 300)," \
        "stdout $(wc -c <"$d/$backend.stdout") bytes"
      fail=1
    fi
  done
}

# Check a diagnostic through the public CLI, including its process status.
check_cli_diagnostic() {
  local label=$1
  local output=$2
  local expectation=$3
  shift 3
  local version_report=
  if [ "$1" = --reports-version ]; then
    version_report=$'language-rules version 0.1\n'
    shift
  fi
  local status code message
  local rc=0
  read -r _ status code message <<<"$expectation"
  bounded "$native_secs" "$@" >"$output.stdout" 2>"$output.stderr" || rc=$?
  count=$((count + 1))
  local -a expected=(has_match -E "^$code: .+$")
  if [ -n "$message" ]; then
    expected=(cmp -s "$output.expected" -)
    printf '%s: %s\n' "$code" "$message" >"$output.expected"
  fi
  if [ "$rc" = "$status" ] && printf '%s' "$version_report" | cmp -s - "$output.stdout" &&
      "${expected[@]}" <"$output.stderr"; then
    echo "ok   $label: status $rc ($code)"
  else
    echo "FAIL $label: expected status $status and $code, got status $rc"
    cat "$output.stderr"
    fail=1
  fi
}

# Redirect inside the watchdog so the failing descriptor belongs to the CLI.
check_cli_output_failure() {
  local label=$1
  local fd=$2
  shift 2
  local rc=0
  local diagnostic="$work/ctl/$label.stderr"
  bounded "$native_secs" bash -c '
    fd=$1
    shift
    if [ -c /dev/full ]; then
      exec 3>/dev/full
    else
      exec 3</dev/null
    fi
    if [ "$fd" = 1 ]; then
      exec "$@" 1>&3 3>&-
    else
      exec "$@" 2>&3 3>&-
    fi
  ' _ "$fd" "$@" >"$work/ctl/$label.stdout" 2>"$diagnostic" || rc=$?
  count=$((count + 1))
  if [ "$rc" = 2 ] && {
    if [ "$fd" = 1 ]; then
      has_match -E '^TOOL-FAILURE: incomplete \(write stdout: .+\)$' <"$diagnostic"
    else
      [ ! -s "$diagnostic" ]
    fi
  }; then
    echo "ok   $label: status $rc"
  else
    echo "FAIL $label: expected output failure on fd $fd with status 2, got status $rc"
    cat "$diagnostic"
    fail=1
  fi
}

cli_bin="$root/.lake/build/bin/concrete"
cli_project=$(cd "$(dirname "$test_manifest")/.." && pwd)
project_cli=(bash -c 'cd "$1" && shift && exec "$@"' _ "$cli_project" "$cli_bin")

# Mirror the Lake binary layout when a control needs installation-local fault injection.
private_cli_installation() {
  local installation=$1
  local lib="$installation/scripts/checks/lib"
  mkdir -p "$installation/.lake/build/bin" "$lib"
  cp "$cli_bin" "$installation/.lake/build/bin/concrete"
  ln -s "$root/.lake/packages" "$installation/.lake/packages"
  cp "$root/scripts/checks/lib/"slice0_{write.py,publish.py,native.sh} "$lib/"
}

check_cli_case() {
  local name=$1
  local program=$2
  local d=$3
  local expect=$4
  local source=tests/slice0/answer.con
  local backend=lcb
  local -a cli=("${project_cli[@]}")
  mkdir -p "$d"
  case "$program" in
    cli:invalid-backend) backend=invalid ;;
    cli:invalid-path) source="./$source" ;;
    cli:unknown-target|cli:native-helper-failure|cli:build-input-write-failure|cli:source-before-target-*|cli:target-failure)
      local project="$d/project"
      local installation="$d/installation"
      local helper="$installation/scripts/checks/lib/slice0_native.sh"
      case "$program" in
        cli:source-before-target-*) source=tests/slice0/malformed_if.con; backend=${program##*-} ;;
      esac
      mkdir -p "$project/tests/slice0"
      cp "$root/$source" "$project/$source"
      private_cli_installation "$installation"
      cli=(bash -c 'cd "$1" && shift && exec "$@"' _ "$project" "$installation/.lake/build/bin/concrete")
      if [ "$program" = cli:target-failure ] || [ "${program#cli:source-before-target-}" != "$program" ]; then
        # Every helper invocation fails, the target query included. A source refusal must
        # still win (Driver.sourcePhase runs first); with a valid source the query failure shows.
        printf '%s\n' 'echo "target helper control" >&2' 'exit 3' >"$helper"
      elif [ "$program" = cli:unknown-target ]; then
        printf '%s\n' '[ "$1" = target ] || exit 99' 'echo invalid-target' >"$helper"
      elif [ "$program" = cli:build-input-write-failure ]; then
        backend=llvm
        mkdir -p "$d/out"
        local device=/dev/full
        if [ ! -c "$device" ]; then device=/dev/null; fi
        ln -s "$device" "$d/out/component.ll"
        # The LLVM output carries the target header, so the build queries the target first.
        printf '%s\n' "if [ \"\$1\" = target ]; then echo '$target'; exit; fi" ': > helper-invoked' >"$helper"
      else
        printf '%s\n' "if [ \"\$1\" = target ]; then echo '$target'; exit; fi" \
          'printf partial >"$2/lcb.exe"' 'echo "native helper control" >&2' 'exit 17' >"$helper"
      fi
      ;;
    *) echo "FAIL $name: unknown CLI case $program" >&2; fail=1; return ;;
  esac
  check_cli_diagnostic "$name" "$d/cli" "$expect" "${cli[@]}" \
    build "$source" -o "$d/out" --backend "$backend"
  if [ "$program" = cli:native-helper-failure ] && [ -e "$d/out" ]; then
    echo "FAIL $name: failed native build left files in the output directory"
    fail=1
  fi
  if [ "$program" = cli:build-input-write-failure ]; then
    if [ ! -L "$d/out/component.ll" ] || [ "$(readlink "$d/out/component.ll")" != "$device" ]; then
      echo "FAIL $name: build changed the destination symlink"
      fail=1
    fi

    # Force an actual staged file write to fail. Capture the CLI's streams in
    # pipes so the file-size limit applies to build files and not the diagnostic.
    check_cli_diagnostic "$name (staged write)" "$d/staged" "$expect" python3 -c '
import resource
import signal
import subprocess
import sys

def limit_file_size():
    signal.signal(signal.SIGXFSZ, signal.SIG_IGN)
    resource.setrlimit(resource.RLIMIT_FSIZE, (0, 0))

result = subprocess.run(sys.argv[1:], preexec_fn=limit_file_size, capture_output=True)
sys.stdout.buffer.write(result.stdout)
sys.stderr.buffer.write(result.stderr)
sys.exit(result.returncode)
' "${cli[@]}" build "$source" -o "$d/staged-out" --backend "$backend"
    if [ -e "$d/project/helper-invoked" ]; then
      echo "FAIL $name: native build helper ran after a build output failure"
      fail=1
    fi
    if ! has_match -E '^TOOL-FAILURE: incomplete \(write .*/component\.ll: checked writer exited' <"$d/staged.stderr" ||
        [ -e "$d/staged-out" ] ||
        [ -n "$(find "$d" -maxdepth 1 -name '.concrete-build.*' -print)" ]; then
      echo "FAIL $name: staged write failure did not identify the failed input and clean up"
      fail=1
    fi
  fi
}

# The public status and exact bytes are pinned independently of Refusal rendering.
cli_resource_refused() {
  local dir=$1
  [ "$2" = 2 ] && [ ! -s "$dir/lcb.stdout" ] &&
    [ ! -e "$dir/lcb" ] && [ ! -L "$dir/lcb" ] &&
    cmp -s "$3" "$dir/lcb.stderr"
}

# A valid slice 0 program whose SSA check needs more than the default 64,000,000 ticks and
# fewer than 200,000,000 (`budgets.ssa-work-ticks`, docs/decisions.md#decided-2026-12-06-ssa-work-ticks):
# forty bindings of 1 with 7,000-character names, all live in the returned sum (40), within the LCB
# value limit.
write_ssa_budget_program() {
  python3 -I -c '
import sys
names = ["x" * 7000 + str(i) for i in range(40)]
body = "".join(f"    let {n}: u8 = 1;\n" for n in names)
expr = names[0]
for n in names[1:]:
    expr = f"({expr} + {n})"
sys.stdout.write("fn main() -> u8 {\n" + body + f"    return {expr};\n}}\n")
' >"$1"
}

# The backend-specific expectation exercises the public driver and its native build policy.
check_backend_limit() {
  local path=${1#con:}
  local d=$2
  local expect=$3
  local status resource bound measured
  local project
  local -a cli
  project=$cli_project
  if [ "$project" != "$root" ]; then
    mkdir -p "$d/project/$(dirname "$path")"
    cp -- "$project/$path" "$d/project/$path"
    project="$d/project"
  fi
  cli=(bash -c 'cd "$1" && shift && exec "$@"' _ "$project" "$cli_bin")
  read -r _ _ status _ _ resource bound measured <<<"$expect"
  mkdir -p "$d/expected"
  printf 'BACKEND-LIMIT: incomplete (LCB backend: %s: %s exceeds limit %s)\n' \
    "$resource" "$measured" "$bound" >"$d/lcb-expected.stderr"
  printf '%s\n' "$status" >"$d/expected/status"
  : >"$d/expected/stderr"
  build "$path [llvm]" "$d/llvm-build.log" bounded "$native_secs" "${cli[@]}" \
    build "$path" -o "$d/llvm" --backend llvm
  observe "$d/llvm/llvm.exe" "$d/llvm-run" 10 20
  count=$((count + 1))
  if judge "$d/expected" "$d/llvm-run"; then
    echo "ok   $path [llvm]: status $status"
  else
    echo "FAIL $path [llvm]: expected status $status and empty streams"
    fail=1
  fi

  local rc=0
  bounded "$native_secs" "${cli[@]}" \
    build "$path" -o "$d/lcb" --backend lcb \
    >"$d/lcb.stdout" 2>"$d/lcb.stderr" || rc=$?
  count=$((count + 1))
  if cli_resource_refused "$d" "$rc" "$d/lcb-expected.stderr"; then
    echo "ok   $path [lcb]: $(cat "$d/lcb.stderr")"
  else
    echo "FAIL $path [lcb]: expected LCB CLI refusal without published output, got status $rc"
    cat "$d/lcb.stderr"
    fail=1
  fi
  if [ "${CONCRETE_TEST_MANIFEST_SKIP_CONTROLS:-0}" != 1 ]; then
    local control="$d/cli-wrong-code"
    mkdir -p "$control"
    cp "$d/lcb.stdout" "$control/lcb.stdout"
    sed 's/^BACKEND-LIMIT:/CORE-CHECK:/' "$d/lcb.stderr" >"$control/lcb.stderr"
    if [ "$rc" = 2 ] && ! cmp -s "$d/lcb.stderr" "$control/lcb.stderr" &&
        ! cli_resource_refused "$control" "$rc" "$d/lcb-expected.stderr"; then
      echo "ok   CLI control: wrong public resource code rejected"
    else
      echo "FAIL CLI control: wrong public resource code was not rejected"
      fail=1
    fi

    control="$d/cli-wrong-refusal"
    mkdir -p "$control"
    rc=0
    bounded "$native_secs" "${cli[@]}" build "wrong-extension.txt" -o "$control/lcb" --backend lcb \
      >"$control/lcb.stdout" 2>"$control/lcb.stderr" || rc=$?
    if [ "$rc" = 3 ] && [ ! -s "$control/lcb.stdout" ] && [ ! -e "$control/lcb" ] &&
        has_match -Fx 'USAGE: expected a project-relative .con path' <"$control/lcb.stderr" &&
        ! cli_resource_refused "$control" "$rc" "$d/lcb-expected.stderr"; then
      echo "ok   CLI control: unrelated refusal rejected"
    else
      echo "FAIL CLI control: expected rejection of an unrelated usage refusal"
      fail=1
    fi
  fi
}

# The manifest/emitter inventory check (manifest_rows) runs in the rows shard, its only consumer.
if [ "$shard" != gates ]; then
  rows=$(manifest_rows)
  echo "ok   manifest bir: inventory equals the emitter's program list"
fi

mutate_field() {
  awk -F '\t' -v OFS='\t' -v id="$2" -v index_to_change="$3" -v value="$4" '
    $1 == id {
      n = split($3, fields, " ")
      fields[index_to_change] = value
      $3 = fields[1]
      for (i = 2; i <= n; i++) $3 = $3 " " fields[i]
    }
    {print}
  ' "$1" >"$1.new"
  mv "$1.new" "$1"
}
missing_row() { awk -F '\t' '$1 != "answer"' "$1" >"$1.new"; mv "$1.new" "$1"; }
nonexistent_program() { printf 'no_such_program\tbir:no_such_program\texit 0 -\tslice0\n' >>"$1"; }

manifest_control() {
  local label=$1
  local expected_status=$2
  local mutation=$3
  local row_id=$4
  local inventory_message=${5:-}
  shift 5
  local selected program expect
  local dir="$work/ctl/$label"
  local copy
  local rc=0
  mkdir -p "$dir"
  cp -R "$(dirname "$test_manifest")" "$dir/tests"
  copy="$dir/tests/$(basename "$test_manifest")"
  "$mutation" "$copy" "$row_id" "$@"
  if cmp -s "$test_manifest" "$copy"; then
    echo "FAIL manifest control $label: mutation changed nothing" >&2; fail=1; return
  fi
  if [ -n "$inventory_message" ]; then
    (test_manifest=$copy; manifest_rows) >"$work/ctl/$label.log" 2>&1 || rc=$?
  else
    selected=$(bounded 30 python3 -I "$root/scripts/checks/lib/test_manifest.py" rows "$copy" |
      awk -F '\t' -v id="$row_id" '$1 == id') || { fail=1; return; }
    if [ -z "$selected" ]; then
      echo "FAIL manifest control $label: missing mutated row $row_id" >&2
      fail=1
      return
    fi
    IFS=$'\t' read -r _ program expect <<<"$selected"
    emit_slice0_row "$copy" "$program" "$dir/out" "$target" "$expect" \
      >"$work/ctl/$label.log" 2>&1 || rc=$?
  fi
  if [ "$rc" = "$expected_status" ] &&
      { [ -z "$inventory_message" ] || has_match -Fx "$inventory_message" <"$work/ctl/$label.log"; }; then
    echo "ok   manifest control $label: refused for the planted reason"
  else
    echo "FAIL manifest control $label: expected status $expected_status, got $rc" >&2
    cat "$work/ctl/$label.log" >&2
    fail=1
  fi
}
mkdir -p "$work/ctl"
if [ "${CONCRETE_TEST_MANIFEST_SKIP_CONTROLS:-0}" != 1 ] && [ "$shard" != gates ]; then
  manifest_control wrong-expectation 10 mutate_field answer "" 2 41
  manifest_control wrong-bir-exit-stderr 16 mutate_field answer "" 3 0a
  manifest_control wrong-source-exit-stderr 16 mutate_field source_answer "" 3 0a
  manifest_control wrong-source-exit-status 10 mutate_field source_answer "" 2 41
  for id in overflow source_trap; do
    manifest_control "$id-wrong-trap-site" 11 mutate_field "$id" "" 3 2
    manifest_control "$id-wrong-trap-kind" 12 mutate_field "$id" "" 2 division_by_zero
    manifest_control "$id-wrong-trap-stderr" 16 mutate_field "$id" "" 4 0a
  done
  manifest_control missing-row 1 missing_row "" "slice0: program without a manifest row: answer"
  manifest_control nonexistent-program 1 nonexistent_program "" "slice0: manifest row names no program: no_such_program"
  manifest_control wrong-source-refusal 13 mutate_field source_syntax "" 3 checker
  manifest_control wrong-rule-id 13 mutate_field source_after_return "" 4 STMT-15@1
  manifest_control wrong-rule-revision 13 mutate_field source_after_return "" 4 STMT-14@2
  manifest_control wrong-primary-origin 14 mutate_field source_after_return "" 5 18:27:1:19
  manifest_control wrong-related-origin 14 mutate_field source_after_return "" 6 anchor=18:27:1:19
  manifest_control wrong-resource-name 15 mutate_field source_lcb_value_limit "" 6 blocks
  manifest_control wrong-resource-limit 15 mutate_field source_lcb_value_limit "" 7 489
  manifest_control wrong-resource-measurement 15 mutate_field source_lcb_value_limit "" 8 1925

  while IFS=$'\t' read -r name _ expect; do
    case "$name" in site0|site1) ;; *) continue ;; esac
    read -r -a trap_expectation <<<"$expect"
    rc=0
    "${emitter[@]}" control-reordered-traps "$name" "$work/ctl/reordered-$name" "$target" \
      "${trap_expectation[@]}" || rc=$?
    if [ "$rc" = 11 ]; then
      echo "ok   $name: reordered trap table rejected"
    else
      echo "FAIL $name: reordered trap table returned $rc, expected 11"
      fail=1
    fi
  done <<<"$rows"

  rc=0
  "${emitter[@]}" control-wrong-compiler-origin tests/slice0/after_return.con \
    "$fixture_dir/slice0/after_return.con" || rc=$?
  if [ "$rc" = 18 ]; then
    echo "ok   compiler control: wrong production origin rejected"
  else
    echo "FAIL compiler control: expected wrong production origin status 18, got $rc"
    fail=1
  fi
  rc=0
  "${emitter[@]}" control-memory-oracle tests/slice0/bindings.con \
    "$fixture_dir/slice0/bindings.con" "$target" 42 || rc=$?
  if [ "$rc" = 0 ]; then
    echo "ok   Memory oracle: a different expectation or returned literal is a mismatch"
  else
    echo "FAIL Memory oracle control: expected status 0, got $rc"
    fail=1
  fi
  for bir_control in "bindings checked" "bindings unchecked" "two_site_second_trap unchecked"; do
    read -r bir_fixture bir_route <<<"$bir_control"
    case "$bir_fixture" in
      bindings) bir_expectation=(exit 42 -) ;;
      *)
        read -r -a bir_expectation <<<"$(awk -F '\t' -v id="source_$bir_fixture" '$1 == id { print $3 }' "$test_manifest")"
        ;;
    esac
    rc=0
    "${emitter[@]}" control-bir-oracle "tests/slice0/$bir_fixture.con" \
      "$fixture_dir/slice0/$bir_fixture.con" "$target" "$bir_route" "${bir_expectation[@]}" || rc=$?
    if [ "$rc" = 0 ]; then
      echo "ok   BIR oracle ($bir_fixture, $bir_route): a different expectation, carrier or LCB word is a mismatch"
    else
      echo "FAIL BIR oracle control ($bir_fixture, $bir_route): expected status 0, got $rc"
      fail=1
    fi
  done
  rc=0
  "${emitter[@]}" control-comment-offsets "$target" || rc=$?
  if [ "$rc" = 0 ]; then
    echo "ok   comment offsets: the moved trap origin leaves link inputs and runtime input unchanged; each BIR run gives the specified overflow observation and the slot-0 trap word"
  else
    echo "FAIL comment offsets control: expected status 0, got $rc"
    fail=1
  fi
  rc=0
  "${emitter[@]}" control-mixed-residual "$target" || rc=$?
  if [ "$rc" = 0 ]; then
    echo "ok   mixed residual sites: with one addition discharged, the other keeps its location at residual slot 0 (BIR, LCB, LLVM) and traps there"
  else
    echo "FAIL mixed residual sites control: expected status 0, got $rc"
    fail=1
  fi
  rc=0
  "${emitter[@]}" control-pinned-bir "$target" || rc=$?
  if [ "$rc" = 0 ]; then
    echo "ok   pinned BIR: the registered checked answer and unchecked overflow carriers are the pinned BIR"
  else
    echo "FAIL pinned BIR: expected status 0, got $rc"
    fail=1
  fi
  rc=0
  "${emitter[@]}" control-unsupported-lcb-profile || rc=$?
  if [ "$rc" = 17 ]; then
    echo "ok   unsupported LCB profile is distinct from a resource mismatch"
  else
    echo "FAIL unsupported LCB profile: expected status 17, got $rc"
    fail=1
  fi
  rc=0
  "${emitter[@]}" emit answer "$work/ctl/unsupported" unavailable-target exit 42 - || rc=$?
  if [ "$rc" = 17 ]; then
    echo "ok   unsupported target is distinct from schema errors and observation mismatches"
  else
    echo "FAIL unsupported target: expected status 17, got $rc"
    fail=1
  fi
fi

if [ "${CONCRETE_TEST_EMIT_ONLY:-0}" != 1 ] && [ "$shard" != rows ]; then
  bounded 60 python3 -B scripts/checks/compiler/refusal_cli.py
  echo "ok   CLI refusal causes, revisions and byte spans"
  project_dir="$work/project-control"
  mkdir -p "$project_dir"
  printf 'fn main() -> u8 { return 42; }\n' >"$project_dir/answer.con"
  cli=(bash -c 'cd "$1" && shift && exec "$@"' _ "$project_dir" "$root/.lake/build/bin/concrete")
  pin='language-rules-version = "0.1"\n'
  for manifest_case in policy package pin_missing pin_unsupported pin_gate pin_gate_value pin_value \
      pin_type pin_duplicate reserved_inline reserved_dotted \
      budget_value budget_string budget_key budget_table budget_duplicate \
      'integer:1__0' 'integer:_1' 'integer:1_' 'integer:01' 'integer:1x' tool \
      'budget_type:1.5:a float' 'budget_type:-inf:a float' 'budget_type:6.4e7:a float' \
      'budget_type:1979-05-27T07:32:00Z:an offset date-time' \
      'budget_type:1979-05-27 07:32:00.5:a local date-time' \
      'budget_type:1979-05-27:a local date' 'budget_type:07:32:00:a local time' \
      'budget_type:[[1], [2.5]]:an array' \
      'syntax:1.e5' 'syntax:00.5' 'syntax:Inf' 'syntax:1979-02-30' 'syntax:24:00:00' 'syntax:07:32' \
      'syntax:1979-05-27T07:32:60Z' 'syntax:2016-12-31T23:59:60+01:00' 'syntax:2023-02-29' \
      pin_gate_float pin_gate_datetime pin_gate_leap pin_gate_array pin_gate_array_table pin_float array_table \
      malformed comment quote_after_key quote_value triple_key array_eof array_depth array_comment \
      depth 'depth:"' 'depth:""' 'depth:"""' size encoding directory symlink; do
    project_file="$project_dir/Concrete.toml"
    case "$manifest_case" in
      policy)
        printf "$pin"'[policy]\n[assumptions]\n' >"$project_file"
        expected="Concrete.toml has unknown table '[policy]'" ;;
      package)
        printf "$pin"'[package]\n' >"$project_file"
        expected="Concrete.toml has unknown table '[package]'" ;;
      pin_missing)
        printf '[budgets]\nssa-work-ticks = 200000000\n' >"$project_file"
        expected="Concrete.toml is missing required key 'language-rules-version' (supported value \"0.1\")" ;;
      pin_unsupported)
        printf 'language-rules-version = "0.2"\n[budgets]\nssa-work-ticks = 200000000\n' >"$project_file"
        expected="Concrete.toml key 'language-rules-version' requests \"0.2\". This compiler supports \"0.1\"." ;;
      pin_gate)
        # The pin gate reads the pin before any table: a future version's table is not reached.
        printf 'language-rules-version = "0.2"\n[policy]\nx = 1\n' >"$project_file"
        expected="Concrete.toml key 'language-rules-version' requests \"0.2\". This compiler supports \"0.1\"." ;;
      pin_gate_float)
        # The bounded parse reads every TOML 1.0.0 value before the pin gate.
        printf 'language-rules-version = "0.2"\n[policy]\nx = 1.5\ny = 6.626e-34\nz = -inf\nw = nan\n' >"$project_file"
        expected="Concrete.toml key 'language-rules-version' requests \"0.2\". This compiler supports \"0.1\"." ;;
      pin_gate_datetime)
        printf 'language-rules-version = "0.2"\n[policy]\na = 1979-05-27T07:32:00-07:00\nb = 1979-05-27 07:32:00Z\nc = 1979-05-27T07:32:00.999\nd = 1979-05-27\ne = 07:32:00\nf = 2016-12-31T23:59:60Z\ng = 2017-01-01T00:59:60+01:00\nh = 2017-01-01T07:32:60\ni = 07:32:60\nj = 2024-02-29\n' >"$project_file"
        expected="Concrete.toml key 'language-rules-version' requests \"0.2\". This compiler supports \"0.1\"." ;;
      pin_gate_leap)
        # A second 60 where no leap second can occur is not TOML: a syntax refusal before the pin gate.
        printf 'language-rules-version = "0.2"\n[policy]\nwhen = 1979-05-27T07:32:60Z\n' >"$project_file"
        expected='Concrete.toml is malformed' ;;
      pin_gate_array)
        printf '%s\n' 'language-rules-version = "0.2"' '[policy]' \
          "x = [[1, 2.5], ['a', \"b\", '''c''', \"\"\"d\"\"\"], [1979-05-27, 07:32:00]]" \
          'y = [' '  1, # one' '  2,' ']' >"$project_file"
        expected="Concrete.toml key 'language-rules-version' requests \"0.2\". This compiler supports \"0.1\"." ;;
      pin_gate_array_table)
        printf 'language-rules-version = "0.2"\n[[workspace.members]]\nname = "a"\n[[workspace.members]]\nname = "b"\n' >"$project_file"
        expected="Concrete.toml key 'language-rules-version' requests \"0.2\". This compiler supports \"0.1\"." ;;
      pin_float)
        printf 'language-rules-version = 0.1\n' >"$project_file"
        expected="Concrete.toml key 'language-rules-version' must be a string in canonical MAJOR.MINOR form, for example \"0.1\"" ;;
      array_table)
        printf "$pin"'[[budgets]]\nssa-work-ticks = 5\n' >"$project_file"
        expected="Concrete.toml has unknown array of tables '[[budgets]]'" ;;
      budget_type:*)
        # Every TOML 1.0.0 value is well-formed: a value of another type is a value refusal.
        value=${manifest_case#budget_type:}; found=${value##*:}; value=${value%:*}
        printf "$pin"'[budgets]\nssa-work-ticks = %s\n' "$value" >"$project_file"
        expected="Concrete.toml: \`budgets.ssa-work-ticks\` must be an integer from 1 to 9,223,372,036,854,775,807, found $found" ;;
      syntax:*)
        # Outside the TOML 1.0.0 grammar (a malformed float, an impossible date or time), the value
        # is not TOML: a syntax refusal at the whole bare value.
        printf "$pin"'[budgets]\nssa-work-ticks = %s\n' "${manifest_case#syntax:}" >"$project_file"
        expected='Concrete.toml is malformed' ;;
      pin_gate_value)
        printf 'language-rules-version = "0.01"\n[policy]\n' >"$project_file"
        expected="Concrete.toml key 'language-rules-version' must be a string in canonical MAJOR.MINOR form, for example \"0.1\"" ;;
      reserved_inline)
        printf "$pin"'dependencies = {}\n' >"$project_file"
        expected="Concrete.toml has unknown table '[dependencies]'" ;;
      reserved_dotted)
        printf "$pin"'workspace.members = []\n' >"$project_file"
        expected="Concrete.toml has unknown key 'workspace.members'" ;;
      pin_value|pin_type)
        if [ "$manifest_case" = pin_value ]; then value='"0.01"'; else value=1; fi
        printf 'language-rules-version = %s\n' "$value" >"$project_file"
        expected="Concrete.toml key 'language-rules-version' must be a string in canonical MAJOR.MINOR form, for example \"0.1\"" ;;
      pin_duplicate)
        printf "$pin$pin" >"$project_file"
        expected='Concrete.toml defines `language-rules-version` more than once' ;;
      budget_value)
        printf "$pin"'[budgets]\nssa-work-ticks = 0\n' >"$project_file"
        expected='Concrete.toml: `budgets.ssa-work-ticks` must be an integer from 1 to 9,223,372,036,854,775,807, found 0' ;;
      budget_string)
        printf "$pin"'[budgets]\nssa-work-ticks = "64000000"\n' >"$project_file"
        expected='Concrete.toml: `budgets.ssa-work-ticks` must be an integer from 1 to 9,223,372,036,854,775,807, found a string' ;;
      budget_key)
        printf "$pin"'[budgets]\nssa-work-tick = 5\n' >"$project_file"
        expected="Concrete.toml has unknown key 'budgets.ssa-work-tick'" ;;
      budget_table)
        printf "$pin"'[budget]\nssa-work-ticks = 5\n' >"$project_file"
        expected="Concrete.toml has unknown table '[budget]'" ;;
      budget_duplicate)
        printf "$pin"'[budgets]\nssa-work-ticks = 5\nssa-work-ticks = 6\n' >"$project_file"
        expected='Concrete.toml defines `budgets.ssa-work-ticks` more than once' ;;
      integer:*)
        # Outside the TOML 1.0.0 integer grammar, the value is not TOML: a syntax refusal.
        printf "$pin"'[budgets]\nssa-work-ticks = %s\n' "${manifest_case#integer:}" >"$project_file"
        expected='Concrete.toml is malformed' ;;
      tool)
        printf "$pin"'[tool]\n' >"$project_file"
        expected="Concrete.toml has unknown table '[tool]'" ;;
      malformed)
        printf 'a = "open\n' >"$project_file"
        expected='Concrete.toml is malformed' ;;
      comment)
        printf '[a.b.c.d.e.f.g.h.i.j.k.l.m.n.o.p]\n#ok\001' >"$project_file"
        expected='Concrete.toml is malformed' ;;
      quote_after_key)
        printf 'a "oops' >"$project_file"
        expected='Concrete.toml is malformed' ;;
      quote_value)
        printf 'a = "oops' >"$project_file"
        expected='Concrete.toml is malformed' ;;
      triple_key)
        printf '"""' >"$project_file"
        expected='Concrete.toml is malformed' ;;
      array_eof)
        printf 'a=[[[[[' >"$project_file"
        expected='Concrete.toml is malformed' ;;
      array_comment)
        printf 'a = [[[[[[[[[[[[[[[ #ok\001' >"$project_file"
        expected='Concrete.toml is malformed' ;;
      array_depth)
        printf 'a=[[[[[[[[[[[[[[[[' >"$project_file"
        expected='Concrete.toml exceeds the nesting limit of 16' ;;
      depth)
        printf '[a.b.c.d.e.f.g.h.i.j.k.l.m.n.o.p]\nx = true\n' >"$project_file"
        expected='Concrete.toml exceeds the nesting limit of 16' ;;
      depth:*)
        printf '[a.b.c.d.e.f.g.h.i.j.k.l.m.n.o.p]\n%s' "${manifest_case#depth:}" >"$project_file"
        expected='Concrete.toml exceeds the nesting limit of 16' ;;
      size)
        printf '%65537s' '' >"$project_file"
        expected='Concrete.toml exceeds 65536 bytes' ;;
      encoding)
        printf 'x=\377' >"$project_file"
        expected='Concrete.toml must be UTF-8' ;;
      directory)
        mkdir "$project_file"
        expected='cannot read Concrete.toml (expected a regular file)' ;;
      symlink)
        printf '[policy]\n' >"$project_dir/other.toml"
        ln -s other.toml "$project_file"
        expected='cannot read Concrete.toml (expected a regular file)' ;;
    esac
    rule=
    revision=1
    namespace=ConcreteSpec.Project.Manifest
    case "$manifest_case" in
      # The pin line is 31 bytes; a value is cited from its first byte through its last, a string
      # with its delimiters.
      policy) span=32..38; rule=SchemaItemKnown; revision=3 ;;
      reserved_inline) span=31..43; rule=SchemaItemKnown; revision=3 ;;
      reserved_dotted) span=31..40; rule=SchemaItemKnown; revision=3 ;;
      pin_gate|pin_gate_float|pin_gate_datetime|pin_gate_array|pin_gate_array_table)
        span=25..30; rule=LanguagePinAccepted; namespace=ConcreteSpec.Project ;;
      pin_float) span=25..28; rule=LanguageRulesVersionValueAccepted ;;
      array_table) span=33..40; rule=SchemaItemKnown; revision=3 ;;
      budget_type:*) value=${manifest_case#budget_type:}; value=${value%:*}
        span=58..$((58 + ${#value})); rule=SSAWorkTicksAccepted ;;
      syntax:*) value=${manifest_case#syntax:}; span=58..$((58 + ${#value})); rule=SyntaxAccepted; revision=3 ;;
      pin_gate_leap) span=47..67; rule=SyntaxAccepted; revision=3 ;;
      pin_gate_value) span=25..31; rule=LanguageRulesVersionValueAccepted ;;
      package) span=32..39; rule=SchemaItemKnown; revision=3 ;;
      tool) span=32..36; rule=SchemaItemKnown; revision=3 ;;
      pin_missing) span=0..0; rule=LanguagePinAccepted; namespace=ConcreteSpec.Project ;;
      pin_unsupported) span=25..30; rule=LanguagePinAccepted; namespace=ConcreteSpec.Project ;;
      pin_value) span=25..31; rule=LanguageRulesVersionValueAccepted ;;
      pin_type) span=25..26; rule=LanguageRulesVersionValueAccepted ;;
      pin_duplicate) span=31..53; rule=SyntaxAccepted; revision=3 ;;
      budget_value) span=58..59; rule=SSAWorkTicksAccepted ;;
      budget_string) span=58..68; rule=SSAWorkTicksAccepted ;;
      integer:*) value=${manifest_case#integer:}; span=58..$((58 + ${#value})); rule=SyntaxAccepted; revision=3 ;;
      budget_key) span=41..54; rule=SchemaItemKnown; revision=3 ;;
      budget_table) span=32..38; rule=SchemaItemKnown; revision=3 ;;
      budget_duplicate) span=60..74; rule=SyntaxAccepted; revision=3 ;;
      malformed) span=9..10; rule=SyntaxAccepted; revision=3 ;;
      comment) span=37..38; rule=SyntaxAccepted; revision=3 ;;
      quote_after_key|triple_key) span=2..3; rule=SyntaxAccepted; revision=3 ;;
      quote_value) span=9..9; rule=SyntaxAccepted; revision=3 ;;
      array_eof) span=7..7; rule=SyntaxAccepted; revision=3 ;;
      array_comment) span=23..24; rule=SyntaxAccepted; revision=3 ;;
      array_depth) span=17..18; rule=DepthAccepted; revision=3 ;;
      depth|depth:*) span=34..35; rule=DepthAccepted; revision=3 ;;
      size) span=65536..65537; rule=SizeAccepted ;;
      encoding) span=2..3; rule=EncodingAccepted ;;
    esac
    if [ -n "$rule" ]; then expected+=" [rule $namespace.$rule@$revision, Concrete.toml, bytes $span]"; fi
    case "$manifest_case" in
      directory|symlink) code=READ ;;
      array_depth|depth:*) code=DEPTH ;;
      malformed|comment|quote_after_key|quote_value|triple_key|array_eof|array_comment|budget_duplicate|pin_duplicate|integer:*|syntax:*|pin_gate_leap)
        code=SYNTAX ;;
      pin_missing|pin_unsupported|pin_gate|pin_gate_float|pin_gate_datetime|pin_gate_array|pin_gate_array_table) code=PIN ;;
      pin_value|pin_type|pin_float|pin_gate_value|budget_value|budget_string|budget_type:*) code=VALUE ;;
      policy|package|tool|budget_key|budget_table|reserved_inline|reserved_dotted|array_table) code=KEY ;;
      *) code=${manifest_case^^} ;;
    esac
    rc=0
    bounded "$native_secs" "${cli[@]}" build answer.con -o output/ --backend llvm \
      >"$project_dir/stdout" 2>"$project_dir/stderr" || rc=$?
    test "$rc" = 1
    test ! -e "$project_dir/output"
    test ! -s "$project_dir/stdout"
    printf '%s\n' "MANIFEST-$code: $expected" >"$project_dir/expected-stderr"
    cmp "$project_dir/expected-stderr" "$project_dir/stderr"
    if [ "$manifest_case" = directory ]; then rmdir "$project_file"; else rm -- "$project_file"; fi
  done
  echo "ok   malformed, over-limit, non-file, unknown-table, pin and budget inputs refuse before output"
  # Without a manifest the CLI applies the default SSA work limit on both backends: a valid program
  # over it ends incomplete (status 2) with the typed refusal naming budgets.ssa-work-ticks.
  write_ssa_budget_program "$project_dir/budget.con"
  for backend in llvm lcb; do
    rc=0
    bounded "$native_secs" "${cli[@]}" build budget.con -o "budget-$backend/" --backend "$backend" \
      >"$project_dir/stdout" 2>"$project_dir/stderr" || rc=$?
    display=LLVM
    [ "$backend" = lcb ] && display=LCB
    printf 'BACKEND-LIMIT: incomplete (%s backend: SSA checking: attempted tick 64,000,001 exceeds `budgets.ssa-work-ticks` = 64,000,000 in `Concrete.toml`)\n' \
      "$display" >"$project_dir/expected-stderr"
    if [ "$rc" = 2 ] && [ ! -e "$project_dir/budget-$backend" ] && [ ! -s "$project_dir/stdout" ] &&
        cmp -s "$project_dir/expected-stderr" "$project_dir/stderr"; then
      echo "ok   CLI SSA work limit [$backend]: over the default refused with status 2 naming the key"
    else
      echo "FAIL CLI SSA work limit [$backend]: expected status 2 and the SSA refusal, got $rc"
      cat "$project_dir/stderr"
      fail=1
    fi
  done
  rm -f "$project_dir/budget.con"
  # The SSA work limit override through the CLI (docs/decisions.md#decided-2026-12-06-language-rules-pin),
  # on each backend with the same over-default program: a tight override trips Profile.maxSSAWork
  # (status 2, the attempted tick and the configured limit); a sufficient one above the default,
  # written with TOML digit separators (200_000_000), publishes a runnable executable that returns
  # 40 and reports version 0.1; and the missing-pin, unsupported-pin (also beside a table only a
  # later version could define), malformed-pin and unknown-table manifests refuse with status 1
  # before compilation, leaving that published output unchanged.
  pinned_dir="$work/project-pinned"
  mkdir -p "$pinned_dir"
  write_ssa_budget_program "$pinned_dir/budget.con"
  pinned_cli=(bash -c 'cd "$1" && shift && exec "$@"' _ "$pinned_dir" "$root/.lake/build/bin/concrete")
  pin='language-rules-version = "0.1"\n'
  for backend in llvm lcb; do
    display=LLVM
    [ "$backend" = lcb ] && display=LCB
    out="override-$backend"
    # The header, dotted-key and inline-table forms of the budgets table set the same limit.
    for form in '[budgets]\nssa-work-ticks = 1000\n' 'budgets.ssa-work-ticks = 1000\n' \
        'budgets = { ssa-work-ticks = 1_000 }\n'; do
      printf "$pin$form" >"$pinned_dir/Concrete.toml"
      rc=0
      bounded "$native_secs" "${pinned_cli[@]}" build budget.con -o "$out/" --backend "$backend" \
        >"$pinned_dir/stdout" 2>"$pinned_dir/stderr" || rc=$?
      printf 'BACKEND-LIMIT: incomplete (%s backend: SSA checking: attempted tick 1,001 exceeds `budgets.ssa-work-ticks` = 1,000 in `Concrete.toml`)\n' \
        "$display" >"$pinned_dir/expected-stderr"
      if [ "$rc" = 2 ] && [ ! -e "$pinned_dir/$out" ] && [ ! -s "$pinned_dir/stdout" ] &&
          cmp -s "$pinned_dir/expected-stderr" "$pinned_dir/stderr"; then
        echo "ok   CLI SSA work override [$backend]: a tight budgets.ssa-work-ticks ($form) refuses with status 2"
      else
        echo "FAIL CLI SSA work override [$backend]: expected status 2 at 1,000 ticks ($form), got $rc"
        cat "$pinned_dir/stderr"
        fail=1
      fi
    done
    printf "$pin"'[budgets]\nssa-work-ticks = 200_000_000\n' >"$pinned_dir/Concrete.toml"
    rc=0
    bounded "$native_secs" "${pinned_cli[@]}" build budget.con -o "$out/" --backend "$backend" \
      >"$pinned_dir/stdout" 2>"$pinned_dir/stderr" || rc=$?
    status=missing
    if [ "$rc" = 0 ] && [ -x "$pinned_dir/$out/$backend.exe" ]; then
      observe "$pinned_dir/$out/$backend.exe" "$pinned_dir/native" 10 20
      status=$(cat "$pinned_dir/native.status")
    fi
    if [ "$rc" = 0 ] && [ ! -s "$pinned_dir/stderr" ] &&
        [ "$(cat "$pinned_dir/stdout")" = 'language-rules version 0.1' ] &&
        (cd "$pinned_dir/$out" && sha256sum --quiet -c "$backend.link.sha256") &&
        [ "$status" = 40 ] && [ ! -s "$pinned_dir/native.stdout" ] && [ ! -s "$pinned_dir/native.stderr" ]; then
      echo "ok   CLI SSA work override [$backend]: budgets.ssa-work-ticks above the default publishes a runnable executable"
    else
      echo "FAIL CLI SSA work override [$backend]: expected status 0, version 0.1 and exit 40, got $rc and $status"
      cat "$pinned_dir/stdout" "$pinned_dir/stderr"
      fail=1
    fi
    if [ "$rc" = 0 ]; then
      (cd "$pinned_dir/$out" && find . -type f -print0 | sort -z | xargs -0 sha256sum) >"$pinned_dir/published"
      for refused in missing unsupported future future_values malformed unknown; do
        case "$refused" in
          missing)
            printf '[budgets]\nssa-work-ticks = 200000000\n' >"$pinned_dir/Concrete.toml"
            expected="MANIFEST-PIN: Concrete.toml is missing required key 'language-rules-version' (supported value \"0.1\") [rule ConcreteSpec.Project.LanguagePinAccepted@1, Concrete.toml, bytes 0..0]" ;;
          unsupported)
            printf 'language-rules-version = "0.2"\n[budgets]\nssa-work-ticks = 200000000\n' >"$pinned_dir/Concrete.toml"
            expected="MANIFEST-PIN: Concrete.toml key 'language-rules-version' requests \"0.2\". This compiler supports \"0.1\". [rule ConcreteSpec.Project.LanguagePinAccepted@1, Concrete.toml, bytes 25..30]" ;;
          future)
            printf 'language-rules-version = "0.2"\n[policy]\n' >"$pinned_dir/Concrete.toml"
            expected="MANIFEST-PIN: Concrete.toml key 'language-rules-version' requests \"0.2\". This compiler supports \"0.1\". [rule ConcreteSpec.Project.LanguagePinAccepted@1, Concrete.toml, bytes 25..30]" ;;
          future_values)
            printf 'language-rules-version = "0.2"\n[policy]\nx = 1.5\nwhen = 1979-05-27T07:32:00Z\n[[workspace.members]]\n' >"$pinned_dir/Concrete.toml"
            expected="MANIFEST-PIN: Concrete.toml key 'language-rules-version' requests \"0.2\". This compiler supports \"0.1\". [rule ConcreteSpec.Project.LanguagePinAccepted@1, Concrete.toml, bytes 25..30]" ;;
          malformed)
            printf 'language-rules-version = "0.1.0"\n[budgets]\nssa-work-ticks = 200000000\n' >"$pinned_dir/Concrete.toml"
            expected="MANIFEST-VALUE: Concrete.toml key 'language-rules-version' must be a string in canonical MAJOR.MINOR form, for example \"0.1\" [rule ConcreteSpec.Project.Manifest.LanguageRulesVersionValueAccepted@1, Concrete.toml, bytes 25..32]" ;;
          unknown)
            printf "$pin"'[budgets]\nssa-work-ticks = 200000000\n[policy]\n' >"$pinned_dir/Concrete.toml"
            expected="MANIFEST-KEY: Concrete.toml has unknown table '[policy]' [rule ConcreteSpec.Project.Manifest.SchemaItemKnown@3, Concrete.toml, bytes 69..75]" ;;
        esac
        rc=0
        bounded "$native_secs" "${pinned_cli[@]}" build budget.con -o "$out/" --backend "$backend" \
          >"$pinned_dir/stdout" 2>"$pinned_dir/stderr" || rc=$?
        printf '%s\n' "$expected" >"$pinned_dir/expected-stderr"
        if [ "$rc" = 1 ] && [ ! -s "$pinned_dir/stdout" ] && cmp -s "$pinned_dir/expected-stderr" "$pinned_dir/stderr" &&
            (cd "$pinned_dir/$out" && find . -type f -print0 | sort -z | xargs -0 sha256sum) |
              cmp -s "$pinned_dir/published" -; then
          echo "ok   CLI manifest refusal [$backend]: $refused pin or table refuses with status 1, publishing nothing"
        else
          echo "FAIL CLI manifest refusal [$backend]: $refused: expected status 1 and the diagnostic, got $rc"
          cat "$pinned_dir/stderr"
          fail=1
        fi
      done
    fi
  done
  # A pin-only manifest builds with the default limit on each backend and reports version 0.1.
  printf "$pin" >"$pinned_dir/Concrete.toml"
  printf 'fn main() -> u8 { return 42; }\n' >"$pinned_dir/answer.con"
  for backend in llvm lcb; do
    build "pin-only manifest ($backend)" "$pinned_dir/pin-only-$backend.log" bounded "$native_secs" \
      "${pinned_cli[@]}" build answer.con -o "pin-only-$backend/" --backend "$backend"
    has_match -Fx 'language-rules version 0.1' <"$pinned_dir/pin-only-$backend.log"
    (cd "$pinned_dir/pin-only-$backend" && sha256sum -c "$backend.link.sha256")
    observe "$pinned_dir/pin-only-$backend/$backend.exe" "$pinned_dir/native" 10 20
    test "$(cat "$pinned_dir/native.status")" = 42
    test ! -s "$pinned_dir/native.stdout"
    test ! -s "$pinned_dir/native.stderr"
  done
  echo "ok   pin-only manifest builds both backends with version 0.1"
  check_bound_build() {
    local dest=$1
    shift
    build "standalone bound launcher ($dest)" "$project_dir/$dest.log" bounded "$native_secs" "${cli[@]}" \
      build answer.con -o "$dest/" "$@"
    has_match -Fx 'language-rules version 0.1' <"$project_dir/$dest.log"
  }
  expected_receipt="$project_dir/runtime-premises.expected"
  # The catalog projection writes the receipt to its own output file, never through stdout.
  receipt_lean=scripts/checks/compiler/runtime_premises.lean
  if ! bounded "$emit_secs" lake lean "$receipt_lean" -- --run "$receipt_lean" "$expected_receipt" \
      >"$project_dir/runtime-premises.log" 2>&1; then
    cat "$project_dir/runtime-premises.log" >&2
    echo "FAIL writing the expected runtime receipt" >&2
    exit 1
  fi
  if [ ! -s "$expected_receipt" ]; then
    cat "$project_dir/runtime-premises.log" >&2
    echo "FAIL the expected runtime receipt is missing or empty" >&2
    exit 1
  fi
  check_runtime_receipt() {
    cmp -s "$expected_receipt" "$1"
  }
  check_bound_image() {
    local dest=$1
    local backend=$2
    (cd "$project_dir/$dest" && sha256sum -c "$backend.link.sha256")
    if ! check_runtime_receipt "$project_dir/$dest/runtime-premises.txt"; then
      echo "FAIL $dest: missing or mismatched runtime-premises.txt" >&2
      exit 1
    fi
    observe "$project_dir/$dest/$backend.exe" "$project_dir/native" 10 20
    test "$(cat "$project_dir/native.status")" = 42
    test ! -s "$project_dir/native.stdout"
    test ! -s "$project_dir/native.stderr"
  }
  check_bound_build output
  check_bound_image output llvm
  check_bound_image output lcb
  receipt="$project_dir/output/runtime-premises.txt"
  sed '1s/^premise P_loader /premise P_lean_runtime /' "$receipt" \
    >"$project_dir/runtime-premises.substituted"
  if cmp -s "$receipt" "$project_dir/runtime-premises.substituted"; then
    echo "FAIL runtime premise substitution did not change the receipt" >&2
    exit 1
  fi
  if check_runtime_receipt "$project_dir/runtime-premises.substituted"; then
    echo "FAIL runtime receipt accepted a substituted premise ID" >&2
    exit 1
  fi
  echo "ok   runtime receipt rejects a substituted premise ID"
  mkdir -p "$project_dir/scripts/checks/lib" "$project_dir/.lake/packages/lean-compiler-backend/.lake/build/bin"
  for local_tool in scripts/checks/lib/slice0_native.sh .lake/packages/lean-compiler-backend/.lake/build/bin/lcb; do
    printf '#!/usr/bin/env bash\ntouch project-tool-ran\nexit 99\n' >"$project_dir/$local_tool"
    chmod +x "$project_dir/$local_tool"
  done
  check_bound_build lcb-only --backend lcb
  check_bound_image lcb-only lcb
  check_bound_build llvm-only --backend llvm
  check_bound_image llvm-only llvm
  test ! -e "$project_dir/project-tool-ran"

  cat >"$project_dir/clang-control" <<'EOF'
#!/usr/bin/env bash
set -eu
for arg in "$@"; do
  case "$CONTROL:$arg" in
    fail:launcher.ll|lcb-fail:lcb_rt.s) exit 79 ;;
    substitute-ir:launcher.ll) cp -- "$REPLACEMENT/launcher.ll" launcher.ll ;;
    substitute-object:launcher.ll) cp -- "$REPLACEMENT/component.o" component.o ;;
    substitute-llvm-image:llvm.exe) cp -- "$REPLACEMENT/llvm.exe" llvm.exe; exit 0 ;;
    substitute-lcb-image:lcb.exe) cp -- "$REPLACEMENT/llvm.exe" lcb.exe; exit 0 ;;
    substitute-lcb-object:lcb.exe) "$REAL_CLANG" "$@"; cp -- lcb_rt.o lcb_body.o; exit 0 ;;
    late-llvm-input:lcb.exe) cp -- "$REPLACEMENT/launcher.ll" launcher.ll ;;
    late-lcb-input:launcher.ll) printf '\n' >>lcb_body.s ;;
    late-inventory:lcb.exe) rm -- llvm.link.sha256 ;;
  esac
done
exec "$REAL_CLANG" "$@"
EOF
  # The native helper clears the tool environment. Bake control parameters into its
  # private wrapper rather than relying on ambient flags for the real invocation.
  for control in fail lcb-fail substitute-ir substitute-object substitute-llvm-image substitute-lcb-image \
      substitute-lcb-object late-llvm-input late-lcb-input late-inventory; do
    wrapper="$project_dir/clang-$control"
    {
      printf '#!/usr/bin/env bash\nCONTROL=%q\nREPLACEMENT=%q\nREAL_CLANG=%q\n' \
        "$control" "$work/slice1-link/trap" "$CONCRETE_SLICE0_CLANG"
      tail -n +2 "$project_dir/clang-control"
    } >"$wrapper"
    chmod +x "$wrapper"
    case "$control" in
      lcb-fail|substitute-lcb-*) backend_args=(--backend lcb) ;;
      late-*) backend_args=() ;;
      *) backend_args=(--backend llvm) ;;
    esac
    rc=0
    CONCRETE_SLICE0_CLANG="$wrapper" bounded "$native_secs" "${cli[@]}" \
      build answer.con -o "$control/" "${backend_args[@]}" \
      >"$project_dir/$control.log" 2>&1 || rc=$?
    test ! -e "$project_dir/$control"
    if [[ "$control" = *fail ]]; then
      test "$rc" = 2
      has_match -F "native build helper exited with status 79" <"$project_dir/$control.log"
    else
      test "$rc" = 2
      case "$control" in
        substitute-ir) has_match -F 'launcher.ll: FAILED' <"$project_dir/$control.log" ;;
        substitute-object) has_match -F 'component.o: FAILED' <"$project_dir/$control.log" ;;
        substitute-lcb-object) has_match -F 'lcb_body.o: FAILED' <"$project_dir/$control.log" ;;
        substitute-llvm-image|late-inventory)
          has_match -F 'llvm retained build differs from pinned replay' <"$project_dir/$control.log" ;;
        substitute-lcb-image)
          has_match -F 'lcb retained build differs from pinned replay' <"$project_dir/$control.log" ;;
        late-llvm-input)
          has_match -F 'staged link input changed during native build: launcher.ll' <"$project_dir/$control.log" ;;
        late-lcb-input)
          has_match -F 'staged link input changed during native build: lcb_body.s' <"$project_dir/$control.log" ;;
      esac
    fi
  done
  echo "ok   standalone version, native split build, failure and substitution before publication"
fi
if [ "$shard" = gates ]; then
  echo "tests: gates shard, $count backend runs (controls included)"
  exit "$fail"
fi
# The emitter imports the narrow `Concrete.Stages`, not the library root `Concrete`. Every emitted
# output (each file, the status and both streams) of every manifest row, the loop and the invalid
# control must equal the output of the same emitter under `import Concrete`: no module outside the
# narrowed closure (an instance, an attribute, an equation realization) may change what it emits.
emitter_file=scripts/checks/compiler/slice0_bir.lean
full_emitter_file="$work/slice0_bir_full.lean"
[ "$(head -1 "$emitter_file")" = "import Concrete.Stages" ] ||
  { echo "FAIL emitter import: the first line of $emitter_file is not 'import Concrete.Stages'"; exit 1; }
sed '1s/^import Concrete\.Stages$/import Concrete/' "$emitter_file" >"$full_emitter_file"
[ "$(head -1 "$full_emitter_file")" = "import Concrete" ] &&
  cmp -s <(tail -n +2 "$emitter_file") <(tail -n +2 "$full_emitter_file") ||
  { echo "FAIL emitter import: the full-import variant differs beyond its import"; exit 1; }
compiled_emitter "$work/emitter-full" "$full_emitter_file"
full_emitter=("${compiled[@]}")
emit_compared=0
# emit_twice NAME NARROW-DIR FULL-DIR CMD...: run CMD (an emit through the `emitter` array) with the
# narrow emitter into NARROW-DIR and with the full-import emitter into FULL-DIR, capturing each run's
# exit status and streams; replay the narrow run's streams and fail as it did; then require the two
# runs' statuses, streams and written files (a refused source writes none) to be equal byte for byte.
emit_twice() {
  local name=$1
  local narrow=$2
  local full=$3
  local rc=0
  shift 3
  local streams="$work/emit-streams/$name"
  mkdir -p "$streams/narrow" "$streams/full"
  "$@" "$narrow" >"$streams/narrow/stdout" 2>"$streams/narrow/stderr" || rc=$?
  echo "$rc" >"$streams/narrow/status"
  cat "$streams/narrow/stdout"
  cat "$streams/narrow/stderr" >&2
  [ "$rc" = 0 ] || exit "$rc"
  rc=0
  (emitter=("${full_emitter[@]}"); "$@" "$full") >"$streams/full/stdout" 2>"$streams/full/stderr" || rc=$?
  echo "$rc" >"$streams/full/status"
  local differs=0
  diff -r "$streams/narrow" "$streams/full" >"$work/full-import.diff" || differs=1
  if [ -e "$narrow" ] || [ -e "$full" ]; then
    diff -r "$narrow" "$full" >>"$work/full-import.diff" || differs=1
  fi
  if [ "$differs" = 1 ]; then
    head -40 "$work/full-import.diff"
    echo "FAIL $name: the emitter's output under import Concrete.Stages differs from import Concrete"
    fail=1
  fi
  emit_compared=$((emit_compared + 1))
}
# The emit commands, with the output directory last.
emit_row_into() { emit_slice0_row "$1" "$2" "$5" "$3" "$4"; }
emit_control_into() { "${emitter[@]}" "$1" "$3" "$2"; }
while IFS=$'\t' read -r name program expect; do
  d="$work/ex/$name"
  if [[ "$program" == cli:* ]]; then
    if [ "${CONCRETE_TEST_EMIT_ONLY:-0}" != 1 ]; then
      check_cli_case "$name" "$program" "$d" "$expect"
      examples=$((examples + 1))
    fi
    continue
  fi
  emit_twice "$name" "$d" "$work/full/$name" emit_row_into "$test_manifest" "$program" "$target" "$expect"
  # An exit or trap row writes its artifacts, so the comparison above is never between two empty
  # runs; every other form (refuse, pending-refusal, llvm: a backend-limit refusal) is observed
  # through status and streams alone and writes none (the downstream checks, which see this too,
  # are skipped under EMIT_ONLY).
  case "$expect" in
    "exit "*|"trap "*)
      if [ ! -d "$d" ] || [ -z "$(ls -A "$d")" ]; then
        echo "FAIL $name: the emitter wrote no output for expectation '$expect'"; fail=1
      fi ;;
    *)
      if [ -e "$d" ]; then
        echo "FAIL $name: the emitter wrote output for expectation '$expect', which writes none"; fail=1
      fi ;;
  esac
  if [ "${CONCRETE_TEST_EMIT_ONLY:-0}" = 1 ]; then continue; fi
  case "$expect" in
    "llvm "*) check_backend_limit "$program" "$d" "$expect" ;;
    "refuse "*|"pending-refusal "*)
      mkdir -p "$d"
      read -r form status kind _ <<<"$expect"
      case "$form $kind" in
        "pending-refusal syntax"|"refuse unexpected_token") code=SYNTAX ;;
        "pending-refusal unsupported_form"|"refuse non_decimal_literal"|"refuse outside_production") code=SLICE-0 ;;
        *) code=CORE-CHECK ;;
      esac
      check_cli_diagnostic "$name" "$d/cli" "refuse $status $code" "${project_cli[@]}" \
        build "${program#con:}" -o "$d/out"
      if [ -e "$d/out" ] || [ -L "$d/out" ]; then
        echo "FAIL $name: refused build created an output path"
        fail=1
      fi
      ;;
    *) check "$name" "$d" 10 20 ;;
  esac
  examples=$((examples + 1))
done <<<"$rows"
if [ "${CONCRETE_TEST_EMIT_ONLY:-0}" = 1 ]; then exit "$fail"; fi
help_rc=0
bounded "$native_secs" "$cli_bin" help >"$work/ctl/help.stdout" 2>"$work/ctl/help.stderr" || help_rc=$?
count=$((count + 1))
# The canonical invalid-backend row also specifies the successful help text.
awk -F '\t' '$2 == "cli:invalid-backend" && sub(/^diagnostic 3 USAGE /, "", $3) {
  print $3
  count++
}
END { if (count != 1) exit 1 }
' "$root/tests/manifest.tsv" >"$work/ctl/help.expected"
if [ "$help_rc" = 0 ] && [ ! -s "$work/ctl/help.stderr" ] &&
    cmp -s "$work/ctl/help.expected" "$work/ctl/help.stdout"; then
  echo "ok   CLI help: status 0"
else
  echo "FAIL CLI help: expected status 0, usage on stdout, and empty stderr" >&2
  fail=1
fi
check_cli_output_failure cli-help-stdout 1 "$cli_bin" help
check_cli_output_failure cli-usage-stderr 2 "$cli_bin" invalid-command

# A successful helper emits enough stdout to fail during the write even when buffered.
helper_project="$work/ctl/output-project"
helper_install="$work/ctl/output-installation"
mkdir -p "$helper_project/tests/slice0"
cp "$root/tests/slice0/answer.con" "$helper_project/tests/slice0/"
private_cli_installation "$helper_install"
publish_lib="$helper_install/scripts/checks/lib"
publish_cli=(bash -c 'cd "$1" && shift && exec "$@"' _ "$helper_project" "$helper_install/.lake/build/bin/concrete")
# The CLI asks the helper for the target first; the fake answers that from the real helper.
printf '%s\n' "[ \"\${1:-}\" != target ] || exec bash '$root/scripts/checks/lib/slice0_native.sh' target" \
  'head -c 65536 /dev/zero | tr "\000" x' >"$publish_lib/slice0_native.sh"
check_cli_output_failure cli-helper-stdout 1 "${publish_cli[@]}" \
  build tests/slice0/answer.con -o "$helper_project/out" --backend llvm
cp "$root/scripts/checks/lib/slice0_native.sh" "$publish_lib/"

# The real helper and pinned replay are quiet. Fail the CLI's own version write.
first_out="$helper_project/first-output"
check_cli_output_failure cli-version-stdout-first 1 "${publish_cli[@]}" \
  build tests/slice0/answer.con -o "$first_out" --backend llvm
if [ -e "$first_out" ]; then
  echo "FAIL CLI version write: failed first build installed a generation"
  fail=1
fi

# Rebuild over a known generation. Inject publication faults through a private installation.
publish_out="$helper_project/out"
publish_build=(build tests/slice0/answer.con -o "$publish_out" --backend llvm)
mkdir -p "$work/ctl/previous" "$publish_out"
for artifact in component.ll component.o launcher.ll launcher.o llvm.link.sha256 llvm.exe runtime-premises.txt lcb.exe; do
  printf 'old %s\n' "$artifact" >"$work/ctl/previous/$artifact"
done
cp "$work/ctl/previous/"* "$publish_out/"

check_cli_output_failure cli-version-stdout-rebuild 1 "${publish_cli[@]}" "${publish_build[@]}"
if ! diff -r "$work/ctl/previous" "$publish_out"; then
  echo "FAIL CLI version write: failed rebuild replaced the previous generation"
  fail=1
fi

mv "$publish_lib/slice0_publish.py" "$publish_lib/publisher.py"
cat >"$publish_lib/slice0_publish.py" <<'PYTHON'
import errno
import os
from pathlib import Path
import sys

import publisher

fault = os.environ.get("PUBLICATION_CONTROL")
if fault == "second-move":
    rename = Path.rename

    def block_second_move(source, destination):
        if source.name == "component.o":
            first = destination.parent / "component.ll"
            assert first.stat().st_size > 0
            assert not (source.parent / first.name).exists()
            destination.unlink()
            destination.mkdir()
            try:
                return rename(source, destination)
            except OSError as error:
                assert error.errno in (errno.EISDIR, errno.ENOTDIR)
                raise OSError(error.errno, "second artifact rename rejected directory target", destination) from error
        return rename(source, destination)

    Path.rename = block_second_move
elif fault == "ambiguous-alias":
    original_stat = os.stat
    output = Path(sys.argv[2])
    identity = output.stat()

    def stat_output(path, *, dir_fd=None, follow_symlinks=True):
        if dir_fd is not None and path == "component.o" and os.path.samestat(os.fstat(dir_fd), identity):
            path = "LLVM.old"
        return original_stat(path, dir_fd=dir_fd, follow_symlinks=follow_symlinks)

    os.stat = stat_output
elif fault in ("lookup-mismatch", "lookup-unknown") and sys.argv[1] == "publish":
    output = Path(sys.argv[2])
    identity = output.stat()

    def lookup_rules(fd, *_):
        is_output = os.path.samestat(os.fstat(fd), identity)
        if is_output and fault == "lookup-unknown":
            raise OSError(errno.EIO, "injected lookup probe failure")
        return "simulated", is_output

    publisher.linux_lookup_rules = lookup_rules
    publisher.macos_lookup_rules = lookup_rules
elif fault == "lookup-unknown-new":
    def unknown_lookup(fd, *_):
        raise OSError(errno.EIO, "injected first-build lookup probe failure")

    publisher.linux_lookup_rules = unknown_lookup
    publisher.macos_lookup_rules = unknown_lookup

    def unexpected_staging(*args, **kwargs):
        raise AssertionError("allocated staging before the lookup probe")

    publisher.tempfile.mkdtemp = unexpected_staging
elif fault == "exchange":
    def fail_exchange(parent_fd, candidate, output):
        fd = os.open(candidate, os.O_RDONLY | os.O_DIRECTORY, dir_fd=parent_fd)
        try:
            assert set(os.listdir(fd)) == {
                "component.ll", "component.o", "launcher.ll", "launcher.o",
                "llvm.link.sha256", "llvm.exe", "runtime-premises.txt", "lcb.exe",
            }
        finally:
            os.close(fd)
        raise OSError(errno.EIO, "injected directory exchange failure")

    publisher.exchange = fail_exchange

try:
    publisher.main(sys.argv[1:])
except (OSError, ValueError) as error:
    sys.exit(str(error))
PYTHON
for fault in second-move exchange lookup-mismatch lookup-unknown; do
  case "$fault" in
    second-move) detail='second artifact rename rejected directory target' ;;
    exchange) detail='injected directory exchange failure' ;;
    lookup-mismatch) detail='name-lookup rules differ' ;;
    lookup-unknown) detail='injected lookup probe failure' ;;
  esac
  log="$work/ctl/publication-$fault"
  check_cli_diagnostic "CLI publication failure ($fault)" "$log" "refuse 2 TOOL-FAILURE" --reports-version \
    env PUBLICATION_CONTROL="$fault" "${publish_cli[@]}" "${publish_build[@]}"
  if ! diff -r "$work/ctl/previous" "$publish_out" ||
      ! has_match -E '^TOOL-FAILURE: incomplete \(publish build outputs: ' <"$log.stderr" ||
      ! has_match -F "$detail" <"$log.stderr"; then
    echo "FAIL $fault: publication failure did not preserve the previous generation"
    fail=1
  fi
done

mv "$publish_out/component.o" "$publish_out/LLVM.old"
ln "$publish_out/LLVM.old" "$publish_out/keep"
log="$work/ctl/publication-ambiguous-alias"
check_cli_diagnostic "CLI publication failure (ambiguous alias)" "$log" "refuse 2 TOOL-FAILURE" --reports-version \
  env PUBLICATION_CONTROL=ambiguous-alias "${publish_cli[@]}" "${publish_build[@]}"
if ! cmp -s "$work/ctl/previous/component.o" "$publish_out/keep" ||
    ! [ "$publish_out/LLVM.old" -ef "$publish_out/keep" ] ||
    ! has_match -F 'cannot identify the build output entry: component.o' <"$log.stderr"; then
  echo "FAIL ambiguous alias: expected an unchanged hard link and an identification failure"
  fail=1
fi
rm "$publish_out/keep"
mv "$publish_out/LLVM.old" "$publish_out/component.o"
if ! diff -r "$work/ctl/previous" "$publish_out"; then
  echo "FAIL ambiguous alias: publication failure did not preserve the previous generation"
  fail=1
fi

new_output="$helper_project/new-parent/nested/out"
log="$work/ctl/publication-lookup-unknown-new"
cp "$publish_lib/slice0_native.sh" "$work/ctl/native-success.sh"
# The target query precedes the lookup probe; only a native build would be out of order.
printf '%s\n' "[ \"\${1:-}\" != target ] || exec bash '$work/ctl/native-success.sh' target" \
  'touch native-ran-before-lookup' 'exit 99' >"$publish_lib/slice0_native.sh"
check_cli_diagnostic "CLI first build with unknown lookup rules" "$log" "refuse 2 TOOL-FAILURE" \
  env PUBLICATION_CONTROL=lookup-unknown-new "${publish_cli[@]}" \
  build tests/slice0/answer.con -o "$new_output" --backend llvm
if [ -e "$helper_project/new-parent" ] ||
    [ -e "$helper_project/native-ran-before-lookup" ] ||
    ! has_match -F 'injected first-build lookup probe failure' <"$log.stderr"; then
  echo "FAIL first build with unknown lookup rules: expected refusal before staging and native build"
  fail=1
fi
mv "$work/ctl/native-success.sh" "$publish_lib/slice0_native.sh"

mv "$publish_lib/publisher.py" "$publish_lib/slice0_publish.py"
build "CLI atomic rebuild" "$work/ctl/publication-success.log" bounded "$native_secs" \
  "${publish_cli[@]}" "${publish_build[@]}"
if cmp -s "$work/ctl/previous/component.ll" "$publish_out/component.ll" ||
    ! (cd "$publish_out" && sha256sum --quiet --strict -c llvm.link.sha256) ||
    [ ! -x "$publish_out/llvm.exe" ] ||
    ! cmp -s "$work/ctl/previous/lcb.exe" "$publish_out/lcb.exe" ||
    [ -n "$(find "$helper_project" -maxdepth 1 -name '.concrete-build.*' -print)" ]; then
  echo "FAIL CLI atomic rebuild: expected the new LLVM set and the previous LCB executable"
  fail=1
else
  echo "ok   CLI atomic rebuild preserves the unselected backend"
fi

mkdir -p "$helper_project/target/nested" "$helper_project/target/out"
ln -s target/nested "$helper_project/link"
printf '%s\n' requested-old >"$helper_project/target/out/component.o"
cp "$publish_out/component.o" "$work/ctl/expected-component.o"
printf '%s\n' sibling-old >"$work/ctl/sibling-component.o"
cp "$work/ctl/sibling-component.o" "$publish_out/component.o"
build "CLI output through ancestor symlink and dot-dot" "$work/ctl/publication-dot-dot.log" bounded "$native_secs" \
  "${publish_cli[@]}" build tests/slice0/answer.con -o "$helper_project/link/../out" --backend llvm
if ! cmp -s "$work/ctl/sibling-component.o" "$publish_out/component.o" ||
    ! cmp -s "$helper_project/target/out/component.o" "$work/ctl/expected-component.o" ||
    ! (cd "$helper_project/target/out" && sha256sum --quiet --strict -c llvm.link.sha256); then
  echo "FAIL CLI symlink and dot-dot: expected only the requested output to be replaced"
  fail=1
else
  echo "ok   CLI symlink and dot-dot publish to the requested output"
fi

build "CLI first build with missing ancestors" "$work/ctl/publication-first-build.log" bounded "$native_secs" \
  "${publish_cli[@]}" build tests/slice0/answer.con -o "$new_output" --backend llvm
if ! (cd "$new_output" && sha256sum --quiet --strict -c llvm.link.sha256) ||
    [ ! -x "$new_output/llvm.exe" ] ||
    [ ! -s "$new_output/component.ll" ]; then
  echo "FAIL CLI first build: expected the full LLVM generation under the new ancestors"
  fail=1
else
  echo "ok   CLI first build publishes the full generation with its missing ancestors"
fi

build "publication case aliases" "$work/ctl/publication-case.log" bounded 30 \
  python3 -B scripts/checks/compiler/slice0_publication_controls.py
cat "$work/ctl/publication-case.log"

cp -R "$work/ctl/previous" "$work/ctl/symlink-target-before"
ln -s "$work/ctl/previous" "$helper_project/linked-out"
check_cli_diagnostic "CLI symlink output directory" "$work/ctl/linked-out" "refuse 2 TOOL-FAILURE" \
  "${publish_cli[@]}" build tests/slice0/answer.con -o "$helper_project/linked-out/." --backend llvm
if [ ! -L "$helper_project/linked-out" ] ||
    ! diff -r "$work/ctl/previous" "$work/ctl/symlink-target-before" ||
    ! has_match -F 'build output directory must be a real directory:' <"$work/ctl/linked-out.stderr"; then
  echo "FAIL CLI symlink output directory: expected rejection before staging"
  fail=1
fi

"${emitter[@]}" backend-profile
emit_twice control-loop "$work/ctl/loop" "$work/full/control-loop" emit_control_into loop "$target"
expected_timeout check control-loop "$work/ctl/loop" 1 1
emit_twice control-invalid "$work/ctl/invalid" "$work/full/control-invalid" emit_control_into invalid "$target"
check control-invalid-word "$work/ctl/invalid" 10 20
# The comparison distinguishes: two rows' outputs differ, and a single changed byte is reported.
# `diff` must report a difference (exit 1) between two existing directories: a missing directory
# (exit 2) proves nothing.
differ_exactly() { # differ_exactly CONTROL LEFT RIGHT
  local rc=0
  if [ ! -d "$2" ] || [ ! -d "$3" ]; then
    echo "FAIL emitter import control $1: missing $2 or $3"; fail=1; return
  fi
  diff -rq "$2" "$3" >/dev/null || rc=$?
  [ "$rc" = 1 ] || { echo "FAIL emitter import control $1: diff exited $rc, expected 1"; fail=1; }
}
differ_exactly two-rows "$work/full/answer" "$work/full/boundary"
cp -R "$work/full/control-invalid" "$work/full/control-invalid-changed"
printf 'x' >>"$work/full/control-invalid-changed/status"
differ_exactly changed-status "$work/full/control-invalid" "$work/full/control-invalid-changed"
# The gate itself distinguishes: the answer row through emit_twice with a full-import emitter that
# writes one byte more into the status file must be reported (in a subshell, so its `fail` stays
# there). A comparison that stopped reaching the full-import emitter, both sides running the narrow
# one, would pass every row and fail this control.
planted_emitter_file="$work/slice0_bir_planted.lean"
sed '/IO\.FS\.writeFile (dir \/ "status")/s/(status ++ "\\n")/(status ++ "\\n\\n")/' \
  "$full_emitter_file" >"$planted_emitter_file"
if [ "$(diff "$full_emitter_file" "$planted_emitter_file" | grep -c '^>')" != 1 ] ||
    ! grep -qF 'IO.FS.writeFile (dir / "status") (status ++ "\n\n")' "$planted_emitter_file"; then
  echo "FAIL emitter import control planted: the one-byte variant of the status write did not apply"; exit 1
fi
IFS=$'\t' read -r _ answer_program answer_expect < <(grep -P '^answer\t' <<<"$rows")
planted_rc=0
(
  fail=0
  compiled_emitter "$work/emitter-planted" "$planted_emitter_file"
  full_emitter=("${compiled[@]}")
  emit_twice control-planted "$work/ctl/planted" "$work/full/control-planted" emit_row_into \
    "$test_manifest" "$answer_program" "$target" "$answer_expect"
  [ "$fail" = 1 ]
) >"$work/ctl/planted.log" 2>&1 || planted_rc=$?
if [ "$planted_rc" != 0 ] ||
    ! grep -qF "FAIL control-planted: the emitter's output under import Concrete.Stages differs from import Concrete" "$work/ctl/planted.log"; then
  cat "$work/ctl/planted.log"
  echo "FAIL emitter import control planted: a one-byte difference in the full-import output was not reported"; fail=1
fi
echo "ok   emitter under import Concrete.Stages equals import Concrete: $emit_compared emits (manifest rows, loop, invalid), status, streams and files; a planted one-byte full-import difference is reported"

# The comparison's own negative controls: each forged observation must be rejected.
e="$work/ctl/judge"; mkdir -p "$e"
echo 134 >"$e/status"; printf 'concrete: trap: x\n' >"$e/stderr"
forge() { # forge NAME STATUS STDERR-PRINTF STDOUT
  local o="$work/ctl/forged-$1"
  echo "$2" >"$o.status"; printf "$3" >"$o.stderr"; printf '%s' "$4" >"$o.stdout"
  echo "$o"
}
judge "$e" "$(forge same 134 'concrete: trap: x\n' '')" || { echo "FAIL judge rejects an exact match"; fail=1; }
for c in "no-newline|134|concrete: trap: x|" "extra-newline|134|concrete: trap: x\n\n|" \
         "wrong-status|1|concrete: trap: x\n|" "stray-stdout|134|concrete: trap: x\n|42" \
         "incomplete|incomplete||" "runner-failed|runner-failed||"; do
  IFS='|' read -r n s err out <<<"$c"
  if judge "$e" "$(forge "$n" "$s" "$err" "$out")"; then
    echo "FAIL judge accepts a forged observation: $n"; fail=1
  else
    echo "ok   judge rejects $n"
  fi
done

# Isolate the intentional watchdog failure from the gate's own bounded log.
(
  BOUNDED_LOG="$work/ctl/failed-watchdog.log"
  BOUNDED_EXEC="$work/ctl/nonexistent-watchdog.py"
  observe "$work/ctl/invalid/llvm.exe" "$work/ctl/failed-watchdog" 1 1
  [ "$(cat "$work/ctl/failed-watchdog.status")" = runner-failed ] &&
    ! judge "$work/ctl/loop" "$work/ctl/failed-watchdog"
) && echo "ok   observe distinguishes a failed watchdog from timeout" ||
  { echo "FAIL observe: watchdog failure was not classified separately"; fail=1; }

for unavailable in runner-failed unsupported-profile; do
  echo "$unavailable" >"$e/status"
  : >"$e/stderr"
  if judge "$e" "$(forge "$unavailable" "$unavailable" '' '')"; then
    echo "FAIL judge accepts $unavailable as an observation"
    fail=1
  else
    echo "ok   judge rejects $unavailable even when the expected status matches"
  fi
done

# The dual-route native process-run harness (checked and unchecked routes, LLVM and LCB, bound
# builds, pinned replay, runtime receipts and their controls) runs on every native leg against the
# selected manifest. Manifest control runs (CONCRETE_TEST_MANIFEST_SKIP_CONTROLS=1) skip it: the
# harness carries its own manifest controls.
if [ "${CONCRETE_TEST_MANIFEST_SKIP_CONTROLS:-0}" != 1 ]; then
  if CONCRETE_TEST_MANIFEST="$test_manifest" bash scripts/checks/compiler/dual_route_harness.sh; then
    echo "ok   dual-route harness"
  else
    echo "FAIL dual-route harness"
    fail=1
  fi
fi

[ "$examples" -gt 0 ] || { echo "tests: no examples ran" >&2; exit 1; }
echo "tests: $examples examples, $count backend runs (controls included)"
exit "$fail"
