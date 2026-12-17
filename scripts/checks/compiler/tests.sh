#!/usr/bin/env bash
# bounded_tool -l LOG reads LOG only after CMD, which writes it, has finished.
# shellcheck disable=SC2094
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
# CONCRETE_TEST_OUTCOMES names a file for the gate's outcome records (lib/slice0_common.sh's
# record_outcome); exit status 3 is INCOMPLETE. Every tool the gate needs (a Lake build, a Lean
# helper, the linker, a control's build, the public CLI, a nested gate) runs through bounded_tool
# (lib/bounded.sh) at a registered site (scripts/checks/compiler/wrong_compiler.lean, `toolSites`):
# its failure as a tool makes the gate INCOMPLETE, never a failed check.
#
# Shards (the CI Tests matrix, one job per shard and platform it runs on): `tests.sh gates` runs the builds
# and the standalone controls (rule registry through the lexer controls, CLI input and native
# split builds); `tests.sh rows` runs the manifest controls, every manifest row, the replay controls, the
# emitter-equality controls and the dual-route harness; `tests.sh verify` runs the
# `concrete verify` controls and the image census's kernel controls (`--kernel`), whose kernel runs take
# most of a job (CI runs it on x86-64 and aarch64-linux, not on macOS: memory, below); `tests.sh workspace` runs the
# whole-workspace Lean gates (import fidelity and the stage-interface controls), which build every
# module and run no native code, so CI runs that shard on Linux only. The reserved-binder fixture
# comparison runs in `gates`, the manifest/emitter inventory check in `rows`. `gates`, `rows` and
# `verify` build the driver; `workspace` does not. With no argument (`all`) it runs all four in one
# process. The four shards partition the gate: every check runs in exactly one of them.
set -euo pipefail
shard=${1:-all}
case "$shard" in
  all|gates|rows|verify|workspace) ;;
  *) echo "usage: tests.sh [all|gates|rows|verify|workspace]" >&2; exit 2 ;;
esac
# The workspace and verify shards emit nothing, so an emit-only run of either would check nothing:
# refused.
if [[ ( $shard == workspace || $shard == verify ) && ${CONCRETE_TEST_EMIT_ONLY:-0} == 1 ]]; then
  echo "tests.sh: the $shard shard has no emit-only mode" >&2
  exit 2
fi
# They run neither the emitter, LCB's command line nor a built executable: the shared setup builds
# nothing for them.
[[ $shard != workspace && $shard != verify ]] || slice0_lean_only=1
# The workspace shard's import fidelity step builds every module under the gate's address-space cap
# (it is not a `bounded` command). Lean reserves a 1 GiB stack for each thread it starts, and elaborating
# ConcreteChecks.StageInterfaces.Frontend.PrecedenceControls starts about 60 whatever
# LEAN_NUM_THREADS (1, 2 or 4) and the CPUs it may use (4 to 30): 63-70 GiB reserved, so under the
# default 64 GiB cap a cold build fails to create a thread. Shards that run it get 128.
[[ $shard != workspace && $shard != all ]] || : "${SLICE0_GATE_MEM_GB:=128}"
# shellcheck source=scripts/checks/lib/slice0_common.sh
source scripts/checks/lib/slice0_common.sh
# shellcheck source=scripts/checks/lib/has_match.sh
source scripts/checks/lib/has_match.sh
fail=0

# The whole-workspace Lean gates (workspace shard): import fidelity over every module the
# lakefile's targets build, and the stage-interface controls with their inventory of every Lean
# file under ConcreteChecks/. Both build every module and run no native code, so CI runs them
# once, on Linux (job "Tests (x86-64, workspace)"). Import fidelity builds every module it reads;
# the shard builds no driver, no emitter and no LCB executable (LCB's root module `Main` shares
# the compiler's name; import fidelity builds it after its audit, for its control).
if [[ $shard == workspace || ( $shard == all && ${CONCRETE_TEST_EMIT_ONLY:-0} != 1 ) ]]; then
  bounded_tool -c bounded_gate_class tests:import-fidelity bash scripts/checks/compiler/import_fidelity.sh
  # Lake reuses each topic's checked olean. Allow for a cold native runner.
  stage_controls=(python3 -I "$root/scripts/checks/compiler/stage_controls.py")
  build tests:stage-interface-controls -c bounded_helper_class stage-interface-controls "$work/stage-interface-controls.log" bounded 360 \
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
    build tests:stage-plant-baseline -c bounded_helper_class stage-interface-plant-baseline "$work/plant-baseline.log" bounded 60 "${stage_controls[@]}"
    reject_false_control() {
      local module=$1
      local rc=0
      shift
      bounded_tool -c lake_class -l "$work/plant.log" tests:stage-plant-control bounded 60 "$@" >"$work/plant.log" 2>&1 || rc=$?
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
    build tests:stage-plant-repaired -c bounded_helper_class stage-interface-plant-repaired "$work/plant-repaired.log" bounded 60 "${stage_controls[@]}"
    # Restore the old glob. The live root and sibling are still cached.
    test -s .lake/build/lib/lean/ConcreteChecks/StageInterfaces.olean
    test -s .lake/build/lib/lean/ConcreteChecks/Unlisted.olean
    sed -i 's/"ConcreteChecks\.+"/"ConcreteChecks.StageInterfaces.+"/' lakefile.toml
    rc=0
    bounded_tool -c bounded_helper_class -l "$work/plant.log" tests:stage-plant-glob bounded 60 "${stage_controls[@]}" >"$work/plant.log" 2>&1 || rc=$?
    if [[ $rc != 1 ]] || ! has_match -Fx "missing from ConcreteChecks.StageInterfaces: $root_module" <"$work/plant.log" ||
        ! has_match -Fx 'missing from ConcreteChecks.StageInterfaces: ConcreteChecks/Unlisted.lean' <"$work/plant.log"; then
      cat "$work/plant.log" >&2
      echo "FAIL stage-interface inventory: expected the old glob to omit the root and sibling" >&2
      exit 1
    fi
  )
  echo "ok   default and native builds reject false stage controls in the root, a new nested file and a sibling"
  echo "ok   stage-interface inventory detects omissions with a warm cache"
fi
if [[ $shard == workspace ]]; then
  echo "tests: workspace shard"
  exit 0
fi

# The trap row exercises exactly the expression masked by the reserved-binder refusal
# (gates shard).
fixture_dir=$(dirname "$test_manifest")
if [[ $shard == gates || $shard == all ]]; then
  sed 's/\bOption\b/number/g' "$fixture_dir/slice0/reserved_binder_trap.con" >"$work/legal-binder-trap.con"
  bounded_compare diff -u "$work/legal-binder-trap.con" "$fixture_dir/slice0/legal_binder_trap.con"
  echo "ok   reserved-binder trap fixture masks exactly the legal-binder expression"
fi

# Lake builds each control's imports from its header. For executable controls,
# Lean also needs the file as the argument to --run.
# Emit-only runs validate fixture expectations without building native executables.
if [[ ${CONCRETE_TEST_EMIT_ONLY:-0} != 1 ]]; then
  build tests:concrete-driver -c lake_class "concrete driver" "$work/cli-build.log" bounded 1800 lake build concrete
fi
# R-0754 image census (native_image_census.lean), compiled in its own workspace: interpreted, it takes
# minutes. `gates` runs its census of the images and `verify` its kernel controls; a run of both builds it once.
census_exe() {
  census_dir="$work/native-image-census"
  [[ ! -e $census_dir ]] || return 0
  mkdir -p "$census_dir"
  ln -s -- "$PWD" "$census_dir/workspace"
  cp -- scripts/checks/compiler/native_image_census.lean "$census_dir/Main.lean"
  cp -- scripts/checks/compiler/native_image_census.toml "$census_dir/lakefile.toml"
  cp -- lean-toolchain "$census_dir/lean-toolchain"
  build tests:native-image-census-exe -c lake_class native-image-census-exe "$work/native-image-census-exe.log" \
    bounded 1800 lake -d "$census_dir" build
}
# The `concrete verify` controls (verify shard) on the answer program of a project whose manifest is
# the language pin alone: each publication as built is accepted by every layer (the kernel's term, the
# compiled reproduction and, for an image with an image-validated receipt, the kernel's check of the
# image), and each copy changed in exactly one place is refused by the check
# it targets (the kernel's term, the reproduction or the inventory), naming it
# (verify_controls.lean, which makes the publications itself). Each verification runs the kernel:
# about 40 s and 8.4-9.1 GB per backend on x86-64, more than CI's 7 GB macOS runner has, so CI runs
# this shard on x86-64 and aarch64-linux; a run on aarch64-macos takes the controls' stated subset.
# The controls write straight to the log, which is printed however they end: bounded_run discards
# the output of a try that times out, and bounded_tool exits 3 on a tool failure or a timeout, here
# only from the subshell. After a first try that timed out, the second stops at once on the first's
# scratch directory (the controls refuse an existing WORK), with no answer: INCOMPLETE.
if [[ $shard == verify || ( $shard == all && ${CONCRETE_TEST_EMIT_ONLY:-0} != 1 ) ]]; then
  verify_project="$work/verify-project"
  mkdir -p "$verify_project"
  printf 'language-rules-version = "0.1"\n' >"$verify_project/Concrete.toml"
  printf 'fn main() -> u8 { return 42; }\n' >"$verify_project/answer.con"
  verify_lean=scripts/checks/compiler/verify_controls.lean
  verify_log="$work/verify-controls.log"
  verify_rc=0
  # shellcheck disable=SC2016
  (bounded_tool -c bounded_answer_class tests:verify-controls \
    bounded 3600 bash -c 'exec "$@" >>"$0" 2>&1' "$verify_log" \
    lake lean "$verify_lean" -- --run "$verify_lean" "$root/.lake/build/bin/concrete" \
    "$verify_project" answer.con "$work/verify") >>"$verify_log" 2>&1 || verify_rc=$?
  cat "$verify_log"
  case "$verify_rc" in
    0) ;;
    1) echo "FAIL concrete verify controls"; check_failed "concrete verify controls" ;;
    *) exit "$verify_rc" ;;
  esac
  # The kernel's check of the production images (`concrete verify`'s, native_image_census.lean,
  # kernelControls), after the controls above have ended, so that no two kernel runs share the runner's
  # memory: three accepted images and nine refusals, 340 s of kernel time and 5.6 GB on the x86-64
  # development host (2026-12-17). A host that builds no aarch64-linux image skips it.
  census_exe
  build tests:native-image-kernel -c bounded_helper_class native-image-kernel "$work/native-image-kernel.log" bounded 1200 \
    "$census_dir/.lake/build/bin/native-image-census" --kernel
  cat "$work/native-image-kernel.log"
  # The bound of the stack fact `concrete build` publishes, against a run on aarch64-linux hardware (the
  # one target with a final-image checker): stepped from the process's first instruction to its exit
  # under gdb (lib/stack_measure.py, a whole run), the stack pointer and every byte addressed must
  # reach below the first stack pointer, and by at most the bound. `deep.con` has a larger frame on LCB
  # than the answer program. The control stores 48 bytes below a stack pointer it never moves.
  if [ "$CONCRETE_NATIVE_TARGET" = aarch64-linux ]; then
    { printf 'fn main() -> u8 {\n  let a0: u8 = 0;\n'
      for i in $(seq 1 40); do printf '  let a%s: u8 = a%s + 1;\n' "$i" "$((i - 1))"; done
      printf '  return a40;\n}\n'; } >"$verify_project/deep.con"
    whole_run() { # EXE EXPECTED-STATUS
      STACK_EXPECT=$2 STACK_LIB="$root/scripts/checks/lib" \
        bounded 300 "${CONCRETE_SLICE0_GDB:?the Linux shell pins gdb}" -batch -nx \
        -x "$root/scripts/checks/lib/stack_measure.py" "$1" 2>&1 | tail -n 5 | cap_out || true
    }
    printf '%s\n' '.globl _start' '_start:' 'str x0, [sp, #-48]' 'mov x0, #7' 'mov x8, #93' 'svc #0' \
      >"$work/below-sp.s"
    build tests:below-sp below-sp "$work/below-sp.log" bounded 60 \
      "$CONCRETE_SLICE0_CLANG" -nostdlib -static -o "$work/below-sp.exe" "$work/below-sp.s"
    run=$(whole_run "$work/below-sp.exe" 7)
    count=$((${count:-0} + 1))
    if has_match -Fx 'measured 48' <<<"$run"; then
      echo "ok   control: an access 48 bytes below an unmoved stack pointer is measured"
    else
      echo "FAIL control: an access 48 bytes below an unmoved stack pointer: $run"
      check_failed "stack measurement below the stack pointer"
    fi
    for stack_case in answer:42 deep:40; do
      IFS=: read -r name expect <<<"$stack_case"
      out="$verify_project/stack-$name"
      bounded_tool -c cli_class -l "$out.log" tests:stack-bound-build \
        bounded 300 bash -c 'cd "$1" && exec "$2" build "$3" -o "$4"' _ \
        "$verify_project" "$root/.lake/build/bin/concrete" "$name.con" "stack-$name" >"$out.log" 2>&1
      for backend in llvm lcb; do
        bound=$(awk '$1 == "bound:" {print $2}' "$out/$backend.stack-fact")
        run=$(whole_run "$out/$backend.exe" "$expect")
        measured=$(awk '$1 == "measured" {print $2}' <<<"$run")
        count=$((${count:-0} + 1))
        if [ -n "$bound" ] && [ -n "$measured" ] && [ "$measured" -gt 0 ] && [ "$measured" -le "$bound" ]; then
          echo "ok   stack bound on this processor: $name [$backend]: measured $measured, bound $bound"
        else
          echo "FAIL stack bound on this processor: $name [$backend]: bound ${bound:-none}, run: $run"
          check_failed "stack bound on this processor: $name [$backend]"
        fi
      done
    done
  fi
fi
if [[ $shard == verify ]]; then
  echo "tests: verify shard"
  exit "$fail"
fi
if [[ ${CONCRETE_TEST_EMIT_ONLY:-0} != 1 && $shard != rows ]]; then
  # The publication qualification entry point (scripts/checks/compiler/publication_control.lean)
  # is no target of lakefile.toml: a second root defining `main` would share that name with `Main`
  # (import_fidelity.sh). It is built from a copy of lakefile.toml that adds only its executable,
  # over the same package directory and build artifacts. Only this shard
  # runs it (the publication controls below).
  { cat lakefile.toml
    printf '\n[[lean_exe]]\nname = "concrete-publication-control"\nroot = "publication_control"\n'
    printf 'srcDir = "scripts/checks/compiler"\nleanOptions = { autoImplicit = false }\n'
  } >"$work/publication-control.toml"
  build tests:publication-control -c lake_class "publication control" "$work/control-build.log" bounded 1800 \
    lake -d "$root" -f "$work/publication-control.toml" build concrete-publication-control
  # Exercise the standalone certificate before the census builds the full spec.
  build tests:grammar-certificate -c bounded_helper_class grammar-certificate "$work/grammar-certificate.log" bounded 240 \
    lake lean scripts/spec/grammar_certificate.lean -- --run scripts/spec/grammar_certificate.lean
  build tests:rule-registry -c lake_class rule-registry "$work/rule-registry.log" bounded 1800 \
    lake lean scripts/checks/compiler/rule_registry.lean
  echo "ok   slice-0 rule references and layout controls"
  build tests:local-binders -c bounded_helper_class local-binders "$work/local-binders.log" bounded 120 \
    lake lean scripts/checks/compiler/local_binders.lean -- --run scripts/checks/compiler/local_binders.lean
  echo "ok   builtin type and trait binder refusals through lexing, parsing and elaboration"
  # Exercise one golden in independent process environments, with distinct cwd and TMPDIR.
  encoding_control="$root/scripts/checks/compiler/artifact_encoding.lean"
  # Build the control's imports first: each run's log then holds only its own output, not
  # Lake's progress for modules no earlier gate built (the first run would log them alone).
  build tests:artifact-encoding-imports -c lake_class artifact-encoding-imports "$work/artifact-encoding-imports.log" bounded 1800 \
    lake setup-file "$encoding_control"
  for encoding_env in utc pacific; do
    encoding_dir="$work/artifact-$encoding_env"
    mkdir -p "$encoding_dir/tmp"
    cp "$root/lean-toolchain" "$encoding_dir/"
    if [[ $encoding_env == utc ]]; then
      encoding_tz=UTC0
    else
      encoding_tz=PST8
    fi
    build tests:artifact-encoding -c bounded_helper_class "artifact encoding ($encoding_env)" "$encoding_dir/vectors" bounded 120 \
      env "TMPDIR=$encoding_dir/tmp" "TZ=$encoding_tz" bash -c \
      'cd "$1" && exec lake -d "$2" lean "$3" -- --run "$3"' _ \
      "$encoding_dir" "$root" "$encoding_control"
  done
  test -s "$work/artifact-utc/vectors"
  cmp "$work/artifact-utc/vectors" "$work/artifact-pacific/vectors"
  echo "ok   canonical artifact bytes and SHA-256 goldens in two environments, payload substitutions"
  bounded_tool -c bounded_gate_class tests:f31-census bash scripts/checks/compiler/f31_census.sh
  build tests:stage-end-to-end-audit -c lake_class stage-end-to-end-audit "$work/stage-end-to-end-audit.log" bounded 60 \
    lake lean scripts/checks/compiler/stage_end_to_end_audit.lean -- -DwarningAsError=true -DautoImplicit=false
  # R-0754 M1 opcode census of the images the tree builds, against the committed images and
  # llvm-objdump, with controls. Its kernel controls run in the verify shard.
  census_exe
  build tests:native-image-census -c bounded_helper_class native-image-census "$work/native-image-census.log" bounded 600 \
    "$census_dir/.lake/build/bin/native-image-census"
  # R-0746 ISA-model conformance, local leg: the generator, the vector images, the model side and
  # the comparison, replayed against the committed recording, with its controls. The processor leg
  # is the `isa-conformance` job on an aarch64-linux runner.
  isa_dir="$work/isa-conformance"
  mkdir -p "$isa_dir"
  ln -s -- "$PWD" "$isa_dir/workspace"
  cp -- scripts/checks/compiler/isa_conformance.lean "$isa_dir/Main.lean"
  cp -- scripts/checks/compiler/isa_conformance.toml "$isa_dir/lakefile.toml"
  cp -- lean-toolchain "$isa_dir/lean-toolchain"
  build tests:isa-conformance-exe -c lake_class isa-conformance-exe "$work/isa-conformance-exe.log" \
    bounded 1800 lake -d "$isa_dir" build
  build tests:isa-conformance -c bounded_helper_class isa-conformance "$work/isa-conformance.log" bounded 300 \
    "$isa_dir/.lake/build/bin/isa-conformance" local
  # The metering files import the checked program module, the zero-sized discovery module it
  # meters against the same work budget and, through the work plant below, a copy of the Work
  # module compiled against the built imports of Work; the front end's part reads the compiled code
  # of the command line. Lake builds those four modules (with their import closures) and nothing else.
  metering_program=Concrete.Memory.SSARenamingCheck.Program
  metering_discovery=Concrete.SSA.ZSTErasure.Discovery
  work_module=Concrete/Memory/SSARenamingCheck/Work
  metering_command_line=Concrete.Native.DevCli
  build tests:ssa-metering-imports -c lake_class ssa-metering-imports "$work/ssa-metering-imports.log" bounded 1800 \
    lake build "$metering_program" "$metering_discovery" "${work_module//\//.}" "$metering_command_line"
  metering="$work/ssa-metering.lean"
  metering_helper="$work/SSAMeteringFixture.lean"
  cat >"$metering_helper" <<'LEAN'
def SSAMeteringFixture.traverse (rows : List Nat) := rows.map Nat.succ
LEAN
  build tests:ssa-metering-helper -c lake_class ssa-metering-helper "$work/ssa-metering-helper.log" bounded 60 \
    lake env lean --root="$work" -o "$work/SSAMeteringFixture.olean" "$metering_helper"
  printf '%s\n' "import $metering_program" "import $metering_discovery" 'import SSAMeteringFixture' >"$metering"
  cat scripts/checks/compiler/ssa_metering.lean >>"$metering"
  cat >>"$metering" <<'LEAN'

def meteredControl (site : Concrete.Interfaces.Occurrence) (rows : List Nat) :=
  Concrete.Memory.SSARenamingCheck.meteredMap site Nat.succ
    (Concrete.Memory.SSARenamingCheck.meteredSucc site) rows

def directTraversal (rows : List Nat) := rows.map Nat.succ
-- `let` in `do` and `have` bind a non-dependent `let`; its value is scanned where it is used.
def letTraversal (rows : List Nat) : List Nat := Id.run do
  let mapped := rows.map Nat.succ
  return mapped
def haveTraversal (rows : List Nat) : List Nat :=
  have mapped := rows.map Nat.succ
  mapped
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

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Memory.SSARenamingCheck

-- Cached requirements evaluated for the query the reservation returned, before that
-- reservation, and after it for a query it did not return.
def reservedEvaluation {lang : LoweringLanguage EarlyTy} (site : Occurrence) {graph : MemoryGraph lang}
    {isCopy : EarlyTy → Bool} (cache : BindingCache graph isCopy) (roots : List BlockId)
    (root : PlaceId) (ty : EarlyTy) : CheckM (List BindingRequirement) := do
  let query ← reserveCached site graph isCopy cache roots root ty
  return evaluateCachedRequirements cache query.val
def earlyEvaluation {lang : LoweringLanguage EarlyTy} (site : Occurrence) {graph : MemoryGraph lang}
    {isCopy : EarlyTy → Bool} (cache : BindingCache graph isCopy) (roots : List BlockId)
    (root : PlaceId) (ty : EarlyTy) : CheckM (List BindingRequirement) := do
  let early := evaluateCachedRequirements cache ⟨roots, root, ty⟩
  let _ ← reserveCached site graph isCopy cache roots root ty
  return early
def unreservedEvaluation {lang : LoweringLanguage EarlyTy} (site : Occurrence) {graph : MemoryGraph lang}
    {isCopy : EarlyTy → Bool} (cache : BindingCache graph isCopy) (roots : List BlockId)
    (root : PlaceId) (ty : EarlyTy) : CheckM (List BindingRequirement) := do
  let _ ← reserveCached site graph isCopy cache roots root ty
  return evaluateCachedRequirements cache ⟨roots, root, ty⟩

end Concrete.SSAMeteringFixture

LEAN
  metering_positive="$work/ssa-metering-positive.lean"
  cp "$metering" "$metering_positive"
  printf '%s\n' '#ssa_metering' '#ssa_metering_plant meteredControl' \
    '#ssa_metering_plant Concrete.SSAMeteringFixture.reservedEvaluation' >>"$metering_positive"
  metering_lean=(lake env bash -c
    'LEAN_PATH="$1:$LEAN_PATH" lean -DwarningAsError=true -DautoImplicit=false "$2"' _ "$work")
  build tests:ssa-metering -c lake_class ssa-metering "$work/ssa-metering.log" bounded 60 "${metering_lean[@]}" "$metering_positive"
  # Run one command after the audit's text; it must report exactly the planted diagnostic.
  metering_control() {
    local root=$1
    local command=$2
    local diagnostic=$3
    local file="$work/ssa-metering-$root.lean"
    local log="$work/ssa-metering-$root.log"
    local rc=0
    cp "$metering" "$file"
    printf '%s\n' "$command" >>"$file"
    bounded_tool -c lake_class -l "$log" tests:ssa-metering-plant bounded 60 "${metering_lean[@]}" "$file" >"$log" 2>&1 || rc=$?
    if [[ $rc != 1 ]] ||
        [[ $(awk '/error:/ { count++ } END { print count + 0 }' "$log") != 1 ]] ||
        ! has_match -E "$diagnostic" <"$log"; then
      cat "$log" >&2
      echo "FAIL SSA metering control $root: expected only the planted diagnostic" >&2
      exit 1
    fi
  }
  metering_plant() {
    metering_control "$1" "#ssa_metering_plant $1" "unmetered SSA traversal in $1: $2"
  }
  metering_plant directTraversal 'List\.map'
  metering_plant letTraversal 'List\.map'
  metering_plant haveTraversal 'List\.map'
  metering_plant indirectTraversal 'traversalWrapper → SSAMeteringFixture\.traverse → List\.map'
  metering_plant structuralEquality '(instDecidableEqList|.*List\.(hasDecEq|beq|decEq))'
  metering_plant listRecursion '.*List\.(brecOn|rec)'
  metering_plant wellFoundedRecursion '.*WellFounded\.fix'
  metering_plant Concrete.SSAMeteringFixture.projectRecursion '.*Rows\.(brecOn|rec)'
  metering_plant Concrete.SSAMeteringFixture.projectEquality '.*instDecidableEqRows'
  metering_plant Concrete.SSAMeteringFixture.earlyEvaluation 'Concrete\.Memory\.SSARenamingCheck\.evaluateCachedRequirements'
  metering_plant Concrete.SSAMeteringFixture.unreservedEvaluation 'Concrete\.Memory\.SSARenamingCheck\.evaluateCachedRequirements'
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
  mkdir -p "$work_plant"
  cp -as "$PWD/.lake/build/lib/lean/Concrete" "$work_plant/"
  rm -f "$work_plant/$work_module.olean" "$work_plant/$work_module.olean.private" \
    "$work_plant/$work_module.olean.server"
  cp "$work_module.lean" "$work_plant/$work_module.lean"
  cat >>"$work_plant/$work_module.lean" <<'LEAN'

def Concrete.Memory.SSARenamingCheck.underchargedHelper (rows : List Nat) :=
  rows.map Nat.succ
LEAN
  build tests:ssa-metering-work-plant -c lake_class ssa-metering-work-plant "$work/ssa-metering-work-plant.log" bounded 60 \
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
  # The front end: the driver's compiled code runs the metered functions and nothing they replace.
  metering="$work/front-end-metering.lean"
  printf 'import %s\n' "$metering_command_line" >"$metering"
  cat scripts/checks/compiler/ssa_metering.lean >>"$metering"
  cat >>"$metering" <<'LEAN'

open Concrete.Interfaces ConcreteSpec.StageInterface

def plantedScanner (bytes : List UInt8) := Concrete.Lex.checkSource bytes
def plantedElaborator := @Concrete.IntegratedCore.elaborate
def plantedParserEntry := @parserEntry
def plantedRegistryParser {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (stream : TokenStream) := (registry passes).parser.run stream
def plantedLoop : List Nat → Nat → Nat
  | [], count => count
  | _ :: rest, count => plantedLoop rest (count + 1)
def plantedWalk (cells : List Nat) : Nat := cells.length

LEAN
  metering_lean=(lake env lean -DwarningAsError=true -DautoImplicit=false)
  metering_positive="$work/front-end-metering-positive.lean"
  cp "$metering" "$metering_positive"
  printf '#front_end_metering\n' >>"$metering_positive"
  build tests:front-end-metering -c lake_class front-end-metering "$work/front-end-metering.log" bounded 60 \
    "${metering_lean[@]}" "$metering_positive"
  front_end_plant() {
    metering_control "$2" "#front_end_$1 $2" "unmetered front end: $3"
  }
  front_end_plant driver plantedScanner 'plantedScanner runs Concrete\.Lex\.checkSource'
  front_end_plant driver plantedElaborator '.* runs Concrete(\.IntegratedCore\.elaborate|Spec\.StageGrammar\.decodeSurface0)'
  front_end_plant driver plantedParserEntry '.*parserEntry.* runs ConcreteSpec\.StageGrammar\.ParserEngine\.run'
  front_end_plant driver plantedRegistryParser "plantedRegistryParser.* reads the registry's parser"
  front_end_plant loops plantedLoop 'plantedLoop runs the unreviewed loop plantedLoop'
  front_end_plant loops plantedWalk 'plantedWalk calls List\.lengthTR'
  # Plant a walk to the end of the file in the string arm itself, at each scalar, without a charge.
  # Every theorem of the module still proves; only the compiled code shows the walk.
  lex_module=Concrete/LexWork
  lex_plant="$work/lex-plant"
  mkdir -p "$lex_plant"
  cp -as "$PWD/.lake/build/lib/lean/Concrete" "$lex_plant/"
  rm -f "$lex_plant/$lex_module.olean" "$lex_plant/$lex_module.olean.private" "$lex_plant/$lex_module.olean.server"
  sed 's/\(else stringLoop input .* (spent + 1\))$/\1 + input.length - input.length)/' "$lex_module.lean" \
    >"$lex_plant/$lex_module.lean"
  if cmp -s "$lex_module.lean" "$lex_plant/$lex_module.lean"; then
    echo "FAIL front end metering: the string arm's planted walk changed nothing" >&2
    exit 1
  fi
  build tests:front-end-lex-plant -c lake_class front-end-lex-plant "$work/front-end-lex-plant.log" bounded 60 \
    lake env lean --root="$lex_plant" -o "$lex_plant/$lex_module.olean" "$lex_plant/$lex_module.lean"
  metering="$work/front-end-lex.lean"
  printf 'import %s\n' "$metering_program" "$metering_discovery" "${lex_module//\//.}" >"$metering"
  cat scripts/checks/compiler/ssa_metering.lean >>"$metering"
  metering_lean=(lake env bash -c
    'LEAN_PATH="$1:$LEAN_PATH" lean -DwarningAsError=true -DautoImplicit=false "$2"' _ "$lex_plant")
  front_end_plant loops Concrete.Lex.lexStreamRun 'Concrete\.Lex\.stringLoop calls List\.lengthTR'
  echo "ok   the compiled front end runs the metered scanner, parser entry and elaboration and no planted walk"
  bounded_tool -c bounded_gate_class tests:ssa-work-budget bash scripts/checks/compiler/ssa_work_budget.sh
  # The specification and interface mutation controls run no native code: they are the Linux-only
  # legs of scripts/checks/compiler/mutation_controls.sh (CI jobs "Mutation controls (Lean, shard K of 2)").
  missing_import="$work/missing_import.lean"
  printf '%s\n' 'import ConcreteSpec.NoSuchControlModule' >"$missing_import"
  missing_rc=0
  bounded_tool -c lake_class -l "$work/missing_import.log" tests:missing-import \
    bounded 60 lake lean "$missing_import" >"$work/missing_import.log" 2>&1 || missing_rc=$?
  if [[ $missing_rc != 1 ]] ||
      ! has_match -F "bad import 'ConcreteSpec.NoSuchControlModule'" <"$work/missing_import.log"; then
    cat "$work/missing_import.log" >&2
    echo "FAIL stage interface controls: expected a missing import diagnostic" >&2
    exit 1
  fi
  echo "ok   Lean control rejects a nonexistent import"
  echo "ok   stage interface controls and end-to-end semantic parameter audit"
  build tests:slice1-driver-controls -c bounded_helper_class slice1-driver-controls "$work/slice1-driver-controls.log" bounded 120 \
    lake lean scripts/checks/compiler/slice1_driver.lean -- --run scripts/checks/compiler/slice1_driver.lean "$work/slice1-link"
  for case_name in answer trap; do
    case_dir="$work/slice1-link/$case_name"
    build tests:split-llvm-build "split LLVM $case_name" "$case_dir/build.log" bounded "$native_secs" \
      bash "$root/scripts/checks/lib/slice0_native.sh" bound "$case_dir" - llvm
    observe "$case_dir/llvm.exe" "$case_dir/native" 10 20
    test ! -s "$case_dir/native.stdout"
    if [ "$case_name" = answer ]; then
      test "$(cat "$case_dir/native.status")" = 42
      test ! -s "$case_dir/native.stderr"
    else
      test "$(cat "$case_dir/native.status")" = 134
      bounded_compare cmp -s - "$case_dir/native.stderr" <<<'concrete: trap: overflow at tests/slice0/sum.con:3:12 (site 0)'
    fi
  done
  echo "ok   slice 1 driver controls"
  bounded_tool -c bounded_helper_class tests:span-scaling \
    bounded 1800 lake lean scripts/checks/compiler/span_scaling.lean -- --run scripts/checks/compiler/span_scaling.lean
  build tests:lexer-digit-limit -c bounded_helper_class lexer-digit-limit "$work/lexer-digit-limit.log" bounded 120 \
    lake lean scripts/checks/compiler/lexer_digit_limit.lean -- --run scripts/checks/compiler/lexer_digit_limit.lean
  echo "ok   lexer digit limit controls"
  # 54 s on the development host and 91-97 s on ubuntu-latest (2026-12-17). In CI run 50006127554 the
  # step took 239 s: probably a slower runner passed 120 s, the former budget, and the retry ran it all
  # again (the job was cancelled before its log could show a retry).
  build tests:ssa-zero-budget -c bounded_helper_class ssa-zero-budget "$work/ssa-zero-budget.log" bounded 300 \
    lake lean scripts/checks/compiler/ssa_zero_budget.lean -- --run scripts/checks/compiler/ssa_zero_budget.lean
  echo "ok   SSA incoming check and its closure table refuse before building the binding cache"
  build tests:lexer-stream -c bounded_helper_class lexer-stream "$work/lexer-stream.log" bounded 120 \
    lake lean scripts/checks/compiler/lexer_stream.lean -- --run scripts/checks/compiler/lexer_stream.lean
  echo "ok   lexer stream controls"
  # Front-end fuzzing (R-0760): a seeded, bounded Lean campaign, compiled in its own workspace (the
  # interpreter's recursion limit stops below the nesting depths it runs); its summary lines record
  # the seed, the case counts, the classes, the linked-executable runs and the planted control (a
  # test, not a proof).
  fuzz_dir="$work/frontend-fuzz"
  mkdir -p "$fuzz_dir"
  ln -s -- "$PWD" "$fuzz_dir/workspace"
  cp -- scripts/checks/compiler/frontend_fuzz.lean "$fuzz_dir/Main.lean"
  cp -- scripts/checks/compiler/frontend_fuzz.toml "$fuzz_dir/lakefile.toml"
  cp -- lean-toolchain "$fuzz_dir/lean-toolchain"
  build tests:frontend-fuzz-exe -c lake_class frontend-fuzz-exe "$work/frontend-fuzz-exe.log" \
    bounded 1800 lake -d "$fuzz_dir" build
  build tests:frontend-fuzz -c bounded_helper_class frontend-fuzz "$work/frontend-fuzz.log" bounded 1800 \
    "$fuzz_dir/.lake/build/bin/frontend-fuzz" --concrete "$root/.lake/build/bin/concrete"
  grep '^frontend-fuzz ' "$work/frontend-fuzz.log"
  echo "ok   front-end fuzzing"
  # The LLVM printer mutants run native executables on every platform, in their own CI job
  # ("LLVM mutation controls (ARCH)": scripts/checks/compiler/mutation_controls.sh llvm).
fi

count=0
examples=0
# check NAME DIR SECS RETRY: build both backends in DIR, run them and judge them.
check() {
  local name=$1
  local d=$2
  local backend
  build tests:native-build "$name" "$d/build.log" bounded "$native_secs" bash "$root/scripts/checks/lib/slice0_native.sh" "$d" "$lcb"
  for backend in llvm lcb; do
    observe "$d/$backend.exe" "$d/$backend" "$3" "$4"
    count=$((count + 1))
    if judge "$d" "$d/$backend"; then
      record_outcome "$name" "$backend" ok
      echo "ok   $name [$backend]: status $(cat "$d/$backend.status")"
    else
      case "$(cat "$d/$backend.status")" in
        incomplete|runner-failed|launch-failed|interrupted) record_outcome "$name" "$backend" incomplete ;;
        *) record_outcome "$name" "$backend" differs ;;
      esac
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
  cli_expected_code=$code
  bounded_tool -c cli_diagnostic_class -l "$output.stderr" tests:cli-diagnostic \
    bounded "$native_secs" "$@" >"$output.stdout" 2>"$output.stderr" || rc=$?
  count=$((count + 1))
  local -a expected=(has_match -E "^$code: .+$")
  if [ -n "$message" ]; then
    expected=(bounded_compare cmp -s "$output.expected" -)
    printf '%s: %s\n' "$code" "$message" >"$output.expected"
  fi
  printf '%s' "$version_report" >"$output.version"
  if [ "$rc" = "$status" ] && bounded_compare cmp -s "$output.version" "$output.stdout" &&
      "${expected[@]}" <"$output.stderr"; then
    echo "ok   $label: status $rc ($code)"
  else
    echo "FAIL $label: expected status $status and $code, got status $rc"
    cat "$output.stderr"
    check_failed "$label"
  fi
}

# Redirect inside the watchdog so the failing descriptor belongs to the CLI.
check_cli_output_failure() {
  local label=$1
  local fd=$2
  shift 2
  local rc=0
  local diagnostic="$work/ctl/$label.stderr"
  bounded_tool -c bounded_program_class tests:cli-output-failure bounded "$native_secs" bash -c '
    fd=$1
    shift
    # A descriptor this wrapper cannot open is its own failure (126), not the CLI'\''s answer.
    if [ -c /dev/full ]; then
      exec 3>/dev/full || exit 126
    else
      exec 3</dev/null || exit 126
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
    check_failed "$label"
  fi
}

cli_bin="$root/.lake/build/bin/concrete"
cli_project=$(cd "$(dirname "$test_manifest")/.." && pwd)
project_cli=(bash -c 'cd "$1" && shift && exec "$@"' _ "$cli_project" "$cli_bin")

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
    cli:unknown-target) cli=(env CONCRETE_NATIVE_TARGET=invalid-target "${cli[@]}") ;;
    cli:native-policy-failure) cli=(env CONCRETE_NATIVE_POLICY=/outside-store/policy.json "${cli[@]}") ;;
    cli:source-before-target-*|cli:target-failure)
      cli=(env -u CONCRETE_NATIVE_TARGET "${cli[@]}")
      case "$program" in
        cli:source-before-target-*) source=tests/slice0/malformed_if.con; backend=${program##*-} ;;
      esac
      ;;
    cli:build-input-write-failure)
      backend=llvm
      mkdir -p "$d/out"
      local device=/dev/full
      if [ ! -c "$device" ]; then device=/dev/null; fi
      ln -s "$device" "$d/out/component.ll"
      ;;
    *) echo "FAIL $name: unknown CLI case $program" >&2; check_failed "$name"; return ;;
  esac
  check_cli_diagnostic "$name" "$d/cli" "$expect" "${cli[@]}" \
    build "$source" -o "$d/out" --backend "$backend"
  if [ "$program" = cli:native-policy-failure ] && [ -e "$d/out" ]; then
    echo "FAIL $name: failed native build left files in the output directory"
    check_failed "$name: output left"
  fi
  if [ "$program" = cli:build-input-write-failure ]; then
    if [ ! -L "$d/out/component.ll" ] || [ "$(readlink "$d/out/component.ll")" != "$device" ]; then
      echo "FAIL $name: build changed the destination symlink"
      check_failed "$name: destination symlink"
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
    if ! has_match -E '^TOOL-FAILURE: incomplete \(run the llvm native build: create .*/component\.ll:' <"$d/staged.stderr" ||
        [ -e "$d/staged-out" ] ||
        [ -n "$(find "$d" -maxdepth 1 -name '.concrete-build-*' -print)" ]; then
      echo "FAIL $name: staged write failure did not identify the failed input and clean up"
      check_failed "$name: staged write failure"
    fi
  fi
}

# The public status and exact bytes are pinned independently of Refusal rendering.
cli_resource_refused() {
  local dir=$1
  [ "$2" = 2 ] && [ ! -s "$dir/lcb.stdout" ] &&
    [ ! -e "$dir/lcb" ] && [ ! -L "$dir/lcb" ] &&
    bounded_compare cmp -s "$3" "$dir/lcb.stderr"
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
  build tests:backend-limit-build -c cli_class "$path [llvm]" "$d/llvm-build.log" bounded "$native_secs" "${cli[@]}" \
    build "$path" -o "$d/llvm" --backend llvm
  observe "$d/llvm/llvm.exe" "$d/llvm-run" 10 20
  count=$((count + 1))
  if judge "$d/expected" "$d/llvm-run"; then
    echo "ok   $path [llvm]: status $status"
  else
    echo "FAIL $path [llvm]: expected status $status and empty streams"
    check_failed "$path [llvm]"
  fi

  local rc=0
  bounded_tool -c cli_class -l "$d/lcb.stderr" tests:backend-limit-lcb bounded "$native_secs" "${cli[@]}" \
    build "$path" -o "$d/lcb" --backend lcb \
    >"$d/lcb.stdout" 2>"$d/lcb.stderr" || rc=$?
  # The expected limit refusal, recorded by its class apart from a `cli` build (a tool failure or
  # a timeout here is not the compiler's refusal; scripts/checks/compiler/wrong_compiler.lean).
  record_outcome "$path [lcb]" cli-limit "$(cli_class "$rc" "$d/lcb.stderr")"
  count=$((count + 1))
  if cli_resource_refused "$d" "$rc" "$d/lcb-expected.stderr"; then
    echo "ok   $path [lcb]: $(cat "$d/lcb.stderr")"
  else
    echo "FAIL $path [lcb]: expected LCB CLI refusal without published output, got status $rc"
    cat "$d/lcb.stderr"
    check_failed "$path [lcb]"
  fi
  if [ "${CONCRETE_TEST_MANIFEST_SKIP_CONTROLS:-0}" != 1 ]; then
    local control="$d/cli-wrong-code"
    mkdir -p "$control"
    cp "$d/lcb.stdout" "$control/lcb.stdout"
    sed 's/^BACKEND-LIMIT:/CORE-CHECK:/' "$d/lcb.stderr" >"$control/lcb.stderr"
    if [ "$rc" = 2 ] && ! bounded_compare cmp -s "$d/lcb.stderr" "$control/lcb.stderr" &&
        ! cli_resource_refused "$control" "$rc" "$d/lcb-expected.stderr"; then
      echo "ok   CLI control: wrong public resource code rejected"
    else
      echo "FAIL CLI control: wrong public resource code was not rejected"
      check_failed "CLI control: wrong public resource code"
    fi

    control="$d/cli-wrong-refusal"
    mkdir -p "$control"
    rc=0
    bounded_tool -c cli_class -l "$control/lcb.stderr" tests:backend-limit-wrong-refusal \
      bounded "$native_secs" "${cli[@]}" build "wrong-extension.txt" -o "$control/lcb" --backend lcb \
      >"$control/lcb.stdout" 2>"$control/lcb.stderr" || rc=$?
    if [ "$rc" = 3 ] && [ ! -s "$control/lcb.stdout" ] && [ ! -e "$control/lcb" ] &&
        has_match -Fx 'USAGE: expected a project-relative .con path' <"$control/lcb.stderr" &&
        ! cli_resource_refused "$control" "$rc" "$d/lcb-expected.stderr"; then
      echo "ok   CLI control: unrelated refusal rejected"
    else
      echo "FAIL CLI control: expected rejection of an unrelated usage refusal"
      check_failed "CLI control: unrelated refusal"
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
  if bounded_compare cmp -s "$test_manifest" "$copy"; then
    echo "FAIL manifest control $label: mutation changed nothing" >&2; check_failed "manifest control $label"; return
  fi
  if [ -n "$inventory_message" ]; then
    (test_manifest=$copy; manifest_rows) >"$work/ctl/$label.log" 2>&1 || rc=$?
  else
    selected=$(bounded_tool -c bounded_answer_class tests:manifest-control-validator \
      bounded 30 python3 -I "$root/scripts/checks/lib/test_manifest.py" rows "$copy" |
      awk -F '\t' -v id="$row_id" '$1 == id') ||
      { echo "INCOMPLETE: manifest control $label: reading the mutated manifest failed" >&2; exit 3; }
    if [ -z "$selected" ]; then
      echo "FAIL manifest control $label: missing mutated row $row_id" >&2
      check_failed "manifest control $label"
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
    check_failed "manifest control $label"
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
      check_failed "$name: reordered trap table"
    fi
  done <<<"$rows"

  rc=0
  "${emitter[@]}" control-wrong-compiler-origin tests/slice0/after_return.con \
    "$fixture_dir/slice0/after_return.con" || rc=$?
  if [ "$rc" = 18 ]; then
    echo "ok   compiler control: wrong production origin rejected"
  else
    echo "FAIL compiler control: expected wrong production origin status 18, got $rc"
    check_failed "compiler control: wrong production origin"
  fi
  rc=0
  "${emitter[@]}" control-memory-oracle tests/slice0/bindings.con \
    "$fixture_dir/slice0/bindings.con" "$target" 42 || rc=$?
  if [ "$rc" = 0 ]; then
    echo "ok   Memory oracle: a different expectation or returned literal is a mismatch"
  else
    echo "FAIL Memory oracle control: expected status 0, got $rc"
    check_failed "Memory oracle control"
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
      check_failed "BIR oracle control ($bir_fixture, $bir_route)"
    fi
  done
  rc=0
  "${emitter[@]}" control-comment-offsets "$target" unchecked || rc=$?
  if [ "$rc" = 0 ]; then
    echo "ok   comment offsets: the moved trap origin leaves link inputs and runtime input unchanged; each BIR run gives the specified overflow observation and the slot-0 trap word"
  else
    echo "FAIL comment offsets control: expected status 0, got $rc"
    check_failed "comment offsets control"
  fi
  # The compiler's refusal of a program a control needs accepted is that control's failed check, and
  # its message names the program and the refusal; it is never a failure of the emitter (ISS-0195).
  # Three of the controls, each on a program the checked route refuses.
  refused_control() { # refused_control PROGRAM CONTROL ARGS...
    local program=$1
    shift
    rc=0
    "${emitter[@]}" "$@" >"$work/ctl/refused-$1.out" 2>"$work/ctl/refused-$1.err" || rc=$?
    if [ "$rc" = 19 ] &&
        has_match -F "the registered compiler refuses $program: CORE-CHECK: " <"$work/ctl/refused-$1.err"; then
      echo "ok   $1: a refused program is a failed check that names the program and the refusal"
    else
      cat "$work/ctl/refused-$1.out" "$work/ctl/refused-$1.err"
      echo "FAIL $1 on a refused program: expected status 19 naming $program and its refusal, got $rc"
      check_failed "$1: refused program"
    fi
  }
  overflowing=tests/slice0/two_site_second_trap.con
  refused_control 'src/a.con (// x)' control-comment-offsets "$target" checked
  refused_control "$overflowing" control-memory-oracle "$overflowing" \
    "$fixture_dir/${overflowing#tests/}" "$target" 0
  refused_control "$overflowing" control-bir-oracle "$overflowing" \
    "$fixture_dir/${overflowing#tests/}" "$target" checked exit 0 -
  rc=0
  "${emitter[@]}" control-mixed-residual "$target" || rc=$?
  if [ "$rc" = 0 ]; then
    echo "ok   mixed residual sites: with one addition discharged, the other keeps its location at residual slot 0 (BIR, LCB, LLVM) and traps there"
  else
    echo "FAIL mixed residual sites control: expected status 0, got $rc"
    check_failed "mixed residual sites control"
  fi
  rc=0
  "${emitter[@]}" control-pinned-bir "$target" || rc=$?
  if [ "$rc" = 0 ]; then
    echo "ok   pinned BIR: the registered checked answer and unchecked overflow carriers are the pinned BIR"
  else
    echo "FAIL pinned BIR: expected status 0, got $rc"
    check_failed "pinned BIR"
  fi
  rc=0
  "${emitter[@]}" control-unsupported-lcb-profile || rc=$?
  if [ "$rc" = 17 ]; then
    echo "ok   unsupported LCB profile is distinct from a resource mismatch"
  else
    echo "FAIL unsupported LCB profile: expected status 17, got $rc"
    check_failed "unsupported LCB profile"
  fi
  rc=0
  "${emitter[@]}" emit answer "$work/ctl/unsupported" unavailable-target exit 42 - || rc=$?
  if [ "$rc" = 17 ]; then
    echo "ok   unsupported target is distinct from schema errors and observation mismatches"
  else
    echo "FAIL unsupported target: expected status 17, got $rc"
    check_failed "unsupported target"
  fi
fi

if [ "${CONCRETE_TEST_EMIT_ONLY:-0}" != 1 ] && [ "$shard" != rows ]; then
  bounded 60 python3 -B scripts/checks/compiler/refusal_cli.py
  echo "ok   CLI refusal causes, revisions, positions and byte spans"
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
      depth 'depth:"' 'depth:""' 'depth:"""' size encoding bom crlf two_byte directory symlink; do
    project_file="$project_dir/Concrete.toml"
    case "$manifest_case" in
      policy)
        printf "$pin"'[policy]\n[assumptions]\n' >"$project_file"
        expected="Concrete.toml has unknown table '[assumptions]'" ;;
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
      bom)
        # A byte-order mark is cited as its whole scalar, as a source file's Lexed@2 refusal cites
        # it (scripts/checks/compiler/refusal_cli.py, bom.con: bytes 0..3).
        printf '\357\273\277'"$pin" >"$project_file"
        expected='Concrete.toml is malformed' ;;
      crlf)
        # A CRLF is one line ending.
        printf 'language-rules-version = "0.1"\r\n[nope]\r\n' >"$project_file"
        expected="Concrete.toml has unknown table '[nope]'" ;;
      two_byte)
        # The column counts bytes: the two-byte character before the cited value moves it by two.
        printf "$pin"'x = ["\303\251", 01]\n' >"$project_file"
        expected='Concrete.toml is malformed' ;;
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
      # with its delimiters. `at` is the line and column of the first byte.
      policy) at=3:2; span=41..52; rule=SchemaItemKnown; revision=4 ;;
      reserved_inline) at=2:1; span=31..43; rule=SchemaItemKnown; revision=4 ;;
      reserved_dotted) at=2:1; span=31..40; rule=SchemaItemKnown; revision=4 ;;
      pin_gate|pin_gate_float|pin_gate_datetime|pin_gate_array|pin_gate_array_table)
        at=1:26; span=25..30; rule=LanguagePinAccepted; namespace=ConcreteSpec.Project ;;
      pin_float) at=1:26; span=25..28; rule=LanguageRulesVersionValueAccepted ;;
      array_table) at=2:3; span=33..40; rule=SchemaItemKnown; revision=4 ;;
      budget_type:*) value=${manifest_case#budget_type:}; value=${value%:*}
        at=3:18; span=58..$((58 + ${#value})); rule=SSAWorkTicksAccepted ;;
      syntax:*) value=${manifest_case#syntax:}; at=3:18; span=58..$((58 + ${#value})); rule=SyntaxAccepted; revision=3 ;;
      pin_gate_leap) at=3:8; span=47..67; rule=SyntaxAccepted; revision=3 ;;
      pin_gate_value) at=1:26; span=25..31; rule=LanguageRulesVersionValueAccepted ;;
      package) at=2:2; span=32..39; rule=SchemaItemKnown; revision=4 ;;
      tool) at=2:2; span=32..36; rule=SchemaItemKnown; revision=4 ;;
      pin_missing) at=1:1; span=0..0; rule=LanguagePinAccepted; namespace=ConcreteSpec.Project ;;
      pin_unsupported) at=1:26; span=25..30; rule=LanguagePinAccepted; namespace=ConcreteSpec.Project ;;
      pin_value) at=1:26; span=25..31; rule=LanguageRulesVersionValueAccepted ;;
      pin_type) at=1:26; span=25..26; rule=LanguageRulesVersionValueAccepted ;;
      pin_duplicate) at=2:1; span=31..53; rule=SyntaxAccepted; revision=3 ;;
      budget_value) at=3:18; span=58..59; rule=SSAWorkTicksAccepted ;;
      budget_string) at=3:18; span=58..68; rule=SSAWorkTicksAccepted ;;
      integer:*) value=${manifest_case#integer:}; at=3:18; span=58..$((58 + ${#value})); rule=SyntaxAccepted; revision=3 ;;
      budget_key) at=3:1; span=41..54; rule=SchemaItemKnown; revision=4 ;;
      budget_table) at=2:2; span=32..38; rule=SchemaItemKnown; revision=4 ;;
      budget_duplicate) at=4:1; span=60..74; rule=SyntaxAccepted; revision=3 ;;
      malformed) at=1:10; span=9..10; rule=SyntaxAccepted; revision=3 ;;
      comment) at=2:4; span=37..38; rule=SyntaxAccepted; revision=3 ;;
      quote_after_key|triple_key) at=1:3; span=2..3; rule=SyntaxAccepted; revision=3 ;;
      quote_value) at=1:10; span=9..9; rule=SyntaxAccepted; revision=3 ;;
      array_eof) at=1:8; span=7..7; rule=SyntaxAccepted; revision=3 ;;
      array_comment) at=1:24; span=23..24; rule=SyntaxAccepted; revision=3 ;;
      array_depth) at=1:18; span=17..18; rule=DepthAccepted; revision=3 ;;
      depth|depth:*) at=2:1; span=34..35; rule=DepthAccepted; revision=3 ;;
      size) at=1:65537; span=65536..65537; rule=SizeAccepted ;;
      encoding) at=1:3; span=2..3; rule=EncodingAccepted ;;
      bom) at=1:1; span=0..3; rule=SyntaxAccepted; revision=3 ;;
      crlf) at=2:2; span=33..37; rule=SchemaItemKnown; revision=4 ;;
      two_byte) at=2:12; span=42..44; rule=SyntaxAccepted; revision=3 ;;
    esac
    if [ -n "$rule" ]; then expected+=" [rule $namespace.$rule@$revision, Concrete.toml:$at, bytes $span]"; fi
    case "$manifest_case" in
      directory|symlink) code=READ ;;
      array_depth|depth:*) code=DEPTH ;;
      malformed|comment|quote_after_key|quote_value|triple_key|array_eof|array_comment|budget_duplicate|pin_duplicate|integer:*|syntax:*|pin_gate_leap|bom|two_byte)
        code=SYNTAX ;;
      pin_missing|pin_unsupported|pin_gate|pin_gate_float|pin_gate_datetime|pin_gate_array|pin_gate_array_table) code=PIN ;;
      pin_value|pin_type|pin_float|pin_gate_value|budget_value|budget_string|budget_type:*) code=VALUE ;;
      policy|package|tool|budget_key|budget_table|reserved_inline|reserved_dotted|array_table|crlf) code=KEY ;;
      *) code=${manifest_case^^} ;;
    esac
    rc=0
    bounded_tool -c cli_class -l "$project_dir/stderr" tests:manifest-refusal \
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
  # [policy] max-stack-bytes on a target without a final-image checker, in each TOML form and on each
  # backend: refused after the source phase and before any native job, citing the key (ISS-0191; a dotted
  # key by its first part, as every manifest diagnostic does). aarch64-linux has a checker, so this loop
  # is skipped there; the cases after it build its images.
  grouped() { printf '%s' "$1" | rev | sed 's/[0-9]\{3\}/&,/g; s/,$//' | rev; }
  # stack_build LABEL BACKEND OUTPUT STATUS EXPECTED-STDERR [ENV...]: the build ends with STATUS and
  # exactly EXPECTED-STDERR; a refusal prints nothing, and leaves no OUTPUT and no stage.
  stack_build() {
    local label=$1
    local backend=$2
    local output=$3
    local status=$4
    local expected=$5
    shift 5
    local rc=0
    local left
    # bounded_tool counts a status 2 as a run that gave no answer; here it can be the expected one.
    local run=(bounded_tool -c cli_class -l "$project_dir/stderr" tests:stack-policy)
    [ "$status" != 2 ] || run=()
    printf '%s' "$expected" >"$project_dir/expected-stderr"
    "${run[@]}" \
      bounded "$native_secs" env "$@" "${cli[@]}" build "$stack_source" -o "$output" --backend "$backend" \
      >"$project_dir/stdout" 2>"$project_dir/stderr" || rc=$?
    count=$((count + 1))
    left=$(find "$project_dir" -maxdepth 1 -name '.concrete-build-*')
    if [ "$rc" = "$status" ] && bounded_compare cmp -s "$project_dir/expected-stderr" "$project_dir/stderr" &&
        [ -z "$left" ] && { [ "$status" = 0 ] || [ ! -s "$project_dir/stdout" ]; } &&
        { [ "$status" != 1 ] || [ ! -e "$project_dir/$output" ]; }; then
      echo "ok   CLI stack policy: $label"
    else
      echo "FAIL CLI stack policy: $label: expected status $status, got $rc${left:+, stage left: $left}"
      cat "$project_dir/stderr"
      check_failed "CLI stack policy: $label"
    fi
  }
  stack_rule='ConcreteSpec.Project.ClauseAccepted@1'
  stack_source=answer.con
  # The compiler names its target; CONCRETE_NATIVE_TARGET is the Nix system.
  target_name=${CONCRETE_NATIVE_TARGET/%-darwin/-macos}
  if [ "$CONCRETE_NATIVE_TARGET" != aarch64-linux ]; then
    for stack_case in 'header:1' 'header:8388608' 'dotted:1' 'inline:1'; do
      form=${stack_case%%:*}
      limit=${stack_case#*:}
      case "$form" in
        header) printf "$pin"'[policy]\nmax-stack-bytes = %s\n' "$limit"; at='3:1, bytes 40..55' ;;
        dotted) printf "$pin"'policy.max-stack-bytes = %s\n' "$limit"; at='2:1, bytes 31..37' ;;
        inline) printf "$pin"'policy = { max-stack-bytes = %s }\n' "$limit"; at='2:12, bytes 42..57' ;;
      esac >"$project_dir/Concrete.toml"
      for backend in llvm lcb; do
        display=LLVM
        [ "$backend" = lcb ] && display=LCB
        stack_build "$stack_case [$backend, $target_name] is refused: no final-image checker" \
          "$backend" output 1 "POLICY: $display backend: static stack bound not established (no final-image checker for $target_name) against \`policy.max-stack-bytes\` = $(grouped "$limit") bytes [rule $stack_rule, Concrete.toml:$at]
"
      done
    done
  fi
  # The linked aarch64-linux images (cross-linked on x86_64-linux): the limit is compared with the
  # bound the final-image checker computes from each image's bytes. Equal is accepted and published;
  # one byte below is refused with the number, and the generation published before is unchanged. The
  # two images of `20 + 22` have different bounds, so a limit checked against the other one fails.
  if [ "$CONCRETE_NATIVE_TARGET" = aarch64-linux ] || [ "$CONCRETE_NATIVE_TARGET" = x86_64-linux ]; then
    arm=(CONCRETE_NATIVE_TARGET=aarch64-linux "CONCRETE_NATIVE_POLICY=$CONCRETE_NATIVE_POLICY_AARCH64_LINUX")
    stack_source=stack.con
    printf 'fn main() -> u8 { return 20 + 22; }\n' >"$project_dir/$stack_source"
    for stack_case in llvm:32:LLVM lcb:64:LCB; do
      IFS=: read -r backend bound display <<<"$stack_case"
      printf "$pin"'[policy]\nmax-stack-bytes = %s\n' "$bound" >"$project_dir/Concrete.toml"
      stack_build "the limit $bound equal to the bound is accepted [$backend, aarch64-linux]" \
        "$backend" "stack-$backend" 0 "" "${arm[@]}"
      fact="$project_dir/stack-$backend/$backend.stack-fact"
      count=$((count + 1))
      if has_match -Fx "bound: $bound bytes" <"$fact" && has_match -Fx 'verdict: within budget' <"$fact" &&
          has_match -Fx "budget: $bound bytes ([policy] max-stack-bytes)" <"$fact"; then
        echo "ok   CLI stack policy: the published stack fact states the bound and the verdict [$backend]"
      else
        echo "FAIL CLI stack policy: the published stack fact [$backend]"
        cat "$fact"
        check_failed "CLI stack fact [$backend]"
      fi
      before=$(cd "$project_dir/stack-$backend" && sha256sum -- * | sha256sum)
      printf "$pin"'[policy]\nmax-stack-bytes = %s\n' "$((bound - 1))" >"$project_dir/Concrete.toml"
      stack_build "one byte below the bound is refused with the bound [$backend, aarch64-linux]" \
        "$backend" output 1 "POLICY: $display backend: static stack bound $bound bytes exceeds \`policy.max-stack-bytes\` = $((bound - 1)) bytes [rule $stack_rule, Concrete.toml:3:1, bytes 40..55]
" "${arm[@]}"
      # The published generation's own path stays occupied: no build replaces it, refused or not.
      stack_build "a build into the published generation is refused [$backend, aarch64-linux]" \
        "$backend" "stack-$backend" 2 "TOOL-FAILURE: incomplete (output directory exists: stack-$backend; replacing a published generation is refused; choose an absent output path)
" "${arm[@]}"
      count=$((count + 1))
      if [ "$before" = "$(cd "$project_dir/stack-$backend" && sha256sum -- * | sha256sum)" ]; then
        echo "ok   CLI stack policy: the prior generation is unchanged [$backend]"
      else
        echo "FAIL CLI stack policy: the prior generation changed [$backend]"
        check_failed "CLI stack policy prior generation [$backend]"
      fi
    done
  fi
  # The source phase precedes the stack policy: a refused source reports its own rule.
  printf 'fn main() -> u8 { return 042; }\n' >"$project_dir/bad.con"
  rc=0
  bounded_tool -c cli_class -l "$project_dir/stderr" tests:stack-policy-order \
    bounded "$native_secs" "${cli[@]}" build bad.con -o output/ --backend llvm \
    >"$project_dir/stdout" 2>"$project_dir/stderr" || rc=$?
  count=$((count + 1))
  if [ "$rc" = 1 ] && has_match -E '^SYNTAX: ' <"$project_dir/stderr"; then
    echo "ok   CLI stack policy: a source refusal precedes it"
  else
    echo "FAIL CLI stack policy: expected the source refusal first, got $rc"
    cat "$project_dir/stderr"
    check_failed "CLI stack policy precedence"
  fi
  rm -f -- "$project_dir/Concrete.toml" "$project_dir/bad.con"
  # Without a manifest the CLI applies the default SSA work limit on both backends: a valid program
  # over it ends incomplete (status 2) with the typed refusal naming budgets.ssa-work-ticks.
  write_ssa_budget_program "$project_dir/budget.con"
  for backend in llvm lcb; do
    rc=0
    bounded_tool -c cli_class -l "$project_dir/stderr" tests:ssa-default-limit \
      bounded "$native_secs" "${cli[@]}" build budget.con -o "budget-$backend/" --backend "$backend" \
      >"$project_dir/stdout" 2>"$project_dir/stderr" || rc=$?
    display=LLVM
    [ "$backend" = lcb ] && display=LCB
    printf 'BACKEND-LIMIT: incomplete (%s backend: SSA checking: attempted tick 64,000,001 exceeds `budgets.ssa-work-ticks` = 64,000,000 in `Concrete.toml`)\n' \
      "$display" >"$project_dir/expected-stderr"
    if [ "$rc" = 2 ] && [ ! -e "$project_dir/budget-$backend" ] && [ ! -s "$project_dir/stdout" ] &&
        bounded_compare cmp -s "$project_dir/expected-stderr" "$project_dir/stderr"; then
      echo "ok   CLI SSA work limit [$backend]: over the default refused with status 2 naming the key"
    else
      echo "FAIL CLI SSA work limit [$backend]: expected status 2 and the SSA refusal, got $rc"
      cat "$project_dir/stderr"
      check_failed "CLI SSA work limit [$backend]"
    fi
  done
  rm -f "$project_dir/budget.con"
  # The stack under which these controls run (audit 2026-12-11 B6, round 3). Lean 4.35 runs `main`
  # on a thread whose stack is LEAN_STACK_SIZE_KB KiB plus a 128 KiB reserve (1 GiB when unset);
  # `ulimit -s` does not reach it, so round 2's `ulimit -S -s 8192` left these runs on 1 GiB. The
  # source limits are sized for 8 MiB (Driver/SourceLimits.lean), and stack_cli runs the CLI with
  # exactly that. The controls that a scan runs in constant stack use small_stack_cli, 2 MiB.
  stack_cli=(env -u LEAN_MAIN_USE_THREAD LEAN_STACK_SIZE_KB=8192 "${cli[@]}")
  small_stack_cli=(env -u LEAN_MAIN_USE_THREAD LEAN_STACK_SIZE_KB=2048 "${cli[@]}")
  repeat() { awk -v n="$1" -v s="$2" 'BEGIN { for (i = 0; i < n; i++) printf "%s", s }'; }
  # A 5 MiB comment costs the SSA checker no work per byte and no stack per byte (audit 2026-12-11
  # N4 and B6): under a 100,000-tick budget and under a 1,000,000,000-tick one, a returning program
  # behind it builds on each backend under the 8 MiB stack. On 1ccd0d32 the first was refused
  # (BACKEND-LIMIT at tick 100,001) and the second aborted with a stack overflow (status 134).
  { printf '// '; head -c 5242880 /dev/zero | tr '\0' x; printf '\nfn main() -> u8 { return 1; }\n'; } \
    >"$project_dir/comment.con"
  for ticks in 100000 1000000000; do
    printf "$pin"'[budgets]\nssa-work-ticks = %s\n' "$ticks" >"$project_dir/Concrete.toml"
    for backend in llvm lcb; do
      rc=0
      bounded_tool -c cli_class -l "$project_dir/stderr" tests:comment-work \
        bounded "$native_secs" "${stack_cli[@]}" build comment.con -o "comment-$backend/" --backend "$backend" \
        >"$project_dir/stdout" 2>"$project_dir/stderr" || rc=$?
      count=$((count + 1))
      if [ "$rc" = 0 ] && [ -f "$project_dir/comment-$backend/$backend.exe" ]; then
        echo "ok   CLI 5 MiB comment, ssa-work-ticks $ticks [$backend]: built"
      else
        echo "FAIL CLI 5 MiB comment, ssa-work-ticks $ticks [$backend]: expected status 0, got $rc"
        cat "$project_dir/stderr"
        check_failed "CLI 5 MiB comment $ticks [$backend]"
      fi
      rm -r -- "$project_dir/comment-$backend"
    done
  done
  rm -f -- "$project_dir/Concrete.toml" "$project_dir/comment.con"
  # Delimiter nesting is a resource limit (Driver.nestingLimit = 256, Slice0Rules.WithinLimit@1,
  # exit 2) checked before the parser, whose stack grows with it (audit 2026-12-11 B6): under the
  # 8 MiB stack the function body's `{` and 255 parentheses build; one more parenthesis, and
  # 899,999 more, are refused at the 256th parenthesis. On 1ccd0d32 the deepest aborted with a
  # stack overflow (134).
  nested_source() {
    printf 'fn main() -> u8 { return '
    head -c "$1" /dev/zero | tr '\0' '('
    printf 1
    head -c "$1" /dev/zero | tr '\0' ')'
    printf '; }\n'
  }
  printf 'RESOURCE: delimiter nesting at byte 280 exceeds limit 256 [rule ConcreteSpec.Core.Slice0Rules.WithinLimit@1, nested.con:1:281, bytes 280..281]\n' \
    >"$project_dir/expected-nesting"
  for parens in 255 256 899999; do
    nested_source "$parens" >"$project_dir/nested.con"
    for backend in llvm lcb; do
      rc=0
      bounded_tool -c cli_class -l "$project_dir/stderr" tests:nesting-limit \
        bounded "$native_secs" "${stack_cli[@]}" build nested.con -o "nested-$backend/" --backend "$backend" \
        >"$project_dir/stdout" 2>"$project_dir/stderr" || rc=$?
      count=$((count + 1))
      if [ "$parens" = 255 ]; then
        if [ "$rc" = 0 ] && [ -f "$project_dir/nested-$backend/$backend.exe" ]; then
          echo "ok   CLI nesting depth 256 [$backend]: built"
        else
          echo "FAIL CLI nesting depth 256 [$backend]: expected status 0, got $rc"
          cat "$project_dir/stderr"
          check_failed "CLI nesting depth 256 [$backend]"
        fi
        rm -r -- "$project_dir/nested-$backend"
      elif [ "$rc" = 2 ] && [ ! -e "$project_dir/nested-$backend" ] && [ ! -s "$project_dir/stdout" ] &&
          bounded_compare cmp -s "$project_dir/expected-nesting" "$project_dir/stderr"; then
        echo "ok   CLI nesting $parens parentheses [$backend]: refused at the limit with status 2"
      else
        echo "FAIL CLI nesting $parens parentheses [$backend]: expected status 2 and the RESOURCE refusal, got $rc"
        cat "$project_dir/stderr"
        check_failed "CLI nesting $parens [$backend]"
      fi
    done
  done
  rm -f -- "$project_dir/nested.con" "$project_dir/expected-nesting"
  # The token count is a resource limit too (Driver.tokenLimit = 8,192, Slice0Rules.WithinLimit@1,
  # exit 2): the parser's stack grows with the token count even at delimiter depth 1 (audit
  # 2026-12-11 B6, rounds 2 and 3). Under the 8 MiB stack:
  # * Over the limit, each source is refused at its 8,193rd token: two million `+ 0` terms, 1.5
  #   million `return 1;` statements and a million empty structs (on a13c4ffb they aborted with a
  #   stack overflow, status 134), and 13,095 `else if` arms (on 2846de2d, with the limit at 65,536,
  #   they aborted under this stack). `over` has 8,193 tokens and is refused at the last.
  # * At the limit nothing aborts: `at` (exactly 8,192 tokens) reports its own Core refusal; the
  #   `else if` chain (8,190 tokens, the worst shape for the parser) is refused after parsing as
  #   outside slice 0; and with the SSA work limit at its maximum the `+` chain (8,191 tokens, the
  #   worst measured shape, Driver/SourceLimits.lean) builds on LLVM and LCB refuses it by its value
  #   limit, and 1,167 chained bindings (8,187 tokens) build on both backends.
  max_ticks='[budgets]\nssa-work-ticks = 9000000000000000000\n'
  token_source() {
    case "$1" in
      plus) printf 'fn main() -> u8 { return 1'; repeat 2000000 ' + 0'; printf '; }\n' ;;
      return) printf 'fn main() -> u8 { '; repeat 1500000 'return 1; '; printf '}\n' ;;
      struct) repeat 1000000 'struct A {} '; printf 'fn main() -> u8 { return 1; }\n' ;;
      elseif) printf 'fn main() -> u8 { if true { }'; repeat 13095 ' else if true { }'; printf ' return 1; }\n' ;;
      at) printf 'fn main() -> u8 { return 1; return 1'; repeat 4089 ' + 0'; printf '; }\n' ;;
      over) printf 'fn main() -> u8 { return 1; return 1'; repeat 4089 ' + 0'; printf '; ; }\n' ;;
      elseif-at) printf 'fn main() -> u8 { if true { }'; repeat 1635 ' else if true { }'; printf ' return 1; }\n' ;;
      plus-at) printf 'fn main() -> u8 { return 1'; repeat 4090 ' + 0'; printf '; }\n' ;;
      lets-at)
        printf 'fn main() -> u8 { let a0: u8 = 1; '
        awk 'BEGIN { for (i = 1; i <= 1167; i++) printf "let a%d: u8 = a%d; ", i, i - 1 }'
        printf 'return a1167; }\n' ;;
    esac
  }
  # Each case: name, expected status, and the expected stderr (a RESOURCE refusal at the given
  # bytes, the named refusal, or nothing for a build).
  for token_case in plus:2:16393..16394 return:2:27305..27306 struct:2:24576..24582 \
      elseif:2:27847..27849 at:1:core over:2:16396..16397 elseif-at:1:slice plus-at:llvm0-lcb2:values \
      lets-at:0:built; do
    name=${token_case%%:*}
    status=${token_case#*:}
    bytes=${status#*:}
    status=${status%%:*}
    # The line and column of a RESOURCE refusal's first byte.
    case "$name" in
      plus) at=1:16394 ;;
      return) at=1:27306 ;;
      struct) at=1:24577 ;;
      elseif) at=1:27848 ;;
      over) at=1:16397 ;;
    esac
    token_source "$name" >"$project_dir/tokens.con"
    rm -f -- "$project_dir/Concrete.toml"
    case "$name" in plus-at|lets-at) printf "$pin$max_ticks" >"$project_dir/Concrete.toml" ;; esac
    for backend in llvm lcb; do
      expect=$status
      [ "$status" = llvm0-lcb2 ] && { expect=0; [ "$backend" = lcb ] && expect=2; }
      case "$bytes" in
        core)
          printf 'CORE-CHECK: checker refusal: unreachable code (STMT-14) at 1:29, bytes 28..16393 [rule ConcreteSpec.Core.Slice0Rules.ReachableBody@1, tokens.con:1:29, bytes 28..16393]\n' ;;
        slice)
          printf 'SLICE-0: not supported in slice 0: program uses a form outside the slice-0 fragment [rule ConcreteSpec.Core.Slice0Rules.AdmittedProduction@3, tokens.con:1:19, bytes 18..20]\n' ;;
        values)
          [ "$backend" = lcb ] && printf 'BACKEND-LIMIT: incomplete (LCB backend: values: 16360 exceeds limit 488)\n' ;;
        built) ;;
        *)
          printf 'RESOURCE: token count at byte %s exceeds limit 8,192 [rule ConcreteSpec.Core.Slice0Rules.WithinLimit@1, tokens.con:%s, bytes %s]\n' \
            "${bytes%%..*}" "$at" "$bytes" ;;
      esac >"$project_dir/expected-tokens"
      rc=0
      bounded_tool -c cli_class -l "$project_dir/stderr" tests:token-limit \
        bounded "$native_secs" "${stack_cli[@]}" build tokens.con -o "tokens-$backend/" --backend "$backend" \
        >"$project_dir/stdout" 2>"$project_dir/stderr" || rc=$?
      count=$((count + 1))
      if [ "$expect" = 0 ]; then
        built=0
        [ "$rc" = 0 ] && [ -f "$project_dir/tokens-$backend/$backend.exe" ] && built=1
        rm -rf -- "$project_dir/tokens-$backend"
      fi
      if { [ "$expect" = 0 ] && [ "$built" = 1 ] && [ ! -s "$project_dir/stderr" ]; } ||
          { [ "$expect" != 0 ] && [ "$rc" = "$expect" ] && [ ! -e "$project_dir/tokens-$backend" ] &&
            [ ! -s "$project_dir/stdout" ] &&
            bounded_compare cmp -s "$project_dir/expected-tokens" "$project_dir/stderr"; }; then
        echo "ok   CLI token count ($name) [$backend]: status $expect, 8 MiB stack"
      else
        echo "FAIL CLI token count ($name) [$backend]: expected status $expect, got $rc"
        cat "$project_dir/stderr"
        check_failed "CLI token count $name [$backend]"
      fi
    done
  done
  rm -f -- "$project_dir/Concrete.toml"
  # The stack setting binds: the `else if` chain at the limit, which needs about 3.7 MiB, aborts
  # (status 134) under a 2 MiB thread stack. Were the variable ignored, as `ulimit -s` is, it would
  # run on 1 GiB and be refused after parsing (status 1).
  # stack_control_class: the runtime's stack-overflow abort (status 134 and its message) is this
  # control's expected outcome; any other status is classified as for every CLI run (cli_class).
  stack_control_class() {
    if [ "$1" = 134 ] && grep -qx 'Stack overflow detected. Aborting.' "$2"; then echo ok; else cli_class "$@"; fi
  }
  token_source elseif-at >"$project_dir/tokens.con"
  rc=0
  bounded_tool -c stack_control_class -l "$project_dir/stderr" tests:stack-control \
    bounded "$native_secs" "${small_stack_cli[@]}" build tokens.con -o tokens-small/ --backend llvm \
    >"$project_dir/stdout" 2>"$project_dir/stderr" || rc=$?
  count=$((count + 1))
  if [ "$rc" = 134 ] && [ ! -e "$project_dir/tokens-small" ] && [ ! -s "$project_dir/stdout" ]; then
    echo "ok   CLI stack control: the 8,190-token else-if chain aborts under a 2 MiB thread stack"
  else
    echo "FAIL CLI stack control: expected status 134 under LEAN_STACK_SIZE_KB=2048, got $rc"
    cat "$project_dir/stderr"
    check_failed "CLI stack control"
  fi
  rm -rf -- "$project_dir/tokens-small"
  rm -f -- "$project_dir/tokens.con" "$project_dir/expected-tokens"
  # The scans whose depth grew with one token's or one argument's bytes run in constant stack
  # (audit 2026-12-11 B6, round 3: Lex.scanIdentBody, Lex.stringBody, NameTrie.lookupWithWork and
  # insertWithWork, SourcePath.scan). Under a 2 MiB thread stack, a million-byte name builds; a
  # million-byte string, unterminated string, label and integer suffix are refused with their own
  # status 1; and a 120,000-byte source path is refused by its first `.` component. On 2846de2d
  # each aborted (status 134) under this stack; under 1 MiB from about 2 KB (the name) to 120 KB (the
  # path).
  length_source() {
    case "$1" in
      name) printf 'fn main() -> u8 { let '; repeat 1000000 a; printf ': u8 = 1; return '; repeat 1000000 a; printf '; }\n' ;;
      string) printf 'fn main() -> u8 { return "'; repeat 1000000 a; printf '"; }\n' ;;
      unterminated) printf '"'; repeat 1000000 a ;;
      label) printf "'"; repeat 1000000 a ;;
      suffix) printf 'fn main() -> u8 { return 1'; repeat 1000000 a; printf '; }\n' ;;
      path) printf 'fn main() -> u8 { return 1; }\n' ;;
    esac
  }
  for name in name string unterminated label suffix path; do
    length_source "$name" >"$project_dir/long.con"
    source_arg=long.con
    [ "$name" = path ] && source_arg="$(repeat 60000 ./)long.con"
    case "$name" in
      name) : ;;
      string)
        printf 'SLICE-0: not supported in slice 0: program uses a form outside the slice-0 fragment [rule ConcreteSpec.Core.Slice0Rules.AdmittedProduction@3, long.con:1:26, bytes 25..1000027]\n' ;;
      unterminated)
        printf 'SYNTAX: syntax error: unterminated string at byte 1000001 [rule ConcreteSpec.Core.Slice0Rules.Lexed@2, long.con:1:1000002, bytes 1000001..1000001]\n' ;;
      label)
        printf 'SYNTAX: syntax error: unexpected token at byte 0 [rule ConcreteSpec.Core.Slice0Rules.Parsed@1, long.con:1:1, bytes 0..1000001]\n' ;;
      suffix)
        printf "SYNTAX: syntax error: invalid integer suffix '%s' at byte 26 [rule ConcreteSpec.Core.Slice0Rules.Lexed@2, long.con:1:27, bytes 26..1000026]\n" \
          "$(repeat 1000000 a)" ;;
      path)
        printf 'SYNTAX: syntax error: expected a canonical project-relative source path [rule ConcreteSpec.Core.SourcePath.NoSingleDot@1, path, bytes 0..1]\n' ;;
    esac >"$project_dir/expected-long"
    for backend in llvm lcb; do
      rc=0
      bounded_tool -c cli_class -l "$project_dir/stderr" tests:token-length \
        bounded "$native_secs" "${small_stack_cli[@]}" build "$source_arg" -o "long-$backend/" --backend "$backend" \
        >"$project_dir/stdout" 2>"$project_dir/stderr" || rc=$?
      count=$((count + 1))
      if [ "$name" = name ]; then
        if [ "$rc" = 0 ] && [ -f "$project_dir/long-$backend/$backend.exe" ] && [ ! -s "$project_dir/stderr" ]; then
          echo "ok   CLI million-byte name [$backend]: built under a 2 MiB stack"
        else
          echo "FAIL CLI million-byte name [$backend]: expected status 0, got $rc"
          head -c 2000 "$project_dir/stderr"
          check_failed "CLI million-byte name [$backend]"
        fi
        rm -rf -- "$project_dir/long-$backend"
      elif [ "$rc" = 1 ] && [ ! -e "$project_dir/long-$backend" ] && [ ! -s "$project_dir/stdout" ] &&
          bounded_compare cmp -s "$project_dir/expected-long" "$project_dir/stderr"; then
        echo "ok   CLI long $name [$backend]: refused with status 1 under a 2 MiB stack"
      else
        # The suffix refusal is about 1 MB, so its first 2,000 bytes cannot show where it differs:
        # name the failing condition, the first differing byte and the stderr's last 300 bytes.
        echo "FAIL CLI long $name [$backend]: expected status 1 and its refusal, got $rc"
        [ ! -e "$project_dir/long-$backend" ] || echo "  output long-$backend/ exists"
        [ ! -s "$project_dir/stdout" ] || { echo "  stdout:"; head -c 2000 "$project_dir/stdout"; echo; }
        echo "  stderr $(wc -c <"$project_dir/stderr") bytes, expected $(wc -c <"$project_dir/expected-long"):" \
          "$(bounded_compare cmp "$project_dir/expected-long" "$project_dir/stderr" 2>&1 || true)"
        echo "  stderr ends:"; tail -c 300 "$project_dir/stderr"; echo
        check_failed "CLI long $name [$backend]"
      fi
    done
  done
  rm -f -- "$project_dir/long.con" "$project_dir/expected-long"
  # The SSA work limit override through the CLI (docs/decisions.md#decided-2026-12-06-language-rules-pin),
  # on each backend with the same over-default program: a tight override trips Profile.maxSSAWork
  # (status 2, the attempted tick and the configured limit); a sufficient one above the default,
  # written with TOML digit separators (200_000_000), publishes a runnable executable that returns
  # 40 and reports version 0.1; and the missing-pin, unsupported-pin (also beside a table only a
  # later version could define), malformed-pin and unknown-table manifests refuse with status 1
  # before compilation, leaving that published output unchanged.
  pinned_dir="$work/project-pinned"
  mkdir -p "$pinned_dir"
  # published_files DIR: the SHA-256 digests of every regular file under DIR, in byte order of
  # their paths (bounded_digests); a listing or digests that cannot be made are INCOMPLETE.
  published_files() {
    local -a files=()
    local f
    (cd -- "$1" && find . -type f -print0) >"$work/published.list" ||
      { echo "INCOMPLETE: listing $1 failed" >&2; exit 3; }
    while IFS= read -r -d '' f; do files+=("$f"); done < <(LC_ALL=C sort -z "$work/published.list")
    [ ${#files[@]} = 0 ] || bounded_digests "$1" "${files[@]}"
  }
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
      bounded_tool -c cli_class -l "$pinned_dir/stderr" tests:ssa-tight-limit \
        bounded "$native_secs" "${pinned_cli[@]}" build budget.con -o "$out/" --backend "$backend" \
        >"$pinned_dir/stdout" 2>"$pinned_dir/stderr" || rc=$?
      printf 'BACKEND-LIMIT: incomplete (%s backend: SSA checking: attempted tick 1,001 exceeds `budgets.ssa-work-ticks` = 1,000 in `Concrete.toml`)\n' \
        "$display" >"$pinned_dir/expected-stderr"
      if [ "$rc" = 2 ] && [ ! -e "$pinned_dir/$out" ] && [ ! -s "$pinned_dir/stdout" ] &&
          bounded_compare cmp -s "$pinned_dir/expected-stderr" "$pinned_dir/stderr"; then
        echo "ok   CLI SSA work override [$backend]: a tight budgets.ssa-work-ticks ($form) refuses with status 2"
      else
        echo "FAIL CLI SSA work override [$backend]: expected status 2 at 1,000 ticks ($form), got $rc"
        cat "$pinned_dir/stderr"
        check_failed "CLI SSA work override [$backend] ($form)"
      fi
    done
    printf "$pin"'[budgets]\nssa-work-ticks = 200_000_000\n' >"$pinned_dir/Concrete.toml"
    rc=0
    # A tool failure (a failed link, a missing CLI) is INCOMPLETE, not a failed check (cli_class).
    bounded_tool -c cli_class -l "$pinned_dir/stderr" tests:ssa-override-build \
      bounded "$native_secs" "${pinned_cli[@]}" build budget.con -o "$out/" --backend "$backend" \
      >"$pinned_dir/stdout" 2>"$pinned_dir/stderr" || rc=$?
    status=missing
    if [ "$rc" = 0 ] && [ -x "$pinned_dir/$out/$backend.exe" ]; then
      observe "$pinned_dir/$out/$backend.exe" "$pinned_dir/native" 10 20
      status=$(cat "$pinned_dir/native.status")
    fi
    if [ "$rc" = 0 ] && [ ! -s "$pinned_dir/stderr" ] &&
        [ "$(cat "$pinned_dir/stdout")" = 'language-rules version 0.1' ] &&
        bounded_inventory_holds "$pinned_dir/$out" "$pinned_dir/$out/$backend.link.sha256" &&
        [ "$status" = 40 ] && [ ! -s "$pinned_dir/native.stdout" ] && [ ! -s "$pinned_dir/native.stderr" ]; then
      echo "ok   CLI SSA work override [$backend]: budgets.ssa-work-ticks above the default publishes a runnable executable"
    else
      echo "FAIL CLI SSA work override [$backend]: expected status 0, version 0.1 and exit 40, got $rc and $status"
      cat "$pinned_dir/stdout" "$pinned_dir/stderr"
      check_failed "CLI SSA work override [$backend]"
    fi
    if [ "$rc" = 0 ]; then
      published_files "$pinned_dir/$out" >"$pinned_dir/published"
      for refused in missing unsupported future future_values malformed unknown; do
        case "$refused" in
          missing)
            printf '[budgets]\nssa-work-ticks = 200000000\n' >"$pinned_dir/Concrete.toml"
            expected="MANIFEST-PIN: Concrete.toml is missing required key 'language-rules-version' (supported value \"0.1\") [rule ConcreteSpec.Project.LanguagePinAccepted@1, Concrete.toml:1:1, bytes 0..0]" ;;
          unsupported)
            printf 'language-rules-version = "0.2"\n[budgets]\nssa-work-ticks = 200000000\n' >"$pinned_dir/Concrete.toml"
            expected="MANIFEST-PIN: Concrete.toml key 'language-rules-version' requests \"0.2\". This compiler supports \"0.1\". [rule ConcreteSpec.Project.LanguagePinAccepted@1, Concrete.toml:1:26, bytes 25..30]" ;;
          future)
            printf 'language-rules-version = "0.2"\n[policy]\n' >"$pinned_dir/Concrete.toml"
            expected="MANIFEST-PIN: Concrete.toml key 'language-rules-version' requests \"0.2\". This compiler supports \"0.1\". [rule ConcreteSpec.Project.LanguagePinAccepted@1, Concrete.toml:1:26, bytes 25..30]" ;;
          future_values)
            printf 'language-rules-version = "0.2"\n[policy]\nx = 1.5\nwhen = 1979-05-27T07:32:00Z\n[[workspace.members]]\n' >"$pinned_dir/Concrete.toml"
            expected="MANIFEST-PIN: Concrete.toml key 'language-rules-version' requests \"0.2\". This compiler supports \"0.1\". [rule ConcreteSpec.Project.LanguagePinAccepted@1, Concrete.toml:1:26, bytes 25..30]" ;;
          malformed)
            printf 'language-rules-version = "0.1.0"\n[budgets]\nssa-work-ticks = 200000000\n' >"$pinned_dir/Concrete.toml"
            expected="MANIFEST-VALUE: Concrete.toml key 'language-rules-version' must be a string in canonical MAJOR.MINOR form, for example \"0.1\" [rule ConcreteSpec.Project.Manifest.LanguageRulesVersionValueAccepted@1, Concrete.toml:1:26, bytes 25..32]" ;;
          unknown)
            printf "$pin"'[budgets]\nssa-work-ticks = 200000000\n[assumptions]\n' >"$pinned_dir/Concrete.toml"
            expected="MANIFEST-KEY: Concrete.toml has unknown table '[assumptions]' [rule ConcreteSpec.Project.Manifest.SchemaItemKnown@4, Concrete.toml:4:2, bytes 69..80]" ;;
        esac
        rc=0
        bounded_tool -c cli_class -l "$pinned_dir/stderr" tests:ssa-manifest-refusal \
          bounded "$native_secs" "${pinned_cli[@]}" build budget.con -o "$out/" --backend "$backend" \
          >"$pinned_dir/stdout" 2>"$pinned_dir/stderr" || rc=$?
        printf '%s\n' "$expected" >"$pinned_dir/expected-stderr"
        published_files "$pinned_dir/$out" >"$pinned_dir/published-after"
        if [ "$rc" = 1 ] && [ ! -s "$pinned_dir/stdout" ] && bounded_compare cmp -s "$pinned_dir/expected-stderr" "$pinned_dir/stderr" &&
            bounded_compare cmp -s "$pinned_dir/published" "$pinned_dir/published-after"; then
          echo "ok   CLI manifest refusal [$backend]: $refused pin or table refuses with status 1, publishing nothing"
        else
          echo "FAIL CLI manifest refusal [$backend]: $refused: expected status 1 and the diagnostic, got $rc"
          cat "$pinned_dir/stderr"
          check_failed "CLI manifest refusal [$backend]: $refused"
        fi
      done
    fi
  done
  # A pin-only manifest builds with the default limit on each backend and reports version 0.1.
  printf "$pin" >"$pinned_dir/Concrete.toml"
  printf 'fn main() -> u8 { return 42; }\n' >"$pinned_dir/answer.con"
  for backend in llvm lcb; do
    build tests:pin-only-build -c cli_class "pin-only manifest ($backend)" "$pinned_dir/pin-only-$backend.log" bounded "$native_secs" \
      "${pinned_cli[@]}" build answer.con -o "pin-only-$backend/" --backend "$backend"
    has_match -Fx 'language-rules version 0.1' <"$pinned_dir/pin-only-$backend.log"
    bounded_inventory_holds "$pinned_dir/pin-only-$backend" "$pinned_dir/pin-only-$backend/$backend.link.sha256"
    observe "$pinned_dir/pin-only-$backend/$backend.exe" "$pinned_dir/native" 10 20
    test "$(cat "$pinned_dir/native.status")" = 42
    test ! -s "$pinned_dir/native.stdout"
    test ! -s "$pinned_dir/native.stderr"
  done
  echo "ok   pin-only manifest builds both backends with version 0.1"
  check_bound_build() {
    local dest=$1
    shift
    build tests:bound-launcher-build -c cli_class "standalone bound launcher ($dest)" "$project_dir/$dest.log" bounded "$native_secs" "${cli[@]}" \
      build answer.con -o "$dest/" "$@"
    has_match -Fx 'language-rules version 0.1' <"$project_dir/$dest.log"
  }
  expected_receipt="$project_dir/runtime-premises.expected"
  # The catalog projection writes the receipt to its own output file, never through stdout.
  receipt_lean=scripts/checks/compiler/runtime_premises.lean
  if ! bounded_tool -c bounded_answer_class -l "$project_dir/runtime-premises.log" tests:runtime-receipt \
      bounded "$emit_secs" lake lean "$receipt_lean" -- --run "$receipt_lean" "$expected_receipt" \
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
    bounded_compare cmp -s "$expected_receipt" "$1"
  }
  check_bound_image() {
    local dest=$1
    local backend=$2
    bounded_inventory_holds "$project_dir/$dest" "$project_dir/$dest/$backend.link.sha256"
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
  if bounded_compare cmp -s "$receipt" "$project_dir/runtime-premises.substituted"; then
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

  publication_work="$work/ctl/publication"
  mkdir -p "$publication_work"/{occupied,empty}
  cp "$root/tests/slice0/answer.con" "$publication_work/answer.con"
  printf '%s' 'previous generation' >"$publication_work/occupied/keep"
  printf '%s' 'existing file' >"$publication_work/file"
  ln -s missing-target "$publication_work/dangling"
  publication_abs=$(cd "$publication_work" && pwd -P)
  past_root=$(printf '%s' "$publication_abs/" | sed 's|[^/]||g; s|/|../|g')
  occupied_outputs=(occupied empty file dangling missing/../occupied
    "$past_root${publication_abs#/}/occupied" "/$publication_abs/occupied")
  if [ -d "$publication_work/OCCUPIED" ]; then
    occupied_outputs+=(OCCUPIED)
  fi
  for output in "${occupied_outputs[@]}"; do
    rc=0
    (cd "$publication_work" && bounded "$native_secs" "$cli_bin" build answer.con -o "$output") \
      >"$publication_work/stdout" 2>"$publication_work/stderr" || rc=$?
    count=$((count + 1))
    if [ "$rc" = 2 ] && [ ! -s "$publication_work/stdout" ] &&
        has_match -F "output directory exists: $output;" <"$publication_work/stderr"; then
      echo "ok   CLI preserves occupied output $output"
    else
      echo "FAIL CLI occupied output $output: expected refusal before stdout" >&2
      cat "$publication_work/stderr" >&2
      check_failed "CLI occupied output $output"
    fi
  done
  rc=0
  (cd "$publication_work" && bounded "$native_secs" "$cli_bin" build answer.con -o /) \
    >"$publication_work/stdout" 2>"$publication_work/stderr" || rc=$?
  count=$((count + 1))
  if [ "$rc" != 2 ] || [ -s "$publication_work/stdout" ] ||
      ! has_match -F "invalid output directory: /" <"$publication_work/stderr"; then
    echo "FAIL CLI invalid output lost the original -o path" >&2
    check_failed "CLI invalid output"
  fi
  if [ "$(cat "$publication_work/occupied/keep")" != 'previous generation' ] ||
      [ "$(cat "$publication_work/file")" != 'existing file' ] ||
      [ "$(readlink "$publication_work/dangling")" != missing-target ] ||
      [ ! -d "$publication_work/empty" ] ||
      [ -n "$(find "$publication_work/empty" -mindepth 1 -print)" ] ||
      [ -e "$publication_work/missing" ] ||
      [ -n "$(find "$publication_work" -maxdepth 1 -name '*concrete-build-*' -print)" ]; then
    echo "FAIL CLI changed an occupied destination or created a stage" >&2
    check_failed "CLI occupied destination"
  fi
  check_cli_output_failure cli-build-stdout 1 bash -c 'cd "$1" && shift && exec "$@"' _ \
    "$publication_work" "$cli_bin" build answer.con -o failed-stdout --backend llvm
  if [ -e "$publication_work/failed-stdout" ] || [ -L "$publication_work/failed-stdout" ] ||
      [ -n "$(find "$publication_work" -maxdepth 1 -name '*concrete-build-*' -print)" ]; then
    echo "FAIL CLI stdout failure left a destination or stage" >&2
    check_failed "CLI stdout failure"
  fi
  # The CLI has no publication barrier: CONCRETE_PUBLICATION_CONTROL (the pre-fix trigger) and a
  # closed stdin change nothing, and the build publishes (fails on 1ccd0d32, where the CLI waited).
  rc=0
  (cd "$publication_work" && CONCRETE_PUBLICATION_CONTROL=wait bounded "$native_secs" "$cli_bin" \
    build answer.con -o env-out --backend llvm) </dev/null >"$publication_work/env.stdout" \
    2>"$publication_work/env.stderr" || rc=$?
  count=$((count + 1))
  if [ "$rc" = 0 ] && [ -f "$publication_work/env-out/llvm.exe" ] && [ ! -s "$publication_work/env.stderr" ] &&
      [ "$(cat "$publication_work/env.stdout")" = 'language-rules version 0.1' ]; then
    echo "ok   CLI ignores CONCRETE_PUBLICATION_CONTROL (no publication barrier)"
  else
    echo "FAIL CLI honored a publication barrier: status $rc" >&2
    cat "$publication_work/env.stderr" >&2
    check_failed "CLI publication barrier"
  fi
  # The qualification entry point (scripts/checks/compiler/publication_control.lean: the
  # development CLI's code over the same transaction, with a stdin barrier after its receipt) waits
  # after validating the stage.
  control_bin="$root/.lake/build/bin/concrete-publication-control"
  for control in inject interrupt; do
    rc=0
    bounded "$native_secs" bash -c '
      cd "$1" || exit 1
      control=$3
      coproc BUILD {
        exec "$2" build answer.con -o "$control-out" --backend llvm 2>"$control.stderr"
      }
      pid=$BUILD_PID
      stage=".concrete-build-$pid-0"
      IFS= read -r receipt <&"${BUILD[0]}" || exit 1
      [[ "$receipt" = "language-rules version "* ]] && [ -f "$stage/llvm.exe" ] || exit 1
      if [ "$control" = inject ]; then
        mkdir "$control-out" || exit 1
        printf "%s" "injected entry" >"$control-out/keep" || exit 1
        printf "publish\n" >&"${BUILD[1]}" || exit 1
        status=0
        wait "$pid" || status=$?
        [ "$status" = 2 ] && [ ! -e "$stage" ] &&
          [ "$(find "$control-out" -mindepth 1 -print)" = "$control-out/keep" ] &&
          [ "$(cat "$control-out/keep")" = "injected entry" ] &&
          grep -Fq "output directory exists: $control-out;" "$control.stderr"
      else
        kill "$pid" || exit 1
        status=0
        wait "$pid" || status=$?
        [ "$status" = 143 ] && [ -d "$stage" ] && [ ! -e "$control-out" ] &&
          [ ! -L "$control-out" ] || exit 1
        printf "%s" "stale generation" >"$stage/interrupted"
        "$4" build answer.con -o "$control-out" --backend llvm &&
          [ -f "$control-out/llvm.exe" ] && [ ! -e "$control-out/interrupted" ] &&
          [ "$(cat "$stage/interrupted")" = "stale generation" ]
      fi
    ' _ "$publication_work" "$control_bin" "$control" "$cli_bin" || rc=$?
    count=$((count + 1))
    if [ "$rc" = 0 ]; then
      echo "ok   CLI publication $control control"
    else
      echo "FAIL CLI publication $control control: status $rc" >&2
      cat "$publication_work/$control.stderr" >&2
      check_failed "CLI publication $control control"
    fi
  done

  echo "ok   standalone version and both native split builds"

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
  { echo "FAIL emitter import: the first line of $emitter_file is not 'import Concrete.Stages'"; check_failed "emitter import"; exit 1; }
sed '1s/^import Concrete\.Stages$/import Concrete/' "$emitter_file" >"$full_emitter_file"
tail -n +2 "$emitter_file" >"$work/emitter.body"
tail -n +2 "$full_emitter_file" >"$work/emitter-full.body"
[ "$(head -1 "$full_emitter_file")" = "import Concrete" ] &&
  bounded_compare cmp -s "$work/emitter.body" "$work/emitter-full.body" ||
  { echo "FAIL emitter import: the full-import variant differs beyond its import"; check_failed "emitter import"; exit 1; }
compiled_emitter tests:emitter-full-imports tests:emitter-full tests:emitter-full-run "$work/emitter-full" "$full_emitter_file"
full_emitter=("${compiled[@]}")
emit_compared=0
# emit_twice NAME FORM NARROW-DIR FULL-DIR CMD...: record the row's FORM (`runs`: its emit is followed
# by a native build and both backends' runs under NAME; `emit-only`: nothing runs under NAME after
# its emit; wrong_compiler.lean's `rowClass` reads the row's other records by it), then run CMD (an
# emit through the `emitter` array) with the
# narrow emitter into NARROW-DIR and with the full-import emitter into FULL-DIR, capturing each run's
# exit status and streams; replay the narrow run's streams and fail as it did; then require the two
# runs' statuses, streams and written files (a refused source writes none) to be equal byte for byte.
# A difference is recorded only from a comparison that ran: `diff -r` exit 1 (bounded_compare: any
# other status makes the gate INCOMPLETE), or an output directory one run wrote and the other did
# not.
emit_twice() {
  local name=$1
  local narrow=$3
  local full=$4
  local rc=0
  record_outcome "$name" expect "$2"
  shift 4
  local streams="$work/emit-streams/$name"
  mkdir -p "$streams/narrow" "$streams/full"
  "$@" "$narrow" >"$streams/narrow/stdout" 2>"$streams/narrow/stderr" || rc=$?
  echo "$rc" >"$streams/narrow/status"
  record_outcome "$name" emit "$rc"
  cat "$streams/narrow/stdout"
  cat "$streams/narrow/stderr" >&2
  # A status here is the emitter's reported answer (bounded_answer_class; anything else made the
  # gate INCOMPLETE already): the gate stops with its checks failed, and the record says why.
  [ "$rc" = 0 ] || exit 1
  rc=0
  (emitter=("${full_emitter[@]}"); "$@" "$full") >"$streams/full/stdout" 2>"$streams/full/stderr" || rc=$?
  echo "$rc" >"$streams/full/status"
  local differs=0
  bounded_compare diff -r "$streams/narrow" "$streams/full" >"$work/full-import.diff" || differs=1
  if [ -e "$narrow" ] && [ -e "$full" ]; then
    bounded_compare diff -r "$narrow" "$full" >>"$work/full-import.diff" || differs=1
  elif [ -e "$narrow" ] || [ -e "$full" ]; then
    echo "only one run wrote its output directory: narrow $([ -e "$narrow" ] && echo yes || echo no), full $([ -e "$full" ] && echo yes || echo no)" >>"$work/full-import.diff"
    differs=1
  fi
  if [ "$differs" = 1 ]; then
    head -40 "$work/full-import.diff"
    echo "FAIL $name: the emitter's output under import Concrete.Stages differs from import Concrete"
    check_failed "$name: full import"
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
  case "$expect" in "exit "*|"trap "*) form=runs ;; *) form=emit-only ;; esac
  emit_twice "$name" "$form" "$d" "$work/full/$name" emit_row_into "$test_manifest" "$program" "$target" "$expect"
  # An exit or trap row writes its artifacts, so the comparison above is never between two empty
  # runs; every other form (refuse, pending-refusal, llvm: a backend-limit refusal) is observed
  # through status and streams alone and writes none (the downstream checks, which see this too,
  # are skipped under EMIT_ONLY).
  case "$expect" in
    "exit "*|"trap "*)
      if [ ! -d "$d" ] || [ -z "$(ls -A "$d")" ]; then
        echo "FAIL $name: the emitter wrote no output for expectation '$expect'"; check_failed "$name: emitter output"
      fi ;;
    *)
      if [ -e "$d" ]; then
        echo "FAIL $name: the emitter wrote output for expectation '$expect', which writes none"; check_failed "$name: emitter output"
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
        check_failed "$name: refused build output"
      fi
      ;;
    *) check "$name" "$d" 10 20 ;;
  esac
  examples=$((examples + 1))
done <<<"$rows"
if [ "${CONCRETE_TEST_EMIT_ONLY:-0}" = 1 ]; then exit "$fail"; fi
help_rc=0
bounded_tool -c bounded_program_class tests:help bounded "$native_secs" "$cli_bin" help >"$work/ctl/help.stdout" 2>"$work/ctl/help.stderr" || help_rc=$?
count=$((count + 1))
# The canonical invalid-backend row also specifies the successful help text.
awk -F '\t' '$2 == "cli:invalid-backend" && sub(/^diagnostic 3 USAGE /, "", $3) {
  print $3
  count++
}
END { if (count != 1) exit 1 }
' "$root/tests/manifest.tsv" >"$work/ctl/help.expected"
if [ "$help_rc" = 0 ] && [ ! -s "$work/ctl/help.stderr" ] &&
    bounded_compare cmp -s "$work/ctl/help.expected" "$work/ctl/help.stdout"; then
  echo "ok   CLI help: status 0"
else
  echo "FAIL CLI help: expected status 0, usage on stdout, and empty stderr" >&2
  check_failed "CLI help"
fi
check_cli_output_failure cli-help-stdout 1 "$cli_bin" help
check_cli_output_failure cli-usage-stderr 2 "$cli_bin" invalid-command

"${emitter[@]}" backend-profile
emit_twice control-loop runs "$work/ctl/loop" "$work/full/control-loop" emit_control_into loop "$target"
expected_timeout check control-loop "$work/ctl/loop" 1 1
emit_twice control-invalid emit-only "$work/ctl/invalid" "$work/full/control-invalid" emit_control_into invalid "$target"
check control-invalid-word "$work/ctl/invalid" 10 20
# The comparison distinguishes: two rows' outputs differ, and a single changed byte is reported.
# `diff` must report a difference (exit 1) between two existing directories: a missing directory
# is no comparison (INCOMPLETE), and so is any other status (bounded_compare).
differ_exactly() { # differ_exactly CONTROL LEFT RIGHT
  if bounded_compare diff -rq "$2" "$3" >/dev/null; then
    echo "FAIL emitter import control $1: diff found no difference"; check_failed "emitter import control $1"
  fi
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
planted_lines=0
if ! bounded_compare diff "$full_emitter_file" "$planted_emitter_file" >"$work/planted.diff"; then
  planted_lines=$(awk '/^>/ { n++ } END { print n + 0 }' "$work/planted.diff")
fi
if [ "$planted_lines" != 1 ] ||
    ! has_match -F 'IO.FS.writeFile (dir / "status") (status ++ "\n\n")' <"$planted_emitter_file"; then
  echo "FAIL emitter import control planted: the one-byte variant of the status write did not apply"; check_failed "emitter import control planted"; exit 1
fi
IFS=$'\t' read -r _ answer_program answer_expect < <(grep -P '^answer\t' <<<"$rows")
planted_rc=0
# The control's planted failure is its own evidence, read from its log: its records stay out of the
# gate's outcome records (CONCRETE_TEST_OUTCOMES), whose check records are the gate's failures.
(
  fail=0
  test_outcomes=
  compiled_emitter tests:emitter-planted-imports tests:emitter-planted tests:emitter-planted-run "$work/emitter-planted" "$planted_emitter_file"
  full_emitter=("${compiled[@]}")
  emit_twice control-planted runs "$work/ctl/planted" "$work/full/control-planted" emit_row_into \
    "$test_manifest" "$answer_program" "$target" "$answer_expect"
  [ "$fail" = 1 ]
) >"$work/ctl/planted.log" 2>&1 || planted_rc=$?
if [ "$planted_rc" != 0 ] ||
    ! has_match -F "FAIL control-planted: the emitter's output under import Concrete.Stages differs from import Concrete" <"$work/ctl/planted.log"; then
  cat "$work/ctl/planted.log"
  echo "FAIL emitter import control planted: a one-byte difference in the full-import output was not reported"; check_failed "emitter import control planted"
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
judge "$e" "$(forge same 134 'concrete: trap: x\n' '')" || { echo "FAIL judge rejects an exact match"; check_failed "judge: exact match"; }
for c in "no-newline|134|concrete: trap: x|" "extra-newline|134|concrete: trap: x\n\n|" \
         "wrong-status|1|concrete: trap: x\n|" "stray-stdout|134|concrete: trap: x\n|42" \
         "incomplete|incomplete||" "runner-failed|runner-failed||"; do
  IFS='|' read -r n s err out <<<"$c"
  if judge "$e" "$(forge "$n" "$s" "$err" "$out")"; then
    echo "FAIL judge accepts a forged observation: $n"; check_failed "judge: forged $n"
  else
    echo "ok   judge rejects $n"
  fi
done

# A judge reads only a whole observation (bounded_observed, bounded_record): with one of the files
# observe writes missing (an observer killed before it wrote it, a disk that filled), its status
# empty, a status observe never writes, or a status no run has (999; 134 written 0134), or the
# expected status 999, it judges nothing: exit 3 and a `tool-failed observation` record naming
# that file (here in a log of the control's own), never a pass or a difference. Each starts from
# the exact match judge accepts above (the expected status 999 with an observed 999 too).
for whole in status stdout stderr empty-status unknown-status status-999 zero-status expected-999; do
  o=$(forge "whole-$whole" 134 'concrete: trap: x\n' '')
  e_whole=$e
  case "$whole" in
    empty-status) : >"$o.status"; record="malformed: $o.status"; what="an empty status" ;;
    unknown-status)
      echo unsupported-profile >"$o.status"; record="malformed: $o.status"; what="a status observe never writes" ;;
    status-999) echo 999 >"$o.status"; record="malformed: $o.status"; what="status 999" ;;
    zero-status) echo 0134 >"$o.status"; record="malformed: $o.status"; what="status 0134" ;;
    expected-999)
      e_whole="$work/ctl/judge-999"; mkdir -p "$e_whole"
      echo 999 >"$e_whole/status"; printf 'concrete: trap: x\n' >"$e_whole/stderr"; echo 999 >"$o.status"
      record="malformed: $e_whole/status"; what="the expected status 999" ;;
    *) rm -- "$o.$whole"; record="missing: $o.$whole"; what="a missing $whole file" ;;
  esac
  judge_rc=0
  (
    BOUNDED_GATE_LOG="$work/ctl/whole-$whole.log"
    : >"$BOUNDED_GATE_LOG"
    judge "$e_whole" "$o" || true
    echo judged
  ) >"$work/ctl/whole-$whole.out" 2>&1 || judge_rc=$?
  if [ "$judge_rc" = 3 ] && has_match -Fx "tool-failed observation $record" <"$work/ctl/whole-$whole.log" &&
      ! has_match -Fx judged <"$work/ctl/whole-$whole.out"; then
    echo "ok   judge: an observation with $what is INCOMPLETE, not a pass or a difference"
  else
    echo "FAIL judge: an observation with $what gave status $judge_rc, not INCOMPLETE"
    check_failed "judge: observation with $what"
  fi
done

# A capture that is not delivered whole is no observation (bounded_run, observe): an executable
# that writes one byte on stdout and exits 0, observed with bounded_run's copy of its stdout sent
# to /dev/full (a full disk: `cat` fails with ENOSPC; the shim changes only that destination),
# leaves no observation and a `capture-failed` record in the gate's log (here a log of the
# control's own), and judge is INCOMPLETE (exit 3, its stderr missing); observed without the shim,
# the same run is judged a difference (its stray stdout byte).
mkdir -p "$work/ctl/capture"
printf '#!/bin/sh\nprintf x\n' >"$work/ctl/capture/stdout-byte"
chmod +x "$work/ctl/capture/stdout-byte"
echo 0 >"$work/ctl/capture/status"; : >"$work/ctl/capture/stderr"
capture_rc=0
(
  BOUNDED_GATE_LOG="$work/ctl/capture/full.log"
  : >"$BOUNDED_GATE_LOG"
  cat() {
    case "${1:-}" in
      "$BOUNDED_DIR"/run.*/out) command cat "$@" >/dev/full ;;
      *) command cat "$@" ;;
    esac
  }
  observe "$work/ctl/capture/stdout-byte" "$work/ctl/capture/full" 10 20
  judge "$work/ctl/capture" "$work/ctl/capture/full" || true
  echo judged
) >"$work/ctl/capture/full.out" 2>&1 || capture_rc=$?
delivered_rc=0
observe "$work/ctl/capture/stdout-byte" "$work/ctl/capture/delivered" 10 20
judge "$work/ctl/capture" "$work/ctl/capture/delivered" || delivered_rc=$?
if [ "$capture_rc" = 3 ] && has_match -E '^capture-failed .*\(exit 0\)' <"$work/ctl/capture/full.log" &&
    has_match -Fx "tool-failed observation missing: $work/ctl/capture/full.stderr" <"$work/ctl/capture/full.log" &&
    ! has_match -Fx judged <"$work/ctl/capture/full.out" && [ "$delivered_rc" = 1 ]; then
  echo "ok   judge: a stdout whose copy fails (a full disk) is INCOMPLETE; delivered, the same run differs"
else
  cat "$work/ctl/capture/full.out"
  echo "FAIL judge: a failed stdout copy gave status $capture_rc (delivered: $delivered_rc), not INCOMPLETE"
  check_failed "judge: failed stdout copy"
fi

# Isolate the intentional watchdog failure from the gate's own bounded log.
(
  BOUNDED_LOG="$work/ctl/failed-watchdog.log"
  BOUNDED_EXEC="$work/ctl/nonexistent-watchdog.py"
  observe "$work/ctl/invalid/llvm.exe" "$work/ctl/failed-watchdog" 1 1
  [ "$(cat "$work/ctl/failed-watchdog.status")" = runner-failed ] &&
    ! judge "$work/ctl/loop" "$work/ctl/failed-watchdog"
) && echo "ok   observe distinguishes a failed watchdog from timeout" ||
  { echo "FAIL observe: watchdog failure was not classified separately"; check_failed "observe: failed watchdog"; }

# A status is the executable's only when it ran and ended by itself (bounded_run -m,
# bounded_exec.py): an absent executable, and one whose address-space cap cannot be set under a
# lower hard limit (Linux, which alone enforces the cap), never ran (`launch-failed`); a SIGKILL
# the watchdog did not send (here the program's own `kill -KILL`, which the watchdog sees exactly
# as one from the host), exit 127 of a script (its interpreter's status, as a loader's), and on
# Linux exit 127 of a dynamically linked program whose loader cannot load it (a copy of a built
# row executable whose needed `libc.so.6` is renamed) are not its own end (`interrupted`). Each is
# logged in the gate's log (here a log of the control's own, so the gate itself stays complete),
# never a status a judge compares. A program's own SIGABRT is its observation, 134 as a shell
# reports it; a dynamically linked program's own exit 127 is the observation of the row w_i16_sub.
printf '#!/bin/sh\nexit 127\n' >"$work/ctl/exits127"
printf '#!/bin/sh\nkill -KILL $$\n' >"$work/ctl/killed"
printf '#!/bin/sh\nkill -ABRT $$\n' >"$work/ctl/aborts"
chmod +x "$work/ctl/exits127" "$work/ctl/killed" "$work/ctl/aborts"
launch_control() { # launch_control LABEL EXE EXPECTED-STATUS [HARD-LIMIT-KB]
  (
    BOUNDED_LOG="$work/ctl/launch-$1.log"
    BOUNDED_GATE_LOG="$BOUNDED_LOG"
    : >"$BOUNDED_GATE_LOG"
    if [ -n "${4:-}" ]; then ulimit -v "$4"; fi
    observe "$2" "$work/ctl/launch-$1" 10 20
    [ "$(cat "$work/ctl/launch-$1.status")" = "$3" ] || exit 1
    case "$3" in
      launch-failed|interrupted) bounded_incomplete && ! judge "$work/ctl/loop" "$work/ctl/launch-$1" ;;
      *) ! bounded_incomplete ;;
    esac
  ) && echo "ok   observe: $1 gives $3" ||
    { echo "FAIL observe: $1 does not give $3"; check_failed "observe: $1"; }
}
launch_control "an absent executable" "$work/ctl/absent.exe" launch-failed
launch_control "a script that exits 127" "$work/ctl/exits127" interrupted
launch_control "a SIGKILL the watchdog did not send" "$work/ctl/killed" interrupted
launch_control "a program's own SIGABRT" "$work/ctl/aborts" 134
if [ "$(uname -s)" = Linux ]; then
  launch_control "a hard limit below the cap" "$work/ctl/exits127" launch-failed 600000
  LC_ALL=C sed 's/libc\.so\.6/libQ.so.6/' "$work/ctl/invalid/llvm.exe" >"$work/ctl/no-libc.exe"
  chmod +x "$work/ctl/no-libc.exe"
  if bounded_compare cmp -s "$work/ctl/invalid/llvm.exe" "$work/ctl/no-libc.exe"; then
    echo "FAIL observe: the loader control's executable needs no libc.so.6"; check_failed "observe: loader control"
  else
    launch_control "a program its loader cannot load" "$work/ctl/no-libc.exe" interrupted
  fi
fi

# A comparison decides a check only when it ran (bounded_compare): `diff` that cannot read an input
# (exit 2) is no comparison, exit 3 and a `tool-failed compare` record (here in a log of the
# control's own), never a difference; the same `diff` between two inputs it reads reports one.
compare_rc=0
(
  BOUNDED_GATE_LOG="$work/ctl/compare.log"
  : >"$BOUNDED_GATE_LOG"
  bounded_compare diff -r "$work/ctl/loop" "$work/ctl/absent-directory"
  echo "compared"
) >"$work/ctl/compare.out" 2>&1 || compare_rc=$?
differ_rc=0
bounded_compare diff -r "$work/ctl/loop" "$work/ctl/invalid" >/dev/null || differ_rc=$?
if [ "$compare_rc" = 3 ] && has_match -E '^tool-failed compare tool-failure \(status 2\): diff ' <"$work/ctl/compare.log" &&
    ! has_match -Fx compared <"$work/ctl/compare.out" && [ "$differ_rc" = 1 ]; then
  echo "ok   compare: a diff that cannot read an input is INCOMPLETE; one that reads both reports a difference"
else
  echo "FAIL compare: an unreadable input gave status $compare_rc, two readable inputs $differ_rc"
  check_failed "compare: unreadable input"
fi

for unavailable in runner-failed launch-failed interrupted; do
  echo "$unavailable" >"$e/status"
  : >"$e/stderr"
  if judge "$e" "$(forge "$unavailable" "$unavailable" '' '')"; then
    echo "FAIL judge accepts $unavailable as an observation"
    check_failed "judge: $unavailable"
  else
    echo "ok   judge rejects $unavailable even when the expected status matches"
  fi
done

# The controls of the native build's replay comparison and retained-file check (R-0757,
# replay_control.lean): the production build with a linker that does not reproduce its output, and
# with one that overwrites an object, is refused by exactly that check. Compiled in its own
# workspace: interpreted, hashing the pinned tools takes minutes.
if [ "${CONCRETE_TEST_MANIFEST_SKIP_CONTROLS:-0}" != 1 ]; then
  replay_dir="$work/replay-control"
  mkdir -p "$replay_dir"
  ln -s -- "$PWD" "$replay_dir/workspace"
  cp -- scripts/checks/compiler/replay_control.lean "$replay_dir/Main.lean"
  cp -- scripts/checks/compiler/replay_control.toml "$replay_dir/lakefile.toml"
  cp -- lean-toolchain "$replay_dir/lean-toolchain"
  build tests:replay-control-exe -c lake_class replay-control-exe "$work/replay-control-exe.log" \
    bounded 1800 lake -d "$replay_dir" build
  replay_control() { # replay_control WORK SOURCE [disk-full]
    bounded_tool -c bounded_answer_class tests:replay-control bounded 300 \
      "$replay_dir/.lake/build/bin/replay-control" "$@"
  }
  replay_rc=0
  replay_control "$work/replay-stages" tests/slice0/answer.con || replay_rc=$?
  case "$replay_rc" in
    0) ;;
    1) echo "FAIL replay control"; check_failed "replay control" ;;
    *) exit "$replay_rc" ;;
  esac
  # A source the compiler refuses is the control's failed check, not a tool failure (exit 3).
  replay_rc=0
  (
    BOUNDED_GATE_LOG="$work/ctl/replay-refused.log"
    : >"$BOUNDED_GATE_LOG"
    replay_control "$work/replay-refused" tests/slice0/two_site_second_trap.con
  ) >"$work/ctl/replay-refused.out" 2>&1 || replay_rc=$?
  if [ "$replay_rc" = 1 ] && has_match -F \
      'the compiler refuses tests/slice0/two_site_second_trap.con: CORE-CHECK: ' <"$work/ctl/replay-refused.out"; then
    echo "ok   replay control: a refused source is a failed check that names the source and the refusal"
  else
    cat "$work/ctl/replay-refused.out"
    echo "FAIL replay control on a refused source: expected a failed check naming it, got status $replay_rc"
    # A status that is no answer (0 or 1) is a tool's failure: this gate gives none either.
    case "$replay_rc" in
      0 | 1) check_failed "replay control: refused source" ;;
      *) cat "$work/ctl/replay-refused.log" >>"$BOUNDED_GATE_LOG"; exit "$replay_rc" ;;
    esac
  fi
  # A build that a full disk stops is a tool failure (exit 3 and the site's `tool-failed` record, here
  # in a log of the control's own), never a failed check, which would count as a mutant's kill.
  replay_rc=0
  (
    BOUNDED_GATE_LOG="$work/ctl/replay-disk-full.log"
    : >"$BOUNDED_GATE_LOG"
    replay_control "$work/replay-disk-full" tests/slice0/answer.con disk-full
  ) >"$work/ctl/replay-disk-full.out" 2>&1 || replay_rc=$?
  if [ "$replay_rc" = 3 ] &&
      has_match -E '^tool-failed tests:replay-control tool-failure ' <"$work/ctl/replay-disk-full.log" &&
      has_match -F 'run the llvm native build: resource exhausted (error code: 28' <"$work/ctl/replay-disk-full.out"; then
    echo "ok   replay control: a build stopped by a full disk is a tool failure, not a failed check"
  else
    cat "$work/ctl/replay-disk-full.out"
    echo "FAIL replay control on a full disk: expected a tool failure naming it, got status $replay_rc"
    # A status that is no answer (0 or 1) is a tool's failure: this gate gives none either.
    case "$replay_rc" in
      0 | 1) check_failed "replay control: full disk" ;;
      *) cat "$work/ctl/replay-disk-full.log" >>"$BOUNDED_GATE_LOG"; exit "$replay_rc" ;;
    esac
  fi
fi

# The dual-route native process-run harness (checked and unchecked routes, LLVM and LCB, bound
# builds, pinned replay, runtime receipts and their controls) runs on every native leg against the
# selected manifest. Manifest control runs (CONCRETE_TEST_MANIFEST_SKIP_CONTROLS=1) skip it: the
# harness carries its own manifest controls.
if [ "${CONCRETE_TEST_MANIFEST_SKIP_CONTROLS:-0}" != 1 ]; then
  # The nested boundary's control: the harness on a manifest that does not exist is refused by
  # the manifest validator's reported answer, its own failed check: it exits 1 with exactly that
  # check's label recorded (`manifest row source_answer refused`). The classifier reads an exit 1
  # without a recorded check, and a 0 with one, as incomplete (the harness turns its own exit 1
  # without a failed check into 3). nested_control_class: the harness's 1 is this control's
  # expected outcome, its 0 an answer (the control fails), anything else (its 3 included) a tool's.
  nested_control_class() {
    case "$1" in
      1) echo ok ;;
      0) echo "exit 0" ;;
      *) echo tool-failure ;;
    esac
  }
  nested_rc=0
  : >"$work/ctl/nested-failures"
  CONCRETE_TEST_MANIFEST="$work/ctl/absent-manifest.tsv" CONCRETE_DUAL_ROUTE_FAILURES="$work/ctl/nested-failures" \
    bounded_tool -c nested_control_class tests:nested-control \
    bash scripts/checks/compiler/dual_route_harness.sh >"$work/ctl/nested.log" 2>&1 || nested_rc=$?
  : >"$work/ctl/no-failures"
  printf 'a check\n' >"$work/ctl/one-failure"
  if [ "$nested_rc" = 1 ] && [ "$(cat "$work/ctl/nested-failures")" = "manifest row source_answer refused" ] &&
      [ "$(bounded_nested_class 1 "$work/ctl/no-failures")" = incomplete ] &&
      [ "$(bounded_nested_class 0 "$work/ctl/one-failure")" = incomplete ] &&
      [ "$(bounded_nested_class 1 "$work/ctl/one-failure")" = failed ] &&
      [ "$(bounded_nested_class 0 "$work/ctl/no-failures")" = ok ]; then
    echo "ok   nested harness: an exit 1 is a failed check only with the checks it records"
  else
    cat "$work/ctl/nested.log"
    echo "FAIL nested harness: an absent manifest gave status $nested_rc and labels: $(tr '\n' ';' <"$work/ctl/nested-failures")"
    check_failed "nested harness: exit without a check"
  fi
  # A nested gate (bounded_nested_class): it fails this gate only with its own verdict, exit 1 and
  # the label of each of its checks that failed (CONCRETE_DUAL_ROUTE_FAILURES), each recorded here
  # as this gate's failed check; an exit 1 without one, its INCOMPLETE (3), a failure to set up (2)
  # or any other status makes this gate INCOMPLETE.
  dual_route_rc=0
  dual_route_failures="$work/dual-route-failures"
  : >"$dual_route_failures"
  CONCRETE_TEST_MANIFEST="$test_manifest" CONCRETE_DUAL_ROUTE_FAILURES="$dual_route_failures" \
    bounded_tool -c bounded_nested_class -l "$dual_route_failures" tests:dual-route-harness \
    bash scripts/checks/compiler/dual_route_harness.sh || dual_route_rc=$?
  if [ "$dual_route_rc" = 0 ]; then
    echo "ok   dual-route harness"
  else
    while IFS= read -r label; do
      echo "FAIL dual-route harness: $label"
      check_failed "dual-route harness: $label"
    done <"$dual_route_failures"
  fi
fi

[ "$examples" -gt 0 ] || { echo "tests: no examples ran" >&2; exit 1; }
echo "tests: $examples examples, $count backend runs (controls included)"
exit "$fail"
