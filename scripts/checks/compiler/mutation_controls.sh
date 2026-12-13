#!/usr/bin/env bash
# Mutation controls, by leg: `mutation_controls.sh LEG...` with LEG among
#   refusal            mutants for stage audits, the unreachable-statement fixture, backend
#                      policy revisions, typed validator length mismatches and slice 1's
#                      mutation-control waivers (refusal_mutation_controls.py); `refusal:K/N` runs only shard K of N of
#                      them (its deterministic partition by planned module builds), so the N
#                      legs refusal:1/N ... refusal:N/N together run every mutant;
#   memory-exhaustion  the memory-exhaustion rollback proof (memory_exhaustion_mutation.py);
#   llvm               the LLVM printer mutants (llvm_mutation_controls.py).
# Every mutant rebuilds the modules that import the mutated one in a variant library. The refusal
# and memory-exhaustion legs run no native executable, so CI runs them once, on Linux (job
# "Mutation controls (Lean, shard K of 2)"); the LLVM leg runs native code, so CI runs it on every platform
# (job "LLVM mutation controls (ARCH)"), in its own job so that neither it nor the manifest tests
# crowd the other's time limit.
#
# Run from the repository root inside the compiler's devshell (`nix develop`). The named legs'
# base builds run first (below: the default targets, or for llvm only its fixtures' import
# closure). Each leg builds its mutants in one bounded pool (scripts/checks/lib/mutant_build.py): as many Lean processes as the
# CPUs and the available memory allow under the leg's measured per-process budget
# (CONCRETE_MUTANT_JOBS overrides the count), each with the CPUs left per process as threads. A leg
# exits 1 on a wrong verdict and 2 on a harness error; a timeout is INCOMPLETE
# (scripts/checks/lib/bounded.sh), never a pass. Every leg named runs.
#
# Each leg's bound against its measured time on the CI runners (CI run 46934101647, 2026-12-02):
# refusal 616 s of 1500 s (41%) and memory exhaustion 76 s of 300 s (25%) on x86-64 Linux (job
# Mutation controls (Lean)); llvm 818 s of 900 s (91%) on aarch64-macos, 3 CPUs, and 398 s (44%)
# on x86-64 Linux (jobs LLVM mutation controls). The refusal leg took 894 s for 402 module builds
# on main at 142a52743 (CI run 47604221559); the registered driver's producers raised its plan to
# 636, so CI runs it in two shards of 318 planned builds each (jobs Mutation controls (Lean,
# shard K of 2)), each bound by the leg's 1500 s.
# bounded.sh re-runs a timed-out leg once with twice the bound; that is INCOMPLETE if it times out.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/../../.."
[ "$#" -gt 0 ] || { echo "usage: mutation_controls.sh LEG... (refusal, refusal:K/N, memory-exhaustion, llvm)" >&2; exit 2; }
for name in "$@"; do
  case $name in refusal | memory-exhaustion | llvm) ;;
    refusal:*)
      [[ $name =~ ^refusal:([1-9][0-9]*)/([1-9][0-9]*)$ ]] && ((BASH_REMATCH[1] <= BASH_REMATCH[2])) \
        || { echo "mutation_controls: bad shard $name (refusal:K/N with 1 <= K <= N)" >&2; exit 2; } ;;
    *) echo "mutation_controls: unknown leg $name" >&2; exit 2 ;;
  esac
done
work=$(mktemp -d)
trap 'rc=$?; bounded_summary || true
  if [ "$rc" = 0 ] && grep -Eqs "^(incomplete|runner-failed)" "${BOUNDED_LOG:-/nonexistent}"; then
    echo "INCOMPLETE: a bounded run timed out twice or lost its runner; not a pass"; rc=3
  fi
  rm -rf "${work:?}"; exit "$rc"' EXIT
BOUNDED_PARENT="$work"
# shellcheck source=scripts/checks/lib/bounded.sh
source scripts/checks/lib/bounded.sh
[ "$BOUNDED_HAVE_WATCHDOG" = 1 ] || { echo "mutation_controls: python3 is required for bounded runs" >&2; exit 2; }
# shellcheck source=scripts/checks/lib/limits.sh
source scripts/checks/lib/limits.sh
gate_limits 64 40000

# The peak a leg prints is the integer it compares and records (scripts/checks/lib/mutant_build.py).
python3 -I scripts/checks/lib/mutant_build.py peak-control \
  || { echo "mutation_controls: the peak conversion control failed" >&2; exit 2; }

# Each leg's base build is the import closure of the files it observes, and no more. The refusal
# and memory-exhaustion legs observe modules of every default target (ConcreteSpec, Concrete and
# ConcreteChecks.StageInterfaces), so they build the default targets. The llvm leg observes one
# file, llvm_fixtures (this script is its one owner and passes it to the leg), and its module graph
# is that file's import closure: `lake setup-file` builds the closure that Lean reads from the
# file's header, and nothing else. A base short of a module a leg loads is a harness error, never
# a verdict: module_graph.lean refuses a missing .olean and Lean a missing import.
# base_build NAME CMD...: CMD under the base build's bound, its log printed on failure.
base_build() {
  local name=$1
  shift
  bounded_run -i /dev/null 1800 -- "$@" >"$work/$name.log" 2>&1 \
    || { tail -n 200 "$work/$name.log" >&2; echo "mutation_controls: $* failed" >&2; exit 1; }
}
llvm_fixtures=scripts/checks/compiler/llvm_rendering.lean
default_base=0
llvm_base=0
for name in "$@"; do
  if [ "$name" = llvm ]; then llvm_base=1; else default_base=1; fi
done
[ "$default_base" = 0 ] || base_build lake-build lake build
[ "$llvm_base" = 0 ] || base_build llvm-base lake setup-file "$llvm_fixtures"

failed=0
# leg NAME SECS SCRIPT [ARG...]: run one leg, print its log and wall time.
leg() {
  local name=$1
  local secs=$2
  local script=$3
  shift 3
  local log="$work/${name//[^A-Za-z0-9-]/_}.log"
  local rc=0
  local start=$SECONDS
  bounded_run -i /dev/null "$secs" -- lake env python3 -B "$script" "$@" \
    >"$log" 2>&1 || rc=$?
  cat "$log"
  if [ "$rc" = 0 ]; then
    echo "ok   $name mutation controls ($((SECONDS - start)) s)"
  else
    if bounded_is_incomplete "$rc"; then
      echo "INCOMPLETE $name mutation controls"
    else
      echo "FAIL $name mutation controls (exit $rc, $((SECONDS - start)) s)"
    fi
    failed=1
  fi
}
for name in "$@"; do
  case $name in
    refusal) leg refusal 1500 scripts/checks/compiler/refusal_mutation_controls.py ;;
    refusal:*) leg "$name" 1500 scripts/checks/compiler/refusal_mutation_controls.py --shard "${name#refusal:}" ;;
    memory-exhaustion) leg memory-exhaustion 300 scripts/checks/compiler/memory_exhaustion_mutation.py ;;
    llvm) leg llvm 900 scripts/checks/compiler/llvm_mutation_controls.py "$llvm_fixtures" ;;
  esac
done
exit "$failed"
