#!/usr/bin/env bash
# Mutation controls, by leg: `mutation_controls.sh LEG...` with LEG among
#   refusal            the specification and interface mutants that qualify the stage audits, the
#                      unreachable-statement fixture and the backend policy revisions
#                      (refusal_mutation_controls.py);
#   memory-exhaustion  the memory-exhaustion rollback proof (memory_exhaustion_mutation.py);
#   llvm               the LLVM printer mutants (llvm_mutation_controls.py).
# Every mutant rebuilds the modules that import the mutated one in a variant library. The refusal
# and memory-exhaustion legs run no native executable, so CI runs them once, on Linux (job
# "Mutation controls (Lean)"); the LLVM leg runs native code, so CI runs it on every platform
# (job "LLVM mutation controls (ARCH)"), in its own job so that neither it nor the manifest tests
# crowd the other's time limit.
#
# Run from the repository root inside the compiler's devshell (`nix develop`). Each leg builds its
# mutants in one bounded pool (scripts/checks/lib/mutant_build.py): as many Lean processes as the
# CPUs and the available memory allow under the leg's measured per-process budget
# (CONCRETE_MUTANT_JOBS overrides the count), each with the CPUs left per process as threads. A leg
# exits 1 on a wrong verdict and 2 on a harness error; a timeout is INCOMPLETE
# (scripts/checks/lib/bounded.sh), never a pass. Every leg named runs.
#
# Each leg's bound against its measured time on the CI runners (CI run 46853518715, 2026-12-02):
# refusal 832 s of 1500 s (55%) and memory exhaustion 100 s of 300 s (33%) on x86-64 Linux (job
# Mutation controls (Lean)); llvm 709 s of 900 s (79%) on aarch64-macos, 3 CPUs, and 290 s (32%)
# on x86-64 Linux (jobs LLVM mutation controls).
# bounded.sh re-runs a timed-out leg once with twice the bound; that is INCOMPLETE if it times out.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/../../.."
[ "$#" -gt 0 ] || { echo "usage: mutation_controls.sh LEG... (refusal, memory-exhaustion, llvm)" >&2; exit 2; }
for name in "$@"; do
  case $name in refusal | memory-exhaustion | llvm) ;;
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

bounded_run -i /dev/null 1800 -- lake build >"$work/lake-build.log" 2>&1 \
  || { tail -n 200 "$work/lake-build.log" >&2; echo "mutation_controls: lake build failed" >&2; exit 1; }

failed=0
# leg NAME SECS SCRIPT: run one leg, print its log and wall time.
leg() {
  local name=$1
  local secs=$2
  local script=$3
  local rc=0
  local start=$SECONDS
  bounded_run -i /dev/null "$secs" -- lake env python3 -B "$script" \
    >"$work/$name.log" 2>&1 || rc=$?
  cat "$work/$name.log"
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
    memory-exhaustion) leg memory-exhaustion 300 scripts/checks/compiler/memory_exhaustion_mutation.py ;;
    llvm) leg llvm 900 scripts/checks/compiler/llvm_mutation_controls.py ;;
  esac
done
exit "$failed"
