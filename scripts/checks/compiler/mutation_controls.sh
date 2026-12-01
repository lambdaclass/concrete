#!/usr/bin/env bash
# Lean mutation controls: the specification and interface mutants that qualify the stage audits,
# the unreachable-statement fixture, the backend policy revisions (refusal_mutation_controls.py)
# and the memory-exhaustion rollback proof (memory_exhaustion_mutation.py).
#
# Every mutant rebuilds the modules that import the mutated one in a variant library; nothing here
# runs a native executable, so this gate runs once, on Linux (CI job "Mutation controls (Lean)").
# The LLVM printer mutants run native code and stay in the per-platform tests
# (scripts/checks/compiler/tests.sh).
#
# Run from the repository root inside the compiler's devshell (`nix develop`). Each leg builds its
# mutants in one bounded pool (scripts/checks/lib/mutant_build.py): as many Lean processes as the
# CPUs and the available memory allow under the leg's measured per-process budget
# (CONCRETE_MUTANT_JOBS overrides the count), each with the CPUs left per process as threads. A leg
# exits 1 on a wrong verdict and 2 on a harness error; a timeout is INCOMPLETE
# (scripts/checks/lib/bounded.sh), never a pass. Both legs always run.
#
# Each leg's bound against its measured time on the CI runner (x86-64 Linux, 4 CPUs, CI run
# 46692076757 on 2026-12-01): refusal 754 s of 1500 s (50%), memory exhaustion 72 s of 300 s (24%).
# bounded.sh re-runs a timed-out leg once with twice the bound; that is INCOMPLETE if it times out.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/../../.."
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
leg refusal 1500 scripts/checks/compiler/refusal_mutation_controls.py
leg memory-exhaustion 300 scripts/checks/compiler/memory_exhaustion_mutation.py
exit "$failed"
