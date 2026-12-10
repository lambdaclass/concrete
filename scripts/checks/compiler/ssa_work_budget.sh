#!/usr/bin/env bash
# Keep the 160-function checked-add family within 75% of the default budget.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/../../.."
source scripts/checks/lib/gate_env.sh
gate_limits 64 40000
work=$(mktemp -d)
# The bench's elaboration runs through bounded_tool (lib/bounded.sh) at a registered site
# (scripts/checks/compiler/wrong_compiler.lean, `toolSites`): a Lean error at a source position (the
# bench over its budget) fails this gate; Lake's or Lean's own failure makes it INCOMPLETE (exit 3).
# The trap writes to the gate's saved stdout: a tool's failure exits inside bounded_tool, while the
# redirection into bench.log is still in effect.
trap 'rc=$?; { [ ! -s "$work/bench.log" ] || cat "$work/bench.log"; bounded_summary; } >&"${BOUNDED_STDOUT:-1}" || true
  if declare -F bounded_incomplete >/dev/null && bounded_incomplete; then
    echo "INCOMPLETE: a bounded run timed out twice or lost its runner, or a tool failed (status $rc); not a pass" >&"${BOUNDED_STDOUT:-1}"; rc=3
  fi
  rm -rf "$work"; exit "$rc"' EXIT
BOUNDED_PARENT="$work"
source scripts/checks/lib/bounded.sh
# lake_class, for bounded_tool.
source scripts/checks/lib/slice0_sources.sh

cp scripts/proofs/ssa_cert_bench.lean "$work/Bench.lean"
cat >>"$work/Bench.lean" <<'LEAN'

#eval Concrete.Validation.SSACertBench.bench "functions" 160 2 4 false (some 48_000_000)
LEAN
printf '%s\n' 'family,functions,diamonds_or_chain_blocks,live_root_width,checker_steps,compiled_ns,checker_ns,kernel_ns'
bounded_tool -c lake_class -l "$work/bench.log" budget:bench \
  bounded_run 180 -- lake lean "$work/Bench.lean" -- -DwarningAsError=true -DautoImplicit=false >"$work/bench.log" 2>&1
