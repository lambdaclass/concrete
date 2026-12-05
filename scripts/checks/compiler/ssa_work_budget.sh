#!/usr/bin/env bash
# Keep the 160-function checked-add family within 75% of the default budget.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/../../.."
source scripts/checks/lib/gate_env.sh
gate_limits 64 40000
work=$(mktemp -d)
trap 'bounded_summary; rm -rf "$work"' EXIT
BOUNDED_PARENT="$work"
source scripts/checks/lib/bounded.sh

cp scripts/proofs/ssa_cert_bench.lean "$work/Bench.lean"
cat >>"$work/Bench.lean" <<'LEAN'

#eval Concrete.Validation.SSACertBench.bench "functions" 160 2 4 false (some 48_000_000)
LEAN
printf '%s\n' 'family,functions,diamonds_or_chain_blocks,live_root_width,checker_steps,compiled_ns,checker_ns,kernel_ns'
bounded_run 180 -- lake lean "$work/Bench.lean" -- -DwarningAsError=true -DautoImplicit=false
