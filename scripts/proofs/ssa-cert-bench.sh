#!/usr/bin/env bash
# Measure the registered SSA producer and its checker inside nix develop.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/../.."
source scripts/checks/lib/gate_env.sh
gate_limits 64 40000
kernel=false
if [[ ${1:-} == --kernel ]]; then
  kernel=true
  shift
fi
base=${1:-4}
[[ $# -le 1 && "$base" =~ ^[1-9][0-9]?$ ]] ||
  { echo "usage: $0 [--kernel] [base size, 1–99]" >&2; exit 2; }
work=$(mktemp -d)
trap 'bounded_summary; rm -rf "$work"' EXIT
BOUNDED_PARENT="$work"
source scripts/checks/lib/bounded.sh
export LEAN_NUM_THREADS=4

bounded_run 180 -- lake build +Concrete.Memory.ReferenceSSA +Concrete.Memory.Lowering +Concrete.Profile +ConcreteChecks.SSARenaming.Fixtures
printf '%s\n' 'family,functions,diamonds_or_chain_blocks,live_root_width,checker_steps,compiled_ns,checker_ns,kernel_ns'
sample() {
  local family=$1
  local functions=$2
  local diamonds=$3
  local width=$4
  cp scripts/proofs/ssa_cert_bench.lean "$work/Bench.lean"
  printf '\n#eval Concrete.Validation.SSACertBench.bench "%s" %s %s %s %s\n' \
    "$family" "$functions" "$diamonds" "$width" "$kernel" >>"$work/Bench.lean"
  bounded_run 90 -- lake env lean -DwarningAsError=true -DautoImplicit=false "$work/Bench.lean"
}
for n in "$base" "$((8 * base))"; do
  sample functions "$n" 2 4
  sample cfg 1 "$n" 1
  sample live-in 1 2 "$n"
done
if ! "$kernel"; then
  sample cfg 1 64 1
  sample live-in 1 22 4
fi
for fixture in destructure residual edge entry-reentry; do
  cp scripts/proofs/ssa_cert_bench.lean "$work/Bench.lean"
  printf '\n#eval Concrete.Validation.SSACertBench.benchRegistered "%s" %s\n' \
    "$fixture" "$kernel" >>"$work/Bench.lean"
  bounded_run 90 -- lake env lean -DwarningAsError=true -DautoImplicit=false "$work/Bench.lean"
done
