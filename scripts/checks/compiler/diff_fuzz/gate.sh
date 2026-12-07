#!/usr/bin/env bash
# Run from the repository root after the compiler gate builds the driver.
set -euo pipefail
source scripts/checks/lib/gate_env.sh || exit 2
gate_limits 64 40000
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
BOUNDED_PARENT="$work"
source scripts/checks/lib/bounded.sh
trap 'bounded_summary; rm -rf "$work"' EXIT
[[ "$BOUNDED_HAVE_WATCHDOG" == 1 ]]
dir=scripts/checks/compiler/diff_fuzz
bounded_run 60 -- lake env lean -M 16000 --root="$dir" -o "$work/Slice0.olean" "$dir/Slice0.lean"
bounded_run 120 -- env LEAN_PATH="$work${LEAN_PATH:+:$LEAN_PATH}" lake env lean -M 16000 "$dir/Gate.lean"
