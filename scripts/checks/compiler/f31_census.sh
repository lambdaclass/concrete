#!/usr/bin/env bash
# F31 census controls: scripts/spec/f31_census_controls.py on disposable inputs (command
# boundaries, tracked inputs, whole-inventory publication). This gate does not run the migration
# census itself; run it with scripts/spec/f31_census.py --output NEW_DIRECTORY. Import fidelity
# (ISS-0085) is scripts/checks/compiler/import_fidelity.sh.
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/../lib/gate_env.sh"
cd "$(dirname "${BASH_SOURCE[0]}")/../../.."
source scripts/checks/lib/git_sandbox.sh
git_sandbox
work=$(mktemp -d)
BOUNDED_PARENT="$work"
source scripts/checks/lib/bounded.sh
trap 'bounded_summary; rm -rf "$work"' EXIT
bounded_run -i /dev/null 120 -- python3 -B scripts/spec/f31_census_controls.py
