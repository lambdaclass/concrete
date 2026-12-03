#!/usr/bin/env bash
# THE CI WAITER NEVER READS SILENCE AS "PENDING", NEVER POLLS FASTER THAN EVERY 5 MINUTES AND NEVER
# GIVES A VERDICT PAST ITS DEADLINE (ISS-0141).
#
# scripts/ci-wait.py waits for one GitHub Actions run (by run id, SHA or branch) and prints one result
# line. This gate runs its offline controls (scripts/checks/lib/ci_wait_test.py): a scripted fake `gh`
# that fails a control on any request its plan did not expect, a fake clock and sleep, real flock(2)
# locks with a holder process that is killed, and the script itself as a process against a fake gh on
# PATH. A run over its time budget is INCOMPLETE, not a pass (lib/bounded.sh).
set -uo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib/gate_env.sh" || exit 2
ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
[ -f "$ROOT_DIR/scripts/ci-wait.py" ] || { echo "FATAL: scripts/ci-wait.py missing" >&2; exit 2; }
TMP="$(mktemp -d)" || { echo "FATAL: mktemp failed" >&2; exit 2; }
trap 'rm -rf "$TMP"' EXIT
BOUNDED_PARENT="$TMP"
source "$ROOT_DIR/scripts/checks/lib/bounded.sh"

bounded_run -i /dev/null 120 -- python3 -I -W error::ResourceWarning \
  "$ROOT_DIR/scripts/checks/lib/ci_wait_test.py" "$ROOT_DIR/scripts/ci-wait.py"
rc=$?
bounded_summary
if bounded_is_incomplete "$rc"; then
  echo "CI-WAIT-GATE: INCOMPLETE (the controls timed out twice)"
  exit 1
fi
[ "$rc" = 0 ] && echo "CI-WAIT-GATE: pass" || echo "CI-WAIT-GATE: FAIL (exit $rc)"
exit "$rc"
