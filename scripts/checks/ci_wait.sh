#!/usr/bin/env bash
# THE CI WAITER NEVER READS SILENCE AS "PENDING" AND NEVER POLLS FASTER THAN EVERY 5 MINUTES.
#
# scripts/ci-wait.sh waits for one GitHub Actions run (by run id, SHA or branch) and prints one result
# line. This gate runs it offline against a scripted fake `gh` and a fake `sleep`: the fake gh answers
# each call from a plan, in order, and records any call the plan did not expect, so every control
# also checks which requests were made and that none was made while the budget was spent. The fake
# sleep records each pause, so the controls check the 5-minute floor without waiting.
#
# Controls: a run in progress that succeeds (0) and one that fails, with the failed job names (1); a
# cancelled run (3); a spent rate limit, where the waiter sleeps until the reset before its next
# request; empty and failed gh answers, which back off (doubling, at most 15 minutes) and are never
# pending, ending the wait only at --timeout; a SHA with no run yet
# that appears later; a SHA whose run never appears (3); a run at another SHA (3); a run that does not
# complete before --timeout (3); a branch; an --interval under 300 s (2, no request); and a second
# waiter on the same run, which waits on the first's lock without polling.
set -uo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib/gate_env.sh" || exit 2
ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
WAITER="$ROOT_DIR/scripts/ci-wait.sh"
[ -f "$WAITER" ] || { echo "FATAL: scripts/ci-wait.sh missing" >&2; exit 2; }
TMP="$(mktemp -d)" || exit 2
trap 'rm -rf "$TMP"' EXIT
REAL_SLEEP="$(command -v sleep)"
PASS=0; FAIL=0
ok(){ echo "  ok   $1"; PASS=$((PASS+1)); }
no(){ echo "  FAIL $1"; FAIL=$((FAIL+1)); }

mkdir -p "$TMP/bin" "$TMP/run"
# The fake gh: each plan line is "<argument prefix>|<exit status>|<stdout>". A call that does not
# start with the next line's prefix, or a call after the plan ran out, is recorded in unexpected.
cat > "$TMP/bin/gh" <<'EOF'
#!/usr/bin/env bash
n="$(cat "$FAKE_DIR/next" 2>/dev/null || echo 1)"
line="$(sed -n "${n}p" "$FAKE_DIR/plan")"
echo $((n + 1)) > "$FAKE_DIR/next"
prefix="${line%%|*}"; rest="${line#*|}"; status="${rest%%|*}"; body="${rest#*|}"
args="$*"
if [ -z "$line" ] || [ "${args:0:${#prefix}}" != "$prefix" ]; then
  echo "gh $*" >> "$FAKE_DIR/unexpected"; exit 99
fi
[ -z "$body" ] || printf '%s\n' "$body"
[ "$status" = 0 ] || echo "gh: fake failure $status" >&2
exit "$status"
EOF
cat > "$TMP/bin/sleep" <<'EOF'
#!/usr/bin/env bash
echo "$1" >> "$FAKE_DIR/sleeps"
EOF
chmod +x "$TMP/bin/gh" "$TMP/bin/sleep"

SHA=1111111111111111111111111111111111111111  # all digits: still a SHA, not a run id
OTHER=2222222222222222222222222222222222222222
RESET_IN=1000
budget_ok='api rate_limit|0|{"resources":{"core":{"remaining":4000,"reset":1}}}'
budget_spent() { printf 'api rate_limit|0|{"resources":{"core":{"remaining":0,"reset":%s}}}' "$(( $(date +%s) + RESET_IN ))"; }
view() { printf 'run view 77 -R lambdaclass/concrete --json status|0|{"status":"%s","conclusion":"%s","headSha":"%s"}' "$1" "$2" "${3:-$SHA}"; }
jobs_of() { printf 'run view 77 -R lambdaclass/concrete --json jobs|0|{"jobs":[%s]}' "$1"; }
job() { printf '{"name":"%s","conclusion":"%s"}' "$1" "$2"; }
list() { printf 'run list -R lambdaclass/concrete --workflow CI %s|0|%s' "$1" "$2"; }

# wait_with NAME PLAN-LINES... -- ARGS...: runs the waiter; sets OUT_LINE, ERR, RC, SLEEPS, UNEXPECTED, LEFT.
wait_with() {
  local d="$TMP/case-$1"; shift
  mkdir -p "$d"
  : > "$d/plan"
  while [ "$1" != -- ]; do printf '%s\n' "$1" >> "$d/plan"; shift; done
  shift
  RC=0
  OUT_LINE="$(FAKE_DIR="$d" PATH="$TMP/bin:$PATH" XDG_RUNTIME_DIR="$TMP/run" \
    timeout 60 bash "$WAITER" "$@" 2> "$d/err")" || RC=$?
  ERR="$(cat "$d/err")"
  SLEEPS=""
  [ ! -f "$d/sleeps" ] || SLEEPS="$(tr '\n' ' ' < "$d/sleeps" | sed 's/ $//')"
  UNEXPECTED="$(cat "$d/unexpected" 2>/dev/null)"
  LEFT=$(( $(wc -l < "$d/plan") + 1 - $(cat "$d/next" 2>/dev/null || echo 1) ))
}
# expect LABEL RC LINE [SLEEPS]: the exit status, the exact result line, every planned call made and
# no other, and (when given) the exact pauses.
expect() {
  local why=""
  [ "$RC" = "$2" ] || why="exit $RC, not $2"
  [ "$OUT_LINE" = "$3" ] || why="$why; line '$OUT_LINE'"
  [ -z "$UNEXPECTED" ] || why="$why; unexpected: $UNEXPECTED"
  [ "$LEFT" = 0 ] || why="$why; $LEFT planned calls not made"
  [ $# -lt 4 ] || [ "$SLEEPS" = "$4" ] || why="$why; pauses '$SLEEPS', not '$4'"
  if [ -z "$why" ]; then ok "$1"; else no "$1: ${why#; }"; printf '%s\n' "$ERR" | sed 's/^/      /'; fi
}

echo "=== scripts/ci-wait.sh against a fake gh ==="

wait_with success "$budget_ok" "$(view in_progress '')" "$budget_ok" "$(view completed success)" \
  "$budget_ok" "$(jobs_of "$(job 'Root checks' success),$(job 'Campaign' skipped)")" -- 77
expect "a run in progress that succeeds: exit 0 after one 300 s pause" 0 \
  "ci-wait: run 77 sha $SHA conclusion success failed -" "300"

wait_with failure "$budget_ok" "$(view completed failure)" \
  "$budget_ok" "$(jobs_of "$(job 'Root checks' success),$(job 'Tests (x86-64)' failure),$(job 'Proof axioms' cancelled)")" -- 77
expect "a failed run: exit 1, with the failed job names" 1 \
  "ci-wait: run 77 sha $SHA conclusion failure failed Tests (x86-64), Proof axioms (cancelled)" ""

wait_with cancelled "$budget_ok" "$(view completed cancelled)" "$budget_ok" "$(jobs_of "$(job 'Root checks' cancelled)")" -- 77
expect "a cancelled run is no verdict: exit 3" 3 \
  "ci-wait: run 77 sha $SHA conclusion cancelled failed Root checks (cancelled)" ""

wait_with ratelimit "$(budget_spent)" "$budget_ok" "$(view completed success)" "$budget_ok" "$(jobs_of "$(job A success)")" -- 77
pause="${SLEEPS%% *}"
if [ "$RC" = 0 ] && [ -z "$UNEXPECTED" ] && [ "$LEFT" = 0 ] && [ "$pause" -ge $((RESET_IN - 5)) ] && [ "$pause" -le $((RESET_IN + 10)) ]; then
  ok "a spent budget: the waiter sleeps until the reset (${pause}s) and makes no request meanwhile"
else no "a spent budget: exit $RC, pauses '$SLEEPS', unexpected '$UNEXPECTED', $LEFT left"; fi

# An outage: empty answers, gh failures and an unreadable rate limit back off 300, 600, 900, 900 s
# (doubling, capped at 15 minutes) and the wait goes on to the verdict.
wait_with outage "$budget_ok" 'run view 77|0|' "$budget_ok" 'run view 77|1|' 'api rate_limit|1|' \
  "$budget_ok" 'run view 77|1|' "$budget_ok" "$(view completed success)" "$budget_ok" "$(jobs_of "$(job A success)")" -- 77
expect "an outage is never pending and never ends the wait: it backs off, doubling up to 900 s" 0 \
  "ci-wait: run 77 sha $SHA conclusion success failed -" "300 600 900 900"
case "$ERR" in *"gh run view gave no readable answer (2 in a row): gh: fake failure 1; next try in 600s"*) ok "each unreadable answer is reported with gh's own error and the next pause" ;;
  *) no "gh's error is not in the progress notes: $ERR" ;; esac

# An outage that lasts past --timeout ends without a verdict, and only then.
wait_with outage_timeout "$budget_ok" 'run view 77|1|' "$budget_ok" 'run view 77|0|' "$budget_ok" 'run view 77|1|' -- --timeout 900 77
expect "an outage past --timeout: exit 3, api-unreadable" 3 \
  "ci-wait: run 77 sha - conclusion api-unreadable failed -" "300 600"

wait_with recover "$budget_ok" 'run view 77|0|' "$budget_ok" "$(view completed success)" "$budget_ok" "$(jobs_of "$(job A success)")" -- 77
expect "one empty answer, then a readable one: the waiter goes on" 0 \
  "ci-wait: run 77 sha $SHA conclusion success failed -" "300"

wait_with appears "$budget_ok" "$(list "--commit $SHA" '[]')" "$budget_ok" "$(list "--commit $SHA" "[{\"databaseId\":77,\"headSha\":\"$SHA\"}]")" \
  "$budget_ok" "$(view completed success)" "$budget_ok" "$(jobs_of "$(job A success)")" -- "$SHA"
expect "a SHA with no run yet: the waiter looks again and follows the run once it appears" 0 \
  "ci-wait: run 77 sha $SHA conclusion success failed -" "300"

wait_with norun "$budget_ok" "$(list "--commit $SHA" '[]')" "$budget_ok" "$(list "--commit $SHA" '[]')" \
  "$budget_ok" "$(list "--commit $SHA" '[]')" -- --appear-timeout 600 "$SHA"
expect "a SHA whose run never appears: exit 3 at --appear-timeout" 3 \
  "ci-wait: run - sha $SHA conclusion no-run failed -" "300 300"

wait_with wrongsha "$budget_ok" "$(list "--commit $SHA" "[{\"databaseId\":77,\"headSha\":\"$OTHER\"}]")" -- "$SHA"
expect "a run at another SHA says nothing about this one: exit 3" 3 \
  "ci-wait: run 77 sha $OTHER conclusion wrong-sha failed -" ""

wait_with timeout "$budget_ok" "$(view queued '')" "$budget_ok" "$(view in_progress '')" "$budget_ok" "$(view in_progress '')" -- --timeout 600 77
expect "a run still in progress at --timeout: exit 3, not a result" 3 \
  "ci-wait: run 77 sha $SHA conclusion timeout failed -" "300 300"

wait_with branch "$budget_ok" "$(list '--branch wip/x --event pull_request' "[{\"databaseId\":77,\"headSha\":\"$SHA\"}]")" \
  "$budget_ok" "$(view completed success)" "$budget_ok" "$(jobs_of "$(job A success)")" -- --event pull_request wip/x
expect "a branch selects its newest run" 0 "ci-wait: run 77 sha $SHA conclusion success failed -" ""

wait_with fast "$budget_ok" -- --interval 60 77
if [ "$RC" = 2 ] && [ -z "$OUT_LINE" ] && [ "$LEFT" = 1 ]; then ok "an --interval under 300 s is refused before any request"
else no "an --interval under 300 s: exit $RC, line '$OUT_LINE', $LEFT left"; fi

# A second waiter on run 77 while a first holds its lock: no request until the lock is released.
lock="$TMP/run/ci-wait-lambdaclass_concrete-77.lock"
flock "$lock" "$REAL_SLEEP" 2 &
holder=$!
for _ in $(seq 50); do [ -e "$lock" ] && ! flock -n "$lock" true && break; "$REAL_SLEEP" 0.1; done
wait_with second "$budget_ok" "$(view completed success)" "$budget_ok" "$(jobs_of "$(job A success)")" -- 77
wait "$holder"
case "$ERR" in
  *"another ci-wait already follows run 77"*) expect "a second waiter on the same run waits for the first's lock, then reads the result" 0 \
    "ci-wait: run 77 sha $SHA conclusion success failed -" "" ;;
  *) no "a second waiter did not wait for the lock: $ERR" ;;
esac

echo
echo "ci_wait: $PASS passed, $FAIL failed"
[ "$FAIL" = 0 ]
