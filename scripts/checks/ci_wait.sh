#!/usr/bin/env bash
# THE CI WAITER NEVER READS SILENCE AS "PENDING", NEVER POLLS FASTER THAN EVERY 5 MINUTES AND NEVER
# WAITS PAST ITS DEADLINE (ISS-0141).
#
# scripts/ci-wait.sh waits for one GitHub Actions run (by run id, SHA or branch) and prints one result
# line. This gate runs it offline against a scripted fake `gh`, a fake `sleep` and a fake clock: the
# fake gh answers each request from a plan and records any request the plan did not expect, so every
# control also checks which requests were made, in which order, and that none was made while the
# budget was spent or another waiter held the lock. The fake sleep advances the fake clock and
# records each pause, so the controls check the polling floor and the deadline without waiting.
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

mkdir -p "$TMP/bin"
# The fake gh: each plan line is "<exact arguments>|<exit status>|<stdout>". Any other request, a
# request after the plan ran out, or a request while $FAKE_DIR/held exists is recorded in unexpected.
cat > "$TMP/bin/gh" <<'EOF'
#!/usr/bin/env bash
[ ! -e "$FAKE_DIR/held" ] || echo "gh $* (while another waiter held the lock)" >> "$FAKE_DIR/unexpected"
n="$(cat "$FAKE_DIR/next" 2>/dev/null || echo 1)"
line="$(sed -n "${n}p" "$FAKE_DIR/plan")"
echo $((n + 1)) > "$FAKE_DIR/next"
want="${line%%|*}"; rest="${line#*|}"; status="${rest%%|*}"; body="${rest#*|}"
if [ -z "$line" ] || [ "$*" != "$want" ]; then
  echo "gh $*" >> "$FAKE_DIR/unexpected"; exit 99
fi
[ -z "$body" ] || printf '%s\n' "$body"
[ "$status" = 0 ] || echo "gh: fake failure $status" >&2
exit "$status"
EOF
cat > "$TMP/bin/sleep" <<'EOF'
#!/usr/bin/env bash
echo "$1" >> "$FAKE_DIR/sleeps"
echo $(( $(cat "$FAKE_DIR/clock") + $1 )) > "$FAKE_DIR/clock"
EOF
REAL_DATE="$(command -v date)"
cat > "$TMP/bin/date" <<EOF
#!/usr/bin/env bash
if [ "\$*" = +%s ]; then cat "\$FAKE_DIR/clock"; else exec "$REAL_DATE" "\$@"; fi
EOF
chmod +x "$TMP/bin/gh" "$TMP/bin/sleep" "$TMP/bin/date"

SHA=1111111111111111111111111111111111111111  # all digits: still a SHA, not a run id
OTHER=2222222222222222222222222222222222222222
T0=1000000   # the fake clock at start
R=repos/lambdaclass/concrete/actions
budget_ok='api rate_limit|0|{"resources":{"core":{"remaining":4000,"reset":1}}}'
budget() { printf 'api rate_limit|0|{"resources":{"core":{"remaining":%s,"reset":%s}}}' "$1" "$2"; }
# run STATUS CONCLUSION [ATTEMPT] [SHA]: one read of run 77
run() {
  local c=null; [ -z "$2" ] || c="\"$2\""
  printf 'api %s/runs/77|0|{"id":77,"run_attempt":%s,"status":"%s","conclusion":%s,"head_sha":"%s"}' \
    "$R" "${3:-1}" "$1" "$c" "${4:-$SHA}"
}
# jobs ATTEMPT PAGE TOTAL JOB...: one page of an attempt's jobs
jobs_page() {
  local a="$1"
  local p="$2"
  local t="$3"
  shift 3
  local IFS=,
  printf 'api %s/runs/77/attempts/%s/jobs?per_page=100&page=%s|0|{"total_count":%s,"jobs":[%s]}' "$R" "$a" "$p" "$t" "$*"
}
job() { printf '{"name":"%s","conclusion":"%s"}' "$1" "$2"; }
ok_jobs() { jobs_page 1 1 1 "$(job A success)"; }
list() { printf 'api %s/runs?per_page=20&%s|0|%s' "$R" "$1" "$2"; }
listed() { printf '{"workflow_runs":[{"id":99,"name":"Oracle","head_sha":"%s"},{"id":77,"name":"CI","head_sha":"%s"}]}' "$SHA" "${1:-$SHA}"; }

# wait_with NAME PLAN-LINES... -- ARGS...: runs the waiter; sets OUT_LINE, ERR, RC, SLEEPS, UNEXPECTED, LEFT.
wait_with() {
  local d="$TMP/case-$1"; shift
  mkdir -p "$d/run"
  : > "$d/plan"
  echo "$T0" > "$d/clock"
  while [ "$1" != -- ]; do printf '%s\n' "$1" >> "$d/plan"; shift; done
  shift
  RC=0
  OUT_LINE="$(FAKE_DIR="$d" PATH="$TMP/bin:$PATH" XDG_RUNTIME_DIR="${LOCK_RUNTIME:-$d/run}" \
    timeout 60 bash "$WAITER" "$@" 2> "$d/err")" || RC=$?
  ERR="$(cat "$d/err")"
  SLEEPS=""
  [ ! -f "$d/sleeps" ] || SLEEPS="$(tr '\n' ' ' < "$d/sleeps" | sed 's/ $//')"
  UNEXPECTED="$(cat "$d/unexpected" 2>/dev/null)"
  LEFT=$(( $(wc -l < "$d/plan") + 1 - $(cat "$d/next" 2>/dev/null || echo 1) ))
}
# expect LABEL RC LINE PAUSES: the exit status, the exact result line, every planned request made and
# no other, and the exact pauses.
expect() {
  local why=""
  [ "$RC" = "$2" ] || why="exit $RC, not $2"
  [ "$OUT_LINE" = "$3" ] || why="$why; line '$OUT_LINE'"
  [ -z "$UNEXPECTED" ] || why="$why; unexpected: $UNEXPECTED"
  [ "$LEFT" = 0 ] || why="$why; $LEFT planned requests not made"
  [ "$SLEEPS" = "$4" ] || why="$why; pauses '$SLEEPS', not '$4'"
  if [ -z "$why" ]; then ok "$1"; else no "$1: ${why#; }"; printf '%s\n' "$ERR" | sed 's/^/      /'; fi
}
line() { printf 'ci-wait: run %s sha %s conclusion %s failed %s' "$@"; }

echo "=== scripts/ci-wait.sh against a fake gh ==="

wait_with success "$budget_ok" "$(run in_progress '')" "$budget_ok" "$(run completed success)" \
  "$budget_ok" "$(jobs_page 1 1 2 "$(job 'Root checks' success)" "$(job Campaign skipped)")" "$budget_ok" "$(run completed success)" -- 77
expect "a run in progress that succeeds: exit 0 after one 300 s pause" 0 "$(line 77 $SHA success -)" "300"

wait_with failure "$budget_ok" "$(run completed failure)" \
  "$budget_ok" "$(jobs_page 1 1 3 "$(job 'Root checks' success)" "$(job 'Tests (x86-64)' failure)" "$(job 'Proof axioms' cancelled)")" \
  "$budget_ok" "$(run completed failure)" -- 77
expect "a failed run: exit 1, with the failed job names" 1 "$(line 77 $SHA failure 'Tests (x86-64), Proof axioms (cancelled)')" ""

wait_with cancelled "$budget_ok" "$(run completed cancelled)" "$budget_ok" "$(jobs_page 1 1 1 "$(job 'Root checks' cancelled)")" \
  "$budget_ok" "$(run completed cancelled)" -- 77
expect "a cancelled run is no verdict: exit 3" 3 "$(line 77 $SHA cancelled 'Root checks (cancelled)')" ""

wait_with pages "$budget_ok" "$(run completed failure)" \
  "$budget_ok" "$(jobs_page 1 1 3 "$(job A success)" "$(job B failure)")" "$budget_ok" "$(jobs_page 1 2 3 "$(job C failure)")" \
  "$budget_ok" "$(run completed failure)" -- 77
expect "every page of the job list is its own request, each after a budget check" 1 "$(line 77 $SHA failure 'B, C')" ""

wait_with rerun "$budget_ok" "$(run completed success)" "$budget_ok" "$(ok_jobs)" "$budget_ok" "$(run in_progress '' 2)" \
  "$budget_ok" "$(run completed failure 2)" "$budget_ok" "$(jobs_page 2 1 1 "$(job A failure)")" "$budget_ok" "$(run completed failure 2)" -- 77
expect "a rerun that starts after an attempt completes: the waiter follows the rerun" 1 "$(line 77 $SHA failure A)" "300"

wait_with ratelimit "$(budget 0 $((T0 + 1000)))" "$budget_ok" "$(run completed success)" "$budget_ok" "$(ok_jobs)" "$budget_ok" "$(run completed success)" -- 77
expect "a spent budget: the waiter sleeps until the reset, with no request meanwhile" 0 "$(line 77 $SHA success -)" "1005"

wait_with reset_late "$(budget 0 $((T0 + 1000)))" -- --timeout 600 77
expect "a spent budget that resets after the deadline: timeout at once, no sleep" 3 "$(line 77 - timeout -)" ""

wait_with reset_past "$(budget 3 $((T0 - 10)))" "$budget_ok" "$(run completed success)" "$budget_ok" "$(ok_jobs)" "$budget_ok" "$(run completed success)" -- 77
expect "a spent budget whose reset is already past backs off (300 s), never spins every 5 s" 0 "$(line 77 $SHA success -)" "300"

wait_with outage "$budget_ok" "api $R/runs/77|0|" "$budget_ok" "api $R/runs/77|1|" 'api rate_limit|1|' \
  "$budget_ok" "api $R/runs/77|1|" "$budget_ok" "$(run completed success)" "$budget_ok" "$(ok_jobs)" "$budget_ok" "$(run completed success)" -- 77
expect "an outage is never pending and never ends the wait: it backs off, doubling up to 900 s" 0 "$(line 77 $SHA success -)" "300 600 900 900"
case "$ERR" in *"the run gave no readable answer (2 in a row): gh: fake failure 1; next try in 600s"*"rate limit: gh: fake failure 1"*) ok "each unreadable answer is reported with gh's own error, the rate limit's included" ;;
  *) no "gh's errors are not in the progress notes: $ERR" ;; esac

wait_with shapes "$budget_ok" "api $R/runs/77|0|{}" "$budget_ok" "api $R/runs/77|0|{\"message\":\"Server Error\"}" \
  "$budget_ok" "$(run weird '')" "$budget_ok" "api $R/runs/77|0|{\"run_attempt\":1,\"status\":\"completed\",\"conclusion\":\"success\"}" \
  "$budget_ok" "$(run completed success)" "$budget_ok" "$(ok_jobs)" "$budget_ok" "$(run completed success)" -- 77
expect "answers of the wrong shape (no status, an unknown status, no head SHA) are unreadable, never pending" 0 \
  "$(line 77 $SHA success -)" "300 600 900 900"

wait_with jobs_unreadable "$budget_ok" "$(run completed success)" "$budget_ok" "api $R/runs/77/attempts/1/jobs?per_page=100&page=1|1|" \
  "$budget_ok" "$(run completed success)" "$budget_ok" "api $R/runs/77/attempts/1/jobs?per_page=100&page=1|0|{}" -- --timeout 600 77
expect "a successful run whose job list stays unreadable: failed unreadable, exit 3" 3 "$(line 77 $SHA success unreadable)" "300 300"

wait_with outage_timeout "$budget_ok" "api $R/runs/77|1|" "$budget_ok" "api $R/runs/77|1|" -- --timeout 900 77
expect "an outage past --timeout: exit 3 at the deadline" 3 "$(line 77 - timeout -)" "300 600"

wait_with deadline "$budget_ok" "$(run in_progress '')" "$budget_ok" "$(run in_progress '')" -- --timeout 450 77
expect "no pause runs past the deadline (300, then 150) and no request starts after it" 3 "$(line 77 $SHA timeout -)" "300 150"

wait_with appears "$budget_ok" "$(list "head_sha=$SHA" '{"workflow_runs":[]}')" "$budget_ok" "$(list "head_sha=$SHA" "$(listed)")" \
  "$budget_ok" "$(run completed success)" "$budget_ok" "$(ok_jobs)" "$budget_ok" "$(run completed success)" -- "$SHA"
expect "a SHA with no run yet: the waiter looks again and follows the workflow's run once it appears" 0 "$(line 77 $SHA success -)" "300"

wait_with norun "$budget_ok" "$(list "head_sha=$SHA" '{"workflow_runs":[]}')" "$budget_ok" "$(list "head_sha=$SHA" '{"workflow_runs":[]}')" \
  "$budget_ok" "$(list "head_sha=$SHA" '{"workflow_runs":[]}')" -- --appear-timeout 600 "$SHA"
expect "a SHA whose run never appears: exit 3 at --appear-timeout" 3 "$(line - $SHA no-run -)" "300 300"

wait_with wrongsha "$budget_ok" "$(list "head_sha=$SHA" "$(listed $OTHER)")" -- "$SHA"
expect "a run at another SHA says nothing about this one: exit 3" 3 "$(line 77 $OTHER wrong-sha -)" ""

wait_with branch "$budget_ok" "$(list 'branch=wip%2Fx&event=pull_request' "$(listed)")" \
  "$budget_ok" "$(run completed success)" "$budget_ok" "$(ok_jobs)" "$budget_ok" "$(run completed success)" -- --event pull_request wip/x
expect "a branch selects its newest run of the workflow" 0 "$(line 77 $SHA success -)" ""

for bad in 60 0300; do
  wait_with "fast$bad" "$budget_ok" -- --interval "$bad" 77
  if [ "$RC" = 2 ] && [ -z "$OUT_LINE" ] && [ "$LEFT" = 1 ]; then ok "--interval $bad is refused before any request"
  else no "--interval $bad: exit $RC, line '$OUT_LINE', $LEFT left"; fi
done

# Another waiter holds the lock of run 77: no request until it releases it. The fake gh records any
# request made while the marker "held" exists; the holder removes it just before it releases.
LOCK_RUNTIME="$TMP/locks"
held="$TMP/case-second/held"
mkdir -p "$TMP/case-second" "$LOCK_RUNTIME/ci-wait-$(id -u)"
lock="$LOCK_RUNTIME/ci-wait-$(id -u)/lambdaclass_concrete-77"
touch "$held"
( mkdir "$lock" && echo "$BASHPID" > "$lock/pid" && "$REAL_SLEEP" 1 && rm -f "$held" && rm -rf "$lock" ) &
holder=$!
for _ in $(seq 50); do [ -f "$lock/pid" ] && break; "$REAL_SLEEP" 0.1; done
export LOCK_RUNTIME
wait_with second "$budget_ok" "$(run completed success)" "$budget_ok" "$(ok_jobs)" "$budget_ok" "$(run completed success)" -- 77
wait "$holder"
case "$ERR" in
  *"another ci-wait already follows run 77"*) expect "a second waiter on the same run makes no request until the first releases the lock" 0 \
    "$(line 77 $SHA success -)" "$SLEEPS" ;;
  *) no "a second waiter did not wait for the lock: $ERR" ;;
esac

# A lock whose owner is gone is taken over.
true & dead=$!; wait "$dead"
mkdir -p "$lock" && echo "$dead" > "$lock/pid"
wait_with stale "$budget_ok" "$(run completed success)" "$budget_ok" "$(ok_jobs)" "$budget_ok" "$(run completed success)" -- 77
case "$ERR" in
  *"taking over the lock of a waiter that is gone"*) expect "a stale lock (its owner gone) is taken over" 0 "$(line 77 $SHA success -)" "" ;;
  *) no "a stale lock was not taken over: $ERR" ;;
esac
[ ! -e "$lock" ] && ok "the waiter releases its lock when it exits" || no "the lock outlived its waiter"
unset LOCK_RUNTIME

echo
echo "ci_wait: $PASS passed, $FAIL failed"
[ "$FAIL" = 0 ]
