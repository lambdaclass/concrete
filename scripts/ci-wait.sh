#!/usr/bin/env bash
# Wait for one GitHub Actions run and print its result, without spending the shared API budget.
#
#   scripts/ci-wait.sh [options] <run-id | commit SHA | branch>
#
#   --repo OWNER/NAME     repository (lambdaclass/concrete)
#   --workflow NAME       workflow whose runs a SHA or branch selects (CI)
#   --event EVENT         only runs of this event, for a SHA or branch (any)
#   --interval SECONDS    seconds between polls; 300 or more (300)
#   --timeout SECONDS     give up on a run that has not completed (21600)
#   --appear-timeout S    give up when no run exists for the SHA or branch (1800)
#
# A SHA or branch selects the newest matching run once; the wait then follows that run id. A short
# SHA is expanded with git in the current directory.
#
# Why (2026-12-02): `gh run watch` polls every 3 s. A few watchers spent the 5000-request hourly
# budget, every later gh call failed, and a watcher that read the empty answers as "still pending"
# missed a finished run for five hours. So this waiter:
#   * polls at most every 5 minutes, with one request per poll; it reads the jobs once, at the end;
#   * reads `gh api rate_limit` (free of charge) before each request and sleeps until the reset
#     when fewer than 20 requests remain;
#   * treats a failed or empty gh answer as an error, never as pending: it prints gh's error and
#     backs off (the interval, then doubled per failure in a row, at most 15 minutes) until a
#     readable answer or --timeout, so an outage delays the verdict without ending the wait;
#   * waits for a run that does not exist yet, up to --appear-timeout;
#   * lets one waiter per run poll on a machine: another waiter for the same run blocks on a lock,
#     without API calls, and reads the result once the first finishes.
# It replaces `train.sh watch`, retired with legacy/scripts/land/train.sh.
#
# Progress goes to stderr. Stdout gets exactly one line:
#   ci-wait: run <id> sha <sha> conclusion <conclusion> failed <job>, <job>   (or "failed -")
# Exit status: 0 success; 1 failure, timed_out or startup_failure; 2 usage error; 3 no verdict:
# cancelled, skipped, neutral, stale or action_required, and also no-run, timeout, wrong-sha and
# api-unreadable (still no readable answer at --timeout). A timeout is not a result.
set -uo pipefail

REPO=lambdaclass/concrete
WORKFLOW=CI
EVENT=""
INTERVAL=300
TIMEOUT=21600
APPEAR_TIMEOUT=1800
MIN_INTERVAL=300  # the polling floor: never more often than every 5 minutes
RESERVE=20        # requests left at which the waiter sleeps until the budget resets
BACKOFF_CAP=900   # the longest pause after unreadable answers in a row (15 minutes)

note() { printf 'ci-wait: %s\n' "$*" >&2; }
usage() { note "$*"; note "usage: scripts/ci-wait.sh [options] <run-id | commit SHA | branch>"; exit 2; }
finish() { # run-id sha conclusion failed-jobs status
  printf 'ci-wait: run %s sha %s conclusion %s failed %s\n' "$1" "$2" "$3" "$4"
  exit "$5"
}
is_count() { case "$1" in ''|*[!0-9]*) return 1 ;; esac; }

while [ $# -gt 0 ]; do
  case "$1" in
    --repo|--workflow|--event|--interval|--timeout|--appear-timeout)
      [ $# -ge 2 ] || usage "$1 needs a value"
      case "$1" in
        --repo) REPO="$2" ;;
        --workflow) WORKFLOW="$2" ;;
        --event) EVENT="$2" ;;
        --interval) INTERVAL="$2" ;;
        --timeout) TIMEOUT="$2" ;;
        --appear-timeout) APPEAR_TIMEOUT="$2" ;;
      esac
      shift 2 ;;
    -*) usage "unknown option $1" ;;
    *) [ -z "${TARGET:-}" ] || usage "one run id, SHA or branch"; TARGET="$1"; shift ;;
  esac
done
[ -n "${TARGET:-}" ] || usage "missing run id, SHA or branch"
for n in "$INTERVAL" "$TIMEOUT" "$APPEAR_TIMEOUT"; do is_count "$n" || usage "not a number of seconds: $n"; done
[ "$INTERVAL" -ge "$MIN_INTERVAL" ] || usage "--interval $INTERVAL polls more often than every ${MIN_INTERVAL}s"
command -v gh > /dev/null || usage "gh is not on PATH"

# A full SHA first (40 digits is never a run id), then a run id, then a short SHA, then a branch.
RUN_ID="" SHA="" BRANCH=""
if [[ "$TARGET" =~ ^[0-9a-f]{40}$ ]]; then
  SHA="$TARGET"
elif [[ "$TARGET" =~ ^[0-9]+$ ]]; then
  RUN_ID="$TARGET"
elif [[ "$TARGET" =~ ^[0-9a-f]{7,39}$ ]] && SHA="$(git rev-parse --verify --quiet "$TARGET^{commit}" 2> /dev/null)"; then
  note "$TARGET is commit $SHA"
else
  SHA="" BRANCH="$TARGET"
fi

WAITED=0  # seconds slept so far; the timeouts count these, so a test's stub sleep needs no clock
pause() { # seconds
  sleep "$1"
  WAITED=$((WAITED + $1))
}

# Sleeps until the core budget resets while fewer than RESERVE requests remain. Status 1: the budget
# is unreadable (an API failure, never "pending"). Status 2: the wait passed --timeout.
budget() {
  local out remaining reset
  while :; do
    out="$(gh api rate_limit 2> /dev/null)" || return 1
    read -r remaining reset < <(printf '%s' "$out" | python3 -I -c '
import json, sys
c = json.load(sys.stdin)["resources"]["core"]
print(int(c["remaining"]), int(c["reset"]))' 2> /dev/null) || return 1
    is_count "$remaining" && is_count "$reset" || return 1
    [ "$remaining" -ge "$RESERVE" ] && return 0
    [ "$WAITED" -lt "$TIMEOUT" ] || return 2
    local now
    now="$(date +%s)"
    local wait=$((reset - now + 5))
    [ "$wait" -ge 5 ] || wait=5
    note "rate limited: $remaining requests left; sleeping ${wait}s until the budget resets"
    pause "$wait"
  done
}

# Runs one gh request after budget() allows it; its output is in OUT and the last line gh wrote to
# stderr is in ERR. Status 1 when gh fails or answers nothing. A budget wait past --timeout ends the
# run here.
OUT=""
ERR=""
ERR_FILE="$(mktemp)" || usage "mktemp failed"
trap 'rm -f "$ERR_FILE"' EXIT
api() {
  local rc=0
  budget || rc=$?
  [ "$rc" = 2 ] && finish "${RUN_ID:--}" "${SHA:--}" timeout - 3
  [ "$rc" = 0 ] || { ERR="rate limit unreadable"; return 1; }
  OUT="$(gh "$@" 2> "$ERR_FILE")" && [ -n "$OUT" ] && return 0
  ERR="$(tail -n 1 "$ERR_FILE")"
  return 1
}

# DELAY is the next pause. A readable answer resets it to the interval. Each unreadable answer (no
# answer, or not the expected JSON) is printed with gh's error; the first in a row waits the
# interval, each further one doubles the wait, up to BACKOFF_CAP (or the interval, if larger).
# unreadable() fails once --timeout has passed: the caller then ends without a verdict.
FAILS=0
DELAY="$INTERVAL"
readable() { FAILS=0; DELAY="$INTERVAL"; }
unreadable() { # what
  local cap="$BACKOFF_CAP"
  [ "$INTERVAL" -le "$cap" ] || cap="$INTERVAL"
  FAILS=$((FAILS + 1))
  if [ "$FAILS" -gt 1 ]; then
    DELAY=$((DELAY * 2))
    [ "$DELAY" -le "$cap" ] || DELAY="$cap"
  fi
  note "$1 gave no readable answer (${FAILS} in a row)${ERR:+: $ERR}; next try in ${DELAY}s"
  ERR=""
  [ "$WAITED" -lt "$TIMEOUT" ]
}

# Prints the requested fields of a JSON object (or of a list's first element; nothing for an empty
# list), tab-separated, "-" for a missing field. Fails on input that is not JSON.
fields() {
  python3 -I -c '
import json, sys
d = json.load(sys.stdin)
if isinstance(d, list):
    if not d:
        sys.exit(0)
    d = d[0]
print("\t".join(str(d.get(k) or "-") for k in sys.argv[1:]))' "$@"
}

# --- select the run ------------------------------------------------------------------------------
if [ -z "$RUN_ID" ]; then
  filter=(--workflow "$WORKFLOW")
  [ -n "$SHA" ] && filter+=(--commit "$SHA")
  [ -n "$BRANCH" ] && filter+=(--branch "$BRANCH")
  [ -n "$EVENT" ] && filter+=(--event "$EVENT")
  while :; do
    if api run list -R "$REPO" "${filter[@]}" --limit 1 --json databaseId,headSha \
       && row="$(printf '%s' "$OUT" | fields databaseId headSha)" \
       && { [ -z "$row" ] || { IFS=$'\t' read -r RUN_ID run_sha <<< "$row" && is_count "$RUN_ID"; }; }; then
      readable
      if [ -n "$row" ]; then
        [ -z "$SHA" ] || [ "$run_sha" = "$SHA" ] || finish "$RUN_ID" "$run_sha" wrong-sha - 3
        note "following run $RUN_ID ($run_sha): https://github.com/$REPO/actions/runs/$RUN_ID"
        break
      fi
      [ "$WAITED" -lt "$APPEAR_TIMEOUT" ] || finish - "${SHA:--}" no-run - 3
      note "no $WORKFLOW run for $TARGET yet; next look in ${INTERVAL}s"
    else
      RUN_ID=""
      unreadable "gh run list" || finish - "${SHA:--}" api-unreadable - 3
    fi
    pause "$DELAY"
  done
fi

# --- one waiter per run on this machine ----------------------------------------------------------
if command -v flock > /dev/null; then
  lock="${XDG_RUNTIME_DIR:-${TMPDIR:-/tmp}}/ci-wait-${REPO//\//_}-$RUN_ID.lock"
  exec 9> "$lock" || usage "cannot open $lock"
  if ! flock -n 9; then
    note "another ci-wait already follows run $RUN_ID; waiting for it, without API calls"
    flock -w "$TIMEOUT" 9 || finish "$RUN_ID" "${SHA:--}" timeout - 3
  fi
else
  note "flock is not on PATH; another waiter may poll run $RUN_ID too"
fi

# --- wait for completion -------------------------------------------------------------------------
while :; do
  if api run view "$RUN_ID" -R "$REPO" --json status,conclusion,headSha \
     && row="$(printf '%s' "$OUT" | fields status conclusion headSha)" && [ -n "$row" ]; then
    readable
    IFS=$'\t' read -r status conclusion run_sha <<< "$row"
    [ -z "$SHA" ] || [ "$run_sha" = "$SHA" ] || finish "$RUN_ID" "$run_sha" wrong-sha - 3
    [ "$status" = completed ] && break
    [ "$WAITED" -lt "$TIMEOUT" ] || finish "$RUN_ID" "$run_sha" timeout - 3
    note "run $RUN_ID ($run_sha): $status; next look in ${INTERVAL}s"
  else
    unreadable "gh run view" || finish "$RUN_ID" "${SHA:--}" api-unreadable - 3
  fi
  pause "$DELAY"
done

# --- report --------------------------------------------------------------------------------------
# The conclusion is known; the job list only names what did not succeed. Jobs that neither succeeded
# nor were skipped are listed, with their conclusion unless it is plain failure. An unreadable job
# list is retried like any other answer until --timeout, then reported as unreadable; the exit
# status still follows the conclusion.
failed=unreadable
readable
while :; do
  if api run view "$RUN_ID" -R "$REPO" --json jobs \
     && names="$(printf '%s' "$OUT" | python3 -I -c '
import json, sys
bad = []
for j in json.load(sys.stdin)["jobs"]:
    c = j.get("conclusion") or "pending"
    if c not in ("success", "skipped"):
        bad.append(j["name"] if c == "failure" else "%s (%s)" % (j["name"], c))
print(", ".join(bad) or "-")')"; then
    failed="$names"
    break
  fi
  unreadable "gh run view --json jobs" || break
  pause "$DELAY"
done

case "$conclusion" in
  success) rc=0 ;;
  failure|timed_out|startup_failure) rc=1 ;;
  *) rc=3 ;;
esac
finish "$RUN_ID" "$run_sha" "$conclusion" "$failed" "$rc"
