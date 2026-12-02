#!/usr/bin/env bash
# Wait for one GitHub Actions run and print its result, without spending the shared API budget.
#
#   scripts/ci-wait.sh [options] <run-id | commit SHA | branch>
#
#   --repo OWNER/NAME     repository (lambdaclass/concrete)
#   --workflow NAME       workflow whose runs a SHA or branch selects (CI)
#   --event EVENT         only runs of this event, for a SHA or branch (any)
#   --interval SECONDS    seconds between polls; 300 or more (300)
#   --timeout SECONDS     the whole wait, from start to verdict (21600)
#   --appear-timeout S    give up when no run exists for the SHA or branch (1800, at most --timeout)
#
# A SHA or branch selects the newest matching run once; the wait then follows that run id. A short
# SHA is expanded with git in the current directory.
#
# Why (2026-12-02, ISS-0141): `gh run watch` polls every 3 s. A few watchers spent the 5000-request
# hourly budget, every later gh call failed, and a watcher that read the empty answers as "still
# pending" missed a finished run for five hours. So this waiter:
#   * makes only explicit REST requests (`gh api`, no --paginate), one per poll, and asks
#     `gh api rate_limit` (free of charge) before each; with fewer than 20 requests left it sleeps
#     until the reset;
#   * reads the jobs of the exact attempt whose conclusion it read, one request per page of 100,
#     and checks afterwards that no rerun started; if one did, it waits for the rerun;
#   * accepts an answer only in its expected shape (a known status, a 40-hex head SHA, a known
#     conclusion). Anything else is unreadable, never pending and never success: it prints gh's
#     error and backs off (the interval, then doubled per failure in a row, at most 15 minutes);
#   * keeps one deadline, from the start: no request starts and no sleep runs past it, and a
#     rate-limit reset beyond it ends the wait at once;
#   * lets one waiter per run poll on a machine: another waiter for the same run waits on a lock
#     directory without API calls; a lock whose owner died is taken over.
# It replaces `train.sh watch`, retired with legacy/scripts/land/train.sh.
#
# Progress goes to stderr. Stdout gets exactly one line:
#   ci-wait: run <id> sha <sha> conclusion <conclusion> failed <job>, <job>   (or "failed -")
# Exit status: 0 success; 1 failure, timed_out or startup_failure; 2 usage error; 3 no verdict:
# cancelled, skipped, neutral, stale or action_required, and also no-run, timeout, wrong-sha,
# api-unreadable, and any conclusion whose job list could not be read ("failed unreadable").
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
LOCK_POLL=10      # seconds between looks at another waiter's lock (local, no API)
GH_CALL_LIMIT=120 # seconds one gh request may take

note() { printf 'ci-wait: %s\n' "$*" >&2; }
usage() { note "$*"; note "usage: scripts/ci-wait.sh [options] <run-id | commit SHA | branch>"; exit 2; }
finish() { # run-id sha conclusion failed-jobs status
  printf 'ci-wait: run %s sha %s conclusion %s failed %s\n' "$1" "$2" "$3" "$4"
  exit "$5"
}
is_count() { [[ "$1" =~ ^(0|[1-9][0-9]*)$ ]]; }  # no leading zero: bash would read it as octal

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
[[ "$REPO" =~ ^[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+$ ]] || usage "not OWNER/NAME: $REPO"
for tool in gh python3 timeout; do command -v "$tool" > /dev/null || usage "$tool is not on PATH"; done

# A full SHA first (40 digits is never a run id), then a run id, then a short SHA, then a branch.
RUN_ID="" SHA="" BRANCH=""
if [[ "$TARGET" =~ ^[0-9a-f]{40}$ ]]; then
  SHA="$TARGET"
elif is_count "$TARGET"; then
  RUN_ID="$TARGET"
elif [[ "$TARGET" =~ ^[0-9a-f]{7,39}$ ]] && SHA="$(git rev-parse --verify --quiet "$TARGET^{commit}" 2> /dev/null)"; then
  note "$TARGET is commit $SHA"
else
  [[ "$TARGET" =~ ^[0-9a-f]{7,39}$ ]] && note "$TARGET is not a commit here; treating it as a branch name"
  SHA="" BRANCH="$TARGET"
fi

# --- one deadline --------------------------------------------------------------------------------
START="$(date +%s)"
DEADLINE=$((START + TIMEOUT))
APPEAR_DEADLINE=$((START + APPEAR_TIMEOUT))
[ "$APPEAR_DEADLINE" -le "$DEADLINE" ] || APPEAR_DEADLINE="$DEADLINE"
left() { echo $((DEADLINE - $(date +%s))); }
# Sleeps up to SECONDS, never past the deadline. Fails, without sleeping, once the deadline passed.
pause() { # seconds
  local rest
  rest="$(left)"
  [ "$rest" -gt 0 ] || return 1
  [ "$1" -le "$rest" ] || set -- "$rest"
  sleep "$1"
}

ERR_FILE="$(mktemp)" || usage "mktemp failed"
LOCK=""
cleanup() { rm -f "$ERR_FILE"; [ -z "$LOCK" ] || rm -rf "$LOCK"; }
trap cleanup EXIT

# Parses one answer, checking its shape, and prints tab-separated fields. Fails on anything else.
#   budget            -> remaining  reset
#   runs SHA          -> id  head_sha   (nothing when no run matches; SHA may be "")
#   run               -> attempt  status  conclusion  head_sha
#   jobs              -> count-in-page  total, then "conclusion<TAB>name" per job that did not succeed
parse() {
  python3 -I -c '
import json, re, sys
kind, arg = sys.argv[1], sys.argv[2]
d = json.load(sys.stdin)
sha = re.compile(r"[0-9a-f]{40}")
STATUS = {"requested", "queued", "pending", "waiting", "in_progress", "completed"}
CONCLUSION = {"success", "failure", "neutral", "cancelled", "skipped", "timed_out",
              "action_required", "stale", "startup_failure"}
def need(ok):
    if not ok:
        sys.exit(1)
def count(x):
    return type(x) is int and x >= 0
need(isinstance(d, dict))
if kind == "budget":
    c = d.get("resources", {}).get("core", {})
    need(count(c.get("remaining")) and count(c.get("reset")))
    print(c["remaining"], c["reset"], sep="\t")
elif kind == "runs":
    runs = d.get("workflow_runs")
    need(isinstance(runs, list))
    for r in runs:
        need(isinstance(r, dict) and count(r.get("id")) and sha.fullmatch(str(r.get("head_sha"))))
    runs = [r for r in runs if r.get("name") == arg]
    if runs:
        print(runs[0]["id"], runs[0]["head_sha"], sep="\t")
elif kind == "run":
    s, c = d.get("status"), d.get("conclusion")
    need(count(d.get("run_attempt")) and d["run_attempt"] >= 1 and s in STATUS
         and sha.fullmatch(str(d.get("head_sha"))))
    need(c in CONCLUSION if s == "completed" else c in CONCLUSION or c is None)
    print(d["run_attempt"], s, c if s == "completed" else "-", d["head_sha"], sep="\t")
elif kind == "jobs":
    jobs = d.get("jobs")
    need(count(d.get("total_count")) and isinstance(jobs, list))
    print(len(jobs), d["total_count"], sep="\t")
    for j in jobs:
        need(isinstance(j, dict) and isinstance(j.get("name"), str) and j["name"]
             and j.get("conclusion") in CONCLUSION)
        if j["conclusion"] not in ("success", "skipped"):
            print(j["conclusion"], j["name"], sep="\t")
' "$1" "${2:-}"
}

# --- requests ------------------------------------------------------------------------------------
# DELAY is the next pause: the interval after a readable answer; after each unreadable answer in a
# row it doubles, up to BACKOFF_CAP (or the interval, if larger).
FAILS=0
DELAY="$INTERVAL"
ERR=""
readable() { FAILS=0; DELAY="$INTERVAL"; }
unreadable() { # what
  local cap="$BACKOFF_CAP"
  [ "$INTERVAL" -le "$cap" ] || cap="$INTERVAL"
  FAILS=$((FAILS + 1))
  [ "$FAILS" = 1 ] || DELAY=$((DELAY * 2))
  [ "$DELAY" -le "$cap" ] || DELAY="$cap"
  note "$1 gave no readable answer (${FAILS} in a row)${ERR:+: $ERR}; next try in ${DELAY}s"
  ERR=""
}

# Runs `gh api ENDPOINT` once; its output is in OUT and gh's last error line in ERR. Status 1 when gh
# fails, times out or answers nothing.
OUT=""
gh_api() { # endpoint
  OUT="$(timeout "$GH_CALL_LIMIT" gh api "$1" 2> "$ERR_FILE")" && [ -n "$OUT" ] && return 0
  ERR="$(tail -n 1 "$ERR_FILE")"
  [ -n "$ERR" ] || ERR="no output"
  return 1
}

# One REST request after the budget allows it; the parsed answer is in ROW.
# Status: 0 readable; 1 unreadable (the caller backs off); 2 the deadline passed or the budget
# resets after it (the caller ends the wait as timeout).
ROW=""
request() { # endpoint parse-kind [parse-arg]
  local remaining reset wait
  while :; do
    [ "$(left)" -gt 0 ] || return 2
    gh_api rate_limit && ROW="$(printf '%s' "$OUT" | parse budget)" || { ERR="rate limit: ${ERR:-unexpected answer}"; return 1; }
    IFS=$'\t' read -r remaining reset <<< "$ROW"
    [ "$remaining" -lt "$RESERVE" ] || break
    wait=$((reset - $(date +%s) + 5))
    if [ "$wait" -le 5 ]; then  # a reset already past: GitHub has not rolled over yet; back off
      ERR="rate limit spent ($remaining left) with its reset already past"
      return 1
    fi
    [ "$wait" -le "$(left)" ] || { note "rate limited: the budget resets in ${wait}s, after the deadline"; return 2; }
    note "rate limited: $remaining requests left; sleeping ${wait}s until the budget resets"
    pause "$wait" || return 2
  done
  [ "$(left)" -gt 0 ] || return 2
  gh_api "$1" && ROW="$(printf '%s' "$OUT" | parse "$2" "${3:-}")" && return 0
  [ -n "$ERR" ] || ERR="unexpected answer: $(printf '%s' "$OUT" | head -c 120)"
  return 1
}

# Pauses DELAY (or ends the wait as timeout at the deadline).
next() { # run-id sha
  pause "$DELAY" || finish "$1" "$2" timeout - 3
}

# --- select the run ------------------------------------------------------------------------------
if [ -z "$RUN_ID" ]; then
  query="per_page=20"
  [ -n "$SHA" ] && query="$query&head_sha=$SHA"
  [ -n "$BRANCH" ] && query="$query&branch=$(python3 -I -c 'import sys, urllib.parse; print(urllib.parse.quote(sys.argv[1], safe=""))' "$BRANCH")"
  [ -n "$EVENT" ] && query="$query&event=$EVENT"
  while :; do
    rc=0
    request "repos/$REPO/actions/runs?$query" runs "$WORKFLOW" || rc=$?
    [ "$rc" != 2 ] || finish - "${SHA:--}" timeout - 3
    if [ "$rc" = 0 ]; then
      readable
      if [ -n "$ROW" ]; then
        IFS=$'\t' read -r RUN_ID run_sha <<< "$ROW"
        [ -z "$SHA" ] || [ "$run_sha" = "$SHA" ] || finish "$RUN_ID" "$run_sha" wrong-sha - 3
        note "following run $RUN_ID ($run_sha): https://github.com/$REPO/actions/runs/$RUN_ID"
        break
      fi
      [ "$(date +%s)" -lt "$APPEAR_DEADLINE" ] || finish - "${SHA:--}" no-run - 3
      note "no $WORKFLOW run for $TARGET yet; next look in ${DELAY}s"
    else
      unreadable "the run list"
    fi
    next - "${SHA:--}"
  done
fi

# --- one waiter per run on this machine ----------------------------------------------------------
# A lock directory holding its owner's PID; mkdir is atomic everywhere. A lock whose owner is gone
# is stale and taken over. The waiter keeps the lock until it exits.
lock_dir="${XDG_RUNTIME_DIR:-/tmp}/ci-wait-$(id -u)"
mkdir -p "$lock_dir" && chmod 700 "$lock_dir" || usage "cannot create $lock_dir"
lock="$lock_dir/${REPO//\//_}-$RUN_ID"
announced=""
until mkdir "$lock" 2> /dev/null; do
  owner="$(cat "$lock/pid" 2> /dev/null)"
  if [ -n "$owner" ] && ! kill -0 "$owner" 2> /dev/null; then
    note "taking over the lock of a waiter that is gone (pid $owner)"
    rm -rf "$lock"
    continue
  fi
  [ -n "$announced" ] || note "another ci-wait already follows run $RUN_ID (pid ${owner:-starting}); waiting for it, without API calls"
  announced=1
  pause "$LOCK_POLL" || finish "$RUN_ID" "${SHA:--}" timeout - 3
done
LOCK="$lock"
echo $$ > "$lock/pid"

# --- wait for a completed attempt and read its jobs ----------------------------------------------
unread=""  # a conclusion read whose job list could not be read yet: at the deadline, no verdict
while :; do
  rc=0
  request "repos/$REPO/actions/runs/$RUN_ID" run || rc=$?
  if [ "$rc" = 2 ]; then
    [ -z "$unread" ] || finish "$RUN_ID" "$run_sha" "$unread" unreadable 3
    finish "$RUN_ID" "${run_sha:-${SHA:--}}" timeout - 3
  fi
  if [ "$rc" != 0 ]; then
    unreadable "the run"
    next "$RUN_ID" "${run_sha:-${SHA:--}}"
    continue
  fi
  readable
  IFS=$'\t' read -r attempt status conclusion run_sha <<< "$ROW"
  [ -z "$SHA" ] || [ "$run_sha" = "$SHA" ] || finish "$RUN_ID" "$run_sha" wrong-sha - 3
  unread=""
  if [ "$status" != completed ]; then
    note "run $RUN_ID attempt $attempt ($run_sha): $status; next look in ${DELAY}s"
    next "$RUN_ID" "$run_sha"
    continue
  fi

  # The jobs of exactly this attempt, one request per page. An unreadable page backs off and reads
  # the run again; at the deadline a readable conclusion without its job list is no verdict.
  failed="" seen=0 total=0 page=1 rc=0
  while :; do
    request "repos/$REPO/actions/runs/$RUN_ID/attempts/$attempt/jobs?per_page=100&page=$page" jobs || { rc=$?; break; }
    IFS=$'\t' read -r in_page total <<< "$(head -n 1 <<< "$ROW")"
    while IFS=$'\t' read -r jc jname; do
      [ -n "$jname" ] || continue
      [ "$jc" = failure ] || jname="$jname ($jc)"
      failed="${failed:+$failed, }$jname"
    done <<< "$(tail -n +2 <<< "$ROW")"
    seen=$((seen + in_page))
    [ "$in_page" -gt 0 ] && [ "$seen" -lt "$total" ] || break
    page=$((page + 1))
  done
  [ "$rc" = 0 ] && [ "$seen" -lt "$total" ] && { rc=1; ERR="$seen of $total jobs listed"; }
  # Then the run once more: if a rerun started after this attempt, the run's verdict is the rerun's.
  if [ "$rc" = 0 ]; then
    request "repos/$REPO/actions/runs/$RUN_ID" run || rc=$?
  fi
  if [ "$rc" != 0 ]; then
    unread="$conclusion"
    [ "$rc" = 2 ] || unreadable "the job list of attempt $attempt"
    pause "$DELAY"  # at the deadline, the next request ends the wait with "failed unreadable"
    continue
  fi
  IFS=$'\t' read -r now_attempt _ <<< "$ROW"
  if [ "$now_attempt" != "$attempt" ]; then
    note "run $RUN_ID: attempt $now_attempt started after attempt $attempt completed; waiting for it"
    next "$RUN_ID" "$run_sha"
    continue
  fi
  break
done

case "$conclusion" in
  success) rc=0 ;;
  failure|timed_out|startup_failure) rc=1 ;;
  *) rc=3 ;;
esac
finish "$RUN_ID" "$run_sha" "$conclusion" "${failed:--}" "$rc"
