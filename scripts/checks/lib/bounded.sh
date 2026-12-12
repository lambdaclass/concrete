#!/usr/bin/env bash
# Bounded runs: a timeout is INCOMPLETE, never a failure and never a pass.
#
# The rule (docs/project/PROMOTION_PIPELINE.md, result vocabulary): a test that exceeds its time budget
# has produced no observation. Under machine load a freshly linked binary or a compile can overrun
# a budget sized for an idle machine (test_ssa.sh once reported hundreds of 5-second alarms as
# failures), so a timeout is re-run once, alone, with a larger budget:
#   - the re-run completes      -> its result is judged normally (pass or FAIL), recorded "recovered";
#   - the re-run times out too  -> INCOMPLETE: not a pass, not a failure. A gate with an incomplete
#                                  result exits nonzero, and a qualifying run contains none.
#
# Each attempt runs under lib/bounded_exec.py, which makes the command the leader of a new process
# group, reports its outcome through a status file (never through the command's own streams, so
# nothing the command prints can fake or hide a timeout) and, when the budget expires, sends SIGTERM
# and then SIGKILL to the whole group, so no descendant outlives the attempt into the retry.
#
# Sourcing (`BOUNDED_PARENT="$TMP"; source scripts/checks/lib/bounded.sh`) gives the gate PRIVATE
# state: a fresh directory (mktemp under BOUNDED_PARENT, else $TMPDIR) with an outcome file and a
# log. Every sourcing creates its own directory, so nested or parallel gates never share state.
# With BOUNDED_PARENT under the gate's own scratch directory, its cleanup removes the state too.
#
#   bounded_run [-i STDIN_FILE] [-m MEM_MB] [-r RETRY_SECS] SECS -- CMD [ARGS...]
#     Runs CMD (an executable, not a shell function). Its stdout and stderr are buffered per
#     attempt and only a COMPLETED attempt's output is written: an incomplete run writes nothing,
#     so output-matching checks never pass on the partial output of a run that hung. Without -i the
#     command inherits stdin, which a re-run cannot replay: callers that feed input pass -i. With
#     -m, the runner starts CMD under its limits (bounded_exec.py --limits: no core, an address-space
#     cap of MEM_MB MiB on Linux, none for 0).
#     Returns CMD's status (128+S when a signal S that CMD raises against itself ended it: the
#     runner's `signal S`), or 124 when it timed out on both attempts, the runner reported no
#     outcome, CMD never ran (the runner's `launch-failed`: a missing or unexecutable CMD, or a
#     limit it could not set), or the runner reports an end that is not CMD's own (its
#     `interrupted S`: a signal from outside, which the runner did not send; its `loader N`: exit
#     126 or 127 of an executable started through a dynamic loader or an interpreter, which may
#     be theirs). A launch failure and an interruption are logged (`launch-failed`,
#     `interrupted`) in the gate's log (BOUNDED_GATE_LOG, whatever BOUNDED_LOG a caller set), so
#     the gate is INCOMPLETE: a status is CMD's only when CMD ran and ended by itself. With the
#     runner, CMD's stdout and stderr are captured in files and copied to bounded_run's own
#     streams once CMD has ended; a copy that fails (a full disk, a closed pipe) delivered less
#     than CMD wrote, so it too returns 124 and is logged (`capture-failed`) in the gate's log:
#     a status is returned only with both streams delivered whole. SECS and RETRY_SECS are positive decimal seconds. A command may itself exit
#     124, so test with `bounded_is_incomplete "$rc"`, which also reads the outcome bounded_run
#     recorded (`bounded_outcome` names which: `done`, `incomplete`, `runner-failed`,
#     `launch-failed`, `interrupted` or `capture-failed`) (this works across `( cd dir && bounded_run ... )` subshells; run one bounded_run
#     at a time per sourcing). RETRY_SECS defaults to BOUNDED_RETRY_FACTOR (2) times SECS.
#   bounded_summary
#     Lists this gate's recovered and incomplete runs; gates print it before their final tally.
#
#   bounded_compare CMD...
#     A comparison that decides a check: CMD is `diff`, `cmp` or `grep` (or a command with their
#     status convention), run in this shell with its streams as given. Returns 0 when CMD exited 0
#     (equal; for grep, a line matched) and 1 when it exited 1 (it read both inputs and found a
#     difference; for grep, read all input and matched nothing). Any other status (2: a missing or
#     unreadable input, an invalid option; a signal) is no comparison at all: bounded_compare
#     appends `tool-failed compare CLASS (status RC): CMD` to the gate's log and exits 3, the
#     gate's INCOMPLETE, from the shell it runs in, as bounded_tool does (from a subshell, the
#     record still makes the gate INCOMPLETE through its EXIT trap). A check records its failure
#     only from a 1 returned here. Its inputs are files or here-strings whose producers' statuses
#     the caller has already checked, never a process substitution, whose failure diff would read
#     as a short input.
#
#   bounded_digests DIR NAME...
#     The SHA-256 digests of the files NAME... of DIR, in that order, as sha256sum writes them
#     (`DIGEST  NAME`, one line each), on stdout. Digests that cannot be computed are no
#     observation: `tool-failed digest ...` in the gate's log and exit 3, as bounded_compare.
#
#   bounded_observed FILE...
#     The files a judge reads as an observation or its expectation (a run's stdout and stderr,
#     the expected stderr): each must be a regular file, not a symbolic link, that this shell can
#     read. One that is missing or unreadable (an observer killed before it wrote it, a disk that
#     filled) is no observation: bounded_observed appends `tool-failed observation missing: FILE`
#     to the gate's log and exits 3, as bounded_compare, never a pass, a mismatch or a difference.
#   bounded_record VAR FILE ERE
#     Sets VAR to the one record FILE holds, as an observer or an emitter writes it: FILE passes
#     bounded_observed and holds exactly one line, newline-terminated, that matches ERE (anchored
#     at both ends). Any other content (an empty or truncated file, a second line, a NUL byte, a
#     value outside ERE) or a read that fails is no record: `tool-failed observation malformed: FILE` in the gate's log and exit 3.
#     Runs in the caller's shell (never inside `$(...)`, where its exit would end only that
#     subshell).
#   bounded_status_ere
#     The ERE of an exit status in a record (for bounded_record): 0 to 255, no leading zeros.
#   bounded_put FILE VALUE
#     Writes VALUE and a newline as FILE, the one record bounded_record reads. A write that fails
#     (a full disk) leaves no FILE, appends `capture-failed record FILE` to the gate's log and
#     returns 1, so a judge that reads FILE is INCOMPLETE (bounded_observed), never handed a
#     stale or truncated record.
#   bounded_inventory_holds DIR INVENTORY [NAME...]
#     Whether the regular file INVENTORY (a path) is byte for byte the SHA-256 inventory of the
#     regular files NAME... of DIR in that order (without NAME, the names INVENTORY lists, as
#     `sha256sum -c` reads them). 0 it holds; 1 it does not: a file missing or not regular (DIR's
#     own content, a positive observation), or digests that differ (bounded_compare). Digests or
#     a comparison that cannot run make the gate INCOMPLETE (bounded_digests, bounded_compare).
#     `sha256sum -c` exits 1 both for a digest that differs and for a file it cannot read, so it
#     never decides a check. When it does not hold it names on stderr, as `sha256sum -c` does,
#     each file whose digest is not the one INVENTORY lists (`NAME: FAILED`; a missing file:
#     `NAME: FAILED open or read`) and, with NAME..., an INVENTORY that lists other names or
#     another order (`unexpected INVENTORY inventory order`); a caller's controls read these. The
#     names alone are also appended to the file BOUNDED_INVENTORY_FAILED names, if set.
#   bounded_watchdog SECS  -> sets the array TO for the watchdog form: "${TO[@]}" CMD [ARGS...]
#     runs CMD through `bash bounded.sh SECS` in a separate process with the same retry; on a second
#     timeout it writes no command output, prints "INCOMPLETE: ..." on stderr and exits 124. Its
#     recovered and incomplete lines go to this gate's log (handed over on its command line).
#   bounded_gate_status
#     The end-of-gate verdict for a gate using the watchdog form: lists recovered, incomplete and
#     runner-failed runs, removes the state directory, and returns 1 when any run was incomplete or
#     the runner failed, so the gate exits nonzero whatever its own checks concluded from a hung
#     command's empty output. Last line:
#       bounded_gate_status && [ "$FAIL" -eq 0 ]
#
#   bounded_tool [-c CLASSIFY] [-l LOG] SITE CMD...
#     The one wrapper for a tool a gate needs rather than the code it tests: a Lake build, a Lean
#     elaboration or helper, the linker and the native toolchain, a control's build, a nested gate.
#     Runs CMD (normally through bounded_run, so its timeout is recorded) with BOUNDED_ANSWER naming
#     a fresh, absent file (the answer channel of a check helper, Concrete/CheckAnswer.lean), and
#     classes how it ended: `CLASSIFY RC LOG` prints the class (default bounded_tool_class), with
#     BOUNDED_TOOL_ANSWER naming that file. The classes `tool-failure`, `timeout` and `incomplete`
#     say nothing about the code under test: bounded_tool then appends `tool-failed SITE CLASS` to
#     the gate's log (BOUNDED_GATE_LOG, which a caller's local BOUNDED_LOG does not replace) and
#     exits 3, the gate's INCOMPLETE, from the shell it runs in; a gate whose log holds such a line
#     exits 3 whatever it concluded (its EXIT trap, through bounded_incomplete), and bounded_summary
#     lists it (the gates' traps print it on BOUNDED_STDOUT, the stdout the gate had when it sourced
#     this file). Any other class (`ok`, or the command's own outcome a classifier names, such as
#     the public CLI's refusal) is the caller's: bounded_tool returns RC. SITE is a registered
#     literal `GATE:NAME` (scripts/checks/compiler/wrong_compiler.lean, `toolSites`).
#     CONCRETE_TOOL_FAULT=SITE injects a failure at SITE, of the kind CONCRETE_TOOL_FAULT_KIND
#     names, and the site's own classifier classes it:
#       missing (the default)  CMD does not run; status 127 and `command not found` on stderr, as
#                              when the tool is missing;
#       lake                   CMD runs with `lake` on PATH replaced by the real Lake run from an
#                              empty directory, any `-d DIR` dropped: Lake's own failure against a
#                              missing workspace (status 1, no source error, no answer).
#   Classifiers (CLASSIFY RC LOG prints one class):
#     bounded_tool_class: `ok` for RC 0, `timeout` for an incomplete bounded run, else
#       `tool-failure`;
#     bounded_gate_class, for a nested gate: `ok` for 0, `failed` (its checks failed) for 1, else
#       `incomplete` (3, its INCOMPLETE; 2, it could not set up; any other status);
#     bounded_nested_class, for a nested gate that writes the label of each check that failed to
#       the file LOG (the dual-route harness, CONCRETE_DUAL_ROUTE_FAILURES): `ok` for 0 with LOG
#       empty; `failed` for 1 with LOG holding at least one label, the nested checks' own verdict;
#       else `incomplete` (an exit 1 without a recorded check, a 0 with one, 3, 2, any other);
#     bounded_answer_class, for a check that answers by its status and reports it (a Lean helper
#       through Concrete.CheckAnswer, a Python helper through bounded_exec.py's `answer`, a
#       compiled emitter, the seal): `timeout`; when the answer file holds exactly RC and a
#       newline, `ok` for 0, else `exit RC`, the check's answer; any other run (no answer: Lake or
#       Lean failed before the check answered, the check threw, it crashed) `tool-failure`;
#     bounded_helper_class, for a helper Lake elaborates and runs (`lake lean FILE -- --run`):
#       bounded_answer_class, except that a run without an answer whose LOG shows the helper's
#       own source failing to elaborate (lake_class, lib/slice0_sources.sh, when sourced: a Lean
#       error at a source position of its checks) is `failed`;
#     bounded_program_class, for a run of the program under test (the public CLI) whose status is
#       its answer: `ok`, `timeout`, `tool-failure` for 126, 127 (it could not be run) or a signal
#       (128 and above), else `exit RC`.

# If the runner itself fails (no outcome reported), the command's output is discarded and the run
# is incomplete (status 124, a "runner-failed" log line): never a pass. If the runner is cancelled (the
# gate is interrupted or terminated), it kills the command's group first.
#
# Without python3 commands run directly with no watchdog: one warning when the gate sources this
# file, never inside a command's output, and the watchdog form then runs commands directly too.
# Such a run is never incomplete.

BOUNDED_RETRY_FACTOR="${BOUNDED_RETRY_FACTOR:-2}"
if [[ "$BOUNDED_RETRY_FACTOR" =~ ^[0-9]+(\.[0-9]+)?$ ]] && awk -v f="$BOUNDED_RETRY_FACTOR" 'BEGIN { exit !(f + 0 >= 1) }'; then :
else echo "bounded.sh: BOUNDED_RETRY_FACTOR must be a number >= 1; using 2" >&2; BOUNDED_RETRY_FACTOR=2; fi
# _bounded_secs_ok S: S is a positive decimal number of seconds (fractions allowed).
_bounded_secs_ok() { [[ "$1" =~ ^[0-9]+(\.[0-9]+)?$ ]] && awk -v s="$1" 'BEGIN { exit !(s + 0 > 0) }'; }
# Fixed-point, trailing zeros trimmed: never scientific notation, which _bounded_secs_ok rejects.
_bounded_mul() { awk -v s="$1" -v f="$2" 'BEGIN { r = sprintf("%.6f", s * f); sub(/0+$/, "", r); sub(/\.$/, "", r); print r }'; }
BOUNDED_SH="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/$(basename "${BASH_SOURCE[0]}")"
BOUNDED_EXEC="$(dirname "$BOUNDED_SH")/bounded_exec.py"
BOUNDED_DIR="$(mktemp -d "${BOUNDED_PARENT:-${TMPDIR:-/tmp}}/bounded.XXXXXX")"
# Absolute, so a tool that changes directory still finds its answer file.
BOUNDED_DIR="$(cd "$BOUNDED_DIR" && pwd)"
BOUNDED_OUTCOME_FILE="$BOUNDED_DIR/outcome"
BOUNDED_LOG="$BOUNDED_DIR/log"
BOUNDED_GATE_LOG="$BOUNDED_LOG"
# The gate's own stdout when it sourced this file, for its EXIT trap's summary: bounded_tool can
# exit the gate from inside a command whose output the caller redirected to a log.
exec {BOUNDED_STDOUT}>&1
# The watchdog form appends to its caller's log, handed over explicitly on its command line.
if [ "${BASH_SOURCE[0]}" = "$0" ]; then
  # A standalone watchdog removes its state however it ends.
  trap 'rm -rf "$BOUNDED_DIR"' EXIT
  [ -z "${BOUNDED_WATCHDOG_LOG:-}" ] || { BOUNDED_LOG="$BOUNDED_WATCHDOG_LOG"; BOUNDED_GATE_LOG="$BOUNDED_LOG"; }
fi
: >> "$BOUNDED_LOG"
BOUNDED_HAVE_WATCHDOG=1
if ! command -v python3 >/dev/null 2>&1; then
  BOUNDED_HAVE_WATCHDOG=0
  [ "${BASH_SOURCE[0]}" = "$0" ] || echo "  warn python3 not found — commands run without a hang watchdog" >&2
fi

bounded_is_incomplete() {
  [ "$1" = 124 ] || return 1
  case "$(cat "$BOUNDED_OUTCOME_FILE" 2>/dev/null)" in
    incomplete|runner-failed|launch-failed|interrupted|capture-failed) return 0 ;;
    *) return 1 ;;
  esac
}

# bounded_outcome: how the last bounded_run ended: `done` (CMD ran and ended by itself: its
# status is its own), `incomplete` (timed out twice), `runner-failed` (no outcome reported),
# `launch-failed` (CMD never ran), `interrupted` (a signal from outside or a loader's status) or
# `capture-failed` (CMD ended, but its captured stdout or stderr was not delivered whole).
bounded_outcome() {
  cat "$BOUNDED_OUTCOME_FILE" 2>/dev/null || echo runner-failed
}

bounded_run() {
  local stdin_file="" retry="" secs="" rc tries=0 budget tmp outcome
  local -a limits=()
  while [ $# -gt 0 ]; do
    case "$1" in
      -i) stdin_file="$2"; shift 2 ;;
      -m) limits=(--limits "$2"); shift 2 ;;
      -r) retry="$2"; shift 2 ;;
      --) shift; break ;;
      *) if [ -z "$secs" ]; then secs="$1"; shift; else break; fi ;;
    esac
  done
  [ -n "$secs" ] && [ $# -gt 0 ] || { echo "bounded_run: usage: bounded_run [-i FILE] [-m MEM_MB] [-r SECS] SECS -- CMD..." >&2; return 2; }
  [ -n "$retry" ] || retry="$(_bounded_mul "$secs" "$BOUNDED_RETRY_FACTOR")"
  if ! _bounded_secs_ok "$secs" || ! _bounded_secs_ok "$retry"; then
    echo "bounded_run: budgets must be positive numbers of seconds (got $secs, retry $retry)" >&2; return 2
  fi
  echo done > "$BOUNDED_OUTCOME_FILE"
  if [ "$BOUNDED_HAVE_WATCHDOG" != 1 ]; then
    # Without the runner no limit can be set and no launch observed: a limited run is refused.
    [ ${#limits[@]} = 0 ] || { echo "bounded_run: -m needs python3" >&2; return 2; }
    if [ -n "$stdin_file" ]; then "$@" < "$stdin_file"; else "$@"; fi
    return $?
  fi
  tmp="$(mktemp -d "$BOUNDED_DIR/run.XXXXXX")"
  budget="$secs"
  while :; do
    tries=$((tries + 1))
    rm -f "$tmp/status"
    if [ -n "$stdin_file" ]; then
      python3 -I "$BOUNDED_EXEC" --timeout "$budget" --kill-after "${BOUNDED_KILL_AFTER:-10}" --status "$tmp/status" ${limits[@]+"${limits[@]}"} -- "$@" < "$stdin_file" > "$tmp/out" 2> "$tmp/err"
    else
      python3 -I "$BOUNDED_EXEC" --timeout "$budget" --kill-after "${BOUNDED_KILL_AFTER:-10}" --status "$tmp/status" ${limits[@]+"${limits[@]}"} -- "$@" > "$tmp/out" 2> "$tmp/err"
    fi
    outcome="$(cat "$tmp/status" 2>/dev/null)"
    case "$outcome" in
      "exit "*|"signal "*) break ;;
      timeout) [ "$tries" = 1 ] || break; budget="$retry" ;;
      launch-failed|"interrupted "*|"loader "*) break ;;
      *) outcome=runner-failed; break ;;
    esac
  done
  if [ "$outcome" = timeout ]; then
    echo incomplete > "$BOUNDED_OUTCOME_FILE"
    echo "incomplete ${secs}s+${retry}s $*" >> "$BOUNDED_LOG"
    rc=124
  elif [ "$outcome" = launch-failed ]; then
    # CMD never ran: no observation, and not a timeout a caller may expect (expected_timeout).
    cat "$tmp/err" >&2
    echo launch-failed > "$BOUNDED_OUTCOME_FILE"
    echo "launch-failed ${secs}s $*" >> "$BOUNDED_GATE_LOG"
    rc=124
  elif [[ "$outcome" == "interrupted "* || "$outcome" == "loader "* ]]; then
    # CMD ran, but its end is not its own: a signal the runner did not send, or a status its
    # loader or interpreter may have written. No observation, and not a timeout either.
    cat "$tmp/err" >&2
    echo interrupted > "$BOUNDED_OUTCOME_FILE"
    echo "interrupted ${secs}s ($outcome) $*" >> "$BOUNDED_GATE_LOG"
    rc=124
  elif [ "$outcome" = runner-failed ]; then
    # The runner reported nothing (it failed or was cancelled): no observation, so the run is
    # incomplete exactly as a double timeout is (status 124, bounded_is_incomplete true).
    echo "bounded_run: the runner reported no outcome for: $*" >&2
    echo runner-failed > "$BOUNDED_OUTCOME_FILE"
    echo "runner-failed ${secs}s $*" >> "$BOUNDED_LOG"
    rc=124
  elif ! cat "$tmp/out" || ! cat "$tmp/err" >&2; then
    # CMD ended by itself, but its captured stdout or stderr was not delivered whole (a full
    # disk, a closed pipe): what a caller reads is not what CMD wrote, so there is no observation,
    # and its status is not returned.
    echo "bounded_run: delivering the captured output failed for: $*" >&2
    echo capture-failed > "$BOUNDED_OUTCOME_FILE"
    echo "capture-failed ${secs}s ($outcome) $*" >> "$BOUNDED_GATE_LOG"
    rc=124
  else
    case "$outcome" in
      "signal "*) rc=$((128 + ${outcome#signal })) ;;
      *) rc="${outcome#exit }" ;;
    esac
    [ "$tries" = 2 ] && echo "recovered ${secs}s $*" >> "$BOUNDED_LOG"
  fi
  rm -rf "$tmp"
  return "$rc"
}

bounded_summary() {
  local nrec ninc
  nrec=$(grep -c '^recovered' "$BOUNDED_LOG" 2>/dev/null || true); nrec=${nrec:-0}
  ninc=$(grep -c '^incomplete\|^runner-failed\|^launch-failed\|^interrupted\|^capture-failed\|^tool-failed' "$BOUNDED_LOG" 2>/dev/null || true); ninc=${ninc:-0}
  [ "$nrec" -gt 0 ] || [ "$ninc" -gt 0 ] || return 0
  echo "Bounded runs: $nrec recovered (timed out, then completed alone), $ninc incomplete (timed out twice, the runner failed, a command never ran or was interrupted, its output was not delivered, or a tool failed):"
  sed 's/^/  /' "$BOUNDED_LOG"
}

# bounded_incomplete: whether the gate's log records an incomplete run, a command that never ran
# or was interrupted, output that was not delivered (`capture-failed`), or a failed tool. The EXIT traps of the gates that source this file call it to exit 3
# (INCOMPLETE).
bounded_incomplete() {
  grep -Eqs '^(incomplete|runner-failed|launch-failed|interrupted|capture-failed|tool-failed) ' "$BOUNDED_GATE_LOG"
}

bounded_tool_class() {
  if [ "$1" = 0 ]; then echo ok
  elif bounded_is_incomplete "$1"; then echo timeout
  else echo tool-failure; fi
}

bounded_compare() {
  local rc=0
  local class
  [ $# -gt 0 ] || { echo "bounded_compare: usage: bounded_compare CMD..." >&2; exit 2; }
  "$@" || rc=$?
  case "$rc" in
    0|1) return "$rc" ;;
  esac
  if [ "$rc" -ge 128 ]; then class=signal; else class=tool-failure; fi
  printf 'tool-failed compare %s (status %s): %s\n' "$class" "$rc" "$*" >>"$BOUNDED_GATE_LOG"
  echo "INCOMPLETE: comparison $1 exited $rc: no comparison, not a pass and not a failed check" >&2
  exit 3
}

bounded_observed() {
  local file
  for file in "$@"; do
    [ -f "$file" ] && [ ! -L "$file" ] && [ -r "$file" ] && continue
    printf 'tool-failed observation missing: %s\n' "$file" >>"$BOUNDED_GATE_LOG"
    echo "INCOMPLETE: observation file $file is missing or unreadable: not a pass and not a failed check" >&2
    exit 3
  done
}

bounded_record() {
  local LC_ALL=C value size
  bounded_observed "$2"
  # The byte count catches a NUL, which bash drops from a command substitution.
  if value=$(cat -- "$2" && echo x) && size=$(wc -c <"$2"); then
    value=${value%x}
    if [ "$size" -eq "${#value}" ] && [[ "$value" = *$'\n' ]]; then
      value=${value%$'\n'}
      if [[ "$value" != *$'\n'* && "$value" =~ ^($3)$ ]]; then
        printf -v "$1" '%s' "$value"
        return 0
      fi
    fi
  fi
  printf 'tool-failed observation malformed: %s\n' "$2" >>"$BOUNDED_GATE_LOG"
  echo "INCOMPLETE: observation file $2 holds no record: not a pass and not a failed check" >&2
  exit 3
}

# bounded_status_ere: an exit status as a record holds it: 0 to 255, without leading zeros.
bounded_status_ere='[0-9]|[1-9][0-9]|1[0-9][0-9]|2[0-4][0-9]|25[0-5]'

bounded_put() {
  printf '%s\n' "$2" >"$1" && return 0
  rm -f -- "$1"
  printf 'capture-failed record %s\n' "$1" >>"$BOUNDED_GATE_LOG"
  echo "INCOMPLETE: writing the observation record $1 failed: no record" >&2
  return 1
}

bounded_digests() {
  local dir=$1
  local rc=0
  shift
  (cd -- "$dir" && exec sha256sum -- "$@") || rc=$?
  [ "$rc" != 0 ] || return 0
  printf 'tool-failed digest tool-failure (status %s): sha256sum in %s: %s\n' "$rc" "$dir" "$*" >>"$BOUNDED_GATE_LOG"
  echo "INCOMPLETE: sha256sum exited $rc in $dir: no digests, not a pass and not a failed check" >&2
  exit 3
}

bounded_inventory_holds() {
  local dir=$1
  local inventory=$2
  local name
  local digests
  shift 2
  if [ ! -f "$inventory" ] || [ -L "$inventory" ]; then
    echo "bounded_inventory_holds: $inventory is missing or not a regular file" >&2
    return 1
  fi
  if [ $# = 0 ]; then
    while read -r _ name; do set -- "$@" "$name"; done <"$inventory"
  fi
  for name in "$@"; do
    if [ ! -f "$dir/$name" ] || [ -L "$dir/$name" ]; then
      echo "$name: FAILED open or read" >&2
      [ -z "${BOUNDED_INVENTORY_FAILED:-}" ] || printf '%s\n' "$name" >>"$BOUNDED_INVENTORY_FAILED"
      return 1
    fi
  done
  digests=$(mktemp "$BOUNDED_DIR/digests.XXXXXX")
  bounded_digests "$dir" "$@" >"$digests"
  if ! bounded_compare cmp -s -- "$inventory" "$digests"; then
    # The decision is cmp's; what follows only names the difference.
    local listed computed
    listed=$(awk '{ print $2 }' "$inventory" || true)
    computed=$(awk '{ print $2 }' "$digests" || true)
    [ "$listed" = "$computed" ] || echo "unexpected ${inventory##*/} inventory order (expected, then listed): $(echo $computed) / $(echo $listed)" >&2
    while read -r name; do
      echo "$name: FAILED" >&2
      [ -z "${BOUNDED_INVENTORY_FAILED:-}" ] || printf '%s\n' "$name" >>"$BOUNDED_INVENTORY_FAILED"
    done < <(awk 'NR == FNR { listed[$2] = $1; next } listed[$2] != $1 { print $2 }' "$inventory" "$digests" || true)
    rm -f -- "$digests"
    return 1
  fi
  rm -f -- "$digests"
}

bounded_gate_class() {
  case "$1" in
    0) echo ok ;;
    1) echo failed ;;
    *) echo incomplete ;;
  esac
}

bounded_nested_class() {
  case "$1" in
    0) if [ -s "$2" ]; then echo incomplete; else echo ok; fi ;;
    1) if [ -s "$2" ]; then echo failed; else echo incomplete; fi ;;
    *) echo incomplete ;;
  esac
}

bounded_answer_class() {
  if bounded_is_incomplete "$1"; then echo timeout
  elif [ -n "${BOUNDED_TOOL_ANSWER:-}" ] && printf '%s\n' "$1" | cmp -s - "$BOUNDED_TOOL_ANSWER"; then
    if [ "$1" = 0 ]; then echo ok; else echo "exit $1"; fi
  else echo tool-failure; fi
}

bounded_helper_class() {
  local class
  class=$(bounded_answer_class "$1")
  if [ "$class" != tool-failure ]; then echo "$class"
  elif [ "$1" != 0 ] && declare -F lake_class >/dev/null && [ "$(lake_class "$1" "$2")" = failed ]; then
    echo failed
  else
    echo tool-failure
  fi
}

bounded_program_class() {
  if [ "$1" = 0 ]; then echo ok
  elif bounded_is_incomplete "$1"; then echo timeout
  elif [ "$1" = 126 ] || [ "$1" = 127 ] || [ "$1" -ge 128 ]; then echo tool-failure
  else echo "exit $1"; fi
}

# _bounded_lake_fault: a directory holding `lake`, which runs the real Lake from an empty directory
# with any workspace option dropped (CONCRETE_TOOL_FAULT_KIND=lake).
_bounded_lake_fault() {
  local dir="$BOUNDED_DIR/fault-lake"
  local real
  real=$(command -v lake) || return 1
  mkdir -p "$dir/empty"
  {
    printf '#!%s\n' "$(command -v bash)"
    printf 'real=%q\nempty=%q\n' "$real" "$dir/empty"
    cat <<'SHIM'
args=()
while [ $# -gt 0 ]; do
  case "$1" in
    --) args+=("$@"); break ;;
    -d|--dir) shift 2 || shift ;;
    --dir=*) shift ;;
    *) args+=("$1"); shift ;;
  esac
done
cd "$empty" && exec "$real" "${args[@]}"
SHIM
  } >"$dir/lake"
  chmod +x "$dir/lake"
  printf '%s\n' "$dir"
}

bounded_tool() {
  local classify=bounded_tool_class
  local log=/dev/null
  local site
  local rc=0
  local class
  local answer
  local fault_path
  while [ $# -gt 0 ]; do
    case "$1" in
      -c) classify=$2; shift 2 ;;
      -l) log=$2; shift 2 ;;
      *) break ;;
    esac
  done
  site=${1:-}
  shift || true
  if ! [[ "$site" =~ ^[a-z]+:[a-z0-9-]+$ ]] || [ $# = 0 ]; then
    echo "bounded_tool: usage: bounded_tool [-c CLASSIFY] [-l LOG] GATE:NAME CMD..." >&2
    exit 2
  fi
  answer=$(mktemp -u "$BOUNDED_DIR/answer.XXXXXX")
  if [ "${CONCRETE_TOOL_FAULT:-}" != "$site" ]; then
    BOUNDED_ANSWER=$answer "$@" || rc=$?
  else
    case "${CONCRETE_TOOL_FAULT_KIND:-missing}" in
      missing)
        echo "bounded_tool: injected failure at $site: command not found" >&2
        rc=127 ;;
      lake)
        echo "bounded_tool: injected failure at $site: lake against a missing workspace" >&2
        fault_path=$(_bounded_lake_fault) || { echo "bounded_tool: no lake to inject a failure with" >&2; exit 2; }
        PATH="$fault_path:$PATH" BOUNDED_ANSWER=$answer "$@" || rc=$? ;;
      *)
        echo "bounded_tool: unknown CONCRETE_TOOL_FAULT_KIND ${CONCRETE_TOOL_FAULT_KIND}" >&2
        exit 2 ;;
    esac
  fi
  class=$(BOUNDED_TOOL_ANSWER=$answer "$classify" "$rc" "$log") || class=tool-failure
  rm -f "$answer"
  case "$class" in
    tool-failure|timeout|incomplete)
      printf 'tool-failed %s %s (status %s): %s\n' "$site" "$class" "$rc" "$*" >>"$BOUNDED_GATE_LOG"
      echo "INCOMPLETE: tool $site: $class (status $rc); not a pass and not a failed check" >&2
      exit 3 ;;
  esac
  return "$rc"
}

bounded_watchdog() {
  if [ "$BOUNDED_HAVE_WATCHDOG" = 1 ]; then
    TO=(env "BOUNDED_WATCHDOG_LOG=$BOUNDED_LOG" "BOUNDED_PARENT=$BOUNDED_DIR" bash "$BOUNDED_SH" "$1")
  else
    TO=(env)  # no python3: run commands directly (the gate warned once when it sourced this file)
  fi
}

bounded_gate_status() {
  local ninc
  bounded_summary
  ninc=$(grep -c '^incomplete\|^runner-failed\|^launch-failed\|^interrupted\|^capture-failed\|^tool-failed' "$BOUNDED_LOG" 2>/dev/null || true); ninc=${ninc:-0}
  [ "$ninc" -eq 0 ] || echo "INCOMPLETE: $ninc command(s) timed out twice, lost their runner, never ran, did not deliver their output or failed as tools: this run is incomplete, not passed"
  rm -rf "$BOUNDED_DIR"
  [ "$ninc" -eq 0 ]
}

# Watchdog form: `bash bounded.sh SECS CMD...` (through bounded_watchdog's TO array).
if [ "${BASH_SOURCE[0]}" = "$0" ]; then
  [ $# -ge 2 ] || { echo "usage: bash $0 SECS CMD [ARGS...]" >&2; exit 2; }
  secs="$1"; shift
  bounded_run "$secs" -- "$@"; rc=$?
  if bounded_is_incomplete "$rc"; then
    echo "INCOMPLETE: timed out twice (${secs}s, then $(_bounded_mul "$secs" "$BOUNDED_RETRY_FACTOR")s alone) or lost its runner: $*" >&2
  fi
  exit "$rc"
fi
