# shellcheck shell=bash
# bounded_tool -l LOG reads LOG only after CMD, which writes it, has finished.
# shellcheck disable=SC2094
# Shared machinery of the slice-0 example gates (PROVISIONAL): tests.sh (gates 4, 6, 6a)
# and slice0_artifacts.sh (gates 10, 11, 12). Source it from the repository root, inside the nix
# devshell, with `set -euo pipefail`. Under the gate's limits (lib/limits.sh: an address-space cap
# of SLICE0_GATE_MEM_GB GiB, default 64; 0 for a gate whose executables under test need no cap,
# slice0_artifacts.sh) it builds LCB's command line and the emitter's imports, and no other module:
# a check that loads further modules builds them itself (`lake lean`, `lake build`, or
# `lake setup-file` on the file it runs). A gate that runs neither the emitter nor native code
# sets slice0_lean_only=1 before sourcing it: then nothing is built and `lcb`, `target`,
# `emitter` stay unset. It defines:
#   capped (a command prefix, an array): run under a 64 GiB address-space cap of its own, so
#     every build and analysis command is capped whatever the gate's cap;
#   bounded SECS CMD...: CMD under capped and bounded_run (the gates' only time bound);
#   root, work (removed on exit), lcb, target, emitter (the Lean emitter command, an array, run
#     from its once-elaborated olean through bounded_tool; compiled_emitter builds a variant's
#     imports and compiles it the same way);
#   expected_timeout CMD...: CMD with its bounded runs logged apart (a control expecting a timeout);
#   observe EXE OUT SECS RETRY [MEM_MB [ENV...]]: run EXE under bounded_run, which starts it under
#     its limits (-m MEM_MB, default 1024) with ENV assignments; OUT.status (EXE's exit status,
#     128+S for a signal S it raised itself; `incomplete` for a timeout, `runner-failed` for a lost
#     runner, `launch-failed` when EXE never ran, `interrupted` when its end was not its own: a
#     signal from outside, or exit 126 or 127 through a loader or interpreter; bounded_run logs
#     the last two in the gate's log, so the gate is INCOMPLETE), OUT.stdout, OUT.stderr; when
#     the streams were not delivered whole (bounded_run's `capture-failed`) or the status could
#     not be written (bounded_put), both logged in the gate's log, the files it could not
#     complete are absent, so a judge is INCOMPLETE;
#   judge EXPECTED_DIR OBS: the observation OBS.* equals the expectation, byte for byte: 0 equal,
#     1 different; an observation or expectation file that is missing, unreadable or malformed
#     (bounded_observed, bounded_record), or a comparison that could not read its inputs
#     (bounded_compare), makes the gate INCOMPLETE (exit 3);
#   build SITE [-c CLASSIFY] NAME LOG CMD...: run CMD through bounded_tool SITE CLASSIFY
#     (lib/bounded.sh; default bounded_tool_class, every failure a tool's) with its output in LOG:
#     a failure CLASSIFY calls the tool's makes the gate INCOMPLETE (exit 3); any other failure
#     (a check script's answer, a Lean error in the sources, the compiler's refusal) prints LOG and
#     fails the gate. Recorded `NAME build RC`, or `NAME cli CLASS` for a public CLI build
#     (-c cli_class);
#   manifest_rows: validated rows, with the bir: inventory checked against the emitter;
#   cap_out: copy stdin to stdout, failing above 1 MiB: every command output a gate captures
#     into a variable goes through it, so no producer can grow the gate's shell (which may run
#     with no address-space cap, see SLICE0_GATE_MEM_GB) without bound.
#   check_failed LABEL: a check of the gate failed: sets the gate's `fail` flag and records
#     `LABEL check failed` once per LABEL, the failing check's own record (a caller counts a
#     failure of the gate only with such a record, wrong_compiler.lean's `readRows`);
#   record_outcome NAME STEP VALUE: append one tab-separated record to the file named by
#     CONCRETE_TEST_OUTCOMES (nothing when it is unset), for a caller that classifies a run from
#     statuses the gate controls instead of its output (scripts/checks/compiler/wrong_compiler.lean).
#     The gate records `library build RC` (the build of LCB's command line), `SITE build RC` for
#     each step of compiled_emitter (the build of an emitter's imports, for the full-import
#     emitter the library root Concrete, and its elaboration), `NAME build RC` for each `build`
#     (a row's native build among them; `NAME cli CLASS` for a public CLI build of a row, CLASS
#     from cli_class: `ok`, `refusal CODE`, `replay-differs`, `tool-failure` or `timeout`; `NAME
#     cli-limit CLASS` for a CLI build that a row expects the compiler to refuse at a limit),
#     `NAME expect runs|emit-only` before each row's emit (tests.sh's emit_twice: whether a
#     native build and both runs follow under NAME), `NAME emit RC` for each source or BIR row's
#     emit,
#     `NAME llvm|lcb ok|differs|incomplete` for each judged run, and on exit `gate fail F` (the
#     gate's `fail` flag) and `gate exit RC` (its final status). The variable is not passed on to
#     nested gates, which report through their exit status.
root=$(pwd)
# shellcheck source=scripts/checks/lib/slice0_sources.sh
source "$root/scripts/checks/lib/slice0_sources.sh"
work=$(mktemp -d)
test_outcomes=${CONCRETE_TEST_OUTCOMES:-}
unset CONCRETE_TEST_OUTCOMES
record_outcome() {
  [ -z "$test_outcomes" ] || printf '%s\t%s\t%s\n' "$1" "$2" "$3" >>"$test_outcomes"
}
declare -A checks_failed=()
check_failed() {
  fail=1
  [ -n "${checks_failed[$1]:-}" ] || { checks_failed[$1]=1; record_outcome "$1" check failed; }
}
# On every exit, the bounded-run summary (recovered and INCOMPLETE runs and failed tools, whatever
# a caller did with a command's stderr) goes to the gate's stdout before the scratch directory is
# removed, and a gate with an INCOMPLETE run or a failed tool (bounded_tool) exits 3, whatever its
# status would have been: INCOMPLETE is never a pass, and a failure after a run that timed out or
# a tool that failed is not a determinate one.
trap 'rc=$?; bounded_summary >&"${BOUNDED_STDOUT:-1}" || true
  if declare -F bounded_incomplete >/dev/null && bounded_incomplete; then
    echo "INCOMPLETE: a bounded run timed out twice or lost its runner, or a tool failed (gate status $rc); not a pass" >&"${BOUNDED_STDOUT:-1}"; rc=3
  fi
  record_outcome gate fail "${fail:-0}"; record_outcome gate exit "$rc"
  rm -rf "${work:?}"; exit "$rc"' EXIT
BOUNDED_PARENT="$work"
# shellcheck source=scripts/checks/lib/bounded.sh
source scripts/checks/lib/bounded.sh
[ "$BOUNDED_HAVE_WATCHDOG" = 1 ] || { echo "slice0: python3 is required for bounded runs" >&2; exit 2; }
# shellcheck source=scripts/checks/lib/limits.sh
source scripts/checks/lib/limits.sh
gate_limits "${SLICE0_GATE_MEM_GB:-64}" 40000
capped=(bash "$root/scripts/checks/lib/limited_exec.sh" 65536)
# bounded SECS CMD...: CMD under `capped`, through bounded_run (stdin /dev/null; a timeout is
# re-run once with a larger budget; a second timeout writes no output, returns 124 and is reported
# INCOMPLETE, never a pass).
bounded() {
  local secs=$1
  local rc=0
  shift
  bounded_run -i /dev/null "$secs" -- "${capped[@]}" "$@" || rc=$?
  if [ "$rc" != 0 ] && bounded_is_incomplete "$rc"; then
    echo "slice0: INCOMPLETE (timed out twice or lost its runner): $*" >&2
  fi
  return "$rc"
}
if [ "${slice0_lean_only:-0}" != 1 ]; then
  # The build's output is kept and shown on failure: lake prints only "error: build failed" last. A
  # Lean error in the sources (lake_class `failed`) fails the gate; any other failure is a tool's.
  library_rc=0
  bounded_tool -c lake_class -l "$work/lake-build.log" common:library-build \
    bounded 1800 lake build lean-compiler-backend/lcb >"$work/lake-build.log" 2>&1 || library_rc=$?
  record_outcome library build "$library_rc"
  [ "$library_rc" = 0 ] ||
    { tail -n 200 "$work/lake-build.log" >&2; echo "slice0: lake build lcb failed" >&2; exit 1; }
  lcb="$root/.lake/packages/lean-compiler-backend/.lake/build/bin/lcb"
  case "$(uname -s)-$(uname -m)" in
    Linux-x86_64) target=x86_64-linux ;;
    Linux-aarch64) target=aarch64-linux ;;
    Darwin-arm64) target=aarch64-macos ;;
    *) echo "slice0: unsupported host profile $(uname -s)-$(uname -m)" >&2; exit 17 ;;
  esac
  # The time bounds of the emit step (the Lean emitter) and the native step (slice0_native.sh).
  emit_secs=120
  native_secs=300
  # compiled_emitter IMPORTS-SITE SITE RUN-SITE DIR FILE: build FILE's imports (the tool
  # IMPORTS-SITE, `lake setup-file`: Lean reads the header, Lake builds that import closure and
  # nothing else), then elaborate FILE once (the tool SITE), as module `Emitter` under DIR with the
  # package's options (`lake lean` applies `warningAsError`), so its examples and guards are
  # checked once (a Lean error in either fails the gate; any other failure is a tool's). Each step
  # is recorded as a build, `IMPORTS-SITE build RC` and `SITE build RC`, never as a check: a failed
  # one stops the gate before any row with the `fail` flag unset, the record saying why. Then set
  # `compiled` to the command that runs its `main` from that olean (`lean --run` on a file that only
  # imports it), as the tool RUN-SITE: its status is its answer when the emitter reported it
  # (Concrete.CheckAnswer); a status it did not report (Lake's or Lean's own failure, an exception
  # that escaped it) makes the gate INCOMPLETE (bounded_answer_class). Every run of an emitter
  # goes through such a compiled copy, never a fresh elaboration of its source.
  compiled_emitter() {
    local imports_site=$1
    local site=$2
    local run_site=$3
    local dir=$4
    local file=$5
    local rc=0
    mkdir -p "$dir"
    cp "$file" "$dir/Emitter.lean"
    echo 'import Emitter' >"$dir/Run.lean"
    bounded_tool -c lake_class -l "$dir/imports.log" "$imports_site" \
      bounded 1800 lake setup-file "$dir/Emitter.lean" >"$dir/imports.log" 2>&1 || rc=$?
    record_outcome "$imports_site" build "$rc"
    [ "$rc" = 0 ] ||
      { tail -n 200 "$dir/imports.log" >&2; echo "slice0: building the imports of $file failed" >&2; exit 1; }
    bounded_tool -c lake_class -l "$dir/elaborate.log" "$site" \
      bounded 600 lake env lean -DwarningAsError=true --root="$dir" -o "$dir/Emitter.olean" \
      "$dir/Emitter.lean" >"$dir/elaborate.log" 2>&1 || rc=$?
    record_outcome "$site" build "$rc"
    [ "$rc" = 0 ] ||
      { cat "$dir/elaborate.log" >&2; echo "slice0: elaborating $file failed" >&2; exit 1; }
    compiled=(bounded_tool -c bounded_answer_class "$run_site" bounded "$emit_secs" lake env bash -c \
      'LEAN_PATH="$1:$LEAN_PATH" exec lean --run "$1/Run.lean" "${@:2}"' _ "$dir")
  }
  compiled_emitter common:emitter-imports common:emitter common:emitter-run "$work/emitter" \
    scripts/checks/compiler/slice0_bir.lean
  emitter=("${compiled[@]}")
fi

# expected_timeout CMD...: run CMD (a function or command) with its bounded runs logged apart, for
# a control whose expected observation IS a timeout (the diverging body): its INCOMPLETE runs are
# the observation that CMD checks, not an incomplete gate, so the exit trap does not count them.
expected_timeout() {
  local BOUNDED_LOG="$work/expected-timeouts.log"
  "$@"
}

observe() {
  local rc=0
  local mem=${5:-1024}
  local envs=("${@:6}")
  local outcome
  # No file of an earlier observation under OUT survives into this one.
  rm -f -- "$2.status" "$2.stdout" "$2.stderr"
  # The runner itself starts EXE (bounded_run -m): a status is EXE's only when EXE ran.
  (
    for assignment in ${envs[@]+"${envs[@]}"}; do export "${assignment?}"; done
    bounded_run -i /dev/null -m "$mem" -r "$4" "$3" -- "$1"
  ) >"$2.stdout" 2>"$2.stderr" || rc=$?
  if bounded_is_incomplete "$rc"; then outcome=$(bounded_outcome); else outcome=$rc; fi
  if [ "$outcome" = capture-failed ]; then
    # EXE's streams were not delivered whole (bounded_run logged it): no observation, so none of
    # its files is left for a judge, which is then INCOMPLETE (bounded_observed).
    rm -f -- "$2.stdout" "$2.stderr"
    return 0
  fi
  # A status that cannot be written is logged and left absent (bounded_put): INCOMPLETE as above.
  bounded_put "$2.status" "$outcome" || true
}

# judge EXPECTED_DIR OBS_PREFIX: 0 when the observation (OBS_PREFIX.status, .stderr, .stdout, as
# observe writes them) is the expected one: a status the program ended with or `incomplete`, equal
# to EXPECTED_DIR/status, stderr byte for byte, and no stdout; 1 when it differs. Every file it
# reads must be there and both statuses must be a record observe writes (bounded_observed,
# bounded_record; a number is a wait status, 0 to 255 without leading zeros): a missing,
# unreadable or malformed one is INCOMPLETE (exit 3), never a pass or a difference.
judge() {
  local status expected
  local statuses="$bounded_status_ere|incomplete|runner-failed|launch-failed|interrupted"
  bounded_observed "$1/stderr" "$2.stderr" "$2.stdout"
  bounded_record expected "$1/status" "$statuses"
  bounded_record status "$2.status" "$statuses"
  [[ "$status" = incomplete || "$status" =~ ^[0-9]+$ ]] &&
    bounded_compare cmp -s "$1/status" "$2.status" && bounded_compare cmp -s "$1/stderr" "$2.stderr" &&
    [ ! -s "$2.stdout" ]
}

build() {
  local site=$1
  local classify=bounded_tool_class
  local name
  local log
  local rc=0
  shift
  if [ "${1:-}" = -c ]; then classify=$2; shift 2; fi
  name=$1
  log=$2
  shift 2
  bounded_tool -c "$classify" -l "$log" "$site" "$@" >"$log" 2>&1 || rc=$?
  if [ "$classify" = cli_class ]; then
    record_outcome "$name" cli "$(cli_class "$rc" "$log")"
  else
    record_outcome "$name" build "$rc"
  fi
  [ "$rc" = 0 ] || { cat "$log" >&2; echo "slice0: $name: build failed: $*" >&2; exit 1; }
}

cap_out() {
  local LC_ALL=C out
  out=$(head -c 1048577; echo x)
  out=${out%x}
  [ "${#out}" -le 1048576 ] || { echo "slice0: captured output over 1 MiB" >&2; return 1; }
  printf '%s' "$out"
}

test_manifest=${CONCRETE_TEST_MANIFEST:-tests/manifest.tsv}
manifest_rows() {
  local rows emitter_names name
  rows=$(bounded_tool -c bounded_answer_class common:manifest-validator \
    bounded 30 python3 -I "$root/scripts/checks/lib/test_manifest.py" rows "$test_manifest" | cap_out) ||
    { echo "slice0: reading $test_manifest failed" >&2; exit 1; }
  [ -n "$rows" ] || { echo "slice0: no tests listed in $test_manifest" >&2; exit 1; }
  printf '%s\n' "$rows" | awk -F '\t' '$2 ~ /^bir:/ {sub(/^bir:/, "", $2); print $2}' |
    LC_ALL=C sort >"$work/manifest-programs"
  emitter_names=$("${emitter[@]}" list | cap_out) ||
    { echo "slice0: listing emitter programs failed" >&2; exit 1; }
  printf '%s\n' "$emitter_names" | LC_ALL=C sort >"$work/emitter-programs"
  comm -13 "$work/manifest-programs" "$work/emitter-programs" >"$work/programs-without-rows"
  comm -23 "$work/manifest-programs" "$work/emitter-programs" >"$work/rows-without-programs"
  if [ -s "$work/programs-without-rows" ] || [ -s "$work/rows-without-programs" ]; then
    while IFS= read -r name; do
      echo "slice0: program without a manifest row: $name" >&2
    done <"$work/programs-without-rows"
    while IFS= read -r name; do
      echo "slice0: manifest row names no program: $name" >&2
    done <"$work/rows-without-programs"
    exit 1
  fi
  printf '%s\n' "$rows"
}
