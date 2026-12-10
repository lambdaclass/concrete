# shellcheck shell=bash
# Shared machinery of the slice-0 example gates (PROVISIONAL): tests.sh (gates 4, 6, 6a)
# and slice0_artifacts.sh (gates 10, 11, 12). Source it from the repository root, inside the nix
# devshell, with `set -euo pipefail`. It builds the compiler and LCB's command line under the
# gate's limits (lib/limits.sh: an address-space cap of SLICE0_GATE_MEM_GB GiB, default 64; 0 for
# a gate whose executables under test need no cap, slice0_artifacts.sh) and defines:
#   capped (a command prefix, an array): run under a 64 GiB address-space cap of its own, so
#     every build and analysis command is capped whatever the gate's cap;
#   bounded SECS CMD...: CMD under capped and bounded_run (the gates' only time bound);
#   root, work (removed on exit), lcb, target, emitter (the Lean emitter command, an array, run
#     from its once-elaborated olean; compiled_emitter compiles a variant the same way);
#   expected_timeout CMD...: CMD with its bounded runs logged apart (a control expecting a timeout);
#   observe EXE OUT SECS RETRY [MEM_MB [ENV...]]: run EXE under bounded_run (and limited_exec.sh
#     MEM_MB, default 1024) with ENV assignments; OUT.status (exit status, timeout or runner failure),
#     OUT.stdout, OUT.stderr;
#   judge EXPECTED_DIR OBS: the observation OBS.* equals the expectation, byte for byte;
#   build NAME LOG CMD...: run CMD, or print LOG and fail the gate (recorded as step build_step,
#     default `build`; `cli` for a public CLI build, recorded by its class, cli_class);
#   manifest_rows: validated rows, with the bir: inventory checked against the emitter;
#   cap_out: copy stdin to stdout, failing above 1 MiB: every command output a gate captures
#     into a variable goes through it, so no producer can grow the gate's shell (which may run
#     with no address-space cap, see SLICE0_GATE_MEM_GB) without bound.
#   record_outcome NAME STEP VALUE: append one tab-separated record to the file named by
#     CONCRETE_TEST_OUTCOMES (nothing when it is unset), for a caller that classifies a run from
#     statuses the gate controls instead of its output (scripts/checks/compiler/wrong_compiler.lean).
#     The gate records `library build RC` (the build of Concrete), `NAME build RC` for each `build`
#     (a row's native build among them; `NAME cli CLASS` for a public CLI build of a row, CLASS
#     from cli_class: `ok`, `refusal CODE`, `replay-differs`, `tool-failure` or `timeout`; `NAME
#     cli-limit CLASS` for a CLI build that a row expects the compiler to refuse at a limit),
#     `NAME emit RC` for each source or BIR row's emit,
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
# On every exit, the bounded-run summary (recovered and INCOMPLETE runs, whatever a caller did
# with a command's stderr) goes to the gate's stdout before the scratch directory is removed, and a
# gate with an INCOMPLETE run exits 3, whatever its status would have been: INCOMPLETE is never a
# pass, and a failure after a run that timed out (a wrapper such as `build` turns 124 into 1) is
# not a determinate one.
trap 'rc=$?; bounded_summary || true
  if grep -Eqs "^(incomplete|runner-failed)" "${BOUNDED_LOG:-/nonexistent}"; then
    echo "INCOMPLETE: a bounded run timed out twice or lost its runner (gate status $rc); not a pass"; rc=3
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
# The build's output is kept and shown on failure: lake prints only "error: build failed" last.
library_rc=0
bounded 1800 lake build Concrete lean-compiler-backend/lcb >"$work/lake-build.log" 2>&1 || library_rc=$?
record_outcome library build "$library_rc"
[ "$library_rc" = 0 ] ||
  { tail -n 200 "$work/lake-build.log" >&2; echo "slice0: lake build Concrete failed" >&2; exit 1; }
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
# compiled_emitter DIR FILE: elaborate FILE once, as module `Emitter` under DIR with the package's
# options (`lake lean` applies `warningAsError`), so its examples and guards are checked once; then
# set `compiled` to the command that runs its `main` from that olean (`lean --run` on a file that
# only imports it). Every run of an emitter goes through such a compiled copy, never a fresh
# elaboration of its source.
compiled_emitter() {
  local dir=$1
  local file=$2
  mkdir -p "$dir"
  cp "$file" "$dir/Emitter.lean"
  echo 'import Emitter' >"$dir/Run.lean"
  bounded 600 lake env lean -DwarningAsError=true --root="$dir" -o "$dir/Emitter.olean" \
    "$dir/Emitter.lean" >"$dir/elaborate.log" 2>&1 ||
    { cat "$dir/elaborate.log" >&2; echo "slice0: elaborating $file failed" >&2; exit 1; }
  compiled=(bounded "$emit_secs" lake env bash -c \
    'LEAN_PATH="$1:$LEAN_PATH" exec lean --run "$1/Run.lean" "${@:2}"' _ "$dir")
}
compiled_emitter "$work/emitter" scripts/checks/compiler/slice0_bir.lean
emitter=("${compiled[@]}")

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
  bounded_run -i /dev/null -r "$4" "$3" -- env ${envs[@]+"${envs[@]}"} \
    bash "$root/scripts/checks/lib/limited_exec.sh" "$mem" "$1" \
    >"$2.stdout" 2>"$2.stderr" || rc=$?
  if bounded_is_incomplete "$rc"; then
    case "$(tail -n 1 "$BOUNDED_LOG")" in
      "incomplete "*) echo incomplete >"$2.status" ;;
      *) echo runner-failed >"$2.status" ;;
    esac
  else
    echo "$rc" >"$2.status"
  fi
}

judge() {
  local status
  status=$(cat "$2.status") || return 1
  [[ "$status" = incomplete || "$status" =~ ^[0-9]+$ ]] &&
    cmp -s "$1/status" "$2.status" && cmp -s "$1/stderr" "$2.stderr" && [ ! -s "$2.stdout" ]
}

# cli_class RC LOG: the class of a public CLI build that exited RC with its streams in LOG, read
# from the bounded run's outcome and the CLI's first diagnostic line, never from the status alone
# (exit 2 is both a limit and a tool failure, `Refusal.exitCode`):
#   ok              RC 0;
#   timeout         the bounded run did not finish (bounded_is_incomplete);
#   replay-differs  the comparison of a native build's outputs with its pinned replay
#                   (`Native.buildSelection`) refused the build: exit 2 and exactly that diagnostic
#                   line (a difference in the tools' pins is a tool failure);
#   refusal CODE    exit 1 to 4 with a public code other than TOOL-FAILURE: the compiler refuses;
#   tool-failure    anything else: a TOOL-FAILURE diagnostic (a failed link, an unavailable tool),
#                   a status outside 1 to 4 or no coded diagnostic.
cli_class() {
  local rc=$1
  local first code
  if [ "$rc" = 0 ]; then echo ok; return; fi
  if bounded_is_incomplete "$rc"; then echo timeout; return; fi
  first=$(head -n 1 "$2" | cap_out) || { echo tool-failure; return; }
  if [ "$rc" = 2 ] && [[ "$first" =~ ^TOOL-FAILURE:\ incomplete\ \((llvm|lcb)\ native\ build\ differs\ from\ its\ pinned\ replay\)$ ]]; then
    echo replay-differs; return
  fi
  if [[ "$rc" =~ ^[1-4]$ && "$first" =~ ^([A-Z][A-Z0-9]*(-[A-Z0-9]+)*):\ . ]]; then
    code=${BASH_REMATCH[1]}
    if [ "$code" != TOOL-FAILURE ]; then echo "refusal $code"; return; fi
  fi
  echo tool-failure
}

build() {
  local name=$1
  local log=$2
  local rc=0
  shift 2
  "$@" >"$log" 2>&1 || rc=$?
  if [ "${build_step:-build}" = cli ]; then
    record_outcome "$name" cli "$(cli_class "$rc" "$log")"
  else
    record_outcome "$name" "${build_step:-build}" "$rc"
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
  rows=$(bounded 30 python3 -I "$root/scripts/checks/lib/test_manifest.py" rows "$test_manifest" | cap_out) ||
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
