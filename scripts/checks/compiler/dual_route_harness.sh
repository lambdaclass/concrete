#!/usr/bin/env bash
# bounded_tool -l LOG reads LOG only after CMD, which writes it, has finished.
# shellcheck disable=SC2094
# Dual-route native process-run harness (LLVM + LCB, checked + unchecked).
#
# Exercises bound native builds and independent pinned replay verification
# (scripts/checks/lib/slice0_native.sh) across both backends (two-module LLVM
# component.ll + launcher.ll and LCB lcb_body.s + lcb_rt.ssa) and both routes
# (checked discharged admission and unchecked residual-checked lowering):
#   1. Exit-42 execution on checked (CLI + bound/verify) and unchecked routes,
#      verifying that the checked CLI publication contains no unchecked lowering
#      (derived from the reference Admission.check output) and matches the
#      registered checked route (`Driver.build`) emitted independently.
#   2. Two-site overflow fixtures: checked-route refusal, fixed 2-site stage
#      verification, registered-output observation verification (LCB body run by
#      LCB's own evaluator, decoded through the registered trap table, against the
#      Core reference: trap kind, trap-table index, and stderr), and
#      unchecked-route normal exit-134 execution with exact
#      manifest stderr bytes at site 0 and site 1, resolving every source path,
#      manifest filename, and project root from the selected manifest row.
#   3. Link-order reversal controls (LLVM and LCB, exit 42 and trap 134),
#      asserting distinct executable bytes and rejection by pinned replay.
#   4. Object-substitution (silent link-time, on-disk during bound, post-bound),
#      staged-input-mutation, extra-file, and inventory-order controls.
#   5. Termination-reason and judge controls (including a native SIGABRT
#      executable and an abort()-mutated trap launcher).
#   6. Checked-publication negative controls (reviewer's mutation: unchecked
#      lowering behind checked admission, both combined and per-backend).
#   7. Manifest, observation, and fixed-site-count negative controls (20 + 21
#      copied manifest carrying the selected filename through and asserting all
#      six status mismatches, renamed-manifest control with manifest.tsv absent,
#      trap-table index and trap-kind mismatch controls, fixed 2-site count
#      1-site and 3-site controls, and outside-manifest / symlink / traversal /
#      non-con refusals).
#   8. Admission-evidence controls (source_answer and source_bindings): the
#      registered Admitted.discharges equal, in full and in order, the evidence the
#      reference Admission.check tokens imply; structural and payload-only
#      perturbations are refused while operation IDs and trap tables agree.
#
# Every route artifact under test comes from the registered pipeline
# (Concrete/Driver/Registry.lean): checked = `Driver.build` (what the CLI runs),
# unchecked = `Driver.run (production _) .unchecked`.
#
# Run inside `nix develop` from the repository root (with LEAN_NUM_THREADS=2). CI runs it from
# scripts/checks/compiler/tests.sh (its `rows` shard, job "Tests (ARCH, rows)", every native leg), its only
# gate entry point.
set -euo pipefail
# shellcheck source=scripts/checks/lib/gate_env.sh
source "$(dirname "${BASH_SOURCE[0]}")/../lib/gate_env.sh" || exit 2
caller_pwd=$(pwd -P)
root=$(cd -- "$(dirname "${BASH_SOURCE[0]}")/../../.." && pwd -P)

manifest=${CONCRETE_TEST_MANIFEST:-"$root/tests/manifest.tsv"}
[[ "$manifest" = /* ]] || manifest="$caller_pwd/$manifest"
if [ -n "${CONCRETE_DUAL_ROUTE_CLI:-}" ] && [[ "$CONCRETE_DUAL_ROUTE_CLI" != /* ]]; then
  CONCRETE_DUAL_ROUTE_CLI="$caller_pwd/$CONCRETE_DUAL_ROUTE_CLI"
fi
cd -- "$root"

work=$(mktemp -d)
# The harness's verdict: exit 0, every check passed; exit 1, a check failed, and each failed
# check's label (`no`) is a line of the file CONCRETE_DUAL_ROUTE_FAILURES names, when set (a
# caller's structured record: tests.sh reads it, bounded_nested_class); exit 3, INCOMPLETE. An
# exit 1 with no failed check (a command that failed under `set -e` outside every check, a setup
# step that is not a check) is no verdict: the EXIT trap makes it 3. The variable is not passed on
# to the harness's own nested runs, which report through their exit status and output.
failures_file=${CONCRETE_DUAL_ROUTE_FAILURES:-}
unset CONCRETE_DUAL_ROUTE_FAILURES
fail=0
trap 'rc=$?; bounded_summary >&"${BOUNDED_STDOUT:-1}" || true
  if declare -F bounded_incomplete >/dev/null && bounded_incomplete; then
    echo "INCOMPLETE: a bounded run timed out twice or lost its runner, or a tool failed (status $rc); not a pass" >&"${BOUNDED_STDOUT:-1}"; rc=3
  elif [ "$rc" = 1 ] && [ "$fail" = 0 ]; then
    echo "INCOMPLETE: exited 1 with no failed check (a command failed outside every check); not a pass and not a failed check" >&"${BOUNDED_STDOUT:-1}"; rc=3
  fi
  rm -rf "${work:?}"; exit "$rc"' EXIT

BOUNDED_PARENT="$work"
# shellcheck source=scripts/checks/lib/bounded.sh
source "$root/scripts/checks/lib/bounded.sh"
[ "$BOUNDED_HAVE_WATCHDOG" = 1 ] || { echo "dual_route_harness: python3 is required" >&2; exit 2; }
# The classifiers of bounded_tool (cli_class, lake_class, native_class).
# shellcheck source=scripts/checks/lib/slice0_sources.sh
source "$root/scripts/checks/lib/slice0_sources.sh"
gate_limits "${SLICE0_GATE_MEM_GB:-64}" 40000

# shellcheck source=scripts/checks/lib/slice0_dual_route.sh
source "$root/scripts/checks/lib/slice0_dual_route.sh"
dual_route_init "$root" "$work"

# nested_harness SECS CMD...: this harness run again as a control (CMD, under dual_route_bounded),
# with the caller's assignments in its environment: its status is returned (1, its checks failed),
# and its INCOMPLETE (3), a failure to set up (2) or any other status makes this run INCOMPLETE.
nested_harness() {
  bounded_tool -c bounded_gate_class dual:nested-harness dual_route_bounded "$@"
}

pass=0
ok() { echo "  ok   $1"; pass=$((pass + 1)); }
no() {
  echo "  FAIL $1"
  fail=$((fail + 1))
  local label=${1//$'\n'/ }
  [ -z "$failures_file" ] || printf '%s\n' "${label//$'\t'/ }" >>"$failures_file"
}

# Resolve every program path, project root, and expectation from the same
# selected manifest row before compiling anything, refusing sources outside it.
mkdir -p "$work/expect"
for row_spec in \
    "source_answer|exit" \
    "source_bindings|exit" \
    "source_two_site_first_trap|trap" \
    "source_two_site_second_trap|trap"; do
  IFS='|' read -r test_id expect_kind <<<"$row_spec"
  # A refusal is the manifest validator's reported answer 1 (its tool failures exit 3 at
  # dual:manifest-validator) or the row's own containment check: this harness's failed check.
  if ! dual_route_load_con_row "$test_id" "$work/expect/$test_id" "$manifest" "$expect_kind"; then
    echo "dual_route_harness: refused manifest row '$test_id' in $manifest" >&2
    no "manifest row $test_id refused"
    exit 1
  fi
done

answer_rel=$(cat "$work/expect/source_answer/rel_path")
answer_src=$(cat "$work/expect/source_answer/source_path")
answer_root=$(cat "$work/expect/source_answer/project_root")
manifest_tests_dir=$(cat "$work/expect/source_answer/tests_dir")
manifest_name=$(cat "$work/expect/source_answer/manifest_name")

first_rel=$(cat "$work/expect/source_two_site_first_trap/rel_path")
first_src=$(cat "$work/expect/source_two_site_first_trap/source_path")
first_root=$(cat "$work/expect/source_two_site_first_trap/project_root")
first_manifest_name=$(cat "$work/expect/source_two_site_first_trap/manifest_name")

bindings_rel=$(cat "$work/expect/source_bindings/rel_path")
bindings_src=$(cat "$work/expect/source_bindings/source_path")
bindings_root=$(cat "$work/expect/source_bindings/project_root")
bindings_manifest_name=$(cat "$work/expect/source_bindings/manifest_name")

second_rel=$(cat "$work/expect/source_two_site_second_trap/rel_path")
second_src=$(cat "$work/expect/source_two_site_second_trap/source_path")
second_root=$(cat "$work/expect/source_two_site_second_trap/project_root")
second_manifest_name=$(cat "$work/expect/source_two_site_second_trap/manifest_name")

if [ "$first_root" != "$answer_root" ] || [ "$second_root" != "$answer_root" ] ||
    [ "$bindings_root" != "$answer_root" ] || [ "$bindings_manifest_name" != "$manifest_name" ] ||
    [ "$first_manifest_name" != "$manifest_name" ] || [ "$second_manifest_name" != "$manifest_name" ]; then
  echo "dual_route_harness: selected manifest rows resolved to inconsistent project roots or filenames" >&2
  exit 1
fi
ok "manifest rows: resolved con: sources and expectations inside $manifest_tests_dir/$manifest_name"

# Every tool runs through bounded_tool (lib/bounded.sh) at a registered site
# (scripts/checks/compiler/wrong_compiler.lean, `toolSites`): its failure as a tool (Lake or Lean
# without a source error, the linker, a missing CLI, a nested harness's INCOMPLETE) makes this run
# INCOMPLETE (exit 3), never a failed check. setup_failed LOG WHAT: a setup step failed with the
# sources' own error (a Lean error at a source position, or a helper's reported answer): a failed
# check, recorded (`no`).
setup_failed() {
  tail -n 200 "$1" >&2
  no "setup: $2 failed"
  exit 1
}

# Ensure the Lean library, public CLI, and LCB tool are built.
bounded_tool -c lake_class -l "$work/lake-build.log" dual:library-build \
  dual_route_bounded 1800 lake build Concrete concrete lean-compiler-backend/lcb \
  >"$work/lake-build.log" 2>&1 || setup_failed "$work/lake-build.log" "lake build"
dual_route_compile_emitter 2>"$work/emitter.log" ||
  setup_failed "$work/emitter.log" "elaborating the dual-route emitter"

# The catalog projection writes the expected receipt to its own output file, so Lake's or Lean's
# stdout never becomes receipt bytes.
receipt_lean=scripts/checks/compiler/runtime_premises.lean
rm -f -- "$DUAL_ROUTE_RUNTIME_PREMISES"
if ! bounded_tool -c bounded_answer_class -l "$work/runtime-premises.log" dual:runtime-receipt \
    dual_route_bounded "$DUAL_ROUTE_EMIT_SECS" lake lean "$receipt_lean" -- --run "$receipt_lean" \
    "$DUAL_ROUTE_RUNTIME_PREMISES" >"$work/runtime-premises.log" 2>&1; then
  setup_failed "$work/runtime-premises.log" "writing the expected runtime receipt"
fi
if [ ! -s "$DUAL_ROUTE_RUNTIME_PREMISES" ]; then
  cat "$work/runtime-premises.log" >&2
  echo "dual_route_harness: the expected runtime receipt is missing or empty" >&2
  exit 1
fi

# Emit checked and unchecked bound inputs in a single Lean startup from the
# manifest-resolved source paths.
batch_spec="$work/emit-batch.tsv"
cat >"$batch_spec" <<EOF
checked	$answer_rel	$answer_src	$work/stage/answer-checked	$DUAL_ROUTE_TARGET	both	0
unchecked	$answer_rel	$answer_src	$work/stage/answer-unchecked	$DUAL_ROUTE_TARGET	both	0
checked	$first_rel	$first_src	$work/stage/first-checked	$DUAL_ROUTE_TARGET	both	1
checked	$second_rel	$second_src	$work/stage/second-checked	$DUAL_ROUTE_TARGET	both	1
unchecked	$first_rel	$first_src	$work/stage/first-unchecked	$DUAL_ROUTE_TARGET	both	0
unchecked	$second_rel	$second_src	$work/stage/second-unchecked	$DUAL_ROUTE_TARGET	both	0
EOF
emit_batch_rc=0
dual_route_emit_batch "$batch_spec" >"$work/emit-batch.stdout" 2>"$work/emit-batch.stderr" || emit_batch_rc=$?
emit_batch_refusals=$(grep -c '^CORE-CHECK: ' "$work/emit-batch.stderr" || true)
if [ "$emit_batch_rc" = 0 ] && [ "$emit_batch_refusals" = 2 ]; then
  ok "emit batch: checked answer, checked two-site CORE-CHECK refusals, and unchecked dual-route inputs"
else
  dual_route_show "emit batch stdout" "$work/emit-batch.stdout"
  dual_route_show "emit batch stderr" "$work/emit-batch.stderr"
  no "emit batch: status $emit_batch_rc (expected 0), $emit_batch_refusals CORE-CHECK refusal(s) (expected 2)"
  echo "dual_route_harness: PASS=$pass FAIL=$fail"
  exit 1
fi
[ ! -e "$work/stage/first-checked" ] && [ ! -e "$work/stage/second-checked" ] &&
  ok "checked emission created no staging directory for refused two-site fixtures" ||
  no "checked emission left output for refused two-site fixtures"

# --- 1. Checked + Unchecked exit matrix (LLVM + LCB) ---
format_term() {
  local prefix=$1
  printf 'reason=%s status=%s signal=%s' \
    "$(cat "$prefix.reason" 2>/dev/null || echo missing)" \
    "$(cat "$prefix.status" 2>/dev/null || echo missing)" \
    "$(cat "$prefix.signal" 2>/dev/null || echo missing)"
}

format_expect() {
  local dir=$1
  printf 'reason=%s status=%s signal=%s' \
    "$(cat "$dir/reason" 2>/dev/null || echo missing)" \
    "$(cat "$dir/status" 2>/dev/null || echo missing)" \
    "$(cat "$dir/signal" 2>/dev/null || echo missing)"
}

run_and_check_stage() {
  local label=$1
  local stage=$2
  local expect_dir=$3
  local obs_dir=$4
  local backend
  mkdir -p "$obs_dir"
  if ! dual_route_build_and_verify "$stage" both "$obs_dir/build"; then
    no "$label: bound build or pinned replay verification failed"
    return 1
  fi
  for backend in llvm lcb; do
    dual_route_observe "$stage/$backend.exe" "$obs_dir/$backend"
    if dual_route_judge "$expect_dir" "$obs_dir/$backend"; then
      ok "$label [$backend]: verified replay and normal exit $(cat "$obs_dir/$backend.status")"
    else
      no "$label [$backend]: got $(format_term "$obs_dir/$backend"), expected $(format_expect "$expect_dir")"
    fi
  done
}

# Public CLI checked route for source_answer from the selected manifest's project root.
cli_answer="$work/cli/answer"
# native_trace_check [DIR SOURCE]: a published build directory (default: the CLI's answer build)
# against the build of SOURCE (default: the answer's source): its inventories, the files on disk
# and its traces (native_trace_check.lean), its status read only as the answer it reported.
native_trace_check() {
  bounded_tool -c bounded_answer_class dual:native-trace-check \
    dual_route_bounded "$DUAL_ROUTE_EMIT_SECS" lake env bash -c \
    'cd "$1" && shift && exec lean --run "$@"' _ "$answer_root" \
    "$root/scripts/checks/compiler/native_trace_check.lean" "${1:-$cli_answer}" "${2:-$answer_rel}"
}
mkdir -p "$work/cli"
# The public CLI's build is classed as the gates class it (cli_class): its refusal is a failed
# check; any other failure (a failed link, a missing CLI) is a tool's, INCOMPLETE.
if (cd -- "$answer_root" &&
    bounded_tool -c cli_class -l "$work/cli/answer.stderr" dual:cli-answer \
      dual_route_bounded "$DUAL_ROUTE_NATIVE_SECS" \
      "$DUAL_ROUTE_CLI" build "$answer_rel" -o "$cli_answer") \
    >"$work/cli/answer.stdout" 2>"$work/cli/answer.stderr"; then
  # Each condition is checked and reported on its own, with the captured evidence, so a failing
  # log names its cause. The CLI reports the language-rules version after the Lean runner accepts replay.
  cli_answer_ok=1
  if ! has_match -Fx 'language-rules version 0.1' <"$work/cli/answer.stdout"; then
    dual_route_show "CLI checked answer stdout" "$work/cli/answer.stdout"
    no "CLI checked answer: stdout lacks the line 'language-rules version 0.1'"
    cli_answer_ok=0
  fi
  if [ -s "$work/cli/answer.stderr" ]; then
    dual_route_show "CLI checked answer stderr" "$work/cli/answer.stderr"
    no "CLI checked answer: concrete build exited 0 but wrote to stderr"
    cli_answer_ok=0
  fi
  if ! dual_route_check_inventory "$cli_answer" both 2>"$work/cli/answer.inventory.log"; then
    dual_route_show "CLI checked answer inventory check" "$work/cli/answer.inventory.log"
    no "CLI checked answer: published inventory or runtime receipt check failed"
    cli_answer_ok=0
  fi
  if ! native_trace_check; then
    no "CLI checked answer: published native traces failed validation"
    cli_answer_ok=0
  fi
  # The trace check answers only when its check ran (Concrete.CheckAnswer): with the policy file
  # it reads unavailable, its exception is a tool failure (exit 3 and the site's `tool-failed`
  # record, here in a log of the control's own), never a failed validation.
  trace_rc=0
  (
    BOUNDED_GATE_LOG="$work/cli/trace-exception.log"
    : >"$BOUNDED_GATE_LOG"
    CONCRETE_NATIVE_POLICY="$work/cli/absent-policy.toml" native_trace_check
  ) >"$work/cli/trace-exception.out" 2>&1 || trace_rc=$?
  if [ "$trace_rc" = 3 ] && has_match -E '^tool-failed dual:native-trace-check tool-failure ' <"$work/cli/trace-exception.log"; then
    ok "native trace check: an unreadable policy file is a tool failure, not a failed validation"
  else
    dual_route_show "native trace check with an absent policy" "$work/cli/trace-exception.out"
    # A status that is no answer (0 or 1) is a tool's failure: the harness gives none either.
    case "$trace_rc" in
      0 | 1) no "native trace check: an unreadable policy file gave status $trace_rc, not a tool failure" ;;
      *) cat "$work/cli/trace-exception.log" >>"$BOUNDED_GATE_LOG"; exit "$trace_rc" ;;
    esac
  fi
  # An absent published file is a failed check; one that cannot be read is a tool failure. Both
  # helpers that read a published directory are given one behind a symbolic link to itself.
  ln -s -- loop "$work/cli/loop"
  for reader in native-trace-check emitter-run; do
    reader_rc=0
    (
      BOUNDED_GATE_LOG="$work/cli/loop-$reader.log"
      : >"$BOUNDED_GATE_LOG"
      case "$reader" in
        native-trace-check) native_trace_check "$work/cli/loop" "$answer_rel" ;;
        emitter-run) dual_route_verify_checked "$answer_rel" "$answer_src" "$work/cli/loop" both ;;
      esac
    ) >"$work/cli/loop-$reader.out" 2>&1 || reader_rc=$?
    if [ "$reader_rc" = 3 ] && has_match -E "^tool-failed dual:$reader tool-failure " <"$work/cli/loop-$reader.log"; then
      ok "$reader: a published file that cannot be read is a tool failure, not a failed check"
    else
      dual_route_show "$reader on an unreadable directory" "$work/cli/loop-$reader.out"
      # A status that is no answer (0 or 1) is a tool's failure: the harness gives none either.
      case "$reader_rc" in
        0 | 1) no "$reader: an unreadable published file gave status $reader_rc, not a tool failure" ;;
        *) cat "$work/cli/loop-$reader.log" >>"$BOUNDED_GATE_LOG"; exit "$reader_rc" ;;
      esac
    fi
  done
  # The trace check binds the directory to the files on disk and to the source it is given (both
  # accepted on 1ccd0d32): a copy of the answer build with one executable replaced, and the answer
  # build checked against another program's source, are each the check's failed verdict (answer 1).
  # So is the compiler's refusal of the source, which the check names with the refusal (ISS-0195).
  cp -R -- "$cli_answer" "$work/cli/tampered"
  printf '#!/bin/sh\nexit 77\n' >"$work/cli/tampered/llvm.exe"
  other_rel="$(dirname -- "$answer_rel")/bindings.con"
  for trace_control in tampered other-source refused-source; do
    trace_rc=0
    (
      BOUNDED_GATE_LOG="$work/cli/trace-$trace_control.log"
      : >"$BOUNDED_GATE_LOG"
      case "$trace_control" in
        tampered) native_trace_check "$work/cli/tampered" "$answer_rel" ;;
        other-source) native_trace_check "$cli_answer" "$other_rel" ;;
        refused-source) native_trace_check "$cli_answer" "$first_rel" ;;
      esac
    ) >"$work/cli/trace-$trace_control.out" 2>&1 || trace_rc=$?
    if [ "$trace_rc" = 1 ] && { [ "$trace_control" != refused-source ] ||
        has_match -F "the compiler refuses $first_rel: CORE-CHECK: " <"$work/cli/trace-$trace_control.out"; }; then
      ok "native trace check: refuses the $trace_control directory"
    else
      dual_route_show "native trace check, $trace_control" "$work/cli/trace-$trace_control.out"
      no "native trace check: the $trace_control directory gave status $trace_rc, not a failed check"
    fi
  done
  # The observer records only a run of an executable it started: an absent one never ran, a tool
  # failure (exit 3 and the observer's `tool-failed` record, here in a log of the control's own)
  # that leaves no observation for a judge to compare.
  observe_rc=0
  (
    BOUNDED_GATE_LOG="$work/cli/observe-absent.log"
    : >"$BOUNDED_GATE_LOG"
    dual_route_observe "$work/cli/absent.exe" "$work/cli/observe-absent"
  ) >"$work/cli/observe-absent.out" 2>&1 || observe_rc=$?
  if [ "$observe_rc" = 3 ] && has_match -E '^tool-failed dual:observe tool-failure ' <"$work/cli/observe-absent.log" &&
      [ ! -e "$work/cli/observe-absent.reason" ]; then
    ok "observer: an absent executable is a tool failure, not an observation"
  else
    dual_route_show "observer on an absent executable" "$work/cli/observe-absent.out"
    no "observer: an absent executable gave status $observe_rc, not a tool failure"
  fi
  # The observer classes the raw wait status (bounded_exec.py's `termination`): a SIGKILL it did not
  # send (here the program's own `kill -KILL`, which the observer sees exactly as one from the host)
  # and exit 127 of a program started through an interpreter (here /bin/sh, as a missing shared
  # library makes the dynamic loader exit 127) are not the program's own end: a tool failure, no
  # observation. SIGABRT, which a program raises itself, is its observation `signal 6`.
  printf '#!/bin/sh\nkill -KILL $$\n' >"$work/cli/killed.exe"
  printf '#!/bin/sh\nexit 127\n' >"$work/cli/loader127.exe"
  printf '#!/bin/sh\nkill -ABRT $$\n' >"$work/cli/aborts.exe"
  chmod +x "$work/cli/killed.exe" "$work/cli/loader127.exe" "$work/cli/aborts.exe"
  for unowned in killed loader127; do
    observe_rc=0
    (
      BOUNDED_GATE_LOG="$work/cli/observe-$unowned.log"
      : >"$BOUNDED_GATE_LOG"
      dual_route_observe "$work/cli/$unowned.exe" "$work/cli/observe-$unowned"
    ) >"$work/cli/observe-$unowned.out" 2>&1 || observe_rc=$?
    if [ "$observe_rc" = 3 ] && has_match -E '^tool-failed dual:observe tool-failure ' <"$work/cli/observe-$unowned.log" &&
        [ ! -e "$work/cli/observe-$unowned.reason" ]; then
      ok "observer: $unowned.exe's end is not its own: a tool failure, not an observation"
    else
      dual_route_show "observer on $unowned.exe" "$work/cli/observe-$unowned.out"
      no "observer: $unowned.exe gave status $observe_rc, not a tool failure"
    fi
  done
  dual_route_observe "$work/cli/aborts.exe" "$work/cli/observe-aborts"
  if [ "$(cat "$work/cli/observe-aborts.reason")" = signal ] && [ "$(cat "$work/cli/observe-aborts.signal")" = 6 ]; then
    ok "observer: a program's own SIGABRT is its observation (signal 6)"
  else
    no "observer: a program's own SIGABRT gave $(format_term "$work/cli/observe-aborts")"
  fi
  if [ "$cli_answer_ok" = 1 ]; then
    for backend in llvm lcb; do
      dual_route_observe "$cli_answer/$backend.exe" "$work/cli/answer-$backend"
      if dual_route_judge "$work/expect/source_answer" "$work/cli/answer-$backend"; then
        ok "CLI checked answer [$backend]: normal exit $(cat "$work/cli/answer-$backend.status")"
      else
        no "CLI checked answer [$backend]: got $(format_term "$work/cli/answer-$backend"), expected $(format_expect "$work/expect/source_answer")"
      fi
    done
  fi
else
  dual_route_show "CLI checked answer stdout" "$work/cli/answer.stdout"
  dual_route_show "CLI checked answer stderr" "$work/cli/answer.stderr"
  no "CLI checked answer: concrete build failed"
fi

# Verify what the public CLI actually published, the fixed two-site expectations
# on both designated two-site fixtures, and the registered-output observations against
# every manifest expectation (including trap kind and trap-table index) in a single Lean
# startup, plus derive control inputs when controls are enabled.
ops_spec="$work/verify-ops.tsv"
ops_results="$work/verify-ops.results"
: >"$ops_spec"
if [ -d "$cli_answer" ]; then
  printf 'sep-answer\tverify-separation\t%s\t%s\t%s\t%s\t%s\n' \
    "$answer_rel" "$answer_src" "$cli_answer" "$work/stage/answer-unchecked" "$DUAL_ROUTE_TARGET" >>"$ops_spec"
fi
cat >>"$ops_spec" <<EOF
chk-answer	verify-checked	$answer_rel	$answer_src	$work/stage/answer-checked	$DUAL_ROUTE_TARGET	both
unchk-first	verify-unchecked	$first_rel	$first_src	$work/stage/first-unchecked	$DUAL_ROUTE_TARGET	both	2
unchk-second	verify-unchecked	$second_rel	$second_src	$work/stage/second-unchecked	$DUAL_ROUTE_TARGET	both	2
obs-checked-answer	verify-observation	checked	$answer_rel	$answer_src	$work/expect/source_answer	$DUAL_ROUTE_TARGET
obs-unchecked-answer	verify-observation	unchecked	$answer_rel	$answer_src	$work/expect/source_answer	$DUAL_ROUTE_TARGET
obs-unchecked-first	verify-observation	unchecked	$first_rel	$first_src	$work/expect/source_two_site_first_trap	$DUAL_ROUTE_TARGET
obs-unchecked-second	verify-observation	unchecked	$second_rel	$second_src	$work/expect/source_two_site_second_trap	$DUAL_ROUTE_TARGET
EOF
if [ "${CONCRETE_DUAL_ROUTE_SKIP_CONTROLS:-0}" = 0 ]; then
  cat >>"$ops_spec" <<EOF
site-line-second0	site-line	$second_rel	$second_src	0	$work/second-site0.line	$DUAL_ROUTE_TARGET
emit-sigabrt	emit-sigabrt	$work/expect/source_two_site_first_trap/stderr	$work/ctl/sigabrt-exe
ctl-bir-checked-answer	control-bir-oracle	checked	$answer_rel	$answer_src	$work/expect/source_answer	$DUAL_ROUTE_TARGET
ctl-bir-unchecked-second	control-bir-oracle	unchecked	$second_rel	$second_src	$work/expect/source_two_site_second_trap	$DUAL_ROUTE_TARGET
ctl-admission-evidence	control-admission-evidence	$answer_rel	$answer_src	$DUAL_ROUTE_TARGET
ctl-admission-evidence-bindings	control-admission-evidence	$bindings_rel	$bindings_src	$DUAL_ROUTE_TARGET
EOF
fi

ops_rc=0
dual_route_ops_batch "$ops_spec" "$ops_results" >"$work/verify-ops.stdout" 2>"$work/verify-ops.stderr" || ops_rc=$?
if [ "$ops_rc" -ne 0 ] && [ -s "$work/verify-ops.stderr" ]; then
  cat "$work/verify-ops.stderr" >&2 || true
fi

op_rc() {
  local tag=$1
  local val=""
  if [ ! -f "$ops_results" ] || bounded_is_incomplete "$ops_rc"; then
    printf '%s\n' missing
    return 0
  fi
  val=$(awk -F '\t' -v t="$tag" '$1 == t { print $2; found=1; exit } END { if (!found) print "missing" }' "$ops_results")
  printf '%s\n' "$val"
}

sep_answer_rc=$(op_rc sep-answer)
chk_answer_rc=$(op_rc chk-answer)
if [ "$sep_answer_rc" = 0 ] && [ "$chk_answer_rc" = 0 ]; then
  ok "CLI checked publication: admitted discharge verified on all four published inputs (no unchecked lowering) and separated from unchecked route"
else
  echo "dual_route_harness: CLI publication separation rc=$sep_answer_rc, checked stage discharge rc=$chk_answer_rc" >&2
  no "CLI checked publication or stage discharge verification failed"
fi

for site_spec in \
    "unchk-first|source_two_site_first_trap" \
    "unchk-second|source_two_site_second_trap"; do
  IFS='|' read -r op_tag test_id <<<"$site_spec"
  rc_val=$(op_rc "$op_tag")
  if [ "$rc_val" = 0 ]; then
    ok "two-site unchecked stage ($test_id): fixed 2-site table verified on the registered trap tables, LLVM, and LCB"
  else
    no "two-site unchecked stage ($test_id): fixed 2-site verification failed (rc=$rc_val)"
  fi
done

for obs_spec in \
    "obs-checked-answer|checked source_answer" \
    "obs-unchecked-answer|unchecked source_answer" \
    "obs-unchecked-first|unchecked source_two_site_first_trap" \
    "obs-unchecked-second|unchecked source_two_site_second_trap"; do
  IFS='|' read -r op_tag obs_label <<<"$obs_spec"
  rc_val=$(op_rc "$op_tag")
  if [ "$rc_val" = 0 ]; then
    ok "registered observation ($obs_label): matches manifest expectation (kind, index, status, stderr)"
  else
    no "registered observation ($obs_label): expectation mismatch (rc=$rc_val)"
  fi
done

if [ "${CONCRETE_DUAL_ROUTE_SKIP_CONTROLS:-0}" = 0 ]; then
  for op_tag in site-line-second0 emit-sigabrt; do
    rc_val=$(op_rc "$op_tag")
    [ "$rc_val" = 0 ] || no "control helper op $op_tag failed (rc=$rc_val)"
  done
  for bir_ctl in "ctl-bir-checked-answer|checked source_answer" "ctl-bir-unchecked-second|unchecked source_two_site_second_trap"; do
    IFS='|' read -r op_tag bir_label <<<"$bir_ctl"
    rc_val=$(op_rc "$op_tag")
    if [ "$rc_val" = 0 ]; then
      ok "BIR oracle control ($bir_label): another LCB word, carrier literal or trap slot is refused"
    else
      no "BIR oracle control ($bir_label): unexpected result (rc=$rc_val)"
    fi
  done
  for adm_ctl in "ctl-admission-evidence|source_answer, literal operands" "ctl-admission-evidence-bindings|source_bindings, local operands"; do
    IFS='|' read -r op_tag adm_label <<<"$adm_ctl"
    rc_val=$(op_rc "$op_tag")
    if [ "$rc_val" = 0 ]; then
      ok "admission-evidence control ($adm_label): the full Admitted.discharges equal the Admission.check expectation; dropped, renamed, duplicated, rekeyed, other-obligation, swapped-operand and other-operand evidence refused while operation IDs, trap kind and the checked trap tables agree; the unchecked trap table carries the source identities, and a shared evidence-key or operation-ID regression in admission and unchecked lowering is refused by both checks"
    else
      no "admission-evidence control ($adm_label): unexpected result (rc=$rc_val)"
    fi
  done
fi

run_and_check_stage "checked answer" "$work/stage/answer-checked" \
  "$work/expect/source_answer" "$work/obs/answer-checked"
run_and_check_stage "unchecked answer" "$work/stage/answer-unchecked" \
  "$work/expect/source_answer" "$work/obs/answer-unchecked"

# --- 2. Two-site overflow fixtures: checked refusal + unchecked trap-134 ---
check_cli_checked_refusal() {
  local label=$1
  local project_root=$2
  local rel_path=$3
  local out_dir="$work/cli/$label-out"
  local rc=0
  (cd -- "$project_root" &&
    bounded_tool -c cli_class -l "$work/cli/$label.stderr" dual:cli-refusal \
      dual_route_bounded "$DUAL_ROUTE_NATIVE_SECS" \
      "$DUAL_ROUTE_CLI" build "$rel_path" -o "$out_dir") \
    >"$work/cli/$label.stdout" 2>"$work/cli/$label.stderr" || rc=$?
  if [ "$rc" = 1 ] && [ ! -s "$work/cli/$label.stdout" ] &&
      has_match -E '^CORE-CHECK: ' <"$work/cli/$label.stderr" &&
      [ ! -e "$out_dir" ] && [ ! -L "$out_dir" ]; then
    ok "CLI checked $label: refused with CORE-CHECK (exit 1, no output)"
  else
    dual_route_show "CLI checked $label stdout" "$work/cli/$label.stdout"
    dual_route_show "CLI checked $label stderr" "$work/cli/$label.stderr"
    if [ -e "$out_dir" ] || [ -L "$out_dir" ]; then
      echo "dual_route_harness: refused build left $out_dir" >&2
    fi
    no "CLI checked $label: expected exit 1 CORE-CHECK without output, got status $rc"
  fi
}

check_cli_checked_refusal two-site-first "$first_root" "$first_rel"
check_cli_checked_refusal two-site-second "$second_root" "$second_rel"

for pair in \
    "first-unchecked|source_two_site_first_trap|two-site first trap (site 0)" \
    "second-unchecked|source_two_site_second_trap|two-site second trap (site 1)"; do
  IFS='|' read -r stage_key test_id label <<<"$pair"
  stage="$work/stage/$stage_key"
  run_and_check_stage "unchecked $label" "$stage" \
    "$work/expect/$test_id" "$work/obs/$stage_key"
done

# Cross-check that site 0 and site 1 observations do not accept each other.
if ! dual_route_judge "$work/expect/source_two_site_second_trap" "$work/obs/first-unchecked/llvm" &&
    ! dual_route_judge "$work/expect/source_two_site_first_trap" "$work/obs/second-unchecked/lcb"; then
  ok "two-site distinction: site 0 and site 1 exact stderr bytes are mutually rejected"
else
  no "two-site distinction: site 0 and site 1 expectations were not distinct"
fi

if [ "${CONCRETE_DUAL_ROUTE_SKIP_CONTROLS:-0}" = 1 ]; then
  echo "dual_route_harness: PASS=$pass FAIL=$fail"
  [ "$fail" -eq 0 ]
  exit $?
fi

answer_expect_status=$(cat "$work/expect/source_answer/status")

check_six_status_mismatches() {
  local stdout_file=$1
  local expected_status=$2
  local actual_status=$3
  local label
  for label in \
      "CLI checked answer [llvm]" \
      "CLI checked answer [lcb]" \
      "checked answer [llvm]" \
      "checked answer [lcb]" \
      "unchecked answer [llvm]" \
      "unchecked answer [lcb]"; do
    has_match -F "FAIL $label: got reason=exit status=$actual_status signal=none, expected reason=exit status=$expected_status signal=none" <"$stdout_file" || return 1
  done
}

run_copied_manifest_20_21_control() {
  local ctl_20_21="$work/ctl/manifest-20-plus-21"
  local rc_20_21=0
  local omission_ok=1
  local omitted
  mkdir -p "$ctl_20_21/project"
  cp -R -- "$manifest_tests_dir" "$ctl_20_21/project/tests"
  printf 'fn main() -> u8 { return 20 + 21; }\n' >"$ctl_20_21/project/$answer_rel"
  if ! bounded_compare cmp -s "$answer_src" "$ctl_20_21/project/$answer_rel"; then
    CONCRETE_TEST_MANIFEST="$ctl_20_21/project/tests/$manifest_name" \
      CONCRETE_DUAL_ROUTE_SKIP_CONTROLS=1 \
      nested_harness "$DUAL_ROUTE_NATIVE_SECS" \
      bash "$root/scripts/checks/compiler/dual_route_harness.sh" \
      >"$ctl_20_21/harness.stdout" 2>"$ctl_20_21/harness.stderr" || rc_20_21=$?
    if [ "$rc_20_21" -ne 0 ] &&
        check_six_status_mismatches "$ctl_20_21/harness.stdout" "$answer_expect_status" 41 &&
        has_match -F 'FAIL registered observation (checked source_answer): expectation mismatch (rc=10)' <"$ctl_20_21/harness.stdout" &&
        has_match -F 'FAIL registered observation (unchecked source_answer): expectation mismatch (rc=10)' <"$ctl_20_21/harness.stdout"; then
      for omitted in \
          "CLI checked answer [llvm]" \
          "CLI checked answer [lcb]" \
          "checked answer [llvm]" \
          "checked answer [lcb]" \
          "unchecked answer [llvm]" \
          "unchecked answer [lcb]"; do
        grep -Fv -- "FAIL $omitted:" "$ctl_20_21/harness.stdout" >"$ctl_20_21/omitted.stdout" || true
        if check_six_status_mismatches "$ctl_20_21/omitted.stdout" "$answer_expect_status" 41; then
          no "manifest control (20 + 21 in copied manifest '$manifest_name'): status-mismatch checker accepted omission of '$omitted'"
          omission_ok=0
        fi
      done
      if [ "$omission_ok" = 1 ]; then
        ok "manifest control (20 + 21 in copied manifest '$manifest_name'): full harness runs copied source (status 41) and fails expectation $answer_expect_status across all six CLI/stage executions"
      fi
    else
      cat "$ctl_20_21/harness.stdout" >&2 || true
      cat "$ctl_20_21/harness.stderr" >&2 || true
      no "manifest control (20 + 21 in copied manifest '$manifest_name'): unexpected result (rc=$rc_20_21)"
    fi
  else
    no "manifest control (20 + 21): mutation did not change $answer_rel"
  fi
}

if [ "${CONCRETE_DUAL_ROUTE_SKIP_CONTROLS:-0}" = only-copied-manifest ]; then
  run_copied_manifest_20_21_control
  echo "dual_route_harness: PASS=$pass FAIL=$fail"
  [ "$fail" -eq 0 ]
  exit $?
fi

# --- 3. Link-order reversal controls (LLVM + LCB, exit 42 and trap 134) ---
copy_stage_inputs() {
  local src=$1
  local dst=$2
  local backend=$3
  mkdir -p "$dst"
  if [ "$backend" != lcb ]; then
    cp -- "$src/component.ll" "$src/launcher.ll" "$dst/"
  fi
  if [ "$backend" != llvm ]; then
    cp -- "$src/lcb_body.s" "$src/lcb_rt.ssa" "$dst/"
  fi
}

link_order_control() {
  local label=$1
  local canonical_stage=$2
  local backend=$3
  local expect_dir=$4
  local mode="reverse-$backend-link-order"
  local ctl_dir="$work/ctl/link-order-$label"
  local stage="$ctl_dir/stage"
  local wrapper="$ctl_dir/clang-wrapper"
  local marker="$ctl_dir/triggered"
  local verify_rc=0
  mkdir -p "$ctl_dir"
  copy_stage_inputs "$canonical_stage" "$stage" "$backend"
  dual_route_make_clang_wrapper "$wrapper" "$mode" "$marker"
  if ! dual_route_bound_build "$stage" "$backend" "$ctl_dir/bound.log" "$wrapper"; then
    cat "$ctl_dir/bound.log" >&2
    no "link-order control ($label): reversed-order bound build failed unexpectedly"
    return
  fi
  if [ ! -s "$marker" ]; then
    no "link-order control ($label): clang wrapper never intercepted the link step"
    return
  fi
  if bounded_compare cmp -s "$canonical_stage/$backend.exe" "$stage/$backend.exe"; then
    no "link-order control ($label): reversed link order produced an identical executable"
    return
  fi
  dual_route_observe "$stage/$backend.exe" "$ctl_dir/run"
  if ! dual_route_judge "$expect_dir" "$ctl_dir/run"; then
    no "link-order control ($label): reversed-order binary did not preserve runtime observation"
    return
  fi
  dual_route_verify_build "$stage" "$backend" "$ctl_dir/verify.log" || verify_rc=$?
  if [ "$verify_rc" -ne 0 ] &&
      has_match -F "$backend retained build differs from pinned replay" <"$ctl_dir/verify.log"; then
    ok "link-order control ($label): distinct binary caught by pinned replay"
  else
    cat "$ctl_dir/verify.log" >&2
    no "link-order control ($label): pinned replay did not reject reversed link order (rc=$verify_rc)"
  fi
}

link_order_control answer-llvm "$work/stage/answer-unchecked" llvm "$work/expect/source_answer"
link_order_control answer-lcb "$work/stage/answer-unchecked" lcb "$work/expect/source_answer"
link_order_control trap-llvm "$work/stage/second-unchecked" llvm "$work/expect/source_two_site_second_trap"
link_order_control trap-lcb "$work/stage/second-unchecked" lcb "$work/expect/source_two_site_second_trap"

# --- 4. Object-substitution, input-mutation, and inventory controls ---
# 4a. Silent link-time object substitution: on-disk .o stays intact, so bound
#     and its self-hash succeed, while BOTH pinned replay AND exact process
#     observation catch the planted wrong-site / wrong-status behavior.
silent_object_sub_control() {
  local label=$1
  local target_stage=$2
  local replacement_stage=$3
  local backend=$4
  local mode=$5
  local expect_dir=$6
  local planted_status=$7
  local planted_stderr=$8
  local ctl_dir="$work/ctl/silent-sub-$label"
  local stage="$ctl_dir/stage"
  local wrapper="$ctl_dir/clang-wrapper"
  local marker="$ctl_dir/triggered"
  local verify_rc=0
  local planted_ok=0
  mkdir -p "$ctl_dir"
  copy_stage_inputs "$target_stage" "$stage" "$backend"
  dual_route_make_clang_wrapper "$wrapper" "$mode" "$marker" "$replacement_stage"
  if ! dual_route_bound_build "$stage" "$backend" "$ctl_dir/bound.log" "$wrapper"; then
    cat "$ctl_dir/bound.log" >&2
    no "silent object substitution ($label): bound build failed unexpectedly"
    return
  fi
  if [ ! -s "$marker" ]; then
    no "silent object substitution ($label): wrapper did not trigger"
    return
  fi
  if ! dual_route_inventory_holds "$stage" "$backend"; then
    no "silent object substitution ($label): self-hash failed before replay"
    return
  fi
  dual_route_verify_build "$stage" "$backend" "$ctl_dir/verify.log" || verify_rc=$?
  dual_route_observe "$stage/$backend.exe" "$ctl_dir/run"
  if [ "$(cat "$ctl_dir/run.reason")" = exit ] &&
      [ "$(cat "$ctl_dir/run.status")" = "$planted_status" ] &&
      [ "$(cat "$ctl_dir/run.signal")" = none ] &&
      [ ! -s "$ctl_dir/run.stdout" ]; then
    if [ -z "$planted_stderr" ]; then
      [ ! -s "$ctl_dir/run.stderr" ] && planted_ok=1
    elif bounded_compare cmp -s - "$ctl_dir/run.stderr" <<<"$planted_stderr"; then
      planted_ok=1
    fi
  fi
  if [ "$verify_rc" -ne 0 ] &&
      has_match -F "$backend retained build differs from pinned replay" <"$ctl_dir/verify.log" &&
      [ "$planted_ok" = 1 ] &&
      ! dual_route_judge "$expect_dir" "$ctl_dir/run"; then
    ok "silent object substitution ($label): rejected by both pinned replay and exact stderr/status judge"
  else
    cat "$ctl_dir/verify.log" >&2
    no "silent object substitution ($label): replay rc=$verify_rc, planted_ok=$planted_ok, $(format_term "$ctl_dir/run")"
  fi
}

swapped_site0_line=$(cat "$work/second-site0.line")
silent_object_sub_control llvm-component-site0-into-site1 \
  "$work/stage/second-unchecked" "$work/stage/first-unchecked" \
  llvm link-substitute-llvm-component "$work/expect/source_two_site_second_trap" \
  134 "$swapped_site0_line"
silent_object_sub_control llvm-launcher-site1-into-site0 \
  "$work/stage/first-unchecked" "$work/stage/second-unchecked" \
  llvm link-substitute-llvm-launcher "$work/expect/source_two_site_first_trap" \
  134 "$swapped_site0_line"
silent_object_sub_control lcb-body-site0-into-site1 \
  "$work/stage/second-unchecked" "$work/stage/first-unchecked" \
  lcb link-substitute-lcb-body "$work/expect/source_two_site_second_trap" \
  134 "$swapped_site0_line"
silent_object_sub_control lcb-rt-site1-into-site0 \
  "$work/stage/first-unchecked" "$work/stage/second-unchecked" \
  lcb link-substitute-lcb-rt "$work/expect/source_two_site_first_trap" \
  134 "$swapped_site0_line"
silent_object_sub_control llvm-component-exit42-into-trap \
  "$work/stage/first-unchecked" "$work/stage/answer-unchecked" \
  llvm link-substitute-llvm-component "$work/expect/source_two_site_first_trap" \
  42 ""
silent_object_sub_control lcb-body-exit42-into-trap \
  "$work/stage/first-unchecked" "$work/stage/answer-unchecked" \
  lcb link-substitute-lcb-body "$work/expect/source_two_site_first_trap" \
  42 ""

# 4b. On-disk object substitution and staged-input mutation during bound build.
bound_fault_control() {
  local label=$1
  local target_stage=$2
  local replacement_stage=$3
  local backend=$4
  local mode=$5
  local expected_msg=$6
  local ctl_dir="$work/ctl/bound-fault-$label"
  local stage="$ctl_dir/stage"
  local wrapper="$ctl_dir/clang-wrapper"
  local marker="$ctl_dir/triggered"
  local rc=0
  mkdir -p "$ctl_dir"
  copy_stage_inputs "$target_stage" "$stage" "$backend"
  dual_route_make_clang_wrapper "$wrapper" "$mode" "$marker" "$replacement_stage"
  dual_route_bound_build "$stage" "$backend" "$ctl_dir/bound.log" "$wrapper" || rc=$?
  if [ -s "$marker" ] && [ "$rc" -ne 0 ] && has_match -F "$expected_msg" <"$ctl_dir/bound.log"; then
    ok "bound fault control ($label): rejected with '$expected_msg'"
  else
    cat "$ctl_dir/bound.log" >&2
    no "bound fault control ($label): expected '$expected_msg' (rc=$rc, triggered=$(test -s "$marker" && echo yes || echo no))"
  fi
}

bound_fault_control llvm-overwrite-component-obj \
  "$work/stage/answer-unchecked" "$work/stage/first-unchecked" \
  llvm overwrite-llvm-component-obj 'component.o: FAILED'
bound_fault_control lcb-overwrite-body-obj \
  "$work/stage/answer-unchecked" "$work/stage/first-unchecked" \
  lcb overwrite-lcb-body-obj 'lcb_body.o: FAILED'
bound_fault_control llvm-mutate-launcher-ll \
  "$work/stage/answer-unchecked" "" \
  llvm mutate-llvm-launcher-ll 'launcher.ll: FAILED'
bound_fault_control lcb-mutate-body-s \
  "$work/stage/answer-unchecked" "" \
  lcb mutate-lcb-body-s 'lcb_body.s: FAILED'

# 4c. Post-bound object substitution, staged input tampering, extra file, and
#     inventory-order tampering before verify.
post_bound_control() {
  local label=$1
  local src_stage=$2
  local backend=$3
  local expected_msg=$4
  local ctl_dir="$work/ctl/post-$label"
  local stage="$ctl_dir/stage"
  local rc=0
  mkdir -p "$ctl_dir"
  cp -R -- "$src_stage" "$stage"
  case "$label" in
    llvm-launcher-obj)
      cp -- "$work/stage/second-unchecked/launcher.o" "$stage/launcher.o"
      dual_route_verify_build "$stage" "$backend" "$ctl_dir/out.log" || rc=$?
      ;;
    lcb-rt-obj)
      cp -- "$work/stage/second-unchecked/lcb_rt.o" "$stage/lcb_rt.o"
      dual_route_verify_build "$stage" "$backend" "$ctl_dir/out.log" || rc=$?
      ;;
    llvm-input-check)
      dual_route_snapshot_inputs "$stage" "$backend" "$ctl_dir/snap"
      printf '\n; tampered\n' >>"$stage/launcher.ll"
      dual_route_check_inputs "$stage" "$ctl_dir/snap" >"$ctl_dir/out.log" 2>&1 || rc=$?
      ;;
    lcb-input-check)
      dual_route_snapshot_inputs "$stage" "$backend" "$ctl_dir/snap"
      printf '\n' >>"$stage/lcb_body.s"
      dual_route_check_inputs "$stage" "$ctl_dir/snap" >"$ctl_dir/out.log" 2>&1 || rc=$?
      ;;
    extra-file)
      printf 'stray\n' >"$stage/extra.o"
      dual_route_verify_build "$stage" "$backend" "$ctl_dir/out.log" || rc=$?
      ;;
    runtime-premises)
      # Append one complete catalog row to an otherwise valid receipt.
      head -n 1 "$DUAL_ROUTE_RUNTIME_PREMISES" >>"$stage/runtime-premises.txt"
      dual_route_check_inventory "$stage" "$backend" >"$ctl_dir/out.log" 2>&1 || rc=$?
      ;;
    runtime-premise-id)
      sed '1s/^premise P_loader /premise P_lean_runtime /' "$stage/runtime-premises.txt" \
        >"$ctl_dir/runtime-premises.txt"
      if bounded_compare cmp -s "$stage/runtime-premises.txt" "$ctl_dir/runtime-premises.txt"; then
        echo "runtime premise substitution did not change the receipt" >&2
        exit 1
      fi
      mv -- "$ctl_dir/runtime-premises.txt" "$stage/runtime-premises.txt"
      dual_route_check_inventory "$stage" "$backend" >"$ctl_dir/out.log" 2>&1 || rc=$?
      ;;
    inventory-order)
      awk 'NR==3{a=$0;next} NR==4{print; print a; next} {print}' "$stage/llvm.link.sha256" >"$stage/llvm.link.sha256.tmp"
      mv -- "$stage/llvm.link.sha256.tmp" "$stage/llvm.link.sha256"
      dual_route_check_inventory "$stage" "$backend" >"$ctl_dir/out.log" 2>&1 || rc=$?
      ;;
    lcb-inventory-order)
      awk 'NR==3{a=$0;next} NR==5{print; print a; next} {print}' "$stage/lcb.link.sha256" >"$stage/lcb.link.sha256.tmp"
      mv -- "$stage/lcb.link.sha256.tmp" "$stage/lcb.link.sha256"
      dual_route_check_inventory "$stage" "$backend" >"$ctl_dir/out.log" 2>&1 || rc=$?
      ;;
  esac
  if [ "$rc" -ne 0 ] && has_match -F "$expected_msg" <"$ctl_dir/out.log"; then
    ok "post-bound control ($label): rejected with '$expected_msg'"
  else
    cat "$ctl_dir/out.log" >&2
    no "post-bound control ($label): expected '$expected_msg' (rc=$rc)"
  fi
}

post_bound_control llvm-launcher-obj "$work/stage/first-unchecked" both 'launcher.o: FAILED'
post_bound_control lcb-rt-obj "$work/stage/first-unchecked" both 'lcb_rt.o: FAILED'
post_bound_control llvm-input-check "$work/stage/first-unchecked" llvm 'staged link input changed during native build: launcher.ll'
post_bound_control lcb-input-check "$work/stage/first-unchecked" lcb 'staged link input changed during native build: lcb_body.s'
post_bound_control extra-file "$work/stage/first-unchecked" both 'Only in '
post_bound_control runtime-premises "$work/stage/first-unchecked" both 'missing or mismatched runtime-premises.txt'
post_bound_control runtime-premise-id "$work/stage/first-unchecked" both 'missing or mismatched runtime-premises.txt'
post_bound_control inventory-order "$work/stage/first-unchecked" llvm 'unexpected llvm.link.sha256 inventory order'
post_bound_control lcb-inventory-order "$work/stage/first-unchecked" lcb 'unexpected lcb.link.sha256 inventory order'

# --- 5. Termination-reason and observation judge negative controls ---
sigabrt_num=$(python3 -I -c 'import signal; print(int(signal.SIGABRT))')

# 5a. Native SIGABRT executable: writes the exact site-0 diagnostic and calls abort().
sigabrt_dir="$work/ctl/sigabrt-exe"
if bounded_tool dual:sigabrt-build dual_route_bounded "$DUAL_ROUTE_NATIVE_SECS" \
    bash "$DUAL_ROUTE_NATIVE" "$sigabrt_dir" - llvm >"$sigabrt_dir/build.log" 2>&1; then
  dual_route_observe "$sigabrt_dir/llvm.exe" "$sigabrt_dir/run"
  if [ "$(cat "$sigabrt_dir/run.reason")" = signal ] &&
      [ "$(cat "$sigabrt_dir/run.status")" = none ] &&
      [ "$(cat "$sigabrt_dir/run.signal")" = "$sigabrt_num" ] &&
      bounded_compare cmp -s "$work/expect/source_two_site_first_trap/stderr" "$sigabrt_dir/run.stderr" &&
      [ ! -s "$sigabrt_dir/run.stdout" ] &&
      ! dual_route_judge "$work/expect/source_two_site_first_trap" "$sigabrt_dir/run"; then
    ok "SIGABRT control (standalone executable): observed signal $sigabrt_num (status=none, not 134) and rejected by trap judge"
  else
    no "SIGABRT control (standalone executable): $(format_term "$sigabrt_dir/run")"
  fi
else
  cat "$sigabrt_dir/build.log" >&2
  no "SIGABRT control (standalone executable): native build failed"
fi

# 5b. SIGABRT-mutated trap launcher: replaces `_exit(134)` with `abort()` in
#     launcher.ll, passes bound+verify replay, emits exact site-0 stderr, and
#     must still be rejected by the trap judge.
sigabrt_stage="$work/ctl/sigabrt-launcher/stage"
mkdir -p "$work/ctl/sigabrt-launcher"
copy_stage_inputs "$work/stage/first-unchecked" "$sigabrt_stage" llvm
sed 's/call void @_exit(i32 134)/call void @abort()/g' \
  "$work/stage/first-unchecked/launcher.ll" >"$sigabrt_stage/launcher.ll"
if ! bounded_compare cmp -s "$work/stage/first-unchecked/launcher.ll" "$sigabrt_stage/launcher.ll" &&
    dual_route_build_and_verify "$sigabrt_stage" llvm "$work/ctl/sigabrt-launcher/build"; then
  dual_route_observe "$sigabrt_stage/llvm.exe" "$work/ctl/sigabrt-launcher/run"
  if [ "$(cat "$work/ctl/sigabrt-launcher/run.reason")" = signal ] &&
      [ "$(cat "$work/ctl/sigabrt-launcher/run.status")" = none ] &&
      [ "$(cat "$work/ctl/sigabrt-launcher/run.signal")" = "$sigabrt_num" ] &&
      bounded_compare cmp -s "$work/expect/source_two_site_first_trap/stderr" "$work/ctl/sigabrt-launcher/run.stderr" &&
      [ ! -s "$work/ctl/sigabrt-launcher/run.stdout" ] &&
      ! dual_route_judge "$work/expect/source_two_site_first_trap" "$work/ctl/sigabrt-launcher/run"; then
    ok "SIGABRT control (aborting trap launcher): observed signal $sigabrt_num and rejected despite passing replay"
  else
    no "SIGABRT control (aborting trap launcher): $(format_term "$work/ctl/sigabrt-launcher/run")"
  fi
else
  no "SIGABRT control (aborting trap launcher): mutated launcher build/verify setup failed"
fi

# 5c. Forged observation judge negative controls.
judge_ctl="$work/ctl/judge"
mkdir -p "$judge_ctl"
forge_obs() {
  local name=$1
  local reason=$2
  local status=$3
  local sig=$4
  local err_fmt=$5
  local out_text=$6
  local prefix="$judge_ctl/obs-$name"
  printf '%s\n' "$reason" >"$prefix.reason"
  printf '%s\n' "$status" >"$prefix.status"
  printf '%s\n' "$sig" >"$prefix.signal"
  printf "$err_fmt" >"$prefix.stderr"
  printf '%s' "$out_text" >"$prefix.stdout"
  echo "$prefix"
}

exact_trap_line=$(tr -d '\n' <"$work/expect/source_two_site_first_trap/stderr")
wrong_site_line=${exact_trap_line//(site 0)/(site 1)}
if dual_route_judge "$work/expect/source_two_site_first_trap" \
    "$(forge_obs exact exit 134 none "$exact_trap_line\n" '')"; then
  ok "judge accepts exact normal-exit trap-134 stderr observation"
else
  no "judge rejected exact normal-exit trap-134 stderr observation"
fi

for spec in \
    "wrong-status|exit|0|none|$exact_trap_line\n|" \
    "signal-sigabrt|signal|none|$sigabrt_num|$exact_trap_line\n|" \
    "no-newline|exit|134|none|$exact_trap_line|" \
    "extra-newline|exit|134|none|$exact_trap_line\n\n|" \
    "wrong-site|exit|134|none|$wrong_site_line\n|" \
    "stray-stdout|exit|134|none|$exact_trap_line\n|42" \
    "incomplete|incomplete|none|none||" \
    "runner-failed|runner-failed|none|none||"; do
  IFS='|' read -r cname creason cstatus csig cerr cout <<<"$spec"
  if dual_route_judge "$work/expect/source_two_site_first_trap" \
      "$(forge_obs "$cname" "$creason" "$cstatus" "$csig" "$cerr" "$cout")"; then
    no "judge accepted forged observation: $cname"
  else
    ok "judge rejects forged observation: $cname"
  fi
done

# The judge reads only a whole observation (bounded_observed, bounded_record,
# _dual_route_whole_term): with one of the files dual_route_observe writes missing (an observer
# killed before it wrote it, a disk that filled), its status empty or written with a leading zero,
# or a termination no run has (an exit with a signal, among them status 0 with signal 6; a signal
# with a status; status 256; signal 127), it judges nothing: exit 3 and a `tool-failed
# observation` record naming those files (here in a log of the control's own), never a pass or a
# difference. Each starts from the exact observation the judge accepts above.
for whole in reason status signal stdout stderr empty-status zero-status exit-signal \
    exit-0-signal-6 signal-status status-256 signal-127; do
  wprefix=$(forge_obs "whole-$whole" exit 134 none "$exact_trap_line\n" '')
  terms="$wprefix.{reason,status,signal}"
  case "$whole" in
    empty-status) : >"$wprefix.status"; record="malformed: $wprefix.status"; what="an empty status" ;;
    zero-status) echo 0134 >"$wprefix.status"; record="malformed: $wprefix.status"; what="status 0134" ;;
    exit-signal)
      echo "$sigabrt_num" >"$wprefix.signal"
      record="malformed: $terms (exit 134 $sigabrt_num)"; what="an exit 134 with signal $sigabrt_num" ;;
    exit-0-signal-6)
      echo 0 >"$wprefix.status"; echo 6 >"$wprefix.signal"
      record="malformed: $terms (exit 0 6)"; what="an exit 0 with signal 6" ;;
    signal-status)
      echo signal >"$wprefix.reason"; echo "$sigabrt_num" >"$wprefix.signal"
      record="malformed: $terms (signal 134 $sigabrt_num)"; what="a signal with status 134" ;;
    status-256) echo 256 >"$wprefix.status"; record="malformed: $wprefix.status"; what="status 256" ;;
    signal-127)
      echo signal >"$wprefix.reason"; echo none >"$wprefix.status"; echo 127 >"$wprefix.signal"
      record="malformed: $terms (signal none 127)"; what="signal 127" ;;
    *) rm -- "$wprefix.$whole"; record="missing: $wprefix.$whole"; what="a missing $whole file" ;;
  esac
  judge_rc=0
  (
    BOUNDED_GATE_LOG="$judge_ctl/whole-$whole.log"
    : >"$BOUNDED_GATE_LOG"
    dual_route_judge "$work/expect/source_two_site_first_trap" "$wprefix" || true
    echo judged
  ) >"$judge_ctl/whole-$whole.out" 2>&1 || judge_rc=$?
  if [ "$judge_rc" = 3 ] && has_match -Fx "tool-failed observation $record" <"$judge_ctl/whole-$whole.log" &&
      ! has_match -Fx judged <"$judge_ctl/whole-$whole.out"; then
    ok "judge: an observation with $what is INCOMPLETE, not a pass or a difference"
  else
    dual_route_show "judge on an observation with $what" "$judge_ctl/whole-$whole.out"
    no "judge: an observation with $what gave status $judge_rc, not INCOMPLETE"
  fi
done

# A capture that is not delivered whole is no observation (bounded_run, dual_route_observe): an
# executable that writes one byte on stdout and exits 0, observed with bounded_run's copy of its
# stdout sent to /dev/full (a full disk: `cat` fails with ENOSPC; the shim changes only that
# destination), leaves no observation and a `capture-failed` record in the gate's log (here a log
# of the control's own), and the judge is INCOMPLETE (exit 3, its stderr missing); observed
# without the shim, the same run is judged a difference (its stray stdout byte).
capture_ctl="$work/ctl/capture"
mkdir -p "$capture_ctl/expect"
printf '#!/bin/sh\nprintf x\n' >"$capture_ctl/stdout-byte"
chmod +x "$capture_ctl/stdout-byte"
printf 'exit\n' >"$capture_ctl/expect/reason"
printf '0\n' >"$capture_ctl/expect/status"
printf 'none\n' >"$capture_ctl/expect/signal"
: >"$capture_ctl/expect/stderr"
capture_rc=0
(
  BOUNDED_GATE_LOG="$capture_ctl/full.log"
  : >"$BOUNDED_GATE_LOG"
  cat() {
    case "${1:-}" in
      "$BOUNDED_DIR"/run.*/out) command cat "$@" >/dev/full ;;
      *) command cat "$@" ;;
    esac
  }
  dual_route_observe "$capture_ctl/stdout-byte" "$capture_ctl/full"
  dual_route_judge "$capture_ctl/expect" "$capture_ctl/full" || true
  echo judged
) >"$capture_ctl/full.out" 2>&1 || capture_rc=$?
delivered_rc=0
dual_route_observe "$capture_ctl/stdout-byte" "$capture_ctl/delivered"
dual_route_judge "$capture_ctl/expect" "$capture_ctl/delivered" || delivered_rc=$?
if [ "$capture_rc" = 3 ] && has_match -E '^capture-failed .*\(exit 0\)' <"$capture_ctl/full.log" &&
    has_match -Fx "tool-failed observation missing: $capture_ctl/full.stderr" <"$capture_ctl/full.log" &&
    ! has_match -Fx judged <"$capture_ctl/full.out" && [ "$delivered_rc" = 1 ]; then
  ok "judge: a stdout whose copy fails (a full disk) is INCOMPLETE; delivered, the same run differs"
else
  dual_route_show "judge on an observation whose stdout copy failed" "$capture_ctl/full.out"
  no "judge: a failed stdout copy gave status $capture_rc (delivered: $delivered_rc), not INCOMPLETE"
fi

printf 'runner-failed\n' >"$judge_ctl/reason"
printf 'none\n' >"$judge_ctl/status"
printf 'none\n' >"$judge_ctl/signal"
: >"$judge_ctl/stderr"
if dual_route_judge "$judge_ctl" "$(forge_obs rf-match runner-failed none none '' '')"; then
  no "judge accepted runner-failed even when expected matched"
else
  ok "judge rejects runner-failed even when expected matches"
fi

# --- 6. Checked-publication negative controls (unchecked lowering behind admission) ---
# 6a. Keep checked admission and run both registered unchecked outputs through the Lean runner.
mut_cli_dir="$work/ctl/mutated-cli-both"
mkdir -p "$mut_cli_dir"
ln -s -- "$root" "$mut_cli_dir/workspace"
cp -- "$root/scripts/checks/compiler/native_unchecked_control.lean" "$mut_cli_dir/Main.lean"
cp -- "$root/scripts/checks/compiler/native_unchecked_control.toml" "$mut_cli_dir/lakefile.toml"
cp -- "$root/lean-toolchain" "$mut_cli_dir/lean-toolchain"
if ! bounded_tool -c lake_class -l "$mut_cli_dir/build.log" dual:control-build \
    dual_route_bounded 1800 lake -d "$mut_cli_dir" build >"$mut_cli_dir/build.log" 2>&1; then
  setup_failed "$mut_cli_dir/build.log" "building the checked-publication control"
fi
mut_cli="$mut_cli_dir/.lake/build/bin/native-unchecked-control"

mut_rc=0
CONCRETE_DUAL_ROUTE_CLI="$mut_cli" \
  CONCRETE_TEST_MANIFEST="$manifest" \
  CONCRETE_DUAL_ROUTE_SKIP_CONTROLS=1 \
  nested_harness "$DUAL_ROUTE_NATIVE_SECS" \
  bash "$root/scripts/checks/compiler/dual_route_harness.sh" \
  >"$mut_cli_dir/harness.stdout" 2>"$mut_cli_dir/harness.stderr" || mut_rc=$?
# The native trace check binds the published directory to the files the given source produces, so
# it refuses this publication too (its component.ll is the unchecked one); the CLI's run lines are
# then not reported, and the verify-checked diagnostics below must still each name the difference.
if [ "$mut_rc" -ne 0 ] &&
    has_match -F 'FAIL CLI checked answer: published native traces failed validation' <"$mut_cli_dir/harness.stdout" &&
    has_match -F 'check failed: component.ll is not the file the given source produces' <"$mut_cli_dir/harness.stderr" &&
    ! has_match -F 'published inventory or runtime receipt check failed' <"$mut_cli_dir/harness.stdout" &&
    has_match -F 'ok   CLI checked two-site-first: refused with CORE-CHECK (exit 1, no output)' <"$mut_cli_dir/harness.stdout" &&
    has_match -F 'ok   CLI checked two-site-second: refused with CORE-CHECK (exit 1, no output)' <"$mut_cli_dir/harness.stdout" &&
    has_match -F 'FAIL CLI checked publication or stage discharge verification failed' <"$mut_cli_dir/harness.stdout" &&
    has_match -F 'verify-checked: published component.ll has 1 overflow intrinsic call(s), expected 0' <"$mut_cli_dir/harness.stderr" &&
    has_match -F 'verify-checked: published launcher.ll has 1 trap site(s), expected 0' <"$mut_cli_dir/harness.stderr" &&
    has_match -F 'verify-checked: published lcb_rt.ssa has 1 trap site(s), expected 0' <"$mut_cli_dir/harness.stderr" &&
    has_match -F 'verify-checked: published lcb_body.s differs from independently emitted checked LCB body' <"$mut_cli_dir/harness.stderr"; then
  ok "checked-publication control (unchecked lowering behind checked admission): full harness fails on both LLVM and LCB despite passing admission and inventory checks (native trace check and verify-checked)"
else
  cat "$mut_cli_dir/harness.stdout" >&2 || true
  cat "$mut_cli_dir/harness.stderr" >&2 || true
  no "checked-publication control (unchecked lowering behind checked admission): unexpected result (rc=$mut_rc)"
fi

# 6b & 6c. Single-backend unchecked lowering behind checked admission (LLVM-only and LCB-only).
for mode_spec in \
    "llvm|verify-checked: published component.ll has 1 overflow intrinsic call(s), expected 0" \
    "lcb|verify-checked: published lcb_rt.ssa has 1 trap site(s), expected 0"; do
  IFS='|' read -r mut_mode expected_diag <<<"$mode_spec"
  mode_dir="$work/ctl/mutated-pub-$mut_mode"
  mkdir -p "$mode_dir/pub"
  if dual_route_emit_unchecked_after_admission "$mut_mode" "$answer_rel" "$answer_src" "$mode_dir/pub" \
      >"$mode_dir/emit.log" 2>&1; then
    vrc=0
    dual_route_verify_checked "$answer_rel" "$answer_src" "$mode_dir/pub" both \
      >"$mode_dir/verify.stdout" 2>"$mode_dir/verify.stderr" || vrc=$?
    if [ "$vrc" -ne 0 ] && has_match -F "$expected_diag" <"$mode_dir/verify.stderr"; then
      ok "checked-publication control ($mut_mode-only unchecked behind admission): rejected with '$expected_diag'"
    else
      cat "$mode_dir/verify.stderr" >&2 || true
      no "checked-publication control ($mut_mode-only unchecked behind admission): expected '$expected_diag' (rc=$vrc)"
    fi
  else
    cat "$mode_dir/emit.log" >&2 || true
    no "checked-publication control ($mut_mode-only): failed to emit mutated publication"
  fi
done

# --- 7. Manifest, observation, and fixed-site-count negative controls ---
# 7a. 20 + 21 control: copy the manifest's tests/, carry the selected filename
#     through, edit answer.con to 20 + 21 while keeping expectation exit 42 -,
#     and assert all six CLI/stage status mismatches (plus omission controls).
run_copied_manifest_20_21_control

# 7b. Renamed-manifest control: copy tests/, rename the selected manifest to a
#     non-default filename, delete manifest.tsv, and confirm both (i) the outer
#     copied-manifest control carries the renamed filename through without
#     reopening manifest.tsv, and (ii) mutating answer.con to 20 + 21 fails all
#     six status checks while the absent default filename fails to open.
ctl_renamed="$work/ctl/manifest-renamed"
mkdir -p "$ctl_renamed/project"
cp -R -- "$manifest_tests_dir" "$ctl_renamed/project/tests"
renamed_name=renamed_manifest.tsv
if [ "$manifest_name" = "$renamed_name" ]; then
  renamed_name=alt_manifest.tsv
fi
mv -- "$ctl_renamed/project/tests/$manifest_name" "$ctl_renamed/project/tests/$renamed_name"
rm -f -- "$ctl_renamed/project/tests/manifest.tsv"
if [ ! -e "$ctl_renamed/project/tests/manifest.tsv" ] && [ -f "$ctl_renamed/project/tests/$renamed_name" ]; then
  rc_renamed_ok=0
  CONCRETE_TEST_MANIFEST="$ctl_renamed/project/tests/$renamed_name" \
    CONCRETE_DUAL_ROUTE_SKIP_CONTROLS=only-copied-manifest \
    nested_harness "$DUAL_ROUTE_NATIVE_SECS" \
    bash "$root/scripts/checks/compiler/dual_route_harness.sh" \
    >"$ctl_renamed/carry.stdout" 2>"$ctl_renamed/carry.stderr" || rc_renamed_ok=$?
  rc_missing_default=0
  CONCRETE_TEST_MANIFEST="$ctl_renamed/project/tests/manifest.tsv" \
    CONCRETE_DUAL_ROUTE_SKIP_CONTROLS=1 \
    nested_harness 60 \
    bash "$root/scripts/checks/compiler/dual_route_harness.sh" \
    >"$ctl_renamed/default.stdout" 2>"$ctl_renamed/default.stderr" || rc_missing_default=$?
  printf 'fn main() -> u8 { return 20 + 21; }\n' >"$ctl_renamed/project/$answer_rel"
  rc_renamed_fail=0
  CONCRETE_TEST_MANIFEST="$ctl_renamed/project/tests/$renamed_name" \
    CONCRETE_DUAL_ROUTE_SKIP_CONTROLS=1 \
    nested_harness "$DUAL_ROUTE_NATIVE_SECS" \
    bash "$root/scripts/checks/compiler/dual_route_harness.sh" \
    >"$ctl_renamed/fail.stdout" 2>"$ctl_renamed/fail.stderr" || rc_renamed_fail=$?
  if [ "$rc_renamed_ok" -eq 0 ] &&
      has_match -F "ok   manifest control (20 + 21 in copied manifest '$renamed_name'): full harness runs copied source (status 41) and fails expectation $answer_expect_status across all six CLI/stage executions" <"$ctl_renamed/carry.stdout" &&
      [ "$rc_missing_default" -ne 0 ] &&
      has_match -F 'cannot read manifest' <"$ctl_renamed/default.stderr" &&
      [ "$rc_renamed_fail" -ne 0 ] &&
      check_six_status_mismatches "$ctl_renamed/fail.stdout" "$answer_expect_status" 41; then
    ok "renamed-manifest control ($renamed_name, manifest.tsv absent): copied-manifest control carries filename through and fails all six status checks on 20 + 21"
  else
    cat "$ctl_renamed/carry.stdout" >&2 || true
    cat "$ctl_renamed/carry.stderr" >&2 || true
    cat "$ctl_renamed/default.stderr" >&2 || true
    cat "$ctl_renamed/fail.stdout" >&2 || true
    cat "$ctl_renamed/fail.stderr" >&2 || true
    no "renamed-manifest control ($renamed_name): carry_rc=$rc_renamed_ok default_rc=$rc_missing_default fail_rc=$rc_renamed_fail"
  fi
else
  no "renamed-manifest control: failed to prepare copy without manifest.tsv"
fi

# 7c. Wrong trap-table index negative control: mutate only row 2's expected
#     trap-table index from 1 to 0 (keeping trap kind and exact site-1 stderr unchanged)
#     and confirm the harness FAILS with registered trap index mismatch (exit 11).
ctl_trap_idx="$work/ctl/manifest-wrong-trap-index"
mkdir -p "$ctl_trap_idx/project"
cp -R -- "$manifest_tests_dir" "$ctl_trap_idx/project/tests"
awk -F '\t' -v OFS='\t' \
  '$1 == "source_two_site_second_trap" { sub(/^trap arithmeticOverflow 1 /, "trap arithmeticOverflow 0 ", $3) } { print }' \
  "$ctl_trap_idx/project/tests/$manifest_name" >"$ctl_trap_idx/project/tests/$manifest_name.new"
mv -- "$ctl_trap_idx/project/tests/$manifest_name.new" "$ctl_trap_idx/project/tests/$manifest_name"
if ! bounded_compare cmp -s "$manifest_tests_dir/$manifest_name" "$ctl_trap_idx/project/tests/$manifest_name"; then
  rc_trap_idx=0
  CONCRETE_TEST_MANIFEST="$ctl_trap_idx/project/tests/$manifest_name" \
    CONCRETE_DUAL_ROUTE_SKIP_CONTROLS=1 \
    nested_harness "$DUAL_ROUTE_NATIVE_SECS" \
    bash "$root/scripts/checks/compiler/dual_route_harness.sh" \
    >"$ctl_trap_idx/harness.stdout" 2>"$ctl_trap_idx/harness.stderr" || rc_trap_idx=$?
  if [ "$rc_trap_idx" -ne 0 ] &&
      has_match -F 'ok   unchecked two-site second trap (site 1) [llvm]: verified replay and normal exit 134' <"$ctl_trap_idx/harness.stdout" &&
      has_match -F 'ok   unchecked two-site second trap (site 1) [lcb]: verified replay and normal exit 134' <"$ctl_trap_idx/harness.stdout" &&
      has_match -F 'FAIL registered observation (unchecked source_two_site_second_trap): expectation mismatch (rc=11)' <"$ctl_trap_idx/harness.stdout" &&
      has_match -F "verify-observation: $second_rel: registered trap index mismatch: expected 0, observed 1" <"$ctl_trap_idx/harness.stderr"; then
    ok "trap-index control (row 2 trap-table index 1 -> 0): rejected with rc=11 despite matching native site-1 stderr"
  else
    cat "$ctl_trap_idx/harness.stdout" >&2 || true
    cat "$ctl_trap_idx/harness.stderr" >&2 || true
    no "trap-index control (row 2 trap-table index 1 -> 0): unexpected result (rc=$rc_trap_idx)"
  fi
else
  no "trap-index control: mutation did not change $manifest_name"
fi

# 7d. Wrong trap kind negative control: mutate only row 2's expected trap kind
#     from arithmeticOverflow to abort (keeping trap-table index 1 and exact stderr)
#     and confirm the harness FAILS with registered trap kind mismatch (exit 12).
ctl_trap_kind="$work/ctl/manifest-wrong-trap-kind"
mkdir -p "$ctl_trap_kind/project"
cp -R -- "$manifest_tests_dir" "$ctl_trap_kind/project/tests"
awk -F '\t' -v OFS='\t' \
  '$1 == "source_two_site_second_trap" { sub(/^trap arithmeticOverflow 1 /, "trap abort 1 ", $3) } { print }' \
  "$ctl_trap_kind/project/tests/$manifest_name" >"$ctl_trap_kind/project/tests/$manifest_name.new"
mv -- "$ctl_trap_kind/project/tests/$manifest_name.new" "$ctl_trap_kind/project/tests/$manifest_name"
if ! bounded_compare cmp -s "$manifest_tests_dir/$manifest_name" "$ctl_trap_kind/project/tests/$manifest_name"; then
  rc_trap_kind=0
  CONCRETE_TEST_MANIFEST="$ctl_trap_kind/project/tests/$manifest_name" \
    CONCRETE_DUAL_ROUTE_SKIP_CONTROLS=1 \
    nested_harness "$DUAL_ROUTE_NATIVE_SECS" \
    bash "$root/scripts/checks/compiler/dual_route_harness.sh" \
    >"$ctl_trap_kind/harness.stdout" 2>"$ctl_trap_kind/harness.stderr" || rc_trap_kind=$?
  if [ "$rc_trap_kind" -ne 0 ] &&
      has_match -F 'ok   unchecked two-site second trap (site 1) [llvm]: verified replay and normal exit 134' <"$ctl_trap_kind/harness.stdout" &&
      has_match -F 'ok   unchecked two-site second trap (site 1) [lcb]: verified replay and normal exit 134' <"$ctl_trap_kind/harness.stdout" &&
      has_match -F 'FAIL registered observation (unchecked source_two_site_second_trap): expectation mismatch (rc=12)' <"$ctl_trap_kind/harness.stdout" &&
      has_match -F "verify-observation: $second_rel: registered trap kind mismatch at index 1: expected abort, observed arithmeticOverflow" <"$ctl_trap_kind/harness.stderr"; then
    ok "trap-kind control (row 2 trap kind arithmeticOverflow -> abort): rejected with rc=12 despite matching index 1 and native stderr"
  else
    cat "$ctl_trap_kind/harness.stdout" >&2 || true
    cat "$ctl_trap_kind/harness.stderr" >&2 || true
    no "trap-kind control (row 2 trap kind arithmeticOverflow -> abort): unexpected result (rc=$rc_trap_kind)"
  fi
else
  no "trap-kind control: mutation did not change $manifest_name"
fi

# 7e. Fixed two-site count negative control (first fixture -> 1 site): remove
#     the second addition from two_site_first_trap.con while keeping site-0
#     trap index, kind, and stderr intact; fixed 2-site verification must FAIL.
ctl_one_site="$work/ctl/two-site-first-reduced-to-one"
mkdir -p "$ctl_one_site/project"
cp -R -- "$manifest_tests_dir" "$ctl_one_site/project/tests"
cat >"$ctl_one_site/project/$first_rel" <<'CON'
fn main() -> u8 {
    let a: u8 = 150 + 106;
    return a;
}
CON
if ! bounded_compare cmp -s "$first_src" "$ctl_one_site/project/$first_rel"; then
  rc_one_site=0
  CONCRETE_TEST_MANIFEST="$ctl_one_site/project/tests/$manifest_name" \
    CONCRETE_DUAL_ROUTE_SKIP_CONTROLS=1 \
    nested_harness "$DUAL_ROUTE_NATIVE_SECS" \
    bash "$root/scripts/checks/compiler/dual_route_harness.sh" \
    >"$ctl_one_site/harness.stdout" 2>"$ctl_one_site/harness.stderr" || rc_one_site=$?
  if [ "$rc_one_site" -ne 0 ] &&
      has_match -F 'ok   registered observation (unchecked source_two_site_first_trap): matches manifest expectation (kind, index, status, stderr)' <"$ctl_one_site/harness.stdout" &&
      has_match -F 'ok   unchecked two-site first trap (site 0) [llvm]: verified replay and normal exit 134' <"$ctl_one_site/harness.stdout" &&
      has_match -F 'ok   unchecked two-site first trap (site 0) [lcb]: verified replay and normal exit 134' <"$ctl_one_site/harness.stdout" &&
      has_match -F 'FAIL two-site unchecked stage (source_two_site_first_trap): fixed 2-site verification failed (rc=1)' <"$ctl_one_site/harness.stdout" &&
      has_match -F "verify-unchecked: $first_rel: elaborated 1 site(s), expected fixed site count 2" <"$ctl_one_site/harness.stderr"; then
    ok "two-site count control (first fixture reduced to 1 site): rejected by fixed 2-site expectation despite matching site-0 trap"
  else
    cat "$ctl_one_site/harness.stdout" >&2 || true
    cat "$ctl_one_site/harness.stderr" >&2 || true
    no "two-site count control (first fixture reduced to 1 site): unexpected result (rc=$rc_one_site)"
  fi
else
  no "two-site count control (first fixture): mutation did not change $first_rel"
fi

# 7f. Fixed two-site count negative control (second fixture -> 3 sites): add a
#     third addition to two_site_second_trap.con and update its manifest stderr
#     to site 1's new line/col so trap kind, trap-table index 1, and native stderr all
#     match; fixed 2-site verification must still FAIL.
ctl_three_sites="$work/ctl/two-site-second-expanded-to-three"
mkdir -p "$ctl_three_sites/project"
cp -R -- "$manifest_tests_dir" "$ctl_three_sites/project/tests"
cat >"$ctl_three_sites/project/$second_rel" <<'CON'
fn main() -> u8 {
    let a: u8 = 150 + 105;
    let b: u8 = a + 1;
    return b + 0;
}
CON
three_site_hex=$(python3 -I -c 'import sys; print(f"concrete: trap: overflow at {sys.argv[1]}:3:19 (site 1)\n".encode("utf-8").hex())' "$second_rel")
awk -F '\t' -v OFS='\t' -v hex="$three_site_hex" \
  '$1 == "source_two_site_second_trap" { $3 = "trap arithmeticOverflow 1 " hex } { print }' \
  "$ctl_three_sites/project/tests/$manifest_name" >"$ctl_three_sites/project/tests/$manifest_name.new"
mv -- "$ctl_three_sites/project/tests/$manifest_name.new" "$ctl_three_sites/project/tests/$manifest_name"
if ! bounded_compare cmp -s "$second_src" "$ctl_three_sites/project/$second_rel"; then
  rc_three_sites=0
  CONCRETE_TEST_MANIFEST="$ctl_three_sites/project/tests/$manifest_name" \
    CONCRETE_DUAL_ROUTE_SKIP_CONTROLS=1 \
    nested_harness "$DUAL_ROUTE_NATIVE_SECS" \
    bash "$root/scripts/checks/compiler/dual_route_harness.sh" \
    >"$ctl_three_sites/harness.stdout" 2>"$ctl_three_sites/harness.stderr" || rc_three_sites=$?
  if [ "$rc_three_sites" -ne 0 ] &&
      has_match -F 'ok   registered observation (unchecked source_two_site_second_trap): matches manifest expectation (kind, index, status, stderr)' <"$ctl_three_sites/harness.stdout" &&
      has_match -F 'ok   unchecked two-site second trap (site 1) [llvm]: verified replay and normal exit 134' <"$ctl_three_sites/harness.stdout" &&
      has_match -F 'ok   unchecked two-site second trap (site 1) [lcb]: verified replay and normal exit 134' <"$ctl_three_sites/harness.stdout" &&
      has_match -F 'FAIL two-site unchecked stage (source_two_site_second_trap): fixed 2-site verification failed (rc=1)' <"$ctl_three_sites/harness.stdout" &&
      has_match -F "verify-unchecked: $second_rel: elaborated 3 site(s), expected fixed site count 2" <"$ctl_three_sites/harness.stderr"; then
    ok "two-site count control (second fixture expanded to 3 sites): rejected by fixed 2-site expectation despite matching site-1 trap"
  else
    cat "$ctl_three_sites/harness.stdout" >&2 || true
    cat "$ctl_three_sites/harness.stderr" >&2 || true
    no "two-site count control (second fixture expanded to 3 sites): unexpected result (rc=$rc_three_sites)"
  fi
else
  no "two-site count control (second fixture): mutation did not change $second_rel"
fi

# 7g-7k. Refuse any manifest row whose source is outside the selected manifest.
manifest_refusal_control() {
  local label=$1
  local target_manifest=$2
  local expected_err=$3
  local log_dir="$work/ctl/manifest-refuse-$label"
  local mrc=0
  mkdir -p "$log_dir"
  CONCRETE_TEST_MANIFEST="$target_manifest" \
    CONCRETE_DUAL_ROUTE_SKIP_CONTROLS=1 \
    nested_harness 60 \
    bash "$root/scripts/checks/compiler/dual_route_harness.sh" \
    >"$log_dir/harness.stdout" 2>"$log_dir/harness.stderr" || mrc=$?
  if [ "$mrc" -ne 0 ] && has_match -F "$expected_err" <"$log_dir/harness.stderr"; then
    ok "manifest refusal control ($label): refused with '$expected_err'"
  else
    cat "$log_dir/harness.stdout" >&2 || true
    cat "$log_dir/harness.stderr" >&2 || true
    no "manifest refusal control ($label): expected '$expected_err' (rc=$mrc)"
  fi
}

# 7g. Symlinked source file pointing outside copied manifest to original checkout.
ctl_sym_src="$work/ctl/manifest-symlink-src"
mkdir -p "$ctl_sym_src/project"
cp -R -- "$manifest_tests_dir" "$ctl_sym_src/project/tests"
rm -f -- "$ctl_sym_src/project/$answer_rel"
ln -s -- "$answer_src" "$ctl_sym_src/project/$answer_rel"
manifest_refusal_control symlink-source-outside "$ctl_sym_src/project/tests/$manifest_name" \
  'must not be or traverse a symlink'

# 7h. Path traversal (`..`) escaping tests/ to an outside .con file.
ctl_trav="$work/ctl/manifest-traversal"
mkdir -p "$ctl_trav/project"
cp -R -- "$manifest_tests_dir" "$ctl_trav/project/tests"
cp -- "$answer_src" "$ctl_trav/project/outside.con"
awk -F '\t' -v OFS='\t' '$1 == "source_answer" { $2 = "con:tests/../outside.con" } { print }' \
  "$ctl_trav/project/tests/$manifest_name" >"$ctl_trav/project/tests/$manifest_name.new"
mv -- "$ctl_trav/project/tests/$manifest_name.new" "$ctl_trav/project/tests/$manifest_name"
manifest_refusal_control traversal-outside "$ctl_trav/project/tests/$manifest_name" \
  'must be a normalized tests/*.con path'

# 7i. Symlinked tests/ directory pointing to original checkout's tests/.
ctl_sym_dir="$work/ctl/manifest-symlink-dir"
mkdir -p "$ctl_sym_dir/project"
ln -s -- "$manifest_tests_dir" "$ctl_sym_dir/project/tests"
manifest_refusal_control symlink-tests-dir "$ctl_sym_dir/project/tests/$manifest_name" \
  'must not be a symlink'

# 7j. Manifest residing in a directory not named tests/.
ctl_wrong_dir="$work/ctl/manifest-wrong-dir"
mkdir -p "$ctl_wrong_dir/project"
cp -R -- "$manifest_tests_dir" "$ctl_wrong_dir/project/not_tests"
manifest_refusal_control non-tests-dir "$ctl_wrong_dir/project/not_tests/$manifest_name" \
  "must be named 'tests'"

# 7k. Non-con: row (bir:) substituted for source_answer.
ctl_non_con="$work/ctl/manifest-non-con"
mkdir -p "$ctl_non_con/project"
cp -R -- "$manifest_tests_dir" "$ctl_non_con/project/tests"
awk -F '\t' -v OFS='\t' '$1 == "answer" { next } $1 == "source_answer" { $2 = "bir:answer" } { print }' \
  "$ctl_non_con/project/tests/$manifest_name" >"$ctl_non_con/project/tests/$manifest_name.new"
mv -- "$ctl_non_con/project/tests/$manifest_name.new" "$ctl_non_con/project/tests/$manifest_name"
manifest_refusal_control non-con-row "$ctl_non_con/project/tests/$manifest_name" \
  "must be a con: source"

echo "dual_route_harness: PASS=$pass FAIL=$fail"
[ "$fail" -eq 0 ]
