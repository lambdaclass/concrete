#!/usr/bin/env bash
# The tracked inputs of a slice-0 build: what slice0_repro.sh copies and build_identity.sh digests,
# and the slice-0 classifiers of lib/bounded.sh's bounded_tool (cli_class, lake_class, native_class), shared by
# tests.sh, the dual-route harness and the wrong-compiler runner. Sourcing it has no other effect.
# Every lean_lib srcDir the compiler imports is one of them (vendor/deepmind-arm64: lakefile's Arm64).
# shellcheck disable=SC2034
slice0_sources=(Concrete Concrete.lean ConcreteChecks ConcreteSpec Main.lean scripts/checks tests lakefile.toml lean-toolchain
  lake-manifest.json vendor/deepmind-arm64)

# emit_slice0_row MANIFEST PROGRAM DIR TARGET EXPECTATION
# Each caller supplies its bounded emitter command in the emitter array.
emit_slice0_row() {
  local manifest_path=$1
  local program=$2
  local dir=$3
  local target=$4
  local path
  local -a expectation
  read -r -a expectation <<<"$5"
  case "$program" in
    bir:*) "${emitter[@]}" emit "${program#bir:}" "$dir" "$target" "${expectation[@]}" ;;
    con:*)
      path=${program#con:}
      "${emitter[@]}" source "$path" "$(dirname "$manifest_path")/${path#tests/}" "$dir" "$target" "${expectation[@]}"
      ;;
    *) echo "slice0: unsupported program $program" >&2; return 1 ;;
  esac
}

# cli_first_diagnostic LOG: the CLI's first diagnostic line in LOG (the first line that is neither
# empty nor the `language-rules` version report), cut to its first 4,096 bytes; nothing when there
# is none. One process reading the file, no pipeline: the classifiers run inside their caller's
# `2>` capture of the CLI's stderr, and `grep | head -n 1 | head -c 4096` closed its pipes early on
# a line over 4,096 bytes. Where SIGPIPE is ignored (the CI runner), head and grep then wrote
# `Broken pipe` errors (82 bytes) into that capture, and the "CLI long suffix" row compared the
# million-byte refusal plus those errors (CI 48987266067).
cli_first_diagnostic() {
  LC_ALL=C awk '!/^language-rules / && !/^[[:space:]]*$/ { printf "%s", substr($0, 1, 4096); exit }' "$1" || true
}

# cli_class RC LOG: the class of a public CLI build that exited RC with its streams in LOG, read
# from the bounded run's outcome and the CLI's first diagnostic line (the first non-empty line that
# is not the `language-rules` version report; `firstDiagnostic` in the wrong-compiler runner, whose
# `cliClass` is this rule), never from the status alone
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
  first=$(cli_first_diagnostic "$2")
  if [ "$rc" = 2 ] && [[ "$first" =~ ^TOOL-FAILURE:\ incomplete\ \((llvm|lcb)\ native\ build\ differs\ from\ its\ pinned\ replay\)$ ]]; then
    echo replay-differs; return
  fi
  if [[ "$rc" =~ ^[1-4]$ && "$first" =~ ^([A-Z][A-Z0-9]*(-[A-Z0-9]+)*):\ . ]]; then
    code=${BASH_REMATCH[1]}
    if [ "$code" != TOOL-FAILURE ]; then echo "refusal $code"; return; fi
  fi
  echo tool-failure
}

# lake_class RC LOG: the class of a Lake build (or a Lean elaboration) that exited RC with its
# output in LOG, for bounded_tool (lib/bounded.sh): `ok`; `timeout` (bounded_is_incomplete);
# `tool-failure` when LOG holds a Lean error resolving an import from the build's outputs (`unknown
# module prefix`, `object file … does not exist`, `failed to read file`, `unknown package`, at a
# source position or not: a missing or unreadable `.olean` or search path, which says nothing about
# the sources); else `failed` when LOG holds a Lean error at a source position (Lake's
# `error: FILE.lean:LINE:COL: …` or Lean's `FILE.lean:LINE:COL: error: …`, or Lake's
# `error: FILE.lean: bad import '…'`, an import the sources name whose source does not exist): the
# sources do not build, which is the code's own outcome; `tool-failure` otherwise (Lake or Lean
# failed without a source error: a crash, a lost process, a missing tool or workspace).
lake_resolution_error="(error: |^[^ ]+\.lean:[0-9]+:[0-9]+: error: )([^ ]+\.lean:[0-9]+:[0-9]+: )?(unknown module prefix '|object file '.*' of module .* does not exist|failed to read file '|unknown package ')"
lake_class() {
  if [ "$1" = 0 ]; then echo ok; return; fi
  if bounded_is_incomplete "$1"; then echo timeout; return; fi
  if grep -Eqs "$lake_resolution_error" "$2"; then echo tool-failure; return; fi
  if grep -Eqs "^(error: [^ ]+\.lean:[0-9]+:[0-9]+: |[^ ]+\.lean:[0-9]+:[0-9]+: error|error: [^ ]+\.lean: bad import ')" "$2"; then
    echo failed; return
  fi
  echo tool-failure
}

# cli_diagnostic_class RC LOG: a public CLI run whose expected diagnostic code is
# cli_expected_code (set by the caller, tests.sh's check_cli_diagnostic). An expected
# `TOOL-FAILURE` (exit 2 with that code: the CLI's own handling of a planted unusable tool, target
# or file) is the run's answer, `exit 2`; otherwise the class is cli_class's.
cli_diagnostic_class() {
  local class first
  class=$(cli_class "$1" "$2")
  if [ "$class" = tool-failure ] && [ "$1" = 2 ] && [ "${cli_expected_code:-}" = TOOL-FAILURE ]; then
    first=$(cli_first_diagnostic "$2")
    case "$first" in TOOL-FAILURE:\ *) class="exit 2" ;; esac
  fi
  echo "$class"
}

# native_class RC LOG: a bound or verify run of slice0_native.sh: `ok`; `timeout`; `check-failed`
# for its own rejection (exit 9 with a `slice0_native: check failed:` line in LOG: a digest, an
# inventory or the retained file set differs); `tool-failure` for any other failure (the
# compiler, the linker, LCB, a copy).
native_class() {
  if [ "$1" = 0 ]; then echo ok; return; fi
  if bounded_is_incomplete "$1"; then echo timeout; return; fi
  if [ "$1" = 9 ] && grep -qs '^slice0_native: check failed: ' "$2"; then echo check-failed; return; fi
  echo tool-failure
}
