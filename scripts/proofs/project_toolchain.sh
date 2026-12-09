#!/usr/bin/env bash
# Select and check the project installation before Lake loads the workspace.
require_project_version() {
  local tool=$1
  local executable=$2
  local pattern=$3
  local expected=$4
  local reported
  if reported=$("$executable" --version 2>&1) &&
     [[ "$reported" =~ $pattern ]] && [ "${BASH_REMATCH[1]}" = "$expected" ]; then
    return 0
  fi
  printf 'error: %s: project requires %s (Lean %s per lean-toolchain); %s reported: %s\n' \
    "$CHECK_NAME" "$tool" "$expected" "$executable" "${reported:-no version}" >&2
  return 2
}

select_project_toolchain() {
  local pin=$1
  local project_version
  local lean_path lake_path prefix bin
  local lean_pattern='^Lean \(version ([^,[:space:]]+), [^[:cntrl:]]+\)$'
  local lake_pattern='^Lake version [^[:space:]]+ \(Lean version ([^()[:space:]]+)\)$'
  if [[ ! "$pin" =~ ^leanprover/lean4:v([0-9]+\.[0-9]+\.[0-9]+)$ ]]; then
    echo "error: $CHECK_NAME: unsupported lean-toolchain pin: $pin" >&2
    return 2
  fi
  project_version=${BASH_REMATCH[1]}
  unset ELAN_TOOLCHAIN LEAN_PATH LEAN_SRC_PATH LEAN_SYSROOT LEAN LEAN_GITHASH
  unset LAKE LAKE_HOME LAKE_OVERRIDE_LEAN
  lean_path=$(type -P lean) || { echo "error: $CHECK_NAME needs Lean's lean on PATH" >&2; return 2; }
  require_project_version lean "$lean_path" "$lean_pattern" "$project_version" || return 2
  lake_path=$(type -P lake) || { echo "error: $CHECK_NAME needs Lean's lake on PATH" >&2; return 2; }
  require_project_version lake "$lake_path" "$lake_pattern" "$project_version" || return 2
  # Resolve elan's proxies to the installation while still in the project root.
  # Lake uses its co-located Lean for builds. Queries name that executable directly.
  if ! prefix=$("$lean_path" --print-prefix) || [[ "$prefix" != /* ]] ||
     ! bin=$(realpath -e "$prefix/bin") ||
     [ "$(realpath -e "$bin/lean")" != "$bin/lean" ] ||
     [ "$(realpath -e "$bin/lake")" != "$bin/lake" ]; then
    echo "error: $CHECK_NAME: could not locate the pinned Lean and Lake installation" >&2
    return 2
  fi
  PROOF_LEAN="$bin/lean"
  LAKE="$bin/lake"
  require_project_version lean "$PROOF_LEAN" "$lean_pattern" "$project_version" || return 2
  require_project_version lake "$LAKE" "$lake_pattern" "$project_version"
}
