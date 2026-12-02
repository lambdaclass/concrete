#!/usr/bin/env bash
# THE PROOF JOBS READ THE SPEC BUILD'S EXACT PRODUCTS, NEVER A STALE OR MISMATCHED BUILD (R-0724 item 4).
#
# CI builds the Lean workspace once, in the Spec build job, and the proof jobs (axioms, trust ban,
# kernel replay, external re-check) reuse that build instead of each building it again.
#
#   shared_build.sh build   ARCHIVE   Spec build job: build the default targets and every lean_lib of
#                                     lakefile.toml, warnings refused; pack the build products into
#                                     ARCHIVE; write name, key and sha256 to $GITHUB_OUTPUT.
#   shared_build.sh restore ARCHIVE   each proof job, with PROOF_BUILD_KEY and PROOF_BUILD_SHA256 from
#                                     the Spec build job's outputs: verify, unpack, and confirm with
#                                     Lake that every product is current without building anything.
#
# Why a consumer cannot read a stale or mismatched build:
#   * key = the checked-out commit (which must be $GITHUB_SHA, with a clean tree) + a hash of the
#     toolchain actually installed (lean-toolchain, lean/lake versions, OS and machine, and every file
#     under the toolchain's bin/ and lib/). The consumer recomputes the key in its own job and
#     refuses any difference: another commit, another toolchain, another machine type.
#   * The archive's SHA-256 travels in the producing job's outputs and is checked before unpacking.
#     GitHub scopes the artifact to this workflow run; the producing attempt is in its name, so a
#     rerun of a proof job reads the artifact of the Spec build it depends on.
#   * The archive holds only .lake/build and .lake/packages/<name>/.lake; any other member is
#     refused. Dependency sources come from ./.github/actions/lake-packages in each job, verified
#     against lake-manifest.json, never from the archive.
#   * After unpacking, `lake --no-build --rehash build` rehashes every source and fails if any
#     product is out of date. The later checks' own `lake build` is then a no-op.
# A restore that refuses leaves no build products behind.
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/../checks/lib/gate_env.sh" || exit 2
cd "$(dirname "${BASH_SOURCE[0]}")/../.."

die() { echo "shared build: $*" >&2; exit 1; }
[ $# = 2 ] || die "usage: shared_build.sh build|restore ARCHIVE"
operation="$1"
archive="$2"

head="$(git rev-parse HEAD)"
expected="$(git rev-parse --verify --quiet "${GITHUB_SHA:?}^{commit}")" || die "checkout SHA differs from the workflow SHA"
[ "$head" = "$expected" ] || die "checkout SHA differs from the workflow SHA"
git diff --quiet HEAD -- || die "tracked files differ from the checkout"
[ -z "$(git ls-files --others --exclude-standard -- '*.lean' '*.toml' '*.json')" ] || die "untracked Lean or Lake inputs"
[ -z "${LEAN_PATH:-}${LEAN_SRC_PATH:-}${ELAN_TOOLCHAIN:-}${LEAN_SYSROOT:-}" ] || die "Lean environment overrides are set"

toolchain_identity() {
  local sysroot
  sysroot="$(lean --print-prefix)" || return 1
  cat lean-toolchain && lean --version && lake --version && uname -s -m || return 1
  # Relative paths keep the key independent of the runner's home directory.
  (cd "$sysroot" && find -L bin lib \( -type f -o -type l \) -print0 | LC_ALL=C sort -z | xargs -0 sha256sum)
}
identity="$(toolchain_identity | sha256sum)" || die "cannot read the toolchain identity"
key="concrete-lake-build-$head-${identity%% *}"

# Every lean_lib of lakefile.toml, so a library added later is covered without a second list.
mapfile -t libraries < <(python3 -I -c '
import sys, tomllib
for lib in tomllib.load(open("lakefile.toml", "rb")).get("lean_lib", []):
    print(lib["name"])')
[ "${#libraries[@]}" -gt 0 ] || die "lakefile.toml declares no lean_lib"

shopt -s nullglob
no_products() {
  local p
  for p in .lake/build .lake/packages/*/.lake; do [ ! -e "$p" ] && [ ! -L "$p" ] || return 1; done
}

case "$operation" in
  build)
    no_products || die "the producer needs a workspace without build products"
    for targets in "" "${libraries[*]}"; do
      # shellcheck disable=SC2086 # targets is a word list: empty builds the default targets.
      output="$(lake build $targets 2>&1)" || { printf '%s\n' "$output"; die "lake build ${targets:-(default targets)} failed"; }
      if has_match -i warning <<< "$output"; then
        printf '%s\n' "$output"
        echo "::error::Build produced warnings"
        die "lake build ${targets:-(default targets)} produced warnings"
      fi
    done
    git diff --quiet HEAD -- || die "the build changed tracked inputs"
    [ -d .lake/build ] || die "the build left no .lake/build"
    members=(.lake/build .lake/packages/*/.lake)
    tar --zstd -cf "$archive" "${members[@]}"
    digest="$(sha256sum "$archive")"
    {
      echo "name=$key-${GITHUB_RUN_ATTEMPT:?}"
      echo "key=$key"
      echo "sha256=${digest%% *}"
    } >> "${GITHUB_OUTPUT:?}"
    echo "shared build: packed ${members[*]} as $key (sha256 ${digest%% *})"
    ;;
  restore)
    [ "$key" = "${PROOF_BUILD_KEY:?}" ] || die "source or toolchain identity mismatch (have $key, the Spec build packed $PROOF_BUILD_KEY)"
    [[ "${PROOF_BUILD_SHA256:?}" =~ ^[0-9a-f]{64}$ ]] || die "invalid archive digest"
    [ -f "$archive" ] || die "archive missing"
    printf '%s  %s\n' "$PROOF_BUILD_SHA256" "$archive" | sha256sum --check --status || die "archive digest mismatch"
    no_products || die "the consumer needs a workspace without build products"
    tar --zstd -tf "$archive" | python3 -I -c '
import re, sys
ok = re.compile(r"\.lake/build(/.*)?|\.lake/packages/[^/]+/\.lake(/.*)?")
bad = [m for m in sys.stdin.read().splitlines() if not ok.fullmatch(m.rstrip("/")) or "/../" in m + "/"]
if bad:
    sys.exit("unexpected archive members: " + ", ".join(bad[:5]))' || die "archive members outside the build products"
    tar --zstd --no-same-owner -xf "$archive" || { rm -rf .lake/build .lake/packages/*/.lake; die "unpacking failed"; }
    for targets in "" "${libraries[*]}"; do
      # shellcheck disable=SC2086
      if ! lake --no-build --rehash build $targets; then
        rm -rf .lake/build .lake/packages/*/.lake
        die "the restored build is not current for ${targets:-the default targets}"
      fi
    done
    echo "shared build: restored $key"
    ;;
  *) die "unknown operation: $operation" ;;
esac
