#!/usr/bin/env bash
# THE JOBS THAT READ THE LEAN BUILD READ THE LEAN BUILD JOB'S EXACT PRODUCTS, NEVER A STALE OR
# MISMATCHED BUILD (R-0724 item 4).
#
# CI builds the Lean workspace once, in the Lean build job. Spec build and the proof jobs (axioms,
# trust ban, kernel replay, external re-check) reuse that build instead of each building it again.
#
#   shared_build.sh build   ARCHIVE   Lean build job: build the default targets and every lean_lib of
#                                     lakefile.toml, warnings refused; pack the build products into
#                                     ARCHIVE; write name, key and sha256 to $GITHUB_OUTPUT.
#   shared_build.sh restore ARCHIVE   each consuming job, with PROOF_BUILD_KEY and PROOF_BUILD_SHA256
#                                     from the Lean build job's outputs: verify, unpack, and confirm
#                                     with Lake that every product is current without building.
#
# Why a consumer cannot read a stale or mismatched build:
#   * key = the checked-out commit (which must be $GITHUB_SHA, with a clean tree) + a hash of the
#     toolchain actually installed (lean-toolchain, lean/lake versions, OS and machine, and every file
#     under the toolchain's bin/ and lib/). The consumer recomputes the key in its own job and
#     refuses any difference: another commit, another toolchain, another machine type.
#   * Nothing can redirect Lean or Lake away from that toolchain and those sources: the Lean and
#     Lake override variables and .lake/package-overrides.json are refused, Lake's cache is off
#     (LAKE_NO_CACHE=true, LAKE_ARTIFACT_CACHE=false, --no-cache). Lake 4.35 has no --offline; the
#     restore never fetches because --no-build stops at the first product that is not current.
#   * The archive's SHA-256 travels in the producing job's outputs and is checked before unpacking.
#     GitHub scopes the artifact to this workflow run; the producing attempt is in its name, so a
#     rerun of a consuming job reads the artifact of the Lean build it depends on.
#   * The archive holds only regular files and directories under .lake/build and
#     .lake/packages/<name>/.lake, for a package whose verified sources are present; no link,
#     device, absolute path or `.`/`..` component. Dependency sources come from
#     ./.github/actions/lake-packages in each job, verified against lake-manifest.json.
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
case "$operation" in build|restore) ;; *) die "unknown operation: $operation" ;; esac

# --- inputs: this commit, this toolchain, no overrides -------------------------------------------
head="$(git rev-parse HEAD)"
expected="$(git rev-parse --verify --quiet "${GITHUB_SHA:?}^{commit}")" || die "checkout SHA differs from the workflow SHA"
[ "$head" = "$expected" ] || die "checkout SHA differs from the workflow SHA"
git diff --quiet HEAD -- || die "tracked files differ from the checkout"
[ -z "$(git ls-files --others --exclude-standard -- '*.lean' '*.toml' '*.json')" ] || die "untracked Lean or Lake inputs"
[ ! -e .lake/package-overrides.json ] || die "Lake package overrides are present (.lake/package-overrides.json)"
for v in LEAN LEAN_PATH LEAN_SRC_PATH LEAN_SYSROOT LEAN_GITHASH LEAN_CC ELAN_TOOLCHAIN \
         LAKE LAKE_HOME LAKE_CONFIG LAKE_PKG_URL_MAP LAKE_CACHE_DIR $(compgen -e | grep '^LAKE_OVERRIDE' || true); do
  [ -z "${!v+set}" ] || die "Lean or Lake override variable $v is set"
done
[ "${LAKE_NO_CACHE:-true}" = true ] && [ "${LAKE_ARTIFACT_CACHE:-false}" = false ] || die "the Lake cache must be off"
export LAKE_NO_CACHE=true
export LAKE_ARTIFACT_CACHE=false

toolchain_identity() {
  local sysroot
  sysroot="$(lean --print-prefix)" || return 1
  [ -n "$sysroot" ] && [ -x "$sysroot/bin/lean" ] && [ -x "$sysroot/bin/lake" ] || return 1
  [ "$(lake --version)" = "$("$sysroot/bin/lake" --version)" ] || return 1  # lake is this toolchain's
  cat lean-toolchain && lean --version && lake --version && uname -s -m || return 1
  # Relative paths keep the key independent of the runner's home directory.
  (cd "$sysroot" && find -L bin lib \( -type f -o -type l \) -print0 | LC_ALL=C sort -z | xargs -0 sha256sum)
}
identity="$(toolchain_identity | sha256sum)" || die "cannot read the toolchain identity"
key="concrete-lake-build-$head-${identity%% *}"

# Every lean_lib of lakefile.toml, so a library added later is covered without a second list.
libraries_out="$(python3 -I -c '
import sys, tomllib
for lib in tomllib.load(open("lakefile.toml", "rb")).get("lean_lib", []):
    print(lib["name"])')" || die "cannot read the libraries of lakefile.toml"
mapfile -t libraries <<< "$libraries_out"
[ -n "${libraries[0]}" ] || die "lakefile.toml declares no lean_lib"

shopt -s nullglob
no_products() {
  local p
  for p in .lake/build .lake/packages/*/.lake; do [ ! -e "$p" ] && [ ! -L "$p" ] || return 1; done
}
# An archive may hold read-only directories (0500), which rm -rf cannot empty; make them writable first.
remove_products() {
  local p
  for p in .lake/build .lake/packages/*/.lake; do
    if [ -L "$p" ]; then rm -f "$p" || die "could not remove $p"
    elif [ -e "$p" ]; then { chmod -R u+rwX "$p" && rm -rf "$p"; } || die "could not remove $p"; fi
  done
}

if [ "$operation" = build ]; then
  [[ "${GITHUB_RUN_ATTEMPT:-}" =~ ^[1-9][0-9]*$ ]] || die "GITHUB_RUN_ATTEMPT is not a run attempt"
  [ -n "${GITHUB_OUTPUT:-}" ] && [ -w "$GITHUB_OUTPUT" ] || die "GITHUB_OUTPUT is not writable"
  no_products || die "the producer needs a workspace without build products"
  # The default targets, then every library; warnings fail the build, and a logged warning is
  # refused as well.
  for targets in default libraries; do
    args=()
    [ "$targets" = default ] || args=("${libraries[@]}")
    output="$(lake --no-cache --wfail --log-level=warning build "${args[@]}" 2>&1)" \
      || { printf '%s\n' "$output"; die "lake build of the $targets targets failed"; }
    if has_match -i warning <<< "$output"; then
      printf '%s\n' "$output"
      echo "::error::Build produced warnings"
      die "lake build of the $targets targets produced warnings"
    fi
  done
  git diff --quiet HEAD -- || die "the build changed tracked inputs"
  [ -d .lake/build ] || die "the build left no .lake/build"
  members=(.lake/build .lake/packages/*/.lake)
  tar --zstd -cf "$archive" "${members[@]}"
  digest="$(sha256sum "$archive")"
  {
    echo "name=$key-$GITHUB_RUN_ATTEMPT"
    echo "key=$key"
    echo "sha256=${digest%% *}"
  } >> "$GITHUB_OUTPUT"
  echo "shared build: packed ${members[*]} as $key (sha256 ${digest%% *})"
  exit 0
fi

# --- restore -------------------------------------------------------------------------------------
[ "$key" = "${PROOF_BUILD_KEY:?}" ] || die "source or toolchain identity mismatch (have $key, the Lean build packed $PROOF_BUILD_KEY)"
[[ "${PROOF_BUILD_SHA256:?}" =~ ^[0-9a-f]{64}$ ]] || die "invalid archive digest"
[ -f "$archive" ] || die "archive missing"
printf '%s  %s\n' "$PROOF_BUILD_SHA256" "$archive" | sha256sum --check --status || die "archive digest mismatch"
no_products || die "the consumer needs a workspace without build products"
# Every member, read from the decompressed stream by tarfile: its type and its path.
zstd -dc "$archive" | python3 -I -c '
import os, re, sys, tarfile
allowed = re.compile(r"\.lake/build(/.*)?|\.lake/packages/([^/]+)/\.lake(/.*)?")
found_build = False
with tarfile.open(fileobj=sys.stdin.buffer, mode="r|") as tar:
    for m in tar:
        parts = m.name.split("/")
        if m.name.startswith("/") or any(p in ("", ".", "..") for p in parts):
            sys.exit(f"member path not allowed: {m.name!r}")
        if not (m.isfile() or m.isdir()):
            sys.exit(f"member is not a regular file or directory: {m.name!r}")
        match = allowed.fullmatch(m.name)
        if not match:
            sys.exit(f"member outside the build products: {m.name!r}")
        pkg = match.group(2)
        if pkg is not None:
            src = os.path.join(".lake/packages", pkg)
            if os.path.islink(src) or not os.path.isdir(src):
                sys.exit(f"member for a package without verified sources: {m.name!r}")
        found_build = found_build or m.name.split("/")[:2] == [".lake", "build"]
if not found_build:
    sys.exit("the archive holds no .lake/build")' || die "archive members not allowed"
tar --zstd --no-same-owner --no-same-permissions -xf "$archive" || { remove_products; die "unpacking failed"; }
for targets in default libraries; do
  args=()
  [ "$targets" = default ] || args=("${libraries[@]}")
  if ! lake --no-cache --no-build --rehash build "${args[@]}"; then
    remove_products
    die "the restored build is not current for the $targets targets"
  fi
done
echo "shared build: restored $key"
