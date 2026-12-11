#!/usr/bin/env bash
# Shared native build policy. Input/output names and link order are fixed, relative to cwd.
# Use the pinned Nix compiler; discard ambient compiler/linker flags and wrapper injections.
set -euo pipefail
: "${CONCRETE_SLICE0_CLANG:?run inside nix develop}"
case "$(uname -s)-$(uname -m)" in
  Linux-x86_64) target=x86_64-linux; link=(-Wl,--build-id=none) ;;
  Linux-aarch64) target=aarch64-linux; link=(-Wl,--build-id=none) ;;
  Darwin-arm64) target=aarch64-macos; link=(-Wl,-no_uuid) ;;
  *) echo 'slice0_native: unsupported target' >&2; exit 2 ;;
esac
if [ "${1:-}" = target ]; then echo "$target"; exit; fi
# `control DIRECTORY` links DIRECTORY/control.s alone into control.exe, under the same policy: the run
# checks' controls (slice0_artifacts.sh) are hand-written assembly built exactly like the examples.
control=0
if [ "${1:-}" = control ] && [ "$#" = 2 ]; then control=1; set -- "$2" -; fi
# The public driver invokes bound mode only inside its private publication staging directory.
bound=0
verify=0
case "${1:-}" in
  bound) bound=1; shift ;;
  verify) verify=1; shift ;;
esac
# `sanitize` builds only llvm.san.exe: the LLVM example with ASan (README gate 10; no UBSan, see there).
[ "$#" = 2 ] || { [ "$#" = 3 ] && [[ "$3" = llvm || "$3" = lcb || "$3" = sanitize ]]; } ||
  { echo 'usage: slice0_native.sh DIRECTORY LCB [llvm|lcb|sanitize] | control DIRECTORY | {bound|verify} STAGING-DIRECTORY LCB [llvm|lcb] | target' >&2; exit 2; }
if [ "${3:-}" = sanitize ] && { [ "$bound" = 1 ] || [ "$verify" = 1 ]; }; then
  echo 'slice0_native: sanitize builds only outside bound and verify modes' >&2
  exit 2
fi
lcb=$2
lib=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
# check_failed MESSAGE: a bound or verify check rejects the build (a digest, an inventory or the
# retained file set differs): exit 9 with a `slice0_native: check failed:` line, the one outcome
# that is the build's own (native_class in slice0_sources.sh); any other failure (the compiler,
# the linker, LCB, a copy) keeps its tool's status and is a tool failure.
check_failed() {
  echo "slice0_native: check failed: $1" >&2
  exit 9
}
# differs CMD...: whether CMD (cmp or diff) read its inputs and found them different (its exit 1);
# its exit 0 is false. Any other status is no comparison (a missing or unreadable input): this
# script exits 2, a tool failure for native_class, never `check failed`. (The gates' own
# bounded_compare, lib/bounded.sh, records in the calling gate's log; this script runs as a
# separate process of a gate, read only through its status and native_class.)
differs() {
  local rc=0
  "$@" || rc=$?
  case "$rc" in
    0) return 1 ;;
    1) return 0 ;;
  esac
  echo "slice0_native: $1 exited $rc: no comparison" >&2
  exit 2
}
# inventory_differs INVENTORY: whether the files INVENTORY lists (relative to the current
# directory) are missing, not regular files, or have other SHA-256 digests than it records, as
# sha256sum writes them, naming each such file on stderr as `sha256sum -c` does (`NAME: FAILED`).
# Digests that cannot be computed exit 2 (a tool failure). `sha256sum -c`, whose exit 1 is both a
# digest that differs and a file it cannot read, is not used.
inventory_differs() {
  local name
  local digests
  local -a names=()
  while read -r _ name; do names+=("$name"); done <"$1"
  for name in "${names[@]}"; do
    if [ ! -f "$name" ] || [ -L "$name" ]; then echo "$name: FAILED open or read" >&2; return 0; fi
  done
  digests=$(sha256sum -- "${names[@]}") || { echo "slice0_native: sha256sum failed: no digests" >&2; exit 2; }
  differs cmp -s -- "$1" - <<<"$digests" || return 1
  # The decision is cmp's; this only names the files whose digests differ.
  awk 'NR == FNR { listed[$2] = $1; next } listed[$2] != $1 { print $2 ": FAILED" }' "$1" - <<<"$digests" >&2 || true
}
writer="$lib/slice0_write.py"
if [ "$verify" = 1 ]; then
  # The caller supplies the catalog receipt on stdin for the exact directory comparison.
  # Replay the complete retained build with the independently configured, pinned compiler.
  # Compare fixed inventories and their contents. A successful exit from the candidate
  # linker confers no authority to add an image to the publication.
  : "${CONCRETE_SLICE0_REFERENCE_CLANG:?run inside nix develop}"
  [[ "$CONCRETE_SLICE0_REFERENCE_CLANG" = /* ]] || exit 2
  stage=$(cd -- "$1" && pwd -P)
  replay=$(mktemp -d "$(dirname -- "$stage")/.concrete-replay.XXXXXXXX")
  trap 'rm -rf -- "$replay"' EXIT
  python3 "$writer" "$replay/runtime-premises.txt"
  backends=()
  if [ "${3:-}" != lcb ]; then
    cp -- "$stage/component.ll" "$stage/launcher.ll" "$replay/"
    backends+=(llvm)
  fi
  if [ "${3:-}" != llvm ]; then
    cp -- "$stage/lcb_body.s" "$stage/lcb_rt.ssa" "$replay/"
    backends+=(lcb)
  fi
  CONCRETE_SLICE0_CLANG="$CONCRETE_SLICE0_REFERENCE_CLANG" \
    bash "${BASH_SOURCE[0]}" bound "$replay" "$lcb" "${@:3}"
  cd -- "$stage"
  for backend in "${backends[@]}"; do
    inventory="$backend.link.sha256"
    if differs cmp -s -- "$replay/$inventory" "$inventory"; then
      check_failed "$backend retained build differs from pinned replay"
    fi
    if inventory_differs "$replay/$inventory"; then check_failed "$backend retained files differ from their inventory"; fi
    if [ ! -x "$backend.exe" ]; then
      check_failed "$backend image is not executable"
    fi
  done
  # Enforce the retained file set as well as the digests, including rejecting symlinks.
  diff_rc=0
  diff -qr --no-dereference -- "$replay" "$stage" >&2 || diff_rc=$?
  [ "$diff_rc" != 1 ] || check_failed "the retained file set differs from the pinned replay"
  exit "$diff_rc"
fi
cd -- "$1"
# Fixed epoch rather than wall clock or caller environment. No debug data is requested, and
# prefix maps also cover future debug additions. Separate objects avoid random linker temp names.
# The macOS build passes --target explicitly (below); nixpkgs' cc-wrapper then prints a generic
# multi-target warning on stderr. Its documented switch silences only that message, so the build
# stays quiet and callers can keep requiring empty stderr.
clean=(env -i "PATH=$PATH" "HOME=$HOME" "TMPDIR=${TMPDIR:-/tmp}"
  LC_ALL=C TZ=UTC SOURCE_DATE_EPOCH=1 ZERO_AR_DATE=1 NIX_CC_WRAPPER_SUPPRESS_TARGET_WARNING=1)
cc=("${clean[@]}" "$CONCRETE_SLICE0_CLANG" --no-default-config
  -O0 -g0 -w "-ffile-prefix-map=$PWD=." "-fdebug-prefix-map=$PWD=."
  -fdebug-compilation-dir=.)
# Do not derive the deployment target from the macOS version on the build host.
[ "$target" != aarch64-macos ] || cc+=(--target=arm64-apple-macosx15.0 -mmacosx-version-min=15.0)
# A registered build (`concrete build`'s output) is the split component.ll and launcher.ll pair;
# a hand-written BIR example is the single module llvm.ll.
if [ -e component.ll ]; then modules=(component launcher); else modules=(llvm); fi
if [ "${3:-}" = sanitize ]; then
  # ASan instruments only functions carrying `sanitize_address`, which clang's C front end adds and
  # the printed IR does not; the sanitizer build adds it to every definition (MODULE.san.ll).
  san=(-fsanitize=address -fno-sanitize-recover=all)
  objects=()
  for module in "${modules[@]}"; do
    sed -E 's/^(define .*) \{$/\1 sanitize_address {/' "$module.ll" >"$module.san.ll"
    [ "$(grep -c '^define ' "$module.san.ll")" = "$(grep -c '^define .* sanitize_address {$' "$module.san.ll")" ] ||
      { echo 'slice0_native: a definition lacks sanitize_address' >&2; exit 1; }
    "${cc[@]}" "${san[@]}" -c "$module.san.ll" -o "$module.san.o"
    objects+=("$module.san.o")
  done
  "${cc[@]}" "${san[@]}" "${link[@]}" "${objects[@]}" -o llvm.san.exe
  exit
fi
if [ "$control" = 1 ]; then
  "${cc[@]}" -c control.s -o control.o
  "${cc[@]}" "${link[@]}" control.o -o control.exe
  exit
fi
if [ "${3:-}" != lcb ]; then
  if [ "$bound" = 1 ]; then
    sha256sum component.ll launcher.ll >llvm.link.sha256
    "${cc[@]}" -c component.ll -o component.o
    sha256sum component.o >>llvm.link.sha256
    "${cc[@]}" -c launcher.ll -o launcher.o
    sha256sum launcher.o >>llvm.link.sha256
    if inventory_differs llvm.link.sha256; then check_failed "an llvm link input changed during the build"; fi
    "${cc[@]}" "${link[@]}" component.o launcher.o -o llvm.exe
    if inventory_differs llvm.link.sha256; then check_failed "an llvm link input changed during the link"; fi
    sha256sum llvm.exe >>llvm.link.sha256
  else
    objects=()
    for module in "${modules[@]}"; do
      "${cc[@]}" -c "$module.ll" -o "$module.o"
      objects+=("$module.o")
    done
    "${cc[@]}" "${link[@]}" "${objects[@]}" -o llvm.exe
  fi
fi
if [ "${3:-}" != llvm ]; then
  if [ "$bound" = 1 ]; then sha256sum lcb_body.s lcb_rt.ssa >lcb.link.sha256; fi
  "${cc[@]}" -c lcb_body.s -o lcb_body.o
  if [ "$bound" = 1 ]; then sha256sum lcb_body.o >>lcb.link.sha256; fi
  rm -f -- lcb_rt.s
  "${clean[@]}" "$lcb" -t "$target" lcb_rt.ssa -o - | python3 "$writer" lcb_rt.s
  if [ "$bound" = 1 ]; then sha256sum lcb_rt.s >>lcb.link.sha256; fi
  "${cc[@]}" -c lcb_rt.s -o lcb_rt.o
  if [ "$bound" = 1 ]; then
    sha256sum lcb_rt.o >>lcb.link.sha256
    if inventory_differs lcb.link.sha256; then check_failed "an lcb link input changed during the build"; fi
  fi
  "${cc[@]}" "${link[@]}" lcb_body.o lcb_rt.o -o lcb.exe
  if [ "$bound" = 1 ]; then
    if inventory_differs lcb.link.sha256; then check_failed "an lcb link input changed during the link"; fi
    sha256sum lcb.exe >>lcb.link.sha256
  fi
fi
