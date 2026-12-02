#!/usr/bin/env bash
# NO PROOF JOB READS A STALE OR MISMATCHED LEAN BUILD (R-0724 item 4).
#
# scripts/proofs/shared_build.sh packs the Spec build job's Lean build and restores it in the proof
# jobs. This gate runs it offline, without Lean or GitHub, in disposable repositories with a fake
# `lean` and `lake`: the fake lake's products record a hash of the sources they were built from, and
# its --no-build refuses products whose recorded hash differs, as Lake's traces do.
#
# Controls: the producer packs only build products and publishes name, key and digest (positive); an
# independent checkout with its own dependency sources restores the exact bytes (positive). Refused,
# each leaving no build products behind: a missing archive, altered bytes, another commit, a modified
# tracked file, a Lean environment override, another toolchain, a workspace that already has build
# products, an archive member outside the build products, and products that are out of date for the
# sources. The producer refuses a workspace with build products and a build that warns.
set -uo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib/gate_env.sh" || exit 2
ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
source "$ROOT_DIR/scripts/checks/lib/git_sandbox.sh" || exit 2
TMP="$(mktemp -d)" || exit 2
trap 'rm -rf "$TMP"' EXIT
git_sandbox "$TMP/gitconfig"
PASS=0; FAIL=0
ok(){ echo "  ok   $1"; PASS=$((PASS+1)); }
no(){ echo "  FAIL $1"; FAIL=$((FAIL+1)); }

# The fake toolchain: lean reports a sysroot whose files are part of the key; lake builds products
# that carry the hash of the workspace sources and the dependency source, and --no-build checks it.
SYSROOT="$TMP/toolchain"
mkdir -p "$SYSROOT/bin" "$SYSROOT/lib"
printf 'runtime 1\n' > "$SYSROOT/lib/runtime"
cat > "$SYSROOT/bin/lean" <<'EOF'
#!/usr/bin/env bash
case "$1" in
  --print-prefix) echo "$FIXTURE_SYSROOT" ;;
  --version) echo "fixture lean" ;;
  *) exit 2 ;;
esac
EOF
cat > "$SYSROOT/bin/lake" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
sources() { cat *.lean lakefile.toml .lake/packages/dep/Dep.lean | sha256sum | cut -d' ' -f1; }
case "$*" in
  --version) echo "fixture lake" ;;
  build|"build "*)
    mkdir -p .lake/build/lib .lake/packages/dep/.lake/build
    sources > .lake/build/lib/trace
    printf 'dep built\n' > .lake/packages/dep/.lake/build/Dep.olean
    [ "${FIXTURE_WARN:-}" != 1 ] || echo "warning: unused variable"
    echo "Build completed successfully" ;;
  "--no-build --rehash build"|"--no-build --rehash build "*)
    [ -f .lake/build/lib/trace ] && [ "$(cat .lake/build/lib/trace)" = "$(sources)" ] \
      && [ -f .lake/packages/dep/.lake/build/Dep.olean ] || { echo "error: target is not up to date" >&2; exit 3; } ;;
  *) echo "fake lake: unexpected: $*" >&2; exit 2 ;;
esac
EOF
chmod +x "$SYSROOT/bin/lean" "$SYSROOT/bin/lake"
export FIXTURE_SYSROOT="$SYSROOT"
export PATH="$SYSROOT/bin:$PATH"

# A workspace: the script and its libraries, a lakefile with two lean_lib, and dependency sources
# under .lake/packages (ignored, as ./.github/actions/lake-packages leaves them).
workspace() { # dir
  mkdir -p "$1/scripts/proofs" "$1/scripts/checks/lib" "$1/.lake/packages/dep"
  cp "$ROOT_DIR/scripts/proofs/shared_build.sh" "$1/scripts/proofs/"
  cp "$ROOT_DIR/scripts/checks/lib/"{gate_env,has_match,limits}.sh "$1/scripts/checks/lib/"
  printf 'leanprover/lean4:fixture\n' > "$1/lean-toolchain"
  printf 'name = "fixture"\n[[lean_lib]]\nname = "Spec"\n[[lean_lib]]\nname = "Evidence"\n' > "$1/lakefile.toml"
  printf 'def spec := 1\n' > "$1/Spec.lean"
  printf '.lake\n' > "$1/.gitignore"
  printf 'def dep := 1\n' > "$1/.lake/packages/dep/Dep.lean"
}
P="$TMP/producer"
workspace "$P"
git -C "$P" init -q && git -C "$P" add . && git -C "$P" -c user.name=Fixture -c user.email=fixture@example.invalid commit -qm fixture
export GITHUB_SHA GITHUB_RUN_ATTEMPT=1
export GITHUB_OUTPUT="$TMP/outputs"
GITHUB_SHA="$(git -C "$P" rev-parse HEAD)"
ARCHIVE="$TMP/lake-build.tar.zst"

echo "=== producer ==="
if bash "$P/scripts/proofs/shared_build.sh" build "$ARCHIVE" > "$TMP/pack.log" 2>&1; then
  PROOF_BUILD_KEY="$(sed -n 's/^key=//p' "$GITHUB_OUTPUT")"
  PROOF_BUILD_SHA256="$(sed -n 's/^sha256=//p' "$GITHUB_OUTPUT")"
  name="$(sed -n 's/^name=//p' "$GITHUB_OUTPUT")"
  members="$(tar --zstd -tf "$ARCHIVE" | sed 's#/$##' | grep -vE '^\.lake/build/|^\.lake/packages/dep/\.lake/' | LC_ALL=C sort | tr '\n' ' ')"
  if [ "$PROOF_BUILD_KEY" != "${PROOF_BUILD_KEY#concrete-lake-build-$GITHUB_SHA-}" ] && [ "$name" = "$PROOF_BUILD_KEY-1" ] \
     && [[ "$PROOF_BUILD_SHA256" =~ ^[0-9a-f]{64}$ ]] && [ "$members" = ".lake/build .lake/packages/dep/.lake " ]; then
    ok "the producer packs only build products and publishes name, key (commit and toolchain) and digest"
  else no "producer outputs: key '$PROOF_BUILD_KEY', name '$name', members '$members'"; fi
else no "the producer failed"; sed 's/^/      /' "$TMP/pack.log"; fi
export PROOF_BUILD_KEY PROOF_BUILD_SHA256

W="$TMP/warns"; workspace "$W"; git -C "$W" init -q && git -C "$W" add . && git -C "$W" -c user.name=Fixture -c user.email=fixture@example.invalid commit -qm fixture
if GITHUB_SHA="$(git -C "$W" rev-parse HEAD)" GITHUB_OUTPUT="$TMP/warn-out" FIXTURE_WARN=1 \
   bash "$W/scripts/proofs/shared_build.sh" build "$TMP/warn.tar.zst" > "$TMP/warn.log" 2>&1 \
   || [ -e "$TMP/warn.tar.zst" ] || ! grep -Fq "produced warnings" "$TMP/warn.log"; then
  no "a build that warns: not refused for its warnings"; sed 's/^/      /' "$TMP/warn.log"
else ok "the producer refuses a build that warns"; fi
if bash "$P/scripts/proofs/shared_build.sh" build "$TMP/again.tar.zst" > "$TMP/again.log" 2>&1 \
   || ! grep -Fq "without build products" "$TMP/again.log"; then
  no "the producer did not refuse existing build products"; sed 's/^/      /' "$TMP/again.log"
else ok "the producer refuses a workspace that already has build products"; fi

echo "=== consumer ==="
C="$TMP/consumer"
git clone -q "$P" "$C"
mkdir -p "$C/.lake/packages/dep" && printf 'def dep := 1\n' > "$C/.lake/packages/dep/Dep.lean"
restore() { bash "$C/scripts/proofs/shared_build.sh" restore "${1:-$ARCHIVE}"; }
clean() { rm -rf "$C/.lake/build" "$C/.lake/packages/dep/.lake"; }
refuse() { # expected-reason [archive]
  clean
  if restore "${2:-}" > "$TMP/log" 2>&1 || ! grep -Fq -- "$1" "$TMP/log"; then
    no "expected a refusal: $1"; sed 's/^/      /' "$TMP/log"
  elif [ -e "$C/.lake/build" ] || [ -e "$C/.lake/packages/dep/.lake" ]; then
    no "refused ($1) but left build products"
  else ok "refused: $1"; fi
}

refuse "archive missing" "$TMP/missing.tar.zst"
cp "$ARCHIVE" "$TMP/altered.tar.zst"; printf x >> "$TMP/altered.tar.zst"
refuse "archive digest mismatch" "$TMP/altered.tar.zst"
GITHUB_SHA=0000000000000000000000000000000000000000 refuse "checkout SHA differs"
printf 'leanprover/lean4:other\n' > "$C/lean-toolchain"
refuse "tracked files differ"
git -C "$C" checkout -q -- lean-toolchain
LEAN_PATH=/elsewhere refuse "Lean environment overrides"
printf 'runtime 2\n' > "$SYSROOT/lib/runtime"
refuse "source or toolchain identity mismatch"
printf 'runtime 1\n' > "$SYSROOT/lib/runtime"

# Archives that pass the digest and key checks but must still be refused.
craft() { # dir archive [extra member]: re-pack a modified copy of the producer's archive
  tar --zstd -cf "$2" -C "$1" .lake/build .lake/packages/dep/.lake "${@:3}"
}
X="$TMP/crafted"; mkdir -p "$X"; tar --zstd -xf "$ARCHIVE" -C "$X"
mkdir -p "$X/extra"; printf 'not a product\n' > "$X/extra/file"
craft "$X" "$TMP/extra.tar.zst" extra
PROOF_BUILD_SHA256="$(sha256sum "$TMP/extra.tar.zst" | cut -d' ' -f1)" refuse "archive members outside the build products" "$TMP/extra.tar.zst"
rm -rf "$X/extra"; printf 'stale\n' > "$X/.lake/build/lib/trace"
craft "$X" "$TMP/stale.tar.zst"
PROOF_BUILD_SHA256="$(sha256sum "$TMP/stale.tar.zst" | cut -d' ' -f1)" refuse "the restored build is not current" "$TMP/stale.tar.zst"

clean; mkdir -p "$C/.lake/build"; printf 'leftover\n' > "$C/.lake/build/old"
if restore > "$TMP/log" 2>&1 || ! grep -Fq "without build products" "$TMP/log" || [ "$(cat "$C/.lake/build/old")" != leftover ]; then
  no "a workspace with build products was restored over"
else ok "refused: a workspace that already has build products (left as it was)"; fi

clean
if restore > "$TMP/log" 2>&1 && cmp -s "$P/.lake/build/lib/trace" "$C/.lake/build/lib/trace" \
   && cmp -s "$P/.lake/packages/dep/.lake/build/Dep.olean" "$C/.lake/packages/dep/.lake/build/Dep.olean"; then
  ok "an independent checkout with its own dependency sources restores the producer's exact bytes"
else no "the restore failed"; sed 's/^/      /' "$TMP/log"; fi

echo
echo "shared_build: PASS=$PASS FAIL=$FAIL"
[ "$FAIL" = 0 ]
