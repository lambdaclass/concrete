#!/usr/bin/env bash
# NO JOB READS A STALE OR MISMATCHED LEAN BUILD (R-0724 item 4).
#
# scripts/proofs/shared_build.sh packs the Lean build job's build and restores it in the jobs that read
# it. This gate runs it offline, without Lean or GitHub, in disposable repositories with a fake `lean`
# and `lake`. The fake lake accepts only the invocations the script must make (Lake cache off, warnings
# fatal); it builds one product per target that records the hash of the sources it was built from,
# and its --no-build refuses a requested target whose product is missing or records other sources, as
# Lake's traces do. The fixture's lakefile has a library outside the default targets.
#
# Positive controls: the producer packs only build products and publishes name, key and digest; an
# independent checkout with its own dependency sources restores the exact bytes. Refused, each leaving
# no build products behind: a missing archive, altered bytes, another commit, a modified tracked file,
# Lean and Lake override variables, Lake package overrides, a Lake cache turned on, another toolchain,
# archive members that are links, devices, absolute or dotted paths, outside the build products or for
# a package without sources, an archive without .lake/build, and products out of date for the sources
# (a default target, a library outside the defaults, and under a read-only directory).
# The producer refuses a workspace with build products and a build that warns.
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
# The caller's environment must not decide a control.
unset LEAN LEAN_PATH LEAN_SRC_PATH LEAN_SYSROOT LEAN_GITHASH LEAN_CC ELAN_TOOLCHAIN LAKE LAKE_HOME \
  LAKE_CONFIG LAKE_PKG_URL_MAP LAKE_CACHE_DIR LAKE_NO_CACHE LAKE_ARTIFACT_CACHE
for v in $(compgen -e | grep '^LAKE_OVERRIDE' || true); do unset "$v"; done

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
[ "$*" = --version ] && { echo "fixture lake"; exit 0; }
[ "${LAKE_NO_CACHE:-}" = true ] && [ "${LAKE_ARTIFACT_CACHE:-}" = false ] || { echo "fake lake: cache on" >&2; exit 2; }
sources() { cat *.lean lakefile.toml .lake/packages/dep/Dep.lean | sha256sum | cut -d' ' -f1; }
case "$*" in
  "--no-cache --wfail --log-level=warning build"*) mode=build; shift 4 ;;
  "--no-cache --no-build --rehash build"*) mode=check; shift 4 ;;
  *) echo "fake lake: unexpected: $*" >&2; exit 2 ;;
esac
[ $# -gt 0 ] || set -- Spec  # the fixture's default target
for t in "$@"; do
  if [ "$mode" = build ]; then
    mkdir -p .lake/build/lib .lake/packages/dep/.lake/build
    sources > ".lake/build/lib/$t.trace"
    printf 'dep built\n' > .lake/packages/dep/.lake/build/Dep.olean
    [ "${FIXTURE_WARN:-}" != "$t" ] || echo "warning: unused variable in $t"
  elif [ ! -f ".lake/build/lib/$t.trace" ] || [ "$(cat ".lake/build/lib/$t.trace")" != "$(sources)" ] \
       || [ ! -f .lake/packages/dep/.lake/build/Dep.olean ]; then
    echo "error: $t is not up to date" >&2; exit 3
  fi
done
EOF
chmod +x "$SYSROOT/bin/lean" "$SYSROOT/bin/lake"
export FIXTURE_SYSROOT="$SYSROOT"
export PATH="$SYSROOT/bin:$PATH"

# A workspace: the script and its libraries, a lakefile whose default target is Spec and which also
# declares Evidence, and dependency sources under .lake/packages (ignored, as lake-packages leaves them).
workspace() { # dir
  mkdir -p "$1/scripts/proofs" "$1/scripts/checks/lib" "$1/.lake/packages/dep"
  cp "$ROOT_DIR/scripts/proofs/shared_build.sh" "$1/scripts/proofs/"
  cp "$ROOT_DIR/scripts/checks/lib/"{gate_env,has_match,limits}.sh "$1/scripts/checks/lib/"
  printf 'leanprover/lean4:fixture\n' > "$1/lean-toolchain"
  printf 'name = "fixture"\ndefaultTargets = ["Spec"]\n[[lean_lib]]\nname = "Spec"\n[[lean_lib]]\nname = "Evidence"\n' > "$1/lakefile.toml"
  printf 'def spec := 1\n' > "$1/Spec.lean"
  printf 'def evidence := 1\n' > "$1/Evidence.lean"
  printf '.lake\n' > "$1/.gitignore"
  printf 'def dep := 1\n' > "$1/.lake/packages/dep/Dep.lean"
  git -C "$1" init -q && git -C "$1" add . \
    && git -C "$1" -c user.name=Fixture -c user.email=fixture@example.invalid commit -qm fixture
}
P="$TMP/producer"
workspace "$P"
export GITHUB_SHA
GITHUB_SHA="$(git -C "$P" rev-parse HEAD)"
export GITHUB_RUN_ATTEMPT=1
export GITHUB_OUTPUT="$TMP/outputs"
: > "$GITHUB_OUTPUT"
ARCHIVE="$TMP/lake-build.tar.zst"

echo "=== producer ==="
if bash "$P/scripts/proofs/shared_build.sh" build "$ARCHIVE" > "$TMP/pack.log" 2>&1; then
  PROOF_BUILD_KEY="$(sed -n 's/^key=//p' "$GITHUB_OUTPUT")"
  PROOF_BUILD_SHA256="$(sed -n 's/^sha256=//p' "$GITHUB_OUTPUT")"
  name="$(sed -n 's/^name=//p' "$GITHUB_OUTPUT")"
  members="$(tar --zstd -tf "$ARCHIVE" | sed 's#/$##' | grep -vE '^\.lake/build/|^\.lake/packages/dep/\.lake/' | LC_ALL=C sort | tr '\n' ' ')"
  if [ "$PROOF_BUILD_KEY" != "${PROOF_BUILD_KEY#concrete-lake-build-$GITHUB_SHA-}" ] && [ "$name" = "$PROOF_BUILD_KEY-1" ] \
     && [[ "$PROOF_BUILD_SHA256" =~ ^[0-9a-f]{64}$ ]] && [ "$members" = ".lake/build .lake/packages/dep/.lake " ] \
     && [ -f "$P/.lake/build/lib/Evidence.trace" ]; then
    ok "the producer builds every library, packs only build products and publishes name, key and digest"
  else no "producer outputs: key '$PROOF_BUILD_KEY', name '$name', members '$members'"; fi
else no "the producer failed"; sed 's/^/      /' "$TMP/pack.log"; fi
export PROOF_BUILD_KEY PROOF_BUILD_SHA256

W="$TMP/warns"; workspace "$W"; : > "$TMP/warn-out"
if GITHUB_SHA="$(git -C "$W" rev-parse HEAD)" GITHUB_OUTPUT="$TMP/warn-out" FIXTURE_WARN=Evidence \
   bash "$W/scripts/proofs/shared_build.sh" build "$TMP/warn.tar.zst" > "$TMP/warn.log" 2>&1 \
   || [ -e "$TMP/warn.tar.zst" ] || ! grep -Fq "produced warnings" "$TMP/warn.log"; then
  no "a build that warns (in a library outside the defaults): not refused for its warnings"; sed 's/^/      /' "$TMP/warn.log"
else ok "the producer refuses a build that warns, in a library outside the default targets too"; fi
if bash "$P/scripts/proofs/shared_build.sh" build "$TMP/again.tar.zst" > "$TMP/again.log" 2>&1 \
   || ! grep -Fq "without build products" "$TMP/again.log"; then
  no "the producer did not refuse existing build products"; sed 's/^/      /' "$TMP/again.log"
else ok "the producer refuses a workspace that already has build products"; fi

echo "=== consumer ==="
C="$TMP/consumer"
git clone -q "$P" "$C"
mkdir -p "$C/.lake/packages/dep" && printf 'def dep := 1\n' > "$C/.lake/packages/dep/Dep.lean"
restore() { bash "$C/scripts/proofs/shared_build.sh" restore "${1:-$ARCHIVE}"; }
clean() { rm -rf "$C/.lake/build" "$C/.lake/packages/"*/.lake "$C/.lake/packages/unknown"; }
refuse() { # expected-reason [archive]
  clean
  if restore "${2:-}" > "$TMP/log" 2>&1 || ! grep -Fq -- "$1" "$TMP/log"; then
    no "expected a refusal: $1"; sed 's/^/      /' "$TMP/log"
  elif [ -e "$C/.lake/build" ] || [ -e "$C/.lake/packages/dep/.lake" ] || [ -e "$C/.lake/packages/unknown" ] \
       || [ -e "$C/.lake/packages/.lake" ]; then
    no "refused ($1) but left build products behind"
  else ok "refused: $1"; fi
}

refuse "archive missing" "$TMP/missing.tar.zst"
cp "$ARCHIVE" "$TMP/altered.tar.zst"; printf x >> "$TMP/altered.tar.zst"
refuse "archive digest mismatch" "$TMP/altered.tar.zst"
GITHUB_SHA=0000000000000000000000000000000000000000 refuse "checkout SHA differs"
printf 'leanprover/lean4:other\n' > "$C/lean-toolchain"
refuse "tracked files differ"
git -C "$C" checkout -q -- lean-toolchain
LEAN_PATH=/elsewhere refuse "override variable LEAN_PATH"
LEAN=/elsewhere/lean refuse "override variable LEAN "
LAKE_OVERRIDE_LEAN=1 refuse "override variable LAKE_OVERRIDE_LEAN"
LAKE_ARTIFACT_CACHE=true refuse "the Lake cache must be off"
printf '{}\n' > "$C/.lake/package-overrides.json"
refuse "Lake package overrides are present"
rm "$C/.lake/package-overrides.json"
printf 'runtime 2\n' > "$SYSROOT/lib/runtime"
refuse "source or toolchain identity mismatch"
printf 'runtime 1\n' > "$SYSROOT/lib/runtime"

# Archives that pass the digest and key checks but must still be refused: the producer's members plus
# one crafted member, written with tarfile and compressed with zstd.
craft() { # name kind [path]
  python3 -I - "$ARCHIVE" "$TMP/$1.tar" "$2" "${3:-}" <<'EOF'
import io, subprocess, sys, tarfile
src, dst, kind, path = sys.argv[1:]
raw = subprocess.run(["zstd", "-dc", src], check=True, capture_output=True).stdout
with tarfile.open(fileobj=io.BytesIO(raw)) as old, tarfile.open(dst, "w") as new:
    for m in old.getmembers():
        if kind == "nobuild" and m.name.startswith(".lake/build"):
            continue
        if kind == "readonly" and m.isdir() and m.name.rstrip("/") == ".lake/build/lib":
            m.mode = 0o500
        if kind in {"stale", "readonly"} and m.name.endswith(f"/{path or 'Spec'}.trace"):
            data = b"stale\n"; m.size = len(data); new.addfile(m, io.BytesIO(data)); continue
        new.addfile(m, old.extractfile(m) if m.isfile() else None)
    t = tarfile.TarInfo(path)
    if kind == "symlink": t.type, t.linkname = tarfile.SYMTYPE, "/etc/passwd"
    elif kind == "hardlink": t.type, t.linkname = tarfile.LNKTYPE, ".lake/build/lib/Spec.trace"
    elif kind == "device": t.type = tarfile.CHRTYPE
    elif kind == "file": t.size = 0
    else: t = None
    if t is not None:
        new.addfile(t, io.BytesIO(b"") if kind == "file" else None)
EOF
  zstd -q -f "$TMP/$1.tar" -o "$TMP/$1.tar.zst"
  CRAFT_SHA="$(sha256sum "$TMP/$1.tar.zst" | cut -d' ' -f1)"
}
for c in "symlink symlink .lake/build/lib/link|not a regular file" \
         "hardlink hardlink .lake/build/lib/hard|not a regular file" \
         "device device .lake/build/lib/dev|not a regular file" \
         "absolute file /tmp/escape|member path not allowed" \
         "dotdot file .lake/build/../../escape|member path not allowed" \
         "dot file .lake/packages/./.lake/x|member path not allowed" \
         "outside file extra/file|outside the build products" \
         "unknown file .lake/packages/unknown/.lake/x|package without verified sources"; do
  spec="${c%%|*}"; reason="${c#*|}"
  read -r name kind path <<< "$spec"
  craft "$name" "$kind" "$path"
  PROOF_BUILD_SHA256="$CRAFT_SHA" refuse "$reason" "$TMP/$name.tar.zst"
done
craft nobuild nobuild
PROOF_BUILD_SHA256="$CRAFT_SHA" refuse "the archive holds no .lake/build" "$TMP/nobuild.tar.zst"
craft stale stale Spec
PROOF_BUILD_SHA256="$CRAFT_SHA" refuse "not current for the default targets" "$TMP/stale.tar.zst"
craft stale-evidence stale Evidence
PROOF_BUILD_SHA256="$CRAFT_SHA" refuse "not current for the libraries targets" "$TMP/stale-evidence.tar.zst"
craft readonly readonly
PROOF_BUILD_SHA256="$CRAFT_SHA" refuse "not current for the default targets" "$TMP/readonly.tar.zst"
clean; printf 'def dep := 2\n' > "$C/.lake/packages/dep/Dep.lean"
refuse "the restored build is not current"
printf 'def dep := 1\n' > "$C/.lake/packages/dep/Dep.lean"

clean; mkdir -p "$C/.lake/build"; printf 'leftover\n' > "$C/.lake/build/old"
if restore > "$TMP/log" 2>&1 || ! grep -Fq "without build products" "$TMP/log" || [ "$(cat "$C/.lake/build/old")" != leftover ]; then
  no "a workspace with build products was restored over"
else ok "refused: a workspace that already has build products (left as it was)"; fi

clean
if restore > "$TMP/log" 2>&1 && diff -r "$P/.lake/build" "$C/.lake/build" > /dev/null \
   && cmp -s "$P/.lake/packages/dep/.lake/build/Dep.olean" "$C/.lake/packages/dep/.lake/build/Dep.olean"; then
  ok "an independent checkout with its own dependency sources restores the producer's exact bytes"
else no "the restore failed"; sed 's/^/      /' "$TMP/log"; fi

echo
echo "shared_build: PASS=$PASS FAIL=$FAIL"
[ "$FAIL" = 0 ]
