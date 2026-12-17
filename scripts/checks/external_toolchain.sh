#!/usr/bin/env bash
# Run the production external driver in a private fixture. Only the expensive executables are
# stubs: pin loading, cloning, publishing, dispatch and cache validation are the production code.
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib/gate_env.sh"
ROOT=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
source "$ROOT/scripts/checks/lib/git_sandbox.sh"
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
git_sandbox "$TMP/gitconfig"
BOUNDED_PARENT="$TMP"
source "$ROOT/scripts/checks/lib/bounded.sh"
# Check the actual probe toolchain before compiling even the first fixture.
CHECK_NAME=EXTERNAL-TOOLCHAIN
PROJECT_PIN=$(cat "$ROOT/lean-toolchain")
source "$ROOT/scripts/proofs/project_toolchain.sh"
cd "$ROOT"
select_project_toolchain "$PROJECT_PIN" || exit 2
# Rebuild a tiny real root with and without its leaf. The module-local anchor
# must survive loss of the import, including declarations from the private part.
mkdir "$TMP/omission"
(
  cd "$TMP/omission"
  export LEAN_PATH="$PWD"
  cat > Leaf.lean <<'LEAN'
module
public theorem leafProof : True := trivial
private theorem hiddenProof : True := trivial
LEAN
  printf 'import Leaf\n' > Root.lean
  printf 'import Root\n#check leafProof\n' > Check.lean
  : > names
  printf 'Leaf\nEmpty\n' > modules
  printf 'def emptyMarker := 0\n' > Empty.lean
  bounded_run 30 -- "$PROOF_LEAN" -o Empty.olean Empty.lean
  bounded_run 30 -- "$PROOF_LEAN" -o Leaf.olean Leaf.lean
  bounded_run 30 -- "$PROOF_LEAN" -o Root.olean Root.lean
  bounded_run 30 -- "$PROOF_LEAN" Check.lean
  bounded_run 30 -- "$PROOF_LEAN" --run "$ROOT/scripts/proofs/export_anchors.lean" names modules > before
  grep -qxF $'Leaf\ts9:leafProof' before
  grep -qF 's11:hiddenProof' before
  grep -qxF $'Leaf\tdone:2' before
  grep -qxF $'Empty\tdone:0' before
  printf 'import Init\n' > Root.lean
  bounded_run 30 -- "$PROOF_LEAN" -o Root.olean Root.lean
  rc=0
  bounded_run 30 -- "$PROOF_LEAN" Check.lean > omitted 2>&1 || rc=$?
  [ "$rc" = 1 ]
  grep -F 'Unknown identifier `leafProof`' omitted
  bounded_run 30 -- "$PROOF_LEAN" --run "$ROOT/scripts/proofs/export_anchors.lean" names modules > after
  cmp before after

  printf 'Concrete.«a\tb»\n' > unsafe-name
  for inputs in 'unsafe-name modules' 'names unsafe-name'; do
    rc=0
    bounded_run 30 -- "$PROOF_LEAN" --run "$ROOT/scripts/proofs/export_anchors.lean" $inputs > invalid 2>&1 || rc=$?
    [ "$rc" = 1 ]
    grep -qF 'control character in anchor name' invalid
  done
)
mkdir -p "$TMP/source" "$TMP/bin" "$TMP/project/scripts/checks/lib" "$TMP/project/scripts/proofs"
cp "$ROOT/scripts/proofs/"{external.sh,external.pins,lake_tool.sh,lib.sh,project_toolchain.sh,theorems.lean,export_anchors.lean,export_inventory.py} "$TMP/project/scripts/proofs/"
cp "$ROOT/scripts/checks/lib/"{gate_env.sh,git_sandbox.sh,has_match.sh,limits.sh} "$TMP/project/scripts/checks/lib/"
cp "$ROOT/lean-toolchain" "$TMP/project/"
# The driver compares the enumerated modules with the fixture's source inventory.
touch "$TMP/project/ConcreteSpecEvidence.lean" "$TMP/project/ConcreteSpec.lean" "$TMP/project/Concrete.lean"
mkdir "$TMP/project/ConcreteSpecEvidence" "$TMP/project/ConcreteSpec" "$TMP/project/Concrete"
touch "$TMP/project/ConcreteSpec/SpecificationOnly.lean" "$TMP/project/Concrete/CompilerOnly.lean"
printf 'ConcreteSpec.theorem000\t\n' > "$TMP/project/scripts/proofs/axioms.golden"
printf 'ConcreteSpec.theorem100\t\n' > "$TMP/project/scripts/proofs/evidence_axioms.golden"
printf 'Concrete.theorem100\t\n' > "$TMP/project/scripts/proofs/compiler_axioms.golden"
mkdir -p "$TMP/project/tests/golden"
TRUSTED="$TMP/project/tests/golden/slice0_trusted_base.txt"
{
  printf '%s\n' 'composed fixture [Concrete.Premises.Slice0LCBImage proved by Concrete.Slice0EndToEnd.registered_lcb_image]' \
    'composed fixture [Concrete.Premises.Slice0LLVMImage proved by Concrete.Slice0EndToEnd.registered_llvm_image]'
  printf '%s\n' 'theorem ConcreteSpec.Surface0.grammar0_ll1 axioms:'
  printf 'theorem Concrete.theorem%03d axioms:\n' $(seq 0 98) $(seq 101 191)
  printf 'theorem ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface0_%s axioms:\n' preservesLocated firstTrap
} > "$TRUSTED"
git -C "$TMP/source" init -q
cp "$TMP/project/lean-toolchain" "$TMP/source/lean-toolchain"
mkdir "$TMP/source/src"
printf 'const STACK_SIZE: usize = 16_777_216;\n' > "$TMP/source/src/lib.rs"
git -C "$TMP/source" add lean-toolchain src/lib.rs
git -C "$TMP/source" -c user.name=Control -c user.email=control@example.invalid commit -qm fixture
REV=$(git -C "$TMP/source" rev-parse HEAD)
# A separate source exercises dispatch when the tool differs from the project.
git clone -q "$TMP/source" "$TMP/conleche-source"
printf '%s\n' leanprover/lean4:v4.35.0-fixture > "$TMP/conleche-source/lean-toolchain"
git -C "$TMP/conleche-source" add lean-toolchain
git -C "$TMP/conleche-source" -c user.name=Control -c user.email=control@example.invalid commit -qm conleche-toolchain
CONLECHE_REV=$(git -C "$TMP/conleche-source" rev-parse HEAD)
# Retain the production pin names and syntax, replacing only fixture addresses/revisions.
python3 - "$TMP/project/scripts/proofs/external.pins" "$TMP/source" "$REV" "$TMP/conleche-source" "$CONLECHE_REV" <<'PY'
from pathlib import Path
import sys
p = Path(sys.argv[1])
s = p.read_text()
import re
s = re.sub(r'(?m)^([A-Z0-9]+)_URL=.*$', lambda m: m[1]+'_URL='+sys.argv[2], s)
s = re.sub(r'(?m)^([A-Z0-9]+)_REV=.*$', lambda m: m[1]+'_REV='+sys.argv[3], s)
s = re.sub(r'(?m)^CONLECHE_URL=.*$', 'CONLECHE_URL='+sys.argv[4], s)
s = re.sub(r'(?m)^CONLECHE_REV=.*$', 'CONLECHE_REV='+sys.argv[5], s)
s = re.sub(r'(?m)^CONLECHE_TOOLCHAIN=.*$', 'CONLECHE_TOOLCHAIN=leanprover/lean4:v4.35.0-fixture', s)
p.write_text(s)
PY
cp "$TMP/project/scripts/proofs/external.pins" "$TMP/pins"
# A small synthetic stream lets the production inventory and all later driver phases run.
# Only Lean and the independent checkers are stubbed; this is an environment/locking test.
python3 - "$TMP/stream.ndjson" "$TMP/compiler.ndjson" <<'CONTROL'
import json, sys
rows=[{"meta": {"exporter": {"name": "fixture", "version": "fixture"}, "format": {"version": "3.1.0"},
                "lean": {"githash": "fixture", "version": "4.35.0"}}},
      {"in":1,"str":{"pre":0,"str":"ConcreteSpec"}},
      {"ie":1,"sort":0}, {"natVal":0,"ie":2}, {"natVal":1,"ie":3},
      {"in":2,"str":{"pre":1,"str":"definition"}},
      {"def":{"name":2,"levelParams":[],"type":1,"value":2,"hints":"abbrev","safety":"safe","all":[]}}]
for i in range(101):
    rows += [{"in":i+3,"str":{"pre":1,"str":f"theorem{i:03}"}},
             {"thm":{"name":i+3,"levelParams":[],"type":1,"value":2+i%2,"all":[]}}]
with open(sys.argv[1], 'w') as f:
    for r in rows: f.write(json.dumps(r)+'\n')
rows[1]["str"]["str"] = "Concrete"
# Trusted-base dependencies are additional declarations. Keep theorem099 and
# theorem100 last for the isolated module and exporter omission controls.
dependencies = [
    {"in": 105, "str": {"pre": 0, "str": "Classical"}},
    {"in": 106, "str": {"pre": 105, "str": "choice"}},
    {"axiom": {"name": 106, "levelParams": [], "type": 1, "isUnsafe": False}},
]
next_index = 1000
for name in [f"Concrete.theorem{i:03}" for i in range(101, 192)] + [
    f"Concrete.Slice0EndToEnd.registered_{backend}_image" for backend in ("lcb", "llvm")
] + [
    f"ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface0_{suffix}"
    for suffix in ("preservesLocated", "firstTrap")
]:
    parent = 0
    for part in name.split("."):
        dependencies.append({"in": next_index, "str": {"pre": parent, "str": part}})
        parent = next_index
        next_index += 1
    dependencies.append({"thm": {"name": parent, "levelParams": [], "type": 1, "value": 2, "all": []}})
with open(sys.argv[2], 'w') as f:
    for r in rows[:-4] + dependencies + rows[-4:]:
        f.write(json.dumps(r)+'\n')
CONTROL
cat > "$TMP/artifact" <<'CONTROL'
#!/usr/bin/env bash
set -eu
[ "$ELAN_HOME" = "$CALLER_ELAN_HOME" ] || { echo 'CONTROL: artifact home changed' >&2; exit 98; }
flock -n "$FIXTURE_TOOLS/.lock" true || { echo 'CONTROL: artifact lock held' >&2; exit 99; }
case "$0" in
  */lean4export) echo exporter >> "$PHASE_LOG"; stream=$FIXTURE_STREAM
    [ "$1" = ConcreteSpecEvidence ] || stream=$FIXTURE_COMPILER_STREAM
    cat "$stream"; exit 0 ;;
  */con-leche) file=$3; kind=conleche ;;
  */nanoda_bin)
    # Every run gives nanoda's checking threads the arena's 256 MiB stack.
    [ "$(python3 -c 'import json,sys; print(json.load(open(sys.argv[1])).get("stack_size_bytes"))' "$1")" = 268435456 ] \
      || { echo 'CONTROL: nanoda run without the 256 MiB stack' >&2; exit 94; }
    file=$(python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["export_file_path"])' "$1"); kind=nanoda ;;
esac
FIXTURE_NAMESPACE=ConcreteSpec
[ "$PROOF_PKG" != Concrete ] || FIXTURE_NAMESPACE=Concrete
[ -s "$file" ] || exit 93
echo "$kind-$(basename "$(dirname "$file")")-$(basename "$file")" >> "$PHASE_LOG"
case "$file" in
  */swapped.ndjson)
    if [ "$kind" = conleche ]; then echo "type mismatch in theorem ${FIXTURE_NAMESPACE}.theorem001 "; else echo 'assertion failed: self.def_eq'; fi
    exit 1 ;;
  */cut.ndjson|*/dropped.ndjson)
    case "$kind-$(basename "$file")" in
      conleche-cut.ndjson) rc=3; diagnostic="con-leche: $file:1: expected ',' or '}' (byte 1)" ;;
      conleche-dropped.ndjson) rc=3; diagnostic="con-leche: $file:1: undefined expr index 1" ;;
      nanoda-cut.ndjson) rc=1; diagnostic='Error: EOF while parsing an object at line 1 column 1' ;;
      nanoda-dropped.ndjson) rc=101; diagnostic='assertion failed: (idx as usize) < self.dag.exprs.len()' ;;
    esac
    if [ "${FIXTURE_UNRELATED_FAILURE:-0}" = 1 ]; then diagnostic='could not open export: Permission denied'; fi
    echo "$diagnostic" >&2
    exit "$rc" ;;
esac
if [ "$kind" = conleche ]; then echo 'con-leche: accepted 101 declarations (--verified)'; else echo 'Checked 101 declarations with no errors'; fi
CONTROL
chmod +x "$TMP/artifact"
cat > "$TMP/bin/elan" <<'CONTROL'
#!/usr/bin/env bash
set -eu
if [ "$1" = --version ]; then
  [ "$ELAN_HOME" = "$CALLER_ELAN_HOME" ] || { echo 'CONTROL: caller home changed' >&2; exit 94; }
  if flock -n "$FIXTURE_TOOLS/.lock" true; then
  echo 'CONTROL: build lock missing' >&2; exit 99
fi
  echo 'elan fixture 1'; exit 0
fi
identity=$(printf '%s\n%s\n' "$(realpath "$0")" 'elan fixture 1' | sha256sum | cut -d' ' -f1)
[ "$ELAN_HOME" = "$FIXTURE_TOOLS/elan-$identity" ] || { echo 'CONTROL: tool home wrong' >&2; exit 93; }
if flock -n "$FIXTURE_TOOLS/.lock" true; then
  echo 'CONTROL: build lock missing' >&2; exit 99
fi
[ "$CALLER_ELAN_HOME" != "$ELAN_HOME" ]
[ "${ELAN_TOOLCHAIN+x}" != x ]
[ "${LEAN_PATH+x}" != x ]
[ "$#" = 6 ]
[ "$1 $2 $4 $5" = 'run --install lake build' ]
case "$6" in
  lean4export) expected=leanprover/lean4:v4.35.0 ;;
  con-leche) expected=leanprover/lean4:v4.35.0-fixture ;;
  *) exit 90 ;;
esac
[ "$3" = "$expected" ] && [ "$(cat lean-toolchain)" = "$expected" ] || {
  echo 'CONTROL: per-tool toolchain dispatch wrong' >&2; exit 90;
}
mkdir -p .lake/build/bin
cp "$FIXTURE_ARTIFACT" ".lake/build/bin/$6"
chmod +x ".lake/build/bin/$6"
mkdir -p "$ELAN_HOME"
touch "$ELAN_HOME/tool-build"
echo "$6" >> "$DISPATCH_LOG"
CONTROL
mkdir -p "$TMP/installation/bin"
cat > "$TMP/installation/bin/lake" <<'CONTROL'
#!/usr/bin/env bash
set -eu
[ "$ELAN_HOME" = "$CALLER_ELAN_HOME" ] || { echo 'CONTROL: caller home changed' >&2; exit 94; }
[ "${ELAN_TOOLCHAIN+x}" != x ]
[ "${LEAN_PATH+x}" != x ]
case "${0##*/} $*" in
  'lean --version') echo "Lean (version ${FIXTURE_INSTALL_LEAN_VERSION:-$FIXTURE_PIN_VERSION}, fixture, Release)"; exit 0 ;;
  'lake --version') echo "Lake version fixture (Lean version ${FIXTURE_INSTALL_LAKE_VERSION:-$FIXTURE_PIN_VERSION})"; exit 0 ;;
esac
mkdir -p "$FIXTURE_TOOLS"
flock -n "$FIXTURE_TOOLS/.lock" true || { echo 'CONTROL: caller lock held' >&2; exit 95; }
case "${0##*/} $*" in
  'lake build ConcreteSpec ConcreteSpecEvidence Concrete') echo project >> "$PHASE_LOG" ;;
  'lake setup-file '*)
    [ "$#" = 2 ]
    [ -f "$2" ]
    # Stand in for the resolved imports with a setup specific to this source.
    printf '%s\n' "$2" ;;
  'lake env env '*)
    [ "$6" = "$INSTALL_BIN/lean" ]
    shift
    LEAN_PATH=/fixture/lake/search/path exec "$@" ;;
  'lean --setup='*)
    [ "$#" = 2 ]
    [ "$1" = "--setup=$PROOF_SETUP" ]
    [ "$(cat "$PROOF_SETUP")" = "$2" ]
    echo "population-$PROOF_MODE" >> "$PHASE_LOG"
    if [ "${FIXTURE_EMPTY_SELECTION:-0}" = 1 ] && [ "$PROOF_PKG" = SpecAndEvidence ]; then
      [ "$PROOF_MODE" != encoded ] || exit 0
    fi
    if [ "$PROOF_PKG" = Concrete ]; then
      [ "${PROOF_ROOT_ENV:-}" = 1 ] || exit 91
      case "$PROOF_MODE" in
        imported|environment)
          printf '%s\n' Concrete
          if [ "${FIXTURE_OMIT_COMPILER:-0}" = 0 ]; then printf '%s\n' Concrete.CompilerOnly; fi ;;
        encoded)
          for i in $(seq 0 100); do
            if { [ "${FIXTURE_OMIT_COMPILER:-0}" = 1 ] || [ "${FIXTURE_OMIT_MODULE_THEOREM:-0}" = 1 ]; } && [ "$i" = 99 ]; then
              continue
            fi
            printf 'Concrete.theorem%03d\ts8:Concretes10:theorem%03d\n' "$i" "$i"
          done ;;
        decls) python3 scripts/proofs/export_inventory.py decls "$FIXTURE_COMPILER_STREAM" > "$PROOF_OUT" ;;
        heads) printf 's8:Concretes10:theorem000\tA\ns8:Concretes10:theorem001\tB\n' ;;
        *) exit 91 ;;
      esac
      exit 0
    fi
    if [[ "$2" == */control-* ]]; then
      [ "${PROOF_ROOT_ENV:-}" != 1 ] || exit 91
    else
      [ "${PROOF_ROOT_ENV:-}" = 1 ] || exit 91
    fi
    case "$PROOF_MODE" in
      imported)
        case "$PROOF_PKG" in
          ConcreteSpec) printf '%s\n' ConcreteSpec ConcreteSpec.SpecificationOnly ;;
          ConcreteSpecEvidence) printf '%s\n' ConcreteSpecEvidence ;;
          SpecAndEvidence)
            printf '%s\n' ConcreteSpec ConcreteSpecEvidence
            if [ "${FIXTURE_INCOMPLETE_EXPORT:-0}" = 0 ]; then
              printf '%s\n' ConcreteSpec.SpecificationOnly
            fi ;;
          *) exit 91 ;;
        esac ;;
      environment)
        [ "$PROOF_PKG" = SpecAndEvidence ] || exit 91
        printf '%s\n' ConcreteSpec ConcreteSpecEvidence
        if [ "${FIXTURE_INCOMPLETE_ENUMERATOR:-0}" = 0 ]; then
          printf '%s\n' ConcreteSpec.SpecificationOnly
        fi ;;
      encoded)
        if [[ "$2" == */control-* ]]; then
          printf '%s\n' 'ConcreteSpecControl.«a.b»	s19:ConcreteSpecControls3:a.b' 'ConcreteSpecControl.a.b	s19:ConcreteSpecControls1:as1:b' 'ConcreteSpecControl.«λ»	s19:ConcreteSpecControls2:λ'
        else
          if [ "$PROOF_PKG" != ConcreteSpecEvidence ]; then
            for i in $(seq 0 99); do printf 'ConcreteSpec.theorem%03d\ts12:ConcreteSpecs10:theorem%03d\n' "$i" "$i"; done
          fi
          if [ "$PROOF_PKG" = ConcreteSpecEvidence ] ||
             { [ "$PROOF_PKG" = SpecAndEvidence ] && [ "${FIXTURE_OMIT_EVIDENCE:-0}" = 0 ]; }; then
            printf 'ConcreteSpec.theorem100\ts12:ConcreteSpecs10:theorem100\n'
          fi
        fi ;;
      decls) python3 scripts/proofs/export_inventory.py decls "$FIXTURE_STREAM" > "$PROOF_OUT" ;;
      heads)
        if [[ "$2" == */control-* ]]; then echo 'control character' >&2; exit 1; fi
        printf 's12:ConcreteSpecs10:theorem000\tA\ns12:ConcreteSpecs10:theorem001\tB\n' ;;
      *) exit 91 ;;
    esac ;;
  'lake env '*/bin/lean' --run scripts/proofs/export_anchors.lean '*)
    [ "$2" = "$INSTALL_BIN/lean" ]
    shift; exec "$@" ;;
  'lean --run scripts/proofs/export_anchors.lean '*)
    while IFS= read -r name; do
      IFS=. read -ra parts <<< "$name"
      printf '\t'
      for part in "${parts[@]}"; do printf 's%d:%s' "${#part}" "$part"; done
      printf '\n'
    done < "$3"
    while IFS= read -r module; do
      if [ "$module" = Concrete.CompilerOnly ]; then
        if [ "${FIXTURE_OMIT_MODULE_ANCHORS:-0}" = 1 ]; then continue; fi
        printf '%s\ts8:Concretes10:theorem099\n%s\tdone:1\n' "$module" "$module"
      else
        printf '%s\ts8:Concretes10:theorem000\n%s\tdone:1\n' "$module" "$module"
      fi
    done < "$4" ;;
  'lake env '*/lean4export*) shift; exec "$@" ;;
  *) echo 'FAIL: ambient lake used for an external tool' >&2; exit 91 ;;
esac
CONTROL
cat > "$TMP/bin/cargo" <<'CONTROL'
#!/usr/bin/env bash
set -eu
[ "$(cat "$RUST_MEASUREMENT")" = "$PWD" ] || { echo 'CONTROL: Rust measured outside build directory' >&2; exit 96; }
[ "${RUSTC:-}" = "$(command -v rustc)" ] || { echo 'CONTROL: keyed RUSTC missing' >&2; exit 96; }
[ "${RUSTC_WRAPPER+x}${RUSTC_WORKSPACE_WRAPPER+x}${CARGO_BUILD_RUSTC_WRAPPER+x}${CARGO_BUILD_RUSTC_WORKSPACE_WRAPPER+x}${RUSTFLAGS+x}${CARGO_BUILD_RUSTFLAGS+x}${CARGO_ENCODED_RUSTFLAGS+x}${CARGO_PROFILE_RELEASE_OVERFLOW_CHECKS+x}${CARGO_TARGET_DIR+x}" = '' ] || exit 96
[ "$*" = 'build --release --locked -q' ] || exit 96
[ "$CARGO_HOME" != "$AMBIENT_CARGO_HOME" ] && [ ! -f "$CARGO_HOME/config.toml" ] || exit 96
[ -L "$CARGO_HOME/registry" ] && [ -d "$CARGO_HOME/registry" ] || exit 96
[ "${ELAN_HOME+x}" = '' ] || exit 97
if flock -n "$FIXTURE_TOOLS/.lock" true; then
  echo 'CONTROL: build lock missing' >&2; exit 99
fi
# nanoda is built as published: its source reaches cargo unchanged.
[ "$(cat src/lib.rs)" = 'const STACK_SIZE: usize = 16_777_216;' ] || { echo 'CONTROL: nanoda source changed before its build' >&2; exit 98; }
mkdir -p target/release
cp "$FIXTURE_ARTIFACT" target/release/nanoda_bin
chmod +x target/release/nanoda_bin
echo nanoda >> "$DISPATCH_LOG"
CONTROL
cat > "$TMP/bin/rustc" <<'CONTROL'
#!/usr/bin/env bash
set -eu
[ "$1" = -vV ]
case "$PWD" in
  */concrete-nanoda.*|"$FIXTURE_TOOLS"/source-nanoda-*) location=build ;;
  *) location=wrong-directory ;;
esac
printf '%s\n' "$PWD" > "$RUST_MEASUREMENT"
echo "rustc fixture ${FIXTURE_RUST_VERSION:-1} $location"
CONTROL
# PATH proxies report their own versions and resolve Lean to a separate installation.
cat > "$TMP/bin/lake" <<'CONTROL'
#!/usr/bin/env bash
set -eu
[ "$ELAN_HOME" = "$CALLER_ELAN_HOME" ] || { echo 'CONTROL: caller home changed' >&2; exit 94; }
[ "${ELAN_TOOLCHAIN+x}" != x ]
[ "${LEAN_PATH+x}" != x ]
case "${0##*/} $*" in
  'lean --version') echo "Lean (version ${FIXTURE_PATH_LEAN_VERSION:-$FIXTURE_PIN_VERSION}, fixture, Release)"; exit 0 ;;
  'lake --version') echo "Lake version fixture (Lean version ${FIXTURE_PATH_LAKE_VERSION:-$FIXTURE_PIN_VERSION})"; exit 0 ;;
  'lean --print-prefix') dirname "$INSTALL_BIN"; exit 0 ;;
  *) touch "$UNEXPECTED_PATH_CALL"; exit 91 ;;
esac
CONTROL
chmod +x "$TMP/bin/"* "$TMP/installation/bin/lake"
cp "$TMP/bin/lake" "$TMP/bin/lean"
cp "$TMP/installation/bin/lake" "$TMP/installation/bin/lean"
export PATH_BIN="$TMP/bin"
export INSTALL_BIN="$TMP/installation/bin"
export UNEXPECTED_PATH_CALL="$TMP/unexpected-path-call"
FIXTURE_PIN_VERSION=$(sed 's|^leanprover/lean4:v||' "$ROOT/lean-toolchain")
export FIXTURE_PIN_VERSION
export FIXTURE_STREAM="$TMP/stream.ndjson"
export FIXTURE_COMPILER_STREAM="$TMP/compiler.ndjson"
export FIXTURE_ARTIFACT="$TMP/artifact"
# Enter extcheck with the stubs already on PATH. Its own toolchain must win.
rc=0
PATH="$TMP/bin:$PATH" bounded_run 120 -- nix develop "$ROOT#extcheck" -c bash -ec '
  [ "$(type -P lean)" != "$PATH_BIN/lean" ]
  [ "$(type -P lake)" != "$PATH_BIN/lake" ]
  [ "$(lean --print-prefix)/bin/lake" -ef "$(type -P lake)" ]
  [[ "$(lean --version)" == "Lean (version $FIXTURE_PIN_VERSION, "* ]]
  [[ "$(lake --version)" == *" (Lean version $FIXTURE_PIN_VERSION)" ]]
' || rc=$?
if bounded_is_incomplete "$rc"; then bounded_gate_status; exit 1; fi
[ "$rc" = 0 ]
export PATH="$TMP/bin:$PATH"
export DISPATCH_LOG="$TMP/dispatched"
export PHASE_LOG="$TMP/phases"
export FIXTURE_TOOLS="$TMP/tools"
export CONCRETE_EXT_TOOLS="$TMP/tools"
export ELAN_HOME="$TMP/shared-elan"
export RUST_MEASUREMENT="$TMP/rust-measurement"
export RUSTC=/conflicting/rustc RUSTC_WRAPPER=/conflicting/wrapper RUSTC_WORKSPACE_WRAPPER=/conflicting/workspace-wrapper
export CARGO_BUILD_RUSTC_WRAPPER=/conflicting/config-wrapper CARGO_BUILD_RUSTC_WORKSPACE_WRAPPER=/conflicting/config-workspace-wrapper
export RUSTFLAGS=conflicting CARGO_ENCODED_RUSTFLAGS=conflicting CARGO_BUILD_RUSTFLAGS=conflicting
export CARGO_PROFILE_RELEASE_OVERFLOW_CHECKS=true
export CARGO_TARGET_DIR="$TMP/escaped-target"
export CARGO_HOME="$TMP/cargo-home"
export AMBIENT_CARGO_HOME="$TMP/cargo-home"
mkdir -p "$CARGO_HOME"
printf '[build]\nrustc-wrapper = "/conflicting/config-wrapper"\nrustflags = ["conflicting"]\n' > "$CARGO_HOME/config.toml"
export ELAN_TOOLCHAIN=deliberately-conflicting-ambient-toolchain LEAN_PATH=/conflicting/lean/path
export CONCRETE_EXT_ELAN="$TMP/bin/elan"
export CALLER_ELAN_HOME="$ELAN_HOME"
mkdir -p "$ELAN_HOME"
echo untouched > "$ELAN_HOME/sentinel"
# Stub context is fixed in its script, never passed through the production allowlist.
python3 - "$TMP/bin/cargo" <<'CONTROL'
from pathlib import Path
import os, shlex, sys
p = Path(sys.argv[1])
keys = ('RUST_MEASUREMENT', 'AMBIENT_CARGO_HOME', 'FIXTURE_TOOLS', 'FIXTURE_ARTIFACT', 'DISPATCH_LOG')
context = ''.join(k+'='+shlex.quote(os.environ[k])+'\n' for k in keys)
p.write_text(p.read_text().replace('set -eu\n', 'set -eu\n'+context, 1))
CONTROL
assert_no_phase() {
  if grep -E "$1" "$PHASE_LOG"; then
    echo "FAIL: unexpected phase matching $1" >&2
    exit 1
  else
    [ "$?" = 1 ]
  fi
}
run_driver() {
  local diagnostic=$1
  local expected_rc=${2:-1}
  local rc=0
  (cd "$TMP/project/scripts" && bounded_run 30 -- bash proofs/external.sh "${FIXTURE_TARGET:-both}") > "$TMP/out" 2>&1 || rc=$?
  if bounded_is_incomplete "$rc"; then bounded_gate_status; exit 1; fi
  if [ "$rc" != "$expected_rc" ] || ! grep -qF "$diagnostic" "$TMP/out"; then
    cat "$TMP/out"; echo "FAIL: expected refusal at $diagnostic, rc=$rc"; exit 1
  fi
}
# Exercise each mismatch independently while the other three versions match the pin.
assert_version_refusal() {
  local executable=$1
  local tool=${executable##*/}
  local reported=$2
  run_driver "project requires $tool (Lean $FIXTURE_PIN_VERSION per lean-toolchain); $executable reported: $reported" 2
  # Every non-version installation call creates FIXTURE_TOOLS before dispatch.
  [ ! -e "$FIXTURE_TOOLS" ] && [ ! -e "$UNEXPECTED_PATH_CALL" ] &&
    [ ! -e "$PHASE_LOG" ] && [ ! -e "$DISPATCH_LOG" ] || exit 1
}
FIXTURE_PATH_LEAN_VERSION=4.34.1 assert_version_refusal "$PATH_BIN/lean" 'Lean (version 4.34.1,'
FIXTURE_PATH_LAKE_VERSION=4.34.1 assert_version_refusal "$PATH_BIN/lake" 'Lake version fixture (Lean version 4.34.1)'
FIXTURE_INSTALL_LEAN_VERSION=4.34.1 assert_version_refusal "$INSTALL_BIN/lean" 'Lean (version 4.34.1,'
FIXTURE_INSTALL_LAKE_VERSION=4.34.1 assert_version_refusal "$INSTALL_BIN/lake" 'Lake version fixture (Lean version 4.34.1)'
# Round-3 negative control: a global isolated home must fail the caller proxy.
cp "$TMP/project/scripts/proofs/external.sh" "$TMP/driver"
sed '/^CHECK_NAME=PROOF-EXTERNAL/i export ELAN_HOME="$TOOLS/elan"' "$TMP/driver" > "$TMP/project/scripts/proofs/external.sh"
run_driver 'CONTROL: caller home changed' 2
cp "$TMP/driver" "$TMP/project/scripts/proofs/external.sh"
# Round-2 negative control: unscoped tool elan writes must fail before dispatch.
cp "$TMP/project/scripts/proofs/lake_tool.sh" "$TMP/builder"
sed 's/ELAN_HOME="$tools\/elan-$identity" //' "$TMP/builder" > "$TMP/project/scripts/proofs/lake_tool.sh"
run_driver 'could not build lean4export'
[ ! -e "$DISPATCH_LOG" ]
cp "$TMP/builder" "$TMP/project/scripts/proofs/lake_tool.sh"
# An isolated home exported after locking must be rejected by cargo/population.
sed '/^# A pre-push/i export ELAN_HOME="$TOOLS/elan-bad"' "$TMP/driver" > "$TMP/project/scripts/proofs/external.sh"
run_driver 'CONTROL: caller home changed'
cp "$TMP/driver" "$TMP/project/scripts/proofs/external.sh"
# Moving the lock before project preparation must be rejected by the project Lake.
python3 - "$TMP/driver" "$TMP/project/scripts/proofs/external.sh" <<'CONTROL'
from pathlib import Path
import sys
s=Path(sys.argv[1]).read_text()
a=s.index('mkdir -p "$TOOLS"'); b=s.index('# A pre-push', a)
lock=s[a:b]; s=s[:a]+s[b:]
prepare = 'PROOF_PROJECT_PIN="$TOOLCHAIN" source scripts/proofs/lib.sh'
assert s.count(prepare) == 1
s = s.replace(prepare, lock + prepare)
Path(sys.argv[2]).write_text(s)
CONTROL
run_driver 'CONTROL: caller lock held' 2
cp "$TMP/driver" "$TMP/project/scripts/proofs/external.sh"
rm -rf "$CONCRETE_EXT_TOOLS"
: > "$DISPATCH_LOG"
: > "$PHASE_LOG"
# Cold relative cache: every derived path must survive recipe directory changes,
# and Cargo must see a registry symlink that resolves to an existing directory.
CONCRETE_EXT_TOOLS=../tools CONCRETE_EXT_ELAN=../bin/elan \
  run_driver 'con-leche runs as --verified --jobs=1 at every call site' 0
# Each checker sees the pristine and corrupted streams of each target separately.
for phase in project population-encoded exporter population-decls population-heads; do
  grep -qxF "$phase" "$PHASE_LOG"
done
for target in spec compiler; do
  for checker in conleche nanoda; do
    for stream in "$target" swapped cut dropped; do
      grep -qxF "$checker-$target-$stream.ndjson" "$PHASE_LOG"
    done
  done
done
for target in spec compiler; do
  : > "$PHASE_LOG"
  FIXTURE_TARGET="$target" run_driver 'PROOF-EXTERNAL:' 0
  [ "$(grep -c '^exporter$' "$PHASE_LOG")" = 1 ]
  grep -qxF "conleche-$target-$target.ndjson" "$PHASE_LOG"
done
printf 'lean4export\ncon-leche\nnanoda\n' > "$TMP/expected"
cmp "$TMP/expected" "$DISPATCH_LOG"
# Each library root is complete, but the actual export root misses one spec module.
: > "$PHASE_LOG"
FIXTURE_INCOMPLETE_EXPORT=1 run_driver 'source modules outside the export root: ConcreteSpec.SpecificationOnly'
assert_no_phase '^exporter$'
# Complete roots also cannot mask a theorem query running in a smaller environment.
: > "$PHASE_LOG"
FIXTURE_INCOMPLETE_ENUMERATOR=1 run_driver 'source modules outside the export theorem environment: ConcreteSpec.SpecificationOnly'
assert_no_phase '^exporter$'
# A complete import closure can coexist with an empty evidence arm of the export selector.
head -n -2 "$FIXTURE_STREAM" > "$TMP/spec-only.ndjson"
: > "$PHASE_LOG"
FIXTURE_OMIT_EVIDENCE=1 FIXTURE_STREAM="$TMP/spec-only.ndjson" \
  run_driver 'export missing independent anchors: golden theorem s12:ConcreteSpecs10:theorem100'
assert_no_phase '^(conleche|nanoda)-'
# The gate refuses an entirely empty combined selection before calling the exporter.
: > "$PHASE_LOG"
FIXTURE_EMPTY_SELECTION=1 run_driver 'population: 0 rows'
assert_no_phase '^exporter$'
# A complete selection also cannot mask an exporter that drops the evidence theorem.
FIXTURE_STREAM="$TMP/spec-only.ndjson" \
  run_driver 'theorems missing from the export: s12:ConcreteSpecs10:theorem100'
# A missing input golden must stop before the exporter starts.
mv "$TMP/project/scripts/proofs/"{compiler_axioms.golden,compiler_axioms.hidden}
: > "$PHASE_LOG"
FIXTURE_TARGET=compiler run_driver 'could not read compiler theorem goldens'
assert_no_phase '^exporter$'
mv "$TMP/project/scripts/proofs/"{compiler_axioms.hidden,compiler_axioms.golden}
cp "$TRUSTED" "$TMP/trusted-base"
# The last three: the LCB claim twice, the LCB theorem under both statements, the two theorems exchanged.
for image_edit in '/^composed /d' '/^composed /p' '/Slice0LCBImage/d' '/Slice0LLVMImage/d' \
    's/Slice0LLVMImage/Slice0LCBImage/; s/registered_llvm_image/registered_lcb_image/' \
    's/registered_llvm_image/registered_lcb_image/' \
    's/registered_lcb_image/registered_llvm_image/; t; s/registered_llvm_image/registered_lcb_image/'; do
  sed "$image_edit" "$TMP/trusted-base" > "$TRUSTED"
  : > "$PHASE_LOG"
  FIXTURE_TARGET=compiler run_driver 'expected exactly one image theorem in each Slice 0 composed claim'
  assert_no_phase '^exporter$'
done
sed '/^theorem ConcreteSpec.*preservesLocated /d' "$TMP/trusted-base" > "$TRUSTED"
: > "$PHASE_LOG"
FIXTURE_TARGET=compiler run_driver 'expected 192 unique compiler theorem rows'
assert_no_phase '^exporter$'
mv "$TMP/trusted-base" "$TRUSTED"
# Losing a whole compiler module from the root also removes its theorem from the
# selector. The source list stays complete and must reject that shared failure.
: > "$PHASE_LOG"
FIXTURE_TARGET=compiler FIXTURE_OMIT_COMPILER=1 \
  run_driver 'source modules outside the export root: Concrete.CompilerOnly'
assert_no_phase '^exporter$'
# Keep the root theorem and completion while suppressing every row for the compiler leaf.
: > "$PHASE_LOG"
FIXTURE_TARGET=compiler FIXTURE_OMIT_MODULE_ANCHORS=1 \
  run_driver 'missing anchor completion for Concrete.CompilerOnly'
assert_no_phase '^exporter$'
# An unrelated failure with the right status must fail each corruption control.
FIXTURE_TARGET=spec FIXTURE_UNRELATED_FAILURE=1 \
  run_driver 'con-leche on the cut export: expected parser rejection'
for corruption in cut dropped; do
  for checker in con-leche nanoda; do
    grep -F "$checker on the $corruption export: expected parser rejection" "$TMP/out"
  done
done
# If the root still reports the module but loses its theorem, the module-local
# anchor must fail even when the selector and exporter agree.
sed '/"str": "theorem099"/,+1d' "$FIXTURE_COMPILER_STREAM" > "$TMP/missing-module-theorem.ndjson"
FIXTURE_TARGET=compiler FIXTURE_OMIT_MODULE_THEOREM=1 FIXTURE_COMPILER_STREAM="$TMP/missing-module-theorem.ndjson" \
  run_driver 'export missing independent anchors: source module Concrete.CompilerOnly'
head -n -2 "$FIXTURE_COMPILER_STREAM" > "$TMP/incomplete-compiler.ndjson"
FIXTURE_COMPILER_STREAM="$TMP/incomplete-compiler.ndjson" \
  run_driver 'theorems missing from the export: s8:Concretes10:theorem100'
# A failed compiler corruption generator must stop before either checker sees it.
sed '/^import json, os, re, sys$/a if sys.argv[1].endswith("/compiler.ndjson"): sys.exit(7)' \
  "$TMP/driver" > "$TMP/project/scripts/proofs/external.sh"
: > "$PHASE_LOG"
run_driver 'could not generate the cut export'
grep -qxF 'conleche-spec-dropped.ndjson' "$PHASE_LOG"
assert_no_phase '^(conleche|nanoda)-compiler-(cut|dropped)\.ndjson$'
cp "$TMP/driver" "$TMP/project/scripts/proofs/external.sh"
# A single component with the same dotted spelling as an allowed axiom is distinct.
{
  cat "$FIXTURE_COMPILER_STREAM"
  printf '%s\n' '{"in":104,"str":{"pre":0,"str":"Classical.choice"}}' \
    '{"axiom":{"name":104,"levelParams":[],"type":1,"isUnsafe":false}}'
} > "$TMP/extra-axiom.ndjson"
FIXTURE_COMPILER_STREAM="$TMP/extra-axiom.ndjson" \
  run_driver 'the export declares non-standard axioms (encoded): s16:Classical.choice'
# Cache hits must succeed even when the nanoda upstream is unavailable.
mv "$TMP/source" "$TMP/source-offline"
run_driver 'PROOF-EXTERNAL:' 0
mv "$TMP/source-offline" "$TMP/source"
cmp "$TMP/expected" "$DISPATCH_LOG"

# A path relative to the starting directory is unreadable after the driver changes directory.
sed 's|grep -nE \(.*\) "$SELF_DIR/external.sh"|grep -nE \1 "$0"|' "$TMP/driver" > "$TMP/project/scripts/proofs/external.sh"
run_driver 'could not scan con-leche call sites'
cp "$TMP/driver" "$TMP/project/scripts/proofs/external.sh"
# A different resolved elan path must produce distinct homes and Lake tool trees.
cp "$TMP/bin/elan" "$TMP/bin/elan-other"
CONCRETE_EXT_ELAN="$TMP/bin/elan-other" run_driver 'PROOF-EXTERNAL:' 0
[ "$(find "$CONCRETE_EXT_TOOLS" -maxdepth 1 -type d -name 'elan-*' | wc -l)" -eq 2 ]
for tool in lean4export con-leche; do
  [ "$(find "$CONCRETE_EXT_TOOLS" -maxdepth 1 -type d -name "$tool-*" | wc -l)" -eq 2 ]
done
[ "$(find "$CONCRETE_EXT_TOOLS" -maxdepth 1 -type d -name 'nanoda-*' | wc -l)" -eq 1 ]
# Each Rust builder identity component independently invalidates nanoda.
mkdir "$TMP/rust-other"
cp "$TMP/bin/cargo" "$TMP/rust-other/cargo"
PATH="$TMP/rust-other:$PATH" run_driver 'PROOF-EXTERNAL:' 0
[ "$(find "$CONCRETE_EXT_TOOLS" -maxdepth 1 -type d -name 'nanoda-*' | wc -l)" -eq 2 ]
cp "$TMP/bin/rustc" "$TMP/rust-other/rustc"
PATH="$TMP/rust-other:$PATH" run_driver 'PROOF-EXTERNAL:' 0
[ "$(find "$CONCRETE_EXT_TOOLS" -maxdepth 1 -type d -name 'nanoda-*' | wc -l)" -eq 3 ]
FIXTURE_RUST_VERSION=2 run_driver 'PROOF-EXTERNAL:' 0
[ "$(find "$CONCRETE_EXT_TOOLS" -maxdepth 1 -type d -name 'nanoda-*' | wc -l)" -eq 4 ]
# Changing the recipe changes every recipe-keyed tree, without changing elan homes.
{ cat "$TMP/builder"; echo '# a changed recipe'; } > "$TMP/project/scripts/proofs/lake_tool.sh"
run_driver 'PROOF-EXTERNAL:' 0
for tool in lean4export con-leche; do
  [ "$(find "$CONCRETE_EXT_TOOLS" -maxdepth 1 -type d -name "$tool-*" | wc -l)" -eq 3 ]
done
[ "$(find "$CONCRETE_EXT_TOOLS" -maxdepth 1 -type d -name 'elan-*' | wc -l)" -eq 2 ]
[ "$(find "$CONCRETE_EXT_TOOLS" -maxdepth 1 -type d -name 'nanoda-*' | wc -l)" -eq 5 ]
cp "$TMP/builder" "$TMP/project/scripts/proofs/lake_tool.sh"
# All three project-toolchain substitutions must fail accepted distinct-tool dispatch.
for replacement in 'leanprover/lean4:v4.35.0' '"$TOOLCHAIN"' '"$(cat lean-toolchain)"'; do
  python3 - "$TMP/builder" "$TMP/project/scripts/proofs/lake_tool.sh" "$replacement" <<'CONTROL'
from pathlib import Path
import sys
s = Path(sys.argv[1]).read_text()
old = '"$elan" run --install "$tc" lake build'
assert s.count(old) == 1
Path(sys.argv[2]).write_text(s.replace(old, '"$elan" run --install '+sys.argv[3]+' lake build'))
CONTROL
  run_driver 'CONTROL: per-tool toolchain dispatch wrong'
done
cp "$TMP/builder" "$TMP/project/scripts/proofs/lake_tool.sh"
# Measuring outside the build checkout must be refused by the directory-sensitive proxy control.
sed 's/version=$(cd "$work" \&\& "$rustc" -vV)/version=$("$rustc" -vV)/' "$TMP/builder" > "$TMP/project/scripts/proofs/lake_tool.sh"
run_driver 'Rust measured outside build directory'
cp "$TMP/builder" "$TMP/project/scripts/proofs/lake_tool.sh"
# Removing explicit RUSTC must fail despite the conflicting caller environment.
sed 's/RUSTC="$rustc" //' "$TMP/builder" > "$TMP/project/scripts/proofs/lake_tool.sh"
run_driver 'CONTROL: keyed RUSTC missing'
cp "$TMP/builder" "$TMP/project/scripts/proofs/lake_tool.sh"
nanoda_dispatches=$(grep -cx nanoda "$DISPATCH_LOG")
# Place builds under a private parent to exercise hierarchical config refusal.
sed "s|/tmp/concrete-nanoda.XXXXXX|$TMP/cargo-parent/concrete-nanoda.XXXXXX|" "$TMP/builder" > "$TMP/project/scripts/proofs/lake_tool.sh"
mkdir -p "$TMP/cargo-parent"
# Refuse hierarchical Cargo configuration before invoking cargo (both supported names).
for config in config config.toml; do
  mkdir -p "$TMP/cargo-parent/.cargo"
  printf '[profile.release]\noverflow-checks = true\n' > "$TMP/cargo-parent/.cargo/$config"
  FIXTURE_RUST_VERSION=parent-config run_driver 'refusing nanoda build: Cargo configuration'
  rm "$TMP/cargo-parent/.cargo/$config"
done
rmdir "$TMP/cargo-parent/.cargo"
cp "$TMP/builder" "$TMP/project/scripts/proofs/lake_tool.sh"
# Force misses with corrupt cached sources; require the source diagnostic itself.
cached_source="$CONCRETE_EXT_TOOLS/source-nanoda-$REV"
git -C "$cached_source" checkout -q "$CONLECHE_REV" 2>/dev/null || {
  git -C "$cached_source" -c user.name=Control -c user.email=control@example.invalid commit --allow-empty -qm wrong-revision
}
FIXTURE_RUST_VERSION=wrong-source run_driver 'cached nanoda source revision or cleanliness mismatch'
git -C "$cached_source" checkout -q "$REV"
printf '// modified tracked source\n' >> "$cached_source/src/lib.rs"
FIXTURE_RUST_VERSION=dirty-source run_driver 'cached nanoda source revision or cleanliness mismatch'
git -C "$cached_source" restore src/lib.rs
[ ! -e "$CARGO_TARGET_DIR" ]
[ "$(grep -cx nanoda "$DISPATCH_LOG")" = "$nanoda_dispatches" ]
# The temporary recipe creates separate Lake trees; restore the baseline dispatch log.
cp "$TMP/expected" "$DISPATCH_LOG"
# A retained lock must fail the first post-build population query.
sed 's/^flock -u 9.*/: # negative control: retain lock/' "$TMP/driver" > "$TMP/project/scripts/proofs/external.sh"
run_driver 'CONTROL: caller lock held'
cp "$TMP/driver" "$TMP/project/scripts/proofs/external.sh"
cp "$DISPATCH_LOG" "$TMP/expected"
# Corrupt each existing cache entry without changing its key: exercise the cache-hit check.
for tool in lean4export con-leche; do
  # Corrupt all recipe/identity trees, so the selected identity must refuse.
  for tree in "$CONCRETE_EXT_TOOLS"/"$tool"-*; do printf '%s\n' leanprover/lean4:v4.34.1 > "$tree/lean-toolchain"; done
  run_driver 'worktree=leanprover/lean4:v4.34.1'
  cmp "$TMP/expected" "$DISPATCH_LOG"
  for tree in "$CONCRETE_EXT_TOOLS"/"$tool"-*; do git -C "$tree" show HEAD:lean-toolchain > "$tree/lean-toolchain"; done
done
# A wrong con-leche pin must be checked against the source revision before dispatch.
sed 's/^CONLECHE_TOOLCHAIN=.*/CONLECHE_TOOLCHAIN=leanprover\/lean4:v4.34.1/' "$TMP/pins" > "$TMP/project/scripts/proofs/external.pins"
run_driver 'toolchain mismatch'
cmp "$TMP/expected" "$DISPATCH_LOG"
# Exporter and project must agree even before source checkout/build.
sed 's/^LEAN4EXPORT_TOOLCHAIN=.*/LEAN4EXPORT_TOOLCHAIN=leanprover\/lean4:v4.34.1/' "$TMP/pins" > "$TMP/project/scripts/proofs/external.pins"
run_driver 'differs from project'
cmp "$TMP/expected" "$DISPATCH_LOG"
[ "$(cat "$TMP/shared-elan/sentinel")" = untouched ]
[ "$(find "$TMP/shared-elan" -type f | wc -l)" -eq 1 ]
bounded_gate_status
echo 'external toolchain: full driver, home/lock phases, elan/recipe cache isolation and pin controls pass'
