#!/usr/bin/env bash
# Toolchain isolation contract:
# Project builds, population queries and exporter execution use the verified Lean installation.
# The caller's ELAN_HOME stays intact. Ambient overrides of toolchain and library resolution
# are cleared, and both the PATH tools and the selected installation must match lean-toolchain.
# Only pinned Lean tool builds use an identity-keyed cache-local ELAN_HOME, via CONCRETE_EXT_ELAN
# (absolute Nix elan in .#extcheck; otherwise the caller's elan). No elan proxies are
# added to PATH. nanoda is built with cargo, without changing the caller's ELAN_HOME.
# TOOLS defaults to ~/.cache/concrete-ext: it contains isolated elan installations,
# source/build trees keyed by revision and recipe hash, and .built completion markers.
# Lake trees additionally key their toolchain and resolved elan path/version; nanoda trees key
# resolved cargo/rustc paths and rustc -vV measured in the build checkout. CI's outer cache key
# additionally includes external.pins, lake_tool.sh, lean-toolchain, flake.nix and flake.lock.
# nanoda also retains source-nanoda-<rev> (HEAD and cleanliness checked on every run) and
# registry-<identity> (Cargo registry downloads). Completed cache hits need no nanoda network.
# Cargo builds run outside HOME, with a private CARGO_HOME and env -i allowlisting only PATH,
# HOME, optional RUSTUP_HOME/RUSTUP_TOOLCHAIN, and explicit CARGO_HOME/RUSTC; caller Cargo
# configuration, wrappers and profile/target overrides are ignored. Builds enforce --locked
# and refuse .cargo/config or .cargo/config.toml in the build directory or any ancestor.
# Project preparation precedes the cache lock. Tool installation/build/publication and
# verification hold TOOLS/.lock; after unlocking only finished tool artifacts are read,
# never the isolated elan home. Builds publish private trees by rename.
#
# INDEPENDENT RE-CHECK: every theorem of ConcreteSpec, ConcreteSpecEvidence and Concrete,
# exported with its dependency closure and re-checked by two independent checkers.
#
#   con-leche (leanprover/con-leche, Lean): machine-checked consistency proof: an accepted stream has
#     a set-theoretic model, so it contains no proof of False. Run in --verified, the mode the
#     theorem is about, single-threaded (--jobs=1: Lean 4.35.0's lean4#15288 fixed a thread-sharing
#     bug that named Lean-based checkers such as con-leche as possibly affected).
#   nanoda (ammkrn/nanoda_lib, Rust): no consistency proof; implementation diversity.
#
#   P  the three tools are the revisions pinned in scripts/proofs/external.pins, and every con-leche
#      call goes through one function that passes --verified --jobs=1;
#   I  population: the root selection includes every attributed theorem regardless of its axioms.
#      The stream also covers the axiom and trusted-base goldens, and every theorem-bearing Concrete
#      source module contributes a theorem according to its own kernel artifact;
#   A  the export is from this toolchain, holds every theorem of the population, and declares only
#      the three standard axioms. S and the checkers bind this allowlist to the full dependency
#      closure of every selected theorem;
#   S  declaration fidelity: every declaration of the stream (theorem statements and proofs, the
#      definitions and inductive types they name, Lean core's included) equals Lean's own, in the
#      kernel's view (lean4export is unverified, and con-leche's theorem is about what it was handed,
#      so this is what ties the re-check to what Lean checked);
#   C  con-leche --verified accepts the export;   K  so does nanoda, the standard axioms permitted.
#
#   external.sh qualify MODULE EXPORT ROOTS PREFIX runs only A (the metadata; with a ROOTS file, the
#   roots as theorems and the axiom allowlist), S and, with a PREFIX, F on a stream exported from
#   MODULE: scripts/proofs/final_roots.lean qualifies its streams this way (PROOF_MODULE_DIR names
#   the directory of modules it elaborated itself).
#
# NEGATIVE CONTROLS, each on a corrupted copy of the real export:
#   X  one theorem handed another's proof: con-leche rejects it as a type mismatch AT that theorem,
#      nanoda at its definitional-equality check (the reason is checked, never the exit code alone);
#   T  the export cut inside a record, and D  the export missing one expression record: both report the expected parser error;
#   F  a definition's body replaced, or an (anonymous) universe parameter added to one, while every
#      statement stays the same: S reports exactly that definition;
#   N  names whose dotted spellings collide, and a non-ASCII one, are encoded apart and alike by both
#      renderers (every comparison is by that injective encoding); a name holding a control
#      character, and a record repeating a key, with a malformed index or not of exactly its kind's
#      shape, fail the run.
#
set -uo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/../checks/lib/gate_env.sh" || exit 2
SELF_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT_DIR="$(cd "$SELF_DIR/../.." && pwd)"
cd "$ROOT_DIR"
# Resolve once before any tool recipe changes directory or creates symlinks.
TOOLS=$(realpath -m "${CONCRETE_EXT_TOOLS:-$HOME/.cache/concrete-ext}") || exit 2
# The enumerator's environment selectors are set per call below, never inherited (lib.sh clears
# PROOF_EXPORT_ROOT and PROOF_MODULE_DIR). Only `qualify` takes PROOF_MODULE_DIR from its caller
# (final_roots.lean), and passes it on itself.
QUALIFY_MODULE_DIR=${PROOF_MODULE_DIR:-}
unset PROOF_ROOT_ENV
target=${1:-both}
if [ "$target" = qualify ]; then
  [ "$#" = 5 ] || { echo "usage: external.sh qualify MODULE EXPORT ROOTS|- PREFIX|-" >&2; exit 2; }
elif [ "$#" -gt 1 ] || [[ ! "$target" =~ ^(both|spec|compiler)$ ]]; then
  echo "usage: external.sh [spec|compiler], or external.sh qualify MODULE EXPORT ROOTS|- PREFIX|-" >&2
  exit 2
fi
CHECK_NAME=PROOF-EXTERNAL
TOOLCHAIN="$(cat lean-toolchain)" && [ -n "$TOOLCHAIN" ] \
  || { echo "error: $CHECK_NAME: could not read lean-toolchain pin" >&2; exit 2; }
PROOF_PROJECT_PIN="$TOOLCHAIN" source scripts/proofs/lib.sh
ROOT_TMP=$TMP
trap 'rm -rf "$ROOT_TMP"' EXIT
EXPECT_FORMAT=3.1.0
INV="python3 scripts/proofs/export_inventory.py"

# The qualification of an exported stream, shared by check_export below and by
# scripts/proofs/final_roots.lean (`external.sh qualify`), so both judge a stream the same way.

# export_metadata EXPORT → A: the stream comes from this toolchain, in the expected format.
export_metadata() {
  local EXPORT=$1
  read -r EXP_LEAN EXP_TOOL EXP_FORMAT < <($INV meta "$EXPORT")
  [ "leanprover/lean4:v$EXP_LEAN" = "$TOOLCHAIN" ] && [ "$EXP_FORMAT" = "$EXPECT_FORMAT" ] \
    && ok "export from Lean $EXP_LEAN (lean4export $EXP_TOOL, format $EXP_FORMAT)" \
    || no "export metadata: Lean $EXP_LEAN format $EXP_FORMAT, expected $TOOLCHAIN format $EXPECT_FORMAT"
}

# standard_axioms_only EXPORT → A: the stream declares only the standard axioms.
standard_axioms_only() {
  local EXPORT=$1
  : > "$TMP/no-modules.txt"
  printf '%s\n' $STANDARD_AXIOMS > "$TMP/standard-axioms.txt"
  "$LAKE" env "$PROOF_LEAN" --run scripts/proofs/export_anchors.lean "$TMP/standard-axioms.txt" "$TMP/no-modules.txt" \
    | cut -f2 | sort -u > "$TMP/standard-axioms-enc.txt" \
    || { no "could not encode the standard axiom allowlist"; finish; }
  [ "$(wc -l < "$TMP/standard-axioms-enc.txt")" = "$(wc -l < "$TMP/standard-axioms.txt")" ] \
    || { no "incomplete or ambiguous encoded standard axiom allowlist"; finish; }
  $INV axioms "$EXPORT" > "$TMP/axioms.txt" \
    || { no "the stream's axioms could not be listed"; finish; }
  EXTRA=$(comm -23 "$TMP/axioms.txt" "$TMP/standard-axioms-enc.txt") \
    || { no "could not compare the stream's axioms to the allowlist"; finish; }
  [ -z "$EXTRA" ] && ok "the export declares only allowed axioms" \
    || { no "the export declares non-standard axioms (encoded): $(echo $EXTRA)"; finish; }
}

# fidelity LEAN EXPORT → empty when equal, else the first declaration whose rendering differs
fidelity() {
  cmp -s "$1" "$2" && return 0
  local line; line=$(cmp "$1" "$2" 2>/dev/null | sed -nE 's/.* line ([0-9]+).*/\1/p')
  [ -n "$line" ] || line=$(( $(grep -c '' "$1") + 1 ))     # one is a prefix of the other
  tail -n +"$line" "$2" | grep -m1 '^D' | cut -f2
  [ -n "$(tail -n +"$line" "$2" | grep -m1 '^D')" ] || echo "(end of stream)"
}

# declaration_fidelity EXPORT → S: every declaration in the stream (the population and everything it
# depends on, Lean core included: types, definition bodies, proofs, inductive types, constructors,
# recursors) against Lean's own environment, the one `population decls` imports (PROOF_EXPORT_ROOT
# when set). A statement can only be trusted together with the definitions it names: a stream that
# kept a theorem's type but changed a definition it mentions would prove another proposition. Leaves
# $TMP/decls-lean.txt for forged_controls.
declaration_fidelity() {
  local EXPORT=$1
  $INV names "$EXPORT" > "$TMP/names.txt" \
    || { no "the stream's declaration names could not be listed"; finish; }
  PROOF_NAMES="$TMP/names.txt" PROOF_OUT="$TMP/decls-lean.txt" population decls > "$TMP/decls.err" 2>&1 \
    || { no "declaration rendering failed: $(head -3 "$TMP/decls.err" | tr '\n' ' ')"; finish; }
  $INV decls "$EXPORT" > "$TMP/decls-export.txt" \
    || { no "the stream's declarations could not be rendered"; finish; }
  NDECL=$(grep -c '^D' "$TMP/decls-export.txt")
  FD=$(fidelity "$TMP/decls-lean.txt" "$TMP/decls-export.txt")
  [ "$NDECL" = "$(grep -c . "$TMP/names.txt")" ] && [ -z "$FD" ] \
    && ok "all $NDECL exported declarations equal Lean's own, in the kernel's view ($(grep -vc '^D' "$TMP/decls-export.txt") shared nodes)" \
    || no "declaration fidelity: $NDECL rendered of $(grep -c . "$TMP/names.txt"); first differing: ${FD:-none}"
}

# forged_controls EXPORT PREFIX → F, after declaration_fidelity on EXPORT: the comparison reports a
# definition (the first whose encoded name starts with PREFIX) changed under unchanged statements.
forged_controls() {
  local EXPORT=$1
  local prefix=$2
  # forge MODE OUT → copies the export to OUT with the first definition of the population's own library
  # changed, and prints its encoded name. body: its body becomes its type. arity: a definition with no
  # universe parameter gets one, the anonymous name (encoded as the empty string, so a list that did
  # not delimit its names would render [] and [anonymous] alike). No theorem's statement changes.
  forge() {
    python3 - "$EXPORT" "$2" "$1" "$prefix" <<'PY'
import json, sys
sys.path.insert(0, "scripts/proofs")
from export_inventory import name_table, records
names = name_table(sys.argv[1], encoded=True); done = None; mode = sys.argv[3]
with open(sys.argv[2], "w", encoding="utf-8") as o:
    for r in records(sys.argv[1]):
        d = r.get("def")
        if done is None and d and names[d["name"]].startswith(sys.argv[4]) \
                and (mode == "body" or d["levelParams"] == []):
            if mode == "body": d["value"] = d["type"]
            else: d["levelParams"] = [0]
            done = names[d["name"]]
        o.write(json.dumps(r, separators=(",", ":")) + "\n")
print(done or "")
PY
  }
  for mode in body arity; do
    FORGED=$(forge "$mode" "$TMP/forged-$mode.ndjson") \
      || { no "could not generate the forged $mode export"; finish; }
    $INV decls "$TMP/forged-$mode.ndjson" > "$TMP/decls-forged-$mode.txt" \
      || { no "could not render the forged $mode export"; finish; }
    FF=$(fidelity "$TMP/decls-lean.txt" "$TMP/decls-forged-$mode.txt")
    [ -n "$FORGED" ] && [ "$FF" = "$FORGED" ] \
      && ok "a definition with a forged $mode ($FORGED) is reported, though no statement changed" \
      || no "the fidelity comparison on a forged $mode (${FORGED:-none}) reported '${FF:-nothing}'"
    rm -f "$TMP/forged-$mode.ndjson" "$TMP/decls-forged-$mode.txt"
  done
}

# qualify_stream MODULE EXPORT ROOTS PREFIX → A and S for a stream exported from MODULE (found on the
# workspace or in PROOF_MODULE_DIR); with a ROOTS file (one name per line, as Lean writes it, or -), every
# root is a theorem of the stream and it declares only the standard axioms; with a PREFIX (or -), F.
qualify_stream() {
  local module=$1
  local EXPORT=$2
  local roots=$3
  local prefix=$4
  echo "=== A: the export of $module ==="
  export_metadata "$EXPORT"
  if [ "$roots" != - ]; then
    : > "$TMP/no-modules.txt"
    "$LAKE" env "$PROOF_LEAN" --run scripts/proofs/export_anchors.lean "$roots" "$TMP/no-modules.txt" \
      | cut -f2 | sort -u > "$TMP/roots-enc.txt" \
      || { no "could not encode the roots"; finish; }
    [ -s "$TMP/roots-enc.txt" ] && [ "$(wc -l < "$TMP/roots-enc.txt")" = "$(grep -c . "$roots")" ] \
      || { no "incomplete or ambiguous encoded roots"; finish; }
    $INV theorems "$EXPORT" | sort -u > "$TMP/exported-enc.txt" \
      || { no "the stream's theorems could not be listed"; finish; }
    MISSING=$(comm -23 "$TMP/roots-enc.txt" "$TMP/exported-enc.txt") \
      || { no "could not compare the roots to the stream"; finish; }
    [ -z "$MISSING" ] && ok "every root is a theorem of the stream ($(grep -c . "$roots"))" \
      || no "roots missing from the stream (encoded): $(echo $MISSING | cut -c1-300)"
    standard_axioms_only "$EXPORT"
  fi
  echo "=== S: declaration fidelity of $module's export ==="
  PROOF_EXPORT_ROOT=$module declaration_fidelity "$EXPORT"
  if [ "$prefix" != - ]; then
    echo "=== F: declaration fidelity controls on $module's export ==="
    forged_controls "$EXPORT" "$prefix"
  fi
}

if [ "$target" = qualify ]; then
  PROOF_MODULE_DIR=$QUALIFY_MODULE_DIR qualify_stream "$2" "$3" "$4" "$5"
  finish
fi

mkdir -p "$TOOLS" && exec 9> "$TOOLS/.lock" && flock 9 \
  || { echo "error: cannot lock the tool cache $TOOLS" >&2; exit 2; }
# A pre-push hook in a linked worktree exports repository-local Git variables; without clearing
# them, `git -C "$tool" rev-parse HEAD` reads this repository's HEAD instead of the tool's
# (the sandbox helper, ISS-0015).
source scripts/checks/lib/git_sandbox.sh || exit 2
git_sandbox || exit 2

# shellcheck source=external.pins
. scripts/proofs/external.pins

. scripts/proofs/lake_tool.sh

echo "=== P: pinned tools ==="
[ "$LEAN4EXPORT_TOOLCHAIN" = "$TOOLCHAIN" ] \
  || { no "exporter pin $LEAN4EXPORT_TOOLCHAIN differs from project $TOOLCHAIN"; finish; }
EXPORT_DIR=$(build_lake_tool "$TOOLS" lean4export "$LEAN4EXPORT_URL" "$LEAN4EXPORT_REV" "$LEAN4EXPORT_TOOLCHAIN" lean4export) \
  && ok "lean4export at $LEAN4EXPORT_REV, built with $TOOLCHAIN" \
  || { no "could not build lean4export at $LEAN4EXPORT_REV"; finish; }
CHECK_DIR=$(build_lake_tool "$TOOLS" con-leche "$CONLECHE_URL" "$CONLECHE_REV" "$CONLECHE_TOOLCHAIN" con-leche) \
  && ok "con-leche at $CONLECHE_REV, built with $CONLECHE_TOOLCHAIN" \
  || { no "could not build con-leche at $CONLECHE_REV"; finish; }
EXPORTER="$EXPORT_DIR/.lake/build/bin/lean4export"
CONLECHE="$CHECK_DIR/.lake/build/bin/con-leche"
CONLECHE_FLAGS=(--verified --jobs=1)
conleche() { "$CONLECHE" "${CONLECHE_FLAGS[@]}" "$1"; }
# Every con-leche run goes through conleche(): a direct call would run at the default worker count.
scan_rc=0
CALLS=$(grep -nE '^[^#]*"\$CONLECHE"' "$SELF_DIR/external.sh") || scan_rc=$?
if [ "$scan_rc" -gt 1 ]; then
  no "could not scan con-leche call sites in $SELF_DIR/external.sh"
  finish
fi
DIRECT=$(printf '%s\n' "$CALLS" | grep -v 'CONLECHE_FLAGS\[@\]')
[ "${CONLECHE_FLAGS[*]}" = "--verified --jobs=1" ] && [ -z "$DIRECT" ] \
  && ok "con-leche runs as --verified --jobs=1 at every call site" \
  || no "con-leche flags are [${CONLECHE_FLAGS[*]}]; direct calls: $(echo $DIRECT | cut -c1-200)"
NANODA_DIR=$(build_cargo_tool "$TOOLS" "$NANODA_URL" "$NANODA_REV") \
  && ok "nanoda at $NANODA_REV" \
  || { no "could not build nanoda at $NANODA_REV"; finish; }
NANODA="$NANODA_DIR/target/release/nanoda_bin"
flock -u 9   # every tool is built and verified; the rest only reads them
# nanoda FILE → runs nanoda on FILE permitting exactly the standard axioms, its checking threads
# given 256 MiB of stack as the Lean Kernel Arena gives them
nanoda() {
  python3 -c 'import json,sys; print(json.dumps({"export_file_path": sys.argv[1],
    "permitted_axioms": sys.argv[2:], "unpermitted_axiom_hard_error": True,
    "nat_extension": True, "string_extension": True, "num_threads": 4,
    "stack_size_bytes": 268435456,
    "print_axioms": False, "print_success_message": True}))' "$1" $STANDARD_AXIOMS > "$TMP/nanoda.json"
  "$NANODA" "$TMP/nanoda.json"
}

check_export() {
  local root=$1
  local export_name=$2
  local control_prefix=$3
  local started=$SECONDS
  local TMP="$ROOT_TMP/$export_name"
  mkdir "$TMP" || { no "could not create export directory"; finish; }
  shift 3

  echo "=== I: $PROOF_PKG population ==="
  for pkg in "$@"; do
    PROOF_PKG="$pkg" population imported > "$TMP/imported.txt" || { no "$pkg import enumeration failed"; finish; }
    GAP=$(closure_gap "$TMP/imported.txt" "$pkg") || { no "$pkg source module comparison failed"; finish; }
    [ -z "$GAP" ] || { no "$pkg modules outside their library root: $GAP"; finish; }
  done
  population imported > "$TMP/combined-imports.txt" \
    || { no "combined import enumeration failed"; finish; }
  GAP=$(closure_gap "$TMP/combined-imports.txt" "$PROOF_PKG") \
    || { no "combined source module comparison failed"; finish; }
  [ -z "$GAP" ] || { no "source modules outside the export root: $GAP"; finish; }
  population environment > "$TMP/export-environment.txt" \
    || { no "export environment module enumeration failed"; finish; }
  GAP=$(closure_gap "$TMP/export-environment.txt" "$PROOF_PKG") \
    || { no "export environment module comparison failed"; finish; }
  [ -z "$GAP" ] || { no "source modules outside the export theorem environment: $GAP"; finish; }
  # Names: lean4export reads them as Lean writes them (`«…»` where needed); everything is compared by
  # the injective encoding both theorems.lean and export_inventory.py produce (PROOF_MODE=encoded).
  population encoded > "$TMP/encoded.tsv" 2> "$TMP/inv.err" \
    || { no "the enumerator failed: $(head -3 "$TMP/inv.err" | tr '\n' ' ')"; finish; }
  cut -f1 "$TMP/encoded.tsv" > "$TMP/population.txt"
  cut -f2 "$TMP/encoded.tsv" | sort -u > "$TMP/population-enc.txt" \
    || { no "could not sort the export selection"; finish; }
  # Read checked-in names and module-local declarations without importing the export root.
  : > "$TMP/no-modules.txt"
  cp "$TMP/no-modules.txt" "$TMP/anchor-modules.txt" \
    || { no "could not initialize the module anchors"; finish; }
  read_golden_names() {
    awk -F '\t' '
      /^#/ { next }
      NF < 2 || NF > 3 || $1 == "" || seen[$1]++ { exit 1 }
      { print $1 }
      END { if (!NR || !length(seen)) exit 1 }
    ' "$1"
  }
  if [ "$PROOF_PKG" = Concrete ]; then
    source_modules Concrete > "$TMP/anchor-modules.txt" \
      && [ -s "$TMP/anchor-modules.txt" ] \
      || { no "could not list Concrete source modules"; finish; }
    read_golden_names scripts/proofs/compiler_axioms.golden > "$TMP/golden-names.txt" \
      || { no "could not read compiler theorem goldens"; finish; }
    # The trusted-base ledger has 192 compiler theorems and one spec grammar theorem.
    # Both SurfacePreparation theorems are compiler declarations under ConcreteSpec.
    awk '
      /^theorem / {
        if ($3 != "axioms:" || seen[$2]++) exit 1
        if ($2 == "ConcreteSpec.Surface0.grammar0_ll1") { grammar++; next }
        if ($2 ~ /^Concrete[.]/) compiler++
        else if ($2 ~ /^ConcreteSpec[.]StageInterface[.]SurfacePreparation[.]prepareSurface0_(preservesLocated|firstTrap)$/) preparation++
        else exit 1
        print $2
      }
      END { if (grammar != 1 || compiler != 190 || preparation != 2) exit 1 }
    ' tests/golden/slice0_trusted_base.txt > "$TMP/trusted-names.txt" \
      || { no "expected 192 unique compiler theorem rows and one spec grammar row in the Slice 0 trusted base"; finish; }
    # The two composed claims (source to LCB, source to LLVM) each name their image statement and its
    # own theorem, outside the theorem ledger.
    awk '
      /^composed / {
        composed++
        pattern = "\\[Concrete[.]Premises[.]Slice0(LCBImage proved by Concrete[.]Slice0EndToEnd[.]registered_lcb_image|LLVMImage proved by Concrete[.]Slice0EndToEnd[.]registered_llvm_image)\\]"
        if (match($0, pattern)) {
          image = substr($0, RSTART, RLENGTH)
          statement = image
          sub(/ proved by .*/, "", statement)
          if (statements[statement]++) exit 1
          sub(/^.* proved by /, "", image)
          sub(/]$/, "", image)
          print image
          images++
          if (substr($0, RSTART + RLENGTH) ~ pattern) exit 1
        }
      }
      END { if (composed != 2 || images != 2) exit 1 }
    ' tests/golden/slice0_trusted_base.txt > "$TMP/image-name.txt" \
      || { no "expected exactly one image theorem in each Slice 0 composed claim (LCB and LLVM)"; finish; }
    sort -u "$TMP/golden-names.txt" "$TMP/trusted-names.txt" "$TMP/image-name.txt" > "$TMP/anchor-names.txt" \
      || { no "could not combine compiler theorem anchors"; finish; }
  else
    { read_golden_names scripts/proofs/axioms.golden && read_golden_names scripts/proofs/evidence_axioms.golden; } \
      | sort -u > "$TMP/anchor-names.txt" \
      || { no "could not read specification and evidence theorem goldens"; finish; }
  fi
  "$LAKE" env "$PROOF_LEAN" --run scripts/proofs/export_anchors.lean "$TMP/anchor-names.txt" "$TMP/anchor-modules.txt" > "$TMP/anchors.tsv" \
    || { no "could not encode theorem anchors"; finish; }
  awk -F '\t' -v expected="$(wc -l < "$TMP/anchor-names.txt")" '
    FILENAME == ARGV[1] { inventory[$0] = 1; next }
    NF != 2 || seen[$0]++ { exit 1 }
    $1 == "" && $2 ~ /^[sn]/ { names++; next }
    !($1 in inventory) || ($1 in completed) { exit 1 }
    $2 ~ /^[sn]/ { theorems[$1]++; next }
    $2 ~ /^done:[0-9]+$/ && substr($2, 6) + 0 == theorems[$1] {
      completed[$1] = 1; next
    }
    { exit 1 }
    END {
      for (module in inventory)
        if (!(module in completed)) {
          print "missing anchor completion for " module > "/dev/stderr"
          exit 1
        }
      if (names != expected) exit 1
    }
  ' "$TMP/anchor-modules.txt" "$TMP/anchors.tsv" \
    || { no "incomplete or ambiguous encoded theorem anchors"; finish; }

  NALL=$(wc -l < "$TMP/population.txt")
  [ "$NALL" -ge 100 ] && [ "$(wc -l < "$TMP/population-enc.txt")" = "$NALL" ] \
    && ok "$NALL theorems selected from $root" \
    || { no "population: $NALL rows, expected at least 100 distinct theorems"; finish; }

  echo "=== A: export ==="
  EXPORT="$TMP/$export_name.ndjson"
  t0=$SECONDS
  # lean4export can panic on a name it cannot resolve and still exit 0, so its stderr must be empty.
  # One argument per name, quoted: a name such as `«foo bar»` holds a space and `«*»` a glob.
  # Budget the argv strings, pointers and environment for both Lake and the exporter.
  argv_bytes=$(wc -c < "$TMP/population.txt")
  env_bytes=$(env -0 | wc -c) || { no "could not measure the exporter environment"; finish; }
  arg_max=$(getconf ARG_MAX) || { no "could not determine ARG_MAX"; finish; }
  (( argv_bytes + 8 * NALL + 2 * env_bytes + 32768 < arg_max )) \
    || { no "lean4export population exceeds the command-line budget (ARG_MAX=$arg_max)"; finish; }
  mapfile -t POP < "$TMP/population.txt"
  "$LAKE" env "$EXPORTER" "$root" -- "${POP[@]}" > "$EXPORT" 2> "$TMP/export.err"; rc=$?
  [ "$rc" = 0 ] && [ ! -s "$TMP/export.err" ] && ok "lean4export exported $PROOF_PKG ($(wc -c < "$EXPORT") bytes, $((SECONDS-t0))s, no diagnostics)" \
    || { no "lean4export rc=$rc: $(head -3 "$TMP/export.err" | tr '\n' ' ')"; finish; }
  export_metadata "$EXPORT"
  $INV theorems "$EXPORT" > "$TMP/exported.txt" \
    || { no "the stream's theorems could not be listed"; finish; }
  sort -u "$TMP/exported.txt" > "$TMP/exported-enc.txt" \
    || { no "could not sort the exported theorems"; finish; }
  MISSING=$(comm -23 "$TMP/population-enc.txt" "$TMP/exported-enc.txt") \
    || { no "could not compare the export stream to the theorem inventories"; finish; }
  [ -z "$MISSING" ] && ok "every theorem of the population is in the export ($(grep -c . "$TMP/exported.txt") theorems with dependencies)" \
    || no "theorems missing from the export: $(echo $MISSING | cut -c1-300)"
  MISSING=$(awk -F '\t' '
    FILENAME == ARGV[1] { exported[$0] = 1; next }
    $1 == "" { if (!($2 in exported)) print "golden theorem " $2; next }
    $2 ~ /^[sn]/ { modules[$1] = 1; if ($2 in exported) covered[$1] = 1 }
    END { for (module in modules) if (!(module in covered)) print "source module " module }
  ' "$TMP/exported-enc.txt" "$TMP/anchors.tsv") \
    || { no "could not compare the export to the independent anchors"; finish; }
  [ -z "$MISSING" ] && ok "the stream covers the independent theorem anchors" \
    || { no "export missing independent anchors: $(head -c 300 <<< "$MISSING")"; finish; }
  standard_axioms_only "$EXPORT"

  echo "=== S: declaration fidelity ==="
  declaration_fidelity "$EXPORT"

  echo "=== C/K: re-check ==="
  t0=$SECONDS; conleche "$EXPORT" > "$TMP/c.out" 2>&1; rc=$?
  [ "$rc" = 0 ] && has_match -E "^con-leche: accepted [0-9]+ declarations \(--verified\)" < "$TMP/c.out" \
    && ok "con-leche --verified --jobs=1 accepts the export ($(grep -oE 'accepted [0-9]+ declarations' "$TMP/c.out"), $((SECONDS-t0))s)" \
    || no "con-leche rc=$rc on the export: $(grep -v 'stats:' "$TMP/c.out" | tail -3 | tr '\n' ' ')"
  t0=$SECONDS; nanoda "$EXPORT" > "$TMP/k.out" 2>&1; rc=$?
  [ "$rc" = 0 ] && has_match -E "^Checked [0-9]+ declarations with no errors$" < "$TMP/k.out" \
    && ok "nanoda accepts the export ($(grep -oE '^Checked [0-9]+ declarations' "$TMP/k.out"), $((SECONDS-t0))s)" \
    || no "nanoda rc=$rc on the export: $(tail -3 "$TMP/k.out" | tr '\n' ' ')"

  echo "=== X: corrupted export, a theorem handed another's proof ==="
  # The pair must have statements that are not definitionally equal, or a correct checker would
  # accept the swap: different statements as written are not enough (`True` and `id True` are
  # equal). Choose two universe-monomorphic theorems in the library namespace. Their statements
  # are applications of different inductive types (PROOF_MODE=heads), so they are already in weak
  # head normal form and no reduction makes them equal.
  population heads > "$TMP/heads.tsv" 2> "$TMP/heads.err" \
    || { no "PROOF_MODE=heads failed: $(head -2 "$TMP/heads.err" | tr '\n' ' ')"; finish; }
  SWAP_PAIR=$(sort "$TMP/heads.tsv" | awk -F'\t' -v prefix="$control_prefix" '
    index($1, prefix) != 1 { next }
    !a { a = $1; h = $2; next }
    !printed && $2 != h { print a, $1; printed = 1 }
  ') || { no "could not select the swap candidates"; finish; }
  read -r SWAP_A SWAP_B <<< "$SWAP_PAIR"
  [ -n "$SWAP_B" ] || { no "no swap candidates with different inductive heads in $PROOF_PKG"; finish; }
  SWAPPED=$($INV swap "$EXPORT" "$SWAP_A" "$SWAP_B" "$TMP/swapped.ndjson") \
    || { no "could not write the swapped export"; finish; }
  read -r RECEIVER DONOR _ _ <<< "$SWAPPED"
  conleche "$TMP/swapped.ndjson" > "$TMP/cx.out" 2>&1; rc=$?
  [ -n "${RECEIVER:-}" ] && [ "$rc" = 1 ] && has_match -F "type mismatch in theorem $RECEIVER " < "$TMP/cx.out" \
    && ok "con-leche rejects a proof of $DONOR handed in as $RECEIVER, as a type mismatch there" \
    || no "con-leche on the swapped export: rc=$rc, expected 1 with a type mismatch at ${RECEIVER:-?}: $(grep -v 'stats:' "$TMP/cx.out" | tail -2 | tr '\n' ' ')"
  nanoda "$TMP/swapped.ndjson" > "$TMP/kx.out" 2>&1; rc=$?
  [ "$rc" != 0 ] && has_match -F "assertion failed: self.def_eq" < "$TMP/kx.out" \
    && ok "nanoda fails the swapped proof at a definitional-equality check (rc=$rc)" \
    || no "nanoda on the swapped export: rc=$rc, expected a def_eq failure: $(tail -3 "$TMP/kx.out" | tr '\n' ' ')"

  rm -f "$TMP/swapped.ndjson"

  echo "=== T/D: corrupted export, cut mid-record and missing a record ==="
  # A whole-record prefix is valid. Cut one byte inside a record near the midpoint.
  # For the drop, remove the expression used as the first exported theorem's proof.
  local c con_error nanoda_error nanoda_rc
  for c in cut dropped; do
    python3 - "$EXPORT" "$TMP/$c.ndjson" "$c" <<'PY_CONTROL' || { no "could not generate the $c export"; finish; }
import json, os, re, sys

source, output, corruption = sys.argv[1:]
with open(source, "rb") as stream, open(output, "xb") as corrupted:
    if corruption == "cut":
        stream.seek(os.fstat(stream.fileno()).st_size // 2)
        stream.readline()
        if stream.read(1) != b"{":
            raise ValueError("missing record after cut point")
        remaining = stream.tell()
        stream.seek(0)
        while remaining:
            chunk = stream.read(min(remaining, 1024 * 1024))
            if not chunk:
                raise ValueError("unexpected EOF before cut point")
            corrupted.write(chunk)
            remaining -= len(chunk)
    else:
        theorem = next(json.loads(line)["thm"] for line in stream if line.startswith(b'{"thm"'))
        proof_index = theorem["value"]
        proof = re.compile(rb'"ie"\s*:\s*' + str(proof_index).encode("ascii") + rb'\s*[,}]')
        stream.seek(0)
        removed = 0
        for line in stream:
            if proof.search(line) and json.loads(line).get("ie") == proof_index:
                removed += 1
            else:
                corrupted.write(line)
        if removed != 1:
            raise ValueError("expected one expression referenced by the first theorem's proof")
PY_CONTROL
    [ -s "$TMP/$c.ndjson" ] || { no "generated $c export is empty"; finish; }
    # These diagnostics and statuses belong to the checker revisions in external.pins.
    case "$c" in
      cut)
        con_error=":[0-9]+: expected ',' or '}' \(byte 1\)$"
        nanoda_error='^Error: EOF while parsing an object at line 1 column 1$'
        nanoda_rc=1 ;;
      dropped)
        con_error=':[0-9]+: undefined expr index [0-9]+$'
        nanoda_error='^assertion failed: \(idx as usize\) < self\.dag\.exprs\.len\(\)$'
        nanoda_rc=101 ;;
    esac
    conleche "$TMP/$c.ndjson" > "$TMP/c-$c.out" 2>&1; rc=$?
    [ "$rc" = 3 ] && has_match -E "^con-leche: .*$con_error" < "$TMP/c-$c.out" \
      && ! has_match -E "^con-leche: accepted" < "$TMP/c-$c.out" \
      && ok "con-leche rejects the $c export with the expected parser diagnostic" \
      || no "con-leche on the $c export: expected parser rejection, rc=$rc: $(tail -2 "$TMP/c-$c.out" | tr '\n' ' ')"
    nanoda "$TMP/$c.ndjson" > "$TMP/k-$c.out" 2>&1; rc=$?
    [ "$rc" = "$nanoda_rc" ] && has_match -E "$nanoda_error" < "$TMP/k-$c.out" \
      && ! has_match -E "^Checked [0-9]+ declarations with no errors$" < "$TMP/k-$c.out" \
      && ok "nanoda rejects the $c export with the expected parser diagnostic" \
      || no "nanoda on the $c export: expected parser rejection, rc=$rc: $(tail -2 "$TMP/k-$c.out" | tr '\n' ' ')"
    rm -f "$TMP/$c.ndjson"
  done

  echo "=== F: declaration fidelity controls, a declaration changed under unchanged statements ==="
  forged_controls "$EXPORT" "$control_prefix"
  rm -rf "$TMP"
  echo "=== $PROOF_PKG export, re-check and controls: $((SECONDS-started))s ==="
}

# The compiler root need not import evidence. Run the same checks against each root's own environment.
if [ "$target" != compiler ]; then
  PROOF_PKG=SpecAndEvidence PROOF_ROOT_ENV=1 check_export ConcreteSpecEvidence spec s12:ConcreteSpec ConcreteSpec ConcreteSpecEvidence
fi
if [ "$target" != spec ]; then
  PROOF_PKG=Concrete PROOF_ROOT_ENV=1 check_export Concrete compiler s8:Concrete
fi
export PROOF_PKG=SpecAndEvidence
echo "=== N: name encoding control ==="
# Dotted names are not injective (`a.b` as one component and as two print alike), and stripping `«»`
# is not safe on UTF-8 under LC_ALL=C. Both encoders must give these three names three different
# encodings, and the same ones.
printf '%s\n' 'theorem ConcreteSpecControl.«a.b» : True := trivial' \
  'theorem ConcreteSpecControl.a.b : True := trivial' 'theorem ConcreteSpecControl.«λ» : True := trivial' > "$TMP/c-names.lean"
population encoded "$TMP/c-names.lean" 2>/dev/null | grep -F 'ConcreteSpecControl' | cut -f2 | sort > "$TMP/enc-lean.txt"
printf '%s\n' '{"in":1,"str":{"pre":0,"str":"ConcreteSpecControl"}}' '{"in":2,"str":{"pre":1,"str":"a.b"}}' \
  '{"in":3,"str":{"pre":1,"str":"a"}}' '{"in":4,"str":{"pre":3,"str":"b"}}' '{"in":5,"str":{"pre":1,"str":"λ"}}' > "$TMP/names.ndjson"
$INV encode "$TMP/names.ndjson" | sed -n '2p;4p;5p' | sort > "$TMP/enc-py.txt"
[ "$(sort -u "$TMP/enc-lean.txt" | grep -c .)" = 3 ] && cmp -s "$TMP/enc-lean.txt" "$TMP/enc-py.txt" \
  && ok "«a.b», a.b and «λ» get three distinct encodings, the same in Lean and in the stream reader" \
  || no "name encodings: Lean [$(echo $(cat "$TMP/enc-lean.txt"))] stream [$(echo $(cat "$TMP/enc-py.txt"))]"
# Every output of both readers is line-based (most tab-separated), so a name holding a tab or a line
# break could shift or split a row (an axiom list gaining an allowlisted line). Both refuse it.
printf 'theorem ConcreteSpecControl.«a\tb» : True := trivial\n' > "$TMP/c-tab.lean"
population heads "$TMP/c-tab.lean" > "$TMP/c-tab.out" 2>&1 && LRC=0 || LRC=$?
printf '%s\n' '{"in":1,"str":{"pre":0,"str":"ConcreteSpecControl"}}' \
  '{"in":2,"str":{"pre":1,"str":"Classical.choice\nQuot.sound"}}' > "$TMP/c-nl.ndjson"
$INV encode "$TMP/c-nl.ndjson" > "$TMP/c-nl.out" 2>&1 && PRC=0 || PRC=$?
[ "$LRC" != 0 ] && grep -q 'control character' "$TMP/c-tab.out" && [ "$PRC" != 0 ] && grep -q 'control character' "$TMP/c-nl.out" \
  && ok "a name holding a tab (Lean, heads mode) or a line break (stream reader) fails the run" \
  || no "control-character names: Lean rc=$LRC '$(head -c 200 "$TMP/c-tab.out")', stream rc=$PRC '$(head -c 200 "$TMP/c-nl.out")'"
# A record repeating a key reads differently to readers that keep the first and the last value, so
# the stream reader refuses it (here a name record naming two indices).
printf '%s\n' '{"in":1,"in":2,"str":{"pre":0,"str":"ConcreteSpecControl"}}' > "$TMP/c-dup.ndjson"
$INV encode "$TMP/c-dup.ndjson" > "$TMP/c-dup.out" 2>&1 && DRC=0 || DRC=$?
[ "$DRC" != 0 ] && grep -q 'repeats a key' "$TMP/c-dup.out" \
  && ok "a record repeating a key fails the stream reader" \
  || no "a record repeating a key: stream reader rc=$DRC '$(head -c 200 "$TMP/c-dup.out")'"
# Likewise each malformed index, in a stream otherwise well-formed for the mode that reads it (each
# accepted without its check): a name, level or expression index defined twice, a name whose
# prefix is undefined, an index that is negative or not an integer; and a metadata version that is
# not one printable word (the shell compares the first line of `meta`'s space-separated output).
malformed() { # <label> <mode> <expected refusal> <record>…
  local label="$1"
  local mode="$2"
  local want="$3"
  local rc
  shift 3
  printf '%s\n' "$@" > "$TMP/c-$label.ndjson"
  $INV "$mode" "$TMP/c-$label.ndjson" > "$TMP/c-$label.out" 2>&1 && rc=0 || rc=$?
  [ "$rc" = 1 ] && grep -qF "export_inventory.py: $want" "$TMP/c-$label.out" \
    && ok "the stream reader ($mode) refuses $label: $want" \
    || no "$label: expected exit 1 and '$want', got rc=$rc '$(head -c 200 "$TMP/c-$label.out")'"
}
malformed name-twice encode 'name index 1 is defined twice' \
  '{"in":1,"str":{"pre":0,"str":"ConcreteSpecControl"}}' '{"in":1,"str":{"pre":0,"str":"Other"}}'
malformed undefined-prefix encode 'name index 2 names an undefined prefix 1' \
  '{"in":2,"str":{"pre":1,"str":"ConcreteSpecControl"}}'
malformed negative-index encode 'name index -1 is not a natural number' \
  '{"in":-1,"str":{"pre":0,"str":"ConcreteSpecControl"}}'
malformed fractional-index encode 'name index 1.5 is not a natural number' \
  '{"in":1.5,"str":{"pre":0,"str":"ConcreteSpecControl"}}'
malformed level-twice decls 'level index 1 is defined twice' '{"il":1,"succ":0}' '{"il":1,"succ":0}'
malformed expression-twice decls 'expression index 0 is defined twice' '{"ie":0,"sort":0}' '{"ie":0,"sort":0}'
# And each record not of its kind's shape, accepted by a reader that looks only for the keys it needs:
# a reference that is a boolean or a float (Python's dict identifies true and 1.0 with 1), a record
# of two kinds, of none, or with a key its kind's value does not have or without one it has, a level
# `max` of three levels, a list that is an empty object, and a value that is not an object.
# The objects of fixed shape inside a record are held to theirs too: the metadata and its three
# objects, and a definition's reducibility hints ("opaque", "abbrev" or {"regular": height}).
CONTROL_NAME='{"in":1,"str":{"pre":0,"str":"ConcreteSpecControl"}}'
malformed boolean-reference decls "axiom record: the reference True is not a natural number" "$CONTROL_NAME" \
  '{"ie":0,"sort":0}' '{"axiom":{"name":true,"levelParams":[],"type":0,"isUnsafe":false}}'
malformed float-reference decls "axiom record: the reference 1.0 is not a natural number" "$CONTROL_NAME" \
  '{"ie":0,"sort":0}' '{"axiom":{"name":1.0,"levelParams":[],"type":0,"isUnsafe":false}}'
malformed two-kinds encode "str record: holds the keys ['in', 'num', 'str'], not ['in', 'str']" \
  '{"in":1,"str":{"pre":0,"str":"ConcreteSpecControl"},"num":{"pre":0,"i":1}}'
malformed no-kind encode "a record of no known kind holds the keys ['other']" "$CONTROL_NAME" '{"other":1}'
malformed extra-key encode "str record: holds the keys ['i', 'pre', 'str'], not ['pre', 'str']" \
  '{"in":1,"str":{"pre":0,"str":"ConcreteSpecControl","i":1}}'
malformed missing-key names "axiom record: holds the keys ['levelParams', 'name', 'type'], not ['isUnsafe', 'levelParams', 'name', 'type']" \
  "$CONTROL_NAME" '{"ie":0,"sort":0}' '{"axiom":{"name":1,"levelParams":[],"type":0}}'
malformed three-levels decls 'max record: [0, 0, 0] is not a list of its form' '{"il":1,"max":[0,0,0]}'
malformed object-for-list names 'axiom record: {} is not a list of its form' "$CONTROL_NAME" \
  '{"ie":0,"sort":0}' '{"axiom":{"name":1,"levelParams":{},"type":0,"isUnsafe":false}}'
malformed not-an-object decls 'app record: [0, 0] is not an object' '{"ie":0,"sort":0}' '{"ie":1,"app":[0,0]}'
malformed version-line-break meta 'a metadata version is not one printable word' \
  '{"meta":{"exporter":{"name":"lean4export","version":"3.1.0"},"format":{"version":"3.1.0"},"lean":{"githash":"0","version":"x\nx"}}}'
malformed metadata-extra-key meta "meta record: holds the keys ['githash', 'other', 'version'], not ['githash', 'version']" \
  '{"meta":{"exporter":{"name":"lean4export","version":"3.1.0"},"format":{"version":"3.1.0"},"lean":{"githash":"0","version":"4.35.0","other":0}}}'
CONTROL_DEF='{"def":{"name":1,"levelParams":[],"type":0,"value":0,"safety":"safe","all":[1],"hints":'
malformed hints-extra-key decls "def record: holds the keys ['extra', 'regular'], not ['regular']" "$CONTROL_NAME" \
  '{"ie":0,"sort":0}' "$CONTROL_DEF"'{"regular":1,"extra":0}}}'
malformed unknown-hint decls "def record: 'other' is not a reducibility hint" "$CONTROL_NAME" \
  '{"ie":0,"sort":0}' "$CONTROL_DEF"'"other"}}'
finish
