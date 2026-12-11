#!/usr/bin/env bash
# AXIOM INVENTORY: every theorem of the specification, evidence, and compiler depends transitively
# on only propext, Quot.sound and Classical.choice (Q9.17). Each library has its own golden.
#
#   P  population: every source module in each library is in the root's import closure (a
#      module outside it is neither built by default nor read here), and every module whose file
#      declares a theorem contributes one, so the population cannot shrink unnoticed;
#   A  every theorem's transitive axioms (Lean.collectAxioms) are among the standard three;
#   G  the inventory's golden view equals its golden byte for byte. The view is the inventory
#      (`<theorem>\t<axioms>`) with every simp auxiliary `<parent>._simp_<i>_<j>` that Lean
#      generated (it has no declaration ranges: theorems.lean PROOF_MODE=generated), whose parent is
#      a theorem of the inventory and whose axioms are among the parent's folded into the parent's
#      row, which counts them in a third column (`fold_auxiliaries`). A theorem written in a source
#      file keeps its own row whatever its name. A theorem added, removed or
#      renamed, one that starts or stops using an axiom, or a change in a theorem's number of simp
#      auxiliaries changes the golden in the same commit, where review sees it; A still checks every
#      auxiliary. `--update` rewrites it from the build.
#   C  no constant of any kind in ConcreteChecks (the controls and fixtures library, which has no
#      theorem inventory) depends transitively on sorryAx (scripts/proofs/trust_ban.sh bans the
#      rest of its trust axioms).
#
# Status: design. README.md records the owner-decided target: check standard axioms over every
# ConcreteSpec constant, including generated helpers; pin only source-named theorems in the golden.
# Classification and exact generating declarations must come from compiler-produced provenance
# persisted with declarations in oleans, never names or manual review. Compiler provenance is
# decided; toolchain implementation and task allocation remain prerequisites. Until validated
# persistent provenance and its consumer exist, the full-theorem G above is an interim safeguard.
# Its fold of simp auxiliaries is presentation only: it exempts nothing from A, a fold that hides
# an axiom is impossible (an auxiliary keeps its row unless its parent's axioms cover its own), and
# it folds only declarations without source ranges, so a source-written theorem cannot hide behind
# an auxiliary's name. Provenance replaces the name match when it exists.
# No baseline-SHA removal exception is the end state.
#
# NEGATIVE CONTROLS run the same code on bad inputs and require the failure: an axiom declared and
# used by a control theorem fails A naming it; new theorems, a private one included, differ from the
# golden; a golden missing a theorem, carrying an extra one, or
# recording other axioms fails G; a control module outside the import closure fails P; a
# ConcreteChecks declaration refused inside `#guard_msgs (drop error)` fails C naming it.
set -uo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/../checks/lib/gate_env.sh" || exit 2
ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
cd "$ROOT_DIR"
CHECK_NAME=PROOF-AXIOMS
source scripts/proofs/lib.sh
# nonstandard FILE → the theorems of an inventory with an axiom outside the standard three
nonstandard() {
  awk -F'\t' -v std=" $STANDARD_AXIOMS " '{ n = split($2, a, " ")
    for (i = 1; i <= n; i++) if (index(std, " " a[i] " ") == 0) { print $1 " (" a[i] ")"; break } }' "$1"
}
standard_only() {
  local bad
  bad=$(nonstandard "$1") || return 2
  if [ -n "$bad" ]; then
    printf '%s\n' "$bad"
    return 1
  fi
}
# golden_diff VIEW GOLDEN → the differing lines, empty when equal
golden_diff() { diff <(grep -v '^#' "$2") "$1" | grep '^[<>]'; }
# source_shaped GENERATED → the range-less theorems whose last name component is not one Lean
# generates (an auxiliary proof or simp auxiliary; a reserved equation, induction, case or
# congruence name; a constructor's injectivity or sizeOf lemma; a structural recursor of a
# proposition and its equation; a well-founded or matcher helper); empty when there are none. Declaration ranges are what tell a generated theorem
# from a written one, so a written name among the range-less ones means ranges did not load (a
# `module` file keeps them in its server part; a toolchain can move them), and the fold would
# treat written theorems as generated.
GENERATED_SHAPE='^(_proof_[0-9]+(_[0-9]+)*|_simp_[0-9]+(_[0-9]+)*|eq_[0-9]+|eq_def|eq_unfold|else_eq|congr_simp|congr_eq_[0-9]+|hcongr_[0-9]+|induct|induct_unfolding|mutual_induct|fun_cases|fun_cases_unfolding|splitter|hinj|inj|injEq|sizeOf_spec|_sizeOf_[0-9]+_eq|ofNat_ctorIdx|brecOn(_[0-9]+)?|_arg_pusher|_unary)$'
source_shaped() {
  awk -v shape="$GENERATED_SHAPE" '{
    n = split($1, part, ".")
    # `T.brecOn.eq` (`T.brecOn_<i>.eq`): the unfolding equation of a structural recursor.
    if (part[n] == "eq" && n > 1 && part[n - 1] ~ /^brecOn(_[0-9]+)?$/) next
    if (part[n] !~ shape) print $1
  }' "$1"
}

# fold_auxiliaries INVENTORY GENERATED → its golden view (G above). GENERATED lists the theorems
# without declaration ranges. A simp auxiliary that is not among them, names no theorem of the
# inventory, or uses an axiom its parent does not, keeps its own row.
fold_auxiliaries() {
  awk -F'\t' -v generatedFile="$2" '
    function among(axioms, parent,   n, i, mine, theirs, have) {
      n = split(parent, theirs, " "); for (i = 1; i <= n; i++) have[theirs[i]] = 1
      n = split(axioms, mine, " "); for (i = 1; i <= n; i++) if (!(mine[i] in have)) return 0
      return 1
    }
    BEGIN { while ((getline name < generatedFile) > 0) generated[name] = 1; close(generatedFile) }
    NR == FNR { axioms[$1] = $2; next }
    {
      if (($1 in generated) && match($1, /\._simp_[0-9]+_[0-9]+$/)) {
        parent = substr($1, 1, RSTART - 1)
        if ((parent in axioms) && among($2, axioms[parent])) { folded[parent]++; next }
      }
      rows[++count] = $0; names[count] = $1
    }
    END {
      for (r = 1; r <= count; r++)
        print rows[r] ((names[r] in folded) ? "\t+" folded[names[r]] " simp auxiliaries" : "")
    }' "$1" "$1"
}

audit_library() {
  local pkg=$1
  local golden=$2
  local inventory="$TMP/$pkg.tsv"
  local gap unseen count delta bad
  export PROOF_PKG="$pkg"

  echo "=== $pkg: theorem population and axioms ==="
  population theorems > "$inventory" || { cat "$inventory" >&2; no "$pkg theorem enumeration failed"; return; }
  population imported > "$TMP/imported.txt" || { no "$pkg import enumeration failed"; return; }
  gap=$(closure_gap "$TMP/imported.txt" "$pkg") || { no "$pkg root module comparison failed"; return; }
  [ -z "$gap" ] && ok "all $pkg source modules are in the root's import closure" \
    || no "$pkg modules outside the import closure: $gap"

  population environment > "$TMP/environment.txt" || { no "$pkg environment module enumeration failed"; return; }
  gap=$(closure_gap "$TMP/environment.txt" "$pkg") || { no "$pkg environment module comparison failed"; return; }
  [ -z "$gap" ] || { no "$pkg source modules outside the theorem environment: $gap"; return; }

  population modules > "$TMP/env-modules.txt" || { no "$pkg theorem module enumeration failed"; return; }
  grep -rlE '^\s*(@\[[^]]*\]\s*)?(private |protected )*theorem ' "$pkg" "$pkg.lean" --include='*.lean' \
    | sed -E 's#\.lean$##; s#/#.#g' | sort -u > "$TMP/src-theorem-modules.txt"
  unseen=$(comm -23 "$TMP/src-theorem-modules.txt" <(sort -u "$TMP/env-modules.txt"))
  count=$(grep -c . "$inventory")
  [ -s "$TMP/src-theorem-modules.txt" ] && [ -z "$unseen" ] && [ "$count" -gt 0 ] \
    && ok "$count $pkg theorems from all source modules that declare one" \
    || no "$pkg population: $count theorems; modules declaring theorems but absent: $unseen"

  if ! bad=$(standard_only "$inventory"); then
    no "$pkg theorems using a non-standard axiom: $bad"
    return
  fi
  ok "every $pkg theorem's transitive axioms are among $STANDARD_AXIOMS"
  population generated > "$TMP/$pkg.generated.txt" || { no "$pkg generated-theorem enumeration failed"; return; }
  bad=$(source_shaped "$TMP/$pkg.generated.txt")
  if [ -n "$bad" ]; then
    no "$pkg theorems without declaration ranges but with written names (ranges did not load?): $(echo "$bad" | head -5 | tr '\n' ' ')"
    return
  fi
  fold_auxiliaries "$inventory" "$TMP/$pkg.generated.txt" > "$TMP/$pkg.view.tsv" || { no "$pkg golden view failed"; return; }

  if [ "${3:-}" = --update ]; then
    {
      echo "# Per-theorem transitive axioms of $pkg (scripts/proofs/axioms.sh). Regenerate with"
      echo "# bash scripts/proofs/axioms.sh --update; review every changed line. A third column counts"
      echo "# the simp auxiliaries folded into a theorem's row (their axioms are among its own)."
      cat "$TMP/$pkg.view.tsv"
    } > "$golden" || { no "could not write $golden"; return; }
    ok "wrote $golden ($count theorems)"
    return
  fi
  [ -r "$golden" ] || { no "$golden is missing or unreadable (bash scripts/proofs/axioms.sh --update)"; return; }
  sed '/^#/d' "$golden" > "$TMP/golden.tsv" || { no "could not read $golden"; return; }
  if cmp -s "$TMP/$pkg.view.tsv" "$TMP/golden.tsv"; then
    ok "the inventory's golden view equals $golden ($count theorems)"
  else
    delta=$(golden_diff "$TMP/$pkg.view.tsv" "$golden")
    no "the inventory differs from $golden (< golden, > build; regenerate with --update and review): $(printf '%s\n' "$delta" | head -10 | tr '\t\n' ' |')"
  fi
}

# Constructive boundary check via `Lean.collectAxioms` directly (no `#print axioms` text
# scraping), paired with an in-chain negative control that plants `Classical.choice` inside
# a shadowed `ConcreteSpec/StageGrammar.lean` (`earlyVerification.proposalSize`) and runs
# the exact same `Lean.collectAxioms` probe against it.
slice_parser_constructive_check() {
  local probe="$TMP/slice-parser-axioms.lean"
  local probe_setup="$TMP/slice-parser-axioms.setup.json"
  local probe_out="$TMP/slice-parser-axioms.out"
  local probe_err="$TMP/slice-parser-axioms.err"
  local neg_dir="$TMP/parser-chain-neg/ConcreteSpec"
  local neg_src="$neg_dir/StageGrammar.lean"
  local neg_src_setup="$TMP/parser-chain-neg/StageGrammar.setup.json"
  local neg_olean="$neg_dir/StageGrammar.olean"
  local neg_build_log="$TMP/parser-chain-neg/build.log"
  local neg_probe_setup="$TMP/parser-chain-neg/probe.setup.json"
  local neg_out="$TMP/parser-chain-neg/probe.out"
  local neg_err="$TMP/parser-chain-neg/probe.err"
  local target_count=12

  echo "=== ConcreteSpec: constructive sliceParser boundary (Lean.collectAxioms, no Classical.choice) ==="
  cat > "$probe" <<'EOF'
import Lean
import ConcreteSpec.StageGrammar
import ConcreteSpec.Proofs.SliceGrammar

open Lean Elab Command in
run_cmd do
  let env ← getEnv
  let allowed : List Name := [``propext, ``Quot.sound]
  let targets : List Name := [
    ``ConcreteSpec.StageGrammar.sliceParser,
    ``ConcreteSpec.StageGrammar.sliceVerifierInputs,
    ``ConcreteSpec.StageGrammar.earlySharedGrammar_productive,
    ``ConcreteSpec.StageGrammar.sliceParser_rank_le,
    ``ConcreteSpec.StageGrammar.sliceParser_stepsPerToken_ge,
    ``ConcreteSpec.StageGrammar.sliceParser_nonExhausted,
    ``ConcreteSpec.StageGrammar.sliceParser_steps_le,
    ``ConcreteSpec.StageGrammar.sliceParser_ok_derives_iff,
    ``ConcreteSpec.StageGrammar.sliceParser_ok_iff,
    ``ConcreteSpec.StageGrammar.sliceParser_unsupported_iff,
    ``ConcreteSpec.StageGrammar.sliceParser_malformed_iff,
    ``ConcreteSpec.StageGrammar.sliceParser_unsupported_ne_program
  ]
  let mut bad : Array String := #[]
  for target in targets do
    unless env.contains target do
      throwError "missing constructive target: {target}"
    let axioms ← Lean.collectAxioms target
    let forbidden := axioms.toList.filter fun ax => !allowed.contains ax
    if !forbidden.isEmpty then
      bad := bad.push s!"{target}: {forbidden}"
  if !bad.isEmpty then
    throwError "forbidden axioms in constructive sliceParser boundary: {String.intercalate "; " bad.toList}"
  IO.println s!"CONSTRUCTIVE_OK: {targets.length} targets"
EOF

  if "$LAKE" setup-file "$probe" > "$probe_setup" 2> "$probe_err" &&
     "$LAKE" env env -u LEAN_PATH lean --setup="$probe_setup" "$probe" > "$probe_out" 2>> "$probe_err" &&
     grep -Fxq "CONSTRUCTIVE_OK: $target_count targets" "$probe_out"; then
    ok "sliceParser, sliceVerifierInputs, earlySharedGrammar_productive, and all 9 sliceParser_* lemmas use no Classical.choice (Lean.collectAxioms)"
  else
    no "constructive sliceParser Lean.collectAxioms check failed: $(head -5 "$probe_out" "$probe_err" | tr '\n' ' ')"
  fi

  mkdir -p "$neg_dir"
  if ! python3 -I - ConcreteSpec/StageGrammar.lean "$neg_src" <<'PY'
import sys
src_path, dst_path = sys.argv[1], sys.argv[2]
text = open(src_path, encoding="utf-8").read()
old = "  proposalSize := earlyVerification_proposalSize"
new = "  proposalSize := (Classical.em True).elim (fun _ => earlyVerification_proposalSize) (fun _ => earlyVerification_proposalSize)"
if text.count(old) != 1:
    sys.stderr.write(f"expected one occurrence of {old!r} in {src_path}\n")
    sys.exit(1)
open(dst_path, "w", encoding="utf-8").write(text.replace(old, new, 1))
PY
  then
    no "control: failed to construct parser-chain Classical.choice mutation"
    return
  fi
  if cmp -s ConcreteSpec/StageGrammar.lean "$neg_src"; then
    no "control: parser-chain Classical.choice mutation did not modify StageGrammar.lean"
    return
  fi

  if ! "$LAKE" setup-file ConcreteSpec/StageGrammar.lean > "$neg_src_setup" 2> "$neg_build_log" ||
     ! "$LAKE" env env -u LEAN_PATH lean --setup="$neg_src_setup" -o "$neg_olean" "$neg_src" >> "$neg_build_log" 2>&1; then
    no "control: mutated StageGrammar.lean failed to elaborate: $(head -8 "$neg_build_log" | tr '\n' ' ')"
    return
  fi

  if ! python3 -I - "$probe_setup" "$neg_probe_setup" "$neg_olean" <<'PY'
import json, sys
src_setup, dst_setup, neg_olean = sys.argv[1], sys.argv[2], sys.argv[3]
data = json.load(open(src_setup, encoding="utf-8"))
arts = data.get("importArts", {})
if "ConcreteSpec.StageGrammar" not in arts:
    sys.stderr.write("ConcreteSpec.StageGrammar missing from probe importArts\n")
    sys.exit(1)
arts["ConcreteSpec.StageGrammar"] = [[neg_olean]]
json.dump(data, open(dst_setup, "w", encoding="utf-8"))
PY
  then
    no "control: failed to rewrite probe setup JSON for mutated StageGrammar.olean"
    return
  fi

  if "$LAKE" env env -u LEAN_PATH lean --setup="$neg_probe_setup" "$probe" > "$neg_out" 2> "$neg_err"; then
    no "control: constructive sliceParser Lean.collectAxioms probe unexpectedly accepted Classical.choice planted in StageGrammar.earlyVerification"
  elif grep -Fq "Classical.choice" "$neg_out" "$neg_err" &&
       grep -Fq "ConcreteSpec.StageGrammar.sliceParser" "$neg_out" "$neg_err"; then
    ok "control: constructive sliceParser Lean.collectAxioms probe rejects Classical.choice planted inside StageGrammar.earlyVerification"
  else
    no "control: parser-chain negative control failed with unexpected output: $(head -5 "$neg_out" "$neg_err" | tr '\n' ' ')"
  fi
}

# with_sorry FILE → the constants of a PROOF_MODE=constants listing that depend on sorryAx
with_sorry() {
  awk -F'\t' '{ n = split($3, a, " "); for (i = 1; i <= n; i++) if (a[i] == "sorryAx") { print $1; break } }' "$1"
}
# C: the checks library (controls and fixtures, outside the theorem inventories) declares nothing
# that depends on sorryAx. A declaration Lean refuses inside `#guard_msgs` is still added, with a
# sorryAx body, so a control must be an anonymous `example`.
checks_library() {
  local bad count
  echo "=== ConcreteChecks: no declaration depends on sorryAx ==="
  PROOF_PKG=ConcreteChecks population constants > "$TMP/checks.tsv" \
    || { no "ConcreteChecks constant enumeration failed"; return; }
  count=$(grep -c . "$TMP/checks.tsv")
  bad=$(with_sorry "$TMP/checks.tsv")
  [ "$count" -gt 0 ] && [ -z "$bad" ] && ok "none of the $count ConcreteChecks constants depends on sorryAx" \
    || no "ConcreteChecks: $count constants; depending on sorryAx: $(echo $bad)"
}

GOLDEN=scripts/proofs/axioms.golden
EVIDENCE_GOLDEN=scripts/proofs/evidence_axioms.golden
COMPILER_GOLDEN=scripts/proofs/compiler_axioms.golden
audit_library ConcreteSpec "$GOLDEN" "${1:-}"
audit_library ConcreteSpecEvidence "$EVIDENCE_GOLDEN" "${1:-}"
audit_library Concrete "$COMPILER_GOLDEN" "${1:-}"
checks_library
if [ "${1:-}" != --update ]; then
  slice_parser_constructive_check
fi
if [ "${1:-}" = --update ] || [ "$FAIL" != 0 ]; then finish; fi

echo "=== negative controls ==="
# A retired library still resolves through raw Lean when its old output is on
# the search path. Exercise the same audit and exit status used by this gate.
(
  set -e
  TMP="$TMP/renamed-import"
  mkdir "$TMP"
  cp "$ROOT_DIR/lean-toolchain" "$TMP/"
  cd "$TMP"
  echo 'def rowProbe := true' > RetiredRowHelper.lean
  "$LAKE" -d "$ROOT_DIR" env lean -R . -o RetiredRowHelper.olean RetiredRowHelper.lean
  mv RetiredRowHelper.lean RenamedRowHelper.lean
  sed '/^import Lean$/a import RetiredRowHelper' "$ENUMERATOR" > broken-import.lean
  export LEAN_PATH="$TMP"
  cd "$ROOT_DIR"
  ENUMERATOR="$TMP/broken-import.lean"
  PROOF_MODE=modules "$LAKE" env lean "$ENUMERATOR" > "$TMP/raw-import.log"
  PASS=0; FAIL=0
  audit_library ConcreteSpec "$GOLDEN"
  finish
) > "$TMP/broken-import.log" 2>&1; rc=$?
if [ "$rc" = 1 ] && grep -Fq "unknown module prefix 'RetiredRowHelper'" "$TMP/broken-import.log" &&
   grep -Fxq 'PROOF-AXIOMS: PASS=0 FAIL=1' "$TMP/broken-import.log"; then
  ok "control: the axiom audit rejects the renamed enumerator import despite its loadable .olean"
else
  cat "$TMP/broken-import.log" >&2
  no "control: expected the missing RetiredRowHelper import to fail the axiom audit (rc=$rc)"
fi

axiom_controls() {
  local PROOF_PKG=$1
  export PROOF_PKG
  local golden=$2
  local inventory="$TMP/$PROOF_PKG.tsv"
  local namespace="${PROOF_PKG}Control"
  local bad delta first
  cat > "$TMP/c-axiom.lean" <<EOF
axiom $namespace.extra : 1 = 2
theorem $namespace.usesExtra : 2 = 1 := $namespace.extra.symm
EOF
  if ! population theorems "$TMP/c-axiom.lean" > "$TMP/c-axiom.tsv" 2>"$TMP/c-axiom.err"; then
    no "control: $PROOF_PKG axiom enumeration failed: $(head -2 "$TMP/c-axiom.err")"
  elif bad=$(standard_only "$TMP/c-axiom.tsv") || [ "$bad" != "$namespace.usesExtra ($namespace.extra)" ]; then
    no "control: $PROOF_PKG extra-axiom theorem was not refused alone: '$bad'"
  else
    ok "control: $PROOF_PKG refuses only the theorem using the declared axiom"
  fi

  # A source-written theorem named like a simp auxiliary of `clean` keeps its own row.
  cat > "$TMP/c-clean.lean" <<EOF
theorem $namespace.clean : 1 = 1 := rfl
theorem $namespace.clean._simp_1_1 : 3 = 3 := rfl
private theorem $namespace.hidden : 2 = 2 := rfl
EOF
  if population theorems "$TMP/c-clean.lean" > "$TMP/c-clean.tsv" && standard_only "$TMP/c-clean.tsv" &&
     population generated "$TMP/c-clean.lean" > "$TMP/c-clean.generated.txt" &&
     fold_auxiliaries "$TMP/c-clean.tsv" "$TMP/c-clean.generated.txt" > "$TMP/c-clean.view.tsv"; then
    # A private name includes the random filename of the temporary enumerator.
    delta=$(golden_diff "$TMP/c-clean.view.tsv" "$golden" |
      sed -E "s/^> _private\\..*\\.0\\.$namespace\\./> _private.0.$namespace./")
    [ "$delta" = "$(printf '> %s.clean\t\n> %s.clean._simp_1_1\t\n> _private.0.%s.hidden\t' \
        "$namespace" "$namespace" "$namespace")" ] \
      && ok "control: new $PROOF_PKG public and private theorems change the golden; a source-written _simp_ name is not folded" \
      || no "control: new $PROOF_PKG public and private theorems gave the diff '$delta'"
  else
    no "control: $PROOF_PKG axiom-free theorem enumeration or axiom check failed"
  fi

  local view="$TMP/$PROOF_PKG.view.tsv"
  first=$(head -1 "$view" | cut -f1)
  awk -F'\t' -v first="$first" '$1 != first' "$golden" > "$TMP/g-missing"
  [ "$(golden_diff "$view" "$TMP/g-missing")" = "> $(head -1 "$view")" ] \
    && ok "control: $PROOF_PKG golden missing $first differs" \
    || no "control: $PROOF_PKG golden missing $first did not produce the expected difference"
  awk -F'\t' 'BEGIN{OFS="\t"} !/^#/ && !done && $2 == "" { $2 = "propext"; done = 1 } { print }' "$golden" > "$TMP/g-axiom"
  [ -n "$(golden_diff "$view" "$TMP/g-axiom")" ] \
    && ok "control: a changed $PROOF_PKG golden axiom set differs" \
    || no "control: a changed $PROOF_PKG golden axiom set compared equal"
}
axiom_controls ConcreteSpec "$GOLDEN"
axiom_controls ConcreteSpecEvidence "$EVIDENCE_GOLDEN"
axiom_controls Concrete "$COMPILER_GOLDEN"

# A declaration refused inside `#guard_msgs (drop error)` is planted in the checks population; C
# must name it, and only it.
printf '%s\n' '#guard_msgs (drop error) in' 'def ConcreteChecksControl.planted : Nat := "planted"' \
  > "$TMP/c-checks.lean"
if PROOF_PKG=ConcreteChecks population constants "$TMP/c-checks.lean" > "$TMP/c-checks.tsv" 2> "$TMP/c-checks.err" &&
   [ "$(with_sorry "$TMP/c-checks.tsv")" = ConcreteChecksControl.planted ]; then
  ok "control: a ConcreteChecks declaration refused inside #guard_msgs is reported for sorryAx"
else
  no "control: the planted ConcreteChecks declaration was not reported alone: '$(with_sorry "$TMP/c-checks.tsv" | tr '\n' ' ')' $(head -2 "$TMP/c-checks.err" | tr '\n' ' ')"
fi

# The golden view folds a generated simp auxiliary only into a theorem of the inventory whose
# axioms include its own, and counts it there; every other row, a source-written one with an
# auxiliary's name (Fold.parent._simp_4_1) included, is kept as it is.
printf '%s\t%s\n' Fold.parent propext Fold.parent._simp_1_2 propext Fold.parent._simp_3_1 '' \
  Fold.parent._simp_4_1 '' Fold.bare '' Fold.bare._simp_1_1 propext Fold.orphan._simp_1_1 propext \
  Fold.parentish_simp_1_1 '' > "$TMP/fold.tsv"
printf '%s\n' Fold.parent._simp_1_2 Fold.parent._simp_3_1 Fold.bare._simp_1_1 Fold.orphan._simp_1_1 \
  Fold.parentish_simp_1_1 > "$TMP/fold.generated"
printf '%s\t%s\t%s\n' Fold.parent propext '+2 simp auxiliaries' > "$TMP/fold.expected"
printf '%s\t%s\n' Fold.parent._simp_4_1 '' Fold.bare '' Fold.bare._simp_1_1 propext Fold.orphan._simp_1_1 propext \
  Fold.parentish_simp_1_1 '' >> "$TMP/fold.expected"
if fold_auxiliaries "$TMP/fold.tsv" "$TMP/fold.generated" | cmp -s - "$TMP/fold.expected"; then
  ok "control: the golden view folds only generated simp auxiliaries whose parent's axioms cover theirs"
else
  no "control: unexpected golden view of the fold control: $(fold_auxiliaries "$TMP/fold.tsv" "$TMP/fold.generated" | tr '\t\n' ' |')"
fi

# A range-less theorem with a written name is reported (declaration ranges did not load); a
# generated shape, a recursor equation included, is not, and `eq` alone is a written name.
printf '%s\n' Shape.parent._simp_1_2 Shape.f.eq_1 Shape.f.match_1.splitter Shape.T.brecOn.eq \
  Shape.T.mk.injEq Shape.written Shape.eq > "$TMP/shape.generated"
if [ "$(source_shaped "$TMP/shape.generated")" = "$(printf 'Shape.written\nShape.eq')" ]; then
  ok "control: a range-less theorem with a written name is refused, generated shapes are not"
else
  no "control: the generated-shape check reported: $(source_shaped "$TMP/shape.generated" | tr '\n' ' ')"
fi
finish
