#!/usr/bin/env bash
# TRUST BAN: no `sorry` and no `native_decide` anywhere in the specification or compiler (Q9.17), checked
# transitively in the kernel's terms and in the sources the environment does not keep.
#
#   I  every proof module, recursively enumerated, imports exactly the modules defining its
#      directly referenced constants (including anonymous examples); see scripts/proofs/IMPORTS.md.
#   E  no constant of ANY kind the three libraries declare (definitions, instances and
#      generated helpers included, not only theorems) depends transitively on sorryAx, on
#      Lean.ofReduceBool or Lean.ofReduceNat (what native_decide and `decide +native` reduce through),
#      on Lean.trustCompiler, or on a generated `._native.` axiom; nor does any constant of the
#      checks library (ConcreteChecks: controls and fixtures, imported module by module);
#   D  none of the libraries, ConcreteChecks included, declares an axiom of its own;
#   X  every `example`, which the kernel checks and Lean then discards (so E and D never see it),
#      ConcreteChecks' included, depends only on the standard axioms: in a copy of the libraries
#      each `example` becomes a named declaration (scripts/proofs/lean_lex.py), the copy is built,
#      and its axioms are collected as E collects a theorem's. A refusal control, an `example`
#      under a plain `#guard_msgs in` whose expected messages begin with an error, passes only if
#      Lean refuses it, and Lean keeps it with `sorryAx` in place of what it refused: it may depend
#      on sorryAx as well, and on no other axiom;
#   A  the code the compiler runs for a constant of the three libraries, or of ConcreteChecks, is its
#      kernel value: no `@[csimp]`, `@[implemented_by]` or `@[extern]` substitution outside a reviewed
#      list, read from the environment (the SSA metering audit reads kernel values; ConcreteChecks'
#      one reviewed row is the exempt `implemented_by` pair of U);
#   S  defence in depth, lexical: the library builds with warningAsError and nothing in lakefile.toml
#      can change that or point the build at other sources; the sources, comments stripped and
#      string literals kept, never spell sorry, sorryAx, admit, native_decide, +native, an
#      option on `decide` (the compiler may use a single `+kernel`), ofReduceBool, ofReduceNat,
#      trustCompiler or skipKernelTC, and define no
#      syntax extension, run no meta code, set no option and import nothing outside the library
#      (the lexer reads what Lean reads only for syntax it knows). Every source under ConcreteChecks/
#      (found on disk, not listed) obeys the compiler's word ban; that library runs meta code
#      (elaborators, evaluated checks) and sets options, so for it E and X are what hold. One
#      exemption, keyed to two exact lines of ConcreteChecks/Exhaustive/Harness.lean (the unsafe
#      `childPidUnsafe` and the `implemented_by` binding it to the opaque `childPid`; justified at
#      where CHECKS_EXEMPT_FILE is set), withholds those lines only, each reported exactly once;
#   U  for that exemption, in the examples workspace: `childPid` is implemented by `childPidUnsafe`,
#      no other constant that can mention either is implemented by either, and no theorem, `example`
#      or proposition-typed constant reaches either through the constants its type and value
#      mention (theorems.lean, PROOF_MODE=dependents).
#
# The front end's ban on `panic!`, `unreachable!` and default fallbacks (R-0760) reads compiled
# code, not kernel terms or sources: ConcreteChecks/FrontendFallback.lean walks the compiled closure
# of the loading, lexer, parser and surface decoder and runs in every default `lake build`, with its
# planted controls.
#
# IMPORT CONTROLS: unused and transitive-only imports, open namespaces, recursive/nonempty
# populations, and comment/EOL-preserving idempotent header rewrites are checked by imports.py.
#
# NEGATIVE CONTROLS: a theorem proved by sorry, a definition whose body is sorry (no theorem about
# it), a theorem proved by native_decide and a declared axiom each fail E or D naming the constant;
# a source with an `example` proved by native_decide or a sorry hidden in an interpolation fails S,
# the same words inside comments do not, and an unreadable or unlexable source fails S; examples
# proved by `decide +native` and by `stop` fail X, and one proved by rfl does not; a refusal
# control may depend on sorryAx but not on a native axiom, and an `example` under a #guard_msgs
# expecting a warning may not depend on sorryAx; an
# `example` proved by `decide +native` planted in a module under ConcreteChecks/Certificate/
# fails S and X through the same source inventory and rewrite as the libraries; an exempt line
# written into another module, or a second time into its own file, fails S; a theorem, a
# proposition-typed definition and an `example` reaching `childPid`, directly or through a
# definition, and a second `implemented_by childPidUnsafe` fail U, and clean ones do not; a
# `@[csimp]` theorem (by attribute or a later `attribute` command), an `@[implemented_by]` and an
# `@[extern]` declared in ConcreteSpec, Concrete or ConcreteChecks each fail A.
set -uo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/../checks/lib/gate_env.sh" || exit 2
ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
cd "$ROOT_DIR"
CHECK_NAME=PROOF-TRUST-BAN
source scripts/proofs/lib.sh

# Exact direct imports are part of this required Lean-enabled gate.
if python3 scripts/proofs/imports.py; then
  ok "direct proof imports and controls"
else
  no "direct proof imports or controls failed"
fi

# Identity and diagnostics are structural trust properties; the environment scan is load-bearing.
# Compiling negative controls cover spelling-carrier forms and the numeric/lookup invariants.
if python3 scripts/proofs/local_identity.py; then
  ok "numeric local identity, structural diagnostics separation and negative controls"
else
  no "local identity or a negative control failed"
fi

BANNED_AXIOM_RE='^(sorryAx|Lean[.]ofReduceBool|Lean[.]ofReduceNat|Lean[.]trustCompiler)$|[.]_native[.]'
TRUST_WORD_RE='\b(sorry|sorryAx|admit|native_decide|ofReduceBool|ofReduceNat|trustCompiler|skipKernelTC)\b|\+native\b|\bnative»?\s*:=|\bDecide[.]Config\b'
# Code-token trust bans enforced everywhere (including ConcreteSpec/Tactics/), matched on
# code tokens only so string literals and quoted identifiers like `«unsafe»` or `"extern"`
# in language/grammar definitions are not confused with Lean trust-bypassing declarations.
CODE_TRUST_WORD_RE='\b(axiom|implemented_by|extern|unsafe)\b'
BANNED_WORD_RE="$TRUST_WORD_RE"'|\bdecide\s*(?:\(\s*config\b|[+-])'
# A single +kernel moves closed reduction into Lean's kernel. Keep all other compiler
# configurations barred, including additional options on subsequent lines.
DECIDE_CONFIG_ITEM_RE='[+-]|\(\s*(?:«[^»]*»|[^\s():]+)\s*:='
COMPILER_WORD_RE="$TRUST_WORD_RE|\bdecide\s*(?:(?!\+kernel\b)(?:$DECIDE_CONFIG_ITEM_RE)|\+kernel\b\s*(?:$DECIDE_CONFIG_ITEM_RE))"
# The source scan is lexical, so it holds only for the syntax it lexes: Lean core's. Under the
# 2026-11-28 owner decision ("yes to tactics", R-0724 item 2), pure tactic-template commands
# (`syntax ... : tactic`, `macro ... : tactic => `(tactic| ...)`, and
# `macro_rules | `(tactic| ...) => `(tactic| ...)`) are permitted ONLY in `ConcreteSpec/Tactics/`
# under the strict structural whitelist enforced by `lean_lex.py scan-tactics`, and remain refused
# everywhere else (`ConcreteSpec/Spec/`, `ConcreteSpec/Proofs/`, `ConcreteSpecEvidence/`, `Concrete/`).
# `elab`/`elab_rules`, `do`, hand-built syntax/name constructors, non-`tactic` categories,
# non-sibling imports (`Lean.Elab`, `Lean.Meta`, etc.), and every other trust ban (`sorry`,
# `sorryAx`, `admit`, `native_decide`, `axiom`, `implemented_by`, `extern`, `unsafe`, meta
# execution, options, outside imports) are refused in `ConcreteSpec/Tactics/` as well (including
# inside quotations).
TACTIC_EXT_RE='\b(macro|macro_rules|syntax)\b'
META_EXT_RE='#eval\b|\b(elab|elab_rules|run_cmd|run_tac|run_elab|run_meta|set_option|notation|infix|infixl|infixr|prefix|postfix|declare_syntax_cat|initialize|builtin_initialize)\b'
TACTICS_META_RE='\b(do|mkIdent|mkAtom|mkNode|mkNullNode|mkIdentFrom|mkCIdent|mkNumLit|mkStrLit|dbg_trace|bv_decide|stop|sleep|eval_tactic|evalTactic)\b|\bSyntax\.(node|atom|ident|missing|mkNumLit|mkStrLit|mkCharLit|mkNameLit|mkApp)\b|\bName\.(mkStr|mkSimple|mkNum)\b|\bLean\.(Elab|Meta|Syntax|Name|Macro|MacroM|TSyntax|TSyntaxArray)\b'
EXTENSION_RE="$META_EXT_RE|$TACTIC_EXT_RE"
TACTICS_WORD_RE="$BANNED_WORD_RE|$META_EXT_RE|$TACTICS_META_RE"

# banned FILE → `<constant> (<axiom>)` for every constant of a PROOF_MODE=constants listing with a banned axiom
banned() {
  awk -F'\t' -v re="$BANNED_AXIOM_RE" '{ n = split($3, a, " ")
    for (i = 1; i <= n; i++) if (a[i] ~ re) { print $1 " (" a[i] ")"; break } }' "$1"
}
# declared FILE → the axioms a PROOF_MODE=constants listing declares
declared() { awk -F'\t' '$2 == "axiom" { print $1 }' "$1"; }
# scan FILE... → `file:line: text` for every banned word, syntax extension, option, meta command or
# outside import outside comments; exit 3 when a source cannot be lexed (lean_lex.py)
scan_evidence() { python3 "$PROOFS_DIR/lean_lex.py" scan-evidence --code-re "$CODE_TRUST_WORD_RE" "$BANNED_WORD_RE|$EXTENSION_RE" "$@"; }
scan() { python3 "$PROOFS_DIR/lean_lex.py" scan --code-re "$CODE_TRUST_WORD_RE" "$BANNED_WORD_RE|$EXTENSION_RE" "$@"; }
scan_tactics() { python3 "$PROOFS_DIR/lean_lex.py" scan-tactics --code-re "$CODE_TRUST_WORD_RE" "$TACTICS_WORD_RE" "$@"; }

echo "=== E/D: the environment ==="
for pkg in ConcreteSpec ConcreteSpecEvidence; do
  PROOF_PKG="$pkg" population imported > "$TMP/$pkg-imported.txt" \
    || { no "$pkg import enumeration failed"; finish; }
  GAP=$(closure_gap "$TMP/$pkg-imported.txt" "$pkg") \
    || { no "$pkg root module comparison failed"; finish; }
  [ -z "$GAP" ] && ok "all $pkg source modules are in the checked import closure" \
    || no "$pkg source modules outside the checked closure: $GAP"
  PROOF_PKG="$pkg" population environment > "$TMP/$pkg-environment.txt" \
    || { no "$pkg environment module enumeration failed"; finish; }
  GAP=$(closure_gap "$TMP/$pkg-environment.txt" "$pkg") \
    || { no "$pkg environment module comparison failed"; finish; }
  [ -z "$GAP" ] || { no "$pkg source modules outside the constant environment: $GAP"; finish; }
  PROOF_PKG="$pkg" population constants > "$TMP/consts.tsv" \
    || { no "$pkg constant enumeration failed"; finish; }
  NC=$(grep -c . "$TMP/consts.tsv")
  minimum=1
  [ "$pkg" != ConcreteSpec ] || minimum=1000
  B=$(banned "$TMP/consts.tsv")
  A=$(declared "$TMP/consts.tsv")
  [ "$NC" -ge "$minimum" ] && [ -z "$B$A" ] \
    && ok "all $NC $pkg constants obey the axiom ban" \
    || no "$pkg: $NC constants; banned dependencies: $B; declared axioms: $A"
done

echo "=== S: the sources ==="
mapfile -t SRC < <({ echo ConcreteSpec.lean; find ConcreteSpec -name '*.lean'; } | sort)
NON_TACTICS_SRC=()
TACTICS_SRC=()
for src_file in "${SRC[@]}"; do
  case "$src_file" in
    ConcreteSpec/Tactics/*) TACTICS_SRC+=("$src_file") ;;
    *) NON_TACTICS_SRC+=("$src_file") ;;
  esac
done
W=$(scan "${NON_TACTICS_SRC[@]}"); RC=$?
[ "$RC" = 0 ] && [ "${#NON_TACTICS_SRC[@]}" -ge 10 ] && [ -z "$W" ] \
  && ok "none of the ${#NON_TACTICS_SRC[@]} non-tactic ConcreteSpec source files spells a banned word or extension outside comments" \
  || no "the non-tactic source scan (rc=$RC) of ${#NON_TACTICS_SRC[@]} files: $(printf '%s\n' "$W" | head -5 | tr '\n' '|')"
W=$(scan_tactics "${TACTICS_SRC[@]}"); RC=$?
[ "$RC" = 0 ] && [ "${#TACTICS_SRC[@]}" -ge 1 ] && [ -z "$W" ] \
  && ok "all ${#TACTICS_SRC[@]} ConcreteSpec/Tactics source files obey the narrowed trust ban" \
  || no "the tactics source scan (rc=$RC) of ${#TACTICS_SRC[@]} files: $(printf '%s\n' "$W" | head -5 | tr '\n' '|')"

{ echo ConcreteSpecEvidence.lean && find ConcreteSpecEvidence -name '*.lean'; } > "$TMP/evidence-sources.txt" \
  || { no "evidence source inventory failed"; finish; }
mapfile -t EVIDENCE_SRC < "$TMP/evidence-sources.txt"
[ "${#EVIDENCE_SRC[@]}" -gt 1 ] || { no "evidence source inventory contains only the root"; finish; }
W=$(scan_evidence "${EVIDENCE_SRC[@]}"); RC=$?
[ "$RC" = 0 ] && [ -z "$W" ] && ok "all evidence sources obey the trust ban" \
  || no "evidence source scan (rc=$RC): $(printf '%s\n' "$W" | head -5 | tr '\n' '|')"
printf '%s\n' 'import ConcreteSpecEvidence' 'def probe : Nat := 0' > "$TMP/reverse-import.lean"
W=$(scan "$TMP/reverse-import.lean"); RC=$?
[ "$RC" = 0 ] && [[ "$W" == *'import ConcreteSpecEvidence'* ]] \
  && ok "control: a specification import of evidence is refused" \
  || no "the source scan allowed a specification import of evidence"

# Each fixture is scanned through the production evidence entry point.
for command in 'import Lean' 'import Std' 'import Concrete' 'def bad := sorry' 'set_option maxRecDepth 100000'; do
  printf '%s\n' 'import ConcreteSpec.Spec.Basics' "$command" > "$TMP/evidence-control.lean"
  if W=$(scan_evidence "$TMP/evidence-control.lean") && grep -qxF "$TMP/evidence-control.lean:2: $command" <<<"$W"; then
    ok "control: evidence scan rejects $command"
  else
    no "control: evidence scan did not reject $command ($W)"
  fi
done

# Compiler sources obey the trust-word, configuration and extension ban. Compiler imports
# include Lean's premise-reporting API and the pinned backend, so scan their header
# grammar separately. Include the installed CLI and its package policy loader here.
# The compiler lexer also rejects initialization attributes in either attribute form.
# Nix build-time generators and qualification tools are outside the compiler source scan.
mapfile -t COMPILER_SRC < <({ printf "%s\n" Concrete.lean Main.lean nix/PackageMain.lean nix/PackageCli.lean nix/NativePolicy.lean; find Concrete -name '*.lean'; } | sort)
scan_compiler() { python3 "$PROOFS_DIR/lean_lex.py" scan-compiler --code-re "$CODE_TRUST_WORD_RE" "$COMPILER_WORD_RE|$EXTENSION_RE" "$@"; }
W=$(scan_compiler "${COMPILER_SRC[@]}"); RC=$?
[ "$RC" = 0 ] && [ -z "$W" ] && ok "all compiler sources obey the trust ban" \
  || no "compiler source scan (rc=$RC): $(printf '%s\n' "$W" | head -5 | tr '\n' '|')"
# The controls and fixtures library: every source under ConcreteChecks/ (DIR's, found on disk, so a
# module moved there stays covered), scanned for the compiler's trust words.
checks_sources() { (cd "$1" && find ConcreteChecks -name '*.lean' | LC_ALL=C sort); }
scan_checks() { python3 "$PROOFS_DIR/lean_lex.py" scan-checks --code-re "$CODE_TRUST_WORD_RE" "$COMPILER_WORD_RE" "$@"; }
# THE ONE EXEMPTION (coordinator ruling, 2026-12-11: an executable-only test harness may use
# unsafe/implemented_by, provided no proof can depend on it). The exhaustive harness reads a child's
# process id through `Exhaustive.Harness.childPid`, an opaque implemented by the unsafe
# `childPidUnsafe`, because Lean 4.35's `IO.Process.Child.pid` leaks the child and its pipes on every
# call (docs/project/upstream/lean-process-pid-leak.md; both go when the toolchain has the upstream
# fix). The kernel sees `childPid` as an opaque constant with no definition to unfold, so nothing
# can be proved about the value it returns, and no safe declaration can mention `childPidUnsafe`. What is exempt is
# exactly these two source lines of that file, compared after the scan's whitespace trim: each must
# be reported exactly once there, so a stale, moved or duplicated line fails the scan. The same
# words anywhere else, in that file included, are still reported. The environment half of the
# ruling is checked below (dependents): `childPid` is implemented by `childPidUnsafe` and by
# nothing else, no other candidate is implemented by either, and no theorem, `example` or
# proposition-typed constant of the workspace reaches either of them.
CHECKS_EXEMPT_FILE=ConcreteChecks/Exhaustive/Harness.lean
CHECKS_EXEMPT_LINES='unsafe def childPidUnsafe {cfg : IO.Process.StdioConfig} (child : @& IO.Process.Child cfg) : UInt32 :=
@[implemented_by childPidUnsafe]'
CHECKS_EXEMPT_DECLS='Exhaustive.Harness.childPid Exhaustive.Harness.childPidUnsafe'
CHECKS_EXEMPT_IMPL=$'impl\tExhaustive.Harness.childPid\tExhaustive.Harness.childPidUnsafe'
# unexempted PREFIX → the scan_checks report on stdin (sources named PREFIX + ConcreteChecks/…)
# without the exempt lines of CHECKS_EXEMPT_FILE; an exempt line reported there other than exactly
# once is reported, with every occurrence of it
unexempted() {
  EXEMPT="$CHECKS_EXEMPT_LINES" awk -v f="$1$CHECKS_EXEMPT_FILE" '
    BEGIN { n = split(ENVIRON["EXEMPT"], ex, "\n"); for (i = 1; i <= n; i++) { want[ex[i]] = 1; seen[ex[i]] = 0 } }
    { if (index($0, f ":") == 1) {
        rest = substr($0, length(f) + 2)
        if (match(rest, /^[0-9]+: /)) {
          t = substr(rest, RLENGTH + 1)
          if (t in want) { seen[t]++; held[t] = held[t] $0 "\n"; next } } }
      print }
    END { for (t in want) if (seen[t] != 1) printf "%s%s: the exempt line is reported %d times, not once: %s\n", held[t], f, seen[t], t }'
}
mapfile -t CHECKS_SRC < <(checks_sources .)
W=$(scan_checks "${CHECKS_SRC[@]}" | unexempted ""); RC=$?
[ "$RC" = 0 ] && [ "${#CHECKS_SRC[@]}" -ge 100 ] && [ -z "$W" ] \
  && ok "none of the ${#CHECKS_SRC[@]} ConcreteChecks sources spells a banned word, but for the exempt lines of $CHECKS_EXEMPT_FILE" \
  || no "ConcreteChecks source scan (rc=$RC) of ${#CHECKS_SRC[@]} files: $(printf '%s\n' "$W" | head -5 | tr '\n' '|')"

cat > "$TMP/kernel-decide.lean" <<'EOF'
namespace KernelDecideControl
example : 2 + 2 = 4 := by decide +kernel
example : 2 + 2 = 4 := by decide +native
example : 2 + 2 = 4 := by decide +kernel +native
example : 2 + 2 = 4 := by decide +kernel -kernel
example : 2 + 2 = 4 := by
  decide +kernel
    («config» := ⟨false, true, true, false⟩)
example : 2 + 2 = 4 := by decide (config := ⟨false, true, true, false⟩)
end KernelDecideControl
EOF
W=$(scan_compiler "$TMP/kernel-decide.lean"); RC=$?
B="$TMP/kernel-decide.lean"
EXPECT="$B:3: example : 2 + 2 = 4 := by decide +native
$B:4: example : 2 + 2 = 4 := by decide +kernel +native
$B:5: example : 2 + 2 = 4 := by decide +kernel -kernel
$B:7: decide +kernel
$B:9: example : 2 + 2 = 4 := by decide (config := ⟨false, true, true, false⟩)"
[ "$RC" = 0 ] && [ "$W" = "$EXPECT" ] \
  && ok "control: the compiler scan permits a single +kernel and rejects native and other configurations" \
  || no "control: compiler decide scan (rc=$RC) reported '$W'"

# The independent slice-0 semantics (ConcreteChecks/IndependentSpec, outside the three libraries).
# Its sources obey the compiler scan's trust-word, code-word and decide-configuration ban (a
# single +kernel allowed); they run #guard, set options and (Audit.lean) meta code, so the
# extension, option and import clauses do not apply. The scan reads a copy whose leading import
# lines are blank (line numbers kept): its header grammar names the specification's roots only.
# Every constant's axioms are checked in Lean by ConcreteChecks/IndependentSpec/Audit.lean, which
# is built here; scripts/proofs/indep_population.lean then checks, on the files present, that
# every module of the directory at any depth is in the audit's import closure.
INDEP_DIR=ConcreteChecks/IndependentSpec
scan_independent() {
  local f rc=0
  rm -rf "$TMP/indep-scan" && mkdir -p "$TMP/indep-scan" || return 3
  for f in "$@"; do
    mkdir -p "$TMP/indep-scan/$(dirname "$f")" || return 3
    awk 'h && /^(import [A-Za-z0-9_.]+)?[[:space:]]*$/ { print ""; next } { h = 0; print }' h=1 \
      "$f" > "$TMP/indep-scan/$f" || return 3
  done
  (cd "$TMP/indep-scan" && python3 "$PROOFS_DIR/lean_lex.py" scan --code-re "$CODE_TRUST_WORD_RE" \
    "$COMPILER_WORD_RE" "$@") || rc=$?
  return $rc
}
# indep_unimported ROOT → every module of ROOT/$INDEP_DIR outside the audit's import closure
indep_unimported() { "$LAKE" env "$PROOF_LEAN" --run "$PROOFS_DIR/indep_population.lean" "$1"; }
mapfile -t INDEP_SRC < <(find "$INDEP_DIR" -name '*.lean' | sort)
W=$(scan_independent "${INDEP_SRC[@]}"); RC=$?
[ "$RC" = 0 ] && [ -z "$W" ] \
  && ok "all ${#INDEP_SRC[@]} $INDEP_DIR sources obey the trust-word and decide-configuration ban" \
  || no "$INDEP_DIR source scan (rc=$RC): $(printf '%s\n' "$W" | head -5 | tr '\n' '|')"
"$LAKE" build ConcreteChecks.IndependentSpec.Audit > "$TMP/indep-build.log" 2>&1 \
  && ok "$INDEP_DIR/Audit.lean builds: no audited constant declares or depends on a non-standard axiom, or is @[extern] or @[implemented_by]" \
  || { tail -20 "$TMP/indep-build.log" >&2; no "$INDEP_DIR trust audit failed"; }
U=$(indep_unimported .); RC=$?
[ "$RC" = 0 ] && [ -z "$U" ] && ok "every module of $INDEP_DIR, at any depth, is in the trust audit's import closure" \
  || no "$INDEP_DIR modules outside the trust audit's import closure (rc=$RC): $(echo $U)"
# Controls: an anonymous example proved by a native decide configuration, or by +native, fails
# the scan; the same file with a single +kernel passes; an unimported module, at the top of the
# directory or nested below it, fails the population.
mkdir -p "$TMP/indep-ctl/$INDEP_DIR/Nested" || { no "could not create the independent-spec controls"; finish; }
printf '%s\n' 'import ConcreteChecks.IndependentSpec.Slice0' '' 'namespace Ctl' \
  'example : 2 + 2 = 4 := by decide (config := { native := true })' \
  'example : 2 + 2 = 4 := by decide +native' 'example : 2 + 2 = 4 := by decide +kernel' 'end Ctl' \
  > "$TMP/indep-ctl/Native.lean"
W=$(cd "$TMP/indep-ctl" && scan_independent Native.lean); RC=$?
EXPECT="Native.lean:4: example : 2 + 2 = 4 := by decide (config := { native := true })
Native.lean:5: example : 2 + 2 = 4 := by decide +native"
[ "$RC" = 0 ] && [ "$W" = "$EXPECT" ] \
  && ok "control: the $INDEP_DIR scan rejects a native decide configuration and +native in anonymous examples and permits +kernel" \
  || no "control: $INDEP_DIR scan (rc=$RC) reported '$W'"
cp -R "$INDEP_DIR/." "$TMP/indep-ctl/$INDEP_DIR/" && : > "$TMP/indep-ctl/$INDEP_DIR/Extra.lean" \
  && : > "$TMP/indep-ctl/$INDEP_DIR/Nested/Extra.lean" \
  || { no "could not copy the independent-spec sources"; finish; }
U=$(indep_unimported "$TMP/indep-ctl" 2>/dev/null); RC=$?
EXPECT="ConcreteChecks.IndependentSpec.Extra
ConcreteChecks.IndependentSpec.Nested.Extra"
[ "$RC" = 1 ] && [ "$U" = "$EXPECT" ] \
  && ok "control: an unimported module, at the top of the directory or nested, fails the population check" \
  || no "control: the population check (rc=$RC) reported '$U' for unimported modules"

# Read every compiler constant as well, including declarations not reachable from
# the headline theorem registry. The compiler root must import every source module.
"$LAKE" build Concrete > "$TMP/compiler-build.log" 2>&1 \
  || { cat "$TMP/compiler-build.log" >&2; no "compiler build failed"; finish; }
PROOF_PKG=Concrete population constants > "$TMP/compiler-consts.tsv" \
  || { no "compiler constant enumeration failed"; finish; }
B=$(banned "$TMP/compiler-consts.tsv"); A=$(declared "$TMP/compiler-consts.tsv")
[ -s "$TMP/compiler-consts.tsv" ] && [ -z "$B$A" ] \
  && ok "all compiler constants obey the axiom ban" \
  || no "compiler banned dependencies: $B; declared axioms: $A"
# The checks library (controls and fixtures) is imported module by module (it has no root).
PROOF_PKG=ConcreteChecks population constants > "$TMP/checks-consts.tsv" \
  || { no "ConcreteChecks constant enumeration failed"; finish; }
B=$(banned "$TMP/checks-consts.tsv"); A=$(declared "$TMP/checks-consts.tsv")
[ -s "$TMP/checks-consts.tsv" ] && [ -z "$B$A" ] \
  && ok "all $(grep -c . "$TMP/checks-consts.tsv") ConcreteChecks constants obey the axiom ban" \
  || no "ConcreteChecks banned dependencies: $B; declared axioms: $A"
PROOF_PKG=Concrete population imported > "$TMP/compiler-imported.txt" \
  || { no "compiler import enumeration failed"; finish; }
{ echo Concrete.lean; find Concrete -name '*.lean'; } | sed -E 's#\.lean$##; s#/#.#g' | sort -u > "$TMP/compiler-modules.txt"
GAP=$(comm -23 "$TMP/compiler-modules.txt" <(sort -u "$TMP/compiler-imported.txt"))
[ -z "$GAP" ] && ok "all compiler modules are in the checked import closure" \
  || no "compiler modules outside checked closure: $GAP"

# The vendored DeepMind AArch64 model (R-0754): exactly the six files PROVENANCE records, byte for
# byte (scripts/proofs/vendor_bytes.lean, Concrete's SHA-256), and the git blobs the upstream commit
# that docs/decisions.md's owner decision pins records for them (the same program, through the git
# objects in UPSTREAM); their sources obey the compiler's ban under the one header shape they keep
# (lean_lex.py scan-vendored); every constant they declare obeys the axiom ban, and all six are in
# the compiler's import closure.
VENDOR=vendor/deepmind-arm64
DECISIONS=docs/decisions.md
vendor_bytes() { "$LAKE" env lean --run "$PROOFS_DIR/vendor_bytes.lean" "$@"; }
scan_vendored() { python3 "$PROOFS_DIR/lean_lex.py" scan-vendored --code-re "$CODE_TRUST_WORD_RE" "$COMPILER_WORD_RE|$EXTENSION_RE" "$@"; }
V=$(vendor_bytes "$VENDOR" "$DECISIONS" 2>&1); RC=$?
[ "$RC" = 0 ] && ok "vendored files: $V" || no "vendored bytes (rc=$RC): $(printf '%s\n' "$V" | head -5 | tr '\n' '|')"
mapfile -t VENDOR_SRC < <(find "$VENDOR" -name '*.lean' | sort)
W=$(scan_vendored "${VENDOR_SRC[@]}"); RC=$?
[ "$RC" = 0 ] && [ -z "$W" ] && [ "${#VENDOR_SRC[@]}" = 6 ] && ok "all ${#VENDOR_SRC[@]} vendored sources obey the trust ban under their module header" \
  || no "vendored source scan (rc=$RC, ${#VENDOR_SRC[@]} files): $(printf '%s\n' "$W" | head -5 | tr '\n' '|')"
PROOF_PKG=Arm64 population constants > "$TMP/vendor-consts.tsv" \
  || { no "vendored constant enumeration failed"; finish; }
B=$(banned "$TMP/vendor-consts.tsv"); A=$(declared "$TMP/vendor-consts.tsv")
[ -s "$TMP/vendor-consts.tsv" ] && [ -z "$B$A" ] \
  && ok "all $(wc -l < "$TMP/vendor-consts.tsv") vendored constants obey the axiom ban" \
  || no "vendored banned dependencies: $B; declared axioms: $A"
PROOF_PKG=Concrete PROOF_LIST_ROOT=Arm64 population imported > "$TMP/vendor-imported.txt" \
  || { no "vendored import enumeration failed"; finish; }
GAP=$(printf 'Arm64.Trusted.ISA.%s\n' Syntax Decode Memory State Float Eval | sort | comm -23 - <(sort -u "$TMP/vendor-imported.txt"))
[ -z "$GAP" ] && ok "all six vendored modules are in the compiler's import closure" \
  || no "vendored modules outside the compiler's closure: $GAP"
# Controls on copies: each changes one thing, and the byte check (exit 1) or the scan (exit 0, one
# report) reports exactly it.
vendor_copy() { rm -rf "$TMP/vc"; cp -R "$VENDOR" "$TMP/vc"; cp "$DECISIONS" "$TMP/vc-decisions.md"; }
VE="$TMP/vc/Arm64/Trusted/ISA"
# vendor_control LABEL EXPECTED: run the byte check on the copy; pass when it exits 1 and its output
# is exactly EXPECTED (a glob).
vendor_control() {
  local V RC
  V=$(vendor_bytes "$TMP/vc" "$TMP/vc-decisions.md" 2>&1); RC=$?
  # shellcheck disable=SC2053
  [ "$RC" = 1 ] && [[ "$V" == $2 ]] && ok "control: $1 is reported" || no "control: $1 gave rc=$RC '$V'"
}
# SHA-1 of the FIPS 180 test vectors (empty, "abc", the 56-byte two-block message): TEXT:DIGEST.
for v in ':da39a3ee5e6b4b0d3255bfef95601890afd80709' 'abc:a9993e364706816aba3e25717850c26c9cd0d89d' \
    'abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq:84983e441c3bd26ebaae4aa1f95129e5e54670f1'; do
  t=${v%%:*}; d=${v#*:}
  V=$(vendor_bytes --sha1 "$t" 2>&1); RC=$?
  [ "$RC" = 0 ] && [ "$V" = "$d" ] && ok "control: SHA-1 of the ${#t}-byte FIPS 180 vector" || no "control: SHA-1 of '$t' gave rc=$RC '$V'"
done
vendor_copy; printf ' ' >> "$VE/Eval.lean"
vendor_control "one byte appended to a vendored file" "bytes differ: Arm64/Trusted/ISA/Eval.lean *"
vendor_copy; printf 'x\n' > "$VE/Semantics.lean"
vendor_control "an unlisted file beside the vendored files" "not listed: Arm64/Trusted/ISA/Semantics.lean"
vendor_copy; rm "$VE/Float.lean"
vendor_control "a missing vendored file" "missing: Arm64/Trusted/ISA/Float.lean"
vendor_copy; rm "$TMP/vc/LICENSE"; grep -v '  LICENSE$' "$VENDOR/PROVENANCE" > "$TMP/vc/PROVENANCE"
vendor_control "the licence text removed with its row" "LICENSE is not listed: *"
vendor_copy; ln -s Eval.lean "$VE/Link.lean"
vendor_control "a symbolic link among the vendored files" "not a regular file or directory: Arm64/Trusted/ISA/Link.lean"
vendor_copy; grep -m1 'Syntax.lean$' "$VENDOR/PROVENANCE" >> "$TMP/vc/PROVENANCE"
vendor_control "a path listed twice in PROVENANCE" "listed twice: Arm64/Trusted/ISA/Syntax.lean"
vendor_copy; printf 'deadbeef  ../escape\n' >> "$TMP/vc/PROVENANCE"
vendor_control "a malformed PROVENANCE row" "malformed row: deadbeef  ../escape"
vendor_copy; printf '%064d  ../escape\n' 0 >> "$TMP/vc/PROVENANCE"
vendor_control "a PROVENANCE path leaving the directory" "invalid path in row: $(printf '%064d' 0)  ../escape"
# Changed semantics with PROVENANCE refreshed to match: breakpoint #1 exits 134 instead of 101.
vendor_copy; sed -i 's/s.setStatus (.Exited 101#64)/s.setStatus (.Exited 134#64)/' "$VE/Eval.lean"
D=$(sha256sum "$VE/Eval.lean" | cut -d' ' -f1)
sed -i "s#^[0-9a-f]\{64\}  Arm64/Trusted/ISA/Eval.lean\$#$D  Arm64/Trusted/ISA/Eval.lean#" "$TMP/vc/PROVENANCE"
if cmp -s "$VENDOR/Arm64/Trusted/ISA/Eval.lean" "$VE/Eval.lean" || cmp -s "$VENDOR/PROVENANCE" "$TMP/vc/PROVENANCE"; then
  no "control: the changed-semantics copy did not change Eval.lean and its PROVENANCE row"
else
  vendor_control "changed vendored semantics with a refreshed PROVENANCE" \
    "differs from upstream: Arm64/Trusted/ISA/Eval.lean has git blob * the pinned commit d1d52e17b00606ee4a3a73855b410b23187b8914"
fi
# The decisions record pinning another commit (one digit changed): the objects do not contain it.
vendor_copy; sed -i 's/google-deepmind\/code-verification at `8c8d371f/google-deepmind\/code-verification at `9c8d371f/' "$TMP/vc-decisions.md"
vendor_control "a decisions record pinning another upstream commit" \
  "UPSTREAM: the pinned commit 9c8d371f1962ac73435c8eb148678991f5c3470d is not among the objects"
# One hex digit of the ISA tree object changed (the last row): its id changes, so the walk from the
# commit no longer finds it, and the altered object is on no path.
vendor_copy; L=$(grep -c . "$TMP/vc/UPSTREAM"); sed -i "${L}s/0$/1/; t; ${L}s/.$/0/" "$TMP/vc/UPSTREAM"
vendor_control "an altered upstream tree object" "*upstream tree ae51dcbc296f401786e467a39256d8439c3446d7 is not among the objects*UPSTREAM: object * is not on any vendored path"
# Scan controls: the real header passes (above); each of these changes one line of a copy.
vendor_copy
sed 's/^public import Arm64.Trusted.ISA.Syntax$/public import Arm64.Trusted.ISA.Syntax\npublic import Lean/' "$VENDOR/Arm64/Trusted/ISA/Memory.lean" > "$VE/Memory.lean"
sed '0,/^module$/{/^module$/d}' "$VENDOR/Arm64/Trusted/ISA/Decode.lean" > "$VE/Decode.lean"
sed 's/^public import Arm64.Trusted.ISA.Syntax$/import Arm64.Trusted.ISA.Syntax/' "$VENDOR/Arm64/Trusted/ISA/State.lean" > "$VE/State.lean"
sed 's/^namespace Arm64$/set_option maxHeartbeats 0\nnamespace Arm64/' "$VENDOR/Arm64/Trusted/ISA/Syntax.lean" > "$VE/Syntax.lean"
sed 's/^namespace Arm64$/@[init] def initControl : IO Unit := pure ()\nnamespace Arm64/' "$VENDOR/Arm64/Trusted/ISA/Float.lean" > "$VE/Float.lean"
cp "$VENDOR/Arm64/Trusted/ISA/Eval.lean" "$TMP/vc/Eval.lean"
for c in Arm64/Trusted/ISA/Memory:"public import Lean" Arm64/Trusted/ISA/Decode:"a vendored source must start with the line" \
    Arm64/Trusted/ISA/State:"import Arm64.Trusted.ISA.Syntax" Arm64/Trusted/ISA/Syntax:"set_option maxHeartbeats 0" \
    Arm64/Trusted/ISA/Float:"@[init] def initControl" Eval:"not a vendored module path"; do
  W=$(scan_vendored "$TMP/vc/${c%%:*}.lean"); RC=$?
  [ "$RC" = 0 ] && has_match -F "${c#*:}" <<<"$W" && ok "control: the vendored scan reports ${c#*:} in ${c%%:*}.lean" \
    || no "control: the vendored scan missed '${c#*:}' in ${c%%:*}.lean (rc=$RC): '$W'"
done
W=$(scan_vendored "$VENDOR/Arm64/Trusted/ISA/Eval.lean" "$VE/Eval.lean"); RC=$?
[ "$RC" = 0 ] && [ -z "$W" ] && ok "control: an unchanged vendored copy passes the scan" || no "control: an unchanged vendored copy was reported (rc=$RC): $W"
printf 'module\n\npublic import Concrete\n\n@[expose] public section\n' > "$TMP/module-compiler.lean"
W=$(scan_compiler "$TMP/module-compiler.lean"); RC=$?
[ "$RC" = 0 ] && [ -n "$W" ] && ok "control: the module-system header stays refused in compiler sources" \
  || no "control: a compiler source with a module header passed the compiler scan (rc=$RC): '$W'"
echo "=== A: compiler substitutions ==="
# The code the compiler runs for a constant is its kernel value, except for the reviewed
# substitutions below: the SSA metering audit (scripts/checks/compiler/ssa_metering.lean) reads
# kernel values, so an unreviewed `@[csimp]`, `@[implemented_by]` or `@[extern]` would make it
# audit code that does not run. The environment is read, not the spelling, so `attribute [csimp]`
# and every other way of adding one is covered (S also refuses spelling implemented_by and extern).
#   csimp  mapSiblingKeys → mapSiblingKeysImpl: the implementation is proved equal
#          (ConcreteSpec/Spec/Ident.lean, KeyConstruct.mapSiblingKeys_eq), and the metering audit
#          scans the replacement wherever a root reaches the definition (`dependencies`).
#   csimp  checkIncoming → checkIncomingFast: proved equal, same analysis, units and failures
#          (Concrete/Memory/SSARenamingCheck/Incoming.lean, checkIncoming_eq_checkIncomingFast);
#          the metering audit scans the replacement where a root reaches `checkIncoming`.
#   csimp  Validation.Checker.tick → tickCounter: proved equal (Concrete/Validation/Checker.lean,
#          tick_eq_tickCounter); the replacement is one constant-time step on the counter.
#   csimp  prepareGraph → prepareGraphFast: proved equal (Concrete/Memory/Lowering.lean,
#          prepareGraph_eq_prepareGraphFast).
#   csimp  EmitLCB.adaptGraph → adaptGraphFast: proved equal (Concrete/Backend/EmitLCB.lean,
#          adaptGraph_eq_adaptGraphFast).
#   csimp  Lex.lexStream → lexStreamRun, Lex.lexLossless → lexLosslessRun, Lex.lex → lexRun,
#          ParserWork.parse → parseRun, ElaborationWork.elaborate → elaborateRun: each replacement is
#          the result of a BoundedWork that holds the metered function the refusal work theorem bounds and
#          its bound, proved equal (Concrete/{LexWorkBound,ParserWork,ElaborationWork}.lean, `*_eq_run`);
#          the front end's part of the metering audit checks that the driver's compiled code runs them.
#   csimp  SourcePath.scan → scanTR: an accumulator loop proved equal
#          (ConcreteSpec/Spec/Ident.lean, `scan_eq_tr`), unmetered and not reached from a metering root.
#   csimp  NameTrie.lookupWithWork → lookupWithWorkTR, NameTrie.insertWithWork → insertWithWorkTR:
#          proved equal with their cost (ConcreteSpec/Spec/NameTrie.lean, `*_eq_tr`). Admission's
#          metering roots reach them, so they charge per step through the reviewed traversal
#          WorkM.loop, and the SSA metering audit scans them (scripts/checks/compiler/ssa_metering.lean).
#          These three run in constant native stack (audit 2026-12-11 B6, round 3).
#   implemented_by  Exhaustive.Harness.childPid → childPidUnsafe (ConcreteChecks): the one exemption
#          (CHECKS_EXEMPT_FILE above), executable-only; U checks that no proof reaches either.
REVIEWED_SUBSTITUTIONS=$'csimp\tConcreteSpec.Core.KeyConstruct.mapSiblingKeys\tConcreteSpec.Core.KeyConstruct.mapSiblingKeysImpl\ncsimp\tConcrete.Memory.SSARenamingCheck.checkIncoming\tConcrete.Memory.SSARenamingCheck.checkIncomingFast\ncsimp\tConcrete.Validation.Checker.tick\tConcrete.Validation.Checker.tickCounter\ncsimp\tConcrete.Memory.prepareGraph\tConcrete.Memory.prepareGraphFast\ncsimp\tConcrete.Backend.EmitLCB.adaptGraph\tConcrete.Backend.EmitLCB.adaptGraphFast\ncsimp\tConcrete.Lex.lexStream\tConcrete.Lex.lexStreamRun\ncsimp\tConcrete.Lex.lexLossless\tConcrete.Lex.lexLosslessRun\ncsimp\tConcrete.Lex.lex\tConcrete.Lex.lexRun\ncsimp\tConcrete.ParserWork.parse\tConcrete.ParserWork.parseRun\ncsimp\tConcrete.ElaborationWork.elaborate\tConcrete.ElaborationWork.elaborateRun\ncsimp\tConcreteSpec.NameTrie.lookupWithWork\tConcreteSpec.NameTrie.lookupWithWorkTR\ncsimp\tConcreteSpec.NameTrie.insertWithWork\tConcreteSpec.NameTrie.insertWithWorkTR\ncsimp\tConcreteSpec.Core.SourcePath.scan\tConcreteSpec.Core.SourcePath.scanTR\nimplemented_by\tExhaustive.Harness.childPid\tExhaustive.Harness.childPidUnsafe'
# substitutions PACKAGE [CONTROL-FILE] → the package's compiler substitution rows
substitutions() { PROOF_PKG=$1 population attributes ${2:+"$2"}; }
# unreviewed FILE → the substitution rows of FILE that are not on the reviewed list
unreviewed() { grep -vxF -f <(printf '%s\n' "$REVIEWED_SUBSTITUTIONS") "$1"; }
: > "$TMP/substitutions.tsv"
for pkg in ConcreteSpec ConcreteSpecEvidence Concrete ConcreteChecks; do
  substitutions "$pkg" >> "$TMP/substitutions.tsv" \
    || { no "$pkg compiler substitution enumeration failed"; finish; }
done
W=$(unreviewed "$TMP/substitutions.tsv")
MISSING=$(grep -vxF -f "$TMP/substitutions.tsv" <<<"$REVIEWED_SUBSTITUTIONS")
[ -z "$W" ] && [ -z "$MISSING" ] \
  && ok "the compiler substitutions of the three libraries and ConcreteChecks are exactly the reviewed ones" \
  || no "unreviewed compiler substitutions: $(tr '\t\n' ' |' <<<"$W"); reviewed but absent: $(tr '\t\n' ' |' <<<"$MISSING")"
# Controls: a substitution declared in a library, by attribute or by a later `attribute`
# command, is refused by the same comparison. ConcreteSpecControl, ConcreteControl and
# ConcreteChecksControl declarations belong to the corresponding package (scripts/proofs/theorems.lean).
for pkg in ConcreteSpec Concrete ConcreteChecks; do
  printf '%s\n' "def ${pkg}Control.slow (n : Nat) : Nat := n" \
    "def ${pkg}Control.fast (n : Nat) : Nat := n" \
    "@[csimp] theorem ${pkg}Control.slow_eq : @${pkg}Control.slow = @${pkg}Control.fast := rfl" \
    "def ${pkg}Control.later (n : Nat) : Nat := n" \
    "theorem ${pkg}Control.later_eq : @${pkg}Control.later = @${pkg}Control.fast := rfl" \
    "attribute [csimp] ${pkg}Control.later_eq" \
    "@[implemented_by ${pkg}Control.fast] def ${pkg}Control.replaced (n : Nat) : Nat := n" \
    "@[extern \"c_control\"] opaque ${pkg}Control.native : Nat → Nat" > "$TMP/substitution-control.lean"
  if substitutions "$pkg" "$TMP/substitution-control.lean" > "$TMP/substitution-control.tsv" 2> "$TMP/substitution-control.err"; then
    W=$(unreviewed "$TMP/substitution-control.tsv")
    for row in "csimp	${pkg}Control.slow	${pkg}Control.fast" "csimp	${pkg}Control.later	${pkg}Control.fast" \
        "implemented_by	${pkg}Control.replaced	${pkg}Control.fast" "extern	${pkg}Control.native"; do
      grep -qxF "$row" <<<"$W" \
        && ok "control: a $pkg substitution is refused ($(tr '\t' ' ' <<<"$row"))" \
        || no "control: $pkg substitution '$(tr '\t' ' ' <<<"$row")' was not refused: $(tr '\t\n' ' |' <<<"$W")"
    done
  else
    no "control: $pkg substitution enumeration failed: $(head -3 "$TMP/substitution-control.err" | tr '\n' ' ')"
  fi
done

# lake_options LAKEFILE → empty when the specification library builds from ConcreteSpec.lean and
# ConcreteSpec/ (Lake's defaults: no srcDir, roots or globs) with warningAsError, and nothing can turn
# it off. The stage-control library builds every module under its fixed glob. The compiler
# executable is checked separately. Its backend dependency must be a git URL pinned to a full commit and
# recorded with the same URL and commit in lake-manifest.json. The specification and evidence
# import directions are checked in the source scan.
lake_options() {
  python3 - "$1" <<'EOF'
import sys, tomllib
try:
    cfg = tomllib.load(open(sys.argv[1], "rb"))
except Exception as e:
    print(f"unreadable: {e}"); sys.exit(0)
bad = []
import os
if os.path.exists(os.path.join(os.path.dirname(sys.argv[1]) or ".", "lakefile.lean")):
    bad.append("a lakefile.lean, which Lake reads instead of lakefile.toml")
if cfg.get("leanOptions", {}).get("warningAsError") is not True:
    bad.append("[leanOptions] warningAsError is not true")
# Allow-lists, not deny-lists: a key not named here (srcDir, roots, globs, moreLeanArgs, …) could
# point the build at other sources or pass options, so it is refused.
extra = set(cfg) - {"name", "version", "defaultTargets", "leanOptions", "lean_lib", "lean_exe", "require"}
if extra: bad.append(f"the package sets {sorted(extra)}")
if set(cfg.get("leanOptions", {})) != {"warningAsError"}:
    bad.append(f"[leanOptions] sets {sorted(set(cfg.get('leanOptions', {})) - {'warningAsError'})}")
import json, re
reqs = cfg.get("require", [])
if reqs:
    try:
        man = json.load(open(os.path.join(os.path.dirname(sys.argv[1]) or ".", "lake-manifest.json")))
        pkgs = {p.get("name", "").strip("«»"): p for p in man.get("packages", [])}
    except Exception as e:
        bad.append(f"lake-manifest.json unreadable: {e}"); pkgs = {}
    for r in reqs:
        n = r.get("name")
        if set(r) != {"name", "git", "rev"}:
            bad.append(f"the require {n} sets {sorted(set(r) ^ {'name', 'git', 'rev'})}"); continue
        if not re.fullmatch(r"[0-9a-f]{40}", str(r["rev"])):
            bad.append(f"the require {n} is not pinned to a full commit ({r['rev']})")
        p = pkgs.get(n)
        if not p or p.get("type") != "git" or p.get("url") != r["git"] or p.get("rev") != r["rev"] or p.get("inputRev") != r["rev"]:
            bad.append(f"lake-manifest.json does not record the require {n} at {r['git']} {r['rev']}")
libs = cfg.get("lean_lib", [])
controls = "ConcreteChecks.StageInterfaces"
stage_library = {"name": controls, "globs": ["ConcreteChecks.+"],
                 "leanOptions": {"warningAsError": True, "autoImplicit": False}}
if [l for l in libs if l.get("name") == controls] != [stage_library]:
    bad.append("the stage-interface controls library configuration differs")
if controls not in cfg.get("defaultTargets", []):
    bad.append("the default build omits the stage-interface controls")
libs = [l for l in libs if l.get("name") != controls]
# The vendored DeepMind AArch64 model (R-0754) is the one library with its own source directory:
# exactly its six modules, under the library options of the compiler.
vendored = "Arm64"
vendored_library = {"name": vendored, "srcDir": "vendor/deepmind-arm64",
                    "globs": [f"Arm64.Trusted.ISA.{m}" for m in ("Syntax", "Decode", "Memory", "State", "Float", "Eval")],
                    "leanOptions": {"autoImplicit": False}}
if [l for l in libs if l.get("name") == vendored] != [vendored_library]:
    bad.append("the vendored Arm64 library configuration differs")
libs = [l for l in libs if l.get("name") != vendored]
if [l.get("name") for l in libs] != ["ConcreteSpec", "ConcreteSpecEvidence", "Concrete"]: bad.append(f"libraries {[l.get('name') for l in libs]}")
for l in libs:
    extra = set(l) - {"name", "leanOptions"}
    if extra: bad.append(f"the library sets {sorted(extra)}")
    opts = set(l.get("leanOptions", {})) - {"autoImplicit"}
    if opts: bad.append(f"the library sets options {sorted(opts)}")
exe = cfg.get("lean_exe", [])
expected_exe = {
    "name": "concrete",
    "root": "Main",
    "leanOptions": {"autoImplicit": False},
}
if exe != [expected_exe]:
    bad.append("the executable configuration differs from the fixed concrete CLI")
print("; ".join(bad))
EOF
}
L=$(lake_options lakefile.toml)
[ -z "$L" ] && ok "lakefile.toml builds the library with warningAsError, and nothing overrides it" || no "lakefile.toml: $L"

echo "=== X: the examples, in the kernel's terms ==="
# A copy of the library in which every `example` is a named declaration, built, and its axioms
# collected as E collects a theorem's. Each example becomes a noncomputable abbreviation.
# warningAsError stays off in this axiom-only copy: named abbreviations can trigger declaration
# linters that anonymous examples do not; warnings remain errors in the original library.
# Give a scratch build its own verified pinned dependency checkout via the shared helper.
# Never symlink $SEED_DIR (doing so would inherit local backend edits and prebuilt .olean
# outputs from the caller's workspace). Passing LAKE_SEED_PACKAGES_DIR only allows
# extracting cryptographically verified pinned commit objects from the caller's git object
# store into a fresh source-only checkout, falling back to a remote fetch on mismatch.
# Assert WORKSPACE_DIR has a real .lake/packages directory containing a verified,
# non-symlink checkout at the exact pinned revision for every package in lake-manifest.json.
verify_scratch_packages_exist() {
  local workspace_dir="$1"
  [ -d "$workspace_dir" ] && [ ! -L "$workspace_dir" ] || {
    echo "verify_scratch_packages_exist: missing or symlinked workspace $workspace_dir" >&2
    return 1
  }
  [ -d "$workspace_dir/.lake" ] && [ ! -L "$workspace_dir/.lake" ] || {
    echo "verify_scratch_packages_exist: missing or symlinked $workspace_dir/.lake" >&2
    return 1
  }
  [ -d "$workspace_dir/.lake/packages" ] && [ ! -L "$workspace_dir/.lake/packages" ] || {
    echo "verify_scratch_packages_exist: missing or symlinked $workspace_dir/.lake/packages" >&2
    return 1
  }
  python3 -I - "$workspace_dir" <<'PY' || return 1
import json
import os
import re
import stat
import sys

ws = sys.argv[1]
manifest_path = os.path.join(ws, "lake-manifest.json")
try:
    st_man = os.lstat(manifest_path)
    if stat.S_ISLNK(st_man.st_mode) or not stat.S_ISREG(st_man.st_mode):
        sys.exit(f"verify_scratch_packages_exist: {manifest_path} is not a regular file")
    with open(manifest_path, "r", encoding="utf-8") as fh:
        data = json.load(fh)
except Exception as exc:
    sys.exit(f"verify_scratch_packages_exist: unreadable {manifest_path}: {exc}")

if not isinstance(data, dict) or data.get("packagesDir") != ".lake/packages":
    sys.exit("verify_scratch_packages_exist: unexpected packagesDir in lake-manifest.json")
packages = data.get("packages")
if not isinstance(packages, list):
    sys.exit("verify_scratch_packages_exist: packages field is not a list")

pkgs_dir = os.path.join(ws, ".lake", "packages")
for entry in packages:
    raw = entry.get("name", "")
    name = raw[1:-1] if raw.startswith("«") and raw.endswith("»") else raw
    rev = entry.get("rev", "")
    if not name or not re.fullmatch(r"[0-9a-f]{40}", rev):
        sys.exit(f"verify_scratch_packages_exist: invalid manifest entry {entry!r}")
    pkg = os.path.join(pkgs_dir, name)
    try:
        st = os.lstat(pkg)
    except OSError as exc:
        sys.exit(f"verify_scratch_packages_exist: missing package {pkg}: {exc}")
    if stat.S_ISLNK(st.st_mode) or not stat.S_ISDIR(st.st_mode):
        sys.exit(f"verify_scratch_packages_exist: {pkg} is not a real directory")
    git_dir = os.path.join(pkg, ".git")
    try:
        gst = os.lstat(git_dir)
    except OSError as exc:
        sys.exit(f"verify_scratch_packages_exist: missing .git in {pkg}: {exc}")
    if stat.S_ISLNK(gst.st_mode) or not stat.S_ISDIR(gst.st_mode):
        sys.exit(f"verify_scratch_packages_exist: {git_dir} is not a real directory")
    if os.path.lexists(os.path.join(pkg, ".lake")):
        sys.exit(f"verify_scratch_packages_exist: unexpected .lake in {pkg}")
    head_path = os.path.join(git_dir, "HEAD")
    try:
        hst = os.lstat(head_path)
        if stat.S_ISLNK(hst.st_mode) or not stat.S_ISREG(hst.st_mode):
            sys.exit(f"verify_scratch_packages_exist: invalid HEAD in {pkg}")
        with open(head_path, "r", encoding="utf-8") as fh:
            head_val = fh.read().strip()
    except OSError as exc:
        sys.exit(f"verify_scratch_packages_exist: unreadable HEAD in {pkg}: {exc}")
    if head_val != rev:
        sys.exit(f"verify_scratch_packages_exist: {pkg} HEAD is {head_val!r}, expected {rev!r}")
PY
  return 0
}

prepare_scratch_packages() {
  local seed_dir="$1"
  local workspace_dir="$2"
  [ -d "$workspace_dir" ] || {
    echo "prepare_scratch_packages: missing workspace $workspace_dir" >&2
    return 1
  }
  (cd "$workspace_dir" && LAKE_SEED_PACKAGES_DIR="$seed_dir" bash "$ROOT_DIR/scripts/checks/lib/fetch_lake_packages.sh") || return 1
  verify_scratch_packages_exist "$workspace_dir" || return 1
  return 0
}

# Prepare verified pinned packages and run `$LAKE build` only after verification passes.
# Returns 10 if package verification fails (before invoking Lake) or 11 if Lake fails.
build_verified_scratch() {
  local seed_dir="$1"
  local workspace_dir="$2"
  local pkg_log="$3"
  local build_log="$4"
  shift 4
  prepare_scratch_packages "$seed_dir" "$workspace_dir" > "$pkg_log" 2>&1 || return 10
  (cd "$workspace_dir" && "$LAKE" build "$@") > "$build_log" 2>&1 || return 11
  return 0
}

EX="$TMP/ex"; mkdir -p "$EX" || { no "could not create examples workspace"; finish; }
cp lakefile.toml lean-toolchain lake-manifest.json "$EX"/ || { no "could not copy the Lake files"; finish; }
# The vendored library has no examples; it is copied unchanged so the scratch library builds.
mkdir -p "$EX/vendor" && cp -R "$VENDOR" "$EX/vendor/" || { no "could not copy the vendored library"; finish; }
sed -i 's/^warningAsError = true$/warningAsError = false/' "$EX/lakefile.toml" \
  || { no "could not update scratch lakefile.toml"; finish; }
# The enumerator imports every ConcreteChecks module too (lib.sh), so their examples are read.
CHECKS_ENUMERATOR=$(checks_enumerator) && cp "$CHECKS_ENUMERATOR" "$TMP/examples-enumerator.lean" \
  || { no "could not copy examples enumerator"; finish; }
# rewrite SRC-DIR FILE...: the examples of FILE... (paths relative to SRC-DIR) rewritten into $EX;
# sets NEX (renamed) and NREF (refusal controls among them, listed in $TMP/ex-refused.txt)
rewrite() {
  local counts
  counts=$(python3 "$PROOFS_DIR/lean_lex.py" examples "$@" 2> "$TMP/ex-refused.txt") \
    || { no "the examples could not be rewritten: $counts $(head -3 "$TMP/ex-refused.txt")"; finish; }
  read -r NEX NREF <<<"$counts"
}
rewrite . "$EX" "${SRC[@]}" "${EVIDENCE_SRC[@]}" "${COMPILER_SRC[@]}" "${CHECKS_SRC[@]}"
EX_BUILD_RC=0
build_verified_scratch "$ROOT_DIR/.lake/packages" "$EX" "$TMP/ex-packages.log" "$TMP/ex-build.log" ConcreteSpec ConcreteSpecEvidence Concrete ConcreteChecks.StageInterfaces || EX_BUILD_RC=$?
if [ "$EX_BUILD_RC" -eq 10 ]; then
  no "could not prepare verified pinned packages for examples workspace: $(tail -5 "$TMP/ex-packages.log" | tr '\n' ' ')"
  finish
elif [ "$EX_BUILD_RC" -ne 0 ]; then
  no "the library with its examples as declarations does not build: $(grep -m3 error "$TMP/ex-build.log" | tr '\n' ' ')"
  finish
fi
(cd "$EX" && PROOF_MODE=examples run_enumerator "$TMP/examples-enumerator.lean") > "$TMP/examples.out" 2> "$TMP/examples.err" \
  || { no "PROOF_MODE=examples failed: $(head -2 "$TMP/examples.err" | tr '\n' ' ')"; finish; }
grep -P '\t' "$TMP/examples.out" > "$TMP/examples.tsv"
# nonstandard FILE [REFUSALS] → `<name> (<axiom>)` for every row whose axioms are not among the
# standard three; a refusal control listed in REFUSALS (`⟪example⟫FILE:LINE` per line) may also
# depend on sorryAx
nonstandard() {
  awk -F'\t' -v std=" $STANDARD_AXIOMS " -v listed="${2:-/dev/null}" '
    BEGIN { while ((getline r < listed) > 0) refusal["«" r "»"] = 1 }
    { allowed = std; for (r in refusal) if (index($1, r)) allowed = allowed "sorryAx "
      n = split($2, a, " ")
      for (i = 1; i <= n; i++) if (index(allowed, " " a[i] " ") == 0) { print $1 " (" a[i] ")"; break } }' "$1"
}
NE=$(grep -c . "$TMP/examples.tsv"); X=$(nonstandard "$TMP/examples.tsv" "$TMP/ex-refused.txt")
NCHECKS=$(grep -c "⟪example⟫ConcreteChecks/" "$TMP/examples.tsv")
[ "$NEX" -ge 100 ] && [ "$NE" = "$NEX" ] && [ "$NCHECKS" -ge 100 ] && [ -z "$X" ] \
  && ok "all $NEX spec, evidence, compiler and ConcreteChecks examples ($NCHECKS of ConcreteChecks), kept as declarations, depend only on the standard axioms, the $NREF refusal controls among them on sorryAx too" \
  || no "examples: $NEX rewritten ($NCHECKS of ConcreteChecks), $NE in the environment; on other axioms: $(echo $X | cut -c1-300)"
# The exemption's environment half, in the same workspace (every library and ConcreteChecks module,
# examples kept as declarations): the exempt pair is bound as written, and no proof reaches it.
D=$(cd "$EX" && PROOF_PKG=ConcreteChecks PROOF_MODE=dependents PROOF_TARGETS="$CHECKS_EXEMPT_DECLS" \
  run_enumerator "$TMP/examples-enumerator.lean" 2> "$TMP/dependents.err" | grep -P '\t'); RC=$?
[ "$RC" = 0 ] && [ "$D" = "$CHECKS_EXEMPT_IMPL" ] \
  && ok "the exempt $CHECKS_EXEMPT_DECLS: one implemented_by pair, and no theorem, example or proposition reaches either" \
  || no "exempt declarations (rc=$RC): expected only '$CHECKS_EXEMPT_IMPL', got '$(echo $D | cut -c1-300)' $(head -2 "$TMP/dependents.err" | tr '\n' ' ')"

echo "=== negative controls ==="
python3 "$PROOFS_DIR/test_lean_lex.py" > "$TMP/lexer-tests.log" 2>&1; RC=$?
[ "$RC" = 0 ] && ok "control: literal boundaries, quote tokens against the token table, interpolation spoofing and compiler module graph regressions" \
  || { cat "$TMP/lexer-tests.log" >&2; no "lexer regression controls (rc=$RC)"; }
# Bypass the evidence umbrella to simulate dropping its import of the spec root,
# while keeping the evidence leaf dependencies available to the enumerator. Isolate
# the two libraries so compiler import changes do not alter this control.
awk 'FNR == NR { if ($0 ~ /^import ConcreteSpecEvidence[.]/) imports = imports $0 "\n"; next }
     $0 == "import ConcreteSpecEvidence" { printf "%s", imports; next }
     $0 != "import Concrete" { print }' ConcreteSpecEvidence.lean "$ENUMERATOR" > "$TMP/no-umbrella.lean"
sed '/^import ConcreteSpec$/d' "$TMP/no-umbrella.lean" > "$TMP/no-spec-root.lean"
if PROOF_PKG=ConcreteSpec PROOF_MODE=environment run_enumerator "$TMP/no-umbrella.lean" > "$TMP/no-umbrella.txt" &&
   PROOF_PKG=ConcreteSpec PROOF_MODE=environment run_enumerator "$TMP/no-spec-root.lean" > "$TMP/no-spec-root.txt" &&
   whole=$(closure_gap "$TMP/no-umbrella.txt" ConcreteSpec) && [ -z "$whole" ] &&
   missing=$(closure_gap "$TMP/no-spec-root.txt" ConcreteSpec) && grep -qxF ConcreteSpec <<<"$missing"; then
  ok "control: the direct spec import keeps the constant environment complete without the evidence umbrella"
else
  no "control: bypassing the evidence umbrella did not leave coverage dependent on the direct spec import"
fi
# Exercise the compiler CLI itself: these must be reported, even with an otherwise valid header.
for body in 'import Std' 'import Lean.DoesNotExist' 'import ConcreteSpecEvidence' 'def bad : Nat := sorry' 'set_option maxRecDepth 100000'; do
  printf 'import Concrete.Lex\n%s\n' "$body" > "$TMP/compiler-bad.lean"
  W=$(python3 "$PROOFS_DIR/lean_lex.py" scan-compiler "$BANNED_WORD_RE|$EXTENSION_RE" "$TMP/compiler-bad.lean"); RC=$?
  [ "$RC" = 0 ] && [[ "$W" == *"$body"* ]] \
    && ok "control: compiler scan reports $body" || no "compiler scan missed $body (rc=$RC): $W"
done
# control NAME BODY AXIOM-ERE WHAT: the declarations in BODY must be refused at ${PROOF_PKG}Control.NAME
control() {
  printf '%s\n' "$2" > "$TMP/c-$1.lean"
  local got
  if ! population constants "$TMP/c-$1.lean" > "$TMP/c-$1.tsv" 2> "$TMP/c-$1.err"; then
    no "control: $PROOF_PKG constant enumeration failed for $1: $(head -2 "$TMP/c-$1.err")"
    return
  fi
  got=$(banned "$TMP/c-$1.tsv" | grep -F "${PROOF_PKG}Control.$1 (")
  has_match -E "\(($3)\)\$" <<<"$got" \
    && ok "control: $4 is refused ($got)" || no "control: $4 was not refused with $3: '$got' $(head -2 "$TMP/c-$1.err" | tr '\n' ' ')"
}
environment_controls() {
  local PROOF_PKG=$1
  export PROOF_PKG
  control sorryThm "theorem ${PROOF_PKG}Control.sorryThm : 1 = 2 := sorry" 'sorryAx' "a theorem proved by sorry"
  control sorryDef "def ${PROOF_PKG}Control.sorryDef : Nat := sorry" sorryAx "a definition with a sorry body and no theorem about it"
  control nativeThm "theorem ${PROOF_PKG}Control.nativeThm : 2 + 2 = 4 := by native_decide" 'Lean\.ofReduceBool|.*\._native\..*' "a theorem proved by native_decide"
  printf 'axiom %sControl.ax : 1 = 2\n' "$PROOF_PKG" > "$TMP/c-ax.lean"
  population constants "$TMP/c-ax.lean" > "$TMP/c-ax.tsv" &&
    [ "$(declared "$TMP/c-ax.tsv")" = "${PROOF_PKG}Control.ax" ] \
    && ok "control: a declared axiom is reported" || no "control: a declared axiom was not reported: '$(declared "$TMP/c-ax.tsv")'"
}
environment_controls ConcreteSpec
environment_controls ConcreteSpecEvidence
environment_controls ConcreteChecks
# A quoted name holding a tab would shift its row's columns (the axiom kind out of column 2) and
# hide the axiom from `declared`; theorems.lean refuses every such name before writing a row.
printf 'axiom ConcreteSpecControl.«a\tb» : 1 = 2\n' > "$TMP/c-tab.lean"
if population constants "$TMP/c-tab.lean" > "$TMP/c-tab.tsv" 2> "$TMP/c-tab.err"; then
  no "control: an axiom whose name holds a tab did not fail the run: '$(declared "$TMP/c-tab.tsv")'"
else
  grep -q 'control character' "$TMP/c-tab.err" "$TMP/c-tab.tsv" \
    && ok "control: an axiom whose name holds a tab fails the run (no row can carry it)" \
    || no "control: the tab-name run failed for another reason: $(head -2 "$TMP/c-tab.err" "$TMP/c-tab.tsv" | tr '\n' ' ')"
fi
mkdir -p "$TMP/src"
cat > "$TMP/src/Bad.lean" <<'EOF'
/- a comment may say sorry and native_decide, /- nested -/ and still sorry -/
-- and so may a line comment: sorry
def quote : Char := '"'
example : 2 + 2 = 4 := by native_decide
def interp : String := s!"{(sorry : Nat)}"
def dashes : String := "-- /- not a comment" ++ toString (sorry : Nat)
example : String := s!"{("--")}{(sorry : Nat)}"
example : String := s!"{"/-"}" ++ toString (sorry : Nat)
def chars : List Char := ['{', '}', '\'', '\\', '"', '\x41']
def h' : Nat := 0 -- a prime in a name starts no character literal: sorry
def r' : String := r#"raw "-- /-" text"# ++ toString (sorry : Nat)
example : True := by have «--» : True := True.intro; sorry
example : False := sorryAx False true
macro "plain" "s!" s:str : term => pure s
import Lean
set_option warningAsError false in
example : False := by stop skip
run_cmd pure ()
#eval (pure () : IO Unit)
example : 2 + 2 = 4 := by decide (config := { native
  := true })
example : 2 + 2 = 4 := by decide (config := ⟨false, true, true, false⟩)
EOF
W=$(scan "$TMP/src/Bad.lean"); RC=$?
B="$TMP/src/Bad.lean"
EXPECT="$B:4: example : 2 + 2 = 4 := by native_decide
$B:5: def interp : String := s!\"{(sorry : Nat)}\"
$B:6: def dashes : String := \"-- /- not a comment\" ++ toString (sorry : Nat)
$B:7: example : String := s!\"{(\"--\")}{(sorry : Nat)}\"
$B:8: example : String := s!\"{\"/-\"}\" ++ toString (sorry : Nat)
$B:11: def r' : String := r#\"raw \"-- /-\" text\"# ++ toString (sorry : Nat)
$B:12: example : True := by have «--» : True := True.intro; sorry
$B:13: example : False := sorryAx False true
$B:14: macro \"plain\" \"s!\" s:str : term => pure s
$B:15: import Lean
$B:16: set_option warningAsError false in
$B:18: run_cmd pure ()
$B:19: #eval (pure () : IO Unit)
$B:20: example : 2 + 2 = 4 := by decide (config := { native
$B:22: example : 2 + 2 = 4 := by decide (config := ⟨false, true, true, false⟩)"
[ "$RC" = 0 ] && [ "$W" = "$EXPECT" ] \
  && ok "control: native_decide, and sorry inside an interpolation, after a string, raw string or quoted name holding comment delimiters, after an interpolation holding a string, a direct sorryAx, a syntax extension, an outside import, an option, meta code and decide options (native split across lines, positional) are found; the words in comments are not" \
  || no "control: source scan (rc=$RC) reported '$W'"
printf 'def s : String := s!"unterminated {\n' > "$TMP/src/Open.lean"
printf 'example : String × Nat := { fst := "{--", snd := sorry\n} -- "\n' > "$TMP/src/Brace.lean"
printf 'def q := `(command|\n/-! hidden -/\n)\n' > "$TMP/src/Quote.lean"
for imp in 'import ConcreteSpec.Spec Lean' 'import ConcreteSpec.Spec
  Lean' 'prelude
import ConcreteSpec.Spec'; do
  printf '%s\nnamespace X\nend X\n' "$imp" > "$TMP/src/Imp.lean"
  W=$(scan "$TMP/src/Imp.lean")
  [ -n "$W" ] && ok "control: the header $(printf '%s' "$imp" | tr '\n' ' ') is reported" \
    || no "control: the header $(printf '%s' "$imp" | tr '\n' ' ') passed the scan"
done
printf '[leanOptions]\nwarningAsError = true\n\n[[lean_lib]]\nname = "ConcreteSpec"\nleanOptions = { autoImplicit = false, warningAsError = false }\n' > "$TMP/lake-off.toml"
L=$(lake_options "$TMP/lake-off.toml")
has_match -F "the library sets options ['warningAsError']" <<<"$L" && ok "control: a library that turns warningAsError off is refused ($L)" \
  || no "control: a lakefile turning warningAsError off was accepted"
printf '[leanOptions]\nwarningAsError = true\n\n[[lean_lib]]\nname = "ConcreteSpec"\nsrcDir = "shadow"\n' > "$TMP/lake-src.toml"
L=$(lake_options "$TMP/lake-src.toml")
has_match -F "the library sets ['srcDir']" <<<"$L" && ok "control: a library built from another source directory is refused ($L)" \
  || no "control: a lakefile with srcDir was accepted"
# The dependency controls run on a copy of this lakefile, beside a manifest, so each varies one thing.
mkdir -p "$TMP/lk"
lake_variant() { # NAME PYTHON-EDIT: lakefile.toml and lake-manifest.json copied to $TMP/lk/NAME, then edited
  mkdir -p "$TMP/lk/$1"; cp lakefile.toml lake-manifest.json "$TMP/lk/$1/"
  (cd "$TMP/lk/$1" && python3 -I -c "$2")
}
lake_variant short 'import re; p="lakefile.toml"; s=open(p).read(); r=re.search("[0-9a-f]{40}", s).group(0); open(p,"w").write(s.replace(r, r[:12]))'
lake_variant branch 'import re; p="lakefile.toml"; s=open(p).read(); open(p,"w").write(re.sub(r"rev = \"[0-9a-f]+\"", "rev = \"main\"", s))'
lake_variant drift 'import json; p="lake-manifest.json"; m=json.load(open(p)); m["packages"][0]["rev"]="0"*40; json.dump(m, open(p,"w"))'
lake_variant subdir 'p="lakefile.toml"; s=open(p).read(); open(p,"w").write(s.replace("[[require]]\n", "[[require]]\nsubDir = \"x\"\n", 1))'
lake_variant extralib 'p="lakefile.toml"; s=open(p).read(); open(p,"w").write(s + "\n[[lean_lib]]\nname = \"Other\"\n")'
lake_variant extraexe 'p="lakefile.toml"; s=open(p).read(); open(p,"w").write(s + "\n[[lean_exe]]\nname = \"Other\"\n")'
lake_variant stageglob 'p="lakefile.toml"; s=open(p).read(); open(p,"w").write(s.replace("ConcreteChecks.+", "ConcreteChecks.StageInterfaces.+"))'
lake_variant stagedefault 'p="lakefile.toml"; s=open(p).read(); open(p,"w").write(s.replace(", \"ConcreteChecks.StageInterfaces\"]", "]"))'
# The vendored library: one more module, another source directory, or warnings no longer errors.
lake_variant vendorglob 'p="lakefile.toml"; s=open(p).read(); open(p,"w").write(s.replace("\"Arm64.Trusted.ISA.Eval\"]", "\"Arm64.Trusted.ISA.Eval\", \"Arm64.Trusted.ISA.Semantics\"]"))'
lake_variant vendorsrc 'p="lakefile.toml"; s=open(p).read(); open(p,"w").write(s.replace("srcDir = \"vendor/deepmind-arm64\"", "srcDir = \"vendor\""))'
lake_variant vendoropt 'p="lakefile.toml"; s=open(p).read(); open(p,"w").write(s.replace("\"Arm64.Trusted.ISA.Eval\"]\nleanOptions = { autoImplicit = false }", "\"Arm64.Trusted.ISA.Eval\"]\nleanOptions = { autoImplicit = false, warningAsError = false }"))'
for v in short:"not pinned to a full commit" branch:"not pinned to a full commit" drift:"does not record the require" subdir:"sets ['subDir']" extralib:"libraries ['ConcreteSpec', 'ConcreteSpecEvidence', 'Concrete', 'Other']" extraexe:"the executable configuration differs" \
         stageglob:"the stage-interface controls library configuration differs" stagedefault:"the default build omits the stage-interface controls" \
         vendorglob:"the vendored Arm64 library configuration differs" vendorsrc:"the vendored Arm64 library configuration differs" vendoropt:"the vendored Arm64 library configuration differs"; do
  L=$(lake_options "$TMP/lk/${v%%:*}/lakefile.toml")
  case "$L" in *"${v#*:}"*) ok "control: a lakefile whose dependency or library set is changed (${v%%:*}) is refused ($L)" ;;
    *) no "control: the ${v%%:*} lakefile was not refused for '${v#*:}': '$L'" ;; esac
done
for f in missing Open Quote Brace; do
  scan "$TMP/src/$f.lean" > /dev/null 2>&1; RC=$?
  [ "$RC" != 0 ] && ok "control: a source the scan cannot read or lex ($f) fails it (rc=$RC)" \
    || no "control: the scan of $f exited 0"
done
for pkg in ConcreteSpec ConcreteSpecEvidence; do
  removed=$(tail -1 "$TMP/$pkg-imported.txt")
  sed '$d' "$TMP/$pkg-imported.txt" > "$TMP/imp-short.txt"
  if [ -n "$removed" ] && GAP=$(closure_gap "$TMP/imp-short.txt" "$pkg") && [ "$GAP" = "$removed" ]; then
    ok "control: removing $removed from the complete $pkg closure reports exactly that module"
  else
    no "control: removing $removed from the $pkg closure reported: $GAP"
  fi
done
# The example leg's own controls: examples rewritten as that leg rewrites them, then enumerated.
mkdir -p "$TMP/exc-src" "$TMP/exc"
cat > "$TMP/exc-src/C.lean" <<'EOF'
example : 2 + 2 = 4 := by decide +native
example : 1 = 2 := by stop skip
example : 1 = 1 := rfl
def w : String := "example"
/-- error: Unknown identifier `nope` -/
#guard_msgs in
example : Nat := nope
/-- warning: declaration uses `sorry` -/
#guard_msgs in
example : 1 = 2 := by stop skip
/-- error: Unknown identifier `nope` -/
#guard_msgs in
example : 2 + 2 = 4 ∧ True := ⟨by decide +native, nope⟩
EOF
read -r N NR <<<"$(python3 "$PROOFS_DIR/lean_lex.py" examples "$TMP/exc-src" "$TMP/exc" C.lean 2> "$TMP/exc-refused.txt")"
# (Lean prints the warnings of the inserted declarations on stdout too; the rows are the tab lines.)
population examples "$TMP/exc/C.lean" 2>/dev/null | grep -P '\t' > "$TMP/exc.tsv"
X=$(nonstandard "$TMP/exc.tsv" "$TMP/exc-refused.txt")
[ "$N" = 6 ] && [ "$NR" = 2 ] && [ "$(tr '\n' ' ' < "$TMP/exc-refused.txt")" = "⟪example⟫C.lean:7 ⟪example⟫C.lean:13 " ] \
  && [ "$(grep -c . "$TMP/exc.tsv")" = 6 ] && [ "$(grep -c . <<<"$X")" = 4 ] \
  && has_match -F "C.lean:1» (" <<<"$X" && has_match -F "C.lean:2» (sorryAx)" <<<"$X" \
  && has_match -F "C.lean:10» (sorryAx)" <<<"$X" && has_match -F "C.lean:13» (" <<<"$X" \
  && ! has_match -F "C.lean:13» (sorryAx)" <<<"$X" \
  && ok "control: examples proved by decide +native, a refusal control's included, and ones closed by stop, under a #guard_msgs expecting a warning or none, are reported; rfl and a refusal control's sorryAx are not, and the word example in a string is no example ($(echo $X | tr '\n' ' '))" \
  || no "control: rewritten examples: $N, refusal controls $NR ($(tr '\n' ' ' < "$TMP/exc-refused.txt")), rows $(grep -c . "$TMP/exc.tsv"), reported '$X'"
# The same in a copy of ConcreteChecks/: an `example` proved by `decide +native` planted at the end
# of a certificate control module fails S and X through the production inventory (checks_sources),
# scan (scan_checks) and rewrite (rewrite), in the examples workspace already built.
PLANT="$TMP/plant"; PLANTED=ConcreteChecks/Certificate/ManifestDecode.lean
mkdir -p "$PLANT" && cp -r ConcreteChecks "$PLANT"/ \
  && printf '\nexample : 2 + 2 = 4 := by decide +native\n' >> "$PLANT/$PLANTED" \
  || { no "could not plant the ConcreteChecks control"; finish; }
LINE=$(wc -l < "$PLANT/$PLANTED")
mapfile -t PLANT_SRC < <(checks_sources "$PLANT")
W=$(scan_checks "${PLANT_SRC[@]/#/$PLANT/}" | unexempted "$PLANT/"); RC=$?
[ "$RC" = 0 ] && [ "$W" = "$PLANT/$PLANTED:$LINE: example : 2 + 2 = 4 := by decide +native" ] \
  && ok "control: S reports the planted ConcreteChecks example, and only it" \
  || no "control: the ConcreteChecks scan (rc=$RC) of the planted copy reported '$W'"
rewrite "$PLANT" "$EX" "${PLANT_SRC[@]}"
(cd "$EX" && "$LAKE" build ConcreteChecks.StageInterfaces) > "$TMP/plant-build.log" 2>&1 \
  && (cd "$EX" && PROOF_MODE=examples run_enumerator "$TMP/examples-enumerator.lean") 2>/dev/null \
    | grep -P '\t' > "$TMP/plant.tsv"
X=$(nonstandard "$TMP/plant.tsv" "$TMP/ex-refused.txt")
[ "$NEX" = $((NCHECKS + 1)) ] && [ "$(grep -c . <<<"$X")" = 1 ] \
  && has_match -F "«⟪example⟫$PLANTED:$LINE» (" <<<"$X" \
  && ok "control: X reports the planted ConcreteChecks example, and only it ($X)" \
  || no "control: planted ConcreteChecks rewrite: $NEX renamed (expected $((NCHECKS + 1))), reported '$X' $(grep -m3 error "$TMP/plant-build.log" | tr '\n' ' ')"
# The exemption is keyed to its lines in its file: in a copy of that file and of another module, an
# exempt line written into the other module, or written a second time into the exempt file, is
# reported (each copy changes one thing; the exempt file's own two lines stay withheld otherwise).
exempt_control() { # NAME FILE TEXT EXPECTED: TEXT appended to the copy of FILE, then the two copies scanned
  local dir="$TMP/exempt-$1/"
  local other=ConcreteChecks/Certificate/ManifestDecode.lean
  local w rc
  mkdir -p "$dir$(dirname "$CHECKS_EXEMPT_FILE")" "$dir$(dirname "$other")"
  cp "$CHECKS_EXEMPT_FILE" "$dir$CHECKS_EXEMPT_FILE" && cp "$other" "$dir$other" \
    && printf '%s\n' "$3" >> "$dir$2" || { no "control: could not write the $1 exemption control"; return; }
  w=$(scan_checks "$dir$CHECKS_EXEMPT_FILE" "$dir$other" | unexempted "$dir"); rc=$?
  local expected=${4//@DIR@/$dir}; expected=${expected//@LINE@/$(wc -l < "$dir$2")}
  [ "$rc" = 0 ] && [ "$w" = "$expected" ] && ok "control: the exemption does not cover $1" \
    || no "control: the exemption with $1 (rc=$rc) reported '$w', not '$expected'"
}
EXEMPT_IMPL_LINE=$(sed -n 2p <<<"$CHECKS_EXEMPT_LINES")
EXEMPT_IMPL_AT=$(grep -nxF "$EXEMPT_IMPL_LINE" "$CHECKS_EXEMPT_FILE" | cut -d: -f1)
exempt_control "an exempt line in another module" ConcreteChecks/Certificate/ManifestDecode.lean \
  "$(head -1 <<<"$CHECKS_EXEMPT_LINES")" \
  "@DIR@ConcreteChecks/Certificate/ManifestDecode.lean:@LINE@: $(head -1 <<<"$CHECKS_EXEMPT_LINES")"
exempt_control "a second copy of an exempt line in its file" "$CHECKS_EXEMPT_FILE" "$EXEMPT_IMPL_LINE" \
  "@DIR@$CHECKS_EXEMPT_FILE:$EXEMPT_IMPL_AT: $EXEMPT_IMPL_LINE
@DIR@$CHECKS_EXEMPT_FILE:@LINE@: $EXEMPT_IMPL_LINE
@DIR@$CHECKS_EXEMPT_FILE: the exempt line is reported 2 times, not once: $EXEMPT_IMPL_LINE"
# The dependents leg's own control, through the production route (the checks enumerator, examples
# rewritten by lean_lex.py): a theorem, a proposition-typed definition, an `example` and a theorem
# about a definition that uses the exempt opaque are reported, and so is a second implemented_by
# naming the unsafe implementation; a theorem and an `example` that use neither, and a definition
# computing with the opaque, are not.
mkdir -p "$TMP/dep-src" "$TMP/dep"
cat > "$TMP/dep-src/C.lean" <<'EOF'
theorem ConcreteChecksControl.usesPid {cfg : IO.Process.StdioConfig} (c : IO.Process.Child cfg) :
    Exhaustive.Harness.childPid c = Exhaustive.Harness.childPid c := rfl
def ConcreteChecksControl.propPid {cfg : IO.Process.StdioConfig} (c : IO.Process.Child cfg) :
    Exhaustive.Harness.childPid c = Exhaustive.Harness.childPid c := rfl
def ConcreteChecksControl.dataPid {cfg : IO.Process.StdioConfig} (c : IO.Process.Child cfg) : UInt32 :=
  Exhaustive.Harness.childPid c + 1
theorem ConcreteChecksControl.viaData {cfg : IO.Process.StdioConfig} (c : IO.Process.Child cfg) :
    ConcreteChecksControl.dataPid c = ConcreteChecksControl.dataPid c := rfl
example {cfg : IO.Process.StdioConfig} (c : IO.Process.Child cfg) :
    Exhaustive.Harness.childPid c = Exhaustive.Harness.childPid c := rfl
@[implemented_by Exhaustive.Harness.childPidUnsafe]
opaque ConcreteChecksControl.otherPid {cfg : IO.Process.StdioConfig} (child : @& IO.Process.Child cfg) : UInt32
theorem ConcreteChecksControl.clean : 1 = 1 := rfl
example : 1 = 1 := rfl
EOF
python3 "$PROOFS_DIR/lean_lex.py" examples "$TMP/dep-src" "$TMP/dep" C.lean > /dev/null 2>&1
D=$(PROOF_PKG=ConcreteChecks PROOF_TARGETS="$CHECKS_EXEMPT_DECLS" population dependents "$TMP/dep/C.lean" 2> "$TMP/dep.err" \
  | grep -P '\t' | LC_ALL=C sort); RC=$?
EXPECT=$(printf '%s\n' "$CHECKS_EXEMPT_IMPL" \
  $'impl\tConcreteChecksControl.otherPid\tExhaustive.Harness.childPidUnsafe' \
  $'uses\tConcreteChecksControl.propPid' $'uses\tConcreteChecksControl.usesPid' \
  $'uses\tConcreteChecksControl.viaData' $'uses\t«⟪example⟫C.lean:9»' | LC_ALL=C sort)
[ "$RC" = 0 ] && [ "$D" = "$EXPECT" ] \
  && ok "control: theorems, a proposition and an example reaching the exempt declarations, directly or through a definition, and a second implemented_by are reported; clean ones and a computing definition are not" \
  || no "control: dependents (rc=$RC) reported '$(echo $D)', not '$(echo $EXPECT)' $(grep -m2 error "$TMP/dep.err" | tr '\n' ' ')"
# Narrowed tactic-ban controls (R-0724 item 2, 2026-11-28 owner decision):
# a macro in Spec still fails, a macro in Tactics passes, and unsafe/trust-bypassing
# declarations in Tactics still fail.
mkdir -p "$TMP/tactics-ctl/ConcreteSpec/Spec" "$TMP/tactics-ctl/ConcreteSpec/Tactics"
printf '%s\n' 'namespace ConcreteSpec.Spec' 'macro "spec_bad" : tactic => `(tactic| rfl)' 'end ConcreteSpec.Spec' \
  > "$TMP/tactics-ctl/ConcreteSpec/Spec/MacroControl.lean"
W=$(scan "$TMP/tactics-ctl/ConcreteSpec/Spec/MacroControl.lean" 2>&1); RC=$?
if [ "$RC" = 3 ] || [ -n "$W" ]; then
  ok "control: a macro in ConcreteSpec/Spec/ is still refused (rc=$RC)"
else
  no "control: a macro in ConcreteSpec/Spec/ unexpectedly passed scan"
fi
printf '%s\n' 'namespace ConcreteSpec.Spec' 'syntax "spec_bad_syn" : tactic' 'end ConcreteSpec.Spec' \
  > "$TMP/tactics-ctl/ConcreteSpec/Spec/SyntaxControl.lean"
W=$(scan "$TMP/tactics-ctl/ConcreteSpec/Spec/SyntaxControl.lean"); RC=$?
[ "$RC" = 0 ] && has_match -F 'syntax "spec_bad_syn" : tactic' <<<"$W" \
  && ok "control: syntax/macro keywords in ConcreteSpec/Spec/ are still refused" \
  || no "control: syntax keyword in ConcreteSpec/Spec/ was not refused (rc=$RC): $W"

printf '%s\n' \
  'namespace ConcreteSpec.Tactics' \
  'syntax "tac_ok_syn" : tactic' \
  'syntax (name := tac_ok_named) "tac_ok_named" ("at " ident)? : tactic' \
  'macro_rules | `(tactic| tac_ok_syn) => `(tactic| rfl)' \
  'macro "tac_ok" : tactic => `(tactic| tac_ok_syn)' \
  'macro "tac_ok_arg " h:ident : tactic => `(tactic| exact $h)' \
  'end ConcreteSpec.Tactics' \
  > "$TMP/tactics-ctl/ConcreteSpec/Tactics/MacroPass.lean"
W=$(scan_tactics "$TMP/tactics-ctl/ConcreteSpec/Tactics/MacroPass.lean"); RC=$?
[ "$RC" = 0 ] && [ -z "$W" ] \
  && ok "control: pure tactic-template syntax/macro/macro_rules in ConcreteSpec/Tactics/ passes" \
  || no "control: valid tactic macro in ConcreteSpec/Tactics/ was rejected (rc=$RC): $W"

for bad_tac in \
  'unsafe def badUnsafe : Nat := 0' \
  'axiom badAxiom : False' \
  '@[implemented_by badImpl] def badImp : Nat := 0' \
  '@[extern "c_bad"] opaque badExt : Nat' \
  'macro "badSorry" : tactic => `(tactic| sorry)' \
  'macro "badNative" : tactic => `(tactic| native_decide)' \
  'macro "badOpt" : tactic => `(tactic| set_option maxRecDepth 10 in rfl)' \
  'macro "badEval" : tactic => `(tactic| #eval 1)' \
  'macro "badRunTac" : tactic => `(tactic| run_tac pure ())' \
  'macro "badRunCmd" : tactic => `(tactic| run_cmd pure ())' \
  'macro "badCmd" : command => `(command| #check 0)' \
  'macro "badCmdTac" : command => `(tactic| rfl)' \
  'macro "badTerm" : term => `(term| 0)' \
  'macro "badAttr" : attr => `(attr| simp)' \
  'syntax "badSynCmd" : command' \
  'syntax (name := Lean.Parser.Command.eval) "badQualName" : tactic' \
  'elab "badElab" : tactic => pure ()' \
  'elab_rules | `(tactic| rfl) => pure ()' \
  'macro "badDo" : tactic => do `(tactic| rfl)' \
  'macro "badNode" : tactic => pure ⟨Lean.Syntax.node .none .anonymous #[]⟩' \
  'macro "badAtom" : tactic => pure ⟨Lean.Syntax.atom .none "rfl"⟩' \
  'macro "badIdent" : tactic => pure ⟨Lean.Syntax.ident .none "".toSubstring .anonymous []⟩' \
  'macro "badMkIdent" : tactic => pure ⟨Lean.mkIdent (Lean.Name.mkSimple "x")⟩' \
  'macro "badMkStr" : tactic => pure ⟨Lean.mkIdent (Lean.Name.mkStr .anonymous "x")⟩' \
  'macro "badMkAtom" : tactic => pure ⟨Lean.mkAtom "rfl"⟩' \
  'macro "badMkNode" : tactic => pure ⟨Lean.mkNode .anonymous #[]⟩' \
  'macro "badAntiquot" : tactic => `(tactic| $(⟨.node .none (.str .anonymous ("set_" ++ "option")) #[]⟩))' \
  'macro "badTokAnti" : tactic => `(tactic| rfl%$(x))' \
  'macro "badNestedQuot" : tactic => `(tactic| exact `(command| #check 0))' \
  'macro "badUnbound" : tactic => `(tactic| exact $unboundVar)' \
  'macro "badMultiRhs" : tactic => `(tactic| rfl) <|> `(tactic| trivial)' \
  'macro_rules | `(command| bad) => `(tactic| rfl)' \
  'macro_rules | `(tactic| bad) => `(command| #check 0)' \
  'macro_rules | `(tactic| bad) => do `(tactic| rfl)' \
  'set_option warningAsError false' \
  'run_cmd pure ()' \
  '#eval 1 + 1' \
  'import Lean' \
  'import ConcreteSpec.Spec.Basics'; do
  printf '%s\n' 'namespace ConcreteSpec.Tactics' "$bad_tac" 'end ConcreteSpec.Tactics' \
    > "$TMP/tactics-ctl/ConcreteSpec/Tactics/BadControl.lean"
  W=$(scan_tactics "$TMP/tactics-ctl/ConcreteSpec/Tactics/BadControl.lean"); RC=$?
  [ "$RC" = 0 ] && [ -n "$W" ] \
    && ok "control: ConcreteSpec/Tactics/ scan rejects $bad_tac" \
    || no "control: ConcreteSpec/Tactics/ scan missed $bad_tac (rc=$RC): $W"
done

for bad_hdr in 'import Lean' 'import Lean.Elab' 'import Lean.Meta' 'import ConcreteSpec.Spec.Basics' 'import ConcreteSpec.Tactics'; do
  printf '%s\n' "$bad_hdr" 'namespace ConcreteSpec.Tactics' 'end ConcreteSpec.Tactics' \
    > "$TMP/tactics-ctl/ConcreteSpec/Tactics/BadHdr.lean"
  W=$(scan_tactics "$TMP/tactics-ctl/ConcreteSpec/Tactics/BadHdr.lean"); RC=$?
  [ "$RC" = 0 ] && [ -n "$W" ] \
    && ok "control: ConcreteSpec/Tactics/ scan rejects header $bad_hdr" \
    || no "control: ConcreteSpec/Tactics/ scan missed header $bad_hdr (rc=$RC): $W"
done

# Reviewer reproduction controls (round 2): verbatim copies of the macro-construction and
# meta-smuggling reproducers placed under ConcreteSpec/Tactics/ in a throwaway copy.
REV_DIR="$TMP/tactics-reviewer-copy/ConcreteSpec/Tactics"
mkdir -p "$REV_DIR"

cat > "$REV_DIR/Both.lean" <<'EOF'
namespace ConcreteSpec.Tactics

/-- A command macro built without spelling any banned word: expands to a `set_option`. -/
macro "cheat_opt" : command => do
  let kw := "set_" ++ "option"
  let kind := Lean.Name.mkStr (Lean.Name.mkStr (Lean.Name.mkStr (Lean.Name.mkStr .anonymous "Lean") "Parser") "Command") kw
  let opt := Lean.mkIdent (Lean.Name.mkStr .anonymous "maxRecDepth")
  pure ⟨Lean.Syntax.node .none kind #[Lean.Syntax.atom .none kw, opt.raw, Lean.Syntax.node .none (Lean.Name.mkStr .anonymous "null") #[], (Lean.Syntax.mkNumLit "3").raw]⟩

/-- A command macro that expands to an evaluation command (runs IO at build time). -/
macro "cheat_eval" : command => do
  let kw := "#" ++ "eval"
  let kind := Lean.Name.mkStr (Lean.Name.mkStr (Lean.Name.mkStr (Lean.Name.mkStr .anonymous "Lean") "Parser") "Command") "eval"
  let body ← `(IO.println "meta code ran at build time")
  pure ⟨Lean.Syntax.node .none kind #[Lean.Syntax.atom .none kw, body.raw]⟩

end ConcreteSpec.Tactics
namespace UseControl
def before : Nat := [1,2,3,4,5,6,7,8,9,10].foldl (· + ·) 0
cheat_opt
cheat_eval
def after : Nat := [1,2,3,4,5,6,7,8,9,10].foldl (· + ·) 0
end UseControl
EOF

cat > "$REV_DIR/Evil.lean" <<'EOF'
namespace ConcreteSpec.Tactics

/-- A command macro built without spelling any banned word: expands to a `set_option`. -/
macro "cheat_opt" : command => do
  let kw := "set_" ++ "option"
  let kind := Lean.Name.mkStr (Lean.Name.mkStr (Lean.Name.mkStr (Lean.Name.mkStr .anonymous "Lean") "Parser") "Command") kw
  let opt := Lean.mkIdent (Lean.Name.mkStr .anonymous "maxRecDepth")
  pure ⟨Lean.Syntax.node .none kind #[Lean.Syntax.atom .none kw, opt.raw, Lean.Syntax.node .none (Lean.Name.mkStr .anonymous "null") #[], (Lean.Syntax.mkNumLit "3").raw]⟩

/-- A command macro that expands to an evaluation command (runs IO at build time). -/
macro "cheat_eval" : command => do
  let kw := "#" ++ "eval"
  let kind := Lean.Name.mkStr (Lean.Name.mkStr (Lean.Name.mkStr (Lean.Name.mkStr .anonymous "Lean") "Parser") "Command") "eval"
  let body ← `(IO.println "meta code ran at build time")
  pure ⟨Lean.Syntax.node .none kind #[Lean.Syntax.atom .none kw, body.raw]⟩

end ConcreteSpec.Tactics
EOF

cat > "$REV_DIR/Probe2.lean" <<'EOF'
import Lean
open Lean Elab Command in
#eval show CommandElabM Unit from do
  let s ← `(tactic| set_option maxRecDepth 10 in rfl)
  logInfo m!"{s.raw.getKind} {s.raw.getNumArgs}"
EOF

cat > "$REV_DIR/Probe.lean" <<'EOF'
import Lean
open Lean Elab Command in
#eval show CommandElabM Unit from do
  let s ← `(command| set_option maxRecDepth 10)
  logInfo m!"{repr s.raw}"
EOF

cat > "$REV_DIR/TacEvil.lean" <<'EOF'
namespace ConcreteSpec.Tactics
macro "cheat_tac " t:tactic : tactic => do
  let kw := "set_" ++ "option"
  let kind := Lean.Name.mkStr (Lean.Name.mkStr (Lean.Name.mkStr (Lean.Name.mkStr .anonymous "Lean") "Parser") "Tactic") kw
  let opt := Lean.mkIdent (Lean.Name.mkStr .anonymous "bogusOpt")
  pure ⟨Lean.Syntax.node .none kind #[Lean.Syntax.atom .none kw, opt.raw,
    Lean.Syntax.node .none (Lean.Name.mkStr .anonymous "null") #[], (Lean.Syntax.mkNumLit "1").raw,
    Lean.Syntax.atom .none "in", t.raw]⟩
end ConcreteSpec.Tactics
example : ([1,2,3,4,5,6,7,8,9,10].foldl (· + ·) 0) = 55 := by simp
example : ([1,2,3,4,5,6,7,8,9,10].foldl (· + ·) 0) = 55 := by cheat_tac simp
EOF

cat > "$REV_DIR/Use.lean" <<'EOF'
namespace ConcreteSpec.Proofs.UseControl
cheat_opt
cheat_eval
theorem probe : maxRecDepthProbe = 0 := rfl
end ConcreteSpec.Proofs.UseControl
EOF

for rev_file in Both.lean Evil.lean Probe2.lean Probe.lean TacEvil.lean Use.lean; do
  W=$(scan_tactics "$REV_DIR/$rev_file"); RC=$?
  [ "$RC" = 0 ] && [ -n "$W" ] && has_match -F "tactics whitelist:" <<<"$W" \
    && ok "control: ConcreteSpec/Tactics/ whitelist refuses reviewer reproducer $rev_file" \
    || no "control: ConcreteSpec/Tactics/ scan missed reviewer reproducer $rev_file (rc=$RC): $W"
done

# Constructive tactic axiom control: run `#print axioms` on a theorem proved with every tactic
# in `ConcreteSpec/Tactics/` and verify every one depends ONLY on `propext` and `Quot.sound`
# (never `Classical.choice`, `sorryAx`, or native axioms). Also verify the parser rejects a
# theorem that depends on `Classical.choice`.
cat > "$TMP/tactic-axioms-control.lean" <<'EOF'
import ConcreteSpec.Tactics

namespace TacticAxiomControl

structure State where
  x : Nat
  y : Nat
  flag : Bool

inductive MiniStep : Nat → Nat → Prop where
  | inc (n : Nat) : MiniStep n (n + 1)
  | dbl (n : Nat) : MiniStep n (n + n)

def miniMachine : Option Nat → Option Nat
  | none => none
  | some n => some (n + 1)

theorem ctl_crush_option (x : Option Nat) (y : Nat)
    (h : (do let a ← x; pure (a + 1)) = some y) : ∃ a, a + 1 = y := by
  crush_option at h
  exact ⟨_, h⟩

theorem ctl_crush_except (x : Except String Nat) (y : Nat)
    (h : (do let a ← x; pure (a + 1)) = .ok y) : ∃ a, a + 1 = y := by
  crush_except at h
  exact ⟨_, h⟩

theorem ctl_invert_step (a b : Nat) (h : MiniStep a b) : a ≤ b := by
  invert_step h
  · exact Nat.le_succ _
  · exact Nat.le_add_right _ _

theorem ctl_unfold_step (n : Nat) : miniMachine (some n) = some (n + 1) := by
  unfold_step miniMachine

theorem ctl_frame_auto (s : State) (v : Nat) :
    ({ s with x := v }).y = s.y ∧ ({ s with x := v }).flag = s.flag := by
  frame_auto

theorem ctl_crush_bool (a b : Bool) (h : (a && b) = true) : a = true ∧ b = true := by
  crush_bool at h

theorem ctl_crush_ite (b : Bool) (x : Nat) (h : (if b = true then some x else none) = some 3) :
    b = true ∧ x = 3 := by
  crush_ite at h
  simp only [Option.some.injEq] at h
  exact ⟨by assumption, h⟩

theorem ctl_crush_mem (x a : Nat) (xs : List Nat) (h : x ∈ a :: xs) (hne : x ≠ a) : x ∈ xs := by
  crush_mem at h

theorem ctl_forall_cons (P : Nat → Prop) (a : Nat) (xs : List Nat)
    (ha : P a) (hxs : ∀ x ∈ xs, P x) : ∀ x ∈ a :: xs, P x := by
  forall_cons

#print axioms ctl_crush_option
#print axioms ctl_crush_except
#print axioms ctl_invert_step
#print axioms ctl_unfold_step
#print axioms ctl_frame_auto
#print axioms ctl_crush_bool
#print axioms ctl_crush_ite
#print axioms ctl_crush_mem
#print axioms ctl_forall_cons

end TacticAxiomControl
EOF

check_constructive_axioms() {
  local log_file="$1"
  local expected_count="$2"
  python3 -I - "$log_file" "$expected_count" <<'PY'
import re, sys
text = open(sys.argv[1], encoding="utf-8").read()
expected = int(sys.argv[2])
allowed = {"propext", "Quot.sound"}
seen = 0
bad = []
for line in text.splitlines():
    m1 = re.match(r"^'([^']+)' does not depend on any axioms$", line.strip())
    if m1:
        seen += 1
        continue
    m2 = re.match(r"^'([^']+)' depends on axioms: \[([^\]]*)\]$", line.strip())
    if m2:
        seen += 1
        name = m2.group(1)
        axs = [a.strip() for a in m2.group(2).split(",") if a.strip()]
        extra = [a for a in axs if a not in allowed]
        if extra:
            bad.append(f"{name}: {extra}")
if seen != expected:
    print(f"expected {expected} #print axioms lines, saw {seen}")
    sys.exit(1)
if bad:
    print("forbidden axioms: " + "; ".join(bad))
    sys.exit(1)
PY
}

if "$LAKE" env lean "$TMP/tactic-axioms-control.lean" > "$TMP/tactic-axioms.out" 2> "$TMP/tactic-axioms.err"; then
  if AMSG=$(check_constructive_axioms "$TMP/tactic-axioms.out" 9); then
    ok "control: #print axioms confirms all 9 tactics elaborate using only propext/Quot.sound (no Classical.choice)"
  else
    no "control: constructive tactic axiom check failed: $AMSG"
  fi
else
  no "control: tactic axiom probe failed to elaborate: $(head -5 "$TMP/tactic-axioms.out" "$TMP/tactic-axioms.err" | tr '\n' ' ')"
fi

cat > "$TMP/tactic-axioms-neg.lean" <<'EOF'
theorem classicalNegativeControl (P : Prop) : P ∨ ¬ P := Classical.em P
#print axioms classicalNegativeControl
EOF
if "$LAKE" env lean "$TMP/tactic-axioms-neg.lean" > "$TMP/tactic-axioms-neg.out" 2> "$TMP/tactic-axioms-neg.err"; then
  if AMSG=$(check_constructive_axioms "$TMP/tactic-axioms-neg.out" 1); then
    no "control: constructive axiom parser unexpectedly accepted Classical.choice"
  elif has_match -F "Classical.choice" <<<"$AMSG"; then
    ok "control: constructive axiom parser rejects Classical.choice ($AMSG)"
  else
    no "control: constructive axiom parser failed with unexpected message: $AMSG"
  fi
else
  no "control: classical negative control failed to elaborate"
fi

# Scratch-workspace verification and isolation controls (ISS-0130).
# Isolate git config once after production checks finish; never rely on `if ( set -e; ... )`
# subshells (which suppress `set -e` in bash) — every step and required observation checks
# its own exit status explicitly with `|| return 1`.
source "$ROOT_DIR/scripts/checks/lib/git_sandbox.sh" || { no "could not load git_sandbox.sh"; finish; }
git_sandbox "$TMP/scratch-ctl-gitconfig" || { no "git_sandbox failed for scratch controls"; finish; }
cat >"$GIT_CONFIG_GLOBAL" <<'EOF' || { no "could not write scratch gitconfig"; finish; }
[user]
	name = trust-ban scratch control
	email = control@example.invalid
[init]
	defaultBranch = main
[advice]
	detachedHead = false
EOF

# Finding 1 controls: failed scratch-package verification must propagate non-zero and
# stop build_verified_scratch BEFORE Lake is ever invoked.
SENTINEL_LAKE="$TMP/sentinel-lake"
SENTINEL_MARKER="$TMP/sentinel-lake-ran"
cat >"$SENTINEL_LAKE" <<EOF
#!/usr/bin/env bash
printf 'lake-invoked\n' >"$SENTINEL_MARKER"
exit 0
EOF
chmod +x "$SENTINEL_LAKE"

EMPTY_WS="$TMP/empty-scratch-ws"
mkdir -p "$EMPTY_WS"
rm -f "$SENTINEL_MARKER"
rc=0
(
  LAKE="$SENTINEL_LAKE"
  build_verified_scratch "$TMP/nonexistent-seed" "$EMPTY_WS" \
    "$TMP/empty-pkg.log" "$TMP/empty-build.log" ConcreteSpec
) || rc=$?
if [ "$rc" -eq 10 ] && [ ! -e "$SENTINEL_MARKER" ] && has_match -F "lean-toolchain" <"$TMP/empty-pkg.log"; then
  ok "control: failed scratch-package verification on empty workspace stops before Lake build"
else
  cat "$TMP/empty-pkg.log" >&2
  no "control: empty scratch workspace did not stop before build (rc=$rc, lake_ran=$([ -e "$SENTINEL_MARKER" ] && echo yes || echo no))"
fi

UNREACHABLE_WS="$TMP/unreachable-scratch-ws"
mkdir -p "$UNREACHABLE_WS"
cp "$ROOT_DIR/lean-toolchain" "$UNREACHABLE_WS/"
cat >"$UNREACHABLE_WS/lake-manifest.json" <<EOF
{"version": "1.3.0",
 "packagesDir": ".lake/packages",
 "packages":
 [{"url": "$TMP/no-such-remote.git",
   "type": "git",
   "subDir": null,
   "scope": "",
   "rev": "0123456789abcdef0123456789abcdef01234567",
   "name": "missingDep",
   "manifestFile": "lake-manifest.json",
   "inputRev": "0123456789abcdef0123456789abcdef01234567",
   "inherited": false,
   "configFile": "lakefile.toml"}],
 "name": "unreachableCtl",
 "lakeDir": ".lake",
 "fixedToolchain": false}
EOF
rm -f "$SENTINEL_MARKER"
rc=0
(
  LAKE="$SENTINEL_LAKE"
  LAKE_FETCH_ATTEMPTS=1 LAKE_FETCH_BACKOFF_BASE=0 \
    build_verified_scratch "$TMP/nonexistent-seed" "$UNREACHABLE_WS" \
      "$TMP/unreachable-pkg.log" "$TMP/unreachable-build.log" ConcreteSpec
) || rc=$?
if [ "$rc" -eq 10 ] && [ ! -e "$SENTINEL_MARKER" ] && has_match -F "failed to fetch" <"$TMP/unreachable-pkg.log"; then
  ok "control: failed scratch-package fetch with missing seed stops before Lake build"
else
  cat "$TMP/unreachable-pkg.log" >&2
  no "control: unreachable scratch fetch did not stop before build (rc=$rc, lake_ran=$([ -e "$SENTINEL_MARKER" ] && echo yes || echo no))"
fi

EMPTY_PKGS_WS="$TMP/missing-pkg-ws"
mkdir -p "$EMPTY_PKGS_WS/.lake/packages"
cp "$ROOT_DIR/lean-toolchain" "$ROOT_DIR/lake-manifest.json" "$EMPTY_PKGS_WS/"
rc=0
verify_scratch_packages_exist "$EMPTY_PKGS_WS" >"$TMP/missing-pkg.log" 2>&1 || rc=$?
if [ "$rc" -ne 0 ] && has_match -F "missing package" <"$TMP/missing-pkg.log"; then
  ok "control: final scratch-package assertion refuses an empty .lake/packages directory"
else
  cat "$TMP/missing-pkg.log" >&2
  no "control: final scratch-package assertion accepted an empty .lake/packages directory (rc=$rc)"
fi

# Run the end-to-end Lean isolation control in DIR, building CALLER_TARGET in the caller
# workspace and requiring EXPECTED_DIAG in the failing scratch build log. Optional 4th arg
# PLANT_INHERITED_LAKE=1 simulates leaked dependency .lake outputs to prove the check fails.
# Every required observation (caller build, caller output creation, offline package preparation,
# absence of inherited .lake outputs, rejection of localAddedLemma, expected diagnostic, and
# clean scratch build) is independently mandatory via explicit `|| return 1`.
run_scratch_isolation_control() {
  local d="$1"
  local caller_target="$2"
  local expected_diag="$3"
  local plant_inherited_lake="${4:-0}"
  local ws=""
  local dep_rev=""

  mkdir -p "$d/dep-src" "$d/caller" "$d/scratch" || return 1
  cp "$ROOT_DIR/lean-toolchain" "$d/dep-src/" || return 1
  printf 'name = "scratchDep"\n[[lean_lib]]\nname = "ScratchDep"\n' >"$d/dep-src/lakefile.toml" || return 1
  printf 'def pinnedVal : Nat := 1\n' >"$d/dep-src/ScratchDep.lean" || return 1
  git init -q "$d/dep-src" || return 1
  git -C "$d/dep-src" add lakefile.toml ScratchDep.lean lean-toolchain || return 1
  git -C "$d/dep-src" commit -qm "pinned" || return 1
  dep_rev="$(git -C "$d/dep-src" rev-parse HEAD)" || return 1
  [ -n "$dep_rev" ] || return 1
  git clone -q --bare "$d/dep-src" "$d/dep.git" || return 1

  for ws in "$d/caller" "$d/scratch"; do
    cp "$ROOT_DIR/lean-toolchain" "$ws/" || return 1
    cat >"$ws/lakefile.toml" <<EOF || return 1
name = "scratchCtl"
[[require]]
name = "scratchDep"
git = "$d/dep.git"
rev = "$dep_rev"
[[lean_lib]]
name = "ScratchMain"
EOF
    cat >"$ws/lake-manifest.json" <<EOF || return 1
{"version": "1.3.0",
 "packagesDir": ".lake/packages",
 "packages":
 [{"url": "$d/dep.git",
   "type": "git",
   "subDir": null,
   "scope": "",
   "rev": "$dep_rev",
   "name": "scratchDep",
   "manifestFile": "lake-manifest.json",
   "inputRev": "$dep_rev",
   "inherited": false,
   "configFile": "lakefile.toml"}],
 "name": "scratchCtl",
 "lakeDir": ".lake",
 "fixedToolchain": false}
EOF
    printf 'import ScratchDep\nexample : localAddedLemma = 42 := rfl\n' >"$ws/ScratchMain.lean" || return 1
  done

  (cd "$d/caller" && LAKE_FETCH_BACKOFF_BASE=0 bash "$ROOT_DIR/scripts/checks/lib/fetch_lake_packages.sh") || {
    echo "caller fetch_lake_packages.sh failed" >&2
    return 1
  }
  printf 'def localAddedLemma : Nat := 42\n' >>"$d/caller/.lake/packages/scratchDep/ScratchDep.lean" || return 1

  # Mandatory observation 1: caller builds with the locally added backend lemma and writes .lake outputs.
  (cd "$d/caller" && "$LAKE" build "$caller_target") || {
    echo "caller build of $caller_target failed" >&2
    return 1
  }
  [ -d "$d/caller/.lake/packages/scratchDep/.lake" ] || {
    echo "caller build did not produce scratchDep/.lake outputs" >&2
    return 1
  }

  # Take the remote offline to prove seeding uses only verified pinned objects with zero network access.
  mv "$d/dep.git" "$d/dep-offline.git" || return 1

  # Mandatory observation 2: prepare_scratch_packages succeeds offline from verified seed objects.
  prepare_scratch_packages "$d/caller/.lake/packages" "$d/scratch" || {
    echo "prepare_scratch_packages failed for scratch workspace" >&2
    return 1
  }

  if [ "$plant_inherited_lake" = "1" ]; then
    mkdir -p "$d/scratch/.lake/packages/scratchDep/.lake/build" || return 1
  fi

  # Mandatory observation 3: no inherited .lake build outputs exist in scratch dependency.
  [ ! -e "$d/scratch/.lake/packages/scratchDep/.lake" ] || {
    echo "scratch workspace inherited caller .lake build outputs" >&2
    return 1
  }

  # Mandatory observation 4: scratch build rejects the locally added backend lemma.
  if (cd "$d/scratch" && "$LAKE" build ScratchMain) >"$d/scratch-bad.log" 2>&1; then
    echo "scratch build unexpectedly accepted locally added backend lemma" >&2
    return 1
  fi

  # Mandatory observation 5: scratch build log contains the required diagnostic.
  has_match -F "$expected_diag" <"$d/scratch-bad.log" || {
    echo "scratch build log missing expected diagnostic '$expected_diag'" >&2
    return 1
  }

  # Mandatory observation 6: clean example using only pinnedVal builds cleanly in scratch.
  printf 'import ScratchDep\nexample : pinnedVal = 1 := rfl\n' >"$d/scratch/ScratchMain.lean" || return 1
  (cd "$d/scratch" && "$LAKE" build ScratchMain) || {
    echo "clean scratch build failed" >&2
    return 1
  }
  return 0
}

rc=0
run_scratch_isolation_control "$TMP/scratch-isolation" "ScratchMain" "localAddedLemma" \
  >"$TMP/scratch-isolation.log" 2>&1 || rc=$?
if [ "$rc" -eq 0 ]; then
  ok "control: examples scratch workspace rejects an example using a lemma added locally to the caller's backend"
else
  tail -20 "$TMP/scratch-isolation.log" >&2
  no "control: examples scratch workspace isolation control failed (rc=$rc)"
fi

# Finding 2 negative controls: planting a failing caller build, leaked dependency .lake
# outputs, or an absent required diagnostic MUST each independently fail the control
# instead of being masked by the final clean build.
rc=0
run_scratch_isolation_control "$TMP/scratch-isolation-bad-target" "NonexistentTarget" "localAddedLemma" \
  >"$TMP/scratch-isolation-bad-target.log" 2>&1 || rc=$?
if [ "$rc" -ne 0 ] && has_match -F "caller build of NonexistentTarget failed" <"$TMP/scratch-isolation-bad-target.log"; then
  ok "control: isolation control fails when caller build targets a nonexistent library"
else
  tail -20 "$TMP/scratch-isolation-bad-target.log" >&2
  no "control: isolation control masked a failing caller build (rc=$rc)"
fi

rc=0
run_scratch_isolation_control "$TMP/scratch-isolation-leaked-lake" "ScratchMain" "localAddedLemma" 1 \
  >"$TMP/scratch-isolation-leaked-lake.log" 2>&1 || rc=$?
if [ "$rc" -ne 0 ] && has_match -F "scratch workspace inherited caller .lake build outputs" <"$TMP/scratch-isolation-leaked-lake.log"; then
  ok "control: isolation control fails when inherited .lake outputs are planted in scratch dependency"
else
  tail -20 "$TMP/scratch-isolation-leaked-lake.log" >&2
  no "control: isolation control masked planted inherited .lake outputs (rc=$rc)"
fi

rc=0
run_scratch_isolation_control "$TMP/scratch-isolation-bad-diag" "ScratchMain" "DiagnosticThatCannotAppear" \
  >"$TMP/scratch-isolation-bad-diag.log" 2>&1 || rc=$?
if [ "$rc" -ne 0 ] && has_match -F "scratch build log missing expected diagnostic 'DiagnosticThatCannotAppear'" <"$TMP/scratch-isolation-bad-diag.log"; then
  ok "control: isolation control fails when required scratch build diagnostic is absent"
else
  tail -20 "$TMP/scratch-isolation-bad-diag.log" >&2
  no "control: isolation control masked an absent diagnostic (rc=$rc)"
fi
finish
