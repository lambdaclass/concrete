/-!
# Wrong-compiler catalogue for slice 0 (owner, 2026-12-09; ROADMAP R-0757)

Each mutant is one small, plausible miscompilation: one or more exact source sites of the
compiler (or of its pinned LCB dependency) replaced by others. The runner applies one mutant at
a time in a scratch worktree of the revision under test, then records what stops it:

1. the seal (`scripts/checks/stage_interfaces.sh`), which pins 22 interface files byte for byte;
2. the theorem build, for every mutant: `lake build` of `theoremTargets`, the modules stating the
   headline theorems and the CLI. If it fails nothing else runs, and the verdict is
   `killed: build` only when some error that is not a linter's lies in a theorem or lemma
   (`buildKill`); otherwise it says `examples only, no theorem` or `no theorem error`;
3. otherwise `lake build` of the default targets, which adds the kernel-evaluated fixtures of
   `Concrete.Certificate` and `ConcreteChecks`; a failure there names `fixtures`;
4. the registered rows: `scripts/checks/compiler/tests.sh rows` on the checkout's own
   `tests/manifest.tsv` (every row through the registered emitter and both native backends, the
   CLI cases, the manifest controls and the dual-route harness). A failing row names `rows`,
   unless it fails because the mutant refuses to build it;
5. the witness rows: `tests.sh rows` again, with `CONCRETE_TEST_MANIFEST` naming a copy of the
   manifest whose first rows are the mutant's witness rows and with the controls skipped, so a
   witness row never decides whether a registered check passes;
6. the mutant's CLI witnesses: `concrete build` on a witness source, both backends, compared with
   the observation the pristine compiler gives.

The verdict names the registered checks that fail (`seal`, `fixtures`, `rows`) and what the mutant
does to programs (`Effect`): a different observation (`miscompiles`), a compile-time refusal of a
program the pristine compiler accepts (`REFUSES A VALID PROGRAM`, naming the refusing validator
or public code), or a failed build without one of the CLI's refusal classes (`CRASHES`). A
refusal or crash is reported as that outcome and never as a kill, with the checks that also fail
named after it: it is the mutant's own behaviour change, which the headline theorems (stated for
successful runs) allow. A mutant that miscompiles while every registered check passes is a
`SURVIVOR`. A mutant stopped only by the seal or the fixtures is reported as such: those checks
pin bytes and outputs of particular programs, so the theorems themselves admit it.
The `pristine` entry is the positive control: no change, every step above must pass and every
witness of the catalogue must match. The other controls (`control`) must get their required
verdict and evidence: a planted survivor must be reported as one, and a planted replay difference
must be refused by the replay comparison's own message.

Usage, from the repository root inside `nix develop`, after `lake build` and `lake build concrete`:

    lake env lean --run scripts/checks/compiler/wrong_compiler.lean --check
    lake env lean --run scripts/checks/compiler/wrong_compiler.lean --list
    lake env lean --run scripts/checks/compiler/wrong_compiler.lean [--jobs N] [--out DIR] [--resume] [ID...]

`--check` confirms, without building, that every mutant's site occurs exactly once at the
checkout. A run creates (or reuses) two scratch worktrees under `DIR` (default
`.lake/wrong-compiler`, excluded from the copy of `.lake`), resets each from the checkout's `HEAD`
and its `.lake` before every mutant, and writes the logs under `DIR/results`. Every result is
appended to `DIR/results/results.tsv` as one row carrying the commit and the tree it measured; the
file is never rewritten, and a file with another header is refused. A run refuses to start when a
tracked file differs from `HEAD`: the worktrees measure `HEAD`, and the registry and the runner
are files of that tree, so the tree fixes the compiler, the mutant definitions and the verdict
rules a row was measured with. The worktrees can be removed (`git worktree remove --force
DIR/slotN`) after a run; the next run recreates them. Every step is bounded (`timeout`, see
`limits`); a step that times out makes the verdict `INCOMPLETE`, never a kill or a pass.
`--resume` takes, for each mutant, its latest row in `results.tsv` (failed attempts included) and
skips the mutant only when that row was measured at the current tree and its verdict is final
(not `INCOMPLETE`, `HARNESS ERROR` or `CONTROL FAILED`); the pristine control is rerun unless it is
skipped so. `--jobs` (default 2, at most 2 under CLAUDE.md's limit on concurrent heavy runs) is
the number of mutants built at once. Every Lean process runs with `LEAN_NUM_THREADS=4`.
The results table and its reading are in `docs/slice0/WRONG_COMPILER.md`.
-/

open System

namespace WrongCompiler

/-- A program the mutant should change, run as a `concrete build` witness or as a row of the
witness pass's manifest (a separate `tests.sh` run after the registered rows; a witness row never
decides whether a registered check passes). -/
inductive Witness where
  /-- `concrete build` of `source`, both backends; `expected` is the pristine observation. -/
  | cli (name source expected : String)
  /-- A manifest row `wc_NAME con:tests/wrong_compiler/NAME.con EXPECT slice0`. -/
  | row (name source expect : String)

/-- Replace the single occurrence of `old` in `file` (relative to the repository root) by `new`. -/
structure Patch where
  file : String
  old : String
  new : String

structure Mutant where
  id : String
  stage : String
  intent : String
  /-- The exact edits, applied in order; each `old` must occur exactly once in its file at that
  point. A mutant with several patches is one miscompilation spread over several sites (or two
  mutants combined, to see what stops the pair). -/
  patches : List Patch
  witnesses : List Witness := []
  /-- The theorem or check the catalogue expected to stop the mutant (the verdict is measured). -/
  expected : String
  /-- For a control: the prefix its verdict must have and a text its witness observation must
  contain, or the run fails (`CONTROL FAILED`). The planted survivor must be reported `SURVIVOR`
  with the planted value; the replay-difference control must be killed by the replay comparison's
  own refusal, not by an earlier check. -/
  control : Option (String × String) := none

/-! ## Witness programs -/

def lit255 : Witness :=
  .cli "lit255" "fn main() -> u8 { return 255; }\n" "lcb exit 255 stderr 0; llvm exit 255 stderr 0"

def leadingZero : Witness :=
  .cli "leading_zero" "fn main() -> u8 { return 042; }\n"
    "refused 1: SYNTAX: syntax error: leading zero in decimal integer at byte 26 [rule ConcreteSpec.Core.Slice0Rules.Lexed@2, file 0, bytes 26..27]"

def unreachable : Witness :=
  .cli "unreachable" "fn main() -> u8 { return 1; return 2; }\n"
    "refused 1: CORE-CHECK: checker refusal: unreachable code (STMT-14) at 1:29, bytes 28..37 [rule ConcreteSpec.Core.Slice0Rules.ReachableBody@1, file 0, bytes 28..37]"

def chain : Witness :=
  .cli "chain" "fn main() -> u8 {\n    let a: u8 = 7;\n    let b: u8 = a + 1;\n    return b;\n}\n"
    "lcb exit 8 stderr 0; llvm exit 8 stderr 0"

def lets : Witness :=
  .cli "lets" "fn main() -> u8 {\n    let a: u8 = 10;\n    let b: u8 = a + 1;\n    let c: u8 = b + a;\n    return c;\n}\n"
    "lcb exit 21 stderr 0; llvm exit 21 stderr 0"

/-- A residual addition on the unchecked route: the checked route refuses it statically. -/
def residualTrap : Witness :=
  .row "residual_trap" "fn main() -> u8 {\n    let a: u8 = 200;\n    return a + 100;\n}\n"
    ("trap arithmeticOverflow 0 " ++
      "636f6e63726574653a20747261703a206f766572666c6f772061742074657374732f77726f6e675f636f6d70696c65722f726573696475616c5f747261702e636f6e3a333a31342028736974652031290a")

/-- A residual addition that fits, then one that overflows, on the unchecked route. An `exit`
row runs the checked route, where every addition is discharged, so a row that must reach the
residual path is a trap row: `a + 55` is a residual addition whose result (255) fits and flows
into `b + 1`, which traps at slot 2. A local bound to a literal reaches the SSA producer as that
literal, so `a` is bound to an addition. -/
def residualFits : Witness :=
  .row "residual_fits" "fn main() -> u8 {\n    let a: u8 = 100 + 100;\n    let b: u8 = a + 55;\n    return b + 1;\n}\n"
    ("trap arithmeticOverflow 2 " ++
      "636f6e63726574653a20747261703a206f766572666c6f772061742074657374732f77726f6e675f636f6d70696c65722f726573696475616c5f666974732e636f6e3a343a31342028736974652032290a")

/-! Round 2: witnesses for shapes no accepted source row has (`row_coverage.lean`). -/

/-- An exit status in 128..254, which no accepted source row returns (the literal no row uses). -/
def lit177 : Witness :=
  .cli "lit177" "fn main() -> u8 { return 177; }\n" "lcb exit 177 stderr 0; llvm exit 177 stderr 0"

/-- `literal + local`, which no accepted source row has. -/
def litPlusLocal : Witness :=
  .cli "lit_plus_local" "fn main() -> u8 {\n    let a: u8 = 7;\n    return 1 + a;\n}\n"
    "lcb exit 8 stderr 0; llvm exit 8 stderr 0"

/-- A binder name with a digit, which no accepted source row has. -/
def digitBinder : Witness :=
  .cli "digit_binder" "fn main() -> u8 {\n    let x1: u8 = 5;\n    return x1;\n}\n"
    "lcb exit 5 stderr 0; llvm exit 5 stderr 0"

/-- A trap at slot 2 on the unchecked route; no accepted source row traps after slot 1. -/
def trapSlot2 : Witness :=
  .row "trap_slot2" "fn main() -> u8 {\n    let a: u8 = 1 + 1;\n    let b: u8 = a + 1;\n    return b + 254;\n}\n"
    ("trap arithmeticOverflow 2 " ++
      "636f6e63726574653a20747261703a206f766572666c6f772061742074657374732f77726f6e675f636f6d70696c65722f747261705f736c6f74322e636f6e3a343a31342028736974652032290a")

/-- `local + itself`, a residual addition on the unchecked route; no accepted source row has it.
A trap row runs the unchecked route, where every addition is residual; an exit row's additions
are discharged and never reach the residual path. The local is bound to an addition: a local bound
to a literal reaches the SSA producer as that literal. -/
def selfAdd : Witness :=
  .row "self_add" "fn main() -> u8 {\n    let a: u8 = 50 + 100;\n    return a + a;\n}\n"
    ("trap arithmeticOverflow 1 " ++
      "636f6e63726574653a20747261703a206f766572666c6f772061742074657374732f77726f6e675f636f6d70696c65722f73656c665f6164642e636f6e3a333a31342028736974652031290a")

/-- Round 3: the residual-trap source through `concrete build`. The checked route refuses it
statically; the unchecked route would build it and trap, so the observation tells the routes
apart. -/
def checkedOverflow : Witness :=
  .cli "checked_overflow" "fn main() -> u8 {\n    let a: u8 = 200;\n    return a + 100;\n}\n"
    "refused 1: CORE-CHECK: checker refusal: Core check rejected the program [rule ConcreteSpec.Core.Slice0Rules.AdditionFits@1, file 0, bytes 52..53]"

/-- 120 additions in one expression, more SSA work than any CLI witness above and fewer values
than the LCB value limit `source_lcb_value_limit` reaches. -/
def manyAdds : Witness :=
  .cli "many_adds" ("fn main() -> u8 { return 42" ++ String.join (List.replicate 120 " + 0") ++ "; }\n")
    "lcb exit 42 stderr 0; llvm exit 42 stderr 0"

/-! ## The catalogue -/

def lex := "Concrete/Lex.lean"
def lowerMIR := "Concrete/Core/LowerMIR.lean"
def ssaLowering := "Concrete/Memory/ReferenceSSALowering.lean"
def referenceSSA := "Concrete/Memory/ReferenceSSA.lean"
def birBuild := "Concrete/BIR/Build.lean"
def emitLCB := "Concrete/Backend/EmitLCB.lean"
def wordLemmas := "Concrete/Backend/LCBWordLemmas.lean"
def emitLLVM := "Concrete/Backend/EmitLLVM.lean"
def runtime := "Concrete/Backend/Runtime.lean"
def amd64 := ".lake/packages/lean-compiler-backend/LeanCompilerBackend/AMD64.lean"

/-! Patches shared by a mutant and a combination of mutants. -/

def nativeRunner := "Concrete/Native/Runner.lean"
def nativeBuild := "Concrete/Native/Build.lean"

/-- P4: the comparison of a native build with its pinned replay is deleted. -/
def replayComparisonDropped : Patch :=
  ⟨nativeBuild, "      unless build.trace.records.map (·.outputs) == again.trace.records.map (·.outputs) do\n        throw (.toolFailure s!\"{build.backend} native build differs from its pinned replay\")\n", ""⟩

/-- The replay-difference plant, at the replay run of `buildSelection` itself: after the replay
runs, one zero byte is appended to each linked executable (`*.exe`) it wrote and to the bytes its
trace records for that file, and the altered trace is accepted again (`check`). The replay's
retained files still match its own trace, and trace acceptance does not pin a linker's output
bytes, so only the comparison of the build with its replay can see it. The original run is not
touched, whatever the paths. (Round 2 planted this in `readOutput` for any stage path containing
`replay`, which a checkout path could match; an in-process runtime-lowering plant is refused
earlier, by trace acceptance.) -/
def replayDiffers : Patch :=
  ⟨nativeBuild, "    let replayed ← runAccepted p replay (← liftExcept (selectionPlans selection p replay))\n",
    "    let replayed ← runAccepted p replay (← liftExcept (selectionPlans selection p replay))\n" ++
    "    let replayed ← replayed.mapM fun build => do\n" ++
    "      let records ← build.trace.records.mapM fun r => do\n" ++
    "        let outputs ← (r.step.outputs.zip r.outputs).mapM fun (path, bytes) => do\n" ++
    "          if path.toString.endsWith \".exe\" then\n" ++
    "            toolIO \"plant\" (IO.FS.writeBinFile (replay / path) (bytes.push 0))\n" ++
    "            pure (bytes.push 0)\n" ++
    "          else pure bytes\n" ++
    "        pure { r with outputs }\n" ++
    "      let trace : Trace := ⟨records⟩\n" ++
    "      match accepted : check build.plan trace with\n" ++
    "      | .ok () => pure (⟨build.backend, build.plan, trace, accepted⟩ : AcceptedBuild)\n" ++
    "      | .error _ => throw (.toolFailure \"plant: the altered replay trace is not accepted\")\n"⟩

def mutants : List Mutant := [
  { id := "pristine", stage := "control", intent := "no change: every step must pass"
    patches := [], witnesses := [lit255, leadingZero, unreachable, chain, lets,
      residualTrap, residualFits, lit177, litPlusLocal, digitBinder, trapSlot2, selfAdd, manyAdds,
      checkedOverflow]
    expected := "nothing (positive control)" },
  -- Front end
  { id := "F1-lit-255-as-254", stage := "front end", intent := "the literal 255 is scanned as 254"
    patches := [⟨lex, "          positionalValue radix digits, typeSuffix, suffixOut.2⟩)", "          (if positionalValue radix digits = 255 then 254 else positionalValue radix digits), typeSuffix, suffixOut.2⟩)"⟩]
    witnesses := [lit255]
    expected := "Lex.lex_correct / registered_refines (Lexes); the legal_binder_trap row" },
  { id := "F2-leading-zero-accepted", stage := "front end", intent := "the decimal leading-zero refusal is dropped"
    patches := [⟨lex, "    if DigitsAccepted radix digits then\n      match decodeSuffix suffixOut.1 with", "    if True then\n      match decodeSuffix suffixOut.1 with"⟩]
    witnesses := [leadingZero]
    expected := "Lex.lex_correct (Lexes needs DigitsAccepted); Lex.lean's leading-zero examples" },
  { id := "F3-unreachable-accepted", stage := "front end", intent := "the unreachable-statement refusal (STMT-14) is dropped"
    patches := [⟨"ConcreteSpec/StageInterface.lean", "  | .ret value span :: rest => do\n    let (rhs, s) ← expr scope s value\n    let (ret, s) := rhs.asAtom s\n    if let next :: _ := rest then\n      throw (.surface (.unreachable next.span))\n", "  | .ret value span :: _ => do\n    let (rhs, s) ← expr scope s value\n    let (ret, s) := rhs.asAtom s\n"⟩]
    witnesses := [unreachable]
    expected := "the seal; the source_after_return row" },
  { id := "F4-checked-add-wraps", stage := "front end / lowering", intent := "every addition is marked statically discharged, so checked + wraps"
    patches := [⟨lowerMIR, "  | _ => ⟨0, .overflow, .residual⟩", "  | _ => ⟨0, .overflow, .discharged⟩"⟩]
    witnesses := [residualTrap]
    expected := "Core→MIR lowering soundness (discharge must be justified); trap rows" },
  { id := "F5-overflow-trap-dropped", stage := "SSA", intent := "the overflow guard branches to the continuation on both arms"
    patches := [⟨ssaLowering, "          .branch (.value sFlag) ⟨trapId, []⟩ ⟨contId, cont.arguments⟩", "          .branch (.value sFlag) ⟨contId, cont.arguments⟩ ⟨contId, cont.arguments⟩"⟩]
    witnesses := [residualTrap]
    expected := "the SSA renaming validator (run-time refusal); ssaRenaming_refines" },
  -- Lowering
  { id := "L1-let-order-swapped", stage := "lowering", intent := "a binding's instructions are placed after the rest of the block"
    patches := [⟨lowerMIR, "    pure ⟨head.locals ++ tail.locals, head.insts ++ tail.insts, head.boundary ++ tail.boundary⟩", "    pure ⟨head.locals ++ tail.locals, tail.insts ++ head.insts, head.boundary ++ tail.boundary⟩"⟩]
    witnesses := [lets]
    expected := "Core→MIR lowering soundness; Memory validation" },
  { id := "L2-flag-reuses-result-register", stage := "SSA", intent := "the overflow flag is allocated the result's register"
    patches := [⟨ssaLowering, "        let sFlag : SSAValue EarlyTy (.scalar .bool) := ⟨nr2 + 1⟩", "        let sFlag : SSAValue EarlyTy (.scalar .bool) := ⟨nr2⟩"⟩]
    witnesses := [residualTrap, residualFits]
    expected := "SSA.checkHandoff (fresh definitions); the renaming validator" },
  { id := "L3-return-wrong-binding", stage := "lowering", intent := "the return reads the previously numbered local"
    patches := [⟨lowerMIR, "  | .ret a => (.ret (some ⟨byteTy, lowerAtom a⟩), [p.endingOrigin.2])", "  | .ret a => (.ret (some ⟨byteTy, lowerAtom (match a with | .var x => .var ⟨x.id - 1⟩ | other => other)⟩), [p.endingOrigin.2])"⟩]
    witnesses := [chain]
    expected := "Core→MIR lowering soundness" },
  { id := "L4-discharge-misindexed", stage := "lowering", intent := "a binding looks up the next site's discharge"
    -- Both addition forms of `lowerBinding` (a slice-0 binding and a typed one). Shifting `pos`
    -- in the caller instead would also renumber the fresh place of a `_` binder.
    patches := [
      ⟨lowerMIR, "(.cons (lowerAtom l) (.cons (lowerAtom r) .nil)) [addCheck discharges ⟨pos⟩] []⟩],\n      []⟩\n  | .bind binder .u8 (.scalar (.atom a)) =>",
        "(.cons (lowerAtom l) (.cons (lowerAtom r) .nil)) [addCheck discharges ⟨pos + 1⟩] []⟩],\n      []⟩\n  | .bind binder .u8 (.scalar (.atom a)) =>"⟩,
      ⟨lowerMIR, "(.cons (lowerAtom l) (.cons (lowerAtom r) .nil)) [addCheck discharges ⟨pos⟩] []⟩],\n      []⟩\n  | .bind (.name x) (.nominal name) (.move y) =>",
        "(.cons (lowerAtom l) (.cons (lowerAtom r) .nil)) [addCheck discharges ⟨pos + 1⟩] []⟩],\n      []⟩\n  | .bind (.name x) (.nominal name) (.move y) =>"⟩]
    witnesses := [lets]
    expected := "Core→MIR lowering soundness; the emitter's no-trap-site check on admitted sources" },
  { id := "L5-literal-off-by-one", stage := "lowering", intent := "a u8 literal is encoded one too high"
    patches := [⟨lowerMIR, "  | .lit n => .literal ⟨encodeU8Literal n⟩", "  | .lit n => .literal ⟨encodeU8Literal (n + 1)⟩"⟩]
    witnesses := [chain]
    expected := "Core→MIR lowering soundness" },
  -- SSA and BIR
  { id := "S1-add-operands-swapped", stage := "SSA", intent := "the residual add's operands are swapped (commutative: may be equivalent)"
    patches := [⟨ssaLowering, "          .located mOrigin (.addWithOverflow t (.reg sDst) (.reg sFlag) sLhs sRhs)", "          .located mOrigin (.addWithOverflow t (.reg sDst) (.reg sFlag) sRhs sLhs)"⟩]
    witnesses := [residualTrap, residualFits]
    expected := "the renaming validator (operand order) or nothing if equivalent" },
  { id := "S2-op-dropped", stage := "SSA", intent := "an ordinary operation (a discharged add) is dropped"
    patches := [⟨ssaLowering, "        return ⟨loads ++ op :: seg.body, seg.ending, seg.boundaryOrigins,", "        return ⟨loads ++ (op :: seg.body).tail, seg.ending, seg.boundaryOrigins,"⟩]
    witnesses := [chain]
    expected := "SSA.checkHandoff / the renaming validator" },
  { id := "S3-bir-branch-swapped", stage := "BIR", intent := "BIR formation swaps the two arms of every branch"
    patches := [⟨birBuild, "  | .branch test yes no => .ok (.branch test yes no, sites)", "  | .branch test yes no => .ok (.branch test no yes, sites)"⟩]
    witnesses := [residualTrap, residualFits]
    expected := "BIR.Build.build_registered_sound" },
  { id := "S4-bir-instruction-dropped", stage := "BIR", intent := "BIR formation drops each block's last instruction"
    patches := [⟨birBuild, "        (acc.push ⟨block.id, block.params, block.body, ending, block.boundaryOrigins⟩) sites'", "        (acc.push ⟨block.id, block.params, block.body.dropLast, ending, block.boundaryOrigins⟩) sites'"⟩]
    witnesses := [chain]
    expected := "BIR.Build.build_registered_sound" },
  { id := "S5-bir-trap-index-off", stage := "BIR", intent := "a trap names the slot after its table entry"
    patches := [⟨birBuild, "  | .trap kind origin => .ok (.trap ⟨sites.size⟩, sites.push ⟨kind, origin⟩)", "  | .trap kind origin => .ok (.trap ⟨sites.size + 1⟩, sites.push ⟨kind, origin⟩)"⟩]
    witnesses := [residualTrap]
    expected := "BIR.Build.build_registered_sound; trap rows" },
  { id := "S6-ssa-handoff-check-skipped", stage := "evidence", intent := "the SSA handoff validator is not run"
    patches := [⟨referenceSSA, "  unless Concrete.SSA.checkHandoff (language := EarlyLang slice) ssa do\n    throw (.validationFailed ⟨``SSA.WF, 1⟩ .program)\n", ""⟩]
    witnesses := [chain]
    expected := "ReferenceSSA.buildSSA_validated / buildSSA_sound" },
  { id := "S7-renaming-check-skipped", stage := "evidence", intent := "the SSA renaming validator is not run"
    patches := [⟨referenceSSA, "  let _ ← (SSARenamingCheck.checkProducerRenaming memory ssa).mapError\n    (fun failure => failure.toStageFailure profile)\n", ""⟩]
    witnesses := [chain]
    expected := "ReferenceSSA.buildSSA_validated (ssaRenaming_refines needs the check)" },
  -- LCB, LLVM and the native path
  { id := "N1-lcb-trap-word-off", stage := "LCB", intent := "the LCB body returns the trap word of the next slot"
    patches := [⟨emitLCB, "  | .trap slot => .ok (.ret (.literal (trapWord slot.index)))", "  | .trap slot => .ok (.ret (.literal (trapWord (slot.index + 1))))"⟩]
    witnesses := [residualTrap]
    expected := "LCB adapter correctness (emit_correct); trap rows" },
  { id := "N2-runtime-trap-status-133", stage := "runtime", intent := "the LCB runtime exits 133 instead of 134 on a trap"
    patches := [⟨runtime, "    \"    call $_exit(w 134)\\n    ret 0\\n\"", "    \"    call $_exit(w 133)\\n    ret 0\\n\""⟩]
    witnesses := [residualTrap]
    expected := "the seal; trap rows (the runtime is premise P_lcb_runtime_lowering / P_rt)" },
  { id := "N3-trap-message-changed", stage := "LCB", intent := "the emitted runtime's trap line says overfluw"
    patches := [⟨emitLCB, "    let some diagnostics := bir.sites.toList.mapM (·.diagnosticLine bir.project)", "    let some diagnostics := bir.sites.toList.mapM (fun site => (site.diagnosticLine bir.project).map (·.replace \"overflow\" \"overfluw\"))"⟩]
    witnesses := [residualTrap]
    expected := "the emit contract LCBInput.RuntimeMatches; trap rows" },
  { id := "N4-lcb-frame-8-short", stage := "native (LCB dependency)", intent := "the AMD64 prologue reserves 8 bytes less than the frame"
    patches := [⟨amd64, "  if frame != 0 then lines := lines ++ [s!\"\\tsubq ${frame}, %rsp\"]", "  if frame != 0 then lines := lines ++ [s!\"\\tsubq ${frame - 8}, %rsp\"]"⟩]
    witnesses := [chain, lets]
    expected := "nothing proved (P_lcb_compatibility); native rows if a slot is clobbered" },
  { id := "N5-runtime-trap-write-dropped", stage := "runtime", intent := "the LCB runtime exits 134 without writing the trap line"
    patches := [⟨runtime, "    s!\"@t{i}\\n    call $concrete_rt_write_all(l $site{i}, l {message.utf8ByteSize})\\n\" ++", "    s!\"@t{i}\\n    # {message.utf8ByteSize}\\n\" ++"⟩]
    witnesses := [residualTrap]
    expected := "the seal; trap rows (P_lcb_runtime_lowering / P_trap_site)" },
  { id := "N6-lcb-overflow-bound-off", stage := "LCB", intent := "the adapter's overflow compare is against 2^bits + 1"
    patches := [⟨wordLemmas, "  [wordIns (n + 4) (.compare .unsignedLT .word (.local (n + 1)) (.literal (word (2 ^ t.bits)))),", "  [wordIns (n + 4) (.compare .unsignedLT .word (.local (n + 1)) (.literal (word (2 ^ t.bits + 1)))),"⟩]
    witnesses := [residualTrap]
    expected := "LCB adapter correctness (flag_word); the legal_binder_trap row" },
  { id := "N7-runtime-exit-threshold-255", stage := "runtime", intent := "the LCB runtime treats 255 as a trap word"
    patches := [⟨runtime, "%ok =w cultw %w, 256", "%ok =w cultw %w, 255"⟩]
    witnesses := [lit255]
    expected := "the seal; the boundary rows" },
  { id := "V1-llvm-return-sext", stage := "LLVM", intent := "the LLVM component sign-extends a u8 return word"
    patches := [⟨emitLLVM, "      return [.instruction (.convert (.result j) .zext (.integer w, arg') (.integer .u32)),", "      return [.instruction (.convert (.result j) .sext (.integer w, arg') (.integer .u32)),"⟩]
    witnesses := [lit255]
    expected := "nothing proved (P_print); the boundary rows" },
  { id := "V2-llvm-trap-word-off", stage := "LLVM", intent := "the LLVM component returns 257 + slot on a trap"
    patches := [⟨emitLLVM, "(Int.ofNat (256 + slot.index))", "(Int.ofNat (257 + slot.index))"⟩]
    witnesses := [residualTrap]
    expected := "nothing proved (P_print); trap rows" },
  -- Publication
  { id := "P1-launcher-gets-component", stage := "publication", intent := "the LLVM plan writes the component module as launcher.ll"
    patches := [⟨"Concrete/Native/Plan.lean", "    roots := [(\"component.ll\", output.bytesAt .component), (\"launcher.ll\", output.bytesAt .launcher)]\n    steps := [", "    roots := [(\"component.ll\", output.bytesAt .component), (\"launcher.ll\", output.bytesAt .component)]\n    steps := ["⟩]
    witnesses := [chain]
    expected := "the plan's pinned equation; LLVM rows (link failure)" },
  -- Round 3: `Trace.inventory` alone. `Trace.files`, which `verifyRetained` also reads, is
  -- unchanged (round 2 patched `Trace.files`, so its kill came from the mutated check itself).
  { id := "P2-inventory-digests-inputs", stage := "publication", intent := "the published sha256 inventory hashes each job's inputs under its output names"
    patches := [⟨nativeRunner, "  String.join ((trace.files plan).map fun (path, bytes) => s!\"{hex bytes}  {path}\\n\")",
      "  String.join ((plan.roots ++ trace.records.flatMap fun r => r.step.outputs.zip r.inputs).map fun (path, bytes) => s!\"{hex bytes}  {path}\\n\")"⟩]
    witnesses := [chain]
    expected := "the dual-route harness, twice: sha256sum -c of the published inventory and native_trace_check's ordered-output digests" },
  { id := "P3-inventory-validation-or", stage := "publication", intent := "stage inventory validation uses || instead of &&"
    patches := [⟨"Concrete/Native/Publication.lean", "  actual.all (·.regular) && expected.mergeSort == (actual.map (·.name)).mergeSort", "  actual.all (·.regular) || expected.mergeSort == (actual.map (·.name)).mergeSort"⟩]
    witnesses := [chain]
    expected := "Publication.validate_inventory" },
  { id := "P4-replay-comparison-dropped", stage := "publication", intent := "the native build is no longer compared with its pinned replay"
    patches := [replayComparisonDropped]
    witnesses := [chain]
    expected := "nothing proved; a replay control if one exists" },
  -- Evidence path
  { id := "E1-link-inputs-premise-dropped", stage := "evidence", intent := "P_link_inputs is dropped from the LCB-path premises"
    patches := [⟨"Concrete/Chain/Native.lean", "  Contracts.Refines n.objectOperands n.objects [build.bodyObject, build.runtimeObject]\n    build.linkInputs ∧\n", "  True ∧\n"⟩]
    witnesses := [chain]
    expected := "Slice0EndToEnd.registered_lcb_image (Chain.lcb_outputImage needs it)" },
  { id := "E2-cli-unchecked-route-key", stage := "evidence", intent := "concrete build selects its claim with the unchecked route key"
    patches := [⟨"Concrete/Driver/Build.lean", "    ⟨ConcreteSpec.StageInterface.slice0, b, .checked⟩", "    ⟨ConcreteSpec.StageInterface.slice0, b, .unchecked⟩"⟩]
    witnesses := [chain, checkedOverflow]
    expected := "equivalent if the CLI's phases (Registry.sourcePhaseOf, finishOf) ignore the key's route; checked_overflow would build and trap on the unchecked route" },
  -- Round 2. Controls first: the runner must report a planted survivor as one, and the replay
  -- comparison must refuse a planted replay difference.
  { id := "C1-planted-survivor", stage := "control", intent := "planted: the LLVM component decodes the literal 177 as 178"
    patches := [⟨emitLLVM, "    | .scalar (.int t n) => .immediate (.natural (toBitsAtWidth (Width.ofCore t).bits n))",
      "    | .scalar (.int t n) => .immediate (.natural (toBitsAtWidth (Width.ofCore t).bits (if n = 177 then 178 else n)))"⟩]
    witnesses := [lit177]
    expected := "nothing: no row or fixture uses 177 and P_print covers the LLVM component; must be SURVIVOR"
    control := some ("SURVIVOR", "llvm exit 178") },
  { id := "C2-replay-differs", stage := "control", intent := "planted: the replay's linked executables get one extra byte"
    patches := [replayDiffers]
    witnesses := [chain]
    expected := "the replay comparison (Native/Build.lean buildSelection) refuses every build"
    control := some ("REFUSES A VALID PROGRAM", "native build differs from its pinned replay") },
  -- LLVM emitter (P_print), aimed at shapes the rows miss.
  { id := "V3-llvm-overflow-signed", stage := "LLVM", intent := "an unsigned residual add calls the signed overflow intrinsic"
    patches := [⟨emitLLVM, "pair (.overflow .add t) [(i, lhs'), (i, rhs')]",
        "pair (.overflow .add (match t with | .u8 => .i8 | .u16 => .i16 | .u32 => .i32 | .u64 => .i64 | t => t)) [(i, lhs'), (i, rhs')]"⟩,
      ⟨emitLLVM, ".declare (.overflowPair w) (.overflow .add t) [.integer w, .integer w]",
        ".declare (.overflowPair w) (.overflow .add (match t with | .u8 => .i8 | .u16 => .i16 | .u32 => .i32 | .u64 => .i64 | t => t)) [.integer w, .integer w]"⟩]
    witnesses := [residualTrap, residualFits, selfAdd]
    expected := "nothing proved (P_print); unsigned trap rows" },
  { id := "V4-llvm-edge-split-dropped", stage := "LLVM", intent := "a branch to the same parameterized block on both arms is not split"
    patches := [⟨emitLLVM, "      let noIdx := match splits.find? (·.predIndex == j) with\n        | some sp => sp.splitIndex\n        | none => rawNoIdx\n",
      "      let noIdx := (splits.find? (·.predIndex == j)).elim rawNoIdx fun _ => rawNoIdx\n"⟩]
    witnesses := [chain, residualTrap, trapSlot2]
    expected := "nothing proved (P_print); no slice 0 source has the shape (the overflow guard's arms differ)" },
  { id := "V5-llvm-literal-left-refused", stage := "LLVM", intent := "the LLVM component refuses an arithmetic operation whose left operand is a literal"
    patches := [⟨emitLLVM, "                | .nil => do\n                  let lhs' ← emitRead language lhs\n",
      "                | .nil => do\n                  if let .literal _ := lhs then throw (.invalidInput invalidInputRule)\n                  let lhs' ← emitRead language lhs\n"⟩]
    witnesses := [litPlusLocal, chain]
    expected := "EmitLLVM.emitBIR_ok_of_wf (acceptance of well-formed BIR); otherwise rows with literal + literal" },
  { id := "V6-llvm-trap-word-saturates", stage := "LLVM", intent := "the LLVM component's trap word saturates at slot 1"
    patches := [⟨emitLLVM, "(Int.ofNat (256 + slot.index))", "(Int.ofNat (256 + min slot.index 1))"⟩]
    witnesses := [trapSlot2]
    expected := "nothing proved (P_print); no row traps after slot 1" },
  -- Publication: the replay comparison and the retained-file check, alone and combined.
  { id := "P5-replay-dropped-and-differs", stage := "publication", intent := "P4 and the planted replay difference together"
    patches := [replayComparisonDropped, replayDiffers]
    witnesses := [chain]
    expected := "nothing: the replay's bytes are discarded; shows that only the comparison sees a replay difference" },
  { id := "P6-retained-check-dropped", stage := "publication", intent := "both verifyRetained calls (the replay's and the build's) are removed"
    patches := [⟨nativeBuild, "    verifyRetained replay replayed\n", ""⟩, ⟨nativeBuild, "  verifyRetained stage built\n", ""⟩]
    witnesses := [chain]
    expected := "nothing: equivalent while no retained file changes during the build" },
  -- Refusing valid programs: the theorems are about accepted runs only.
  -- Round 3: the production scanner itself (round 2 patched `identContinue?`, which only the
  -- lemma `identContinue?_iff` and an example read). `scanIdentBody` also scans every keyword and
  -- type name, so `u8` splits as well and every program is refused.
  { id := "R1-ident-digit-refused", stage := "front end", intent := "the identifier scanner stops an identifier body at a digit"
    patches := [⟨lex, "    if IdentContinue c then let (body, rest) := scanIdentBody cs; (c :: body, rest)",
      "    if IdentContinue c ∧ ¬(48 ≤ c ∧ c ≤ 57) then let (body, rest) := scanIdentBody cs; (c :: body, rest)"⟩]
    witnesses := [digitBinder]
    expected := "Lex.scanIdentBody_sound / scanIdentBody_complete / identifier_complete (per-token soundness and completeness; lex_correct is soundness only)" },
  { id := "R2-ssa-self-add-refused", stage := "SSA", intent := "the SSA producer refuses a residual add of a value to itself"
    patches := [⟨ssaLowering, "        let (rhsLoads, sRhs, nr2) ← lowerRead (operandSite 1) afterLhs mRhs nr1\n",
      "        let (rhsLoads, sRhs, nr2) ← lowerRead (operandSite 1) afterLhs mRhs nr1\n        if (match sLhs, sRhs with | .value a, .value b => a.id == b.id | _, _ => false) then throw invalidMemoryRule\n"⟩]
    witnesses := [selfAdd, residualTrap]
    expected := "nothing proved (no acceptance theorem); no row adds a local to itself" },
  { id := "R3-ssa-budget-cut", stage := "driver", intent := "the default SSA work budget loses two zeros"
    patches := [⟨"Concrete/Driver/Registry.lean", "def productionSSAWork : Nat := 64000000", "def productionSSAWork : Nat := 640000"⟩]
    witnesses := [chain, lets, manyAdds]
    expected := "fixtures pinning the default; the lcb_value_limit row if its work exceeds the cut" }
]

/-! ## Processes and files -/

structure Run where
  code : UInt32
  out : String

def sh (cwd : FilePath) (script : String) : IO Run := do
  let o ← IO.Process.output {
    cmd := "bash", args := #["-c", script ++ " 2>&1"], cwd := some cwd,
    env := #[("LEAN_NUM_THREADS", some "4")] }
  return ⟨o.exitCode, o.stdout ++ o.stderr⟩

def quote (s : String) : String := "'" ++ s.replace "'" "'\\''" ++ "'"

/-- Wall-clock bounds, in seconds, for the seal, the library build, the registered rows and the
CLI build of one mutant. `timeout` exits 124 when it stops a step (137 after the kill grace). -/
def limits : Nat × Nat × Nat × Nat := (300, 2700, 2700, 1200)

/-- The theorem build: the modules stating the headline theorems (the registered route's
refinement `Slice0EndToEnd.registered_refines`, the CLI's `Driver.run_refines`, the native links
of `Chain.NativeLinks`), the narrow emitter's `Concrete.Stages` and the CLI. The default targets
add the kernel-evaluated fixtures (`Concrete.Certificate`, `ConcreteChecks`), which pin outputs
of particular programs rather than prove a property of every program. The theorem build runs
first for every mutant; when it passes, the mutant goes on to the default build, the rows and the
witnesses even if the fixtures fail, so the verdict says whether anything beyond them stops it. -/
def theoremTargets : String :=
  "Concrete.Stages Concrete.Slice0EndToEnd Concrete.Driver.Refines Concrete.Chain.NativeLinks concrete"

def bounded (secs : Nat) (script : String) : String := s!"timeout -k 60 {secs} {script}"

def timedOut (r : Run) : Bool := r.code == 124 || r.code == 137

def occurrences (text pattern : String) : Nat :=
  if pattern.isEmpty then 0 else (text.length - (text.replace pattern "").length) / pattern.length

def lines (s : String) : List String := s.splitOn "\n"

def firstLine (s : String) : String := (lines s).headD ""

def tailLines (n : Nat) (s : String) : String :=
  let ls := (lines s).filter (!·.isEmpty)
  "\n".intercalate (ls.drop (ls.length - n))

def clip (n : Nat) (s : String) : String := if s.length ≤ n then s else (s.take n).toString ++ "…"

/-- The declaration header above line `line` of `text`, for an error location. -/
def enclosing (text : String) (line : Nat) : String :=
  let keywords := ["theorem ", "lemma ", "example", "def ", "abbrev ", "instance", "structure ",
    "inductive ", "#guard", "private theorem ", "private def ", "private lemma ",
    "protected theorem ", "protected def ", "noncomputable def ", "@["]
  let before := ((lines text).take line).reverse
  match before.find? (fun l => keywords.any (l.startsWith ·)) with
  | some l => clip 110 l
  | none => "?"

/-! ## One mutant in one scratch worktree -/

structure Verdict where
  id : String
  sealCheck : String
  build : String
  failing : List String
  errors : List String
  rows : String
  witness : String
  verdict : String

def witnessPath (name : String) : String := s!"tests/wrong_compiler/{name}.con"

/-- The manifest of the witness pass: `tests/manifest.tsv` with the mutant's witness rows inserted
right after the header line, so they run before any registered row can stop `tests.sh`. -/
def witnessManifest : String := "tests/manifest-wrong-compiler.tsv"

/-- The files of the checkout at `root` that the mutant changes, with their mutated text, or the
first patch whose site does not occur exactly once (after the earlier patches) or changes nothing. -/
def patched (root : FilePath) (m : Mutant) : IO (Except String (List (String × String))) := do
  let mut files : List (String × String) := []
  for p in m.patches do
    let text ← match files.lookup p.file with
      | some text => pure text
      | none => IO.FS.readFile (root / p.file)
    let n := occurrences text p.old
    if n != 1 || p.old == p.new then
      return .error s!"{n} sites of the mutation `{clip 60 p.old}` in {p.file}"
    files := (p.file, text.replace p.old p.new) :: files.filter (·.1 != p.file)
  return .ok files

/-- Apply the mutant's patches to the worktree `slot`. -/
def applyPatches (slot : FilePath) (m : Mutant) : IO Unit := do
  match ← patched slot m with
  | .ok files => for (file, text) in files do IO.FS.writeFile (slot / file) text
  | .error why => throw (IO.userError s!"{m.id}: {why}")

/-- Write the mutant's witness sources and the witness manifest. This runs after the registered
rows, which therefore see the checkout's own `tests/` unchanged. -/
def writeWitnesses (slot : FilePath) (m : Mutant) : IO Unit := do
  IO.FS.createDirAll (slot / "tests/wrong_compiler")
  let mut extra := ""
  for w in m.witnesses do
    match w with
    | .cli name source _ => IO.FS.writeFile (slot / witnessPath name) source
    | .row name source expect =>
      IO.FS.writeFile (slot / witnessPath name) source
      extra := extra ++ s!"wc_{name}\tcon:{witnessPath name}\t{expect}\tslice0\n"
  let header := "id\tprogram\texpect\tslice\n"
  match (← IO.FS.readFile (slot / "tests/manifest.tsv")).splitOn header with
  | [before, after] => IO.FS.writeFile (slot / witnessManifest) (before ++ header ++ extra ++ after)
  | _ => throw (IO.userError "tests/manifest.tsv does not have exactly one header line")

/-- Whether a diagnostic line starts with a public code (`CORE-CHECK: …`, `TOOL-FAILURE: …`). -/
def coded (line : String) : Bool :=
  match line.splitOn ": " with
  | code :: _ :: _ => !code.isEmpty && code.all fun c => c.isUpper || c.isDigit || c == '-'
  | _ => false

/-- The `concrete build` observation of one witness on both backends (`lcb exit S stderr N; llvm
exit S stderr N`). A failed build is `refused CODE: DIAGNOSTIC` when it exits with one of the
CLI's refusal classes (`Refusal.exitCode`: 1 to 4) and a coded diagnostic, and `crashed CODE: …`
otherwise. `none`: the build or a run exceeded its bound. A program may itself exit 124 or 137, so
a run's timeout is read from `timeout --verbose`'s own report (on the runner's stream, apart from
the program's redirected stderr), not from the status. -/
def observeCli (slot : FilePath) (name : String) (secs : Nat) : IO (Option String) := do
  let out := s!"wc-out/{name}"
  let built ← sh slot s!"rm -rf {out} && mkdir -p wc-out && {bounded secs s!".lake/build/bin/concrete build {witnessPath name} -o {out}"}"
  if timedOut built then return none
  if built.code != 0 then
    let diagnostic := ((lines built.out).filter fun l =>
      !l.startsWith "language-rules" && !l.trimAscii.isEmpty).headD ""
    let diagnostic := diagnostic.trimAscii.toString
    if [1, 2, 3, 4].contains built.code.toNat && coded diagnostic then
      return some s!"refused {built.code}: {diagnostic}"
    return some s!"crashed {built.code}: {clip 200 (tailLines 1 built.out)}"
  let mut parts := []
  for backend in ["lcb", "llvm"] do
    let r ← sh slot (s!"timeout --verbose -k 5 10 bash -c 'exec \"$1\" 2>\"$2\" >/dev/null' _ {out}/{backend}.exe {out}/{backend}.stderr; " ++
      s!"echo \"status $?\"; echo \"bytes $(wc -c <{out}/{backend}.stderr)\"")
    if (r.out.splitOn "timeout: sending signal").length > 1 then return none
    match (lines r.out).filter (fun l => l.startsWith "status " || l.startsWith "bytes ") with
    | [code, bytes] =>
      parts := parts ++ [s!"{backend} exit {(code.drop 7).trimAscii} stderr {(bytes.drop 6).trimAscii}"]
    | _ => throw (IO.userError s!"{name} [{backend}]: no status and stderr size observed: {clip 200 r.out}")
  return some ("; ".intercalate parts)

/-- The `x86_64-linux`-style target of the host, as `slice0_common.sh` selects it. -/
def hostTarget (slot : FilePath) : IO String := do
  let r ← sh slot "uname -s; uname -m"
  match (lines r.out).map (·.trimAscii.toString) with
  | "Linux" :: "x86_64" :: _ => pure "x86_64-linux"
  | "Linux" :: "aarch64" :: _ => pure "aarch64-linux"
  | "Darwin" :: "arm64" :: _ => pure "aarch64-macos"
  | _ => throw (IO.userError s!"unsupported host {r.out}")

/-- The witness rows through the narrow registered emitter (`slice0_bir.lean`, which imports
`Concrete.Stages`, not the fixtures), as `tests.sh` runs a `con:` row's emit step. Used when
`tests.sh rows` cannot run because the fixtures of the library `Concrete` fail to build. This
is the emit step only (the BIR and Memory oracles against the row's expectation); the native
step of `tests.sh` does not run. Each entry is a row whose emit does not succeed; `none`: a step
exceeded its bound. -/
def emitterRows (slot : FilePath) (m : Mutant) : IO (Option (List String)) := do
  let rows := m.witnesses.filterMap fun | .row n src e => some (n, src, e) | .cli .. => none
  if rows.isEmpty then return some []
  let dir := "wc-out/emitter"
  let elaborate ← sh slot (bounded 900 (s!"mkdir -p {dir} && cp scripts/checks/compiler/slice0_bir.lean {dir}/Emitter.lean && " ++
    s!"echo 'import Emitter' >{dir}/Run.lean && lake env lean -DwarningAsError=true --root={dir} -o {dir}/Emitter.olean {dir}/Emitter.lean"))
  if timedOut elaborate then return none
  if elaborate.code != 0 then
    throw (IO.userError s!"the narrow emitter does not elaborate: {clip 200 (tailLines 1 elaborate.out)}")
  let target ← hostTarget slot
  let mut failures := []
  for (name, _, expect) in rows do
    let path := witnessPath name
    let r ← sh slot (bounded 300 (s!"lake env bash -c 'LEAN_PATH=\"$1:$LEAN_PATH\" exec lean --run \"$1/Run.lean\" \"$\{@:2}\"' _ {dir} " ++
      s!"source {path} {path} wc-out/row-{name} {target} {expect}"))
    if timedOut r then return none
    if r.code != 0 then
      failures := failures ++ [s!"emitter {name}: {clip 200 (tailLines 1 r.out)}"]
  return some failures

/-- What a witness difference or a registered row's failure shows the compiler doing to a
program the pristine compiler accepts. -/
inductive Effect where
  /-- A different observation of a built program, or a different verdict on a program the
  pristine compiler refuses (accepting it, or refusing it differently). -/
  | miscompiles
  /-- A refusal at compile time, by the compiler or one of its run-time checks. -/
  | refuses
  /-- A build that fails without one of the CLI's refusal classes and a coded diagnostic. -/
  | crashes
  deriving BEq

/-- A failure line of `tests.sh` (or of the narrow emitter) that is a refusal to build an accepted
row: the emitter's refusal reports (`slice0_bir.lean`: `unchecked route: …`, `unexpected refusal`,
`compiler failure`, `… route refused`) and a failed native build (`slice0: … build failed`).
Every other failure line is an observation that differs from the row's expectation. -/
def refusalLine (line : String) : Bool :=
  ["unchecked route: ", "unexpected refusal", "compiler failure", " route refused", "build failed"].any
    fun marker => (line.splitOn marker).length > 1

/-- The effect of a CLI witness's difference: the pristine observation is `expected`. -/
def cliEffect (observed expected : String) : Effect :=
  if observed.startsWith "crashed" then .crashes
  else if observed.startsWith "refused" && !expected.startsWith "refused" then .refuses
  else .miscompiles

/-- What refused: the validator a `stage validation failed` refusal names, or the public code. -/
def refusalReason (text : String) : String :=
  match text.splitOn "stage validation failed: " with
  | _ :: rest :: _ => s!"validator {((rest.splitOn " ").headD rest).replace ")" ""}"
  | _ =>
    match ["TOOL-FAILURE", "BACKEND-LIMIT", "BACKEND-PROFILE", "INTERNAL", "CORE-CHECK", "SYNTAX"].find?
        (fun code => (text.splitOn code).length > 1) with
    | some code => code
    | none => if (text.splitOn "build failed").length > 1 then "native build failed" else "unclassified"

/-- One build error: its text, its enclosing declaration and its kind (`theorem`, `example`,
`lint` or `other`). A linter's error (`This simp argument is unused`, `linter.…`) only says that
a proof script changed shape, so it never counts as a theorem's. -/
structure BuildError where
  text : String
  decl : String
  kind : String

def parseBuild (slot : FilePath) (log : String) : IO (List String × List BuildError) := do
  let failing := (lines log).filterMap fun l =>
    if l.startsWith "✖" then
      match l.splitOn "Building " with
      | [_, rest] => some ((rest.splitOn " ").headD rest)
      | _ => some (clip 80 l)
    else none
  let mut errors := []
  for l in lines log do
    if l.startsWith "error: " && !l.startsWith "error: build failed" then
      let body := (l.drop 7).toString
      let body := if body.startsWith "././" then (body.dropWhile (fun c => c == '.' || c == '/')).toString else body
      let errorLine : Option (String × Nat) := match body.splitOn ":" with
        | file :: line :: _ => line.toNat?.map (file, ·)
        | _ => none
      let decl ← match errorLine with
        | some (file, n) =>
          if ← (slot / file).pathExists then
            pure (enclosing (← IO.FS.readFile (slot / file)) n)
          else pure "?"
        | none => pure "-"
      let lint := (body.splitOn "This simp argument is unused").length > 1 || (body.splitOn "linter.").length > 1
      let kind :=
        if lint then "lint"
        else if (decl.splitOn "theorem ").length > 1 || (decl.splitOn "lemma ").length > 1 then "theorem"
        else if decl.startsWith "example" || decl.startsWith "#guard" then "example"
        else "other"
      errors := errors ++ [{ text := body, decl, kind }]
  return (failing.eraseDups, errors)

/-- The verdict of a failing theorem build: a kill by a theorem only when some error that is not
a linter's lies in a theorem or lemma. The theorem build also elaborates the `example`s and
definitions of those modules, so the other cases are named apart. -/
def buildKill (sealOk : Bool) (errors : List BuildError) : String :=
  let prefix_ := if sealOk then "killed: build" else "killed: seal + build"
  if errors.any (·.kind == "theorem") then prefix_
  else if !errors.isEmpty && errors.all (fun e => e.kind == "example" || e.kind == "lint") then
    s!"{prefix_} (examples only, no theorem)"
  else s!"{prefix_} (no theorem error: check by hand)"

/-- The failure lines of a `tests.sh` log: `FAIL …` and `slice0: … failed` lines, and, when it
stopped before its summary without one, its last line (an emitter's report that stops `tests.sh`). -/
def rowFailures (out : String) : List String :=
  let marked := (lines out).filter fun l =>
    l.startsWith "FAIL " || (l.startsWith "slice0: " && (l.splitOn "failed").length > 1)
  let finished := (out.splitOn "\ntests: ").length > 1
  let last := tailLines 1 out
  if finished || last.isEmpty || marked.contains last then marked else marked ++ [last]

def runMutant (base slot out : FilePath) (m : Mutant) : IO Verdict := do
  let logs := out / m.id
  IO.FS.createDirAll logs
  let reset ← sh slot s!"git reset -q --hard HEAD && git clean -fdxq -e .lake && rsync -a --delete --exclude /wrong-compiler {quote (base / ".lake").toString}/ .lake/"
  if reset.code != 0 then throw (IO.userError s!"{m.id}: reset failed\n{reset.out}")
  applyPatches slot m
  let (sealLimit, buildLimit, rowsLimit, cliLimit) := limits
  let incomplete (step : String) (secs : Nat) : Verdict :=
    { id := m.id, sealCheck := "?", build := "?", failing := [], errors := [], rows := "?",
      witness := "?", verdict := s!"INCOMPLETE: {step} exceeded {secs} s" }
  let sealRun ← sh slot (bounded sealLimit "bash scripts/checks/stage_interfaces.sh")
  IO.FS.writeFile (logs / "seal.log") sealRun.out
  if timedOut sealRun then return incomplete "seal" sealLimit
  let sealOk := sealRun.code == 0
  -- The theorem build runs first, for every mutant: a kill is attributed to a theorem only when
  -- the modules of the headline theorems themselves stop building, at a theorem.
  let theorems ← sh slot (bounded buildLimit s!"lake build {theoremTargets}")
  IO.FS.writeFile (logs / "theorem-build.log") theorems.out
  if timedOut theorems then return incomplete "theorem build" buildLimit
  let theoremOk := theorems.code == 0
  -- The default targets add the fixtures; they run only when the theorems build.
  let build ← if theoremOk then sh slot (bounded buildLimit "lake build") else pure theorems
  IO.FS.writeFile (logs / "build.log") build.out
  if timedOut build then return incomplete "lake build" buildLimit
  let (failing, errors) ← parseBuild slot build.out
  let buildOk := build.code == 0
  let errorTexts := (errors.take 6).map fun e => s!"{clip 160 e.text} [in: {e.decl}]"
  let verdictOf (rows witness verdict : String) : Verdict :=
    { id := m.id, sealCheck := if sealOk then "pass" else "FAIL"
      build := if buildOk then "pass"
        else s!"FAIL ({failing.length} modules; theorem build {if theoremOk then "passes" else "fails"})"
      failing, errors := errorTexts, rows, witness, verdict }
  if !theoremOk then
    IO.FS.writeFile (logs / "witness.log") "not run"
    let verdict := if m.id == "pristine" then "CONTROL FAILED" else buildKill sealOk errors
    return verdictOf "not run (the theorem build fails)" "not run" verdict
  -- The registered rows, on the checkout's own manifest and `tests/`.
  let registered ← sh slot (bounded rowsLimit "bash scripts/checks/compiler/tests.sh rows")
  IO.FS.writeFile (logs / "rows.log") registered.out
  if timedOut registered then return incomplete "tests.sh rows" rowsLimit
  -- `tests.sh` builds the library `Concrete` first, which holds the `Concrete.Certificate`
  -- fixtures: when they fail, no row runs, so the rows neither pass nor stop the mutant.
  let rowsRunnable := (registered.out.splitOn "slice0: lake build Concrete failed").length == 1
  let registeredFails := if rowsRunnable then rowFailures registered.out else []
  if rowsRunnable && registered.code != 0 && registeredFails.isEmpty then
    return verdictOf s!"exit {registered.code} with no failing row" "not run"
      s!"HARNESS ERROR: tests.sh rows exited {registered.code} with no failing row"
  -- A registered row the mutant refuses to build is that effect, not a check that stops it.
  let rowRefusals := registeredFails.filter refusalLine
  let rowChecks := registeredFails.filter (!refusalLine ·)
  let rowsVerdict :=
    if !rowsRunnable then "not run (tests.sh builds the library Concrete, whose fixtures fail)"
    else if registered.code == 0 then "pass"
    else s!"FAIL: {clip 200 (registeredFails.headD "")} (+{registeredFails.length - 1} more)"
  -- The witnesses, after the registered rows.
  writeWitnesses slot m
  let mut effects : List (Effect × String) := rowRefusals.map fun l => (.refuses, s!"registered row: {clip 200 l}")
  let mut unobserved : List String := []
  let rowWitnesses := m.witnesses.filterMap fun | .row n .. => some n | .cli .. => none
  if !rowWitnesses.isEmpty then
    if rowsRunnable then
      let pass ← sh slot (bounded rowsLimit
        s!"env CONCRETE_TEST_MANIFEST={witnessManifest} CONCRETE_TEST_MANIFEST_SKIP_CONTROLS=1 bash scripts/checks/compiler/tests.sh rows")
      IO.FS.writeFile (logs / "witness-rows.log") pass.out
      if timedOut pass then return incomplete "tests.sh rows (witness pass)" rowsLimit
      unless (pass.out.splitOn "wc_").length > 1 || (pass.out.splitOn "tests/wrong_compiler/").length > 1 do
        return verdictOf rowsVerdict "not run"
          s!"HARNESS ERROR: the witness pass printed no witness row (exit {pass.code}): {clip 200 (tailLines 1 pass.out)}"
      for name in rowWitnesses do
        let mine := (lines pass.out).filter fun l =>
          [s!"wc_{name} [", s!"wc_{name}:", witnessPath name].any fun marker => (l.splitOn marker).length > 1
        match mine.filter (!·.startsWith "ok ") with
        | bad :: _ =>
          effects := effects ++ [(if refusalLine bad then .refuses else .miscompiles, s!"row {name}: {clip 200 bad}")]
        | [] => if mine.length < 2 then unobserved := unobserved ++ [name]
    else
      match ← emitterRows slot m with
      | none => return incomplete "the narrow emitter" 900
      | some failures =>
        effects := effects ++ failures.map fun l => (if refusalLine l then .refuses else .miscompiles, l)
  let cli ← sh slot (bounded cliLimit "lake build concrete")
  if timedOut cli then return incomplete "lake build concrete" cliLimit
  if cli.code != 0 then throw (IO.userError s!"{m.id}: the CLI does not build\n{tailLines 20 cli.out}")
  for w in m.witnesses do
    if let .cli name _ expected := w then
      let some observed ← observeCli slot name cliLimit | return incomplete s!"concrete build {name}" cliLimit
      if observed != expected then
        effects := effects ++ [(cliEffect observed expected, s!"{name}: {observed} (pristine: {expected})")]
  let witnessText :=
    if effects.isEmpty && unobserved.isEmpty then "same"
    else "; ".intercalate (effects.map (·.2) ++ unobserved.map (s!"row {·}: unobserved"))
  IO.FS.writeFile (logs / "witness.log") witnessText
  let stops := (if sealOk then [] else ["seal"]) ++ (if buildOk then [] else ["fixtures"]) ++
    (if rowChecks.isEmpty then [] else ["rows"])
  let named (kind : Effect) := effects.filter (·.1 == kind)
  let reasons := (((named .refuses) ++ (named .crashes)).map (refusalReason ·.2)).eraseDups
  let others := if stops.isEmpty then "; no registered check fails" else s!"; also failing: {", ".intercalate stops}"
  let verdict :=
    if m.id == "pristine" then
      if sealOk && buildOk && registered.code == 0 && effects.isEmpty && unobserved.isEmpty then "control ok"
      else "CONTROL FAILED"
    else if !(named .miscompiles).isEmpty then
      if stops.isEmpty then "SURVIVOR: miscompiles" else s!"killed: {" + ".intercalate stops} (witness: miscompiles)"
    -- Refusing (or crashing on) a program the pristine compiler accepts is reported as such,
    -- never as a kill: the checks that also fail are named after it.
    else if !(named .crashes).isEmpty then s!"CRASHES ({", ".intercalate reasons}){others}"
    else if !(named .refuses).isEmpty then s!"REFUSES A VALID PROGRAM ({", ".intercalate reasons}){others}"
    else if !unobserved.isEmpty then s!"INCOMPLETE: witness rows unobserved ({", ".intercalate unobserved})"
    else if stops.isEmpty then "not stopped (no witness change)"
    else s!"killed: {" + ".intercalate stops} (no witness change)"
  let verdict := match m.control with
    | some (required, evidence) =>
      if verdict.startsWith required && (witnessText.splitOn evidence).length > 1 then verdict
      else s!"CONTROL FAILED: {verdict}"
    | none => verdict
  return verdictOf rowsVerdict witnessText verdict

def tsvField (s : String) : String := (s.replace "\t" " ").replace "\n" " | "

/-- The commit and tree a run measures (`HEAD` of the checkout). -/
structure Revision where
  commit : String
  tree : String

def resultsHeader : String :=
  "id\tverdict\tcommit\ttree\tseal\tbuild\tfailing modules\tfirst errors [enclosing declaration]\trows\twitness\n"

def tsvRow (rev : Revision) (v : Verdict) : String :=
  "\t".intercalate ([v.id, v.verdict, rev.commit, rev.tree, v.sealCheck, v.build, ", ".intercalate v.failing,
    " || ".intercalate v.errors, v.rows, v.witness].map tsvField) ++ "\n"

/-! ## Driver -/

def check (base : FilePath) : IO UInt32 := do
  let mut bad := 0
  for m in mutants do
    if m.patches.isEmpty then continue
    match ← patched base m with
    | .error why => IO.eprintln s!"{m.id}: {why}"; bad := bad + 1
    | .ok _ => IO.println s!"ok   {m.id}: one site each in {", ".intercalate (m.patches.map (·.file))}"
  let ids := mutants.map (·.id)
  unless ids.eraseDups.length == ids.length do
    IO.eprintln "two mutants share an id"; bad := bad + 1
  let controls := (mutants.filter (·.control.isSome)).length
  IO.println s!"{mutants.length - 1 - controls} mutants, {controls} controls and the pristine control"
  return if bad == 0 then 0 else 1

/-- A scratch worktree of the checkout at `rev`, created once and reused. -/
def worktree (base slot : FilePath) (rev : String) : IO Unit := do
  unless ← slot.pathExists do
    let r ← sh base s!"git worktree add -q --detach {quote slot.toString} {rev}"
    if r.code != 0 then throw (IO.userError s!"git worktree add failed\n{r.out}")
  let r ← sh slot s!"git checkout -q -f --detach {rev}"
  if r.code != 0 then throw (IO.userError s!"checkout of {rev} failed\n{r.out}")

partial def worker (rev : Revision) (base slot out : FilePath) (queue : IO.Ref (List Mutant))
    (results : IO.Ref (List Verdict)) : IO Unit := do
  let next ← queue.modifyGet fun q => (q.head?, q.drop 1)
  let some m := next | return
  IO.println s!"start {m.id} in {slot}"
  let v ← try runMutant base slot out m catch e =>
    pure { id := m.id, sealCheck := "?", build := "?", failing := [], errors := [toString e], rows := "?",
           witness := "?", verdict := "HARNESS ERROR" }
  IO.println s!"done  {m.id}: {v.verdict}"
  IO.FS.withFile (out / "results.tsv") .append fun h => h.putStr (tsvRow rev v)
  results.modify (· ++ [v])
  worker rev base slot out queue results

def main (args : List String) : IO UInt32 := do
  let base ← IO.currentDir
  match args with
  | ["--check"] => check base
  | ["--list"] =>
    for m in mutants do
      IO.println s!"{m.id}\t{m.stage}\t{", ".intercalate (m.patches.map (·.file))}\t{m.intent}\t{m.expected}"
    return 0
  | _ =>
    let rec options (jobs : Nat) (dir : FilePath) (resume : Bool) :
        List String → Except String (Nat × FilePath × Bool × List String)
      | "--jobs" :: n :: rest => match n.toNat? with
        | some k => if 1 ≤ k ∧ k ≤ 2 then options k dir resume rest else .error "--jobs is 1 or 2"
        | none => .error "--jobs takes a number"
      | "--out" :: d :: rest => options jobs d resume rest
      | "--resume" :: rest => options jobs dir true rest
      | ids => .ok (jobs, dir, resume, ids)
    let (jobs, dir, resume, ids) ← IO.ofExcept (options 2 (base / ".lake/wrong-compiler") false args)
    if (← check base) != 0 then return 2
    let unknown := ids.filter fun i => !(mutants.any (·.id == i))
    unless unknown.isEmpty do
      IO.eprintln s!"unknown mutants: {unknown}"; return 2
    let git (args : String) : IO String := do
      let r ← sh base s!"git {args}"
      if r.code != 0 then throw (IO.userError s!"git {args} failed\n{r.out}")
      return r.out.trimAscii.toString
    let dirty ← sh base "git diff --quiet HEAD --"
    if dirty.code != 0 then
      IO.eprintln "a tracked file differs from HEAD: commit it first (the worktrees measure HEAD)"
      return 2
    let rev : Revision := ⟨← git "rev-parse HEAD", ← git "rev-parse HEAD^{tree}"⟩
    let out := dir / "results"
    IO.FS.createDirAll out
    let table := out / "results.tsv"
    let previous ← if ← table.pathExists then
        match (← IO.FS.readFile table).splitOn "\n" with
        | first :: rest =>
          unless first ++ "\n" == resultsHeader do
            throw (IO.userError s!"{table} has another header; move it away first")
          pure (rest.filter (!·.isEmpty))
        | [] => pure []
      else
        IO.FS.writeFile table resultsHeader
        pure []
    -- `--resume`: the latest row of each mutant, whatever its verdict, decides; the mutant is
    -- skipped only if that row is final and was measured at this tree.
    let rowFields (l : String) : IO (String × String × String) := match l.splitOn "\t" with
      | id :: verdict :: _ :: tree :: _ => pure (id, verdict, tree)
      | _ => throw (IO.userError s!"{table}: malformed row: {clip 80 l}")
    let rows ← previous.mapM rowFields
    let final (verdict : String) : Bool := !verdict.startsWith "INCOMPLETE" &&
      !verdict.startsWith "HARNESS ERROR" && !verdict.startsWith "CONTROL FAILED"
    let keptIds := if !resume then [] else (mutants.map (·.id)).filter fun id =>
      match (rows.filter (·.1 == id)).getLast? with
      | some (_, verdict, tree) => tree == rev.tree && final verdict
      | none => false
    -- The pristine control runs first and alone; the other controls run before the mutants, so
    -- a broken runner shows early.
    let chosen := mutants.filter fun m =>
      m.id != "pristine" && (ids.isEmpty || ids.contains m.id) && !keptIds.contains m.id
    let chosen := chosen.filter (·.control.isSome) ++ chosen.filter (·.control.isNone)
    let slots := (List.range jobs).map fun k => dir / s!"slot{k + 1}"
    for slot in slots do worktree base slot rev.commit
    let results ← IO.mkRef ([] : List Verdict)
    unless keptIds.contains "pristine" do
      let control ← IO.mkRef (mutants.filter (·.id == "pristine"))
      worker rev base (slots.headD (dir / "slot1")) out control results
      let some pristine := (← results.get).head? | return 2
      if pristine.verdict != "control ok" then
        IO.eprintln s!"the pristine control failed: {pristine.build} {pristine.rows} {pristine.witness}"
        return 2
    let queue ← IO.mkRef chosen
    let tasks ← slots.mapM fun slot => IO.asTask (worker rev base slot out queue results) .dedicated
    for t in tasks do
      match ← IO.wait t with
      | .ok () => pure ()
      | .error e => throw e
    let all ← results.get
    let isControl (v : Verdict) : Bool := mutants.any fun m => m.id == v.id && m.control.isSome
    let survivors := all.filter fun v => v.verdict.startsWith "SURVIVOR" && !isControl v
    let failedControls := all.filter (·.verdict.startsWith "CONTROL FAILED")
    for v in failedControls do IO.eprintln s!"control {v.id}: {v.verdict}"
    let refusals := all.filter fun v =>
      (v.verdict.startsWith "REFUSES" || v.verdict.startsWith "CRASHES") && !isControl v
    IO.println s!"{all.length} run now, {keptIds.length} kept at tree {rev.tree}: {survivors.length} new survivors ({", ".intercalate (survivors.map (·.id))}), {refusals.length} refuse a valid program ({", ".intercalate (refusals.map (·.id))}); results in {out / "results.tsv"}"
    return if all.any (fun v => v.verdict.startsWith "HARNESS ERROR" || v.verdict.startsWith "INCOMPLETE" ||
      v.verdict.startsWith "CONTROL FAILED") then 2 else 0

end WrongCompiler

def main (args : List String) : IO UInt32 := WrongCompiler.main args
