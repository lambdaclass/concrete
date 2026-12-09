/-!
# Wrong-compiler catalogue for slice 0 (owner, 2026-12-09)

Each mutant is one small, plausible miscompilation: one exact source site of the compiler (or of
its pinned LCB dependency) replaced by another. The runner applies one mutant at a time in a
scratch worktree of the revision under test, then records what stops it:

1. the seal (`scripts/checks/stage_interfaces.sh`), which pins 22 interface files byte for byte;
2. `lake build` of the default targets: the compiler's theorems and the kernel-evaluated fixtures
   of `Concrete.Certificate` and `ConcreteChecks` (a failing module and the declaration enclosing
   each reported error). If it fails, the theorem build (`theoremTargets`, without the fixtures)
   runs; a mutant that passes it goes on to steps 3 and 4, and its verdict names `fixtures` among
   the checks that stop it (`killed: build` means the theorem build itself fails);
3. `scripts/checks/compiler/tests.sh rows`: every row of `tests/manifest.tsv` through the
   registered emitter and both native backends, the CLI cases and the dual-route harness, with
   the mutant's witness rows appended after the registered rows;
4. the mutant's CLI witnesses: `concrete build` on a witness source, both backends, compared with
   the observation the pristine compiler gives.

A mutant whose library builds, that passes the seal and every registered row, and whose witness
observation differs from the pristine one is a survivor: a finding that the theorems are too weak.
A mutant stopped only by the seal or the fixtures is reported as such: those checks pin bytes and
outputs of particular programs, so the theorems themselves admit it.
The `pristine` entry is the positive control: no change, and every step above must pass.

Usage, from the repository root inside `nix develop`, after `lake build` and `lake build concrete`:

    lake env lean --run scripts/checks/compiler/wrong_compiler.lean --check
    lake env lean --run scripts/checks/compiler/wrong_compiler.lean --list
    lake env lean --run scripts/checks/compiler/wrong_compiler.lean [--jobs N] [--out DIR] [--resume] [ID...]

`--check` confirms, without building, that every mutant's site occurs exactly once at the
checkout. A run keeps two scratch worktrees under `DIR` (default `.lake/wrong-compiler`, excluded
from the copy of `.lake`), resets each from the checkout's `HEAD` and its `.lake` before every
mutant, and writes the logs and `results.tsv` under `DIR/results`. Every step is bounded
(`timeout`, see `limits`); a step that times out makes the verdict `INCOMPLETE`, never a kill or a
pass. `--resume` keeps the rows of an existing `results.tsv` whose verdict is final (not
`INCOMPLETE` or `HARNESS ERROR`), reruns the rest, and reruns the pristine control only if no
`control ok` row is kept; it is meant for an interrupted run at the same compiler sources.
`--jobs` (default 2, at most 2 under CLAUDE.md's limit on concurrent heavy runs) is the number of
mutants built at once. Every Lean process runs with `LEAN_NUM_THREADS=4`. The results table and its reading are in
`docs/slice0/WRONG_COMPILER.md`.
-/

open System

namespace WrongCompiler

/-- A program the mutant should change, run as a `concrete build` witness or as an extra row of
`tests/manifest.tsv` (the registered rows run first; a witness row never decides a kill). -/
inductive Witness where
  /-- `concrete build` of `source`, both backends; `expected` is the pristine observation. -/
  | cli (name source expected : String)
  /-- A manifest row `wc_NAME con:tests/wrong_compiler/NAME.con EXPECT slice0`. -/
  | row (name source expect : String)

structure Mutant where
  id : String
  stage : String
  intent : String
  file : String
  old : String
  new : String
  witnesses : List Witness := []
  /-- The theorem or check the catalogue expected to stop the mutant (the verdict is measured). -/
  expected : String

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

/-- The same shape without overflow: 200 + 55 on the unchecked route exits 255. -/
def residualFits : Witness :=
  .row "residual_fits" "fn main() -> u8 {\n    let a: u8 = 200;\n    return a + 55;\n}\n" "exit 255 -"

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

def mutants : List Mutant := [
  { id := "pristine", stage := "control", intent := "no change: every step must pass"
    file := lex, old := "", new := "", witnesses := [lit255, leadingZero, unreachable, chain, lets,
      residualTrap, residualFits]
    expected := "nothing (positive control)" },
  -- Front end
  { id := "F1-lit-255-as-254", stage := "front end", intent := "the literal 255 is scanned as 254"
    file := lex
    old := "          positionalValue radix digits, typeSuffix, suffixOut.2⟩)"
    new := "          (if positionalValue radix digits = 255 then 254 else positionalValue radix digits), typeSuffix, suffixOut.2⟩)"
    witnesses := [lit255]
    expected := "Lex.lex_correct / registered_refines (Lexes); the legal_binder_trap row" },
  { id := "F2-leading-zero-accepted", stage := "front end", intent := "the decimal leading-zero refusal is dropped"
    file := lex
    old := "    if DigitsAccepted radix digits then\n      match decodeSuffix suffixOut.1 with"
    new := "    if True then\n      match decodeSuffix suffixOut.1 with"
    witnesses := [leadingZero]
    expected := "Lex.lex_correct (Lexes needs DigitsAccepted); Lex.lean's leading-zero examples" },
  { id := "F3-unreachable-accepted", stage := "front end", intent := "the unreachable-statement refusal (STMT-14) is dropped"
    file := "ConcreteSpec/StageInterface.lean"
    old := "  | .ret value span :: rest => do\n    let (rhs, s) ← expr scope s value\n    let (ret, s) := rhs.asAtom s\n    if let next :: _ := rest then\n      throw (.surface (.unreachable next.span))\n"
    new := "  | .ret value span :: _ => do\n    let (rhs, s) ← expr scope s value\n    let (ret, s) := rhs.asAtom s\n"
    witnesses := [unreachable]
    expected := "the seal; the source_after_return row" },
  { id := "F4-checked-add-wraps", stage := "front end / lowering", intent := "every addition is marked statically discharged, so checked + wraps"
    file := lowerMIR
    old := "  | _ => ⟨0, .overflow, .residual⟩"
    new := "  | _ => ⟨0, .overflow, .discharged⟩"
    witnesses := [residualTrap]
    expected := "Core→MIR lowering soundness (discharge must be justified); trap rows" },
  { id := "F5-overflow-trap-dropped", stage := "SSA", intent := "the overflow guard branches to the continuation on both arms"
    file := ssaLowering
    old := "          .branch (.value sFlag) ⟨trapId, []⟩ ⟨contId, cont.arguments⟩"
    new := "          .branch (.value sFlag) ⟨contId, cont.arguments⟩ ⟨contId, cont.arguments⟩"
    witnesses := [residualTrap]
    expected := "the SSA renaming validator (run-time refusal); ssaRenaming_refines" },
  -- Lowering
  { id := "L1-let-order-swapped", stage := "lowering", intent := "a binding's instructions are placed after the rest of the block"
    file := lowerMIR
    old := "    pure ⟨head.locals ++ tail.locals, head.insts ++ tail.insts, head.boundary ++ tail.boundary⟩"
    new := "    pure ⟨head.locals ++ tail.locals, tail.insts ++ head.insts, head.boundary ++ tail.boundary⟩"
    witnesses := [lets]
    expected := "Core→MIR lowering soundness; Memory validation" },
  { id := "L2-flag-reuses-result-register", stage := "SSA", intent := "the overflow flag is allocated the result's register"
    file := ssaLowering
    old := "        let sFlag : SSAValue EarlyTy (.scalar .bool) := ⟨nr2 + 1⟩"
    new := "        let sFlag : SSAValue EarlyTy (.scalar .bool) := ⟨nr2⟩"
    witnesses := [residualTrap, residualFits]
    expected := "SSA.checkHandoff (fresh definitions); the renaming validator" },
  { id := "L3-return-wrong-binding", stage := "lowering", intent := "the return reads the previously numbered local"
    file := lowerMIR
    old := "  | .ret a => (.ret (some ⟨byteTy, lowerAtom a⟩), [p.endingOrigin.2])"
    new := "  | .ret a => (.ret (some ⟨byteTy, lowerAtom (match a with | .var x => .var ⟨x.id - 1⟩ | other => other)⟩), [p.endingOrigin.2])"
    witnesses := [chain]
    expected := "Core→MIR lowering soundness" },
  { id := "L4-discharge-misindexed", stage := "lowering", intent := "a binding looks up the next site's discharge"
    file := lowerMIR
    old := "    let head ← lowerBinding discharges freshBase pos origin row.statement"
    new := "    let head ← lowerBinding discharges freshBase (pos + 1) origin row.statement"
    witnesses := [lets]
    expected := "Core→MIR lowering soundness; the emitter's no-trap-site check on admitted sources" },
  { id := "L5-literal-off-by-one", stage := "lowering", intent := "a u8 literal is encoded one too high"
    file := lowerMIR
    old := "  | .lit n => .literal ⟨encodeU8Literal n⟩"
    new := "  | .lit n => .literal ⟨encodeU8Literal (n + 1)⟩"
    witnesses := [chain]
    expected := "Core→MIR lowering soundness" },
  -- SSA and BIR
  { id := "S1-add-operands-swapped", stage := "SSA", intent := "the residual add's operands are swapped (commutative: may be equivalent)"
    file := ssaLowering
    old := "          .located mOrigin (.addWithOverflow t (.reg sDst) (.reg sFlag) sLhs sRhs)"
    new := "          .located mOrigin (.addWithOverflow t (.reg sDst) (.reg sFlag) sRhs sLhs)"
    witnesses := [residualTrap, residualFits]
    expected := "the renaming validator (operand order) or nothing if equivalent" },
  { id := "S2-op-dropped", stage := "SSA", intent := "an ordinary operation (a discharged add) is dropped"
    file := ssaLowering
    old := "        return ⟨loads ++ op :: seg.body, seg.ending, seg.boundaryOrigins,"
    new := "        return ⟨loads ++ (op :: seg.body).tail, seg.ending, seg.boundaryOrigins,"
    witnesses := [chain]
    expected := "SSA.checkHandoff / the renaming validator" },
  { id := "S3-bir-branch-swapped", stage := "BIR", intent := "BIR formation swaps the two arms of every branch"
    file := birBuild
    old := "  | .branch test yes no => .ok (.branch test yes no, sites)"
    new := "  | .branch test yes no => .ok (.branch test no yes, sites)"
    witnesses := [residualTrap, residualFits]
    expected := "BIR.Build.build_registered_sound" },
  { id := "S4-bir-instruction-dropped", stage := "BIR", intent := "BIR formation drops each block's last instruction"
    file := birBuild
    old := "        (acc.push ⟨block.id, block.params, block.body, ending, block.boundaryOrigins⟩) sites'"
    new := "        (acc.push ⟨block.id, block.params, block.body.dropLast, ending, block.boundaryOrigins⟩) sites'"
    witnesses := [chain]
    expected := "BIR.Build.build_registered_sound" },
  { id := "S5-bir-trap-index-off", stage := "BIR", intent := "a trap names the slot after its table entry"
    file := birBuild
    old := "  | .trap kind origin => .ok (.trap ⟨sites.size⟩, sites.push ⟨kind, origin⟩)"
    new := "  | .trap kind origin => .ok (.trap ⟨sites.size + 1⟩, sites.push ⟨kind, origin⟩)"
    witnesses := [residualTrap]
    expected := "BIR.Build.build_registered_sound; trap rows" },
  { id := "S6-ssa-handoff-check-skipped", stage := "evidence", intent := "the SSA handoff validator is not run"
    file := referenceSSA
    old := "  unless Concrete.SSA.checkHandoff (language := EarlyLang slice) ssa do\n    throw (.validationFailed ⟨``SSA.WF, 1⟩ .program)\n"
    new := ""
    witnesses := [chain]
    expected := "ReferenceSSA.buildSSA_validated / buildSSA_sound" },
  { id := "S7-renaming-check-skipped", stage := "evidence", intent := "the SSA renaming validator is not run"
    file := referenceSSA
    old := "  let _ ← (SSARenamingCheck.checkProducerRenaming memory ssa).mapError\n    (fun failure => failure.toStageFailure profile)\n"
    new := ""
    witnesses := [chain]
    expected := "ReferenceSSA.buildSSA_validated (ssaRenaming_refines needs the check)" },
  -- LCB, LLVM and the native path
  { id := "N1-lcb-trap-word-off", stage := "LCB", intent := "the LCB body returns the trap word of the next slot"
    file := emitLCB
    old := "  | .trap slot => .ok (.ret (.literal (trapWord slot.index)))"
    new := "  | .trap slot => .ok (.ret (.literal (trapWord (slot.index + 1))))"
    witnesses := [residualTrap]
    expected := "LCB adapter correctness (emit_correct); trap rows" },
  { id := "N2-runtime-trap-status-133", stage := "runtime", intent := "the LCB runtime exits 133 instead of 134 on a trap"
    file := runtime
    old := "    \"    call $_exit(w 134)\\n    ret 0\\n\""
    new := "    \"    call $_exit(w 133)\\n    ret 0\\n\""
    witnesses := [residualTrap]
    expected := "the seal; trap rows (the runtime is premise P_lcb_runtime_lowering / P_rt)" },
  { id := "N3-trap-message-changed", stage := "LCB", intent := "the emitted runtime's trap line says overfluw"
    file := emitLCB
    old := "    let some diagnostics := bir.sites.toList.mapM (·.diagnosticLine bir.project)"
    new := "    let some diagnostics := bir.sites.toList.mapM (fun site => (site.diagnosticLine bir.project).map (·.replace \"overflow\" \"overfluw\"))"
    witnesses := [residualTrap]
    expected := "the emit contract LCBInput.RuntimeMatches; trap rows" },
  { id := "N4-lcb-frame-8-short", stage := "native (LCB dependency)", intent := "the AMD64 prologue reserves 8 bytes less than the frame"
    file := amd64
    old := "  if frame != 0 then lines := lines ++ [s!\"\\tsubq ${frame}, %rsp\"]"
    new := "  if frame != 0 then lines := lines ++ [s!\"\\tsubq ${frame - 8}, %rsp\"]"
    witnesses := [chain, lets]
    expected := "nothing proved (P_lcb_compatibility); native rows if a slot is clobbered" },
  { id := "N5-runtime-trap-write-dropped", stage := "runtime", intent := "the LCB runtime exits 134 without writing the trap line"
    file := runtime
    old := "    s!\"@t{i}\\n    call $concrete_rt_write_all(l $site{i}, l {message.utf8ByteSize})\\n\" ++"
    new := "    s!\"@t{i}\\n    # {message.utf8ByteSize}\\n\" ++"
    witnesses := [residualTrap]
    expected := "the seal; trap rows (P_lcb_runtime_lowering / P_trap_site)" },
  { id := "N6-lcb-overflow-bound-off", stage := "LCB", intent := "the adapter's overflow compare is against 2^bits + 1"
    file := wordLemmas
    old := "  [wordIns (n + 4) (.compare .unsignedLT .word (.local (n + 1)) (.literal (word (2 ^ t.bits)))),"
    new := "  [wordIns (n + 4) (.compare .unsignedLT .word (.local (n + 1)) (.literal (word (2 ^ t.bits + 1)))),"
    witnesses := [residualTrap]
    expected := "LCB adapter correctness (flag_word); the legal_binder_trap row" },
  { id := "N7-runtime-exit-threshold-255", stage := "runtime", intent := "the LCB runtime treats 255 as a trap word"
    file := runtime
    old := "%ok =w cultw %w, 256"
    new := "%ok =w cultw %w, 255"
    witnesses := [lit255]
    expected := "the seal; the boundary rows" },
  { id := "V1-llvm-return-sext", stage := "LLVM", intent := "the LLVM component sign-extends a u8 return word"
    file := emitLLVM
    old := "      return [.instruction (.convert (.result j) .zext (.integer w, arg') (.integer .u32)),"
    new := "      return [.instruction (.convert (.result j) .sext (.integer w, arg') (.integer .u32)),"
    witnesses := [lit255]
    expected := "nothing proved (P_print); the boundary rows" },
  { id := "V2-llvm-trap-word-off", stage := "LLVM", intent := "the LLVM component returns 257 + slot on a trap"
    file := emitLLVM
    old := "(Int.ofNat (256 + slot.index))"
    new := "(Int.ofNat (257 + slot.index))"
    witnesses := [residualTrap]
    expected := "nothing proved (P_print); trap rows" },
  -- Publication
  { id := "P1-launcher-gets-component", stage := "publication", intent := "the LLVM plan writes the component module as launcher.ll"
    file := "Concrete/Native/Plan.lean"
    old := "    roots := [(\"component.ll\", output.bytesAt .component), (\"launcher.ll\", output.bytesAt .launcher)]\n    steps := ["
    new := "    roots := [(\"component.ll\", output.bytesAt .component), (\"launcher.ll\", output.bytesAt .component)]\n    steps := ["
    witnesses := [chain]
    expected := "the plan's pinned equation; LLVM rows (link failure)" },
  { id := "P2-inventory-digests-inputs", stage := "publication", intent := "the published sha256 inventory hashes each job's inputs under its output names"
    file := "Concrete/Native/Runner.lean"
    old := "  plan.roots ++ trace.records.flatMap fun r => r.step.outputs.zip r.outputs"
    new := "  plan.roots ++ trace.records.flatMap fun r => r.step.outputs.zip r.inputs"
    witnesses := [chain]
    expected := "the dual-route harness (sha256sum -c of the published inventory)" },
  { id := "P3-inventory-validation-or", stage := "publication", intent := "stage inventory validation uses || instead of &&"
    file := "Concrete/Native/Publication.lean"
    old := "  actual.all (·.regular) && expected.mergeSort == (actual.map (·.name)).mergeSort"
    new := "  actual.all (·.regular) || expected.mergeSort == (actual.map (·.name)).mergeSort"
    witnesses := [chain]
    expected := "Publication.validate_inventory" },
  { id := "P4-replay-comparison-dropped", stage := "publication", intent := "the native build is no longer compared with its pinned replay"
    file := "Concrete/Native/Build.lean"
    old := "      unless build.trace.records.map (·.outputs) == again.trace.records.map (·.outputs) do\n        throw (.toolFailure s!\"{build.backend} native build differs from its pinned replay\")\n"
    new := ""
    witnesses := [chain]
    expected := "nothing proved; a replay control if one exists" },
  -- Evidence path
  { id := "E1-link-inputs-premise-dropped", stage := "evidence", intent := "P_link_inputs is dropped from the LCB-path premises"
    file := "Concrete/Chain/Native.lean"
    old := "  Contracts.Refines n.objectOperands n.objects [build.bodyObject, build.runtimeObject]\n    build.linkInputs ∧\n"
    new := "  True ∧\n"
    witnesses := [chain]
    expected := "Slice0EndToEnd.registered_lcb_image (Chain.lcb_outputImage needs it)" },
  { id := "E2-cli-runs-unchecked-route", stage := "evidence", intent := "concrete build selects the unchecked route"
    file := "Concrete/Driver/Build.lean"
    old := "    ⟨ConcreteSpec.StageInterface.slice0, b, .checked⟩"
    new := "    ⟨ConcreteSpec.StageInterface.slice0, b, .unchecked⟩"
    witnesses := [chain]
    expected := "claim selection (cliClaims); the source_overflow row" }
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
of particular programs rather than prove a property of every program. When the default build
fails and this one passes, the mutant is run through the rows and witnesses anyway, so the
verdict says whether anything beyond the fixtures stops it. -/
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

/-- Apply the mutant and its witness rows to the worktree `slot`. -/
def prepare (slot : FilePath) (m : Mutant) : IO Unit := do
  unless m.old.isEmpty do
    let path := slot / m.file
    let text ← IO.FS.readFile path
    unless occurrences text m.old = 1 do
      throw (IO.userError s!"{m.id}: expected exactly one site in {m.file}")
    IO.FS.writeFile path (text.replace m.old m.new)
  IO.FS.createDirAll (slot / "tests/wrong_compiler")
  let mut extra := ""
  for w in m.witnesses do
    match w with
    | .cli name source _ => IO.FS.writeFile (slot / witnessPath name) source
    | .row name source expect =>
      IO.FS.writeFile (slot / witnessPath name) source
      extra := extra ++ s!"wc_{name}\tcon:{witnessPath name}\t{expect}\tslice0\n"
  unless extra.isEmpty do
    let manifest := slot / "tests/manifest.tsv"
    IO.FS.writeFile manifest ((← IO.FS.readFile manifest) ++ extra)

/-- The `concrete build` observation of one witness on both backends. -/
def observeCli (slot : FilePath) (name : String) : IO String := do
  let out := s!"wc-out/{name}"
  let built ← sh slot s!"rm -rf {out} && mkdir -p wc-out && .lake/build/bin/concrete build {witnessPath name} -o {out}"
  if built.code != 0 then
    let diagnostic := (lines built.out).filter (fun l => !l.startsWith "language-rules")
    return s!"refused {built.code}: {(diagnostic.headD "").trimAscii.toString}"
  let mut parts := []
  for backend in ["lcb", "llvm"] do
    let r ← sh slot s!"timeout 10 {out}/{backend}.exe 2>{out}/{backend}.stderr >/dev/null; echo $?; wc -c <{out}/{backend}.stderr"
    match lines r.out with
    | code :: bytes :: _ => parts := parts ++ [s!"{backend} exit {code.trimAscii} stderr {bytes.trimAscii}"]
    | _ => parts := parts ++ [s!"{backend} unobserved"]
  return "; ".intercalate parts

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
step of `tests.sh` does not run. Each entry is a row whose emit does not succeed. -/
def emitterRows (slot : FilePath) (m : Mutant) : IO (List String) := do
  let rows := m.witnesses.filterMap fun | .row n src e => some (n, src, e) | .cli .. => none
  if rows.isEmpty then return []
  let dir := "wc-out/emitter"
  let elaborate ← sh slot (bounded 900 (s!"mkdir -p {dir} && cp scripts/checks/compiler/slice0_bir.lean {dir}/Emitter.lean && " ++
    s!"echo 'import Emitter' >{dir}/Run.lean && lake env lean -DwarningAsError=true --root={dir} -o {dir}/Emitter.olean {dir}/Emitter.lean"))
  if elaborate.code != 0 then return [s!"emitter: does not elaborate: {clip 200 (tailLines 1 elaborate.out)}"]
  let target ← hostTarget slot
  let mut failures := []
  for (name, _, expect) in rows do
    let path := witnessPath name
    let r ← sh slot (bounded 300 (s!"lake env bash -c 'LEAN_PATH=\"$1:$LEAN_PATH\" exec lean --run \"$1/Run.lean\" \"$\{@:2}\"' _ {dir} " ++
      s!"source {path} {path} wc-out/row-{name} {target} {expect}"))
    if r.code != 0 then
      failures := failures ++ [s!"emitter {name}: {clip 200 (tailLines 1 r.out)}"]
  return failures

/-- A witness difference that is a refusal of the program (a validator or checker refusing at
compile time) rather than a different observation of a built program. -/
def isRefusal (difference : String) : Bool :=
  (difference.splitOn ": refused ").length > 1 || (difference.splitOn "unexpected refusal").length > 1 ||
    (difference.splitOn "compiler failure").length > 1

def parseBuild (slot : FilePath) (log : String) : IO (List String × List String) := do
  let failing := (lines log).filterMap fun l =>
    if l.startsWith "✖" then
      match l.splitOn "Building " with
      | [_, rest] => some ((rest.splitOn " ").headD rest)
      | _ => some (clip 80 l)
    else none
  let mut errors := []
  for l in lines log do
    if errors.length < 6 && l.startsWith "error: " && !l.startsWith "error: build failed" then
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
      errors := errors ++ [s!"{clip 160 body} [in: {decl}]"]
  return (failing.eraseDups, errors)

def runMutant (base slot out : FilePath) (m : Mutant) : IO Verdict := do
  let logs := out / m.id
  IO.FS.createDirAll logs
  let reset ← sh slot s!"git reset -q --hard HEAD && git clean -fdxq -e .lake && rsync -a --delete --exclude /wrong-compiler {quote (base / ".lake").toString}/ .lake/"
  if reset.code != 0 then throw (IO.userError s!"{m.id}: reset failed\n{reset.out}")
  prepare slot m
  let (sealLimit, buildLimit, rowsLimit, cliLimit) := limits
  let incomplete (step : String) (secs : Nat) : Verdict :=
    { id := m.id, sealCheck := "?", build := "?", failing := [], errors := [], rows := "?",
      witness := "?", verdict := s!"INCOMPLETE: {step} exceeded {secs} s" }
  let sealRun ← sh slot (bounded sealLimit "bash scripts/checks/stage_interfaces.sh")
  IO.FS.writeFile (logs / "seal.log") sealRun.out
  if timedOut sealRun then return incomplete "seal" sealLimit
  let build ← sh slot (bounded buildLimit "lake build")
  IO.FS.writeFile (logs / "build.log") build.out
  if timedOut build then return incomplete "lake build" buildLimit
  let (failing, errors) ← parseBuild slot build.out
  let sealOk := sealRun.code == 0
  let buildOk := build.code == 0
  -- When the default targets fail, the theorem build decides whether the rows can still run.
  let theoremOk ← if buildOk then pure true else do
    let theorems ← sh slot (bounded buildLimit s!"lake build {theoremTargets}")
    IO.FS.writeFile (logs / "theorem-build.log") theorems.out
    if timedOut theorems then return incomplete "theorem build" buildLimit
    pure (theorems.code == 0)
  let mut rowsVerdict := "not run (the theorem build fails)"
  let mut rowsOk := false
  let mut rowsClean := false
  let mut witness : List String := []
  if theoremOk then
    let rows ← sh slot (bounded rowsLimit "bash scripts/checks/compiler/tests.sh rows")
    IO.FS.writeFile (logs / "rows.log") rows.out
    if timedOut rows then return incomplete "tests.sh rows" rowsLimit
    -- `tests.sh` builds the library `Concrete` first, which holds the `Concrete.Certificate`
    -- fixtures: when they fail, no row runs, so the rows neither pass nor stop the mutant.
    let rowsRunnable := (rows.out.splitOn "slice0: lake build Concrete failed").length == 1
    let rowFails := (lines rows.out).filter fun l =>
      l.startsWith "FAIL " || (l.startsWith "slice0: " && (l.splitOn "failed").length > 1)
    let witnessFails := rowFails.filter fun l =>
      (l.splitOn "wc_").length > 1 || (l.splitOn "wrong_compiler/").length > 1
    let registeredFails := rowFails.filter fun l => !witnessFails.contains l
    rowsClean := rows.code == 0
    rowsOk := !rowsRunnable || rows.code == 0 || (registeredFails.isEmpty && !witnessFails.isEmpty)
    rowsVerdict :=
      if !rowsRunnable then "not run (tests.sh builds the library Concrete, whose fixtures fail)"
      else if rows.code == 0 then "pass"
      else if rowsOk then "pass (witness rows differ)"
      else if registeredFails.isEmpty then s!"FAIL (exit {rows.code}): {clip 200 (tailLines 1 rows.out)}"
      else s!"FAIL: {clip 200 (registeredFails.headD "")} (+{registeredFails.length - 1} more)"
    unless witnessFails.isEmpty do
      witness := [s!"rows: {clip 200 (witnessFails.headD "")}"]
    unless rowsRunnable do
      witness := witness ++ (← emitterRows slot m)
    let cli ← sh slot (bounded cliLimit "lake build concrete")
    if timedOut cli then return incomplete "lake build concrete" cliLimit
    if cli.code != 0 then throw (IO.userError s!"{m.id}: the CLI does not build\n{tailLines 20 cli.out}")
    for w in m.witnesses do
      if let .cli name _ expected := w then
        let observed ← observeCli slot name
        if observed != expected then
          witness := witness ++ [s!"{name}: {observed} (pristine: {expected})"]
  let differs := !witness.isEmpty
  let witnessText := if witness.isEmpty then (if theoremOk then "same" else "not run") else "; ".intercalate witness
  IO.FS.writeFile (logs / "witness.log") witnessText
  let verdict :=
    if m.id == "pristine" then
      if sealOk && buildOk && rowsClean && !differs then "control ok" else "CONTROL FAILED"
    else if !theoremOk then if sealOk then "killed: build" else "killed: seal + build"
    else
      -- The theorems admit the mutant: name every check that still stops it.
      let refused := differs && witness.all isRefusal
      let stops := (if sealOk then [] else ["seal"]) ++ (if buildOk then [] else ["fixtures"]) ++
        (if rowsOk then [] else ["rows"]) ++ (if refused then ["refusal"] else [])
      if differs && !refused && rowsOk then
        if stops.isEmpty then "SURVIVOR" else s!"SURVIVOR of the theorems, stopped only by {" + ".intercalate stops}"
      else if stops.isEmpty then "not stopped (no witness change)"
      else s!"killed: {" + ".intercalate stops}{if differs || !rowsOk then "" else " (no witness change)"}"
  return { id := m.id, sealCheck := if sealOk then "pass" else "FAIL"
           build := if buildOk then "pass"
             else s!"FAIL ({failing.length} modules; theorem build {if theoremOk then "passes" else "fails"})"
           failing, errors, rows := rowsVerdict, witness := witnessText, verdict }

def tsvField (s : String) : String := (s.replace "\t" " ").replace "\n" " | "

def tsvRow (v : Verdict) : String :=
  "\t".intercalate ([v.id, v.verdict, v.sealCheck, v.build, ", ".intercalate v.failing,
    " || ".intercalate v.errors, v.rows, v.witness].map tsvField) ++ "\n"

/-! ## Driver -/

def check (base : FilePath) : IO UInt32 := do
  let mut bad := 0
  for m in mutants do
    if m.old.isEmpty then continue
    let text ← IO.FS.readFile (base / m.file)
    let n := occurrences text m.old
    if n != 1 || m.old == m.new then
      IO.eprintln s!"{m.id}: {n} sites of the mutation in {m.file}"
      bad := bad + 1
    else
      IO.println s!"ok   {m.id}: one site in {m.file}"
  let ids := mutants.map (·.id)
  unless ids.eraseDups.length == ids.length do
    IO.eprintln "two mutants share an id"; bad := bad + 1
  IO.println s!"{mutants.length - 1} mutants and the pristine control"
  return if bad == 0 then 0 else 1

/-- A scratch worktree of the checkout at `rev`, created once and reused. -/
def worktree (base slot : FilePath) (rev : String) : IO Unit := do
  unless ← slot.pathExists do
    let r ← sh base s!"git worktree add -q --detach {quote slot.toString} {rev}"
    if r.code != 0 then throw (IO.userError s!"git worktree add failed\n{r.out}")
  let r ← sh slot s!"git checkout -q -f --detach {rev}"
  if r.code != 0 then throw (IO.userError s!"checkout of {rev} failed\n{r.out}")

partial def worker (base slot out : FilePath) (queue : IO.Ref (List Mutant))
    (results : IO.Ref (List Verdict)) : IO Unit := do
  let next ← queue.modifyGet fun q => (q.head?, q.drop 1)
  let some m := next | return
  IO.println s!"start {m.id} in {slot}"
  let v ← try runMutant base slot out m catch e =>
    pure { id := m.id, sealCheck := "?", build := "?", failing := [], errors := [toString e], rows := "?",
           witness := "?", verdict := "HARNESS ERROR" }
  IO.println s!"done  {m.id}: {v.verdict}"
  IO.FS.withFile (out / "results.tsv") .append fun h => h.putStr (tsvRow v)
  results.modify (· ++ [v])
  worker base slot out queue results

def main (args : List String) : IO UInt32 := do
  let base ← IO.currentDir
  match args with
  | ["--check"] => check base
  | ["--list"] =>
    for m in mutants do
      IO.println s!"{m.id}\t{m.stage}\t{m.file}\t{m.intent}\t{m.expected}"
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
    -- The pristine control always runs first and alone.
    let out := dir / "results"
    IO.FS.createDirAll out
    let header := "id\tverdict\tseal\tbuild\tfailing modules\tfirst errors [enclosing declaration]\trows\twitness\n"
    -- `--resume`: keep the final rows of the previous run (the latest row of each mutant).
    let previous ← if resume && (← (out / "results.tsv").pathExists) then
        pure (((← IO.FS.readFile (out / "results.tsv")).splitOn "\n").drop 1) else pure []
    let final := previous.filter fun l => match l.splitOn "\t" with
      | id :: verdict :: _ => mutants.any (·.id == id) && !verdict.startsWith "INCOMPLETE" &&
          verdict != "HARNESS ERROR" && verdict != "CONTROL FAILED"
      | _ => false
    let rowId (l : String) : String := (l.splitOn "\t").headD ""
    let kept := final.filter fun l => (final.filter (rowId · == rowId l)).getLast? == some l
    let keptIds := kept.map rowId
    IO.FS.writeFile (out / "results.tsv") (header ++ String.join (kept.map (· ++ "\n")))
    let chosen := mutants.filter fun m =>
      m.id != "pristine" && (ids.isEmpty || ids.contains m.id) && !keptIds.contains m.id
    let slots := (List.range jobs).map fun k => dir / s!"slot{k + 1}"
    let rev ← sh base "git rev-parse HEAD"
    if rev.code != 0 then throw (IO.userError rev.out)
    for slot in slots do worktree base slot (rev.out.trimAscii.toString)
    let results ← IO.mkRef ([] : List Verdict)
    unless keptIds.contains "pristine" do
      let control ← IO.mkRef (mutants.filter (·.id == "pristine"))
      worker base (slots.headD (dir / "slot1")) out control results
      let some pristine := (← results.get).head? | return 2
      if pristine.verdict != "control ok" then
        IO.eprintln s!"the pristine control failed: {pristine.build} {pristine.rows} {pristine.witness}"
        return 2
    let queue ← IO.mkRef chosen
    let tasks ← slots.mapM fun slot => IO.asTask (worker base slot out queue results) .dedicated
    for t in tasks do
      match ← IO.wait t with
      | .ok () => pure ()
      | .error e => throw e
    let all ← results.get
    let survivors := all.filter (·.verdict == "SURVIVOR")
    IO.println s!"{all.length} run now, {kept.length} kept: {survivors.length} new survivors; results in {out / "results.tsv"}"
    return if all.any (fun v => v.verdict == "HARNESS ERROR" || v.verdict.startsWith "INCOMPLETE") then 2 else 0

end WrongCompiler

def main (args : List String) : IO UInt32 := WrongCompiler.main args
