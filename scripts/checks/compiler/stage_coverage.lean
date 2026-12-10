import Lean.Elab.Command
import Lean.Meta.Tactic.Delta
import Concrete.Premises

open Lean Meta Elab Command Concrete.Premises
open Concrete.Interfaces ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

-- Independent contracts for the registered edges. In particular the only
-- permitted hypotheses are production wiring, pass certification and printer trust.
-- The SSA edge is proved for the reference producer (R-0743 step 6); P_memory_ssa is discharged.
private def soundEdge (edge : Edge)
    (wiring : ∀ {slice : Slice} {profile : Concrete.Interfaces.Profile},
      Passes slice profile → Prop) : Prop :=
  ∀ {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile),
    wiring passes → Stage.Sound passes edge

-- An unmetered point (MIR, Memory, BIR): every pass releasing a candidate from a well-formed
-- input witnesses the pass postcondition.
private def passCertified {slice : Slice} {profile : Concrete.Interfaces.Profile} {k : IRPoint}
    (passes : List (IRPass (sliceLoweringLanguage slice) profile k)) : Prop :=
  ∀ pass ∈ passes, ∀ input candidate account,
    AtLang.WF (language := sliceLanguage slice) input →
    pass input = some (candidate, account) →
    ∃ acc, PassPostLang (language := sliceLanguage slice) input candidate acc

-- The metered SSA point: at every budget a pass leaves at most the work it received, and every
-- candidate it releases from a well-formed input witnesses the pass postcondition.
private def meteredCertified {slice : Slice} {profile : Concrete.Interfaces.Profile}
    (passes : List (MeteredPass (sliceLoweringLanguage slice) profile)) : Prop :=
  ∀ pass ∈ passes, ∀ input budget, (pass input budget).2 ≤ budget ∧
    ∀ candidate account, AtLang.WF (language := sliceLanguage slice) input →
      (pass input budget).1 = some (candidate, account) →
      ∃ acc, PassPostLang (language := sliceLanguage slice) input candidate acc

private def lexerWitness := soundEdge .lexer (fun p => p.lex = Concrete.Lex.lexStream)
private def parserWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p), Stage.Sound passes .parser
private def elaboratorWitness :=
  soundEdge .elaborator (fun {slice} {_} p => p.elaborate = Concrete.IntegratedCore.elaborate slice)
private def eligibilityWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p), (registry passes).eligibility.Validated
private def typingWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p), (registry passes).typing.Validated
private def admissionWitness := soundEdge .admission (fun p => p.checkCore = ConcreteSpec.Admission.checkInput)
private def lowerCoreWitness := soundEdge .lowerCore (fun p => p.lowerCore = Concrete.Core.LowerMIR.lowerCore)
private def lowerUncheckedWitness := soundEdge .lowerUnchecked (fun p => p.lowerUnchecked = Concrete.Core.LowerMIR.lowerUnchecked)
private def lowerMemoryWitness := soundEdge .lowerMemory (fun p => p.lowerMemory = Concrete.Memory.Validate.lowerMemory)
private def buildSSAWitness :=
  soundEdge .buildSSA (fun p => p.buildSSA = Concrete.Memory.ReferenceSSA.buildSSAWithWork)
private def buildBIRWitness := soundEdge .buildBIR (fun p => p.buildBIR = Concrete.BIR.Build.build)
private def mirWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p),
    passCertified (passes.passesAt .mir) → (registry passes).mirPasses.Validated
private def memoryWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p),
    passCertified (passes.passesAt .memory) → (registry passes).memoryPasses.Validated
private def ssaWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p),
    meteredCertified (passes.passesAt .ssa) → (registry passes).ssaPasses.Validated
-- Control: the SSA point certified without its work bound, as at an unmetered point.
private def unboundedCertified {slice : Slice} {profile : Concrete.Interfaces.Profile}
    (passes : List (MeteredPass (sliceLoweringLanguage slice) profile)) : Prop :=
  ∀ pass ∈ passes, ∀ input budget candidate account,
    AtLang.WF (language := sliceLanguage slice) input →
    (pass input budget).1 = some (candidate, account) →
    ∃ acc, PassPostLang (language := sliceLanguage slice) input candidate acc
private def ssaUnboundedWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p),
    unboundedCertified (passes.passesAt .ssa) → (registry passes).ssaPasses.Validated
private def birWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p),
    passCertified (passes.passesAt .bir) → (registry passes).birPasses.Validated
private def lcbWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p),
    p.backend = .lcb → passes.emit = Concrete.Backend.ValidateEmit.emit (language := sliceLanguage s) →
    Stage.Sound passes .emit
private def llvmWitness : Prop :=
  ∀ {s : Slice} {t : Concrete.Backend.LCB.Target} {slots stack work : Nat}
    (passes : Passes s ⟨.llvm, t, slots, stack, work⟩),
    passes.emit = Concrete.Backend.ValidateEmit.emit (language := sliceLanguage s) →
    (∀ (bir : BIR (sliceLoweringLanguage s) ⟨.llvm, t, slots, stack, work⟩)
      (output : LLVMInput ⟨.llvm, t, slots, stack, work⟩), BIR.WF (language := sliceLanguage s) bir →
      Concrete.Backend.EmitLLVM.emitBIR (language := sliceLanguage s) bir = .ok output →
      P_print (language := sliceLanguage s) bir output) →
    Stage.Sound passes .emit

private def printContract {s : Slice} {t : Concrete.Backend.LCB.Target} {slots stack work : Nat}
    (passes : Passes s ⟨.llvm, t, slots, stack, work⟩) : Prop :=
  ∀ bir output, BIR.WF (language := sliceLanguage s) bir →
    (registry passes).emit.run bir = .ok output → P_print (language := sliceLanguage s) bir output

private def expected : List (Name × List Name × Option Name) := [
  (`lexer, [``lexerWitness], none), (`parser, [``parserWitness], none),
  (`elaborator, [``elaboratorWitness], none), (`eligibility, [``eligibilityWitness], none),
  (`typing, [``typingWitness], none), (`admission, [``admissionWitness], none),
  (`lowerCore, [``lowerCoreWitness], none), (`lowerUnchecked, [``lowerUncheckedWitness], none),
  (`mirPasses, [``mirWitness], none), (`lowerMemory, [``lowerMemoryWitness], none),
  (`memoryPasses, [``memoryWitness], none), (`buildSSA, [``buildSSAWitness], none),
  (`ssaPasses, [``ssaWitness], none), (`buildBIR, [``buildBIRWitness], none),
  (`birPasses, [``birWitness], none), (`emit, [``lcbWitness, ``llvmWitness], some ``printContract)
]

private def sameContract (actual expected : Expr) : MetaM Bool := do
  let unfoldWiring := fun name => name == ``soundEdge || name == ``passCertified || name == ``meteredCertified ||
    name == ``unboundedCertified ||
    name == ``PassAt.Certified || name == ``MeteredPass.Certified || name == ``Concrete.Backend.ValidateEmit.LLVMPrintContract ||
    privateToUserName? name == some `Concrete.Premises.PassesCertified
  let actual ← deltaExpand actual unfoldWiring
  let expected ← deltaExpand expected unfoldWiring
  withReducible <| isDefEq actual expected

private def checkCoverage (fields : Array Name) (entries : List StageCoverage)
    (catalog : List Premise) : MetaM (Except String Unit) := do
  let env ← getEnv
  for field in fields do
    let [entry] := entries.filter (·.field == field)
      | return .error s!"{field}: expected exactly one coverage entry"
    let some (_, witnesses, premise) := expected.find? (·.1 == field)
      | return .error s!"{field}: no expected contract"
    if entry.theoremNames.length != witnesses.length then
      return .error s!"{field}: wrong number of theorems"
    for witness in witnesses do
      let .defnInfo contract ← getConstInfo witness | unreachable!
      let matching ← entry.theoremNames.filterM fun name => do
        let some (.thmInfo info) := env.find? name | return false
        sameContract info.type contract.value
      unless matching.length == 1 do
        return .error s!"{field}: expected exactly one theorem of type {← ppExpr contract.value}"
    match premise, entry.premise with
    | none, none => pure ()
    | some contract, some id =>
      let [{ stageProposition := some name, .. }] := catalog.filter (·.id == id)
        | return .error s!"{field}: {id} is not a unique stage premise"
      let .defnInfo expectedDef ← getConstInfo contract | unreachable!
      let some (.defnInfo actualDef) := env.find? name
        | return .error s!"{field}: {id} is not a definition"
      unless (← sameContract actualDef.value expectedDef.value) do
        return .error s!"{field}: {id} has the wrong proposition"
    | _, _ => return .error s!"{field}: wrong premise inventory"
  for entry in entries do
    unless fields.contains entry.field do
      return .error s!"{entry.field}: no such registry field"
  for p in catalog do
    if p.stageProposition.isSome && (entries.filter (·.premise == some p.id)).length != 1 then
      return .error s!"{p.id}: expected exactly one registry field"
  return .ok ()

private theorem falseLexer {s : Slice} {p : Concrete.Interfaces.Profile}
    (passes : Passes s p) (_ : passes.lex = Concrete.Lex.lexStream) (h : False) :
    Stage.Sound passes .lexer := h.elim

private theorem circularLexer {s : Slice} {p : Concrete.Interfaces.Profile}
    (passes : Passes s p) (_ : passes.lex = Concrete.Lex.lexStream)
    (h : Stage.Sound passes .lexer) : Stage.Sound passes .lexer := h

private theorem circularElaborator {s : Slice} {p : Concrete.Interfaces.Profile}
    (passes : Passes s p) (h : Stage.Sound passes .elaborator) :
    Stage.Sound passes .elaborator := h

private def falsePrint {s : Slice} {t : Concrete.Backend.LCB.Target} {slots stack work : Nat}
    (passes : Passes s ⟨.llvm, t, slots, stack, work⟩) : Prop :=
  False → P_registered_print passes

#eval show CommandElabM Unit from liftTermElabM do
  let fields := getStructureFields (← getEnv) ``Registry
  if let .error message ← checkCoverage fields stageCoverage all then
    throwError message
  let changeEntry := fun field edit => stageCoverage.map fun e =>
    if e.field == field then edit e else e
  let lexer := fun name => changeEntry `lexer (fun e => {e with theoremNames := [name]})
  let falsePremise := all.map fun p => if p.id == "P_print" then
    {p with stageProposition := some ``falsePrint} else p
  let unprovedSSA := changeEntry `buildSSA (fun e => {e with theoremNames := []})
  let unknown := changeEntry `buildSSA (fun e => {e with premise := some ("P_" ++ "unknown")})
  let duplicate := stageCoverage ++ stageCoverage.take 1
  let extra := stageCoverage ++ [{field := `planted}]
  let missingBackend := changeEntry `emit fun e => {e with theoremNames := e.theoremNames.take 1}
  let repeatedBackend := changeEntry `emit fun e => {e with theoremNames := e.theoremNames.take 1 ++ e.theoremNames.take 1}
  for (entries, catalog, diagnostic) in
      [(lexer ``Concrete.Frontend.Validate.parser_sound, all, "lexer: expected exactly one theorem"),
       (lexer ``falseLexer, all, "lexer: expected exactly one theorem"),
       (lexer ``circularLexer, all, "lexer: expected exactly one theorem"),
       (changeEntry `elaborator (fun e => {e with theoremNames := [``circularElaborator]}), all,
         "elaborator: expected exactly one theorem"),
       (stageCoverage, falsePremise, "emit: P_print has the wrong proposition"),
       (unprovedSSA, all, "buildSSA: wrong number of theorems"),
       (unknown, all, "buildSSA:"),
       (duplicate, all, "lexer: expected exactly one coverage entry"),
       (extra, all, "planted: no such registry field"),
       (missingBackend, all, "emit: wrong number of theorems"),
       (repeatedBackend, all, "emit: expected exactly one theorem")] do
    let .error message ← checkCoverage fields entries catalog
      | throwError "stage coverage accepted a control expecting {diagnostic}"
    unless message.startsWith diagnostic do
      throwError "stage coverage control expected {diagnostic}, got {message}"
  unless (← checkCoverage (fields.push `planted) extra all) ==
      .error "planted: no expected contract" do
    throwError "stage coverage accepted an unclassified stage"
  let .thmInfo ssaTheorem ← getConstInfo ``registeredSsaPasses_validated | unreachable!
  let .defnInfo unbounded ← getConstInfo ``ssaUnboundedWitness | unreachable!
  if ← sameContract ssaTheorem.type unbounded.value then
    throwError "stage coverage accepted SSA pass certification without the work bound"
  IO.println "ok   exact registry stage contracts and coverage controls"
