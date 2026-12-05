import Lean.Elab.Command
import Lean.Meta.Tactic.Delta
import Concrete.Premises
import Concrete.Certificate

open Lean Meta Elab Command Concrete.Premises
open Concrete.Interfaces ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open Concrete.ImageTheorem

-- Independent contracts for the registered edges. In particular the only
-- permitted hypotheses are production wiring, pass certification and printer trust.
private def soundEdge (edge : Edge)
    (wiring : ∀ {slice : Slice} {profile : Concrete.Interfaces.Profile},
      Passes slice profile → Prop) : Prop :=
  ∀ {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile),
    wiring passes → Stage.Sound passes edge

private def passCertified {slice : Slice} {profile : Concrete.Interfaces.Profile}
    (passes : Passes slice profile) (k : IRPoint) : Prop :=
  ∀ pass ∈ passes.passesAt k, ∀ input candidate account,
    AtLang.WF (language := sliceLanguage slice) input →
    pass input = some (candidate, account) →
    ∃ acc, PassPostLang (language := sliceLanguage slice) input candidate acc

private def lexerWitness := soundEdge .lexer (fun p => p.lex = Concrete.Lex.lexStream)
private def parserWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p), Stage.Sound passes .parser
private def eligibilityWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p), (registry passes).eligibility.Validated
private def typingWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p), (registry passes).typing.Validated
private def admissionWitness := soundEdge .admission (fun p => p.checkCore = ConcreteSpec.Admission.checkInput)
private def lowerCoreWitness := soundEdge .lowerCore (fun p => p.lowerCore = Concrete.Core.LowerMIR.lowerCore)
private def lowerUncheckedWitness := soundEdge .lowerUnchecked (fun p => p.lowerUnchecked = Concrete.Core.LowerMIR.lowerUnchecked)
private def lowerMemoryWitness := soundEdge .lowerMemory (fun p => p.lowerMemory = Concrete.Memory.Validate.lowerMemory)
private def buildBIRWitness := soundEdge .buildBIR (fun p => p.buildBIR = Concrete.BIR.Build.build)
private def mirWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p),
    passCertified passes .mir → (registry passes).mirPasses.Validated
private def memoryWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p),
    passCertified passes .memory → (registry passes).memoryPasses.Validated
private def ssaWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p),
    passCertified passes .ssa → (registry passes).ssaPasses.Validated
private def birWitness : Prop :=
  ∀ {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p),
    passCertified passes .bir → (registry passes).birPasses.Validated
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

private def sourceContract {s : Slice} {p : Concrete.Interfaces.Profile}
    (passes : Passes s p) (source : Concrete.Contracts.Semantics
      (Parsed ((sliceGrammar s).value (sliceGrammar s).start))
      (sliceLanguage s).operands.Event) : Prop :=
  ∀ ast pending core, Parsed.ElaborationDomain s ast →
    (registry passes).elaborator.run ast = .ok pending → pending.prepare = .ok core →
    BehaviorRefinement source (CoreInput.Execution (language := sliceLanguage s))
      source.result (CoreInput.Execution (language := sliceLanguage s)).result ast core

private def ssaContract {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p) : Prop :=
  ∀ memory ssa, memory.HandoffWF (language := sliceLanguage s) →
    (registry passes).buildSSA.run memory = .ok ssa →
    BehaviorRefinement (Memory.Execution (language := sliceLanguage s))
      (SSA.Execution (language := sliceLanguage s))
      (Memory.Execution (language := sliceLanguage s)).result
      (SSA.Execution (language := sliceLanguage s)).result memory ssa

private def printContract {s : Slice} {t : Concrete.Backend.LCB.Target} {slots stack work : Nat}
    (passes : Passes s ⟨.llvm, t, slots, stack, work⟩) : Prop :=
  ∀ bir output, BIR.WF (language := sliceLanguage s) bir →
    (registry passes).emit.run bir = .ok output → P_print (language := sliceLanguage s) bir output

private def expected : List (Name × List Name × Option Name) := [
  (`lexer, [``lexerWitness], none), (`parser, [``parserWitness], none),
  (`elaborator, [], some ``sourceContract), (`eligibility, [``eligibilityWitness], none),
  (`typing, [``typingWitness], none), (`admission, [``admissionWitness], none),
  (`lowerCore, [``lowerCoreWitness], none), (`lowerUnchecked, [``lowerUncheckedWitness], none),
  (`mirPasses, [``mirWitness], none), (`lowerMemory, [``lowerMemoryWitness], none),
  (`memoryPasses, [``memoryWitness], none), (`buildSSA, [], some ``ssaContract),
  (`ssaPasses, [``ssaWitness], none), (`buildBIR, [``buildBIRWitness], none),
  (`birPasses, [``birWitness], none), (`emit, [``lcbWitness, ``llvmWitness], some ``printContract)
]

private def sameContract (actual expected : Expr) : MetaM Bool := do
  let unfoldWiring := fun name => name == ``soundEdge || name == ``passCertified ||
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

private def checkExternalCatalog : MetaM Unit := do
  let constructors := (← getConstInfoInduct ``ExternalPremise).ctors
  unless external.length == constructors.length && external.eraseDups == external do
    throwError "the catalog must classify each ExternalPremise constructor exactly once"
  unless (all.map (·.id)).eraseDups == all.map (·.id) do
    throwError "duplicate premise ID"
  for key in external do
    let entry := image key
    unless !entry.paths.isEmpty && entry.paths.eraseDups == entry.paths do
      throwError "invalid image path classification for {entry.premise.id}"
  for path in [LoweringPath.llvm, .lcbVerified, .lcbCompatibility] do
    let receipt := Concrete.Certificate.ImageBinding.openPremises path .driverAttested
    let catalog := external.filter fun p => (image p).paths.contains path
    unless receipt == catalog && receipt.contains .isa do
      throwError "driver-attested certificate and premise catalog disagree"
  for claim in [Concrete.Certificate.ImageClaim.conditionalStack, .provedStack] do
    let receipt := claim.openPremises
    unless receipt.contains .isa && receipt.eraseDups == receipt &&
        receipt.all external.contains do
      throwError "validated image certificate has an invalid external premise inventory"

private theorem falseLexer {s : Slice} {p : Concrete.Interfaces.Profile}
    (passes : Passes s p) (_ : passes.lex = Concrete.Lex.lexStream) (h : False) :
    Stage.Sound passes .lexer := h.elim

private theorem circularLexer {s : Slice} {p : Concrete.Interfaces.Profile}
    (passes : Passes s p) (_ : passes.lex = Concrete.Lex.lexStream)
    (h : Stage.Sound passes .lexer) : Stage.Sound passes .lexer := h

private def falseMemory {s : Slice} {p : Concrete.Interfaces.Profile} (passes : Passes s p) : Prop :=
  False → P_memory_ssa passes

#eval show CommandElabM Unit from liftTermElabM do
  checkExternalCatalog
  let fields := getStructureFields (← getEnv) ``Registry
  if let .error message ← checkCoverage fields stageCoverage all then
    throwError message
  let changeEntry := fun field edit => stageCoverage.map fun e =>
    if e.field == field then edit e else e
  let lexer := fun name => changeEntry `lexer (fun e => {e with theoremNames := [name]})
  let falsePremise := all.map fun p => if p.id == "P_memory_ssa" then
    {p with stageProposition := some ``falseMemory} else p
  let unknown := changeEntry `buildSSA (fun e => {e with premise := some ("P_" ++ "unknown")})
  let duplicate := stageCoverage ++ stageCoverage.take 1
  let extra := stageCoverage ++ [{field := `planted}]
  let missingBackend := changeEntry `emit fun e => {e with theoremNames := e.theoremNames.take 1}
  let repeatedBackend := changeEntry `emit fun e => {e with theoremNames := e.theoremNames.take 1 ++ e.theoremNames.take 1}
  for (entries, catalog, diagnostic) in
      [(lexer ``Concrete.Frontend.Validate.parser_sound, all, "lexer: expected exactly one theorem"),
       (lexer ``falseLexer, all, "lexer: expected exactly one theorem"),
       (lexer ``circularLexer, all, "lexer: expected exactly one theorem"),
       (stageCoverage, falsePremise, "buildSSA: P_memory_ssa has the wrong proposition"),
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
  IO.println "ok   exact registry stage contracts and coverage controls"
