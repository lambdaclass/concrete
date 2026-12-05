import Lean.Elab.Command
import Concrete.Certificate
import Concrete.Premises

open Lean Elab Command Concrete.Premises Concrete.ImageTheorem Concrete.Certificate

private def locationExists (env : Environment) (id : String) : Location → IO Bool
  | .declaration name => pure (env.contains name)
  | .privateDeclaration mod name => do
    -- Lean's declaration index includes private definitions in the defining
    -- module even when the imported elaborator environment hides them.
    -- Use the workspace artifact: dependencies can also have a module named Main.
    let index : System.FilePath := ".lake/build/lib/lean" / (mod.toString.replace "." "/" ++ ".ilean")
    let data ← IO.FS.readFile index
    let declaration := toString (mkPrivateNameCore mod name)
    return ((Json.parse data).bind (·.getObjVal? "decls") |>.bind (·.getObjVal? declaration)).isOk
  | .file path => System.FilePath.pathExists path
  | .external => pure (["P_lean_kernel", "P_lean_compiler", "P_lean_runtime"].contains id)

-- Compare the entire theorem type so a stronger hypothesis or weaker conclusion
-- cannot justify a discharge. Intermediate contracts have no discharge here.
private def stackDischargeType : Prop :=
  ∀ {Env : Type} {profile : Profile} {reference : TargetReference Env profile.target}
    {n : NativeModels Env profile reference} {path : String} {core : Concrete.Elab.Output}
    {exe : ByteArray} {codec : Codec} {digest : Digest .evidence},
    Checked codec digest (ImageClaim.provedStack.proposition n path core exe) →
    ∀ env, n.launchAdmitted exe env → n.stackAdequate exe env profile.maxImageStackBytes

-- The same replay proves decoding, which is a different conclusion.
private theorem replayDecodes {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} {n : NativeModels Env profile reference}
    {path : String} {core : Concrete.Elab.Output} {exe : ByteArray}
    {codec : Codec} {digest : Digest .evidence}
    (checked : Checked codec digest (ImageClaim.provedStack.proposition n path core exe)) :
    ∃ decoded, reference.decode exe = some decoded :=
  checked.1.1

private def dischargeMatches (key : ExternalPremise) (name : Name) : CommandElabM Bool := do
  unless key == .imageStack do return false
  let some (.thmInfo info) := (← getEnv).find? name | return false
  liftTermElabM <| Meta.isDefEq info.type (mkConst ``stackDischargeType)

open Concrete.Interfaces ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

private def sourceContractWith
    (post : ConcreteSpec.Core.SourcePathSpan.Project → ConcreteSpec.Surface0.Program →
      Concrete.Slice0Core → Prop)
    {profile : Concrete.Interfaces.Profile} (passes : Passes slice0 profile) : Prop :=
  ∀ {ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)}
    {pending : AdmissionInput (sliceLanguage slice0)} {prepared core : Concrete.Slice0Core},
    passes.elaborate = Concrete.IntegratedCore.elaborate slice0 →
    Parsed.ElaborationDomain slice0 ast →
    (registry passes).elaborator.run ast = .ok pending →
    (registry passes).eligibility.run pending = .ok prepared →
    (registry passes).typing.run prepared = .ok core →
    ∃ tree program,
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      post ast.source.project program core

private def sourceContract : Prop :=
  ∀ {profile : Concrete.Interfaces.Profile} (passes : Passes slice0 profile),
    sourceContractWith (fun project program core =>
      let src := ConcreteSpec.Slice0Source.Execution
      let dst := CoreInput.Execution (language := sliceLanguage slice0)
      ProgramSafe src (project, program) ∧
        BehaviorRefinement src dst src.result dst.result (project, program) core) passes

private theorem sourceSafetyOnly {profile : Concrete.Interfaces.Profile}
    (passes : Passes slice0 profile) :
    sourceContractWith (fun project program _ =>
      ProgramSafe ConcreteSpec.Slice0Source.Execution (project, program)) passes := by
  intro ast pending prepared core wiring domain elaborated eligible typed
  obtain ⟨tree, program, shape, decoded, safe, _⟩ :=
    Concrete.registeredSlice0Parsed_refines passes wiring domain elaborated eligible typed
  exact ⟨tree, program, shape, decoded, safe⟩

private def matchesIndependentSourceContract (type : Expr) : MetaM Bool :=
  Meta.withDefault <| Meta.isDefEq type (mkConst ``sourceContract)

private def stageDischargeMatches (proposition theoremName : Name) : MetaM Bool := do
  let env ← getEnv
  let some (.defnInfo contract) := env.find? proposition | return false
  let some (.thmInfo proof) := env.find? theoremName | return false
  Meta.forallTelescope contract.type fun args result => do
    unless result.isProp do return false
    let expected ← Meta.mkForallFVars args (contract.value.beta args)
    Meta.withReducible <| Meta.isDefEq proof.type expected

private def commonValidated : List ExternalPremise :=
  [.loader, .launch, .osLiveness, .stderrProgress, .isa, .buildOrchestration, .digestBinding]

private def driverOnly : LoweringPath → List ExternalPremise
  | .llvm => [.llvmPrinter, .llvmObject]
  | .lcbVerified => [.lcbNative, .runtimeLowering, .assembler]
  | .lcbCompatibility => [.lcbCompatibility, .runtimeLowering, .assembler]

private def sameInventory (actual expected : List ExternalPremise) : Bool :=
  actual.length == expected.length && actual.eraseDups == actual && expected.all actual.contains

example (path : LoweringPath) (claim : ImageClaim) (digest : Digest .evidence) :
    (ImageBinding.imageValidated claim digest).openPremises path = claim.openPremises path := rfl

#eval show CommandElabM Unit from do
  let env ← getEnv
  let .inductInfo info ← getConstInfo ``ExternalPremise | throwError "expected an inductive"
  unless external.length == info.ctors.length && external.eraseDups == external do
    throwError "the catalog must classify each ExternalPremise constructor exactly once"
  let ids := all.map (·.id) ++ discharges.map (·.id) ++ retiredIds
  unless ids.eraseDups == ids do
    throwError "duplicate premise ID"
  let .defnInfo source ← getConstInfo ``P_source_core | throwError "expected P_source_core definition"
  let sourceType ← liftTermElabM <| Meta.forallTelescope source.type fun args _ =>
    Meta.mkForallFVars args (source.value.beta args)
  unless (← liftTermElabM <| matchesIndependentSourceContract sourceType) do
    throwError "P_source_core: expected the independent parse-to-Core safety and refinement contract"
  let safetyOnly ← getConstInfo ``sourceSafetyOnly
  if (← liftTermElabM <| matchesIndependentSourceContract safetyOnly.type) then
    throwError "source contract control accepted safety without behavioral refinement"
  for entry in discharges do
    unless (← liftTermElabM <| stageDischargeMatches entry.proposition entry.theoremName) do
      throwError "{entry.id}: {entry.theoremName} does not establish {entry.proposition}"
  if (← liftTermElabM <| stageDischargeMatches ``P_source_core
      ``Concrete.registeredSlice0Frontend_refines) then
    throwError "discharge control accepted refinement starting after elaboration"
  for p in all do
    if p.locations.isEmpty then
      throwError "{p.id}: missing boundary citation"
    for location in p.locations do
      unless ← locationExists env p.id location do
        throwError "{p.id}: unresolved citation {location.render}"
  for location in [Location.declaration `Concrete.ImageTheorem.ImagePremises.missing,
      .privateDeclaration `Main `missing, .privateDeclaration `Concrete.Premises `buildNative] do
    if ← locationExists env (image .loader).premise.id location then
      throwError "catalog location control accepted {location.render}"
  if ← locationExists env (image .loader).premise.id .external then
    throwError "external citation control accepted a runtime environment premise"
  unless runtimePremises.map Premise.id ==
      ([.loader, .launch, .osLiveness, .stderrProgress, .isa] : List ExternalPremise).map
        (fun key => (image key).premise.id) do
    throwError "wrong runtime receipt premise inventory"
  for key in external do
    let entry := image key
    unless !entry.paths.isEmpty && entry.paths.eraseDups == entry.paths do
      throwError "invalid image path classification for {entry.premise.id}"
    match entry.use with
    | .dischargedByStackProof name =>
      unless ← dischargeMatches key name do
        throwError "{entry.premise.id}: {name} does not establish the premise from replay"
    | .notNeededForCheckedImage | .residual => pure ()
  if ← dischargeMatches .imageStack ``replayDecodes then
    throwError "discharge control accepted a theorem with a different conclusion"
  if ← dischargeMatches .llvmPrinter ``ImageClaim.checkedStackAdequate then
    throwError "discharge control accepted a stack theorem for the LLVM printer"
  for path in [LoweringPath.llvm, .lcbVerified, .lcbCompatibility] do
    let driverExpected := driverOnly path ++ [.linkInputs, .linker, .decoder, .runtime,
      .trapRendering, .imageStack] ++ commonValidated
    unless sameInventory (ImageBinding.openPremises path .driverAttested) driverExpected do
      throwError "wrong driver-attested receipt premises"
    for (claim, expected) in [(ImageClaim.conditionalStack, .imageStack :: commonValidated),
        (.provedStack, commonValidated)] do
      unless sameInventory (claim.openPremises path) expected do
        throwError "wrong image-validated receipt premises"
  let proved := ImageClaim.openPremises .llvm .provedStack
  unless !sameInventory (proved.filter (· != .loader)) commonValidated &&
      !sameInventory (.imageStack :: proved) commonValidated do
    throwError "receipt inventory controls accepted an omitted or extra premise"
  for p in all do
    IO.println s!"active {p.id}"
    if let some proposition := p.stageProposition then
      if let .str _ short := proposition then
        if short != p.id then IO.println s!"active {short}"
  for entry in discharges do
    IO.println s!"discharged {entry.id}"
  for id in retiredIds do
    IO.println s!"retired {id}"
