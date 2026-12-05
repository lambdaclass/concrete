import Lean.Elab.Command
import Concrete.Premises
import Concrete.Certificate

open Lean Meta Elab Command Concrete.Premises
open Concrete.Interfaces Concrete.ImageTheorem

private def isProjection (field : Name) (e : Expr) : Bool :=
  e.getAppFn.isConstOf (``Registry ++ field) &&
    (e.getAppArgs.back?).any (·.getAppFn.isConstOf ``registry)

private def theoremCovers (field name : Name) : MetaM Bool := do
  let some (.thmInfo info) := (← getEnv).find? name | return false
  forallTelescope info.type fun _ result => do
    let some edge := result.getAppArgs.back? | return false
    if result.getAppFn.isConstOf ``Stage.Sound then
      return edge.isConstOf (``Edge ++ field)
    return (result.getAppFn.isConstOf ``Stage.Validated ||
      result.getAppFn.isConstOf ``Pipeline.Validated) && isProjection field edge

private def successEndpoints (e : Expr) : Option (Expr × Expr) := do
  guard (e.getAppFn.isConstOf ``Eq)
  let lhs ← e.getAppArgs[1]?
  let rhs ← e.getAppArgs[2]?
  guard (rhs.getAppFn.isConstOf ``Except.ok)
  return (lhs, ← rhs.getAppArgs.back?)

private def premiseCovers (field name : Name) : MetaM Bool := do
  let some (.defnInfo info) := (← getEnv).find? name | return false
  lambdaTelescope info.value fun _ proposition =>
    forallTelescope proposition fun hypotheses result => do
      unless result.getAppFn.isConstOf ``BehaviorRefinement ||
          result.getAppFn.isConstOf ``P_print do
        return false
      let args := result.getAppArgs
      let some input := args[args.size - 2]? | return false
      let some output := args.back? | return false
      let successes := (← hypotheses.mapM inferType).toList.filterMap successEndpoints
      return successes.any fun (run, produced) =>
        run.getAppFn.isConstOf ``Stage.run &&
        (run.getAppArgs[3]?).any (isProjection field) &&
        run.getAppArgs.back? == some input &&
        (produced == output || (field == `elaborator && successes.any fun (prepare, core) =>
          prepare.getAppFn.isConstOf ``ConcreteSpec.StageInterface.AdmissionInput.prepare &&
          prepare.getAppArgs[1]? == some produced && core == output))

private def checkCoverage (fields : Array Name) (entries : List StageCoverage)
    (catalog : List Premise) : MetaM (Except String Unit) := do
  for field in fields do
    let [entry] := entries.filter (·.field == field)
      | return .error s!"{field}: expected exactly one coverage entry"
    if entry.theoremNames.isEmpty && entry.premise.isNone then
      return .error s!"{field}: neither a refinement theorem nor a named premise"
    if entry.theoremNames.eraseDups != entry.theoremNames then
      return .error s!"{field}: duplicate theorem"
    for name in entry.theoremNames do
      unless ← theoremCovers field name do
        return .error s!"{field}: {name} does not prove this registry field"
    if let some id := entry.premise then
      let [{ stageProposition := some name, .. }] := catalog.filter (·.id == id)
        | return .error s!"{field}: {id} is not a unique stage premise"
      unless ← premiseCovers field name do
        return .error s!"{field}: {id} does not state this registry field's refinement"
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

private def vacuousMemory {slice : ConcreteSpec.StageInterface.Slice} {profile : Concrete.Interfaces.Profile}
    (passes : Passes slice profile) : Prop :=
  ∀ memory ssa, (registry passes).buildSSA.run memory = .ok ssa → True

#eval show CommandElabM Unit from liftTermElabM do
  checkExternalCatalog
  let fields := getStructureFields (← getEnv) ``Registry
  if let .error message ← checkCoverage fields stageCoverage all then
    throwError message
  let changeEntry := fun field edit => stageCoverage.map fun e =>
    if e.field == field then edit e else e
  let unrelated := changeEntry `lexer (fun e =>
    {e with theoremNames := [``Concrete.Frontend.Validate.parser_sound]})
  let vacuous := all.map fun p => if p.id == "P_memory_ssa" then
    {p with stageProposition := some ``vacuousMemory} else p
  let unknown := changeEntry `buildSSA (fun e => {e with premise := some "P_unknown"})
  let duplicate := stageCoverage ++ stageCoverage.take 1
  let extra := stageCoverage ++ [{field := `planted}]
  for (entries, catalog, expected) in
      [(unrelated, all, "lexer: Concrete.Frontend.Validate.parser_sound does not prove this registry field"),
       (stageCoverage, vacuous, "buildSSA: P_memory_ssa does not state this registry field's refinement"),
       (unknown, all, "buildSSA: P_unknown is not a unique stage premise"),
       (duplicate, all, "lexer: expected exactly one coverage entry"),
       (extra, all, "planted: no such registry field")] do
    unless (← checkCoverage fields entries catalog) == .error expected do
      throwError "stage coverage did not report {expected}"
  unless (← checkCoverage (fields.push `planted) extra all) ==
      .error "planted: neither a refinement theorem nor a named premise" do
    throwError "stage coverage accepted an unclassified stage"
  IO.println "ok   typed catalog, registry stage coverage and coverage controls"
