import Lean.Elab.Command
import Lean.Meta

open Lean Meta Elab Command

namespace SSAMetering

private def checkerModule (name : Name) : Bool :=
  ((`Concrete.Memory.SSARenamingCheck).isPrefixOf name &&
    name != `Concrete.Memory.SSARenamingCheck.Work) ||
  name == `Concrete.Memory.SSAStaticCheck

private def collections : List Name := [`List, `Array, `ConcreteSpec.Core.AList]

/-- Notation elaborates to operations and instance dictionaries, which the
audit checks using their Lean declaration names. -/
private def denied (name : Name) : Bool :=
  collections.any fun ns =>
    [`find?, `findSome?, `lookup, `filter, `filterMap, `filterMapM, `map, `mapM, `flatMap,
     `foldl, `foldr, `foldlM, `foldrM, `any, `all, `elem, `contains, `erase, `eraseAll,
     `insert, `update, `append, `length, `eraseDups, `eraseDupsBy, `nodupDecidable,
     `decidableMem, `decEq, `beq, `reverse, `drop, `take, `zipIdx, `getLast?].any fun op =>
      (ns ++ op).isPrefixOf name

/-- These parameters index erased evidence. For the higher-order primitives,
the runtime traversal invokes the metered callback. -/
private def specificationArgument (name : Name) (binder : Name) : Bool :=
  let ns := `Concrete.Memory.SSARenamingCheck
  ((name == ns ++ `requireSome || name == ns ++ `WorkPlan.observe) && binder == `expected) ||
    ([ `meteredMap, `meteredFilter, `meteredFilterMapWith, `meteredFilterMapOption,
       `meteredFlatMap, `meteredAll, `meteredAny, `requireEach].any (fun op => name == ns ++ op) &&
      (binder == `f || binder == `p))

private partial def scan (term : Expr) (seen : List Name := []) : MetaM (List Name) := do
  if (← isProof term) || (← isType term) then return seen
  match term with
  | .lam name type body info =>
    withLocalDecl name info type fun arg => scan (body.instantiate1 arg) seen
  | .letE name type value body _ =>
    let seen ← scan value seen
    withLetDecl name type value fun arg => scan (body.instantiate1 arg) seen
  | .mdata _ body | .proj _ _ body => scan body seen
  | .app .. =>
    let fn := term.getAppFn
    let callee := fn.constName?.getD .anonymous
    let mut names ← scan fn seen
    let mut type ← inferType fn
    for arg in term.getAppArgs do
      let .forallE binder _ body _ ← whnf type | throwError "invalid application {term}"
      unless specificationArgument callee binder ||
          ([`Eq.rec, `Eq.ndrec, `Eq.recOn, `Eq.mp, `Eq.mpr].contains callee &&
            binder != `minor && binder != `a) do
        names ← scan arg names
      type := body.instantiate1 arg
    return names
  | .const name _ => return name :: seen
  | _ => return seen

private def dependencies (name : Name) : MetaM (List Name) := do
  match (← getEnv).find? name with
  | some (.defnInfo defn) => scan defn.value
  | some (.opaqueInfo defn) => scan defn.value
  | _ => pure []

private def collectionInstance (name : Name) : Bool :=
  let userName := privateToUserName name
  collections.any fun ns =>
    ns.isPrefixOf userName &&
      (userName.components.drop ns.components.length).any fun part => part.toString.startsWith "inst"

private partial def traversals (names : List Name) (seen : NameSet := {}) : MetaM (List Name) := do
  let mut found := []
  for name in names do
    if denied name then
      found := name :: found
    else if collectionInstance name && !seen.contains name then
      found := (← traversals (← dependencies name) (seen.insert name)) ++ found
  return found

/-- Pure definitions used in specification equations. A runtime call to one
of these definitions still exposes the traversal in its body. -/
private def specification (name : Name) : CoreM Bool := do
  let userName := privateToUserName name
  let ns := `Concrete.Memory.SSAStaticCheck
  let check := `Concrete.Memory.SSARenamingCheck
  let static := [`instructionRows, `sourceAdd, `sourceEntry, `targetEntryAt, `targetEntry,
    `reserveResidualFirst, `locatePairs, `addPairs, `checkAdds, `checkOrigins, `projectEq,
    `signatureEq, `checkHeader, `checkDefined, `checkFrameCompat, `checkStaticBody, `checkStatic]
  let renamingSpecs := [`incomingAnalysis, `CheckEnv.comparisonKeys, `CheckEnv.lookup, `CheckEnv.rho,
    `CheckEnv.erase, `CheckEnv.insert, `CheckWitness.ofPlans, `CheckWitness.toRenamingWitness,
    `IncomingAnalysis.bindings, `argumentEventsSpec, `closures, `registerIds, `successors,
    `supportedInstruction]
  let specs := static.map (ns ++ ·) ++ renamingSpecs.map (check ++ ·)
  if specs.contains userName then return true
  return (← findDeclarationRanges? name).isNone && specs.any (·.isPrefixOf userName)

private def scanRoot (name : Name) : MetaM (List Name) := do
  let used ← dependencies name
  let mut found ← traversals used
  for callee in used do
    if ← specification callee then
      found := (← traversals (← dependencies callee)) ++ found
  return found

private def staticBounds : IO (Nat × Nat) := do
  let lines ← IO.FS.lines "Concrete/Memory/SSAStaticCheck.lean"
  let beginMarker := "section SSAChecker"
  let endMarker := "end SSAChecker"
  let starts := lines.toList.zipIdx.filterMap fun (line, index) =>
    if line == beginMarker then some (index + 1) else none
  let ends := lines.toList.zipIdx.filterMap fun (line, index) =>
    if line == endMarker then some (index + 1) else none
  match starts, ends with
  | [start], [finish] =>
    if start < finish then return (start, finish)
    else throw (IO.userError "reversed SSAStaticCheck checker section")
  | _, _ => throw (IO.userError "expected one SSAStaticCheck checker section")

private def audit (plant : Option Name) : MetaM Unit := do
  let env ← getEnv
  let (start, finish) ← staticBounds
  let mut findings := #[]
  for (name, info) in env.constants do
    let userName := privateToUserName name
    let mod := (env.getModuleIdxFor? name).bind fun i => env.header.moduleNames[i.toNat]?
    unless plant == some name || (mod.any checkerModule && !(← specification name)) do continue
    if mod == some `Concrete.Memory.SSAStaticCheck then
      if let some range ← findDeclarationRanges? name then
        let line := range.selectionRange.pos.line
        unless start < line && line < finish do continue
      else unless (`Concrete.Memory.SSAStaticCheck).isPrefixOf userName do continue
    match info with
    | .defnInfo _ | .opaqueInfo _ =>
      for callee in ← scanRoot name do
        findings := findings.push s!"{userName}: {callee}"
    | _ => pure ()
  let expected ← IO.FS.lines "scripts/checks/compiler/ssa_metering_existing.txt"
  let mut remaining := expected.toList
  for finding in findings.qsort (· < ·) do
    if remaining.contains finding then
      remaining := remaining.erase finding
    else
      logError m!"unmetered SSA traversal in {finding}"
  for stale in remaining do
    logError m!"remove retired SSA traversal from the inventory: {stale}"

set_option maxHeartbeats 0 in
elab "#ssa_metering" : command => liftTermElabM (audit none)

set_option maxHeartbeats 0 in
elab "#ssa_metering_plant" name:ident : command =>
  liftTermElabM (audit (some name.getId))

end SSAMetering
