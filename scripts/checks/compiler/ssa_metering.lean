import Lean.Compiler.CSimpAttr
import Lean.Compiler.ImplementedByAttr
import Lean.Elab.Command
import Lean.Meta

open Lean Meta Elab Command

namespace SSAMetering

private def collections : List Name := [`List, `Array, `ConcreteSpec.Core.AList]

/-- Notation elaborates to operations and instance dictionaries, which the
audit checks using their Lean declaration names. -/
private def denied (name : Name) : Bool :=
  let name := privateToUserName name
  name == `Concrete.Memory.SSARenamingCheck.WorkPlan.spec ||
  name == `Concrete.Memory.SSARenamingCheck.DistinctKey.path ||
  name == `Concrete.Memory.SSARenamingCheck.PathCodec.prepend ||
  collections.any fun ns =>
    [`find?, `findSome?, `lookup, `filter, `filterMap, `filterMapM, `map, `mapM, `flatMap,
     `foldl, `foldr, `foldlM, `foldrM, `any, `all, `elem, `contains, `erase, `eraseAll,
     `insert, `update, `append, `length, `eraseDups, `eraseDupsBy, `nodupDecidable,
     `decidableMem, `decEq, `beq, `reverse, `reverseAux, `drop, `take, `zip, `zipWith, `zipIdx, `flatten, `join,
     `get, `get?, `getD, `getElem, `getElem?, `getLast, `getLast?, `forIn, `forIn', `isPrefixOf, `decEqAux,
     `hasDecEq, `attach, `attachWith, `toList, `toArray, `concat, `eraseIdx, `set, `modify,
     `splitAt, `partition, `takeWhile, `dropWhile, `idxOf, `findIdx, `count, `countP, `scanl, `scanr,
     `get!, `extract, `dropLast, `takeLast, `getLastD, `findIdx?, `findIdxM?, `isSuffixOf,
     `isSuffixOf?, `isPrefixOf?, `lex, `compareLex, `setIfInBounds, `modifyM, `mapIdx, `mapIdxM, `replicate, `range, `range', `merge, `mergeSort, `insertionSort].any fun op =>
      let operation := ns ++ op
      let tailRecursive := ns.str (op.toString ++ "TR")
      (operation.isPrefixOf name || tailRecursive.isPrefixOf name) &&
        !(name.components.drop operation.components.length).any
          (fun part => part.toString.startsWith "match_")

/-- Structural recursion elaborates to a recursive inductive's eliminator.
Well-founded recursion has a separate kernel entry point. -/
private def recursiveEliminator (env : Environment) (name : Name) : Bool :=
  name == `WellFounded.fix ||
  ((name.toString.splitOn "." |>.getLast!).startsWith "brecOn" || name.toString.endsWith ".recOn") &&
    (match env.find? name.getPrefix with
    | some (.inductInfo info) => info.isRec
    | _ => false) ||
  match env.find? name with
  | some (.recInfo info) =>
    info.all.any fun family =>
      match env.find? family with
      | some (.inductInfo familyInfo) => familyInfo.isRec
      | _ => false
  | _ => false

private def equalityDictionary (env : Environment) (name : Name) : Bool :=
  match env.find? name with
  | none => false
  | some info =>
    let type := info.type.getForallBody
    (type.isAppOf `DecidableEq || type.isAppOf `BEq) &&
      match type.getAppArgs[0]?.bind (·.getAppFn.constName?) with
      | some family =>
        match env.find? family with
        | some (.inductInfo info) => info.isRec && family != `Nat
        | _ => false
      | none => false

/-- These parameters index erased evidence or a delayed witness returned to
the caller. A higher-order primitive's executable callback is scanned. -/
private def specificationArgument (name : Name) (binder : Name) : Bool :=
  let ns := `Concrete.Memory.SSARenamingCheck
  (name == ns ++ `WorkPlan.mk && binder == `spec) ||
    ((name == ns ++ `requireSome || name == ns ++ `WorkPlan.observe) && binder == `expected) ||
    (privateToUserName name == ns ++ `checkProgram && binder == `witness) ||
    (name == `Concrete.Memory.SSARenaming.ProgramRenaming.mk && binder == `witnessOf) ||
    (name == ns ++ `matchAllWith && binder == `eligible) ||
    (name == ns ++ `WorkPlan.findWith && binder == `accepts) ||
    (name == ns ++ `DistinctKey.mk && binder == `path) ||
    (privateToUserName name == ns ++ `PathCodec.mk && binder == `prepend) ||
    (privateToUserName name == ns ++ `listKeyM && binder == `encode) ||
    ([ `meteredMap, `meteredFilter, `meteredFilterMapWith, `meteredFilterMapOption,
       `meteredFlatMap, `meteredAll, `meteredAny, `requireEach].any (fun op => name == ns ++ op) &&
      (binder == `f || binder == `p))

/-- Equality transport compiles to its transported value. -/
private def transportValue (name : Name) : Option (Nat × Nat) :=
  if name == `Eq.rec || name == `Eq.ndrec then some (3, 6)
  else if name == `Eq.recOn || name == `Eq.casesOn then some (5, 6)
  else if name == `Eq.mp || name == `Eq.mpr then some (3, 4)
  else none

private def workModule := `Concrete.Memory.SSARenamingCheck.Work

private def inWork (env : Environment) (name : Name) : Bool :=
  let owner := (env.getModuleIdxFor? name).bind (fun i => env.header.moduleNames[i.toNat]?)
  owner == some workModule || owner == some `Concrete.Memory.SSARenamingCheck.KeyIndex

private def metersEquality (env : Environment) (name : Name) : Bool :=
  let ns := `Concrete.Memory.SSARenamingCheck
  inWork env name ||
    ([`KeyIndex.build, `KeyIndex.buildUnique, `KeyIndex.find, `TrieIndex.buildWith,
      `checkDistinctIndexed, `KeySet.build, `KeySet.insert, `KeySet.requireMember].any fun op => privateToUserName name == ns ++ op)

private partial def scan (term : Expr) (seen : List Name := []) : MetaM (List Name) := do
  if (← isProof term) || (← isType term) then return seen
  match term with
  | .lam name type body info =>
    withLocalDecl name info type fun arg => scan (body.instantiate1 arg) seen
  | .letE name type value body nondep =>
    withLetDecl name type value (fun arg => scan (body.instantiate1 arg) seen) nondep
  | .fvar id =>
    if let some value := (← id.getDecl).value? then scan value seen else return seen
  | .mdata _ body => scan body seen
  | .proj _ _ body =>
    let reduced ← withTransparency .default (whnf term)
    if reduced == term then scan body seen else scan reduced seen
  | .app .. =>
    let fn := term.getAppFn
    let callee := fn.constName?.getD .anonymous
    if let some (index, arity) := transportValue callee then
      if let some value := term.getAppArgs[index]? then
        let mut names ← scan value seen
        for arg in term.getAppArgs.toList.drop arity do
          names ← scan arg names
        return names
    let env ← getEnv
    if !denied callee && !inWork env callee && (env.getProjectionFnInfo? callee).isSome then
      let reduced ← withTransparency .default (whnf term)
      if reduced != term then return ← scan reduced seen
    let mut names ← scan fn seen
    let mut type ← inferType fn
    let constructorParameters := match env.find? callee with
      | some (.ctorInfo info) => info.numParams
      | _ => 0
    for (arg, index) in term.getAppArgs.toList.zipIdx do
      let .forallE binder domain body _ ← whnf type | throwError "invalid application {term}"
      -- A Work equality operation charges the decision procedure with its
      -- EqualityWork dictionary, which is still scanned.
      unless index < constructorParameters || specificationArgument callee binder ||
          (metersEquality env callee &&
            (domain.isAppOf `DecidableEq || domain.isAppOf `BEq)) do
        names ← scan arg names
      type := body.instantiate1 arg
    return names
  | .const name _ => return name :: seen
  | _ => return seen

private def dependencies (name : Name) : MetaM (List Name) := do
  let env ← getEnv
  let some info := env.find? name | return []
  let replacement ← Compiler.CSimp.replaceConstant? env
    (mkConst name (info.levelParams.map Level.param))
  let runtime := (Compiler.getImplementedBy? env name).toList ++
    (replacement.bind Expr.constName?).toList
  match info with
  | .defnInfo defn => scan defn.value runtime
  | .opaqueInfo defn => scan defn.value runtime
  | _ => pure runtime

private def isToolchain (env : Environment) (name : Name) : Bool :=
  match (env.getModuleIdxFor? name).bind (fun i => env.header.moduleNames[i.toNat]?) with
  | some mod => [`Init, `Lean, `Std].any (·.isPrefixOf mod)
  | none => false

/-- These checker loops spend a tick or invoke a metered comparison for each
recursive step. Only their eliminator use is exempt. Their callbacks and other
dependencies are still scanned. -/
private def reviewedRecursion (name : Name) : Bool :=
  let check := `Concrete.Memory.SSARenamingCheck
  let static := `Concrete.Memory.SSAStaticCheck
  let terminal := check ++ `Terminal
  let name := privateToUserName name
  [ static ++ `matchFunctionAdds, static ++ `equalLayout, static ++ `equalFields,
    static ++ `checkFrameRows, check ++ `flood, check ++ `checkBlocks,
    check ++ `checkFunctions, check ++ `checkPlanRows, check ++ `walk,
    check ++ `argumentEvents, check ++ `indexClosureRows, check ++ `CheckEnv.checkBindings, check ++ `CheckEnv.ofSlotsMetered, check ++ `checkOperands,
    terminal ++ `checkParams, terminal ++ `checkSlots, terminal ++ `checkPlaces
  ].any (·.isPrefixOf name)

/-- Generated case projections consume one constructor. Plain-add
classification uses a fixed pattern of two Args constructors and a list shape
test. Load matching inspects a single body head. Binding event append prefixes contain at most two events each, and
the call and return cases traverse at most one optional destination or read. -/
private def boundedDependency (env : Environment) (parent name : Name) : Bool :=
  let parent := privateToUserName parent
  let check := `Concrete.Memory.SSARenamingCheck
  let singleCase := name.toString.endsWith ".casesOn" &&
    match env.find? name.getPrefix with
    | some (.inductInfo _) => true
    | _ => false
  singleCase ||
    ([`Concrete.Memory.ReferenceSSA.classifyPlainAdd, check ++ `checkLoad, check ++ `supportedInstruction].any (·.isPrefixOf parent) &&
      (parent.toString.splitOn "." |>.getLast!).startsWith "_sparseCasesOn_" &&
      [`Concrete.Interfaces.Args.rec, `List.rec].contains name) ||
    (name == `List.append &&
      [check ++ `instructionEvents, check ++ `argumentEvents].any (·.isPrefixOf parent)) ||
    (name == `List.flatMap && [check ++ `instructionEvents, check ++ `terminatorEvents].contains parent)

private partial def traversals (names : List Name) (seen : NameSet := {}) (path : List Name := []) :
    MetaM (NameSet × List (List Name)) := do
  let env ← getEnv
  let mut seen := seen
  let mut findings := []
  for name in names do
    if boundedDependency env (path.head?.getD .anonymous) name ||
        (recursiveEliminator env name && path.head?.any reviewedRecursion) then continue
    if privateToUserName name == `Concrete.Memory.SSARenamingCheck.evaluateBindingRequirements then
      if path.head? != some `Concrete.Memory.SSARenamingCheck.bindingRequirementsMetered then
        findings := (name :: path).reverse :: findings
      continue
    if seen.contains name then continue
    seen := seen.insert name
    if denied name || recursiveEliminator env name || equalityDictionary env name then
      findings := (name :: path).reverse :: findings
      continue
    if inWork env name || isToolchain env name then continue
    let (visited, found) ← traversals (← dependencies name) seen (name :: path)
    seen := visited
    findings := found ++ findings
  return (seen, findings)

private def audit (plant : Option Name) : MetaM Unit := do
  let ns := `Concrete.Memory.SSARenamingCheck
  let roots := plant.elim [ns ++ `checkRenaming, ns ++ `checkProducerRenaming] (fun name => [name])
  let mut seen : NameSet := {}
  for root in roots do
    let (visited, operations) ← traversals [root] seen
    seen := visited
    for operation in operations.reverse do
      logError m!"unmetered SSA traversal in {root}: {String.intercalate " → " (operation.drop 1 |>.map toString)}"

private def runAudit (plant : Option Name) : MetaM Unit :=
  withTheReader Core.Context (fun ctx => {ctx with maxHeartbeats := 0}) (audit plant)

elab "#ssa_metering" : command => liftTermElabM (runAudit none)

elab "#ssa_metering_plant" name:ident : command =>
  liftTermElabM (runAudit (some name.getId))

end SSAMetering
