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
  [`List.sum, `List.isPerm, `Nat.fold, `Nat.decEq, `Nat.beq, `Int.decEq, `String.beq, `String.decEq,
   `Substring.Raw.beq, `Lean.Name.beq, `ByteArray.decEq, `ByteArray.beq].contains name ||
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
    ([`WorkPlan.findWith, `WorkPlan.arrayFind, `meteredArrayFind, `meteredFindWith].any
      (fun op => name == ns ++ op) && binder == `accepts) ||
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

/-- Exact entry points of the primitives that reserve traversal, comparison
or encoding work. The call scanner still visits executable arguments. -/
private def reviewedPrimitive (env : Environment) (name : Name) : Bool :=
  let owner := (env.getModuleIdxFor? name).bind (fun i => env.header.moduleNames[i.toNat]?)
  let ns := `Concrete.Memory.SSARenamingCheck
  (owner == some workModule &&
    [`tick, `reject, `require, `requireEach, `chargeRows, `chargeCount, `chargeNat,
     `meteredNameChars, `meteredEq, `meteredBEq, `requireEq, `eachRow, `requireEmpty,
     `reverseRows, `prependReversed, `meteredDisjoint, `meteredLookup, `meteredErase,
     `meteredArrayFind, `meteredArrayRows, `requireSome, `checkDistinctSmall,
     `requireListEqual, `requireColumnsEqual, `requireRowEqual, `meteredAny, `meteredAll,
     `meteredAppend, `meteredContains, `meteredFilter, `meteredEraseFirst, `meteredMap,
     `mapRows, `meteredSucc, `meteredParams, `matchAllWith, `meteredArgsRows, `dropRows,
     `stripPrefix, `meteredFilterMapWith, `meteredFilterMap, `meteredFlatMap,
     `meteredOpDefs, `meteredLength, `meteredGet, `meteredFindWith, `attachRows,
     `meteredListEq, `meteredZipIdx, `meteredFilterMapOption, `requireAbsent,
     `meteredDedup, `meteredDedupFacts,
     `WorkPlan.all, `WorkPlan.any, `WorkPlan.arrayFind, `WorkPlan.disjoint, `WorkPlan.equal,
     `WorkPlan.findWith, `WorkPlan.get, `WorkPlan.instMonad, `WorkPlan.length,
     `WorkPlan.listEq, `WorkPlan.map, `WorkPlan.observe, `WorkPlan.reserve, `WorkPlan.zipIdx,
     `instEqualityWorkOption, `instEqualityWorkProd, `instEqualityWorkSigma,
     `instEqualityWorkNat, `instEqualityWorkBlockId, `instEqualityWorkBool,
     `instEqualityWorkCFGSite, `instEqualityWorkDeclId, `instEqualityWorkEarlyTy,
     `instEqualityWorkFieldId, `instEqualityWorkFnId, `instEqualityWorkName,
     `instEqualityWorkOccurrence, `instEqualityWorkOrigin, `instEqualityWorkPlace,
     `instEqualityWorkPlaceId, `instEqualityWorkSSAReadLiteral, `instEqualityWorkSSAValue,
     `instEqualityWorkSTy, `instEqualityWorkList, `instEqualityWorkOperationCheck
    ].any (fun op => name == ns ++ op)) ||
  (owner == some (ns ++ `KeyIndex) &&
    [`BlockIndex.build, `BlockIndex.find, `KeyBuckets.build, `KeyBuckets.find,
     `KeyIndex.build, `KeyIndex.buildUnique, `KeyIndex.find, `KeySet.build, `KeySet.contains,
     `KeySet.insert, `KeySet.requireMember, `checkDistinctIndexed, `dedupIndexed,
     `instDistinctKeyBindingNode, `instDistinctKeyBlockId, `instDistinctKeyFnId,
     `instDistinctKeyNat, `instDistinctKeyOccurrence, `instDistinctKeyOrigin,
     `instDistinctKeyPlaceId
    ].any (fun op => name == ns ++ op)) ||
  (owner == some `ConcreteSpec.Spec.NameTrie &&
    [`ConcreteSpec.NameTrie.lookup, `ConcreteSpec.NameTrie.insert,
     `ConcreteSpec.NameTrie.key].contains name)

private def metersEquality (env : Environment) (name : Name) : Bool :=
  let ns := `Concrete.Memory.SSARenamingCheck
  reviewedPrimitive env name ||
    ([`KeyIndex.build, `KeyIndex.buildUnique, `KeyIndex.find, `TrieIndex.buildWith,
      `checkDistinctIndexed, `KeySet.build, `KeySet.insert, `KeySet.requireMember,
      `reach, `reachUsing, `flood].any fun op => privateToUserName name == ns ++ op)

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
    if !denied callee && !reviewedPrimitive env callee &&
        callee != `Concrete.Memory.SSARenamingCheck.EqualityWork.charge && (env.getProjectionFnInfo? callee).isSome then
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

/-- These compiler primitives bypass their logical recursion. The Nat
operations use runtime integer limbs, and Lean.Name.hash reads a cached hash.
Budgeting the Nat operands is a separate obligation from bounding traversal. -/
private def toolchainPrimitive (name : Name) : Bool :=
  [`Nat.ble, `Nat.add, `Nat.sub, `Lean.Name.hash, `Nat.log2, `Array.size, `String.utf8ByteSize].contains name

/-- The recursive definitions below pay per step, including loops paid by
their callees. Literal operands are reserved later in checkOperands.
Generated case projections are listed separately in boundedDependency. -/
private def reviewedRecursion (parent name : Name) : Bool :=
  let check := `Concrete.Memory.SSARenamingCheck
  let static := `Concrete.Memory.SSAStaticCheck
  let parent := privateToUserName parent
  (name == `List.brecOn &&
    (parent == `ConcreteSpec.NameTrie.indexDeclarations ||
      parent == `ConcreteSpec.StageInterface.SurfacePreparation.bodyContextWithWork ||
      parent == `ConcreteSpec.StageInterface.SurfacePreparation.declarationOriginsWithWork ||
      parent == `ConcreteSpec.StageInterface.SurfacePreparation.reverseRowsWithWork ||
      parent == `ConcreteSpec.StageInterface.SurfacePreparation.body1WithWork ||
      parent == `ConcreteSpec.Admission.emitSelectionWithWork ||
      parent == `ConcreteSpec.IndexedContext.snapshotRowsWithWork ||
      parent == `ConcreteSpec.StageInterface.convertCoreRowsFrom ||
      [`ConcreteSpec.StageInterface.rowWithWork, `ConcreteSpec.StageInterface.findBindingWithWork,
       `ConcreteSpec.StageInterface.locatedRowsWithWork, `ConcreteSpec.StageInterface.relatedWithWork].contains parent ||
      [static ++ `matchFunctionAdds, static ++ `checkFrameRows].contains parent ||
      [`checkBlocks, `checkFunctions, `checkPlanRows, `walk, `indexClosureRows,
       `CheckEnv.checkBindings, `CheckEnv.ofSlotsMetered, `checkOperands,
       `Terminal.checkParams, `Terminal.checkSlots, `Terminal.checkPlaces
      ].any (fun op => parent == check ++ op))) ||
  (parent == `ConcreteSpec.StageInterface.SurfacePreparation.expr1WithWork &&
    name == `ConcreteSpec.Surface1.Expr.brecOn) ||
  (parent == static ++ `equalLayout && name == `ConcreteSpec.StageInterface.Layout.brecOn) ||
  (parent == `ConcreteSpec.IndexedContext.bitsWithWork && name == `Nat.brecOn) ||
  (parent == check ++ `flood && name == `Nat.brecOn) ||
  (parent == check ++ `argumentEvents && name == `Concrete.Interfaces.Args.brecOn)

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
  -- These derived enum decisions compare constructor tags. The payload
  -- comparisons in the guard plan and incoming slots are reserved at their
  -- call sites before the decisions execute.
  let tagEquality := [`Concrete.Interfaces.instDecidableEqCheckDisposition,
    `Concrete.Interfaces.instDecidableEqStorageClass, `Concrete.Interfaces.instDecidableEqReadMode,
    `ConcreteSpec.Core.instDecidableEqIntTy, `ConcreteSpec.Core.instDecidableEqTrapKind].contains parent
  let paidEquality :=
    (parent == `Concrete.Memory.SSAStaticCheck.readsValue && name == `instDecidableEqNat) ||
    ([`Concrete.Memory.SSAStaticCheck.guardShapePlan, `Concrete.Memory.SSAStaticCheck.targetGuardPlan].contains parent &&
      [`instDecidableEqNat, `ConcreteSpec.Core.instDecidableEqBlockId].contains name) ||
    (parent == check ++ `checkIncomingSlots && name == `ConcreteSpec.Core.instDecidableEqPlaceId) ||
    (parent == check ++ `starts && name == `ConcreteSpec.Core.instDecidableEqBlockId)
  -- The only string comparison in the diagnostic pre-scan is with the
  -- fixed spelling `abort`. The pre-scan charges its bytes at that call.
  (parent == `ConcreteSpec.StageInterface.SurfacePreparation.bodyContextWithWork._f &&
    name == `instDecidableEqString) ||
  -- This projection recognizes only the outer expression constructor.
  (parent == `ConcreteSpec.Surface1.Expr.materialized._sparseCasesOn_1 &&
    name == `ConcreteSpec.Surface1.Expr.rec) ||
  -- The only string comparisons at these sites use fixed grammar spellings.
  (name == `instDecidableEqString &&
    [`ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface1WithWork,
     `ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface1WithWork._aux_1,
     `ConcreteSpec.StageInterface.SurfacePreparation.body1WithWork._f,
     `ConcreteSpec.StageInterface.SurfacePreparation.checkBinderWithWork].contains parent) ||
  -- The same fixed reservation tables are charged at the declaration and binder checks.
  (name == `ConcreteSpec.Surface0.instDecidableUnreservedLocalName &&
    [`ConcreteSpec.StageInterface.SurfacePreparation.checkDeclaration,
     `ConcreteSpec.StageInterface.SurfacePreparation.checkBinderWithWork].contains parent) ||
  -- One Var comparison per visited binding. Every converted Slice 0 row
  -- reserves work for its two possible operand spans and the final reversal.
  (parent == `ConcreteSpec.StageInterface.findBindingWithWork._f &&
    name == `ConcreteSpec.instDecidableEqVar) ||
  (parent == `ConcreteSpec.StageInterface.locatedRowsWithWork._f &&
    [`List.map, `List.reverse].contains name) ||
  -- A successful evidence row reserves its final reversal before recursion.
  (parent == `ConcreteSpec.Admission.emitSelectionWithWork._f && name == `List.reverse) ||
  -- A Core context snapshot and carrier conversion reserve reversal as they visit rows.
  (name == `List.reverse &&
    [`ConcreteSpec.IndexedContext.snapshotRowsWithWork._f,
     `ConcreteSpec.StageInterface.convertCoreRowsFrom._f].contains parent) ||
  -- The key worker accounts for the width of each small-divisor operation.
  (parent == `ConcreteSpec.IndexedContext.bitsWithWork._f &&
    [`Nat.div, `Nat.mod, `Nat.modCore, `Nat.beq].contains name) ||
  (parent == `ConcreteSpec.StageInterface.AdmissionView.programWithWork && name == `Nat.mul) ||
  singleCase || paidEquality || (tagEquality && name == `instDecidableEqNat) ||
    (parent == `Concrete.Memory.SSAStaticCheck.orderSources && name == `Nat.beq) ||
    (name == `Nat.mul &&
      [check ++ `reachUsing, `ConcreteSpec.NameTrie.indexDeclarations._f,
       `ConcreteSpec.StageInterface.SurfacePreparation.declaredWithWork,
       `ConcreteSpec.StageInterface.SurfacePreparation.resolveLocalWithWork,
       `ConcreteSpec.StageInterface.SurfacePreparation.extendLocalsWithWork].contains parent) ||
    ([`Concrete.Memory.SSAStaticCheck.equalFields._sparseCasesOn_1,
      `Concrete.Memory.SSAStaticCheck.equalFields._sparseCasesOn_2].contains parent &&
      name == `ConcreteSpec.StageInterface.LayoutFields.rec) ||
    (name == `List.rec &&
      ([`Terminal.checkParams._sparseCasesOn_3, `Terminal.checkParams._sparseCasesOn_4,
        `checkLoad._sparseCasesOn_1, `supportedInstruction._sparseCasesOn_1,
        `supportedInstruction._sparseCasesOn_4].any (fun op => parent == check ++ op) ||
       [`Concrete.Memory.ReferenceSSA.classifyPlainAdd._sparseCasesOn_3,
        `Concrete.Memory.ReferenceSSA.classifyPlainAdd._sparseCasesOn_6].contains parent)) ||
    (name == `Concrete.Interfaces.Args.rec &&
      [`Concrete.Memory.ReferenceSSA.classifyPlainAdd._sparseCasesOn_7,
       `Concrete.Memory.ReferenceSSA.classifyPlainAdd._sparseCasesOn_8].contains parent) ||
    (name == `List.append &&
      [check ++ `instructionEvents, check ++ `argumentEvents._f].contains parent) ||
    (name == `List.flatMap && [check ++ `instructionEvents, check ++ `terminatorEvents].contains parent)

private partial def traversals (names : List Name) (seen : NameSet := {}) (path : List Name := []) :
    MetaM (NameSet × List (List Name)) := do
  let env ← getEnv
  let mut seen := seen
  let mut findings := []
  for name in names do
    if boundedDependency env (path.head?.getD .anonymous) name ||
        (path.head?.any (fun parent => reviewedRecursion parent name)) then continue
    if privateToUserName name == `Concrete.Memory.SSARenamingCheck.evaluateBindingRequirements then
      if path.head? != some `Concrete.Memory.SSARenamingCheck.bindingRequirementsMetered then
        findings := (name :: path).reverse :: findings
      continue
    if seen.contains name then continue
    seen := seen.insert name
    if denied name || recursiveEliminator env name || equalityDictionary env name then
      findings := (name :: path).reverse :: findings
      continue
    if reviewedPrimitive env name || toolchainPrimitive name then continue
    let (visited, found) ← traversals (← dependencies name) seen (name :: path)
    seen := visited
    findings := found ++ findings
  return (seen, findings)

private def audit (plant : Option Name) : MetaM Unit := do
  let ns := `Concrete.Memory.SSARenamingCheck
  let roots := plant.elim [ns ++ `checkRenaming, ns ++ `checkProducerRenaming,
    `ConcreteSpec.NameTrie.indexDeclarations,
    `ConcreteSpec.IndexedContext.bindWithWork,
    `ConcreteSpec.IndexedContext.markWithWork,
    `ConcreteSpec.IndexedContext.snapshotWithWork,
    `ConcreteSpec.StageInterface.AdmissionView.programWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.bodyContext,
    `ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface1WithWork,
    `ConcreteSpec.StageInterface.AdmissionView.renderWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.declaredWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.resolveLocalWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.extendLocalsWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.expr1WithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.declarationOriginsWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.reverseRowsWithWork] (fun name => [name])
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
