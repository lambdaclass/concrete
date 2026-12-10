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
    -- `measured` reads neither: they only pin its result, and compiled code calls
    -- `measured._redArg` with the check and the budget alone.
    (name == ns ++ `measured && (binder == `units || binder == `value)) ||
    ([ `meteredMap, `meteredFilter, `meteredFilterMapWith, `meteredFilterMapOption,
       `meteredFlatMap, `meteredAll, `meteredAny, `requireEach, `meteredFoldr, `meteredFoldl].any (fun op => name == ns ++ op) &&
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
     `meteredDedup, `meteredDedupFacts, `meteredFoldr, `meteredFoldl, `measured,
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
    ].any (fun op => name == ns ++ op))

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
  -- A local definition is scanned where it is used. `let` in `do` elaborates to a
  -- non-dependent `let`, whose value `value?` hides unless asked for it.
  | .fvar id =>
    if let some value := (← id.getDecl).value? (allowNondep := true) then scan value seen
    else return seen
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
their callees. Literal operands are reserved later in checkOperands. `checkArgs` ticks once per
argument and `checkBindings` once per binding; each step of `checkPlaces` starts with
`checkPlace`, which ticks first.
Generated case projections are listed separately in boundedDependency. -/
private def reviewedRecursion (parent name : Name) : Bool :=
  let check := `Concrete.Memory.SSARenamingCheck
  let static := `Concrete.Memory.SSAStaticCheck
  let parent := privateToUserName parent
  (name == `List.brecOn &&
    ([static ++ `matchFunctionAdds, static ++ `checkFrameRows].contains parent ||
      [`checkBlocks, `checkFunctions, `checkPlanRows, `walk, `indexClosureRows, `checkBindings,
       `CheckEnv.checkBindings, `CheckEnv.ofSlotsMetered, `checkOperands,
       `Terminal.checkParams, `Terminal.checkSlots, `checkPlaces
      ].any (fun op => parent == check ++ op))) ||
  (parent == static ++ `equalLayout && name == `ConcreteSpec.StageInterface.Layout.brecOn) ||
  (parent == check ++ `flood && name == `Nat.brecOn) ||
  ((parent == check ++ `argumentEvents || parent == check ++ `checkArgs) &&
    name == `Concrete.Interfaces.Args.brecOn)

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
  singleCase || paidEquality || (tagEquality && name == `instDecidableEqNat) ||
    (parent == `Concrete.Memory.SSAStaticCheck.orderSources && name == `Nat.beq) ||
    (parent == check ++ `reachUsing && name == `Nat.mul) ||
    -- A cached reservation's units: two runtime products, and the units of the fact's type,
    -- which walk its module path once; the reservation charges at least that many units.
    (parent == check ++ `BindingTally.units && [`Nat.mul, check ++ `tyUnits].contains name) ||
    ([`Concrete.Memory.SSAStaticCheck.equalFields._sparseCasesOn_1,
      `Concrete.Memory.SSAStaticCheck.equalFields._sparseCasesOn_2].contains parent &&
      name == `ConcreteSpec.StageInterface.LayoutFields.rec) ||
    (name == `List.rec &&
      -- checkLifetime._sparseCasesOn_3 (also the head test of checkAssign.match_1) and
      -- checkBindings._sparseCasesOn_3 test one List constructor of the current row; their minor
      -- premises do not use the recursive hypothesis. Admitted under the coordinator's 2026-12-09
      -- metering threat model (accidental unmetered work in reviewed sources): each split is a
      -- single constructor test, and the recursion it guards (checkBindings) ticks per binding.
      ([`Terminal.checkParams._sparseCasesOn_3, `Terminal.checkParams._sparseCasesOn_4,
        `checkLifetime._sparseCasesOn_3, `checkBindings._sparseCasesOn_3,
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

/-- The binding-requirement evaluators. Each walks the graph or its cached rows for a query and
is admitted only after the reservation that charged that query. -/
private def evaluator (name : Name) : Bool :=
  [`evaluateBindingRequirements, `evaluateCachedRequirements].any fun op =>
    privateToUserName name == `Concrete.Memory.SSARenamingCheck ++ op

/-- The reservations that return the query they charged: the reference's, the first fact's (which
builds the cache) and a later fact's from the cache. Their own bodies are audited like any other
dependency; `bindingRequirementsMetered_eq_first` and `bindingRequirementsMetered_eq_charged`
prove their units equal to the reference's. -/
private def reservation (name : Name) : Bool :=
  [`reserveBlocks, `reserveFirst, `reserveCached].any fun op =>
    privateToUserName name == `Concrete.Memory.SSARenamingCheck ++ op

/-- `term` is a projection of a variable in `reserved`. -/
private partial def fromReservation (reserved : List FVarId) : Expr → Bool
  | .fvar id => reserved.contains id
  | .proj _ _ body | .mdata _ body => fromReservation reserved body
  | term =>
    [`Subtype.val, `Prod.fst, `Prod.snd].any (term.isAppOfArity · 3) &&
      fromReservation reserved term.appArg!

/-- Every evaluator application in `term` takes as its query (its last argument) a projection of
the value a reservation returned to an enclosing `bind`: the evaluation reads that result, so in
`CheckM` it runs only after the reservation succeeded. `reserved` lists the variables bound to
reservation results. An evaluator used other than applied to all its arguments is refused. Proofs
and types are not compiled and are skipped. -/
private partial def evaluatesReserved (term : Expr) (reserved : List FVarId := []) : MetaM Bool := do
  if (← isProof term) || (← isType term) then return true
  match term with
  | .lam name type body info =>
    withLocalDecl name info type fun arg => evaluatesReserved (body.instantiate1 arg) reserved
  | .letE name type value body nondep =>
    unless ← evaluatesReserved value reserved do return false
    withLetDecl name type value (fun arg => evaluatesReserved (body.instantiate1 arg) reserved) nondep
  | .mdata _ body | .proj _ _ body => evaluatesReserved body reserved
  | .const name _ => return !evaluator name
  | .app .. =>
    let fn := term.getAppFn
    let args := term.getAppArgs
    let callee := fn.constName?.getD .anonymous
    if evaluator callee then
      let some query := args.back? | return false
      let arity ← forallTelescope (← inferType fn) fun binders _ => pure binders.size
      unless args.size == arity && fromReservation reserved query do return false
      return ← args.pop.allM (evaluatesReserved · reserved)
    if callee == `Bind.bind && args.size == 6 && reservation (args[4]!.getAppFn.constName?.getD .anonymous) then
      if let .lam name type body info := args[5]! then
        unless ← (args.extract 0 5).allM (evaluatesReserved · reserved) do return false
        return ← withLocalDecl name info type fun arg =>
          evaluatesReserved (body.instantiate1 arg) (arg.fvarId! :: reserved)
    (fn :: args.toList).allM (evaluatesReserved · reserved)
  | _ => return true

private def evaluatesReservedIn (parent : Name) : MetaM Bool := do
  match (← getEnv).find? parent with
  | some (.defnInfo defn) => evaluatesReserved defn.value
  | _ => return false

private partial def traversals (names : List Name) (seen : NameSet := {}) (path : List Name := []) :
    MetaM (NameSet × List (List Name)) := do
  let env ← getEnv
  let mut seen := seen
  let mut findings := []
  for name in names do
    if boundedDependency env (path.head?.getD .anonymous) name ||
        (path.head?.any (fun parent => reviewedRecursion parent name)) then continue
    if evaluator name then
      let admitted ← match path.head? with
        | some parent => evaluatesReservedIn parent
        | none => pure false
      unless admitted do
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
