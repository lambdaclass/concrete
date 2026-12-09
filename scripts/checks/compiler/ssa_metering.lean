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
  name == `ConcreteSpec.WorkM.result ||
  name == `ConcreteSpec.WorkM.cost ||
  name == `ConcreteSpec.WorkM.account ||
  name == `ConcreteSpec.WorkM.finish ||
  [`ConcreteSpec.WorkM.casesOn, `ConcreteSpec.WorkM.rec,
   `ConcreteSpec.WorkM.recOn].contains name ||
  name == `ConcreteSpec.NameTrie.key ||
  [`ConcreteSpec.NameTrie.lookup, `ConcreteSpec.NameTrie.insert,
   `ConcreteSpec.NameTrie.indexDeclarations].contains name ||
  name == `ConcreteSpec.IndexedContext.snapshot ||
  name == `ConcreteSpec.IndexedContext.lookupWithWork ||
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
  (privateToUserName name == `ConcreteSpec.Admission.packBatch && binder == `program) ||
  ([`ConcreteSpec.Admission.dischargeRow, `ConcreteSpec.Admission.rowFromConditions].contains
    (privateToUserName name) && binder == `language) ||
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
  (owner == some `ConcreteSpec.Spec.Work &&
    [`ConcreteSpec.WorkM.instMonad, `ConcreteSpec.WorkM.bind,
     `ConcreteSpec.WorkM.attach, `ConcreteSpec.WorkM.loop].contains name) ||
  (owner == some (ns ++ `KeyIndex) &&
    [`BlockIndex.build, `BlockIndex.find, `KeyBuckets.build, `KeyBuckets.find,
     `KeyIndex.build, `KeyIndex.buildUnique, `KeyIndex.find, `KeySet.build, `KeySet.contains,
     `KeySet.insert, `KeySet.requireMember, `checkDistinctIndexed, `dedupIndexed,
     `instDistinctKeyBindingNode, `instDistinctKeyBlockId, `instDistinctKeyFnId,
     `instDistinctKeyNat, `instDistinctKeyOccurrence, `instDistinctKeyOrigin,
     `instDistinctKeyPlaceId
    ].any (fun op => name == ns ++ op)) ||
  -- The Nat key encoder reserves its word and bit work before computing. It is the body of
  -- the reviewed Nat, PlaceId and BlockId instances, which a caller projecting
  -- `DistinctKey.pathM` reaches directly.
  (owner == some (ns ++ `KeyIndex) && privateToUserName name == ns ++ `natKeyM) ||
  (owner == some `ConcreteSpec.Spec.Slice1Context &&
    privateToUserName name == `ConcreteSpec.PackedVars.keyAt) ||
  (owner == some `ConcreteSpec.Admission.Early &&
    privateToUserName name == `ConcreteSpec.Admission.coreTableAt) ||
  (owner == some `ConcreteSpec.Spec.NameTrie &&
    [`ConcreteSpec.NameTrie.encode, `ConcreteSpec.NameTrie.lookupName,
     `ConcreteSpec.NameTrie.insertName].contains name)

private def metersEquality (env : Environment) (name : Name) : Bool :=
  let ns := `Concrete.Memory.SSARenamingCheck
  reviewedPrimitive env name ||
    ([`KeyIndex.build, `KeyIndex.buildUnique, `KeyIndex.find, `TrieIndex.buildWith,
      `checkDistinctIndexed, `KeySet.build, `KeySet.insert, `KeySet.requireMember,
      `reach, `reachUsing, `flood].any fun op => privateToUserName name == ns ++ op)

private partial def scan (term : Expr) (seen : List Name := []) (strict : Bool := false) : MetaM (List Name) := do
  if (← isProof term) || (← isType term) then return seen
  match term with
  | .lam name type body info =>
    withLocalDecl name info type fun arg => scan (body.instantiate1 arg) seen strict
  | .letE name type value body nondep =>
    let seen ← if strict then
      let unusedAction := !body.hasLooseBVar 0 && (← whnf (← inferType value)).isAppOf `ConcreteSpec.WorkM
      scan value (if unusedAction then `SSAMetering.discardedAction :: seen else seen) strict
    else pure seen
    withLetDecl name type value (fun arg => scan (body.instantiate1 arg) seen strict) nondep
  | .fvar id =>
    if let some value := (← id.getDecl).value? then scan value seen strict else return seen
  | .mdata _ body => scan body seen strict
  | .proj `ConcreteSpec.WorkM 0 body =>
    scan body (`ConcreteSpec.WorkM.result :: seen) strict
  | .proj `ConcreteSpec.WorkM 1 body =>
    scan body (`ConcreteSpec.WorkM.cost :: seen) strict
  | .proj _ _ body =>
    let reduced ← withTransparency .default (whnf term)
    let seen ← if strict then scan body seen strict else pure seen
    if reduced == term then scan body seen strict else scan reduced seen strict
  | .app .. =>
    let fn := term.getAppFn
    let callee := fn.constName?.getD .anonymous
    if let some (index, arity) := transportValue callee then
      if let some value := term.getAppArgs[index]? then
        let mut names ← scan value seen strict
        for arg in term.getAppArgs.toList.drop arity do
          names ← scan arg names strict
        return names
    let env ← getEnv
    let projection := env.getProjectionFnInfo? callee
    -- Inspect the action and continuation of a WorkM bind as written.
    -- Unfolding this class projection exposes the monad implementation's fields.
    let workBind := callee == `Bind.bind && term.getAppArgs[0]?.any fun monad =>
      monad.isConstOf `ConcreteSpec.WorkM ||
        (monad.isAppOf `ExceptT &&
          (monad.getAppArgs[1]?.bind Expr.constName?) == some `ConcreteSpec.WorkM)
    if !denied callee && !reviewedPrimitive env callee &&
        callee != `Concrete.Memory.SSARenamingCheck.EqualityWork.charge && !workBind then
      if projection.any (fun info => !strict || info.fromClass) then
        let reduced ← withTransparency .default (whnf term)
        if reduced != term then return ← scan reduced seen strict
    let mut names ← scan fn seen strict
    let mut type ← inferType fn
    let erasedParameters := match env.find? callee with
      | some (.ctorInfo info) => info.numParams
      | _ => (projection.map (·.numParams)).getD 0
    for (arg, index) in term.getAppArgs.toList.zipIdx do
      let .forallE binder domain body _ ← whnf type | throwError "invalid application {term}"
      -- A Work equality operation charges the decision procedure with its
      -- EqualityWork dictionary, which is still scanned.
      unless index < erasedParameters || specificationArgument callee binder ||
          (metersEquality env callee &&
            (domain.isAppOf `DecidableEq || domain.isAppOf `BEq)) do
        names ← scan arg names strict
      type := body.instantiate1 arg
    return names
  | .const name _ => return name :: seen
  | _ => return seen

private inductive Mutation where
  | canceledLength (owner : Name)
  | reverseBody
  | discardedWork
  | discardedCost
  | nestedRootFinish
  | repackOperand
  | discardedLoopWork
  | reverseAccumulator
  | reverseCoreRows
  | unusedLength
  | unusedAction
  | bareNameKey
  | reencodePackedLookup
  | projectLookupPair
  | forcedContext
  | finishBodyContext

private def Mutation.owner : Mutation → Name
  | .nestedRootFinish => `ConcreteSpec.StageInterface.AdmissionInput.prepare
  | .repackOperand => `ConcreteSpec.IndexedContext.inspectBindingTypeWithWork
  | .canceledLength owner => owner
  | .reverseCoreRows => `ConcreteSpec.StageInterface.convertCoreRowsFrom._f
  | .reverseAccumulator | .discardedLoopWork => `ConcreteSpec.Admission.emitSelectionWork._f
  | .forcedContext => `ConcreteSpec.StageInterface.projectPosition
  | .reencodePackedLookup | .projectLookupPair => `ConcreteSpec.IndexedContext.lookupPackedWithWork
  | .reverseBody | .discardedWork | .discardedCost | .unusedLength | .unusedAction | .bareNameKey | .finishBodyContext =>
    `ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface1WithWork

private def doubleReverse (rows : Expr) : MetaM Expr := do
  let backwards ← mkAppM ``List.reverse #[rows]
  mkAppM ``List.reverse #[backwards]

private def sourceProgramArg (args : Array Expr) : MetaM Expr := do
  let some src ← args.findM? (fun arg => do
    pure ((← inferType arg).isAppOf `ConcreteSpec.Surface1.SourceProgram))
    | throwError "public preparation control has no Slice 1 source"
  pure src

private def mutateSource (args : Array Expr) (body : Expr)
    (rewrite : Expr → MetaM Expr) : MetaM Expr := do
  let srcName := `ConcreteSpec.Surface1.SourceProgram
  let src ← sourceProgramArg args
  let field (fieldName : Name) := mkAppM (srcName ++ fieldName) #[src]
  let rebuilt ← mkAppM (srcName ++ `mk)
    #[← field `decls, ← field `name, ← field `nameSpan, ← rewrite (← field `body), ← field `closeBrace]
  pure (body.replaceFVar src rebuilt)

private def mutate (mutation : Mutation) (args : Array Expr) (body : Expr) : MetaM Expr := do
  match mutation with
  | .canceledLength owner =>
    let some rows ← args.findM? (fun arg => do pure ((← inferType arg).isAppOf `List))
      | throwError m!"metering control has no list argument in {owner}"
    let unpaid ← mkAppM ``List.length #[rows]
    -- The extra traversal contributes zero to the reported work.
    let delta ← mkAppM ``Nat.sub #[unpaid, unpaid]
    if (← inferType body).isAppOf `ConcreteSpec.WorkM then
      let unpaidWork ← mkAppM `ConcreteSpec.WorkM.charge #[delta]
      let next ← withLocalDeclD `ignored (mkConst ``Unit) fun ignored =>
        mkLambdaFVars #[ignored] body
      return ← mkAppM `ConcreteSpec.WorkM.bind #[unpaidWork, next]
    let value ← mkAppM ``Prod.fst #[body]
    let work ← mkAppM ``Prod.snd #[body]
    let spent ← mkAppM ``Nat.add #[work, delta]
    mkAppM ``Prod.mk #[value, spent]
  | .nestedRootFinish =>
    mkAppM `ConcreteSpec.WorkM.finish #[← mkAppM `ConcreteSpec.WorkM.pure #[body]]
  | .discardedCost =>
    let rows ← mkAppM `ConcreteSpec.Surface1.SourceProgram.body #[← sourceProgramArg args]
    let walked ← mkAppM `ConcreteSpec.WorkM.reverse #[rows]
    let discarded ← mkAppM `ConcreteSpec.WorkM.pure #[.proj `ConcreteSpec.WorkM 1 walked]
    let next ← withLocalDeclD `width (mkConst ``Nat) fun width => do
      let empty ← mkAppM ``Nat.ble #[width, mkNatLit 0]
      let extra ← mkAppM `ConcreteSpec.WorkM.charge #[mkNatLit 1]
      let afterCharge ← withLocalDeclD `charged (mkConst ``Unit) fun charged =>
        mkLambdaFVars #[charged] body
      let nonempty ← mkAppM `ConcreteSpec.WorkM.bind #[extra, afterCharge]
      mkLambdaFVars #[width] (← mkAppM ``cond #[empty, body, nonempty])
    mkAppM `ConcreteSpec.WorkM.bind #[discarded, next]
  | .repackOperand =>
    let some x ← args.findM? (fun arg => do
      pure ((← inferType arg).isConstOf `ConcreteSpec.Var))
      | throwError "operand repacking control has no identity"
    let packed ← mkAppM `ConcreteSpec.IndexedContext.packVar #[x]
    let next ← withLocalDeclD `packed (mkConst `ConcreteSpec.PackedVar) fun key => do
      let cached ← mkAppM `ConcreteSpec.IndexedContext.lookupPackedWithWork #[args[0]!, key]
      let planted := body.replace fun term =>
        if term.isAppOfArity `ConcreteSpec.IndexedContext.lookupPackedWithWork 2 then some cached
        else none
      if planted == body then throwError "operand repacking control did not replace a lookup"
      mkLambdaFVars #[key] planted
    mkAppM `ConcreteSpec.WorkM.bind #[packed, next]
  | .reverseBody => mutateSource args body doubleReverse
  | .discardedWork =>
    mutateSource args body fun rows => do
      let backwards ← mkAppM `ConcreteSpec.WorkM.reverse #[rows]
      let restored ← mkAppM `ConcreteSpec.WorkM.bind #[backwards,
        ← withLocalDeclD `backwards (← inferType rows) fun arg => do
          mkLambdaFVars #[arg] (← mkAppM `ConcreteSpec.WorkM.reverse #[arg])]
      mkAppM `ConcreteSpec.WorkM.result #[restored]
  | .reverseAccumulator | .reverseCoreRows =>
    let lists ← args.filterM fun arg => do pure ((← inferType arg).isAppOf `List)
    let some acc := lists[1]?
      | throwError "reversal control has no accumulator"
    pure (body.replaceFVar acc (← doubleReverse acc))
  | .discardedLoopWork =>
    let lists ← args.filterM fun arg => do pure ((← inferType arg).isAppOf `List)
    let some acc := lists[1]? | throwError "loop work control has no accumulator"
    let walked ← mkAppM `ConcreteSpec.WorkM.reverse #[acc]
    let unchanged ← mkAppM `ConcreteSpec.WorkM.pure #[acc]
    let next ← withLocalDeclD `discarded (← inferType acc) fun reversed =>
      mkLambdaFVars #[reversed] unchanged
    let unpaid ← mkAppM `ConcreteSpec.WorkM.bind #[walked, next]
    let projected ← mkAppM `ConcreteSpec.WorkM.result #[unpaid]
    let planted := body.replaceFVar acc projected
    if planted == body then throwError "loop work control did not replace the accumulator"
    pure planted
  | .unusedLength =>
    let rows ← mkAppM `ConcreteSpec.Surface1.SourceProgram.body #[← sourceProgramArg args]
    let unpaid ← mkAppM ``List.length #[rows]
    pure (.letE `unused (mkConst ``Nat) unpaid body true)
  | .unusedAction =>
    let rows ← mkAppM `ConcreteSpec.Surface1.SourceProgram.body #[← sourceProgramArg args]
    let unpaid ← mkAppM `ConcreteSpec.WorkM.reverse #[rows]
    pure (.letE `unused (← inferType unpaid) unpaid body true)
  | .bareNameKey =>
    let spelling ← mkAppM `ConcreteSpec.Surface1.SourceProgram.name #[← sourceProgramArg args]
    let name ← mkAppM `ConcreteSpec.Name.mk #[spelling]
    let unpaid ← mkAppM `ConcreteSpec.NameTrie.key #[name]
    pure (.letE `unused (← inferType unpaid) unpaid body true)
  | .finishBodyContext =>
    let preparation := `ConcreteSpec.StageInterface.SurfacePreparation
    let rows ← mkAppM `ConcreteSpec.Surface1.SourceProgram.body #[← sourceProgramArg args]
    let measured ← mkAppM (preparation ++ `bodyContextWithWork) #[rows]
    let unpaid ← mkAppM (preparation ++ `bodyContext) #[rows]
    let replacement ← mkAppM `ConcreteSpec.WorkM.pure #[unpaid]
    let planted := body.replace fun term => if term == measured then some replacement else none
    if planted == body then throwError "finish control did not replace the measured diagnostic pre-scan"
    pure planted
  | .reencodePackedLookup =>
    let some key ← args.findM? (fun arg => do
      pure ((← inferType arg).isConstOf `ConcreteSpec.PackedVar))
      | throwError "packed lookup control has no packed identity"
    let cached ← mkAppM `ConcreteSpec.PackedVar.encoded #[key]
    let identity ← mkAppM `ConcreteSpec.PackedVar.identity #[key]
    let env ← getEnv
    let encoder := env.constants.fold (init := none) fun found name _ =>
      if privateToUserName name == `ConcreteSpec.IndexedContext.keyWork then some name else found
    let some encoder := encoder | throwError "packed lookup control cannot find the encoder"
    let encoded ← mkAppM encoder #[identity]
    let next ← withLocalDeclD `encoded (← inferType cached) fun bits => do
      let planted := body.replace fun term => if term == cached then some bits else none
      if planted == body then throwError "packed lookup control did not replace the cached path"
      mkLambdaFVars #[bits] planted
    mkAppM `ConcreteSpec.WorkM.bind #[encoded, next]
  | .projectLookupPair =>
    let #[ctx, key] := args | throwError "pair projection control needs a context and key"
    let path ← mkAppM `ConcreteSpec.PackedVar.encoded #[key]
    let entries ← mkAppM `ConcreteSpec.IndexedContext.entries #[ctx]
    let measured ← mkAppM `ConcreteSpec.NameTrie.lookup #[path, entries]
    let result ← mkAppM ``Prod.fst #[measured]
    mkAppM `ConcreteSpec.WorkM.pure #[result]
  | .forcedContext =>
    let some row := args[0]? | throwError "position projection control has no discharge argument"
    let env ← getEnv
    let owner := env.constants.fold (init := none) fun found name _ =>
      if privateToUserName name == `ConcreteSpec.IndexedContext.PendingDischarge.context then
        some name
      else found
    let some field := owner | throwError "position projection control cannot read the indexed context"
    let indexed ← mkAppM field #[row]
    let context ← mkAppM `ConcreteSpec.IndexedContext.snapshot #[indexed]
    pure (.letE `unused (← inferType context) context body true)

private def dependencies (name : Name) (strict : Bool) (mutation : Option Mutation) : MetaM (List Name) := do
  let env ← getEnv
  let some info := env.find? name | return []
  let replacement ← Compiler.CSimp.replaceConstant? env
    (mkConst name (info.levelParams.map Level.param))
  let runtime := (Compiler.getImplementedBy? env name).toList ++
    (replacement.bind Expr.constName?).toList
  match info with
  | .defnInfo defn =>
    if let some plant := mutation.filter (fun item => item.owner == privateToUserName name) then
      lambdaTelescope defn.value fun args body => do
        scan (← mutate plant args body) runtime strict
    else
      scan defn.value runtime strict
  | .opaqueInfo defn => scan defn.value runtime strict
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
  let zst := `Concrete.SSA.ZSTErasure
  let parent := privateToUserName parent
  (name == `List.brecOn &&
    (parent == `ConcreteSpec.NameTrie.indexDeclarationsWork ||
      parent == `ConcreteSpec.NameTrie.lookupWithWork ||
      parent == `ConcreteSpec.NameTrie.insertWithWork ||
      parent == `ConcreteSpec.StageInterface.SurfacePreparation.bodyContextFrom ||
      parent == `ConcreteSpec.StageInterface.SurfacePreparation.declarationOriginsWithWork ||
      parent == `ConcreteSpec.StageInterface.SurfacePreparation.body0Work ||
      parent == `ConcreteSpec.WorkM.reverseInto ||
      parent == `ConcreteSpec.IndexedContext.incrementPath ||
      parent == `ConcreteSpec.Admission.emitSelectionWork ||
      parent == `ConcreteSpec.IndexedContext.snapshotRowsWithWork ||
      parent == `ConcreteSpec.StageInterface.convertCoreRowsFrom ||
      [`ConcreteSpec.IndexedContext.readAtomsWithWork,
       `ConcreteSpec.StageInterface.packAtomKeys,
       `ConcreteSpec.StageInterface.packBindingsFrom,
       `ConcreteSpec.IndexedContext.emitPendingWithWork,
       `ConcreteSpec.StageInterface.operandSpanWithWork,
       `ConcreteSpec.StageInterface.straightOperationsFrom,
       `ConcreteSpec.StageInterface.bindingOriginsFrom].contains parent ||
      [`ConcreteSpec.StageInterface.rowWithWork, `ConcreteSpec.StageInterface.findBindingWithWork,
       `ConcreteSpec.StageInterface.locatedRowsWithWork, `ConcreteSpec.StageInterface.relatedWithWork].contains parent ||
      [static ++ `matchFunctionAdds, static ++ `checkFrameRows].contains parent ||
      [`checkBlocks, `checkFunctions, `checkPlanRows, `walk, `indexClosureRows,
       `CheckEnv.checkBindings, `CheckEnv.ofSlotsMetered, `checkOperands,
       `Terminal.checkParams, `Terminal.checkSlots, `Terminal.checkPlaces
      ].any (fun op => parent == check ++ op))) ||
  (parent == `ConcreteSpec.StageInterface.SurfacePreparation.expr0Work &&
    name == `ConcreteSpec.Surface0.Expr.brecOn) ||
  (parent == `ConcreteSpec.StageInterface.SurfacePreparation.expr1Work &&
    name == `ConcreteSpec.Surface1.Expr.brecOn) ||
  (parent == static ++ `equalLayout && name == `ConcreteSpec.StageInterface.Layout.brecOn) ||
  (name == `Nat.brecOn &&
    parent == `ConcreteSpec.StageInterface.earlyLiteralBytes) ||
  (parent == check ++ `flood && name == `Nat.brecOn) ||
  -- Zero-sized discovery pays one tick per visited row, trie node or frontier entry.
  (name == `List.brecOn &&
    [`trieRead, `trieWrite, `scanOps, `scanBlocks, `seedRoots, `seedLinks, `reachRoots,
     `reachTokens, `components, `memberRows, `fileActions, `replayActions, `rootStates,
     `tokenStates, `claimTargets, `claimComponents, `functionsProposal
    ].any (fun op => parent == zst ++ op)) ||
  (name == `Nat.brecOn && [`expand, `claimFrom].any (fun op => parent == zst ++ op)) ||
  (parent == check ++ `argumentEvents && name == `Concrete.Interfaces.Args.brecOn)

/-- Generated case projections consume one constructor. Plain-add
classification uses a fixed pattern of two Args constructors and a list shape
test. Load matching inspects a single body head. Binding event append prefixes contain at most two events each, and
the call and return cases traverse at most one optional destination or read. -/
private def boundedDependency (env : Environment) (parent name : Name) : Bool :=
  let parent := privateToUserName parent
  let check := `Concrete.Memory.SSARenamingCheck
  let singleCase := name.toString.endsWith ".casesOn" &&
    name.getPrefix != `ConcreteSpec.WorkM &&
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
  (parent == `ConcreteSpec.StageInterface.SurfacePreparation.bodyContextFrom._f &&
    name == `instDecidableEqString) ||
  -- This projection recognizes only the outer expression constructor.
  (parent == `ConcreteSpec.Surface1.Expr.materialized._sparseCasesOn_1 &&
    name == `ConcreteSpec.Surface1.Expr.rec) ||
  -- The only string comparisons at these sites use fixed grammar spellings.
  (name == `instDecidableEqString &&
    [`ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface0Work._aux_1,
     `ConcreteSpec.StageInterface.SurfacePreparation.body0Work._f,
     `ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface1WithWork._aux_1,
     `ConcreteSpec.StageInterface.SurfacePreparation.body1RowWithWork,
     `ConcreteSpec.StageInterface.SurfacePreparation.checkBinderWithWork].contains parent) ||
  -- The same fixed reservation tables are charged at the declaration and binder checks.
  (name == `ConcreteSpec.Surface0.instDecidableUnreservedLocalName &&
    [`ConcreteSpec.StageInterface.SurfacePreparation.body0Work._aux_1,
     `ConcreteSpec.StageInterface.SurfacePreparation.checkDeclarationWork,
     `ConcreteSpec.StageInterface.SurfacePreparation.checkBinderWithWork].contains parent) ||
  -- Refusal rendering compares identities only after checking their widths.
  ([`ConcreteSpec.StageInterface.hasBinding, `ConcreteSpec.StageInterface.hasBinding._lam_0].contains parent &&
    [`ConcreteSpec.instDecidableEqVar, `Nat.beq].contains name) ||
  -- These projected types describe early operands; the corresponding evaluator is unused.
  (name == `ConcreteSpec.StageInterface.earlyOperands &&
    [`ConcreteSpec.StageInterface.earlySafety.match_3,
     `ConcreteSpec.StageInterface.earlyOperationWorkSize.match_1].contains parent) ||
  -- The early safety check looks at an outer expression tag. Its integer
  -- descriptor reserves the input width and a fixed maximum of eight bytes.
  (parent == `ConcreteSpec.StageInterface.earlySafety._sparseCasesOn_4 &&
    name == `ConcreteSpec.StageInterface.EarlyExpr.rec) ||
  (parent == `ConcreteSpec.StageInterface.earlyIntRead &&
    [`ConcreteSpec.Core.toBits, `ConcreteSpec.Core.IntTy.byteSize,
     `ConcreteSpec.Core.instDecidableEqIntTy].contains name) ||
  (parent == `ConcreteSpec.StageInterface.earlyLiteralBytes._f &&
    [`Nat.div, `Nat.mod, `Nat.modCore, `UInt8.ofNat].contains name) ||
  (parent == `ConcreteSpec.IndexedContext.requireStraightTypeWithWork &&
    name == `ConcreteSpec.instDecidableEqTy) ||
  (parent == `ConcreteSpec.IndexedContext.permitsAdditionWithWork &&
    [`ConcreteSpec.instDecidableEqIntTy, `ConcreteSpec.IntTy.min, `ConcreteSpec.IntTy.max].contains name) ||

  (parent == `ConcreteSpec.StageInterface.CoreInput.decodePacked &&
    name == `ConcreteSpec.Core.instDecidableEqSliceId) ||
  (name == `Array.push &&
    [`ConcreteSpec.StageInterface.AdmissionView.originTableWithWork,
     `ConcreteSpec.StageInterface.bindingOriginsFrom._f,
     `ConcreteSpec.StageInterface.appendOperation, `ConcreteSpec.PackedVars.append].contains parent) ||
  (name == `Nat.mul &&
    [`ConcreteSpec.IndexedContext.inferAtomTypeWithWork,
     `ConcreteSpec.IndexedContext.knownAddWithWork,
     `ConcreteSpec.IndexedContext.permitsAdditionWithWork].contains parent) ||

  (parent == `ConcreteSpec.StageInterface.earlySafetyWithWork && name == `Nat.mul) ||
  (parent == `ConcreteSpec.Core.KeyConstruct.countsToward &&
    name == `ConcreteSpec.Core.instDecidableEqConstructKind) ||
  (parent == `ConcreteSpec.checkDeclarationWork && name == `ConcreteSpec.instDecidableEqName) ||
  (parent == `ConcreteSpec.IndexedContext.atomBoundsWithWork &&
    [`ConcreteSpec.IntTy.min, `ConcreteSpec.IntTy.max].contains name) ||
  (name == `ConcreteSpec.instDecidableEqIntTy && [
    `ConcreteSpec.IndexedContext.inferStraightAddWithWork,
    `ConcreteSpec.IndexedContext.knownAddWithWork].contains parent) ||
  (name == `ConcreteSpec.IntTy.inRange && [
    `ConcreteSpec.IndexedContext.inferAtomTypeWithWork,
    `ConcreteSpec.IndexedContext.knownAddWithWork].contains parent) ||
  singleCase || paidEquality || (tagEquality && name == `instDecidableEqNat) ||
    (parent == `Concrete.Memory.SSAStaticCheck.orderSources && name == `Nat.beq) ||
    (name == `Nat.mul &&
      parent == check ++ `reachUsing) ||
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

private def measuredEntry (root : Name) : Option (Name × Nat) :=
  match root with
  | `ConcreteSpec.StageInterface.CoreInput.checkStatic =>
    some (`ConcreteSpec.StageInterface.CoreInput.checkStaticWithWork, 2)
  | `ConcreteSpec.Admission.checkInput =>
    some (`ConcreteSpec.Admission.checkInputWithWork, 2)
  | `ConcreteSpec.StageInterface.AdmissionInput.prepare =>
    some (`ConcreteSpec.StageInterface.AdmissionInput.prepareWithWork, 2)
  | `ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface0 =>
    some (`ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface0Work, 1)
  | `ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface1 =>
    some (`ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface1WithWork, 1)
  | _ => none

private def rootDependencies (root entry : Name) (arity : Nat)
    (mutation : Option Mutation) : MetaM (Option (List Name)) := do
  let env ← getEnv
  let some (.defnInfo info) := env.find? root | return none
  let replacement ← Compiler.CSimp.replaceConstant? env
    (mkConst root (info.levelParams.map Level.param))
  if (Compiler.getImplementedBy? env root).isSome || replacement.isSome then return none
  lambdaTelescope info.value fun args body => do
    let body ← match mutation.filter (fun item => item.owner == root) with
      | some plant => mutate plant args body
      | none => pure body
    unless body.isAppOfArity `ConcreteSpec.WorkM.finish 2 do return none
    let measured := body.getAppArgs[1]!
    unless measured.isAppOfArity entry arity &&
        measured.getAppArgs == args.extract 0 arity do return none
    return some (← scan measured [] true)

private partial def containsWorkPair (type : Expr) : MetaM Bool := do
  let reduced ← whnf type
  if reduced.isAppOfArity `Prod 2 then
    if (← whnf reduced.getAppArgs[1]!).isConstOf `Nat then return true
  if reduced.isAppOf `Option || reduced.isAppOf `Except || reduced.isAppOf `Prod then
    return ← reduced.getAppArgs.anyM containsWorkPair
  return false

private def returnsWorkPair (env : Environment) (name : Name) : MetaM Bool := do
  let some (.defnInfo info) := env.find? name | return false
  forallTelescopeReducing info.type fun _ result => containsWorkPair result

-- Cache only local dependency scans. Every root and planted control still
-- walks the graph independently, including caller-sensitive checks.
private abbrev DependencyCache := IO.Ref (NameMap (List Name))

private partial def traversals (cache : DependencyCache) (names : List Name) (seen : NameSet := {}) (path : List Name := [])
    (strict : Bool := false) (mutation : Option Mutation := none) :
    MetaM (NameSet × List (List Name)) := do
  let env ← getEnv
  let mut seen := seen
  let mut findings := []
  for name in names do
    let operation := privateToUserName name
    -- Reject re-encoding and discarded actions at each use, even on a visited edge.
    if [`ConcreteSpec.IndexedContext.keyWork, `ConcreteSpec.IndexedContext.packVar,
        `SSAMetering.discardedAction].contains operation then
      findings := (name :: path).reverse :: findings
      continue
    if boundedDependency env (path.head?.getD .anonymous) name ||
        (path.head?.any (fun parent => reviewedRecursion parent name)) then continue
    if privateToUserName name == `Concrete.Memory.SSARenamingCheck.evaluateBindingRequirements then
      if path.head? != some `Concrete.Memory.SSARenamingCheck.bindingRequirementsMetered then
        findings := (name :: path).reverse :: findings
      continue
    if seen.contains name then continue
    seen := seen.insert name
    let workPair ← if strict then returnsWorkPair env name else pure false
    if denied name || workPair || recursiveEliminator env name || equalityDictionary env name then
      findings := (name :: path).reverse :: findings
      continue
    if reviewedPrimitive env name || toolchainPrimitive name then continue
    let deps ← match if path.isEmpty then measuredEntry name else none with
      | none =>
        if strict && !(mutation.any fun item => item.owner == operation) then
          if let some deps := (← cache.get).find? name then
            pure deps
          else
            let deps ← dependencies name true none
            cache.modify (·.insert name deps)
            pure deps
        else
          dependencies name strict mutation
      | some (entry, arity) =>
        let some deps ← rootDependencies name entry arity mutation
          | pure [`ConcreteSpec.WorkM.finish]
        pure deps
    let (visited, found) ← traversals cache deps seen (name :: path) strict mutation
    seen := visited
    findings := found ++ findings
  return (seen, findings)

private def audit (cache : DependencyCache) (plant : Option Name) : MetaM Unit := do
  let ns := `Concrete.Memory.SSARenamingCheck
  let roots := plant.elim [ns ++ `checkRenaming, ns ++ `checkProducerRenaming,
    `Concrete.SSA.ZSTErasure.proposal,
    `ConcreteSpec.Admission.checkInput,
    `ConcreteSpec.Admission.checkInputWithWork,
    `ConcreteSpec.StageInterface.CoreInput.checkStatic,
    `ConcreteSpec.StageInterface.CoreInput.checkStaticWithWork,
    `ConcreteSpec.StageInterface.AdmissionView.checkPositionsWithWork,
    `ConcreteSpec.NameTrie.indexDeclarationsWork,
    `ConcreteSpec.IndexedContext.lookupPackedWithWork,
    `ConcreteSpec.IndexedContext.bindPackedWithWork,
    `ConcreteSpec.IndexedContext.markPackedWithWork,
    `ConcreteSpec.IndexedContext.snapshotWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.bodyContextWithWork,
    `ConcreteSpec.StageInterface.AdmissionInput.prepare,
    `ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface0,
    `ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface1,
    `ConcreteSpec.StageInterface.AdmissionView.renderWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.declaredWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.resolveLocalWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.extendLocalsWithWork,
    `ConcreteSpec.StageInterface.SurfacePreparation.declarationOriginsWithWork] (fun name => [name])
  let mut seen : NameSet := {}
  for root in roots do
    let strict := (`ConcreteSpec).isPrefixOf root
    unless (← getEnv).contains root do
      throwError m!"missing metering audit root {root}"
    let (visited, operations) ← traversals cache [root] (if strict then {} else seen) [] strict
    seen := visited
    for operation in operations.reverse do
      logError m!"unmetered SSA traversal in {root}: {String.intercalate " → " (operation.drop 1 |>.map toString)}"

private def auditMutation (cache : DependencyCache) (root : Name) (mutation : Mutation) (operation : Name) : MetaM Unit := do
  let (_, findings) ← traversals cache [root] {} [] true (some mutation)
  let paths := findings.map (List.map privateToUserName)
  unless paths.length == 1 && paths.any (fun path => path.head? == some root &&
      path.contains mutation.owner && path.getLast? == some operation) do
    throwError m!"expected only {operation} from {root} through {mutation.owner}, found {paths}"

private def runAudit (plant : Option Name) : MetaM Unit :=
  withTheReader Core.Context (fun ctx => {ctx with maxHeartbeats := 0}) do
    let cache ← IO.mkRef {}
    audit cache plant
    if plant.isNone then
      auditMutation cache `ConcreteSpec.Admission.checkInput
        (.canceledLength `ConcreteSpec.Admission.emitKnownRowsWithWork) `List.length
      auditMutation cache `ConcreteSpec.StageInterface.CoreInput.checkStatic
        (.canceledLength `ConcreteSpec.StageInterface.convertCoreRows) `List.length
      auditMutation cache `ConcreteSpec.StageInterface.CoreInput.checkStatic .reverseCoreRows `List.reverse
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare .reverseBody `List.reverse
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare .unusedLength `List.length
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare
        .unusedAction `SSAMetering.discardedAction
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare .discardedWork `ConcreteSpec.WorkM.result
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare
        .discardedCost `ConcreteSpec.WorkM.cost
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare
        .nestedRootFinish `ConcreteSpec.WorkM.finish
      auditMutation cache `ConcreteSpec.Admission.checkInput
        .repackOperand `ConcreteSpec.IndexedContext.packVar
      auditMutation cache `ConcreteSpec.Admission.checkInput .discardedLoopWork `ConcreteSpec.WorkM.result
      auditMutation cache `ConcreteSpec.Admission.checkInput
        .reencodePackedLookup `ConcreteSpec.IndexedContext.keyWork
      auditMutation cache `ConcreteSpec.Admission.checkInput .projectLookupPair `ConcreteSpec.NameTrie.lookup
      auditMutation cache `ConcreteSpec.Admission.checkInput .reverseAccumulator `List.reverse
      auditMutation cache `ConcreteSpec.Admission.checkInput .forcedContext `ConcreteSpec.IndexedContext.snapshot
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare .bareNameKey `ConcreteSpec.NameTrie.key
      auditMutation cache `ConcreteSpec.StageInterface.AdmissionInput.prepare
        .finishBodyContext `ConcreteSpec.WorkM.finish

elab "#ssa_metering" : command => liftTermElabM (runAudit none)

elab "#ssa_metering_plant" name:ident : command =>
  liftTermElabM (runAudit (some name.getId))

end SSAMetering
