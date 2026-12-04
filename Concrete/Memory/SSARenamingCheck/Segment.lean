import Concrete.Memory.SSARenamingCheck.Ordinary
import Concrete.Memory.ReferenceSSARegisterTotal
import Concrete.Memory.SSAStaticCheck

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA ReferenceSSA.Register SSARenaming

variable {slice : Slice} {profile : Profile}

private def blockAt (site : Occurrence) {graph : EarlySSAGraph slice}
    (blocks : BlockIndex graph.blocks) (id : BlockId) :
    CheckM { block : EarlySSABlock slice // graph.blocks.find? (·.id == id) = some block } := do
  requireSome ⟨``SegmentRenames, 1⟩ site (← blocks.find site id)

private theorem blockId {graph : EarlySSAGraph slice} {id block}
    (found : graph.blocks.find? (·.id == id) = some block) : block.id = id :=
  eq_of_beq (Array.find?_some (p := fun (b : EarlySSABlock slice) => b.id == id) found)

private theorem blockMember {graph : EarlySSAGraph slice} {id block}
    (found : graph.blocks.find? (·.id == id) = some block) : block ∈ graph.blocks.toList := by
  simpa using Array.mem_of_find?_eq_some found

private theorem fetchAfter {α : Type} {prelude tail : List α} {op : α} :
    (prelude ++ op :: tail)[prelude.length]? = some op := by
  rw [List.getElem?_append_right (Nat.le_refl _), Nat.sub_self]
  rfl

private structure Cursor (ssa : EarlySSA slice profile) (fn : FnId)
    (graph : EarlySSAGraph slice) where
  block : EarlySSABlock slice
  found : graph.blocks.find? (·.id == block.id) = some block
  reversed : Body slice
  offset : Nat
  offsetEq : offset = reversed.length
  rest : Body slice
  origins : List Origin
  whole : block.body = reversed.reverse ++ rest
  env : CheckEnv slice
  defined : List Nat
  resume : CheckEnv slice
  traps : List BlockId
  trapsNodup : traps.Nodup

private def Cursor.prelude {ssa : EarlySSA slice profile} {fn graph}
    (cursor : Cursor ssa fn graph) : Body slice := cursor.reversed.reverse

private theorem Cursor.offset_eq_prelude {ssa : EarlySSA slice profile} {fn graph}
    (cursor : Cursor ssa fn graph) : cursor.offset = cursor.prelude.length := by
  simp [Cursor.prelude, cursor.offsetEq]

private def checkOverflowTrap (site : Occurrence) (graph : EarlySSAGraph slice) (blocks : BlockIndex graph.blocks) (origin : Origin)
    (edge : CFGEdge (TypedRead slice)) (seen : List BlockId) :
    CheckM { trap : EarlySSABlock slice //
      graph.blocks.find? (·.id == edge.target) = some trap ∧ edge.arguments = [] ∧
      trap.params = [] ∧ trap.body = [] ∧ trap.ending = .trap .overflow origin ∧
      edge.target ∉ seen } := do
  let trapSite : Occurrence := ⟨site.fn, edge.target, .trap⟩
  -- Each guard is proved from its own fetched branch and trap shape.
  -- The seen list separately enforces the producer's one-trap-per-guard allocation,
  -- including two guards with the same lexical origin.
  let fresh ← requireAbsent ⟨``ResidualGuard, 1⟩ trapSite edge.target seen
  let trap ← blockAt trapSite blocks edge.target
  let args ← require ⟨``ResidualGuard, 1⟩ trapSite edge.arguments.isEmpty
  let params ← require ⟨``ResidualGuard, 1⟩ trapSite trap.val.params.isEmpty
  let body ← require ⟨``ResidualGuard, 1⟩ trapSite trap.val.body.isEmpty
  tick trapSite
  match ending : trap.val.ending with
  | .trap kind actual =>
    let kindEq ← require ⟨``ResidualGuard, 1⟩ trapSite (kind = .overflow)
    let originEq ← requireEq ⟨``ResidualGuard, 1⟩ trapSite actual origin
    return ⟨trap.val, trap.property, List.isEmpty_iff.mp args.down, List.isEmpty_iff.mp params.down,
      List.isEmpty_iff.mp body.down, by rw [ending, kindEq.down, originEq.down], fresh.down⟩
  | _ => reject ⟨``ResidualGuard, 1⟩ trapSite

private structure Continuation (memory : EarlyMem slice profile) (fn : FnId)
    (origin : Origin) {t : IntTy} (dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t))
    (sum : SSAValue EarlyTy ((EarlyLowering slice).intTy t))
    (after : CheckEnv slice) (edge : CFGEdge (TypedRead slice)) (next : EarlySSABlock slice) where
  param : SSAValue EarlyTy ((EarlyLowering slice).intTy t)
  env : CheckEnv slice
  leading : Body slice
  tail : Body slice
  whole : next.body = leading ++ tail
  store : leading = (match dst.storage with
    | .materialized => [.located origin (.assign dst.logical (.value param))]
    | .virtual => [])
  dest : ResidualDestination (language := sliceLanguage slice) origin dst next param env.rho
  rename : ResidualAddContinuation memory fn after.rho dst sum param edge next env.rho

private def carryMetered (site : Occurrence) (classes : AList PlaceId StorageClass)
    (env : CheckEnv slice) (skip : Option PlaceId) :
    CheckM { result : List (PlaceId × TypedRead slice) //
      result = carryBindings classes env.rho skip } :=
  meteredFilterMapWith site (fun (root, _) =>
      if skip == some root then none else (env.rho root).map (root, ·))
    (fun (root, _) => do
      let equal ← meteredBEq site skip (some root)
      if hit : equal.val = true then
        have same := equal.property.symm.trans hit
        return ⟨none, by simp [same]⟩
      else
        have same : ¬(skip == some root) = true := fun eq => hit (equal.property.trans eq)
        let read ← meteredLookup site root env.bindings
        return ⟨read.val.map (root, ·), by simp [same, CheckEnv.rho, CheckEnv.lookup, read.property]⟩)
    classes

private def checkContinuation (memory : EarlyMem slice profile) (site : Occurrence)
    (origin : Origin) {t : IntTy} (dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t))
    (checked : PlaceChecked memory site.fn dst)
    (sum : SSAValue EarlyTy ((EarlyLowering slice).intTy t))
    (after : CheckEnv slice) (edge : CFGEdge (TypedRead slice)) (next : EarlySSABlock slice) :
    CheckM (Continuation memory site.fn origin dst sum after edge next) := do
  tick site
  match params : next.params with
  | [] => reject ⟨``ResidualAddContinuation, 1⟩ site
  | ⟨firstTy, first⟩ :: rest =>
    let ht ← requireEq ⟨``ResidualAddContinuation, 1⟩ site firstTy ((EarlyLowering slice).intTy t)
    have ht := ht.down
    let param : SSAValue EarlyTy ((EarlyLowering slice).intTy t) := ht ▸ first
    tick site
    let table ← meteredLookup site site.fn memory.storage
    let classes := table.val.getD []
    have classesEq := congrArg (fun rows => rows.getD []) table.property
    let skip := if dst.storage = .virtual then some dst.logical.root else none
    let carried ← carryMetered site classes after skip
    let slotsResult ← meteredMap site (fun (root, value) => (root, value.1))
      (fun _ => pure ⟨_, rfl⟩) carried.val
    let slots := slotsResult.val
    let types ← meteredMap site Prod.snd (fun _ => pure ⟨_, rfl⟩) slots
    let successor ← meteredSucc site param.id
    let allocated ← meteredParams site types.val successor.val
    let fresh := allocated.val.1
    let expected : List (Sigma (SSAValue EarlyTy)) := ⟨_, ⟨param.id⟩⟩ :: fresh
    let arguments ← meteredMap site Prod.snd (fun _ => pure ⟨_, rfl⟩) carried.val
    let rule : RuleId := ⟨``ResidualAddContinuation, 1⟩
    let args ← requireListEqual rule site (requireEq rule site)
      edge.arguments (⟨_, .value sum⟩ :: arguments.val)
    let ps ← requireListEqual rule site (fun a b => do
      let same ← requireEq rule site (a.1, a.2.id) (b.1, b.2.id)
      return ⟨by
        obtain ⟨aTy, ⟨aId⟩⟩ := a
        obtain ⟨bTy, ⟨bId⟩⟩ := b
        have eq := same.down
        obtain ⟨rfl, rfl⟩ := Prod.mk.inj eq
        rfl⟩) next.params expected
    let ids ← meteredMap site (fun (p : Sigma (SSAValue EarlyTy)) => p.2.id)
      (fun _ => pure ⟨_, rfl⟩) next.params
    let unique ← checkDistinctIndexed rule site ids.val
    have argumentEq : edge.arguments = (continuationPlan classes after.rho dst sum param.id).arguments := by
      rw [args.down, arguments.property, carried.property]
      rfl
    have paramsEqual : next.params = (continuationPlan classes after.rho dst sum param.id).params := by
      rw [ps.down]
      simp only [expected, fresh, allocated.property, successor.property, allocatedParams_eq, types.property, slots, slotsResult.property, carried.property]
      rfl
    have slotsEq : slots = (carryBindings classes after.rho skip).map (fun (root, value) => (root, value.1)) :=
      slotsResult.property.trans (congrArg (List.map _) carried.property)
    have distinct : (next.params.map fun p => p.2.id).Nodup := ids.property ▸ unique.down
    let boundSlots ← CheckEnv.ofSlotsMetered site slots rest
    let base := boundSlots.val
    have restEq : rest = (allocFreshParams (slots.map Prod.snd) (param.id + 1)).1 := by
      have all := params.symm.trans paramsEqual
      rw [slotsEq]
      exact (List.cons.inj all).2
    have baseEq : base.rho = envFromSlots slots (allocFreshParams (slots.map Prod.snd) (param.id + 1)).1 :=
      (congrArg CheckEnv.rho boundSlots.property).trans
        ((CheckEnv.rho_ofSlots slots rest).trans (congrArg (envFromSlots slots) restEq))
    match storage : dst.storage with
    | .virtual =>
      let inserted ← base.insertMetered site dst.logical.root ⟨_, .value param⟩
      let env := inserted.val
      return ⟨param, env, [], next.body, rfl, by rw [storage],
        by
          change (match dst.storage with
            | .virtual => dst.logical.path = [] ∧ env.rho dst.logical.root = some ⟨_, .value param⟩
            | .materialized => _)
          rw [storage]
          exact ⟨checked.choose_spec.2.2.2 storage, by
            change env.rho dst.logical.root = _
            rw [show env = _ from inserted.property]
            rw [CheckEnv.rho_insert]
            simp [updateRho]⟩,
        ⟨by rw [← classesEq]; exact argumentEq, by rw [← classesEq]; exact paramsEqual, by
          rw [← classesEq]
          change env.rho = (continuationPlan classes after.rho dst sum param.id).env
          rw [show env = _ from inserted.property, CheckEnv.rho_insert, baseEq]
          unfold continuationPlan
          have eta : (⟨param.id⟩ : SSAValue EarlyTy ((EarlyLowering slice).intTy t)) = param := by
            cases param
            rfl
          simp only [slotsEq, skip, storage, ↓reduceIte, eta]
          rfl, distinct⟩⟩
    | .materialized =>
      let store ← checkAssign site origin dst.logical (.value param) next.body
      return ⟨param, base, [.located origin (.assign dst.logical (.value param))], store.val,
        store.property, by rw [storage], by
          change (match dst.storage with
            | .virtual => _
            | .materialized => next.body.head? = some (.located origin (.assign dst.logical (.value param))))
          rw [storage, store.property]
          rfl,
        ⟨by rw [← classesEq]; exact argumentEq, by rw [← classesEq]; exact paramsEqual, by
          rw [← classesEq]
          change base.rho = (continuationPlan classes after.rho dst sum param.id).env
          rw [baseEq]
          unfold continuationPlan
          simp only [slotsEq, skip, storage, reduceCtorEq, ↓reduceIte], distinct⟩⟩


private theorem Continuation.edgeTypes
    {memory : EarlyMem slice profile} {fn origin t dst sum after edge next}
    (cont : Continuation memory fn origin (t := t) dst sum after edge next) :
    edge.arguments.map Sigma.fst = List.map Sigma.fst next.params := by
  obtain ⟨args, params, _, _⟩ := cont.rename
  rw [args, params]
  unfold continuationPlan
  simp only [List.map_cons, allocFreshParams_types, List.map_map]
  rfl

private theorem Continuation.first
    {memory : EarlyMem slice profile} {fn origin t dst sum after edge next}
    (cont : Continuation memory fn origin (t := t) dst sum after edge next) :
    edge.arguments[0]? = some ⟨(EarlyLowering slice).intTy t, .value sum⟩ ∧
    next.params[0]? = some ⟨(EarlyLowering slice).intTy t, cont.param⟩ := by
  obtain ⟨args, params, _, _⟩ := cont.rename
  rw [args, params]
  exact ⟨rfl, by cases cont.param; rfl⟩

private structure GuardCheck (memory : EarlyMem slice profile) (site : Occurrence)
    (graph : EarlySSAGraph slice) (stored : EarlySSABlock slice)
    (origin : Origin) {t : IntTy} (dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t))
    (sum : SSAValue EarlyTy ((EarlyLowering slice).intTy t)) (flag : SSAValue EarlyTy (EarlyLowering slice).bool)
    (lhs rhs : SSARead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t))
    (after : CheckEnv slice) (seen : List BlockId) where
  edge : CFGEdge (TypedRead slice)
  next : EarlySSABlock slice
  found : graph.blocks.find? (·.id == next.id) = some next
  edgeFound : graph.blocks.find? (·.id == edge.target) = some next
  trap : BlockId
  freshTrap : trap ∉ seen
  cont : Continuation memory site.fn origin dst sum after edge next
  paired : graph.BlockGuardsAddWithOverflow stored t origin sum flag lhs rhs edge next cont.param

private def checkGuard (memory : EarlyMem slice profile) (site : Occurrence)
    (graph : EarlySSAGraph slice) (blocks : BlockIndex graph.blocks) (stored : EarlySSABlock slice)
    (origin : Origin) {t : IntTy} (dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t))
    (classified : PlaceChecked memory site.fn dst)
    (sum : SSAValue EarlyTy ((EarlyLowering slice).intTy t)) (flag : SSAValue EarlyTy (EarlyLowering slice).bool)
    (lhs rhs : SSARead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t))
    (distinct : sum.id ≠ flag.id)
    (last : stored.body.getLast? = some (.located origin (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)))
    (after : CheckEnv slice) (seen : List BlockId) :
    CheckM (GuardCheck memory site graph stored origin dst sum flag lhs rhs after seen) := do
  tick site
  match ending : stored.ending with
  | .branch test yes no =>
    let same ← requireEq ⟨``ResidualGuard, 1⟩ site test (.value flag)
    let trap ← checkOverflowTrap site graph blocks origin yes seen
    let next ← blockAt site blocks no.target
    EqualityWork.charge site (no.target, yes.target)
    let split ← require ⟨``ResidualGuard, 1⟩ site (no.target ≠ yes.target)
    let cont ← checkContinuation memory site origin dst classified sum after no next.val
    have nextId := blockId next.property
    have trapId := blockId trap.property.1
    return ⟨no, next.val, nextId.symm ▸ next.property, next.property, yes.target, trap.property.2.2.2.2.2, cont,
      distinct, last, yes, trap.val, by rw [ending, same.down], trap.property.2.1,
      blockMember trap.property.1, trapId, trap.property.2.2.1, trap.property.2.2.2.1,
      trap.property.2.2.2.2.1, blockMember next.property, nextId, by rw [nextId, trapId]; exact split.down,
      cont.edgeTypes, 0, cont.first⟩
  | _ => reject ⟨``ResidualGuard, 1⟩ site

private structure ResidualCheck (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (source : BlockId) (idx : Nat) (graph : EarlySSAGraph slice)
    (cursor : Cursor ssa fn graph) (inst : LocatedOp (MemoryInst (EarlyLowering slice))) where
  t : IntTy
  dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t)
  loads : Body slice
  sum : SSAValue EarlyTy ((EarlyLowering slice).intTy t)
  flag : SSAValue EarlyTy (EarlyLowering slice).bool
  lhs : SSARead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t)
  rhs : SSARead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t)
  afterReads : CheckEnv slice
  edge : CFGEdge (TypedRead slice)
  next : Cursor ssa fn graph
  param : SSAValue EarlyTy ((EarlyLowering slice).intTy t)
  checked : InstructionChecked memory fn inst.instruction
  noOrigins : cursor.origins = []
  consumed : cursor.rest =
    loads ++ [.located inst.origin (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)]
  nextOrigins : next.origins = next.block.boundaryOrigins
  leading : next.prelude = (match dst.storage with
    | .materialized => [.located inst.origin (.assign dst.logical (.value param))]
    | .virtual => [])
  renamed : InstRenames.ResidualAdd memory ssa fn source idx cursor.env.rho afterReads.rho inst loads
    t dst sum flag lhs rhs ⟨fn, cursor.block.id, .instruction (cursor.prelude.length + loads.length)⟩
    edge next.block param next.env.rho

private def checkResidual (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (tables : FunctionTables memory fn) (source : BlockId) (idx : Nat) {locals graph}
    (functionAt : AList.lookup ssa.functions fn = some (locals, graph))
    (blocks : BlockIndex graph.blocks)
    (unique : (graph.blocks.toList.map Block.id).Nodup)
    (supported : memory.SSAResidualChecksSupported = true)
    (cursor : Cursor ssa fn graph) (origin : Origin) (t : IntTy)
    (dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t))
    (lhs rhs : MemoryRead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t))
    (op : (EarlyLowering slice).operation (.arithmetic (.plain .add))
      [(EarlyLowering slice).intTy t, (EarlyLowering slice).intTy t] ((EarlyLowering slice).intTy t))
    (checks : List OperationCheck) (addresses : List (Sigma (MemoryPlace EarlyTy)))
    (active : ∃ c ∈ checks, c.disposition = .residual ∧ c.trap = .overflow)
    (sourceAt : memory.InstructionAt ⟨fn, source, .instruction idx⟩
      ⟨origin, .op dst op (.cons lhs (.cons rhs .nil)) checks addresses⟩) :
    CheckM (ResidualCheck memory ssa fn source idx graph cursor
      ⟨origin, .op dst op (.cons lhs (.cons rhs .nil)) checks addresses⟩) := do
  let site : Occurrence := ⟨fn, source, .instruction idx⟩
  let left ← checkRead memory site tables (.instOperand fn source idx 0) cursor.env lhs cursor.rest
  let right ← checkRead memory site tables (.instOperand fn source idx 1) left.envAfter rhs left.remaining
  let destination ← checkPlace memory site tables dst
  let addressFacts ← checkPlaces memory site tables addresses
  let add ← checkAdd site origin t left.value right.value right.remaining
  match sumEq : add.sum, flagEq : add.flag with
  | .reg sum, .reg flag =>
    let noOrigins ← require ⟨``ResidualGuard, 1⟩ site cursor.origins.isEmpty
    let empty ← require ⟨``ResidualGuard, 1⟩ site add.tail.isEmpty
    let combined ← meteredAppend site right.loads left.loads
    let loads := combined.val
    let emitted : SSAOp (EarlyLowering slice) :=
      .located origin (.addWithOverflow t (.reg sum) (.reg flag) left.value right.value)
    let opsResult ← meteredAppend site [emitted] loads
    let ops : Body slice := opsResult.val
    have consumed : cursor.rest = ops := by
      rw [show ops = _ from opsResult.property, show loads = _ from combined.property]
      have addition := add.consumed
      rw [sumEq, flagEq, List.isEmpty_iff.mp empty.down] at addition
      exact (left.consumed.trans (congrArg (left.loads ++ ·)
        (right.consumed.trans (congrArg (right.loads ++ ·) addition)))).trans (List.append_assoc ..).symm
    have stored : cursor.block.body = cursor.prelude ++ loads ++ [emitted] := by
      exact cursor.whole.trans ((congrArg (cursor.prelude ++ ·)
        (consumed.trans opsResult.property)).trans (List.append_assoc ..).symm)
    have last : cursor.block.body.getLast? = some emitted := by
      rw [stored, List.getLast?_append]
      rfl
    have distinct : sum.id ≠ flag.id := by
      have separated := add.disjoint
      rw [sumEq, flagEq] at separated
      exact separated
    let guard ← checkGuard memory site graph blocks cursor.block origin dst destination.down sum flag
      left.value right.value distinct last right.envAfter cursor.traps
    let fresh ← checkFresh site cursor.env cursor.defined ops
    let params ← mapRows site (fun p : Sigma (SSAValue EarlyTy) => p.2.id) guard.next.params
    eachRow site (fun id => do
      let _ ← requireAbsent ⟨``ResidualAddContinuation, 1⟩ site id fresh.val) params.val
    let reversed ← reverseRows site guard.cont.leading
    let leadingLength ← meteredLength site guard.cont.leading
    let defined ← meteredAppend site fresh.val params.val
    let next : Cursor ssa fn graph :=
      ⟨guard.next, guard.found, reversed.val, leadingLength.val,
        by simp [reversed.property, leadingLength.property], guard.cont.tail, guard.next.boundaryOrigins,
        by simpa only [reversed.property, List.reverse_reverse] using guard.cont.whole,
        guard.cont.env, defined.val, guard.cont.env, guard.trap :: cursor.traps,
        List.nodup_cons.mpr ⟨guard.freshTrap, cursor.trapsNodup⟩⟩
    return ⟨t, dst, loads, sum, flag, left.value, right.value, right.envAfter, guard.edge,
      next, guard.cont.param, ⟨destination.down, by
        intro read member
        change read ∈ [⟨_, lhs⟩, ⟨_, rhs⟩] at member
        rcases List.mem_cons.mp member with rfl | member
        · exact left.static
        · cases List.mem_singleton.mp member
          exact right.static, addressFacts.down⟩, List.isEmpty_iff.mp noOrigins.down, consumed.trans opsResult.property, rfl,
      by simpa [next, Cursor.prelude, reversed.property] using guard.cont.store, by
        refine ⟨sourceAt, ⟨lhs, rhs, left.envAfter.rho, left.loads, right.loads, .mk active,
          left.renamed, right.renamed, combined.property⟩, supported, ⟨rfl, ?_⟩,
          ?_, guard.cont.dest, guard.cont.rename, opsResult.property ▸ fresh.property.2⟩
        · exact ⟨locals, graph, cursor.block, cursor.prelude.length + loads.length,
            functionAt, AList.lookup_mem functionAt, cursor.found, blockMember cursor.found, rfl, rfl,
            by
              change cursor.prelude.length + loads.length + 1 = cursor.block.body.length
              rw [stored]
              exact (congrArg (· + 1) (List.length_append (as := cursor.prelude) (bs := loads))).symm.trans
                (List.length_append (as := cursor.prelude ++ loads) (bs := [emitted])).symm, by rw [stored, ← List.length_append]; exact fetchAfter,
            guard.edgeFound, unique, guard.paired⟩
        · intro ls g block j fnFound targetFound slot
          obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (functionAt.symm.trans fnFound))
          cases Option.some.inj (cursor.found.symm.trans targetFound)
          cases OccurrenceSlot.instruction.inj slot
          rw [stored]
          exact residualLoadInterval_append cursor.prelude loads emitted⟩
  | _, _ => reject ⟨``ResidualGuard, 1⟩ site

private theorem storedOrdinary {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph} (functionAt : AList.lookup ssa.functions fn = some (locals, graph))
    (cursor : Cursor ssa fn graph) {block idx inst} :
    let site : Occurrence := ⟨fn, block, .instruction idx⟩
    ∀ checked : OrdinaryCheck memory site idx cursor.env inst cursor.rest cursor.origins,
      Env.AvoidsDefs cursor.env.rho checked.ops → StoredInstRenaming memory ssa fn block idx inst := by
  intro site checked fresh
  refine ⟨locals, graph, cursor.block, cursor.prelude, checked.ops, checked.remaining,
    checked.dropped, cursor.env.rho, checked.after.rho, functionAt, cursor.found, ?_,
    checked.renamed, ?_⟩
  · exact cursor.whole.trans ((congrArg (cursor.prelude ++ ·) checked.consumed).trans
      (List.append_assoc ..).symm)
  · cases inst.instruction <;> first | exact fresh | trivial

private structure CheckedRemainder (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (source : BlockId) (idx : Nat) (graph : EarlySSAGraph slice)
    (cursor : Cursor ssa fn graph) (body : List (LocatedOp (MemoryInst (EarlyLowering slice)))) where
  final : Cursor ssa fn graph
  renamed : SegmentRenames memory ssa fn source idx cursor.env.rho body cursor.block cursor.prelude
    cursor.rest cursor.origins final.env.rho final.block final.prelude final.rest
  instructions : ∀ offset inst, body[offset]? = some inst →
    InstructionEvidence memory ssa fn source (idx + offset) inst

private theorem instructionAt {memory : EarlyMem slice profile} {fn locals graph}
    (functionAt : AList.lookup memory.functions fn = some (locals, graph))
    {source : EarlyMemBlock slice} (member : source ∈ graph.blocks.toList)
    {idx inst tail} (suffix : source.body.drop idx = inst :: tail) :
    memory.InstructionAt ⟨fn, source.id, .instruction idx⟩ inst := by
  refine ⟨locals, graph, source, idx, AList.lookup_mem functionAt, member, rfl, rfl, ?_⟩
  have first := congrArg (fun ops : List (LocatedOp (MemoryInst (EarlyLowering slice))) => ops[0]?) suffix
  rwa [List.getElem?_drop, Nat.add_zero] at first

private theorem advanceSource {α : Type} {body : List α} {idx inst tail}
    (suffix : body.drop idx = inst :: tail) : body.drop (idx + 1) = tail := by
  rw [← List.drop_drop, suffix]
  rfl

private theorem instructionsCons {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn block idx inst rest}
    (first : InstructionEvidence memory ssa fn block idx inst)
    (next : ∀ offset op, rest[offset]? = some op →
      InstructionEvidence memory ssa fn block (idx + 1 + offset) op) :
    ∀ offset op, (inst :: rest)[offset]? = some op →
      InstructionEvidence memory ssa fn block (idx + offset) op := by
  intro offset op fetched
  cases offset with
  | zero =>
    cases Option.some.inj fetched
    exact first
  | succ n =>
    rw [show idx + (n + 1) = idx + 1 + n by omega]
    exact next n op fetched

private structure CheckedStep (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (source : BlockId) (idx : Nat) (graph : EarlySSAGraph slice)
    (cursor : Cursor ssa fn graph) (inst : LocatedOp (MemoryInst (EarlyLowering slice))) where
  next : Cursor ssa fn graph
  evidence : InstructionEvidence memory ssa fn source idx inst
  prepend : ∀ {tail after ending prelude suffix},
    SegmentRenames memory ssa fn source (idx + 1) next.env.rho tail next.block next.prelude
      next.rest next.origins after ending prelude suffix →
    SegmentRenames memory ssa fn source idx cursor.env.rho (inst :: tail) cursor.block cursor.prelude
      cursor.rest cursor.origins after ending prelude suffix

private def checkStep (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (tables : FunctionTables memory fn) (source : BlockId) (idx : Nat) {locals graph}
    (functionAt : AList.lookup ssa.functions fn = some (locals, graph))
    (blocks : BlockIndex graph.blocks)
    (unique : (graph.blocks.toList.map Block.id).Nodup)
    (supported : memory.SSAResidualChecksSupported = true)
    (cursor : Cursor ssa fn graph) (origin : Origin) (inst : MemoryInst (EarlyLowering slice)) :
    memory.InstructionAt ⟨fn, source, .instruction idx⟩ ⟨origin, inst⟩ →
      CheckM (CheckedStep memory ssa fn source idx graph cursor ⟨origin, inst⟩) :=
  let site : Occurrence := ⟨fn, source, .instruction idx⟩
  let handle (inst : MemoryInst (EarlyLowering slice)) (view : ResidualPlainAddView slice inst) :
      memory.InstructionAt site ⟨origin, inst⟩ →
        CheckM (CheckedStep memory ssa fn source idx graph cursor ⟨origin, inst⟩) :=
    match inst, view with
    | _, .malformed _ => fun _ => reject ⟨``InstRenames.ResidualAdd, 1⟩ site
    | inst, .other ordinary => fun _ => do
      let checked ← checkOrdinary memory site tables idx cursor.env origin inst ordinary cursor.rest cursor.origins
      let fresh ← checkFresh site cursor.env cursor.defined checked.ops
      let reversed ← prependReversed site checked.ops cursor.reversed
      let length ← meteredLength site checked.ops
      let next : Cursor ssa fn graph :=
        { cursor with
          reversed := reversed.val
          offset := cursor.offset + length.val
          offsetEq := by simp [length.property, reversed.property, cursor.offsetEq, Nat.add_comm]
          rest := checked.remaining
          origins := checked.remainingOrigins
          env := checked.after
          defined := fresh.val
          whole := by
            simp only [reversed.property, List.reverseAux_eq, List.reverse_append, List.reverse_reverse]
            exact cursor.whole.trans ((congrArg (cursor.prelude ++ ·) checked.consumed).trans
              (List.append_assoc ..).symm) }
      return ⟨next, ⟨checked.static, .ordinary (storedOrdinary functionAt cursor checked fresh.property.2)⟩, by
        intro tail after ending prelude suffix rest
        have avoids : StoredInstFresh inst cursor.env.rho checked.ops := by
          cases inst <;> first | exact fresh.property.2 | trivial
        have eq : (cursor.rest, cursor.origins) =
            (checked.ops ++ checked.remaining, checked.dropped ++ checked.remainingOrigins) :=
          Prod.ext checked.consumed checked.consumedOrigins
        have nextPrelude : next.prelude = cursor.prelude ++ checked.ops := by
          simp [next, Cursor.prelude, reversed.property, List.reverse_append]
        rw [nextPrelude] at rest
        have renamed := SegmentRenames.ordinary checked.renamed avoids rest
        exact Eq.mpr (congrArg (fun (split : Body slice × List Origin) => SegmentRenames memory ssa fn source idx cursor.env.rho
          (⟨origin, inst⟩ :: tail) cursor.block cursor.prelude split.1 split.2 after ending prelude suffix)
          eq) renamed⟩
    | _, .residual t dst lhs rhs op checks addresses active => fun sourceAt => do
      let checked ← checkResidual memory ssa fn tables source idx functionAt blocks unique supported
        cursor origin t dst lhs rhs op checks addresses active sourceAt
      return ⟨checked.next, ⟨checked.checked, .residual checked.renamed checked.renamed.storedLoadPrefix⟩, by
        intro tail after ending prelude suffix rest
        have step := SegmentRenames.residual checked.renamed checked.leading checked.next.whole
          (checked.nextOrigins ▸ rest)
        have eq : (cursor.rest, cursor.origins) = (checked.loads ++
            [.located origin (.addWithOverflow checked.t (.reg checked.sum) (.reg checked.flag) checked.lhs checked.rhs)], []) :=
          Prod.ext checked.consumed checked.noOrigins
        exact Eq.mpr (congrArg (fun (split : Body slice × List Origin) => SegmentRenames memory ssa fn source idx cursor.env.rho
          (⟨origin, .op dst op (.cons lhs (.cons rhs .nil)) checks addresses⟩ :: tail)
          cursor.block cursor.prelude split.1 split.2 after ending prelude suffix)
          eq) step⟩
  fun sourceAt => do
    let classified ← (SSAStaticCheck.classifyResidualAddPlan site inst).run
    handle inst classified.val sourceAt

private def walk (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (tables : FunctionTables memory fn) {sourceLocals sourceGraph} {locals graph}
    (sourceAt : AList.lookup memory.functions fn = some (sourceLocals, sourceGraph))
    (functionAt : AList.lookup ssa.functions fn = some (locals, graph))
    (blocks : BlockIndex graph.blocks)
    (unique : (graph.blocks.toList.map Block.id).Nodup)
    (supported : memory.SSAResidualChecksSupported = true)
    (source : EarlyMemBlock slice) (member : source ∈ sourceGraph.blocks.toList)
    (idx : Nat) (cursor : Cursor ssa fn graph)
    (body : List (LocatedOp (MemoryInst (EarlyLowering slice)))) (suffix : source.body.drop idx = body) :
    CheckM (CheckedRemainder memory ssa fn source.id idx graph cursor body) :=
  match body with
  | [] => do
    let site : Occurrence := ⟨fn, cursor.block.id, .boundary 0⟩
    let empty ← require ⟨``SegmentRenames, 1⟩ site cursor.origins.isEmpty
    return ⟨cursor, by rw [List.isEmpty_iff.mp empty.down]; exact .done, (fun _ _ h => by cases h)⟩
  | ⟨origin, inst⟩ :: tail => do
    tick ⟨fn, source.id, .instruction idx⟩
    let checked ← checkStep memory ssa fn tables source.id idx functionAt blocks unique supported cursor origin inst
      (instructionAt sourceAt member suffix)
    let result ← walk memory ssa fn tables sourceAt functionAt blocks unique supported source member (idx + 1)
      checked.next tail (advanceSource suffix)
    return ⟨result.final, checked.prepend result.renamed, instructionsCons checked.evidence result.instructions⟩
termination_by structural body

/-- Result handed to the terminator checker, with the segment's proof and
its ending cursor. The terminator consumes precisely `suffix`. -/
structure CheckedSegment (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (source : BlockId) (witness : CheckWitness slice) where
  exit : SegmentExit slice
  suffix : Body slice
  traps : List BlockId
  trapsNodup : traps.Nodup
  stored : ∃ sourceGraph sourceBlock locals graph head consumed origins,
    memory.graphAt fn = some sourceGraph ∧
    sourceGraph.blocks.find? (·.id == source) = some sourceBlock ∧
    AList.lookup ssa.functions fn = some (locals, graph) ∧
    graph.blocks.find? (fun b => some b.id == witness.toRenamingWitness.blockMap source) = some head ∧
    graph.blocks.find? (·.id == exit.target.id) = some exit.target ∧
    exit.target.body = consumed ++ suffix ∧ consumed.length = exit.offset ∧
    head.boundaryOrigins = sourceBlock.boundaryOrigins ++ origins ∧
    SegmentRenames memory ssa fn source 0 (witness.toRenamingWitness.entryRho source)
      sourceBlock.body head [] head.body origins exit.env.rho exit.target consumed suffix ∧
    (∀ idx inst, sourceBlock.body[idx]? = some inst → InstructionEvidence memory ssa fn source idx inst)

/-- Extract the static and store-backed facts at a fetched source point. -/
theorem CheckedSegment.instruction {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn source witness sourceGraph sourceBlock idx inst}
    (checked : CheckedSegment memory ssa fn source witness)
    (graphAt : memory.graphAt fn = some sourceGraph)
    (blockAt : sourceGraph.blocks.find? (·.id == source) = some sourceBlock)
    (fetched : sourceBlock.body[idx]? = some inst) :
    InstructionEvidence memory ssa fn source idx inst := by
  obtain ⟨_, block, _, _, _, _, _, graphFound, blockFound, _, _, _, _, _, _, _, instructions⟩ := checked.stored
  cases Option.some.inj (graphAt.symm.trans graphFound)
  cases Option.some.inj (blockAt.symm.trans blockFound)
  exact instructions idx inst fetched

private def discharged (check : OperationCheck) : Bool :=
  check.disposition != .residual

private def supportedInstruction : MemoryInst (EarlyLowering slice) → Bool
  | .call _ _ _ checks => checks.all discharged
  | .op (opcode := opcode) (types := inputs) (ty := output) _ _ _ checks addresses =>
    checks.all discharged ||
      (decide (opcode = .arithmetic (.plain .add)) && addresses.isEmpty &&
        (match inputs, output with
        | [.scalar (.int lhs), .scalar (.int rhs)], .scalar (.int result) =>
          decide (lhs = result ∧ rhs = result)
        | _, _ => false) &&
        checks.all (fun check => discharged check || (check.trap == .overflow && check.discriminator == 0)))
  | _ => true

private def plainAddOpcode : Operator → Bool
  | .arithmetic (.plain .add) => true
  | _ => false

private theorem plainAddOpcode_eq (opcode : Operator) :
    plainAddOpcode opcode = decide (opcode = .arithmetic (.plain .add)) := by
  cases opcode with
  | read | named => rfl
  | arithmetic op =>
    cases op with
    | plain op => cases op <;> rfl
    | _ => rfl

private def checkSupportedInstruction (site : Occurrence) :
    (inst : MemoryInst (EarlyLowering slice)) →
      CheckM { result : Bool // result = supportedInstruction inst }
  | .call _ _ _ checks =>
    meteredAll site discharged (fun check => pure ⟨discharged check, rfl⟩) checks
  | .op (opcode := opcode) (types := inputs) (ty := output) _ _ _ checks addresses => do
    let inactive ← meteredAll site discharged (fun check => pure ⟨discharged check, rfl⟩) checks
    if h : inactive.val = true then
      return ⟨true, by simp [supportedInstruction, ← inactive.property, h]⟩
    else
      let signature := (match inputs, output with
        | [.scalar (.int lhs), .scalar (.int rhs)], .scalar (.int result) =>
          decide (lhs = result ∧ rhs = result)
        | _, _ => false)
      let eligible := plainAddOpcode opcode && addresses.isEmpty && signature
      if valid : eligible = true then
        let overflow ← meteredAll site
          (fun check => discharged check || (check.trap == .overflow && check.discriminator == 0))
          (fun check => do
            let zero ← meteredBEq site check.discriminator 0
            return ⟨discharged check || (check.trap == .overflow && zero.val), by rw [zero.property]⟩)
          checks
        return ⟨overflow.val, by
          have inactiveFalse := Bool.eq_false_iff.mpr h
          simp only [supportedInstruction, ← inactive.property, inactiveFalse, Bool.false_or]
          rw [← plainAddOpcode_eq]
          change overflow.val = (eligible && _)
          rw [valid, Bool.true_and]
          exact overflow.property⟩
      else
        return ⟨false, by
          have inactiveFalse := Bool.eq_false_iff.mpr h
          simp only [supportedInstruction, ← inactive.property, inactiveFalse, Bool.false_or]
          rw [← plainAddOpcode_eq]
          change false = (eligible && _)
          simp [Bool.eq_false_iff.mpr valid]⟩
  | .bind .. | .assign .. | .addWithOverflow .. | .beginLifetime .. | .endLifetime ..
  | .destructure .. => pure ⟨true, rfl⟩

/-- Check the whole-program residual policy once before walking its blocks. -/
def checkSegmentSupport (memory : EarlyMem slice profile) (site : Occurrence) :
    CheckM (PLift (memory.SSAResidualChecksSupported = true)) := do
  let supported ← meteredAll site
    (fun (_, _, graph) => graph.blocks.toList.all fun block =>
      block.body.all fun op => supportedInstruction op.instruction)
    (fun (fn, _, graph) => do
      let blocks ← meteredArrayRows site graph.blocks
      let checked ← meteredAll site
        (fun block => block.body.all fun op => supportedInstruction op.instruction)
        (fun block => meteredAll ⟨fn, block.id, .boundary 0⟩
          (fun op => supportedInstruction op.instruction)
          (fun op => checkSupportedInstruction ⟨fn, block.id, .boundary 0⟩ op.instruction)
          block.body)
        blocks.val
      return ⟨checked.val, by rw [checked.property, blocks.property]⟩)
    memory.functions
  let accepted ← require ⟨``Memory.SSAResidualChecksSupported, 1⟩ site (supported.val = true)
  return ⟨by
    rw [supported.property] at accepted
    unfold Memory.SSAResidualChecksSupported
    refine Eq.trans ?_ accepted.down
    apply congrArg (List.all memory.functions)
    funext row
    obtain ⟨fn, locals, graph⟩ := row
    apply congrArg (List.all graph.blocks.toList)
    funext block
    apply congrArg (List.all block.body)
    funext op
    cases op.instruction <;> rfl⟩

/-- Walk a source block using the graph and its checked uniqueness proof. -/
def checkStoredSegment (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (tables : FunctionTables memory fn) {sourceLocals sourceGraph locals graph}
    (sourceFound : AList.lookup memory.functions fn = some (sourceLocals, sourceGraph))
    (targetFound : AList.lookup ssa.functions fn = some (locals, graph))
    (blocks : BlockIndex graph.blocks)
    (unique : (graph.blocks.toList.map Block.id).Nodup)
    (sourceBlock : EarlyMemBlock slice) (member : sourceBlock ∈ sourceGraph.blocks.toList)
    (sourceBlockAt : sourceGraph.blocks.find? (·.id == sourceBlock.id) = some sourceBlock)
    (witness : CheckWitness slice) (witnessIndex : KeyIndex witness.entries)
    (supported : PLift (memory.SSAResidualChecksSupported = true))
    (seen : { traps : List BlockId // traps.Nodup }) :
    CheckM (CheckedSegment memory ssa fn sourceBlock.id witness) := do
  let source := sourceBlock.id
  let site : Occurrence := ⟨fn, source, .boundary 0⟩
  tick site
  let entry ← witnessIndex.find site source
  match found : entry.val with
  | none => reject ⟨``SegmentRenames, 1⟩ site
  | some (headId, env) =>
    have entryFound := entry.property.symm.trans found
    let head ← blockAt site blocks headId
    let headIdEq := blockId head.property
    let boundary ← stripPrefix ⟨``SegmentRenames, 1⟩ site
      sourceBlock.boundaryOrigins head.val.boundaryOrigins
    let origins := boundary.val
    let params ← mapRows site (fun p : Sigma (SSAValue EarlyTy) => p.2.id) head.val.params
    let cursor : Cursor ssa fn graph := ⟨head.val, headIdEq.symm ▸ head.property, [], 0, rfl, head.val.body,
      origins, rfl, env, params.val, env, seen.val, seen.property⟩
    let result ← walk memory ssa fn tables sourceFound targetFound blocks unique supported.down sourceBlock
      member 0 cursor sourceBlock.body rfl
    let final := result.final
    let prelude ← reverseRows site final.reversed
    return ⟨⟨final.env, final.defined, final.block, final.offset, final.resume⟩, final.rest,
      final.traps, final.trapsNodup, ⟨sourceGraph, sourceBlock, locals, graph, head.val, prelude.val, origins,
      congrArg (Option.map Prod.snd) sourceFound, sourceBlockAt, targetFound,
      by
        change graph.blocks.find? (fun b => some b.id == (AList.lookup witness.entries source).map Prod.fst) =
          some head.val
        rw [entryFound]
        exact head.property,
      final.found, by simpa only [prelude.property] using final.whole,
      by simpa only [prelude.property, Cursor.prelude] using final.offset_eq_prelude.symm, boundary.property,
      by
        have same : witness.toRenamingWitness.entryRho source = env.rho := by
          change ((AList.lookup witness.entries source).map Prod.snd |>.getD CheckEnv.empty).rho = env.rho
          rw [entryFound]
          rfl
        rw [same]
        rw [prelude.property]
        exact result.renamed,
      by
        intro idx inst found
        rw [← Nat.zero_add idx]
        exact result.instructions idx inst found⟩⟩

end Concrete.Memory.SSARenamingCheck
