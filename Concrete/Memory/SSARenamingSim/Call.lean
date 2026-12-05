import Concrete.Memory.SSARenamingSim.Edge
import Concrete.Memory.SSARenamingSim.Frames

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface SSARenamingCheck
open Concrete.Contracts (Steps)

def enterCallee {language : CoreLanguage} {profile : Profile}
    (caller : MemoryRegisters language profile) (callee : FnId) (entry : BlockId)
    (destination : Option (Sigma (MemoryPlace language.operands.Ty))) : MemoryRegisters language profile :=
  { toMemoryFrame := ⟨callee, entry, 0, [], [], [], [], [], [], []⟩
    bytes := caller.bytes
    ownership := caller.ownership
    nextAddressId := caller.nextAddressId
    effects := caller.effects
    callers := ⟨caller.advance.toMemoryFrame, destination⟩ :: caller.callers }

private theorem callerAddresses {language : CoreLanguage} {profile : Profile}
    {caller : MemoryRegisters language profile} {callee entry dst}
    (plain : caller.addressIds = [] ∧ ∀ c ∈ caller.callers, c.caller.addressIds = []) :
    ∀ c ∈ (enterCallee caller callee entry dst).callers, c.caller.addressIds = [] := by
  intro c member
  rcases List.mem_cons.mp member with rfl | tail
  · exact plain.1
  · exact plain.2 c tail

private theorem calleeInstructionPoint {slice : Slice} {profile : Profile}
    {source target : ReferenceSSA.EarlyMem slice profile} {base calleeBase rho p q callee srcEntry dstEntry srcDest dstDest}
    (point : InstructionPoint source target base rho p q) :
    InstructionPoint source target calleeBase (ReferenceSSA.Register.Env.empty (slice := slice))
      (enterCallee p callee srcEntry srcDest) (enterCallee q callee dstEntry dstDest) := by
  refine ⟨⟨rfl, point.metadata, ?_, ?_, ?_, .nil, .nil,
    ⟨rfl, callerAddresses point.sourceUnaddressed⟩, rfl, point.sharedBytes, .nil, .nil,
    fun _ _ => rfl, ⟨rfl, callerAddresses point.targetUnaddressed⟩,
    point.targetOwnershipBounded, nofun, point.sharedIdentity, nofun⟩, nofun⟩
  · intro _ _
    exact ⟨rfl, rfl, rfl, rfl, rfl, rfl, point.sharedBytes, rfl,
      point.sharedIdentity.2, point.sharedIdentity.1⟩
  · intro _ _
    exact ⟨rfl, rfl, nofun⟩
  · intro _ _
    exact ⟨rfl, rfl, nofun⟩

private theorem callOperandTypes {slice : Slice}
    {site pos before after reads loads args}
    (rename : OperandsRename (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
      site pos before reads loads args after) :
    args.map Sigma.fst = reads.map Sigma.fst := by
  induction rename with
  | nil => rfl
  | cons _ _ ih => exact congrArg (_ :: ·) ih

/-- A checked parameterized call runs the stored load interval and consumes
its decoded operands before saving the caller's frame and destination. -/
theorem StoredInstRenaming.runCallOperands {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin callee srcDest args checks}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .call callee srcDest args checks⟩)
    (checked : InstructionChecked source fn (.call callee srcDest args checks))
    (formed : ssa.WF (language := sliceLanguage slice)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before targetBlock start,
      ∀ (p q next : MemoryRegisters (sliceLanguage slice) profile) mode,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa before p q →
        source.InstructionStep p next false (.call callee srcDest args checks) mode →
        ∃ (loaded ps qs : MemoryRegisters (sliceLanguage slice) profile)
          (graph : ReferenceSSA.EarlyMemGraph slice) (entry : ReferenceSSA.EarlyMemBlock slice),
        ∃ values targetArgs dest targetIndex loads,
          Steps (fun a b => view.StepOutcome a b false) q loaded ∧
          loaded.frame = fn ∧ loaded.block = targetBlock ∧ loaded.instruction = targetIndex ∧
          StoredLoadPrefix ssa fn targetBlock targetIndex loads
            (.located origin (.call callee dest targetArgs checks)) ∧
          source.readOperands args p = some (values, ps) ∧
          view.metaView.readOperands (targetArgs.map (BIR.operand base)) loaded = some (values, qs) ∧
          InstructionBacking source view.metaView ps qs ∧
          LinearRegisterCoverage view.metaView base qs ∧
          CallStack source ssa (⟨ps.advance.toMemoryFrame, srcDest⟩ :: ps.callers)
            (⟨qs.advance.toMemoryFrame, dest.map (fun d => ⟨d.1, decodeDest base d.2⟩)⟩ :: qs.callers) ∧
          source.graphAt callee = some graph ∧ graph.blocks.find? (·.id == graph.entry) = some entry ∧
          args.map Sigma.fst = entry.params.map Sigma.fst ∧
          targetArgs.map Sigma.fst = args.map Sigma.fst ∧
          Memory.firstTrap (.call callee) values checks = none ∧
          source.ParamOutcome entry.params values (enterCallee ps callee graph.entry srcDest) next mode := by
  obtain ⟨before, afterReads, after, loads, operands, dest, targetBlock, idx,
    rename, destination, atOp, fresh⟩ := stored.callParts
  refine ⟨before, targetBlock, idx - loads.length, ?_⟩
  intro p q next mode frame label pc stacked step
  have pFrame := stacked.active.frame.trans frame
  have point := stacked.active
  have coverage := stacked.coverage
  rw [pFrame] at point coverage
  obtain ⟨noTrap, runtime, sourceRead, srcGraph, srcEntry, evaluated, sourceFn, sourceFound, types, bound⟩ := step
  obtain ⟨loaded, ticks, _, run, initializes⟩ := atOp.interval.runOperands formed rename frame label pc
    point fresh checked.2.2 coverage evaluated
  obtain ⟨_, _, _, _, finalFrame, finalBlock, finalPC, finalBacking, _⟩ :=
    atOp.interval.simulateLoadPrefix formed point.toInstructionBacking run
  obtain ⟨actual, ps, qs, evaluated', replay, consumed⟩ :=
    atOp.interval.consumeOperands formed rename point stacked.handoff (pFrame ▸ stacked.declared) fresh run
  cases Option.some.inj (evaluated'.symm.trans evaluated)
  have vacant := atOp.interval.coverageAfterOperands formed rename frame finalFrame
    finalBacking.targetUnique coverage initializes replay
  have srcFrame := (Memory.readOperands_frame evaluated).frame.trans pFrame
  have declared : RhoDeclared source fn afterReads :=
    fun root ty operand bound => (pFrame ▸ stacked.declared : RhoDeclared source fn before)
      root ty operand (rename.lookupBefore bound)
  have saved : CallStack source ssa
      (⟨sourceRead.advance.toMemoryFrame, srcDest⟩ :: sourceRead.callers)
      (⟨qs.advance.toMemoryFrame, dest.map (fun d => ⟨d.1, decodeDest (SSA.baseOf ssa fn) d.2⟩)⟩ :: qs.callers) := by
    have sameCallers := OperandLoadRun.callers atOp.interval run
      ((congrArg (fun reads => source.readOperands (language := sliceLanguage slice) reads p)
        (indexedOperandReads_source (slice := slice) 0 args)).trans evaluated)
    have keep : CallStack source ssa sourceRead.callers qs.callers := by
      rw [(Memory.readOperands_frame evaluated).callers, (Memory.readOperands_frame replay).callers, sameCallers]
      exact stacked.callers
    have baseEq : SSA.baseOf (language := sliceLanguage slice) ssa sourceRead.frame = SSA.baseOf ssa fn :=
      congrArg (SSA.baseOf (language := sliceLanguage slice) ssa) srcFrame
    have advanced := consumed.advanceSource.advanceTarget
    have push := CallStack.push (p := sourceRead.advance) (q := qs.advance)
      (baseEq.symm ▸ advanced) (baseEq.symm ▸ vacant) (srcFrame.symm ▸ declared) destination keep
    exact baseEq ▸ push
  have typesEq := callOperandTypes rename
  have trapFree : Memory.firstTrap (language := sliceLanguage slice) (.call callee) runtime checks = none := by
    have trapEq := congrArg (fun outcome : Option (List (sliceLanguage slice).operands.Val ×
        MemoryRegisters (sliceLanguage slice) profile) =>
      outcome.bind fun result => Memory.firstTrap (language := sliceLanguage slice) (.call callee) result.1 checks)
      evaluated
    exact trapEq.symm.trans noTrap
  exact ⟨loaded, sourceRead, qs, srcGraph, srcEntry, runtime, operands, dest, idx, loads,
    ticks, finalFrame, finalBlock, finalPC, atOp, evaluated, replay, consumed.toInstructionBacking,
    vacant, saved, sourceFn, sourceFound, types, typesEq, trapFree, bound⟩

private theorem paramReadTypes {slice : Slice} {before params args after dests values}
    (plan : ParamsRename (slice := slice) before params args after dests values) :
    args.map Sigma.fst = params.map Sigma.fst := by
  induction plan with
  | nil => rfl
  | virtual _ ih | materialized _ ih => exact congrArg (_ :: ·) ih

private theorem mapOperandValues {α β : Type} {xs : List α} {f g : α → Option β}
    (same : ∀ x ∈ xs, f x = g x) : xs.mapM f = xs.mapM g := by
  induction xs with
  | nil => rfl
  | cons x xs ih => simp only [List.mapM_cons, same x (.head _), ih (fun x m => same x (.tail _ m))]

section RegisterReads

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem writtenRegisterValues {target : Memory lang profile}
    {base values} {params : List (Sigma (SSAValue language.operands.Ty))}
    {q next : MemoryRegisters language profile} (distinct : (params.map fun p : Sigma (SSAValue language.operands.Ty) => p.2.id).Nodup)
    (classification : ∀ row ∈ params, target.classAt q.frame (BIR.register base row.2).logical.root = some .virtual)
    (writes : target.WriteParams (params.map fun p => ⟨p.1, BIR.register base p.2⟩) values q next false) :
    params.mapM (fun row => target.loadValue next (BIR.register base row.2)) = some values := by
  induction params generalizing q values with
  | nil =>
    cases writes
    rfl
  | cons param params ih =>
    obtain ⟨ty, reg⟩ := param
    cases values with
    | nil => cases writes
    | cons value values =>
      obtain ⟨opened, stored, starts, write, rest⟩ := normalParameterCons writes
      have frame : opened.frame = q.frame := by
        split at starts
        · cases starts; rfl
        · exact (beginsPoint starts).2.2.1
      have savedFrame := (writesPoint write).2.2.1.trans frame
      have tailClass : ∀ row ∈ params, target.classAt stored.frame
          (BIR.register (language := language) base row.2).logical.root = some .virtual :=
        fun row member => savedFrame.symm ▸ classification row (.tail _ member)
      have fresh := List.nodup_cons.mp distinct
      have kept := virtualLoad_afterVirtualParams (ty := ty)
        (root := (BIR.register (language := language) base reg).logical.root) rest
        (fun row member => by
          obtain ⟨param, found, rfl⟩ := List.mem_map.mp member
          exact ⟨rfl, tailClass param found⟩)
        (fun row member eq => by
          obtain ⟨param, found, rfl⟩ := List.mem_map.mp member
          exact fresh.1 (List.mem_map.mpr ⟨param, found,
            (Nat.add_left_cancel (congrArg PlaceId.id eq)).symm⟩))
      have loaded := kept.trans write.2.2.2.1
      have later := ih fresh.2 tailClass rest
      change target.loadValue next (BIR.register base reg) = _ at loaded
      rw [List.mapM_cons, loaded]
      rw [later]
      rfl

private theorem readRegisterValues {source target : Memory lang profile}
    {base values} {params : List (Sigma (SSAValue language.operands.Ty))}
    {p q : MemoryRegisters language profile}
    (distinct : (params.map fun p : Sigma (SSAValue language.operands.Ty) => p.2.id).Nodup)
    (related : InstructionBacking source target p q)
    (loaded : params.mapM (fun row => target.loadValue q (BIR.register base row.2)) = some values) :
    ∃ read, target.readOperands (params.map fun row => ⟨row.1, BIR.registerRead base (.value row.2)⟩)
      q = some (values, read) ∧ InstructionBacking source target p read := by
  induction params generalizing q values with
  | nil =>
    cases Option.some.inj loaded
    exact ⟨q, rfl, related⟩
  | cons row tail ih =>
    obtain ⟨ty, reg⟩ := row
    rw [List.mapM_cons] at loaded
    obtain ⟨value, got, pending⟩ := Option.bind_eq_some_iff.mp loaded
    obtain ⟨rest, tailValues, eq⟩ := Option.bind_eq_some_iff.mp pending
    cases Option.some.inj eq
    have gotOperand : operandValue target base q (.value reg) = some value := got
    obtain ⟨mid, first⟩ := registerRead_of_value related.targetUnaddressed.1
      related.targetOwnershipBounded gotOperand
    have fresh := List.nodup_cons.mp distinct
    have keep (other : Sigma (SSAValue language.operands.Ty)) (member : other ∈ tail) :
        target.loadValue mid (BIR.register base other.2) = target.loadValue q (BIR.register base other.2) := by
      apply virtualLoad_afterRead _ first
      intro place moved equal
      unfold BIR.registerRead at moved
      split at moved
      · cases moved
      · cases moved
        exact fresh.1 (List.mem_map.mpr ⟨other, member, (Nat.add_left_cancel (congrArg PlaceId.id equal)).symm⟩)
    obtain ⟨next, evalTail, backing⟩ := ih fresh.2 (related.afterTargetOperand first)
      ((mapOperandValues keep).trans tailValues)
    refine ⟨next, ?_, backing⟩
    change (do
      let (v, mid) ← target.readValue q (BIR.registerRead base (.value reg))
      let (vs, next) ← target.readOperands (tail.map fun row : Sigma (SSAValue language.operands.Ty) => ⟨row.1, BIR.registerRead base (.value row.2)⟩) mid
      pure (v :: vs, next)) = _
    rw [first]
    change (do
      let (vs, next) ← target.readOperands (tail.map fun row : Sigma (SSAValue language.operands.Ty) => ⟨row.1, BIR.registerRead base (.value row.2)⟩) mid
      pure (value :: vs, next)) = _
    rw [evalTail]
    rfl

end RegisterReads

private theorem ParamsRename.bindingOrigin {slice : Slice}
    {env params args after dests values root ty operand}
    (plan : ParamsRename (slice := slice) env params args after dests values)
    (bound : after root = some ⟨ty, operand⟩) :
    env root = some ⟨ty, operand⟩ ∨
      (⟨ty, ⟨⟨root, []⟩, .virtual⟩⟩ : Sigma (MemoryPlace EarlyTy)) ∈ params := by
  induction plan with
  | nil => exact .inl bound
  | virtual tail ih =>
    unfold updateRho at bound
    split at bound
    · rename_i same
      subst root
      cases Option.some.inj bound
      exact .inr (.head _)
    · exact (ih bound).imp id (List.Mem.tail _)
  | materialized _ ih => exact (ih bound).imp id (List.Mem.tail _)

/-- Enter the stored prologue with the actual decoded arguments. The call
writes virtual prologue registers before any physical reservation. -/
theorem StoredInstRenaming.enterParameterizedCall {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin callee srcDest args checks witness}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .call callee srcDest args checks⟩)
    (checked : InstructionChecked source fn (.call callee srcDest args checks))
    (entryPlan : EntryRenames source ssa callee witness)
    (formed : ssa.WF (language := sliceLanguage slice)) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ before targetBlock start,
      ∀ (p q next : MemoryRegisters (sliceLanguage slice) profile) mode,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa before p q →
        source.InstructionStep p next false (.call callee srcDest args checks) mode →
        ∃ entered, Steps (fun a b => view.StepOutcome a b false) q entered ∧
          (mode = false → ∃ arrived, Steps (fun a b => view.StepOutcome a b false) entered arrived ∧
            StackedInstructionPoint source ssa (witness.entryRho next.block) next arrived) ∧
          (mode = true → ∃ failed, view.StepOutcome entered failed true) := by
  obtain ⟨before, targetBlock, start, run⟩ := stored.runCallOperands checked formed
  refine ⟨before, targetBlock, start, ?_⟩
  intro p q next mode frame label pc stacked step
  obtain ⟨loaded, ps, qs, sourceGraph, sourceEntry, runtime, operands, dest, atIdx, loads, ticks,
    loadFrame, loadBlock, loadPC, atOp, sourceRead, replay, consumed, vacant, saved, srcFound,
    srcEntry, srcTypes, operandTypes, trapFree, sourceWrites⟩ :=
    run p q next mode frame label pc stacked step
  obtain ⟨locals, graph, targetGraph, header, prologue, head, edge, updated, dests, values, slots,
    srcLookup, targetLookup, headerFound, prologueFound, headFound, _, checkedParams, distinctSource, distinct, headDistinct,
    plan, prologueBody, _, prologueEnding, slotTypes, outgoing, entryEq⟩ := entryPlan
  cases Option.some.inj (srcFound.symm.trans srcLookup)
  cases Option.some.inj (srcEntry.symm.trans headerFound)
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  let entryBase := SSA.baseOf (language := sliceLanguage slice) ssa callee
  let decode := decodedHeader (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
    (graphBase (language := sliceLanguage slice) locals targetGraph)
  let targetDest : Option (Sigma (MemoryPlace EarlyTy)) :=
    dest.map (fun d => ⟨d.1, decodeDest (language := sliceLanguage slice) base d.2⟩)
  let targetStart := enterCallee qs callee targetGraph.entry targetDest
  have newFrame := calleeInstructionPoint (calleeBase := entryBase) (callee := callee)
    (srcEntry := sourceGraph.entry) (dstEntry := targetGraph.entry) (srcDest := srcDest)
    (dstDest := targetDest)
    (show InstructionPoint source view.metaView base (ReferenceSSA.Register.Env.empty (slice := slice)) ps qs from
      ⟨consumed, nofun⟩)
  have startCoverage : LinearRegisterCoverage (language := sliceLanguage slice) view.metaView
      (graphBase (language := sliceLanguage slice) locals targetGraph) targetStart := by
    intro _ _ _ _
    rfl
  have prologueMem := Array.mem_toList_iff.mpr (Array.mem_of_find?_eq_some prologueFound)
  have prologueTypes : (ReferenceSSA.Register.paramReads (slice := slice) prologue.params).map Sigma.fst =
      prologue.params.map Sigma.fst := List.map_map
  have pTypes : prologue.params.map Sigma.fst = sourceEntry.params.map Sigma.fst :=
    prologueTypes.symm.trans (paramReadTypes plan)
  have arity : prologue.params.length = runtime.length := by
    have lengths := congrArg List.length (pTypes.trans srcTypes.symm)
    simp only [List.length_map] at lengths
    exact lengths.trans (readOperands_resultLength sourceRead)
  obtain ⟨entered, bound, related, _⟩ := registerParams_of_coverage (language := sliceLanguage slice)
    formed targetLookup prologueMem (q := targetStart) rfl newFrame.toInstructionBacking startCoverage arity
  have positioned := writeParamsPoint bound
  have headerDecoded : (targetGraph.blocks.map decode).find? (·.id == targetGraph.entry) =
      some (decode prologue) :=
    Array.find?_map.trans (congrArg (Option.map decode) prologueFound)
  have call : view.StepOutcome loaded entered false := by
    apply (atOp.atOperation loadFrame loadBlock loadPC).mpr
    refine ⟨?_, runtime, qs, _, decode prologue, replay,
      registerGraph (language := sliceLanguage slice) targetLookup, headerDecoded, ?_, bound⟩
    · exact (congrArg (fun outcome : Option (List (sliceLanguage slice).operands.Val ×
          MemoryRegisters (sliceLanguage slice) profile) =>
        outcome.bind fun (vs, _) => Memory.firstTrap (language := sliceLanguage slice) (.call callee) vs checks)
        replay).trans trapFree
    · have decodedTypes : (decode prologue).params.map Sigma.fst = prologue.params.map Sigma.fst := by
        change (prologue.params.map (fun p => ⟨p.1, BIR.register
          (language := sliceLanguage slice) (graphBase (language := sliceLanguage slice) locals targetGraph) p.2⟩)).map Sigma.fst =
            prologue.params.map Sigma.fst
        exact List.map_map
      exact List.map_map.trans (operandTypes.trans (srcTypes.trans (pTypes.symm.trans decodedTypes.symm)))
  have baseEq : entryBase = graphBase (language := sliceLanguage slice) locals targetGraph :=
    SSA.baseOf_of_lookup (language := sliceLanguage slice) targetLookup
  have savedStack : CallStack source ssa (enterCallee ps callee sourceGraph.entry srcDest).callers entered.callers :=
    positioned.2.2.2.1.symm ▸ saved
  have classes : ∀ param ∈ prologue.params, view.metaView.classAt targetStart.frame
      (BIR.register (language := sliceLanguage slice) (graphBase (language := sliceLanguage slice) locals targetGraph)
        param.2).logical.root = some .virtual := by
    intro param member
    exact registerClass_of_def (language := sliceLanguage slice) targetLookup
      (List.mem_flatMap.mpr ⟨prologue, prologueMem, List.mem_append_left _ member⟩)
  have loaded := writtenRegisterValues (language := sliceLanguage slice) distinct classes bound
  obtain ⟨read, replayed, afterReplay⟩ := readRegisterValues (language := sliceLanguage slice) distinct related loaded
  have decodedParams :
      (ReferenceSSA.Register.paramReads (slice := slice) prologue.params).map (BIR.operand
        (graphBase (language := sliceLanguage slice) locals targetGraph)) =
      prologue.params.map (fun row => ⟨row.1, BIR.registerRead
        (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
        (graphBase (language := sliceLanguage slice) locals targetGraph)
        (.value (show SSAValue (sliceLanguage slice).operands.Ty row.1 from row.2))⟩) :=
    List.map_map
  have evaluatedParams : view.metaView.readOperands
      ((ReferenceSSA.Register.paramReads (slice := slice) prologue.params).map (BIR.operand
        (graphBase (language := sliceLanguage slice) locals targetGraph))) entered = some (runtime, read) :=
    decodedParams.symm ▸ replayed
  have active : InstructionPoint source view.metaView (graphBase (language := sliceLanguage slice) locals targetGraph)
      (CheckEnv.empty (slice := slice)).rho (enterCallee ps callee sourceGraph.entry srcDest) read :=
    ⟨afterReplay, nofun⟩
  have unique : VirtualParamDestinations sourceEntry.params :=
    (List.filter_sublist.map (fun p : Sigma (MemoryPlace EarlyTy) => p.2.logical.root)).nodup distinctSource
  obtain ⟨physical, evalPhysical, projected⟩ := ParamsRename.projectReads plan stacked.handoff
    checkedParams evaluatedParams
  have enteredFrame : entered.frame = callee := positioned.2.2.1
  have enteredBlock : entered.block = targetGraph.entry := positioned.1
  have enteredPC : entered.instruction = 0 := positioned.2.1
  obtain ⟨atBody, atHeader⟩ := registerBlock (ssa := ssa) (language := sliceLanguage slice)
    (enteredFrame.symm ▸ targetLookup) (enteredBlock.symm ▸ prologueFound)
  have transferTick {last : MemoryRegisters (sliceLanguage slice) profile} {outcome : Bool}
      (nonempty : dests ≠ [])
      (finished : view.metaView.ParamOutcome
        (dests.map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) physical read last outcome) :
      view.StepOutcome entered last.advance outcome := by
    let op : SSAOp (ReferenceSSA.EarlyLowering slice) := .synthetic (.entryPrologue callee) (.transfer dests values)
    have body : prologue.body = [op] := by
      cases dests with
      | nil => contradiction
      | cons => exact prologueBody
    have fetched : (prologue.body.map (decodeRegOp (language := sliceLanguage slice)
        (graphBase (language := sliceLanguage slice) locals targetGraph)))[entered.instruction]? =
        some (decodeRegOp (language := sliceLanguage slice)
          (graphBase (language := sliceLanguage slice) locals targetGraph) op) := by
      rw [enteredPC, body]
      rfl
    apply fetchedViewOp atBody atHeader fetched
    exact ⟨physical, read, last, evalPhysical,
      List.map_map.trans (ParamsRename.transferTypes plan), finished, rfl⟩
  refine ⟨entered, ticks.append (.cons call (.nil _)), ?_, ?_⟩
  · intro h
    cases h
    let entryGraphBase := graphBase (language := sliceLanguage slice) locals targetGraph
    have sourceBatch : source.WriteParams (language := sliceLanguage slice) sourceEntry.params runtime
        (enterCallee ps callee sourceGraph.entry srcDest) next false := sourceWrites
    have sourcePos := writeParamsPoint sourceBatch
    have sourceFrame : next.frame = callee := sourcePos.2.2.1
    have entryLabel : next.block = sourceGraph.entry := sourcePos.1
    have readPos := Memory.readOperands_frame evalPhysical
    have vacantAfterReads : LinearRegisterCoverage view.metaView entryGraphBase read := by
      intro ty reg declared linear
      apply Bool.eq_false_iff.mpr
      intro occupied
      have present := List.contains_iff_mem.mp occupied
      have readSubset := readOperands_initialized_subset evaluatedParams _ present
      rcases writeParams_initialized_origins bound _ readSubset with old | ⟨param, member, eq⟩
      · cases old
      · obtain ⟨row, inHeader, rfl⟩ := List.mem_map.mp member
        have uniqueDefs := formed.1.formed.defsNodup _ (AList.lookup_mem targetLookup)
        have defined : row ∈ graphDefs targetGraph :=
          List.mem_flatMap.mpr ⟨prologue, prologueMem, List.mem_append_left _ inHeader⟩
        have actual := registerType_of_def (language := sliceLanguage slice) targetLookup uniqueDefs defined
        have frameRead := (Memory.readOperands_frame evaluatedParams).frame.trans enteredFrame
        have sameType : ty = row.1 := Option.some.inj (declared.symm.trans
          (frameRead.symm ▸ eq.symm ▸ actual))
        obtain ⟨t, rowReg⟩ := row
        change ty = t at sameType
        subst t
        have moved : ⟨ty, .move (BIR.register (language := sliceLanguage slice) entryGraphBase rowReg)⟩ ∈
            ((ReferenceSSA.Register.paramReads (slice := slice) prologue.params).map (BIR.operand entryGraphBase)) := by
          have readMoved := (List.mem_map (l := prologue.params) (b := ⟨ty, .move (BIR.register (language := sliceLanguage slice) entryGraphBase rowReg)⟩) (f := fun row : Sigma (SSAValue EarlyTy) =>
            (⟨row.1, BIR.registerRead (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
              entryGraphBase (.value (show SSAValue (sliceLanguage slice).operands.Ty row.1 from row.2))⟩ :
              Sigma (MemoryRead (sliceLanguage slice).operands.Ty (sliceLoweringLanguage slice).literal)))).mpr
          refine decodedParams.symm ▸ readMoved ⟨⟨ty, rowReg⟩, inHeader, ?_⟩
          change (⟨ty, (if (sliceLanguage slice).operands.isCopy ty then .copy (BIR.register entryGraphBase rowReg)
            else .move (BIR.register entryGraphBase rowReg))⟩ :
            Sigma (MemoryRead (sliceLanguage slice).operands.Ty (sliceLoweringLanguage slice).literal)) = _
          have notCopy : ¬ (sliceLanguage slice).operands.isCopy ty = true := by simp [linear]
          rw [ite_eq_right notCopy]
        exact readOperands_move_vacant rfl related.targetUnique moved evaluatedParams (eq ▸ present)
    obtain ⟨saved, targetWrites, matched⟩ := ParamsRename.writeNormal plan unique active projected sourceBatch
    have vacantAfterWrites : LinearRegisterCoverage view.metaView entryGraphBase saved := by
      apply vacantAfterReads.afterWrites targetWrites
      intro row member
      apply Or.inl
      have cls := writtenParamClass targetWrites rfl row member
      obtain ⟨dst, _, rfl⟩ := List.mem_map.mp member
      have frameRead := readPos.frame.trans enteredFrame
      exact materialized_lt_graphBase (language := sliceLanguage slice) targetLookup (frameRead ▸ cls)
    have finish : ∃ atEnd, Steps (fun a b => view.StepOutcome a b false) entered atEnd ∧
        atEnd.frame = callee ∧ atEnd.block = targetGraph.entry ∧ atEnd.instruction = prologue.body.length ∧
        atEnd.callers = entered.callers ∧
        InstructionPoint source view.metaView entryGraphBase updated next atEnd ∧
        LinearRegisterCoverage view.metaView entryGraphBase atEnd := by
      by_cases none : dests = []
      · have empty : values = [] := List.map_eq_nil_iff.mp
          ((ParamsRename.transferTypes plan).trans (congrArg (List.map Sigma.fst) none))
        rw [empty] at evalPhysical
        have replay : some ([], entered) = some (physical, read) := evalPhysical
        cases Option.some.inj replay
        rw [none] at targetWrites
        cases normalParameterNil targetWrites
        have noBody : prologue.body = [] := prologueBody.trans (by rw [none]; rfl)
        exact ⟨entered, .nil _, enteredFrame, enteredBlock,
          (congrArg List.length noBody).symm ▸ enteredPC, rfl, matched, vacantAfterWrites⟩
      · have tick := transferTick (outcome := false) none targetWrites
        have size : prologue.body.length = 1 := by
          rw [prologueBody]
          cases dests with
          | nil => contradiction
          | cons => rfl
        have savedPos := writeParamsPoint targetWrites
        exact ⟨saved.advance, .cons tick (.nil _), savedPos.2.2.1.trans (readPos.frame.trans enteredFrame),
          savedPos.1.trans (readPos.block.trans enteredBlock),
          (congrArg (· + 1) (savedPos.2.1.trans (readPos.instruction.trans enteredPC))).trans size.symm,
          savedPos.2.2.2.1.trans readPos.callers, matched.advanceTarget, vacantAfterWrites⟩
    obtain ⟨atEnd, ticks, endFrame, endBlock, endPC, callersEnd, endPoint, endCoverage⟩ := finish
    have declaration : RhoDeclared source callee updated :=
      ParamsRename.declared plan (fun _ _ _ impossible => nomatch impossible) checkedParams
    have available : ∀ slot ∈ slots, ∃ val, source.loadValue (language := sliceLanguage slice)
        next (ty := slot.2) ⟨⟨slot.1, []⟩, .virtual⟩ = some val := by
      intro slot member
      obtain ⟨operand, named⟩ := slotsRead_lookup outgoing slot member
      rcases ParamsRename.bindingOrigin plan named with impossible | inParams
      · cases impossible
      · exact Memory.loadVirtualParam sourceBatch (fun row mem => by
          obtain ⟨_, _, _, _, whole⟩ := checkedParams row mem
          exact whole) unique inParams rfl
    obtain ⟨headValues, headRead, loaded⟩ := SlotsRead.runCopies outgoing endPoint
      (fun _ _ _ named => declaration.copy stacked.handoff named) available
    obtain ⟨arrived, jumped, _, _, callersArrived, final, coverage⟩ :=
      receiveJumpSlots formed targetLookup endFrame (endBlock.symm ▸ prologueFound) endPC prologueEnding
        headFound slotTypes headDistinct (slotsRead_copy outgoing stacked.handoff declaration)
        endPoint.toInstructionBacking endCoverage headRead loaded
    have context : SSA.baseOf (language := sliceLanguage slice) ssa next.frame = entryGraphBase :=
      (congrArg (SSA.baseOf (language := sliceLanguage slice) ssa) sourceFrame).trans baseEq
    refine ⟨arrived, ticks.append (.cons jumped (.nil _)), ?_, ?_, ?_, stacked.handoff, ?_⟩
    · exact context.symm ▸ entryLabel.symm ▸ entryEq.symm ▸ final
    · exact context.symm ▸ coverage
    · exact sourceFrame.symm ▸ entryLabel.symm ▸ entryEq.symm ▸
        SlotsRead.declared outgoing declaration head.params slotTypes
    · exact sourcePos.2.2.2.1.symm ▸ (callersArrived.trans callersEnd).symm ▸ savedStack
  · intro h
    cases h
    have refusal := ParamsRename.writeExhausted (p := enterCallee ps callee sourceGraph.entry srcDest) plan unique checkedParams active projected sourceWrites
    have nonempty : dests ≠ [] := by
      intro eq
      rw [eq] at refusal
      exact refusal.2.2 trivial
    exact ⟨read.advance, transferTick nonempty refusal⟩

def restoredCaller {language : CoreLanguage} {profile : Profile}
    (state : MemoryRegisters language profile) : MemoryRegisters language profile :=
  {state.advance with resourceExhausted := false}

/-- A callee which returns immediately without a value restores the saved
caller and performs the empty destination transfer. -/
theorem StackedInstructionPoint.immediateVoidReturn {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {callee calleeLocals calleeGraph witness sourceBlock before calleeEnv suffix targetBlock}
    {p q : MemoryRegisters (sliceLanguage slice) profile}
    (point : StackedInstructionPoint source ssa before p q)
    (function : AList.lookup ssa.functions callee = some (calleeLocals, calleeGraph))
    (found : calleeGraph.blocks.find? (·.id == targetBlock.id) = some targetBlock)
    (body : targetBlock.body = [])
    (term : TermRenames source callee sourceBlock calleeGraph witness
      calleeEnv suffix (.ret none) targetBlock.ending) :
    let view := ssa.regView (language := sliceLanguage slice)
    source.Return none (enterCallee p callee sourceBlock none) (restoredCaller p) false ∧
    view.StepOutcome (enterCallee q callee targetBlock.id none) (restoredCaller q) false ∧
    StackedInstructionPoint source ssa before (restoredCaller p) (restoredCaller q) := by
  let view := ssa.regView (language := sliceLanguage slice)
  let entered := enterCallee q callee targetBlock.id none
  have returnEmpty : ∀ state : MemoryRegisters (sliceLanguage slice) profile,
      ∀ target : ReferenceSSA.EarlyMem slice profile, ∀ (entryId : BlockId),
      target.Return none (enterCallee state callee entryId none) (restoredCaller state) false := by
    intro state target entryId
    refine ⟨_, _, [], _, _, rfl, rfl, .nil _, rfl, ?_⟩
    exact .nil _
  have advanced := point.active.advanceSource.advanceTarget
  have resumed := advanced.resume (endedP := p) (endedQ := q) (src := none) (dst := none)
    point.active.sharedBytes point.active.sharedIdentity.1 point.active.sharedIdentity.2
    point.active.targetOwnershipBounded
  refine ⟨returnEmpty p source sourceBlock, ?_, ⟨resumed, point.coverage, point.declared, point.handoff, point.callers⟩⟩
  have ending : targetBlock.ending = .ret none := by
    cases h : targetBlock.ending with
    | ret value =>
      cases value with
      | none => rfl
      | some value =>
        rw [h] at term
        exact False.elim term
    | jump _ | branch _ _ _ | trap _ _ | invalid =>
      rw [h] at term
      exact False.elim term
  have fetched := registerBlock (ssa := ssa) (q := entered) function found
  have emptyBody : view.bodyAt entered.frame entered.block = some [] :=
    fetched.1.trans (congrArg (fun ops => some (ops.map (decodeRegOp
      (language := sliceLanguage slice) (graphBase (language := sliceLanguage slice) calleeLocals calleeGraph)))) body)
  apply (viewOutcome emptyBody fetched.2).mpr
  refine ⟨rfl, ?_⟩
  change view.metaView.ControlStep entered (restoredCaller q) (lowerSSATerm
    (graphBase (language := sliceLanguage slice) calleeLocals calleeGraph) targetBlock.ending) false
  rw [ending]
  exact returnEmpty q view.metaView targetBlock.id

end Concrete.Memory.SSARenaming
