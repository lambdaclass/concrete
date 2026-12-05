import Concrete.Memory.SSARenamingSim.BindingCoverage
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

/-- The located target call writes only the virtual entry registers. The
physical callee batch executes at the following prologue checkpoint. -/
theorem registerCall_unique {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {ssa : SSA lang profile}
    {q planned actual : MemoryRegisters language profile}
    {callee dst args mode}
    (plannedCall : (ssa.regView (language := language)).metaView.Call callee dst args q planned false)
    (actualCall : (ssa.regView (language := language)).metaView.Call callee dst args q actual mode) :
    mode = false ∧ actual = planned := by
  obtain ⟨values, read, graph, entry, eval, graphAt, entryAt, _, wrote⟩ := plannedCall
  obtain ⟨values', read', graph', entry', eval', graphAt', entryAt', _, wrote'⟩ := actualCall
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (eval.symm.trans eval'))
  cases Option.some.inj (graphAt.symm.trans graphAt')
  cases Option.some.inj (entryAt.symm.trans entryAt')
  obtain ⟨locals, storedGraph, lookup⟩ : ∃ locals storedGraph,
      AList.lookup ssa.functions callee = some (locals, storedGraph) := by
    cases eq : AList.lookup ssa.functions callee with
    | some row => exact ⟨row.1, row.2, congrArg some (Prod.eta row).symm⟩
    | none =>
      have absent : (ssa.regView (language := language)).metaView.graphAt callee = none := by
        unfold SSA.regView registerView Memory.graphAt
        simp only [List.map_map, Function.comp_def]
        let decode (row : LocalTypes language.operands.Ty × SSAGraph lang) :
            LocalTypes language.operands.Ty × MemoryGraph lang :=
          (row.1 ++ registerDecls (graphBase row.1 row.2) row.2,
            ⟨row.2.entry, row.2.blocks.map (decodedHeader (graphBase row.1 row.2))⟩)
        change (AList.lookup (AList.map decode ssa.functions) callee).map Prod.snd = none
        rw [AList.lookup_map, eq]
        rfl
      cases absent.symm.trans graphAt
  cases Option.some.inj (graphAt.symm.trans (registerGraph lookup))
  change ((storedGraph.blocks.map (decodedHeader (graphBase (language := language) locals storedGraph))).find?
    (·.id == storedGraph.entry)) = some entry at entryAt
  rw [Array.find?_map] at entryAt
  obtain ⟨block, found, rfl⟩ := Option.map_eq_some_iff.mp entryAt
  have members : block ∈ storedGraph.blocks.toList :=
    Array.mem_toList_iff.mpr (Array.mem_of_find?_eq_some found)
  have starts : ∀ row ∈ (decodedHeader (graphBase (language := language) locals storedGraph) block).params,
      (ssa.regView (language := language)).metaView.classAt callee row.2.logical.root = some .virtual := by
    intro row member
    obtain ⟨param, inParams, rfl⟩ := List.mem_map.mp member
    exact registerClass_of_def (language := language) lookup
      (List.mem_flatMap.mpr ⟨block, members, List.mem_append_left _ inParams⟩)
  obtain ⟨normal, same⟩ := virtualParamOutcome_unique (q := enterCallee read callee storedGraph.entry dst)
    starts wrote wrote'
  exact ⟨normal, same.symm⟩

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
    point.targetOwnershipBounded, nofun, point.sharedIdentity, rfl, nofun⟩, nofun⟩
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

/-- One checked call instruction, indexed by the caller environment on
both sides of its eventual return write. -/
structure CheckedCallAt {slice : Slice} {profile : Profile}
    (source : ReferenceSSA.EarlyMem slice profile) (ssa : ReferenceSSA.Register.EarlySSA slice profile)
    (fn : FnId) (block : BlockId) (idx : Nat) (origin : Origin) (callee : FnId)
    (srcDest : Option (Sigma (MemoryPlace EarlyTy)))
    (args : List (Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal)))
    (checks : List OperationCheck)
    (before after : ReferenceSSA.Register.Env slice) (targetBlock : BlockId) (start callPC : Nat) : Prop where
  route : ∃ afterReads loads operands dest,
    OperandsRename (language := sliceLanguage slice) (CFGSite.instOperand fn block idx) 0
      before args loads operands afterReads ∧
    CallDestRenames (language := sliceLanguage slice) afterReads srcDest dest after ∧
    StoredLoadPrefix ssa fn targetBlock callPC loads (.located origin (.call callee dest operands checks)) ∧
    ReferenceSSA.Register.Env.AvoidsDefs before (loads ++ [.located origin (.call callee dest operands checks)]) ∧
    start = callPC - loads.length

/-- A checked parameterized call runs the stored load interval and consumes
its decoded operands before saving the caller's frame and destination. -/
private theorem CheckedCallAt.runOperands {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin callee srcDest args checks before after targetBlock start callPC}
    (stored : CheckedCallAt source ssa fn block idx origin callee srcDest args checks before after
      targetBlock start callPC)
    (checked : InstructionChecked source fn (.call callee srcDest args checks))
    (formed : ssa.WF (language := sliceLanguage slice)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
      ∀ (p q next : MemoryRegisters (sliceLanguage slice) profile) mode,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa (continuation := continuation) before p q →
        continuation p.frame p.block (p.instruction + 1) targetBlock (callPC + 1) after →
        source.InstructionStep p next false (.call callee srcDest args checks) mode →
        ∃ (loaded ps qs : MemoryRegisters (sliceLanguage slice) profile)
          (graph : ReferenceSSA.EarlyMemGraph slice) (entry : ReferenceSSA.EarlyMemBlock slice),
        ∃ values targetArgs dest loads,
          Steps (fun a b => view.StepOutcome a b false) q loaded ∧
          Nonempty (OperandSchedule view q loaded loads.length) ∧
          loaded.frame = fn ∧ loaded.block = targetBlock ∧ loaded.instruction = callPC ∧
          StoredLoadPrefix ssa fn targetBlock callPC loads
            (.located origin (.call callee dest targetArgs checks)) ∧
          source.readOperands args p = some (values, ps) ∧
          view.metaView.readOperands (targetArgs.map (BIR.operand base)) loaded = some (values, qs) ∧
          InstructionBacking source view.metaView ps qs ∧
          LinearRegisterCoverage view.metaView base qs ∧
          CheckedCallStack source ssa (continuation := continuation) (⟨ps.advance.toMemoryFrame, srcDest⟩ :: ps.callers)
            (⟨qs.advance.toMemoryFrame, dest.map (fun d => ⟨d.1, decodeDest base d.2⟩)⟩ :: qs.callers) ∧
          source.graphAt callee = some graph ∧ graph.blocks.find? (·.id == graph.entry) = some entry ∧
          args.map Sigma.fst = entry.params.map Sigma.fst ∧
          targetArgs.map Sigma.fst = args.map Sigma.fst ∧
          Memory.firstTrap (.call callee) values checks = none ∧
          source.ParamOutcome entry.params values (enterCallee ps callee graph.entry srcDest) next mode := by
  dsimp only
  obtain ⟨afterReads, loads, operands, dest, rename, destination, atOp, fresh, startEq⟩ := stored.route
  subst start
  intro p q next mode frame label pc stacked checkpoint step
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
  have saved : CheckedCallStack source ssa (continuation := continuation)
      (⟨sourceRead.advance.toMemoryFrame, srcDest⟩ :: sourceRead.callers)
      (⟨qs.advance.toMemoryFrame, dest.map (fun d => ⟨d.1, decodeDest (SSA.baseOf ssa fn) d.2⟩)⟩ :: qs.callers) := by
    have sameCallers := OperandLoadRun.callers atOp.interval run
      ((congrArg (fun reads => source.readOperands (language := sliceLanguage slice) reads p)
        (indexedOperandReads_source (slice := slice) 0 args)).trans evaluated)
    have keep : CheckedCallStack source ssa (continuation := continuation) sourceRead.callers qs.callers := by
      rw [(Memory.readOperands_frame evaluated).callers, (Memory.readOperands_frame replay).callers, sameCallers]
      exact stacked.callers
    have baseEq : SSA.baseOf (language := sliceLanguage slice) ssa sourceRead.frame = SSA.baseOf ssa fn :=
      congrArg (SSA.baseOf (language := sliceLanguage slice) ssa) srcFrame
    have advanced := consumed.advanceSource.advanceTarget
    have ready : ReturnRegisterReady ssa fn afterReads dest := by
      intro ty reg defined
      have member : ⟨ty, reg⟩ ∈ opDefs (.located origin (.call callee dest operands checks)) := by
        rw [defined]
        simp [opDefs, destDefs]
      obtain ⟨typed, virtual, mutable⟩ := atOp.definitionReady formed member
      exact ⟨typed, virtual, mutable, fun name argTy other bound =>
        fresh name argTy other (rename.lookupBefore bound) _
          (List.mem_append_right _ (.head _)) ⟨ty, reg⟩ member⟩
    obtain ⟨locals, graph, image, stored, found, _, fetched⟩ := atOp.stored
    have position : SavedCallPosition ssa qs.advance.toMemoryFrame dest := by
      have readPosition := Memory.readOperands_frame replay
      exact ⟨locals, graph, image, callPC, origin, callee, operands, checks,
        (readPosition.frame.trans finalFrame).symm ▸ stored,
        (readPosition.block.trans finalBlock).symm ▸ found, fetched,
        congrArg (· + 1) (readPosition.instruction.trans finalPC)⟩
    have static : continuation sourceRead.advance.frame sourceRead.advance.block
        sourceRead.advance.instruction qs.advance.block qs.advance.instruction after := by
      have srcPosition := Memory.readOperands_frame evaluated
      have dstPosition := Memory.readOperands_frame replay
      change continuation sourceRead.frame sourceRead.block (sourceRead.instruction + 1)
        qs.block (qs.instruction + 1) after
      rw [srcPosition.frame, srcPosition.block, srcPosition.instruction, dstPosition.block,
        dstPosition.instruction, finalBlock, finalPC]
      exact checkpoint
    have push := CheckedCallStack.push (p := sourceRead.advance) (q := qs.advance)
      (baseEq.symm ▸ advanced) (baseEq.symm ▸ vacant) (srcFrame.symm ▸ declared) destination
      (srcFrame.symm ▸ ready) position static keep
    exact baseEq ▸ push
  have typesEq := callOperandTypes rename
  have trapFree : Memory.firstTrap (language := sliceLanguage slice) (.call callee) runtime checks = none := by
    have trapEq := congrArg (fun outcome : Option (List (sliceLanguage slice).operands.Val ×
        MemoryRegisters (sliceLanguage slice) profile) =>
      outcome.bind fun result => Memory.firstTrap (language := sliceLanguage slice) (.call callee) result.1 checks)
      evaluated
    exact trapEq.symm.trans noTrap
  have schedule : Nonempty (OperandSchedule (ssa.regView (language := sliceLanguage slice)) q loaded loads.length) := by
    simpa only [Nat.sub_zero] using run.schedule atOp.interval formed point.toInstructionBacking
  exact ⟨loaded, sourceRead, qs, srcGraph, srcEntry, runtime, operands, dest, loads,
    ticks, schedule, finalFrame, finalBlock, finalPC, atOp, evaluated, replay, consumed.toInstructionBacking,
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

/-- The committed call has entered the checked function and reached its
retained head. -/
structure CallHead {slice : Slice} {profile : Profile}
    (source : ReferenceSSA.EarlyMem slice profile) (callee : FnId)
    (witness : RenamingWitness EarlyTy (sliceLoweringLanguage slice).literal)
    (next arrived : MemoryRegisters (sliceLanguage slice) profile) : Prop where
  sourceFrame : next.frame = callee
  sourceBlock : ∃ header, source.blockAt next = some header
  sourcePC : next.instruction = 0
  targetImage : witness.blockMap next.block = some arrived.block
  targetPC : arrived.instruction = 0
  bindings : ∀ block, source.blockAt next = some block → BindingRoute source next block (witness.entryRho next.block)

/-- Operand loads and the located call form a choice-free prefix of
the target's entry phase. -/
def CallPrefix {slice : Slice} {profile : Profile} (ssa : ReferenceSSA.Register.EarlySSA slice profile)
    (q entered : MemoryRegisters (sliceLanguage slice) profile) : Prop :=
  let view := ssa.regView (language := sliceLanguage slice)
  ∃ loaded count, Nonempty (OperandSchedule view q loaded count) ∧
    view.StepOutcome loaded entered false ∧
    ∀ actual mode, view.StepOutcome loaded actual mode → mode = false ∧ actual = entered

/-- The final prologue jump is fixed by the checked retained callee head. -/
def CallArrival {slice : Slice} {profile : Profile} (source : ReferenceSSA.EarlyMem slice profile)
    (ssa : ReferenceSSA.Register.EarlySSA slice profile) (callee : FnId)
    (witness : RenamingWitness EarlyTy (sliceLoweringLanguage slice).literal)
    (continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice))
    (next finished : MemoryRegisters (sliceLanguage slice) profile) : Prop :=
  let view := ssa.regView (language := sliceLanguage slice)
  ∃ arrived, view.StepOutcome finished arrived false ∧
    (∀ actual mode, view.StepOutcome finished actual mode → mode = false ∧ actual = arrived) ∧
    StackedInstructionPoint source ssa (continuation := continuation) (witness.entryRho next.block) next arrived ∧
    CallHead source callee witness next arrived

/-- The prologue either has no physical write or reflects an actual
target tick into the original source call. -/
def CallPrologue {slice : Slice} {profile : Profile}
    (source : ReferenceSSA.EarlyMem slice profile) (ssa : ReferenceSSA.Register.EarlySSA slice profile)
    (callee : FnId) (dst : Option (Sigma (MemoryPlace EarlyTy)))
    (args : List (Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal)))
    (checks : List OperationCheck)
    (witness : RenamingWitness EarlyTy (sliceLoweringLanguage slice).literal)
    (continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice))
    (p entered : MemoryRegisters (sliceLanguage slice) profile) : Prop :=
  let view := ssa.regView (language := sliceLanguage slice)
  (∃ next, source.InstructionStep p next false (.call callee dst args checks) false ∧
    CallArrival source ssa callee witness continuation next entered) ∨
  ((∃ done mode, view.StepOutcome entered done mode) ∧
    ∀ done actualMode, view.StepOutcome entered done actualMode →
      ∃ next, source.InstructionStep p next false (.call callee dst args checks) actualMode ∧
        (actualMode = false → CallArrival source ssa callee witness continuation next done))

/-- Enter the stored prologue with the actual decoded arguments. The call
writes virtual prologue registers before any physical reservation. -/
theorem CheckedCallAt.enterParameterizedCallAtHead {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin callee srcDest args checks witness before after targetBlock start callPC}
    (stored : CheckedCallAt source ssa fn block idx origin callee srcDest args checks before after
      targetBlock start callPC)
    (checked : InstructionChecked source fn (.call callee srcDest args checks))
    (entryPlan : EntryRenames source ssa callee witness)
    (formed : ssa.WF (language := sliceLanguage slice)) :
    let view := ssa.regView (language := sliceLanguage slice)
      ∀ (p q next : MemoryRegisters (sliceLanguage slice) profile) mode,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa (continuation := continuation) before p q →
        continuation p.frame p.block (p.instruction + 1) targetBlock (callPC + 1) after →
        source.InstructionStep p next false (.call callee srcDest args checks) mode →
        ∃ entered, Steps (fun a b => view.StepOutcome a b false) q entered ∧ CallPrefix ssa q entered ∧
          (mode = false → ∃ arrived, Steps (fun a b => view.StepOutcome a b false) entered arrived ∧
            StackedInstructionPoint source ssa (continuation := continuation) (witness.entryRho next.block) next arrived ∧
            CallHead source callee witness next arrived) ∧
          (mode = true → ∃ failed, view.StepOutcome entered failed true) ∧
          CallPrologue source ssa callee srcDest args checks witness continuation p entered := by
  dsimp only
  have run := stored.runOperands (continuation := continuation) checked formed
  intro p q next mode frame label pc stacked checkpoint step
  obtain ⟨loaded, ps, qs, sourceGraph, sourceEntry, runtime, operands, dest, loads, ticks, schedule,
    loadFrame, loadBlock, loadPC, atOp, sourceRead, replay, consumed, vacant, saved, srcFound,
    srcEntry, srcTypes, operandTypes, trapFree, sourceWrites⟩ :=
    run p q next mode frame label pc stacked checkpoint step
  have entryCertificate := entryPlan
  obtain ⟨locals, graph, targetGraph, header, prologue, head, edge, updated, dests, values, slots,
    srcLookup, targetLookup, headerFound, prologueFound, headFound, retained, checkedParams, distinctSource, distinct, headDistinct,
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
  have savedStack : CheckedCallStack source ssa (continuation := continuation) (enterCallee ps callee sourceGraph.entry srcDest).callers entered.callers :=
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
  let entryGraphBase := graphBase (language := sliceLanguage slice) locals targetGraph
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
  have vacantAfterWrites {saved} (targetWrites : view.metaView.WriteParams
    (dests.map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) physical read saved false) : LinearRegisterCoverage view.metaView entryGraphBase saved := by
    apply vacantAfterReads.afterWrites targetWrites
    intro row member
    apply Or.inl
    have cls := writtenParamClass targetWrites rfl row member
    obtain ⟨dst, _, rfl⟩ := List.mem_map.mp member
    have frameRead := readPos.frame.trans enteredFrame
    exact materialized_lt_graphBase (language := sliceLanguage slice) targetLookup (frameRead ▸ cls)
  have arrive {next atEnd : MemoryRegisters (sliceLanguage slice) profile}
      (sourceBatch : source.WriteParams sourceEntry.params runtime
        (enterCallee ps callee sourceGraph.entry srcDest) next false)
      (endFrame : atEnd.frame = callee) (endBlock : atEnd.block = targetGraph.entry)
      (endPC : atEnd.instruction = prologue.body.length) (callersEnd : atEnd.callers = entered.callers)
      (endPoint : InstructionPoint source view.metaView entryGraphBase updated next atEnd)
      (endCoverage : LinearRegisterCoverage view.metaView entryGraphBase atEnd) :
      CallArrival source ssa callee witness continuation next atEnd := by
    have sourcePos := writeParamsPoint sourceBatch
    have sourceFrame : next.frame = callee := sourcePos.2.2.1
    have entryLabel : next.block = sourceGraph.entry := sourcePos.1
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
    obtain ⟨arrived, jumped, targetBlock, targetPC, callersArrived, final, coverage⟩ :=
      receiveJumpSlots formed targetLookup endFrame (endBlock.symm ▸ prologueFound) endPC prologueEnding
        headFound slotTypes headDistinct (slotsRead_copy outgoing stacked.handoff declaration)
        endPoint.toInstructionBacking endCoverage headRead loaded
    have context : SSA.baseOf (language := sliceLanguage slice) ssa next.frame = entryGraphBase :=
      (congrArg (SSA.baseOf (language := sliceLanguage slice) ssa) sourceFrame).trans baseEq
    have headAt : source.blockAt next = some sourceEntry := by
      unfold Memory.blockAt
      rw [sourceFrame, entryLabel, srcFound]
      exact srcEntry
    have image := (congrArg witness.blockMap entryLabel).trans
      (retained.trans (congrArg some targetBlock.symm))
    have only : ∀ actual mode, view.StepOutcome atEnd actual mode → mode = false ∧ actual = arrived :=
      fun _ _ tick => registerControl_unique (endFrame.symm ▸ targetLookup)
        (endBlock.symm ▸ prologueFound) endPC (.inl ⟨edge, prologueEnding⟩) jumped tick
    refine ⟨arrived, jumped, only, ⟨?_, ?_, ?_, stacked.handoff, ?_⟩,
      ⟨sourceFrame, ⟨sourceEntry, headAt⟩, sourcePos.2.1, image, targetPC, ?_⟩⟩
    · exact context.symm ▸ entryLabel.symm ▸ entryEq.symm ▸ final
    · exact context.symm ▸ coverage
    · exact sourceFrame.symm ▸ entryLabel.symm ▸ entryEq.symm ▸
        SlotsRead.declared outgoing declaration head.params slotTypes
    · exact sourcePos.2.2.2.1.symm ▸ (callersArrived.trans callersEnd).symm ▸ savedStack
    · intro block found
      cases Option.some.inj (headAt.symm.trans found)
      have within := EntryRenames.headWithin entryCertificate srcFound srcEntry unique
      exact BindingRoute.atHead (sourceFrame.symm ▸ srcFound) sourcePos.2.1 (entryLabel.symm ▸ within)
  have reflects : CallPrologue source ssa callee srcDest args checks witness continuation p entered := by
    unfold CallPrologue
    dsimp only
    cases dests with
    | nil =>
      apply Or.inl
      have modeNormal : mode = false := by
        cases mode with
        | false => rfl
        | true =>
          have failure := ParamsRename.writeExhausted (p := enterCallee ps callee sourceGraph.entry srcDest)
            plan unique checkedParams active projected sourceWrites
          exact (failure.2.2 trivial).elim
      subst mode
      have empty : values = [] := List.map_eq_nil_iff.mp (ParamsRename.transferTypes plan)
      subst values
      have noRead : some ([], entered) = some (physical, read) := evalPhysical
      cases Option.some.inj noRead
      obtain ⟨saved, written, aligned⟩ := ParamsRename.writeNormal plan unique active projected sourceWrites
      cases normalParameterNil written
      have body : prologue.body = [] := prologueBody
      have atEnd : entered.instruction = prologue.body.length :=
        enteredPC.trans (congrArg List.length body).symm
      exact ⟨next, step, arrive sourceWrites enteredFrame enteredBlock atEnd rfl aligned vacantAfterReads⟩
    | cons dest rest =>
      apply Or.inr
      have nonempty : dest :: rest ≠ [] := List.cons_ne_nil _ _
      refine ⟨?_, ?_⟩
      · cases mode with
        | false =>
          obtain ⟨saved, written, _⟩ := ParamsRename.writeNormal plan unique active projected sourceWrites
          exact ⟨saved.advance, false, transferTick nonempty written⟩
        | true =>
          have failure := ParamsRename.writeExhausted (p := enterCallee ps callee sourceGraph.entry srcDest)
            plan unique checkedParams active projected sourceWrites
          exact ⟨read.advance, true, transferTick nonempty failure⟩
      intro done actualMode tick
      let op : SSAOp (ReferenceSSA.EarlyLowering slice) :=
        .synthetic (.entryPrologue callee) (.transfer (dest :: rest) values)
      have body : prologue.body = ([] ++ ([] ++ [op]) ++ []) := prologueBody
      have id : prologue.id = targetGraph.entry := eq_of_beq (Array.find?_some
        (p := fun block : ReferenceSSA.Register.EarlySSABlock slice => block.id == targetGraph.entry) prologueFound)
      have storedBatch : StoredLoadPrefix ssa callee prologue.id 0 [] op :=
        StoredLoadPrefix.ofBody (prelude := []) (tail := []) targetLookup (id.symm ▸ prologueFound) body
      have evaluation : view.metaView.readOperands (values.map (BIR.operand entryBase)) entered =
          some (physical, read) := baseEq.symm ▸ evalPhysical
      have baseLookup : SSA.baseOf (language := sliceLanguage slice) ssa callee =
          graphBase (language := sliceLanguage slice) locals targetGraph := baseEq
      obtain ⟨sourceNext, outcome, continued⟩ := storedBatch.reflectParameterTransfer
        (p := enterCallee ps callee sourceGraph.entry srcDest) enteredFrame (enteredBlock.trans id.symm) enteredPC plan unique checkedParams stacked.handoff.layoutsWF
        (baseLookup.symm ▸ active) (baseLookup.symm ▸ projected) evaluation sourceWrites tick
      refine ⟨sourceNext, ⟨step.1, runtime, ps, sourceGraph, sourceEntry, sourceRead, srcFound,
        srcEntry, srcTypes, outcome⟩, ?_⟩
      intro committed
      subst actualMode
      obtain ⟨_, _, saved, readActual, _, writesActual, rfl⟩ :=
        (storedBatch.atOperation enteredFrame (enteredBlock.trans id.symm) enteredPC).mp tick
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluation.symm.trans readActual))
      have position := writeParamsPoint writesActual
      have size : prologue.body.length = 1 := congrArg List.length body
      have resumed : InstructionPoint source view.metaView
          (graphBase (language := sliceLanguage slice) locals targetGraph) updated sourceNext saved.advance :=
        baseLookup ▸ continued rfl
      exact arrive outcome (position.2.2.1.trans (readPos.frame.trans enteredFrame))
        (position.1.trans (readPos.block.trans enteredBlock))
        ((congrArg (· + 1) (position.2.1.trans (readPos.instruction.trans enteredPC))).trans size.symm)
        (position.2.2.2.1.trans readPos.callers)
        resumed (vacantAfterWrites (saved := saved) writesActual)
  have prefixRun : CallPrefix ssa q entered := by
    refine ⟨_, loads.length, schedule, call, ?_⟩
    intro actual actualMode actualTick
    have expected := (atOp.atOperation loadFrame loadBlock loadPC).mp call
    have happened := (atOp.atOperation loadFrame loadBlock loadPC).mp actualTick
    exact registerCall_unique expected.2 happened.2
  refine ⟨entered, ticks.append (.cons call (.nil _)), prefixRun, ?_, ?_, reflects⟩
  · intro h
    cases h
    have sourceBatch : source.WriteParams (language := sliceLanguage slice) sourceEntry.params runtime
        (enterCallee ps callee sourceGraph.entry srcDest) next false := sourceWrites
    obtain ⟨saved, targetWrites, matched⟩ := ParamsRename.writeNormal plan unique active projected sourceBatch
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
          (congrArg List.length noBody).symm ▸ enteredPC, rfl, matched, vacantAfterReads⟩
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
          savedPos.2.2.2.1.trans readPos.callers, matched.advanceTarget, vacantAfterWrites (saved := saved) targetWrites⟩
    obtain ⟨atEnd, ticks, endFrame, endBlock, endPC, callersEnd, endPoint, endCoverage⟩ := finish
    obtain ⟨arrived, jumped, _, aligned, head⟩ :=
      arrive sourceBatch endFrame endBlock endPC callersEnd endPoint endCoverage
    exact ⟨arrived, ticks.append (.cons jumped (.nil _)), aligned, head⟩
  · intro h
    cases h
    have refusal := ParamsRename.writeExhausted (p := enterCallee ps callee sourceGraph.entry srcDest) plan unique checkedParams active projected sourceWrites
    have nonempty : dests ≠ [] := by
      intro eq
      rw [eq] at refusal
      exact refusal.2.2 trivial
    exact ⟨read.advance, transferTick nonempty refusal⟩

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
  obtain ⟨before, afterReads, after, loads, operands, dest, targetBlock, callPC,
    renamed, destination, atOp, fresh⟩ := stored.callParts
  have call : CheckedCallAt source ssa fn block idx origin callee srcDest args checks before after
      targetBlock (callPC - loads.length) callPC :=
    ⟨afterReads, loads, operands, dest, renamed, destination, atOp, fresh, rfl⟩
  have replay := call.enterParameterizedCallAtHead (continuation := fun _ _ _ _ _ _ => True)
    checked entryPlan formed
  refine ⟨before, targetBlock, callPC - loads.length, ?_⟩
  intro p q next mode frame label pc point tick
  obtain ⟨entered, steps, _, committed, exhausted, _⟩ := replay p q next mode frame label pc point trivial tick
  refine ⟨entered, steps, ?_, exhausted⟩
  intro normal
  obtain ⟨arrived, prologue, stacked, _⟩ := committed normal
  exact ⟨arrived, prologue, stacked⟩


private theorem writeRenamedReturn {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {before after src dest values mode}
    {p q next : MemoryRegisters (sliceLanguage slice) profile}
    (rename : CallDestRenames (language := sliceLanguage slice) before src dest after)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (point : InstructionPoint source ssa.regView.metaView (SSA.baseOf ssa p.frame) before p q)
    (coverage : LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf ssa p.frame) q)
    (declared : RhoDeclared source p.frame before)
    (ready : ReturnRegisterReady ssa p.frame before dest)
    (stored : ∃ locals graph, AList.lookup ssa.functions p.frame = some (locals, graph))
    (outcome : source.ParamOutcome src.toList values p next mode) :
    let target := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa p.frame
    ∃ targetNext, target.ParamOutcome (dest.map (fun d => ⟨d.1, decodeDest base d.2⟩)).toList
      values q targetNext mode ∧
      (mode = false → next.frame = p.frame ∧ next.callers = p.callers ∧ targetNext.callers = q.callers ∧
        InstructionPoint source target base after next targetNext ∧
        LinearRegisterCoverage target base targetNext ∧ RhoDeclared source p.frame after) := by
  dsimp only
  let target := (ssa.regView (language := sliceLanguage slice)).metaView
  let base := SSA.baseOf (language := sliceLanguage slice) ssa p.frame
  have replayPhysical {params : List (Sigma (MemoryPlace EarlyTy))} {values}
      (physical : physicalParameters (language := sliceLanguage slice) params)
      (outcome : source.ParamOutcome params values p next mode) :
      ∃ saved, target.ParamOutcome params values q saved mode ∧
        (mode = false → next.frame = p.frame ∧ next.callers = p.callers ∧ saved.callers = q.callers ∧
          InstructionPoint source target base before next saved ∧
          LinearRegisterCoverage target base saved ∧ RhoDeclared source p.frame before) := by
    obtain ⟨saved, replayed, related⟩ := point.materializedParamOutcome physical outcome
    refine ⟨saved, replayed, ?_⟩
    intro normal
    subst mode
    have writes : target.WriteParams params values q saved false := replayed
    have srcWrites : source.WriteParams params values p next false := outcome
    obtain ⟨locals, graph, lookup⟩ := stored
    have tracked := trackedParameters_of_writes physical srcWrites
    have covered := coverage.afterWrites writes (fun row member => by
      have sourceClass : source.classAt p.frame row.2.logical.root = some .materialized :=
        (tracked row member).choose_spec.2
      have targetClass := (point.metadata.classes _ _ (tracked row member)).trans sourceClass
      exact .inl ((SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup).symm ▸
        materialized_lt_graphBase lookup targetClass))
    exact ⟨(writeParamsPoint srcWrites).2.2.1, (writeParamsPoint srcWrites).2.2.2.1,
      (writeParamsPoint writes).2.2.2.1, related, covered, declared⟩
  cases rename with
  | none => exact replayPhysical nofun outcome
  | some rename =>
    cases rename with
    | materialized =>
      rename_i ty place
      exact replayPhysical (params := [⟨ty, ⟨place, .materialized⟩⟩])
        (by intro row member; cases List.mem_singleton.mp member; rfl) outcome
    | @virtual root reg =>
      rename_i ty
      let dst : MemoryPlace EarlyTy ty := ⟨⟨root, []⟩, .virtual⟩
      have normal : mode = false := by
        cases mode with
        | false => rfl
        | true =>
          have valid : ∃ successful, source.WriteParams [⟨ty, dst⟩] values p successful false
              (source.transferCeiling p [root]) := outcome.2.1.2
          obtain ⟨successful, wrote⟩ := valid
          cases values with
          | nil => cases wrote
          | cons value tail =>
            obtain ⟨opened, saved, began, wrote, later⟩ := normalParameterCons wrote
            have frame : opened.frame = p.frame := by
              split at began
              · cases began; rfl
              · exact (beginsPoint began).2.2.1
            have virtual : source.classAt p.frame root = some .virtual :=
              frame ▸ (write_tracked wrote).choose_spec.2
            exact False.elim (outcome.2.2 (by
              change Memory.ReservationsFit profile.memoryTarget _ (source.freshLayouts p [root]) p.bytes
              simp [Memory.freshLayouts, Memory.freshLayoutsFrom, virtual, Memory.ReservationsFit]))
      subst mode
      have writes : source.WriteParams [⟨ty, dst⟩] values p next false := outcome
      cases values with
      | nil => cases writes
      | cons value rest =>
        obtain ⟨opened, saved, began, write, later⟩ := normalParameterCons writes
        cases later
        have openedFrame : opened.frame = p.frame := by
          split at began
          · cases began; rfl
          · exact (beginsPoint began).2.2.1
        have sourceClass : source.classAt p.frame root = some .virtual :=
          openedFrame ▸ (write_tracked write).choose_spec.2
        have sourceType : source.rootType p.frame root = some ty := by
          letI := (sliceLanguage slice).typeDecidableEq
          have typed := (of_decide_eq_true write.1.1).2
          have declared : source.rootType opened.frame root = some ty := by
            cases found : source.rootType opened.frame root with
            | none => simp [dst, found] at typed
            | some actual => simpa [dst, found] using typed
          exact openedFrame ▸ declared
        have openedPoint : InstructionPoint source target base before opened q := by
          split at began
          · exact began.symm ▸ point
          · exact point.afterVirtualBegin sourceClass began
        obtain ⟨typed, virtual, mutable, fresh⟩ := ready ty reg rfl
        have qTyped : target.rootType q.frame (BIR.register (language := sliceLanguage slice) base reg).logical.root = some ty :=
          point.frame ▸ typed
        have qVirtual : target.classAt q.frame (BIR.register (language := sliceLanguage slice) base reg).logical.root = some .virtual :=
          point.frame ▸ virtual
        obtain ⟨targetSaved, targetWrite⟩ := registerParam_of_available qTyped qVirtual
          (point.frame ▸ mutable) (point.targetDetached _ qVirtual) point.targetOwnershipBounded
          (coverage.available qTyped)
        have newPoint := openedPoint.afterVirtualResult write qVirtual targetWrite (fun slot => fresh _ _ _ slot)
        have copy := Concrete.Memory.virtualRootType_copy handoff sourceClass sourceType
        have covered := coverage.afterWrites targetWrite (by
          intro row member
          cases List.mem_singleton.mp member
          exact .inr ⟨qTyped, copy⟩)
        exact ⟨targetSaved, targetWrite, fun _ =>
          ⟨(writeParamsPoint writes).2.2.1, (writeParamsPoint writes).2.2.2.1,
            (writeParamsPoint targetWrite).2.2.2.1, newPoint, covered,
            declared.insert ⟨sourceType, sourceClass⟩⟩⟩

private theorem reflectReturnWrite {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {before after src dest values mode actualMode}
    {p q next planned actual : MemoryRegisters (sliceLanguage slice) profile}
    (rename : CallDestRenames (language := sliceLanguage slice) before src dest after)
    (point : InstructionPoint source ssa.regView.metaView (SSA.baseOf ssa p.frame) before p q)
    (coverage : LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf ssa p.frame) q)
    (declared : RhoDeclared source p.frame before)
    (ready : ReturnRegisterReady ssa p.frame before dest)
    (stored : ∃ locals graph, AList.lookup ssa.functions p.frame = some (locals, graph))
    (progress : source.ParamOutcome src.toList values p next mode) :
    let target := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa p.frame
    let params := (dest.map (fun d => ⟨d.1, decodeDest base d.2⟩)).toList
    target.ParamOutcome params values q planned mode →
    (mode = false → InstructionPoint source target base after next planned ∧
      LinearRegisterCoverage target base planned ∧ RhoDeclared source p.frame after) →
    target.ParamOutcome params values q actual actualMode →
    ∃ sourceNext, source.ParamOutcome src.toList values p sourceNext actualMode ∧
      (actualMode = false → InstructionPoint source target base after sourceNext actual ∧
        LinearRegisterCoverage target base actual ∧ RhoDeclared source p.frame after) := by
  dsimp only
  intro plannedWrite plannedPoint actualWrite
  let target := (ssa.regView (language := sliceLanguage slice)).metaView
  let base := SSA.baseOf (language := sliceLanguage slice) ssa p.frame
  have physical {params : List (Sigma (MemoryPlace EarlyTy))}
      (storage : physicalParameters (language := sliceLanguage slice) params)
      (progress : source.ParamOutcome params values p next mode)
      (actualWrite : target.ParamOutcome params values q actual actualMode) :
      ∃ sourceNext, source.ParamOutcome params values p sourceNext actualMode ∧
        (actualMode = false → InstructionPoint source target base before sourceNext actual ∧
          LinearRegisterCoverage target base actual ∧ RhoDeclared source p.frame before) := by
    have tracked : trackedParameters source p.frame params := by
      cases mode with
      | false => exact trackedParameters_of_writes storage progress
      | true =>
        obtain ⟨_, validation⟩ := progress.2.1.2
        exact trackedParameters_of_writes storage validation
    obtain ⟨sourceNext, wrote, aligned⟩ := point.reflectMaterializedParamOutcome tracked storage actualWrite
    refine ⟨sourceNext, wrote, fun normal => ⟨aligned, ?_, declared⟩⟩
    subst actualMode
    obtain ⟨locals, graph, lookup⟩ := stored
    have bounded := SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
    apply coverage.afterWrites (show target.WriteParams params values q actual false from actualWrite)
    intro row member
    have root := tracked row member
    have targetClass := (point.metadata.classes _ _ root).trans root.choose_spec.2
    exact .inl (bounded.symm ▸ materialized_lt_graphBase lookup targetClass)
  cases rename with
  | none => exact physical nofun progress actualWrite
  | some rename =>
    cases rename with
    | materialized =>
      exact physical (fun row member => by cases List.mem_singleton.mp member; rfl) progress actualWrite
    | @virtual root reg =>
      rename_i ty
      have virtual : target.classAt q.frame (BIR.register (language := sliceLanguage slice) base reg).logical.root =
          some .virtual := point.frame ▸ (ready ty reg rfl).2.1
      have classes : ∀ row : Sigma (MemoryPlace EarlyTy),
          row ∈ [⟨ty, BIR.register (language := sliceLanguage slice) base reg⟩] →
          target.classAt q.frame row.2.logical.root = some .virtual := by
        intro row member
        cases List.mem_singleton.mp member
        exact virtual
      cases mode with
      | true =>
        have fits := paramSpace_of_live_or_virtual (target := target) (q := q)
          (params := [⟨ty, BIR.register (language := sliceLanguage slice) base reg⟩])
          (fun row member => .inr (classes row member))
        exact (fits.not_exhausted plannedWrite).elim
      | false =>
        obtain ⟨rfl, same⟩ := virtualParamOutcome_unique classes plannedWrite actualWrite
        exact ⟨next, progress, fun _ => same ▸ plannedPoint rfl⟩

private theorem callDestinationTypes {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {before after : Rho language.operands.Ty lang.literal} {src dest base}
    (rename : CallDestRenames (language := language) before src dest after) :
    src.toList.map Sigma.fst = (dest.map (fun d => ⟨d.1, decodeDest base d.2⟩)).toList.map Sigma.fst := by
  cases rename <;> rfl

private theorem CheckedCallStack.targetCaller {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {caller rest callers}
    (stack : CheckedCallStack (language := sliceLanguage slice) source ssa (continuation := continuation) (caller :: rest) callers) :
    ∃ saved tail, callers = saved :: tail ∧ CheckedCallStack source ssa (continuation := continuation) (caller :: rest) (saved :: tail) := by
  cases stack with
  | push point coverage declared destination ready position checked stack =>
    exact ⟨_, _, rfl, .push point coverage declared destination ready position checked stack⟩

/-- Replay the stored return operand, release the actual callee lifetimes,
restore the suspended caller and perform the checked destination transfer. -/
theorem TermRenames.valueReturn {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn locals graph witness before suffix sourceBlock ty operand}
    {read : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    {parent : ReferenceSSA.Register.EarlySSABlock slice}
    {p q next : MemoryRegisters (sliceLanguage slice) profile} {mode}
    (rename : TermRenames source fn sourceBlock graph witness before suffix
      (.ret (some ⟨ty, read⟩)) (.ret (some ⟨ty, operand⟩)))
    (formed : ssa.WF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (targetFetch : graph.blocks.find? (·.id == q.block) = some parent)
    (ending : parent.ending = .ret (some ⟨ty, operand⟩))
    (interval : StoredLoadInterval ssa fn q.block parent.body.length suffix)
    (pc : q.instruction = parent.body.length - suffix.length)
    (frame : q.frame = fn)
    (stacked : StackedInstructionPoint source ssa (continuation := continuation) before p q)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (step : source.Return (some ⟨ty, read⟩) p next mode) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ final targetNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
      view.StepOutcome final targetNext mode ∧
      (mode = false → ∃ after, StackedInstructionPoint source ssa (continuation := continuation) after next targetNext ∧
        continuation next.frame next.block next.instruction targetNext.block targetNext.instruction after) ∧
      Nonempty (OperandSchedule view q final suffix.length) ∧
      ∀ actual actualMode, view.StepOutcome final actual actualMode →
        ∃ sourceNext, source.Return (some ⟨ty, read⟩) p sourceNext actualMode ∧
          (actualMode = false → ∃ after, StackedInstructionPoint source ssa (continuation := continuation)
            after sourceNext actual ∧
            continuation sourceNext.frame sourceNext.block sourceNext.instruction actual.block actual.instruction after) := by
  dsimp only
  obtain ⟨same, afterRead, fresh, checked, renamed⟩ := rename
  cases same
  obtain ⟨caller, rest, values, ps, endedP, callers, reads, release, types, writes⟩ := step
  change (source.readValue p read >>= fun (v, s) => some ([v], s)) = some (values, ps) at reads
  obtain ⟨⟨value, state⟩, evaluated, eq⟩ := Option.bind_eq_some_iff.mp reads
  obtain ⟨valuesEq, stateEq⟩ := Prod.mk.inj (Option.some.inj eq)
  subst values
  subst state
  have pFrame := stacked.active.frame.trans frame
  let point := pFrame ▸ stacked.active
  let coverage := pFrame ▸ stacked.coverage
  obtain ⟨final, qs, ticks, finalFrame, finalBlock, finalPC, replay, related, vacant, _, finalCallers, run⟩ :=
    interval.readTermOperand formed stacked.handoff renamed checked (pFrame ▸ stacked.declared)
      fresh frame rfl pc point coverage evaluated
  have psStack := (Memory.readValue_frame evaluated).callers.trans callers
  have qsCallers := (Memory.readValue_frame replay).callers.trans finalCallers
  obtain ⟨targetCaller, targetRest, targetCallers, saved⟩ :=
    CheckedCallStack.targetCaller (callers ▸ stacked.callers)
  have qsStack := qsCallers.trans targetCallers
  have liveStack : CheckedCallStack source ssa (continuation := continuation) ps.callers qs.callers :=
    psStack.symm ▸ qsStack.symm ▸ saved
  have qsFrame := (Memory.readValue_frame replay).frame.trans finalFrame
  have handles := (reachable_residentHandles reached).afterReadValue evaluated
  obtain ⟨endedQ, cleanup⟩ := liveStack.targetCleanup related.toInstructionBacking stacked.handoff handles
    (qsFrame.symm ▸ lookup) (qsFrame ▸ vacant) release
  obtain ⟨callerEnv, returnedEnv, dest, destination, destEq, resumed, resumedCoverage,
      resumedDeclared, ready, position, checkpoint, tail⟩ :=
    saved.resumeAfterCleanup related.toInstructionBacking release cleanup stacked.handoff handles psStack qsStack
  obtain ⟨targetNext, wrote, committed⟩ := writeRenamedReturn (ssa := ssa)
    (p := Memory.ReturnAt.resume caller rest endedP) destination stacked.handoff resumed
    resumedCoverage resumedDeclared ready (position.sourceFunction resumed.frame) writes
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  have targetTypes : [ty] = targetCaller.destination.toList.map Sigma.fst := by
    refine types.trans ?_
    rw [destEq]
    exact callDestinationTypes destination
  have raw : view.metaView.Return (some ⟨ty, BIR.registerRead base operand⟩) final targetNext mode := by
    refine ⟨targetCaller, targetRest, [value], qs, endedQ, finalCallers.trans targetCallers, ?_,
      cleanup, targetTypes, destEq.symm ▸ wrote⟩
    change (view.metaView.readValue final (BIR.registerRead base operand) >>= _) = _
    rw [replay]
    rfl
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := final)
    (finalFrame.symm ▸ lookup) (finalBlock.symm ▸ targetFetch)
  have baseEq := SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
  have schedule : Nonempty (OperandSchedule (ssa.regView (language := sliceLanguage slice)) q final suffix.length) :=
    run.schedule interval formed point.toInstructionBacking
  refine ⟨final, targetNext, ticks, (viewOutcome (rv := view) body header).mpr ?_, ?_, schedule, ?_⟩
  · split
    · rename_i op fetched
      have inside := (List.getElem?_eq_some_iff.mp fetched).1
      rw [List.length_map, finalPC] at inside
      exact (Nat.lt_irrefl _ inside).elim
    · refine ⟨finalPC.trans (List.length_map ..).symm, ?_⟩
      change view.metaView.ControlStep final targetNext
        (lowerSSATerm (graphBase (language := sliceLanguage slice) locals graph) parent.ending) mode
      with_unfolding_all rw [ending]
      exact baseEq ▸ raw
  · intro normal
    obtain ⟨srcFrame, srcCallers, dstCallers, related, covers, bound⟩ := committed normal
    refine ⟨returnedEnv, ⟨srcFrame.symm ▸ related, srcFrame.symm ▸ covers, srcFrame.symm ▸ bound,
      stacked.handoff, srcCallers.symm ▸ dstCallers.symm ▸ tail⟩, ?_⟩
    have sourcePos := paramOutcomePoint writes
    have targetPos := paramOutcomePoint wrote
    rw [sourcePos.2.2.1, sourcePos.1, sourcePos.2.1, targetPos.1, targetPos.2.1]
    exact checkpoint
  · intro actual actualMode actualTick
    have actualControl := (viewOutcome (rv := view) body header).mp actualTick
    have actualReturn : view.metaView.ControlStep final actual
        (lowerSSATerm (graphBase (language := sliceLanguage slice) locals graph) parent.ending) actualMode := by
      split at actualControl
      · rename_i op fetched
        have inside := (List.getElem?_eq_some_iff.mp fetched).1
        rw [List.length_map, finalPC] at inside
        exact (Nat.lt_irrefl _ inside).elim
      · exact actualControl.2
    with_unfolding_all rw [ending] at actualReturn
    have baseAt : base = graphBase (language := sliceLanguage slice) locals graph := baseEq
    have returned : view.metaView.Return (some ⟨ty, BIR.registerRead base operand⟩) final actual actualMode :=
      baseAt.symm ▸ actualReturn
    obtain ⟨caller', rest', values', qs', ended', stack', read', cleanup', _, write'⟩ := returned
    obtain ⟨rfl, rfl⟩ := List.cons.inj ((finalCallers.trans targetCallers).symm.trans stack')
    have evaluatedQ : view.metaView.readOperands [⟨ty, BIR.registerRead base operand⟩] final = some ([value], qs) := by
      change (view.metaView.readValue final (BIR.registerRead base operand) >>= _) = _
      rw [replay]
      rfl
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluatedQ.symm.trans read'))
    have resident := liveStack.residentHandles related.toInstructionBacking stacked.handoff handles
    cases Memory.EndLocals.unique (FrameResident.zeroUnbacked resident.active) cleanup cleanup'
    have actualWrite : view.metaView.ParamOutcome
        (dest.map (fun d => ⟨d.1, decodeDest (SSA.baseOf (language := sliceLanguage slice) ssa caller.caller.frame) d.2⟩)).toList
        [value] (Memory.ReturnAt.resume targetCaller targetRest endedQ) actual actualMode := destEq ▸ write'
    obtain ⟨sourceNext, sourceWrite, updated⟩ :=
      reflectReturnWrite (ssa := ssa) (p := Memory.ReturnAt.resume caller rest endedP)
        destination resumed resumedCoverage resumedDeclared ready (position.sourceFunction resumed.frame) writes wrote
        (fun normal => (committed normal).2.2.2) actualWrite
    have sourceReads : source.readOperands [⟨ty, read⟩] p = some ([value], ps) := by
      change (source.readValue p read >>= _) = _
      rw [evaluated]
      rfl
    refine ⟨sourceNext, ⟨caller, rest, [value], ps, endedP, callers, sourceReads, release, types, sourceWrite⟩, ?_⟩
    intro normal
    obtain ⟨related, covers, bound⟩ := updated normal
    have sourcePos := paramOutcomePoint sourceWrite
    have targetPos := paramOutcomePoint actualWrite
    refine ⟨returnedEnv, ⟨sourcePos.2.2.1.symm ▸ related, sourcePos.2.2.1.symm ▸ covers,
      sourcePos.2.2.1.symm ▸ bound, stacked.handoff,
      sourcePos.2.2.2.1.symm ▸ targetPos.2.2.2.1.symm ▸ tail⟩, ?_⟩
    rw [sourcePos.2.2.1, sourcePos.1, sourcePos.2.1, targetPos.1, targetPos.2.1]
    exact checkpoint

/-- A checked void return retires the active frame, including register
lifetimes introduced by the callee, then resumes the saved caller. -/
theorem TermRenames.voidReturn {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn locals graph witness before suffix sourceBlock}
    {parent : ReferenceSSA.Register.EarlySSABlock slice}
    {p q next : MemoryRegisters (sliceLanguage slice) profile} {mode}
    (rename : TermRenames source fn sourceBlock graph witness before suffix (.ret none) parent.ending)
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (targetFetch : graph.blocks.find? (·.id == q.block) = some parent)
    (pc : q.instruction = parent.body.length - suffix.length)
    (frame : q.frame = fn)
    (stacked : StackedInstructionPoint source ssa (continuation := continuation) before p q)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (step : source.Return none p next mode) :
    let view := ssa.regView (language := sliceLanguage slice)
    mode = false ∧ ∃ targetNext, view.StepOutcome q targetNext false ∧
      (∃ after, StackedInstructionPoint source ssa (continuation := continuation) after next targetNext ∧
        continuation next.frame next.block next.instruction targetNext.block targetNext.instruction after) ∧
      ∀ actual actualMode, view.StepOutcome q actual actualMode → actualMode = false ∧ actual = targetNext := by
  dsimp only
  have shape : parent.ending = .ret none ∧ suffix = [] := by
    cases ending : parent.ending with
    | ret operand =>
      cases operand with
      | none =>
        rw [ending] at rename
        exact ⟨rfl, rename⟩
      | some _ =>
        rw [ending] at rename
        cases rename
    | jump _ | branch _ _ _ | trap _ _ | invalid =>
      rw [ending] at rename
      cases rename
  obtain ⟨ending, rfl⟩ := shape
  obtain ⟨caller, rest, values, ps, endedP, callers, evaluated, released, types, wrote⟩ := step
  change some ([], p) = some (values, ps) at evaluated
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj evaluated)
  have noDest : caller.destination = none := by
    cases h : caller.destination with
    | none => rfl
    | some row => simp [h] at types
  have sourceWrites : source.ParamOutcome [] [] (Memory.ReturnAt.resume caller rest endedP) next mode :=
    (congrArg (fun dest => source.ParamOutcome dest.toList [] (Memory.ReturnAt.resume caller rest endedP) next mode) noDest).mp wrote
  obtain ⟨_, rfl⟩ := Memory.ParamOutcome.empty sourceWrites
  obtain ⟨targetCaller, targetRest, targetCallers, saved⟩ :=
    CheckedCallStack.targetCaller (callers ▸ stacked.callers)
  have pFrame := stacked.active.frame.trans frame
  have vacant : LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf (language := sliceLanguage slice) ssa fn) q :=
    pFrame ▸ stacked.coverage
  obtain ⟨endedQ, cleanup⟩ := stacked.callers.targetCleanup stacked.active.toInstructionBacking
    stacked.handoff (reachable_residentHandles reached) (frame.symm ▸ lookup) (frame ▸ vacant) released
  obtain ⟨callerEnv, after, dest, destination, destEq, resumed, resumedCoverage, resumedDeclared, ready, position, checkpoint, tail⟩ :=
    saved.resumeAfterCleanup stacked.active.toInstructionBacking released cleanup stacked.handoff
      (reachable_residentHandles reached) callers targetCallers
  obtain ⟨targetNext, write, committed⟩ := writeRenamedReturn (ssa := ssa)
    (p := Memory.ReturnAt.resume caller rest endedP) destination stacked.handoff resumed
    resumedCoverage resumedDeclared ready (position.sourceFunction resumed.frame) wrote
  have sameTypes : [] = targetCaller.destination.toList.map Sigma.fst := by
    refine types.trans ?_
    rw [destEq]
    exact callDestinationTypes destination
  let view := ssa.regView (language := sliceLanguage slice)
  have raw : view.metaView.Return none q targetNext false :=
    ⟨targetCaller, targetRest, [], q, endedQ, targetCallers, rfl, cleanup, sameTypes, destEq.symm ▸ write⟩
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := q) (frame.symm ▸ lookup) targetFetch
  refine ⟨rfl, targetNext, (viewOutcome (rv := view) body header).mpr ?_, ?_, ?_⟩
  · have length : q.instruction = parent.body.length := by simpa using pc
    split
    · rename_i op fetched
      have inside := (List.getElem?_eq_some_iff.mp fetched).1
      rw [List.length_map, length] at inside
      exact (Nat.lt_irrefl _ inside).elim
    · refine ⟨length.trans (List.length_map ..).symm, ?_⟩
      change view.metaView.ControlStep q targetNext
        (lowerSSATerm (graphBase (language := sliceLanguage slice) locals graph) parent.ending) false
      with_unfolding_all rw [ending]
      exact raw
  · obtain ⟨srcFrame, srcCallers, dstCallers, related, covers, bound⟩ := committed rfl
    refine ⟨after, ⟨srcFrame.symm ▸ related, srcFrame.symm ▸ covers, srcFrame.symm ▸ bound,
      stacked.handoff, srcCallers.symm ▸ dstCallers.symm ▸ tail⟩, ?_⟩
    have sourcePos := paramOutcomePoint sourceWrites
    have targetPos := paramOutcomePoint write
    rw [sourcePos.2.2.1, sourcePos.1, sourcePos.2.1, targetPos.1, targetPos.2.1]
    exact checkpoint
  · intro actual actualMode actualTick
    have length : q.instruction = parent.body.length := by simpa using pc
    have actualControl := (viewOutcome (rv := view) body header).mp actualTick
    have actualReturn : view.metaView.ControlStep q actual
        (lowerSSATerm (graphBase (language := sliceLanguage slice) locals graph) parent.ending) actualMode := by
      split at actualControl
      · rename_i op fetched
        have inside := (List.getElem?_eq_some_iff.mp fetched).1
        rw [List.length_map, length] at inside
        exact (Nat.lt_irrefl _ inside).elim
      · exact actualControl.2
    with_unfolding_all rw [ending] at actualReturn
    obtain ⟨caller', rest', values', read', ended', stack', evaluated', cleanup', _, wrote'⟩ := actualReturn
    obtain ⟨rfl, rfl⟩ := List.cons.inj (targetCallers.symm.trans stack')
    have evaluation : some ([], q) = some (values', read') := evaluated'
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj evaluation)
    have resident := stacked.callers.residentHandles stacked.active.toInstructionBacking
      stacked.handoff (reachable_residentHandles reached)
    cases Memory.EndLocals.unique (FrameResident.zeroUnbacked resident.active) cleanup cleanup'
    have noTarget : targetCaller.destination = none := by
      cases dst : targetCaller.destination with
      | none => rfl
      | some d => simp [dst] at sameTypes
    have plannedOutcome : view.metaView.ParamOutcome [] [] (Memory.ReturnAt.resume targetCaller targetRest endedQ)
        targetNext false := by
      have planned : view.metaView.ParamOutcome targetCaller.destination.toList []
          (Memory.ReturnAt.resume targetCaller targetRest endedQ) targetNext false := destEq.symm ▸ write
      exact (congrArg (fun d : Option (Sigma (MemoryPlace EarlyTy)) =>
        view.metaView.ParamOutcome d.toList [] (Memory.ReturnAt.resume targetCaller targetRest endedQ) targetNext false)
        noTarget).mp planned
    have actualOutcome : view.metaView.ParamOutcome [] [] (Memory.ReturnAt.resume targetCaller targetRest endedQ)
        actual actualMode :=
      (congrArg (fun d : Option (Sigma (MemoryPlace EarlyTy)) =>
        view.metaView.ParamOutcome d.toList [] (Memory.ReturnAt.resume targetCaller targetRest endedQ) actual actualMode)
        noTarget).mp wrote'
    obtain ⟨pos, normal⟩ := Memory.ParamOutcome.empty actualOutcome
    exact ⟨normal, pos.trans (Memory.ParamOutcome.empty plannedOutcome).1.symm⟩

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
