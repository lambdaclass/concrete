import Concrete.Memory.Refinement
import Concrete.Memory.SSARenamingResidual
import Concrete.Memory.SSARenamingSim.Parameters

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem prepareAddresses_running (q : MemoryRegisters language profile)
    (addresses : List (Sigma (MemoryPlace language.operands.Ty))) :
    (Memory.prepareAddresses q addresses).resourceExhausted = q.resourceExhausted := by
  induction addresses generalizing q with
  | nil => rfl
  | cons address rest ih =>
    unfold Memory.prepareAddresses
    rw [List.foldl_cons]
    dsimp only
    by_cases present : (q.addressIds.lookup address.2.logical.root).isSome = true
    · rw [ite_eq_left present]
      exact ih q
    · rw [ite_eq_right present]
      exact ih _

private theorem locatedOutcome_running {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {instruction}
    (running : q.resourceExhausted = false)
    (step : memory.InstructionStepWith q next false true instruction false) :
    next.resourceExhausted = false := by
  cases instruction with
  | bind dst src =>
    obtain ⟨_, _, _, eval, writes, rfl⟩ := step
    exact (paramOutcomePoint (mode := false) writes).2.2.2.2.2.trans
      ((Memory.readValue_frame eval).resourceExhausted.trans running)
  | assign dst src =>
    obtain ⟨_, _, _, eval, writes, rfl⟩ := step
    exact (writesPoint writes).2.2.2.2.2.trans ((Memory.readValue_frame eval).resourceExhausted.trans running)
  | op dst op args checks addresses =>
    obtain ⟨_, _, _, _, _, changed, stored, eval, _, _, _, _, writes, rfl⟩ := step
    have evaluated := (readArgs_eq_readOperands args q).symm.trans eval
    exact (paramOutcomePoint (mode := false) writes).2.2.2.2.2.trans
      ((prepareAddresses_running _ addresses).trans ((Memory.readOperands_frame evaluated).resourceExhausted.trans running))
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, _, _, _, _, _, _, _, left, right, _, _, writes, rfl⟩ := step
    exact (paramOutcomePoint (mode := false) writes).2.2.2.2.2.trans
      ((Memory.readValue_frame right).resourceExhausted.trans ((Memory.readValue_frame left).resourceExhausted.trans running))
  | beginLifetime root =>
    obtain ⟨_, began, rfl⟩ := step
    exact (beginsPoint began).2.2.2.2.2.trans running
  | endLifetime root =>
    obtain ⟨_, ended, rfl⟩ := step
    exact ended.frame.2.2.2.2.2.trans running
  | destructure src binds =>
    obtain ⟨_, _, _, _, eval, _, _, writes, rfl⟩ := step
    exact (paramOutcomePoint (mode := false) writes).2.2.2.2.2.trans
      ((Memory.readValue_frame eval).resourceExhausted.trans running)
  | call callee dst args checks =>
    obtain ⟨_, _, _, _, _, _, _, _, writes⟩ := step
    exact (paramOutcomePoint (mode := false) writes.2).2.2.2.2.2

private theorem transferOutcome_running {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {edge}
    (running : q.resourceExhausted = false) (step : memory.Transfer edge q next false) :
    next.resourceExhausted = false := by
  obtain ⟨_, _, _, eval, _, _, writes⟩ := step
  exact (paramOutcomePoint (mode := false) writes).2.2.2.2.2.trans
    ((Memory.readOperands_frame eval).resourceExhausted.trans running)

/-- A normal decoded step from a running state leaves the machine running. -/
theorem normalOutcome_running {view : RegView lang profile}
    {q next : MemoryRegisters language profile}
    (running : q.resourceExhausted = false) (step : view.StepOutcome q next false) :
    next.resourceExhausted = false := by
  obtain ⟨body, header, _, _, raw⟩ := step
  cases fetched : body[q.instruction]? with
  | some op =>
    rw [fetched] at raw
    cases op with
    | located _ inst => exact locatedOutcome_running running raw
    | synthetic site inst =>
      cases inst with
      | transfer dests args =>
        obtain ⟨_, _, _, evaluated, _, writes, rfl⟩ := raw
        exact (paramOutcomePoint (mode := false) writes).2.2.2.2.2.trans
          ((Memory.readOperands_frame evaluated).resourceExhausted.trans running)
      | load mode dst src =>
        obtain ⟨_, _, _, evaluated, writes, rfl⟩ := raw
        exact (paramOutcomePoint (mode := false) writes).2.2.2.2.2.trans
          ((Memory.readValue_frame evaluated).resourceExhausted.trans running)
  | none =>
    rw [fetched] at raw
    have control := raw.2
    cases ending : header.ending <;> rw [ending] at control
    case jump => exact transferOutcome_running running control
    case branch =>
      obtain ⟨_, _, _, evaluated, _, taken⟩ := control
      exact transferOutcome_running ((Memory.readValue_frame evaluated).resourceExhausted.trans running) taken
    case ret =>
      obtain ⟨_, _, _, _, _, _, _, _, _, writes⟩ := control
      exact (paramOutcomePoint (mode := false) writes).2.2.2.2.2
    case trap => exact control.elim
    case invalid => exact control.elim

/-- Embed a checked normal interval into hosted SSA execution. -/
theorem normalOutcomes_hosted {ssa : SSA lang profile}
    {q next : MemoryRegisters language profile}
    (running : q.resourceExhausted = false)
    (steps : Steps (fun a b => (ssa.regView (language := language)).StepOutcome a b false) q next) :
    Steps ((SSA.Execution (language := language)).step ssa) q next ∧ next.resourceExhausted = false := by
  induction steps with
  | nil => exact ⟨.nil _, running⟩
  | @cons start mid last tick _ ih =>
    have normal := normalOutcome_running running tick
    have hosted := SSA.execution_step_iff.mpr (show ssa.regView.Step start mid from by
      simpa only [RegView.Step, running, normal, Bool.false_eq_true, ↓reduceIte] using tick)
    obtain ⟨remaining, atEnd⟩ := ih normal
    exact ⟨.cons hosted remaining, atEnd⟩

/-- A checked reservation refusal commits exhaustion at the original target
checkpoint and yields the hosted resource observation. -/
theorem exhaustedOutcome_hosted {ssa : SSA lang profile}
    {q failed : MemoryRegisters language profile}
    (running : q.resourceExhausted = false)
    (refusal : (ssa.regView (language := language)).StepOutcome q failed true) :
    let next := {q with resourceExhausted := true}
    (SSA.Execution (language := language)).step ssa q next ∧
    (SSA.Execution (language := language)).result ssa next .resourceExhausted := by
  dsimp only
  refine ⟨SSA.execution_step_iff.mpr ?_, SSA.execution_result_iff.mpr ?_⟩
  · simp only [RegView.Step, running, Bool.false_eq_true, ↓reduceIte, true_and]
    exact ⟨failed, refusal⟩
  · rfl

/-- Follow a checked normal prefix to the reservation that refuses. -/
theorem exhaustedInterval_hosted {ssa : SSA lang profile}
    {q checkpoint failed : MemoryRegisters language profile}
    (running : q.resourceExhausted = false)
    (prefixSteps : Steps (fun a b => (ssa.regView (language := language)).StepOutcome a b false) q checkpoint)
    (refusal : (ssa.regView (language := language)).StepOutcome checkpoint failed true) :
    let next := {checkpoint with resourceExhausted := true}
    Steps ((SSA.Execution (language := language)).step ssa) q next ∧
    (SSA.Execution (language := language)).result ssa next .resourceExhausted := by
  obtain ⟨steps, ready⟩ := normalOutcomes_hosted running prefixSteps
  obtain ⟨abort, observation⟩ := exhaustedOutcome_hosted ready refusal
  exact ⟨steps.append (.cons abort (.nil _)), observation⟩

/-- Restore a suspended frame using the runtime state after the callee has
released its locals. Register values belong to the frame. The byte store
and ownership supply belong to the running machine. -/
theorem InstructionPoint.resume
    {source target : Memory lang profile} {base rho}
    {p q endedP endedQ : MemoryRegisters language profile} {src dst}
    (point : InstructionPoint source target base rho p q)
    (bytes : endedP.bytes = endedQ.bytes)
    (ownership : endedP.ownership = endedQ.ownership)
    (addressSupply : endedP.nextAddressId = endedQ.nextAddressId)
    (bounded : Own.OwnIdsBounded endedQ.ownership) :
    InstructionPoint source target base rho
      (Memory.ReturnAt.resume ⟨p.toMemoryFrame, src⟩ p.callers endedP)
      (Memory.ReturnAt.resume ⟨q.toMemoryFrame, dst⟩ q.callers endedQ) := by
  refine ⟨⟨point.frame, point.metadata, ?_, ?_, ?_, point.sourceUnique, point.targetUnique,
    point.sourceUnaddressed, point.sharedRanges, bytes, point.sourceLiveUnique,
    point.targetLiveUnique, point.sourceVirtualUnallocated, point.targetUnaddressed,
    bounded, point.sourceInitializedLive, ⟨ownership, addressSupply⟩, point.sharedLiveOrder, point.targetLiveDeclared⟩, ?_⟩
  · intro root tracked
    have old := point.backing root tracked
    exact ⟨old.frame, old.live, old.initialized, old.moved, old.materialized,
      old.zeroValues, bytes, old.addressIds, addressSupply, ownership⟩
  · intro root cls
    obtain ⟨zero, addresses, fields⟩ := point.sourceDetached root cls
    exact ⟨zero, addresses, fields⟩
  · intro root cls
    obtain ⟨zero, addresses, fields⟩ := point.targetDetached root cls
    exact ⟨zero, addresses, fields⟩
  · intro root ty operand bound
    cases operand <;> exact point.virtual root ty _ bound

/-- Every non-Copy register is vacant at a checked boundary. -/
def LinearRegisterCoverage (target : Memory lang profile) (base : Nat)
    (q : MemoryRegisters language profile) : Prop :=
  ∀ (ty : language.operands.Ty) (reg : SSAValue _ ty),
    target.rootType q.frame (BIR.register base reg).logical.root = some ty →
    language.operands.isCopy ty = false →
    q.initialized.contains (BIR.register base reg).logical.root = false

theorem LinearRegisterCoverage.available
    {target : Memory lang profile} {base q ty} {reg : SSAValue _ ty}
    (coverage : LinearRegisterCoverage (language := language) target base q)
    (declared : target.rootType q.frame (BIR.register (language := language) base reg).logical.root = some ty)
    (initialized : q.initialized.contains (BIR.register (language := language) base reg).logical.root = true) :
    language.operands.isCopy ty = true := by
  cases copy : language.operands.isCopy ty with
  | true => rfl
  | false => cases initialized.symm.trans (coverage ty reg declared copy)

/-- The stored call defines its return register and leaves all incoming
register bindings distinct from that definition. -/
def ReturnRegisterReady (ssa : SSA lang profile) (fn : FnId)
    (before : Rho language.operands.Ty lang.literal)
    (dest : Option (Sigma (SSADest language.operands.Ty))) : Prop :=
  ∀ ty (reg : SSAValue _ ty), dest = some ⟨ty, .reg reg⟩ →
    let target := (ssa.regView (language := language)).metaView
    let root := (BIR.register (language := language) (SSA.baseOf ssa fn) reg).logical.root
    target.rootType fn root = some ty ∧ target.classAt fn root = some .virtual ∧
      ((AList.lookup target.mutableLocals fn).getD []).contains root = true ∧
      ∀ name argTy (other : SSAValue _ argTy), before name = some ⟨argTy, .value other⟩ → other.id ≠ reg.id

/-- Static information tied to the two saved instruction positions and
the environment established by the return write. -/
abbrev SavedContinuation (language : CoreLanguage) (lang : LoweringLanguage language.operands.Ty) :=
  FnId → BlockId → Nat → BlockId → Nat → Rho language.operands.Ty lang.literal → Prop

variable {continuation : SavedContinuation language lang}

/-- The saved target PC is immediately after the checked call in the stored block. -/
def SavedCallPosition (ssa : SSA lang profile) (frame : MemoryFrame language.operands.Val)
    (dest : Option (Sigma (SSADest language.operands.Ty))) : Prop :=
  ∃ locals graph block pc origin callee args checks,
    AList.lookup ssa.functions frame.frame = some (locals, graph) ∧
    graph.blocks.find? (·.id == frame.block) = some block ∧
    block.body[pc]? = some (.located origin (.call callee dest args checks)) ∧
    frame.instruction = pc + 1

theorem SavedCallPosition.sourceFunction {ssa : SSA lang profile}
    {frame : MemoryFrame language.operands.Val} {dest fn}
    (position : SavedCallPosition ssa frame dest) (same : fn = frame.frame) :
    ∃ locals graph, AList.lookup ssa.functions fn = some (locals, graph) := by
  obtain ⟨locals, graph, _, _, _, _, _, _, lookup, _⟩ := position
  exact ⟨locals, graph, same.symm ▸ lookup⟩

/-- A suspended pair saves the caller's register environment before the
result write, together with the checked destination and the environment
that the write will establish. -/
inductive CheckedCallStack (source : Memory lang profile) (ssa : SSA lang profile)
    {continuation : SavedContinuation language lang} :
    List (MemoryContinuation language.operands.Ty language.operands.Val) →
    List (MemoryContinuation language.operands.Ty language.operands.Val) → Prop where
  | nil : CheckedCallStack source ssa (continuation := continuation) [] []
  | push {p q : MemoryRegisters language profile} {before after src dest}
      (point : InstructionPoint source (ssa.regView (language := language)).metaView
        (SSA.baseOf (language := language) ssa p.frame) before p q)
      (coverage : LinearRegisterCoverage (ssa.regView (language := language)).metaView
        (SSA.baseOf (language := language) ssa p.frame) q)
      (declared : RhoDeclared (language := language) source p.frame before)
      (destination : CallDestRenames (language := language) before src dest after)
      (ready : ReturnRegisterReady ssa p.frame before dest)
      (position : SavedCallPosition ssa q.toMemoryFrame dest)
      (checked : continuation p.frame p.block p.instruction q.block q.instruction after)
      (tail : CheckedCallStack source ssa (continuation := continuation) p.callers q.callers) :
      CheckedCallStack source ssa (continuation := continuation)
        (⟨p.toMemoryFrame, src⟩ :: p.callers)
        (⟨q.toMemoryFrame, dest.map (fun d =>
          ⟨d.1, decodeDest (SSA.baseOf (language := language) ssa p.frame) d.2⟩)⟩ :: q.callers)

/-- Return recovers the suspended point at the saved continuations, before
writing the result. The resumed states use the callee's final shared store. -/
private theorem CheckedCallStack.resume
    {source : Memory lang profile} {ssa : SSA lang profile} {caller targetCaller rest targetRest}
    (stack : CheckedCallStack (language := language) source ssa (continuation := continuation) (caller :: rest) (targetCaller :: targetRest))
    {endedP endedQ : MemoryRegisters language profile}
    (bytes : endedP.bytes = endedQ.bytes)
    (ownership : endedP.ownership = endedQ.ownership)
    (addressSupply : endedP.nextAddressId = endedQ.nextAddressId)
    (bounded : Own.OwnIdsBounded endedQ.ownership) :
    let base := SSA.baseOf (language := language) ssa caller.caller.frame
    ∃ before after dest, CallDestRenames (language := language) before caller.destination dest after ∧
      targetCaller.destination = dest.map (fun d => ⟨d.1, decodeDest base d.2⟩) ∧
      InstructionPoint source (ssa.regView (language := language)).metaView base before
        (Memory.ReturnAt.resume caller rest endedP) (Memory.ReturnAt.resume targetCaller targetRest endedQ) ∧
      LinearRegisterCoverage (ssa.regView (language := language)).metaView base
        (Memory.ReturnAt.resume targetCaller targetRest endedQ) ∧
      RhoDeclared (language := language) source caller.caller.frame before ∧
      ReturnRegisterReady ssa caller.caller.frame before dest ∧
      SavedCallPosition ssa targetCaller.caller dest ∧
      continuation caller.caller.frame caller.caller.block caller.caller.instruction
        targetCaller.caller.block targetCaller.caller.instruction after ∧
      CheckedCallStack source ssa (continuation := continuation) rest targetRest := by
  cases stack with
  | push point coverage declared dest ready stored checked tail =>
    exact ⟨_, _, _, dest, rfl, point.resume bytes ownership addressSupply bounded, coverage, declared, ready, stored, checked, tail⟩

private theorem releasedIdentity {memory : Memory lang profile}
    {p done : MemoryRegisters language profile} {roots}
    (released : memory.EndLocals roots p done)
    (unaddressed : p.addressIds = []) :
    done.addressIds = [] ∧ done.ownership = p.ownership ∧ done.nextAddressId = p.nextAddressId := by
  induction released with
  | nil => exact ⟨unaddressed, rfl, rfl⟩
  | cons ended _ ih =>
    obtain ⟨_, ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩⟩ := ended
    all_goals
      have tail := ih (show AList.erase _ _ = [] by rw [unaddressed]; rfl)
      simpa only [unaddressed, AList.lookup] using tail

private theorem declared_of_layout
    {source : Memory lang profile} {fn root layout}
    (handoff : source.HandoffWF (language := language))
    (found : source.layoutAt fn root = some layout) :
    ∃ ty, source.rootType fn root = some ty ∧ source.classAt fn root = some .materialized := by
  obtain ⟨slots, table, slot⟩ := Option.bind_eq_some_iff.mp found
  obtain ⟨locals, graph, ty, classes, function, localType, storage, classified, _⟩ :=
    handoff.layoutsMatch.2 fn slots root layout (AList.lookup_mem table) (AList.lookup_mem slot)
  have functionAt := AList.lookup_of_mem handoff.tablesWF.1 function
  have localUnique := (handoff.tablesWF.2.2.2.2.2.2 fn locals graph function).1
  refine ⟨ty, ?_, ?_⟩
  · simp only [Memory.rootType, functionAt, bind, Option.bind]
    exact AList.lookup_of_mem localUnique localType
  · simp only [Memory.classAt, storage, bind, Option.bind]
    exact classified

private theorem InstructionBacking.frameResident
    {source target : Memory lang profile} {p q : MemoryRegisters language profile} {heap}
    (point : InstructionBacking source target p q)
    (handoff : source.HandoffWF (language := language))
    (resident : FrameResident source p.toMemoryFrame heap) :
    FrameResident target q.toMemoryFrame heap := by
  refine ⟨point.targetLiveUnique, point.sharedRanges ▸ resident.matNodup, ?_, ?_, ?_⟩
  · intro root range member
    have sourceMember : (root, range) ∈ p.materialized := point.sharedRanges.symm ▸ member
    obtain ⟨_, _, _, found, _⟩ :=
      (resident_iff (language := language)).mp (resident.resident root range sourceMember)
    have tracked := declared_of_layout handoff found
    have live := resident.matSubLive root range sourceMember
    exact List.contains_iff_mem.mp
      ((point.backing root tracked).live.symm.trans (List.contains_iff_mem.mpr live))
  · intro root range member
    have sourceMember : (root, range) ∈ p.materialized := point.sharedRanges.symm ▸ member
    have stored := resident.resident root range sourceMember
    unfold Memory.resident at stored ⊢
    have layoutEq : target.layoutAt q.frame root = source.layoutAt p.frame root := by
      rw [← point.frame, point.metadata.layoutAt p.frame root]
    rw [show q.toMemoryFrame.frame = q.frame from rfl, layoutEq]
    exact stored
  · intro root range member
    have sourceMember : (root, range) ∈ p.materialized := point.sharedRanges.symm ▸ member
    obtain ⟨_, _, _, found, _⟩ :=
      (resident_iff (language := language)).mp (resident.resident root range sourceMember)
    have tracked := declared_of_layout handoff found
    exact ⟨point.frame ▸ (point.metadata.classes _ _ tracked).trans tracked.choose_spec.2,
      (resident.physical root range sourceMember).2⟩

private theorem CheckedCallStack.frameResidents
    {source : Memory lang profile} {ssa : SSA lang profile} {callers targets heap}
    (stack : CheckedCallStack (language := language) source ssa (continuation := continuation) callers targets)
    (handoff : source.HandoffWF (language := language))
    (resident : ∀ c ∈ callers, FrameResident source c.caller heap) :
    (∀ c ∈ targets, FrameResident ssa.regView.metaView c.caller heap) ∧
      targets.flatMap (fun c => residentFrameProvIds c.caller) =
        callers.flatMap (fun c => residentFrameProvIds c.caller) := by
  induction stack with
  | nil => exact ⟨nofun, rfl⟩
  | push point _ _ _ _ _ _ _ ih =>
    obtain ⟨tail, same⟩ := ih (fun c member => resident c (.tail _ member))
    refine ⟨?_, ?_⟩
    · intro c member
      rcases List.mem_cons.mp member with rfl | later
      · exact point.toInstructionBacking.frameResident handoff (resident _ (.head _))
      · exact tail c later
    · simp only [List.flatMap_cons, same]
      unfold residentFrameProvIds
      rw [point.sharedRanges]

/-- A resident handle has positive extent, so a zero-sized declaration
cannot have a backing range at this checkpoint. -/
theorem FrameResident.zeroUnbacked {memory : Memory lang profile}
    {q : MemoryRegisters language profile}
    (resident : FrameResident memory q.toMemoryFrame q.bytes) : memory.ZeroUnbacked q := by
  intro root layout declared empty
  cases found : AList.lookup q.materialized root with
  | none => rfl
  | some range =>
    have member := AList.lookup_mem found
    obtain ⟨other, _, _, type, _, _, _, extent, _⟩ :=
      resident_iff.mp (resident.resident root range member)
    cases Option.some.inj (type.symm.trans declared)
    have positive := (resident.physical root range member).2
    omega

theorem CheckedCallStack.residentHandles
    {source : Memory lang profile} {ssa : SSA lang profile} {p q : MemoryRegisters language profile}
    (stack : CheckedCallStack (language := language) source ssa (continuation := continuation) p.callers q.callers)
    (point : InstructionBacking source ssa.regView.metaView p q)
    (handoff : source.HandoffWF (language := language))
    (resident : ResidentHandles source p) :
    ResidentHandles ssa.regView.metaView q := by
  obtain ⟨callers, same⟩ := stack.frameResidents handoff resident.callers
  refine ⟨point.sharedBytes ▸ resident.bytesWF,
    point.sharedBytes ▸ point.frameResident handoff resident.active,
    fun c member => point.sharedBytes ▸ callers c member, ?_⟩
  unfold residentStateProvIds
  rw [same]
  change (List.filterMap _ q.materialized ++ _).Nodup
  rw [← point.sharedRanges]
  exact resident.provsNodup

/-- Related frames retire the same physical allocations after reading the
return operand, even when their live virtual roots differ. -/
private theorem CheckedCallStack.releasedBytes
    {source : Memory lang profile} {ssa : SSA lang profile} {p q endedP endedQ}
    (stack : CheckedCallStack (language := language) source ssa (continuation := continuation) p.callers q.callers)
    (point : InstructionBacking source ssa.regView.metaView p q)
    (handoff : source.HandoffWF (language := language))
    (resident : ResidentHandles source p)
    (releaseP : source.EndLocals p.live p endedP)
    (releaseQ : ssa.regView.metaView.EndLocals q.live q endedQ) :
    endedP.bytes = endedQ.bytes := by
  have targetResident := stack.residentHandles point handoff resident
  rw [endLocals_releasedBytes resident resident.active.matSubLive releaseP,
    endLocals_releasedBytes targetResident targetResident.active.matSubLive releaseQ]
  unfold residentFrameProvIds
  change frameReleasedBytes p.bytes (List.filterMap _ p.materialized) =
    frameReleasedBytes q.bytes (List.filterMap _ q.materialized)
  rw [point.sharedBytes, point.sharedRanges]

/-- Restore the saved caller after the two actual callee cleanups.
The activation relation gives the shared ownership and address supply
that these unaddressed cleanups preserve. -/
theorem CheckedCallStack.resumeAfterCleanup
    {source : Memory lang profile} {ssa : SSA lang profile} {caller targetCaller rest targetRest}
    (stack : CheckedCallStack (language := language) source ssa (continuation := continuation) (caller :: rest) (targetCaller :: targetRest))
    {p q endedP endedQ : MemoryRegisters language profile}
    (point : InstructionBacking source (ssa.regView (language := language)).metaView p q)
    (releaseP : source.EndLocals p.live p endedP)
    (releaseQ : (ssa.regView (language := language)).metaView.EndLocals q.live q endedQ)
    (handoff : source.HandoffWF (language := language))
    (resident : ResidentHandles source p)
    (sourceStack : p.callers = caller :: rest)
    (targetStack : q.callers = targetCaller :: targetRest) :
    let base := SSA.baseOf (language := language) ssa caller.caller.frame
    ∃ before after dest, CallDestRenames (language := language) before caller.destination dest after ∧
      targetCaller.destination = dest.map (fun d => ⟨d.1, decodeDest base d.2⟩) ∧
      InstructionPoint source (ssa.regView (language := language)).metaView base before
        (Memory.ReturnAt.resume caller rest endedP) (Memory.ReturnAt.resume targetCaller targetRest endedQ) ∧
      LinearRegisterCoverage (ssa.regView (language := language)).metaView base
        (Memory.ReturnAt.resume targetCaller targetRest endedQ) ∧
      RhoDeclared (language := language) source caller.caller.frame before ∧
      ReturnRegisterReady ssa caller.caller.frame before dest ∧
      SavedCallPosition ssa targetCaller.caller dest ∧
      continuation caller.caller.frame caller.caller.block caller.caller.instruction
        targetCaller.caller.block targetCaller.caller.instruction after ∧
      CheckedCallStack source ssa (continuation := continuation) rest targetRest := by
  have activeStack : CheckedCallStack source ssa (continuation := continuation) p.callers q.callers :=
    sourceStack.symm ▸ targetStack.symm ▸ stack
  have bytes := activeStack.releasedBytes point handoff resident releaseP releaseQ
  obtain ⟨_, ownsP, supplyP⟩ := releasedIdentity releaseP point.sourceUnaddressed.1
  obtain ⟨_, ownsQ, supplyQ⟩ := releasedIdentity releaseQ point.targetUnaddressed.1
  exact stack.resume bytes (ownsP.trans (point.sharedIdentity.1.trans ownsQ.symm))
    (supplyP.trans (point.sharedIdentity.2.trans supplyQ.symm))
    (ownsQ.symm ▸ point.targetOwnershipBounded)

/-- Each checked frame retains its environment and temporary-register vacancy. -/
structure StackedInstructionPoint (source : Memory lang profile) (ssa : SSA lang profile)
    (rho : Rho language.operands.Ty lang.literal)
    (p q : MemoryRegisters language profile)
    (continuation : SavedContinuation language lang := fun _ _ _ _ _ _ => True) : Prop where
  active : InstructionPoint source (ssa.regView (language := language)).metaView
    (SSA.baseOf (language := language) ssa p.frame) rho p q
  coverage : LinearRegisterCoverage (ssa.regView (language := language)).metaView
    (SSA.baseOf (language := language) ssa p.frame) q
  declared : RhoDeclared (language := language) source p.frame rho
  handoff : source.HandoffWF (language := language)
  callers : CheckedCallStack source ssa (continuation := continuation) p.callers q.callers

theorem initialStackedInstructionPoint {slice : Slice}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {memory : Memory (sliceLoweringLanguage slice) profile}
    {ssa : SSA (sliceLoweringLanguage slice) profile} {witness}
    (handoff : memory.HandoffWF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts memory ssa)
    (entry : SSARenamingCheck.EntryRenames memory ssa memory.entry witness) :
    StackedInstructionPoint memory ssa (continuation := continuation)
      (SSARenamingCheck.CheckEnv.empty (slice := slice)).rho
      (memory.entryState (language := sliceLanguage slice))
      (ssa.regView (language := sliceLanguage slice)).entryState :=
  by
    refine ⟨(initialInstructionPoint static entry).1, ?_, ?_, handoff, .nil⟩
    · unfold LinearRegisterCoverage
      intros
      rfl
    · intro _ _ _ impossible
      cases impossible

end Concrete.Memory.SSARenaming
