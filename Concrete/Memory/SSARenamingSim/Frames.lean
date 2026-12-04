import Concrete.Memory.SSARenamingResidual

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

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
    bounded, point.sourceInitializedLive, ⟨ownership, addressSupply⟩⟩, ?_⟩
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

/-- At a checked boundary, an initialized non-Copy register owns a
value in the checked environment. Copy registers can retain old values
across loop iterations. -/
def LinearRegisterCoverage (target : Memory lang profile) (base : Nat)
    (rho : Rho language.operands.Ty lang.literal) (q : MemoryRegisters language profile) : Prop :=
  ∀ (ty : language.operands.Ty) (reg : SSAValue _ ty),
    target.rootType q.frame (BIR.register base reg).logical.root = some ty →
    language.operands.isCopy ty = false →
    q.initialized.contains (BIR.register base reg).logical.root = true →
    ∃ root, rho root = some ⟨ty, .value reg⟩

theorem LinearRegisterCoverage.available {slice : Slice}
    {target : Memory (sliceLoweringLanguage slice) profile} {base q}
    {rho : ReferenceSSA.Register.Env slice} {ops op ty} {reg : SSAValue EarlyTy ty}
    (coverage : LinearRegisterCoverage (language := sliceLanguage slice) target base rho q)
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs rho ops)
    (member : op ∈ ops) (defined : ⟨ty, reg⟩ ∈ opDefs op)
    (declared : target.rootType q.frame (BIR.register (language := sliceLanguage slice) base reg).logical.root = some ty) :
    q.initialized.contains (BIR.register (language := sliceLanguage slice) base reg).logical.root = true →
      (sliceLanguage slice).operands.isCopy ty = true := by
  intro initialized
  cases copy : (sliceLanguage slice).operands.isCopy ty with
  | true => rfl
  | false =>
    obtain ⟨root, bound⟩ := coverage ty reg declared copy initialized
    exact (fresh root ty reg bound op member ⟨ty, reg⟩ defined rfl).elim

/-- A linear register can name only one root in the checked environment.
The same Copy register can name multiple roots. -/
def LinearRegisterNames {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    (rho : Rho language.operands.Ty lang.literal) : Prop :=
  ∀ {root other ty otherTy} {reg : SSAValue _ ty} {otherReg : SSAValue _ otherTy},
    language.operands.isCopy ty = false →
    rho root = some ⟨ty, .value reg⟩ →
    rho other = some ⟨otherTy, .value otherReg⟩ →
    reg.id = otherReg.id → root = other

/-- A suspended pair saves the caller's register environment before the
result write, together with the checked destination and the environment
that the write will establish. -/
inductive CallStack (source : Memory lang profile) (ssa : SSA lang profile) :
    List (MemoryContinuation language.operands.Ty language.operands.Val) →
    List (MemoryContinuation language.operands.Ty language.operands.Val) → Prop where
  | nil : CallStack source ssa [] []
  | push {p q : MemoryRegisters language profile} {before after src dest}
      (point : InstructionPoint source (ssa.regView (language := language)).metaView
        (SSA.baseOf (language := language) ssa p.frame) before p q)
      (coverage : LinearRegisterCoverage (ssa.regView (language := language)).metaView
        (SSA.baseOf (language := language) ssa p.frame) before q)
      (names : LinearRegisterNames (language := language) before)
      (destination : CallDestRenames (language := language) before src dest after)
      (tail : CallStack source ssa p.callers q.callers) :
      CallStack source ssa
        (⟨p.toMemoryFrame, src⟩ :: p.callers)
        (⟨q.toMemoryFrame, dest.map (fun d =>
          ⟨d.1, decodeDest (SSA.baseOf (language := language) ssa p.frame) d.2⟩)⟩ :: q.callers)

/-- Return recovers the suspended point at the saved continuations, before
writing the result. The resumed states use the callee's final shared store. -/
theorem CallStack.resume
    {source : Memory lang profile} {ssa : SSA lang profile} {caller targetCaller rest targetRest}
    (stack : CallStack (language := language) source ssa (caller :: rest) (targetCaller :: targetRest))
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
      LinearRegisterCoverage (ssa.regView (language := language)).metaView base before
        (Memory.ReturnAt.resume targetCaller targetRest endedQ) ∧
      LinearRegisterNames (language := language) before ∧
      CallStack source ssa rest targetRest := by
  cases stack with
  | push point coverage names dest tail =>
    exact ⟨_, _, _, dest, rfl, point.resume bytes ownership addressSupply bounded, coverage, names, tail⟩

/-- The active checked environment describes both Copy and non-Copy
register values. Each suspended frame keeps its own environment. -/
structure StackedInstructionPoint (source : Memory lang profile) (ssa : SSA lang profile)
    (rho : Rho language.operands.Ty lang.literal)
    (p q : MemoryRegisters language profile) : Prop where
  active : InstructionPoint source (ssa.regView (language := language)).metaView
    (SSA.baseOf (language := language) ssa p.frame) rho p q
  coverage : LinearRegisterCoverage (ssa.regView (language := language)).metaView
    (SSA.baseOf (language := language) ssa p.frame) rho q
  names : LinearRegisterNames (language := language) rho
  callers : CallStack source ssa p.callers q.callers

theorem initialStackedInstructionPoint {slice : Slice}
    {memory : Memory (sliceLoweringLanguage slice) profile}
    {ssa : SSA (sliceLoweringLanguage slice) profile} {witness}
    (static : SSAStaticCheck.StaticFacts memory ssa)
    (entry : SSARenamingCheck.EntryRenames memory ssa memory.entry witness) :
    StackedInstructionPoint memory ssa (SSARenamingCheck.CheckEnv.empty (slice := slice)).rho
      (memory.entryState (language := sliceLanguage slice))
      (ssa.regView (language := sliceLanguage slice)).entryState :=
  by
    refine ⟨(initialInstructionPoint static entry).1, ?_, nofun, .nil⟩
    intro _ _ _ _ impossible
    cases impossible

end Concrete.Memory.SSARenaming
