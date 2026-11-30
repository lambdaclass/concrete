import Concrete.Memory.SSARenamingChoice
import Concrete.Memory.Refinement

/-!
# Choice swap: the source steps at the target's placements (IR1 spike, unsealed; rd16 task 1)

The backward proof takes the target's choice (`SSARenamingChoice`). The source (`Memory`) has
some step at a choice `c0` (source safety); the target's placements `pls` reserve the same fresh
layouts on the same heap (matching allocation requests under `ProgRel`). The source then steps at
`pls`.

The request of an allocating primitive is its fresh layouts on its starting heap. It is
choice-independent: the guard prefix (reads, block lookup, caller frame) does not depend on the
choice. `ReservationsAt` (`Placement`) states that a placement list fits a request, and
`ParamsValid.physical_at` (`Placement`) replays a transfer at any fitting placement list; the
lemmas here only connect it to the choice-threaded primitives.

- `*.request`: a step at placements `pls` makes its request fit `pls` (the target side).
- `*.swap`: a step at some placements runs at every `pls` its request fits (the source side).

The checkpoint hypotheses (`TransferCheckpoint`, `ResidentHandles`) are reachable invariants of
`Memory` (`reachable_residentHandles`).
-/

namespace Concrete.Interfaces.Memory

open Concrete.Memory.SSARenamingSpike
open Concrete.Memory (ResidentHandles)
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- The fresh layouts a parameter write requests. -/
abbrev paramRequest (memory : Memory lang profile) (s : MemoryRegisters language profile)
    (ps : List (Sigma (MemoryPlace language.operands.Ty))) : List Layout :=
  memory.freshLayouts s (ps.map fun p => p.2.logical.root)

/-- `pls` fits the request `ls` on the heap of `s`, at the physical ceiling. -/
abbrev Fits (s : MemoryRegisters language profile) (ls : List Layout) (pls : List Placement) : Prop :=
  ReservationsAt profile.memoryTarget profile.memoryTarget.addressCeiling ls s.bytes pls

/-! ## Parameter writes -/

/-- **The request of a parameter write**: a normal parameter write from a checkpoint reserves its
fresh layouts, on its starting heap, at exactly the placements it consumes. -/
theorem WriteParamsWith.request {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {pls : List Placement} {s n : MemoryRegisters language profile}
    (ck : memory.TransferCheckpoint s profile.memoryTarget.addressCeiling)
    (h : memory.WriteParamsWith ps vs pls s n) : Fits s (memory.paramRequest s ps) pls := by
  obtain ⟨new, hn, hr⟩ := WriteParams.reservationsAt wf ck h.writeParams
  obtain ⟨new', hn', rfl⟩ := h.trace
  rw [hn'] at hn
  rw [List.append_cancel_right hn]
  exact hr

/-- **Choice swap for a parameter write.** A normal parameter write from a checkpoint runs at
every placement list that fits its request. -/
theorem WriteParamsWith.swap {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {pls₀ pls : List Placement} {s n₀ : MemoryRegisters language profile}
    (ck : memory.TransferCheckpoint s profile.memoryTarget.addressCeiling)
    (h : memory.WriteParamsWith ps vs pls₀ s n₀) (fits : Fits s (memory.paramRequest s ps) pls) :
    ∃ n, memory.WriteParamsWith ps vs pls s n := by
  obtain ⟨next, new, path, hn, rfl⟩ := ParamsValid.physical_at wf ⟨ck, n₀, h.writeParams⟩ fits
  obtain ⟨new', hn', hw⟩ := WriteParams.with_trace path
  rw [hn] at hn'
  rw [← List.append_cancel_right hn'] at hw
  exact ⟨next, hw⟩

theorem ParamOutcomeWith.request {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {pls : List Placement} {s n : MemoryRegisters language profile}
    (ck : memory.TransferCheckpoint s profile.memoryTarget.addressCeiling)
    (h : memory.ParamOutcomeWith ps vs pls s n false) : Fits s (memory.paramRequest s ps) pls :=
  WriteParamsWith.request wf ck h

theorem ParamOutcomeWith.swap {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {pls₀ pls : List Placement} {s n₀ : MemoryRegisters language profile}
    (ck : memory.TransferCheckpoint s profile.memoryTarget.addressCeiling)
    (h : memory.ParamOutcomeWith ps vs pls₀ s n₀ false) (fits : Fits s (memory.paramRequest s ps) pls) :
    ∃ n, memory.ParamOutcomeWith ps vs pls s n false :=
  WriteParamsWith.swap wf ck h fits

/-! ## Begins -/

/-- The request of a begin: the fresh layout of its root. -/
theorem BeginsAt.request {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {p : PlaceId} {pl : Option Placement} (h : memory.BeginsAt s p pl n) :
    Fits s (memory.freshLayouts s [p]) pl.toList := by
  obtain ⟨absent, ⟨cls, rfl, -⟩ | ⟨cls, l, shape, ⟨z, rfl, -⟩ | ⟨pos, sp, base, block, bytes, rfl, alloc, -⟩⟩⟩ := h
  · have hl : memory.freshLayouts s [p] = [] := by simp [freshLayouts, freshLayoutsFrom, absent, cls]
    rw [hl]; rfl
  · have hl : memory.freshLayouts s [p] = [] := by simp [freshLayouts, freshLayoutsFrom, absent, cls, shape, z]
    rw [hl]; rfl
  · have hl : memory.freshLayouts s [p] = [l] := by
      simp [freshLayouts, freshLayoutsFrom, absent, cls, shape, Nat.ne_of_gt pos]
    rw [hl]
    exact ⟨sp, base, [], block, bytes, rfl, alloc, rfl⟩

/-- A begin at any ceiling places the root at every placement list its request fits. -/
theorem Begins.swap_at {memory : Memory lang profile} {s n₀ : MemoryRegisters language profile}
    {p : PlaceId} {c : Nat} {pls : List Placement} (h : memory.Begins s p n₀ c)
    (fits : Fits s (memory.freshLayouts s [p]) pls) :
    ∃ pl n, pls = pl.toList ∧ memory.BeginsAt s p pl n := by
  obtain ⟨absent, ⟨cls, -⟩ | ⟨cls, l, shape, ⟨z, -⟩ | ⟨pos, -⟩⟩⟩ := h
  · have hl : memory.freshLayouts s [p] = [] := by simp [freshLayouts, freshLayoutsFrom, absent, cls]
    rw [hl] at fits
    cases (fits : pls = [])
    exact ⟨none, _, rfl, absent, .inl ⟨cls, rfl, rfl⟩⟩
  · have hl : memory.freshLayouts s [p] = [] := by simp [freshLayouts, freshLayoutsFrom, absent, cls, shape, z]
    rw [hl] at fits
    cases (fits : pls = [])
    exact ⟨none, _, rfl, absent, .inr ⟨cls, l, shape, .inl ⟨z, rfl, rfl⟩⟩⟩
  · have hl : memory.freshLayouts s [p] = [l] := by
      simp [freshLayouts, freshLayoutsFrom, absent, cls, shape, Nat.ne_of_gt pos]
    rw [hl] at fits
    obtain ⟨sp, base, rest, block, bytes, hpl, alloc, hrest⟩ := fits
    cases (hrest : rest = [])
    exact ⟨some (sp, base), _, hpl, absent, .inr ⟨cls, l, shape, .inr ⟨pos, sp, base, block, bytes, rfl, alloc, rfl⟩⟩⟩

/-- **Choice swap for a begin.** -/
theorem BeginsAt.swap {memory : Memory lang profile} {s n₀ : MemoryRegisters language profile}
    {p : PlaceId} {pl₀ pl : Option Placement} (h : memory.BeginsAt s p pl₀ n₀)
    (fits : Fits s (memory.freshLayouts s [p]) pl.toList) : ∃ n, memory.BeginsAt s p pl n := by
  obtain ⟨pl', n, hpl, hb⟩ := Begins.swap_at h.begins fits
  have e : pl = pl' := by cases pl <;> cases pl' <;> simp_all
  exact ⟨n, e ▸ hb⟩

/-! ## Control transfers -/

/-- The checkpoint survives the reads and the move to the target block. -/
theorem TransferCheckpoint.of_read {memory : Memory lang profile} {s a : MemoryRegisters language profile}
    {xs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {vs : List language.operands.Val}
    {c : Nat} (ck : memory.TransferCheckpoint s c) (h : memory.readOperands xs s = some (vs, a)) (b : BlockId) :
    memory.TransferCheckpoint {a with block := b, instruction := 0} c := by
  have r := readOperands_frame h
  exact (TransferCheckpoint.congr_frame memory s _ r.frame r.bytes r.materialized c).mp ck

/-- The request of an edge transfer: the fresh layouts of the target block's parameters, after
the argument reads. It is a function of the source state and the edge. -/
theorem TransferWith.request {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {edge : CFGEdge (Sigma (MemoryRead _ lang.literal))} {pls : List Placement}
    {s n : MemoryRegisters language profile}
    (ck : memory.TransferCheckpoint s profile.memoryTarget.addressCeiling)
    (h : memory.TransferWith edge pls s n false) :
    ∀ vs a blk, memory.readOperands edge.arguments s = some (vs, a) →
      memory.blockAt {s with block := edge.target} = some blk →
      Fits s (memory.freshLayouts a (blk.params.map fun p => p.2.logical.root)) pls := by
  intro vs a blk hr hb
  obtain ⟨vs', a', blk', hr', hb', -, hw⟩ := h
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (hr.symm.trans hr'))
  cases hb.symm.trans hb'
  have fits := ParamOutcomeWith.request wf (ck.of_read hr edge.target) hw
  unfold Fits at fits ⊢
  rw [← (readOperands_frame hr).bytes]
  exact fits

/-- **Choice swap for an edge transfer.** -/
theorem TransferWith.swap {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {edge : CFGEdge (Sigma (MemoryRead _ lang.literal))} {pls₀ pls : List Placement}
    {s n₀ : MemoryRegisters language profile}
    (ck : memory.TransferCheckpoint s profile.memoryTarget.addressCeiling)
    (h : memory.TransferWith edge pls₀ s n₀ false)
    (fits : ∀ vs a blk, memory.readOperands edge.arguments s = some (vs, a) →
      memory.blockAt {s with block := edge.target} = some blk →
      Fits s (memory.freshLayouts a (blk.params.map fun p => p.2.logical.root)) pls) :
    ∃ n, memory.TransferWith edge pls s n false := by
  obtain ⟨vs, a, blk, hr, hb, hm, hw⟩ := h
  have f := fits vs a blk hr hb
  unfold Fits at f
  rw [← (readOperands_frame hr).bytes] at f
  obtain ⟨n, hw'⟩ := ParamOutcomeWith.swap wf (ck.of_read hr edge.target) hw f
  exact ⟨n, vs, a, blk, hr, hb, hm, hw'⟩

/-- The callee's entry frame starts with no handle, so it is a checkpoint on any heap inside the
physical space. -/
theorem TransferCheckpoint.entry {memory : Memory lang profile} {s a : MemoryRegisters language profile}
    {xs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {vs : List language.operands.Val}
    (ck : memory.TransferCheckpoint s profile.memoryTarget.addressCeiling)
    (h : memory.readOperands xs s = some (vs, a)) (callee : FnId) (entry : BlockId)
    (dst : Option (Sigma (MemoryPlace language.operands.Ty))) :
    memory.TransferCheckpoint
      ({ toMemoryFrame := ⟨callee, entry, 0, [], [], [], [], [], [], []⟩
         bytes := a.bytes
         ownership := a.ownership
         nextAddressId := a.nextAddressId
         effects := a.effects
         callers := ⟨a.advance.toMemoryFrame, dst⟩ :: a.callers } : MemoryRegisters language profile)
      profile.memoryTarget.addressCeiling := by
  refine ⟨fun e he => (by cases he), ?_⟩
  intro e he live
  rw [(readOperands_frame h).bytes] at he
  exact ck.2 e he live

/-- **Choice swap for a call.** The request is the callee's entry parameters, on the heap after
the argument reads. -/
theorem CallWith.swap {memory : Memory lang profile} (wf : memory.LayoutsWF) {callee : FnId}
    {dst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {args : List (Sigma (MemoryRead _ lang.literal))} {pls₀ pls : List Placement}
    {s n₀ : MemoryRegisters language profile}
    (ck : memory.TransferCheckpoint s profile.memoryTarget.addressCeiling)
    (h : memory.CallWith callee dst args pls₀ s n₀ false)
    (fits : ∀ graph entry, memory.graphAt callee = some graph →
      graph.blocks.find? (·.id == graph.entry) = some entry →
      ReservationsAt profile.memoryTarget profile.memoryTarget.addressCeiling
        (memory.freshLayoutsFrom callee [] (entry.params.map fun p => p.2.logical.root)) s.bytes pls) :
    ∃ n, memory.CallWith callee dst args pls s n false := by
  obtain ⟨vs, a, graph, entry, hr, hg, he, hm, hw⟩ := h
  have f := fits graph entry hg he
  rw [← (readOperands_frame hr).bytes] at f
  obtain ⟨n, hw'⟩ := ParamOutcomeWith.swap wf (ck.entry hr callee graph.entry dst) hw f
  exact ⟨n, vs, a, graph, entry, hr, hg, he, hm, hw'⟩

/-- **Choice swap for a return.** The request is the caller's destination, on the heap after the
callee's locals end. The caller's checkpoint comes from `ResidentHandles`. -/
theorem ReturnWith.swap {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {operand : Option (Sigma (MemoryRead _ lang.literal))} {pls₀ pls : List Placement}
    {s n₀ : MemoryRegisters language profile} (hC : StateCore s) (hR : ResidentHandles memory s)
    (hRun : s.resourceExhausted = false)
    (hSrc : ∃ block, memory.blockAt s = some block ∧ s.instruction = block.body.length ∧
      block.ending = .ret operand)
    (h : memory.ReturnWith operand pls₀ s n₀ false)
    (fits : ∀ caller rest vs a ended, s.callers = caller :: rest →
      memory.readOperands operand.toList s = some (vs, a) → memory.EndLocals a.live a ended →
      Fits (ReturnAt.resume caller rest ended) (memory.paramRequest (ReturnAt.resume caller rest ended)
        caller.destination.toList) pls) :
    ∃ n, memory.ReturnWith operand pls s n false := by
  obtain ⟨caller, rest, vs, a, ended, hc, hr, he, hm, hw⟩ := h
  have ret : memory.ReturnAt s a ended operand caller rest vs := ⟨hRun, hSrc, hc, hr, he, hm⟩
  have ck := (Concrete.Memory.ResidentHandles.return_resume_transferCheckpoint hC hR ret (Nat.le_refl _)).2
  obtain ⟨n, hw'⟩ := ParamOutcomeWith.swap wf ck hw (fits caller rest vs a ended hc hr he)
  exact ⟨n, caller, rest, vs, a, ended, hc, hr, he, hm, hw'⟩

end Concrete.Interfaces.Memory
