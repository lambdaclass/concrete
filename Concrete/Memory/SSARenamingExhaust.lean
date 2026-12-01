import Concrete.Memory.SSARenamingRegViewRequest

/-!
# Exhaustion is choice-independent (IR1 spike, unsealed; rd20)

An exhausting step has a request (its allocation layouts on its heap) that no placement list
fits, and it consumes no placement. Normal steps fit their request (`StepWith.request`). So once
two steps have the same request, they exhaust together, and two exhausting steps with the same
answer are the same step at the same choice. `exhaustion_bridge` states this once for a source
(`Memory`) step and a target (register-view) step; the per-kind backward steps supply only the
request agreement.
-/

namespace Concrete.Interfaces.Memory

open Concrete.Memory.SSARenamingSpike
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- An exhausted parameter write: no placement list fits its request. -/
theorem ParamOutcomeWith.exhausted_unfit {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {pls : List Placement} {s p : MemoryRegisters language profile}
    (h : memory.ParamOutcomeWith ps vs pls s p true) (pls' : List Placement) :
    ¬ (memory.writeRequest s ps).Fits profile pls' := fun fit =>
  h.2.2.2 (reservationsFit_iff_at.mpr ⟨_, fit⟩)

theorem DestOutcomeWith.exhausted_unfit {memory : Memory lang profile} {ty : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {v : language.operands.Val} {pls : List Placement}
    {s p : MemoryRegisters language profile} {start : Bool}
    (h : memory.DestOutcomeWith dst v pls s p start true) (pls' : List Placement) :
    ¬ (memory.destRequest s dst start).Fits profile pls' := by
  unfold DestOutcomeWith at h
  unfold destRequest
  cases start
  · exact h.elim
  · exact ParamOutcomeWith.exhausted_unfit h pls'

theorem DestOutcomeWith.exhausted_placements {memory : Memory lang profile} {ty : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {v : language.operands.Val} {pls : List Placement}
    {s p : MemoryRegisters language profile} {start : Bool}
    (h : memory.DestOutcomeWith dst v pls s p start true) : pls = [] := by
  unfold DestOutcomeWith at h
  cases start
  · exact h.elim
  · exact h.1

/-- **An exhausting instruction step has an unfittable request.** -/
theorem InstructionStepChoice.exhausted_request {memory : Memory lang profile} {c : StepChoice language}
    {s p : MemoryRegisters language profile} {logical sd : Bool} {inst : MemoryInst lang}
    (h : memory.InstructionStepChoice c s p logical sd inst true) :
    c.placements = [] ∧
      ∃ r, memory.InstructionRequest c.answer s logical sd r inst ∧ ∀ pls, ¬ r.Fits profile pls := by
  cases inst with
  | bind dst src =>
    obtain ⟨-, v, a, st, hr, hd, -⟩ := h
    exact ⟨hd.exhausted_placements, _, ⟨v, a, hr, rfl⟩, DestOutcomeWith.exhausted_unfit hd⟩
  | assign dst src => simp [InstructionStepChoice] at h
  | op =>
    obtain ⟨vs, ar, ops, r, e, ch, st, hc, h1a, -, -, -, -, hd, -⟩ := h
    exact ⟨hd.exhausted_placements, _, ⟨vs, ar, r, e, ch, hc, h1a, rfl⟩, DestOutcomeWith.exhausted_unfit hd⟩
  | addWithOverflow =>
    obtain ⟨-, -, -, -, lv, al, rv, ar, x, y, st, hl, hr, hx, hy, hd, -⟩ := h
    split at hd
    · rename_i hs
      exact ⟨hd.1, _, ⟨lv, al, rv, ar, hl, hr, rfl⟩, by simp only [hs, ↓reduceIte]; exact ParamOutcomeWith.exhausted_unfit hd⟩
    · exact hd.elim
  | beginLifetime place =>
    obtain ⟨-, h⟩ := h
    simp only [↓reduceIte] at h
    refine ⟨h.1, _, rfl, fun pls fit => ?_⟩
    obtain ⟨n₀, hB⟩ := h.2.valid
    obtain ⟨pl, n, -, hb⟩ := Begins.swap_at hB fit
    exact h.2.unavailable ⟨_, hb.begins⟩
  | endLifetime place => simp [InstructionStepChoice] at h
  | destructure =>
    obtain ⟨-, v, a, fs, st, hr, -, -, hp, -⟩ := h
    exact ⟨hp.1, _, ⟨v, a, hr, rfl⟩, ParamOutcomeWith.exhausted_unfit hp⟩
  | call =>
    obtain ⟨-, -, vs, a, g, e, hr, hg, he, -, hp⟩ := h
    exact ⟨hp.1, _, ⟨vs, a, g, e, hr, hg, he, rfl⟩, ParamOutcomeWith.exhausted_unfit hp⟩

theorem TransferWith.exhausted_request {memory : Memory lang profile}
    {edge : CFGEdge (Sigma (MemoryRead _ lang.literal))} {pls : List Placement}
    {s p : MemoryRegisters language profile} (h : memory.TransferWith edge pls s p true) :
    pls = [] ∧ ∃ r, memory.TransferRequest edge s r ∧ ∀ pls', ¬ r.Fits profile pls' := by
  obtain ⟨vs, a, b, hr, hb, -, hp⟩ := h
  exact ⟨hp.1, _, ⟨vs, a, b, hr, hb, rfl⟩, ParamOutcomeWith.exhausted_unfit hp⟩

/-- **An exhausting block ending has an unfittable request.** -/
theorem ControlStepChoice.exhausted_request {memory : Memory lang profile} {c : StepChoice language}
    {s p : MemoryRegisters language profile} {ending : MemoryTerm lang}
    (h : memory.ControlStepChoice c s p ending true) :
    c.placements = [] ∧ ∃ r, memory.ControlRequest s r ending ∧ ∀ pls, ¬ r.Fits profile pls := by
  obtain ⟨-, h⟩ := h
  cases ending with
  | jump edge => exact TransferWith.exhausted_request h
  | branch test yes no =>
    obtain ⟨v, a, flag, hr, ht, h⟩ := h
    obtain ⟨hP, r, hr', hu⟩ := TransferWith.exhausted_request h
    exact ⟨hP, r, ⟨v, a, flag, hr, ht, hr'⟩, hu⟩
  | ret op =>
    obtain ⟨caller, rest, vs, a, e, hc, hr, he, -, hp⟩ := h
    exact ⟨hp.1, _, ⟨caller, rest, vs, a, e, hc, hr, he, rfl⟩, ParamOutcomeWith.exhausted_unfit hp⟩
  | trap => exact h.elim
  | invalid => exact h.elim

/-- **An exhausting `Memory` step has an unfittable request** and consumes no placement. -/
theorem StepWith.exhausted_request {memory : Memory lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} {sd : Bool}
    (h : memory.StepWith c s n sd) (hx : n.resourceExhausted = true) :
    c.placements = [] ∧ ∃ r, memory.StepRequest c.answer s r sd ∧ ∀ pls, ¬ r.Fits profile pls := by
  unfold StepWith at h
  by_cases hs : s.resourceExhausted = true
  · simp [hs] at h
  simp only [hs, hx, Bool.false_eq_true, ↓reduceIte] at h
  obtain ⟨-, p, b, hb, h⟩ := h
  split at h
  · rename_i op hop
    obtain ⟨hP, r, hr, hu⟩ := InstructionStepChoice.exhausted_request h
    exact ⟨hP, r, ⟨b, hb, by rw [hop]; exact hr⟩, hu⟩
  · rename_i hop
    obtain ⟨hP, r, hr, hu⟩ := ControlStepChoice.exhausted_request h.2
    exact ⟨hP, r, ⟨b, hb, by rw [hop]; exact ⟨h.1, hr⟩⟩, hu⟩

/-- Virtual roots request no layout. -/
theorem freshLayoutsFrom_nil_of_virtual (memory : Memory lang profile) (fn : FnId) :
    ∀ (roots live : List PlaceId), (∀ r ∈ roots, memory.classAt fn r = some .virtual) →
      memory.freshLayoutsFrom fn live roots = []
  | [], _, _ => rfl
  | r :: rest, live, h => by
    have hr := h r List.mem_cons_self
    have ih := fun l => freshLayoutsFrom_nil_of_virtual memory fn rest l
      (fun x hx => h x (List.mem_cons_of_mem _ hx))
    unfold freshLayoutsFrom
    by_cases hl : r ∈ live
    · simp [hl, ih]
    · simp [hl, hr, ih]

/-! ## Choice-free source steps -/

/-- **A choice-free `Memory` state**, the source's counterpart of `SpikeRegView.ChoiceFree`: its
steps answer nothing, and its step requests no layout. -/
def ChoiceFree (memory : Memory lang profile) (s : MemoryRegisters language profile) : Prop :=
  (∀ c n, memory.StepWith c s n → c.answer = none) ∧ ∀ r, memory.StepRequest none s r → r.layouts = []

/-- **The generic inversion, for the source.** A step from a choice-free state runs only at the
empty choice and does not exhaust: a normal step's placements fit the empty request, and an
exhausting step's request would fit no placement list, but the empty request fits `[]`. -/
theorem ChoiceFree.choice {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {c : StepChoice language} {s n : MemoryRegisters language profile} (hF : memory.ChoiceFree s)
    (hC : StateCore s) (rh : Concrete.Memory.ResidentHandles memory s) (h : memory.StepWith c s n) :
    c = ⟨[], none⟩ ∧ n.resourceExhausted = false := by
  have hA := hF.1 c n h
  cases hn : n.resourceExhausted
  · obtain ⟨⟨heap, ls⟩, hr, fit⟩ := StepWith.request wf hC rh h hn
    rw [hA] at hr
    have hl : ls = [] := hF.2 _ hr
    subst hl
    have hp : c.placements = [] := Request.fits_nil.mp fit
    obtain ⟨p, a⟩ := c
    dsimp only at hA hp
    subst hA hp
    exact ⟨rfl, rfl⟩
  · obtain ⟨-, ⟨heap, ls⟩, hr, hu⟩ := StepWith.exhausted_request h hn
    rw [hA] at hr
    have hl : ls = [] := hF.2 _ hr
    subst hl
    exact (hu [] (Request.fits_nil.mpr rfl)).elim

/-- **A choice-free source step is deterministic**: both steps run at the empty choice
(`ChoiceFree.choice`), and `Memory` is deterministic per choice. -/
theorem ChoiceFree.det {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {s n₁ n₂ : MemoryRegisters language profile} (hF : memory.ChoiceFree s)
    (hC : StateCore s) (rh : Concrete.Memory.ResidentHandles memory s) (hM : memory.MatSized s)
    (h₁ : memory.Step s n₁) (h₂ : memory.Step s n₂) : n₁ = n₂ := by
  obtain ⟨c₁, h₁⟩ := step_iff_stepWith.mp h₁
  obtain ⟨c₂, h₂⟩ := step_iff_stepWith.mp h₂
  obtain ⟨rfl, -⟩ := hF.choice wf hC rh h₁
  obtain ⟨rfl, -⟩ := hF.choice wf hC rh h₂
  exact StepWith.det wf hM h₁ h₂

/-- A step at a choice has an outcome at that choice: the next state, or the partial state of an
exhausting step. -/
theorem StepWith.outcome {memory : Memory lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} (h : memory.StepWith c s n) :
    ∃ p ex, memory.StepOutcomeChoice c s p ex := by
  unfold StepWith at h
  split at h
  · exact h.elim
  split at h
  · obtain ⟨-, p, hp⟩ := h; exact ⟨p, _, hp⟩
  · exact ⟨n, _, h⟩

/-- **`begin` of a virtual root is choice-free**: it answers nothing and requests no layout. -/
theorem choiceFree_begin {memory : Memory lang profile} {s : MemoryRegisters language profile}
    {blk : MemoryBlock lang} {op : LocatedOp (MemoryInst lang)} {place : PlaceId}
    (hK : memory.blockAt s = some blk) (hO : blk.body[s.instruction]? = some op)
    (hI : op.instruction = .beginLifetime place)
    (hV : memory.classAt s.frame place = some .virtual) : memory.ChoiceFree s := by
  refine ⟨fun c n h => ?_, fun r hr => ?_⟩
  · obtain ⟨p, ex, blk', hK', hM⟩ := h.outcome
    rw [hK] at hK'; cases hK'
    rw [hO] at hM; dsimp only at hM; rw [hI] at hM
    exact hM.1
  · obtain ⟨blk', hK', hM⟩ := hr
    rw [hK] at hK'; cases hK'
    rw [hO] at hM; dsimp only at hM; rw [hI] at hM
    rw [hM]
    exact freshLayoutsFrom_nil_of_virtual memory _ _ _ (by simpa using hV)

/-- **A call into an entry block with virtual parameters is choice-free**: it answers nothing, and
its request is the fresh layouts of the entry's virtual roots, which are none. -/
theorem choiceFree_call {memory : Memory lang profile} {s : MemoryRegisters language profile}
    {blk : MemoryBlock lang} {op : LocatedOp (MemoryInst lang)} {callee : FnId}
    {dst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {args : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {checks}
    (hK : memory.blockAt s = some blk) (hO : blk.body[s.instruction]? = some op)
    (hI : op.instruction = .call callee dst args checks)
    (hV : ∀ graph entry, memory.graphAt callee = some graph →
      graph.blocks.find? (·.id == graph.entry) = some entry →
      ∀ p ∈ entry.params, memory.classAt callee p.2.logical.root = some .virtual) :
    memory.ChoiceFree s := by
  refine ⟨fun c n h => ?_, fun r hr => ?_⟩
  · obtain ⟨p, ex, blk', hK', hM⟩ := h.outcome
    rw [hK] at hK'; cases hK'
    rw [hO] at hM; dsimp only at hM; rw [hI] at hM
    exact hM.1
  · obtain ⟨blk', hK', hM⟩ := hr
    rw [hK] at hK'; cases hK'
    rw [hO] at hM; dsimp only at hM; rw [hI] at hM
    obtain ⟨vs, a, graph, entry, -, hG, hE, rfl⟩ := hM
    apply freshLayoutsFrom_nil_of_virtual
    intro r hr
    obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hr
    exact hV graph entry hG hE p hp

/-- **A block end jumping into a block with virtual parameters is choice-free**, the source's
counterpart of `SpikeRegView.choiceFree_jump`: a control step answers nothing, and the transfer
requests the fresh layouts of virtual roots, which are none. -/
theorem choiceFree_jump {memory : Memory lang profile} {s : MemoryRegisters language profile}
    {blk tgt : MemoryBlock lang} {e : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hK : memory.blockAt s = some blk) (hPC : s.instruction = blk.body.length) (hEnd : blk.ending = .jump e)
    (hT : memory.blockAt {s with block := e.target} = some tgt)
    (hV : ∀ p ∈ tgt.params, memory.classAt s.frame p.2.logical.root = some .virtual) :
    memory.ChoiceFree s := by
  have hNone : blk.body[s.instruction]? = none := by rw [hPC]; exact List.getElem?_eq_none (Nat.le_refl _)
  refine ⟨fun c n h => ?_, fun r hr => ?_⟩
  · obtain ⟨p, ex, blk', hK', hM⟩ := h.outcome
    rw [hK] at hK'; cases hK'
    rw [hNone] at hM
    exact hM.2.1
  · obtain ⟨blk', hK', hM⟩ := hr
    rw [hK] at hK'; cases hK'
    rw [hNone] at hM
    obtain ⟨-, hM⟩ := hM
    rw [hEnd] at hM
    obtain ⟨vs, a, tgt', hR, hT', rfl⟩ := hM
    rw [hT] at hT'; cases hT'
    apply freshLayoutsFrom_nil_of_virtual
    intro r hr
    obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hr
    show memory.classAt a.frame _ = _
    rw [Concrete.Memory.SSARenamingSpike.readOperands_frame hR]; exact hV p hp

/-- **A return into a virtual destination is choice-free**: a control step answers nothing, and the
return requests the fresh layouts of the caller's destination root in the caller's frame, which is
virtual. -/
theorem choiceFree_ret {memory : Memory lang profile} {s : MemoryRegisters language profile}
    {blk : MemoryBlock lang} {operand : Option (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {caller : MemoryContinuation language.operands.Ty language.operands.Val}
    {rest : List (MemoryContinuation language.operands.Ty language.operands.Val)}
    (hK : memory.blockAt s = some blk) (hPC : s.instruction = blk.body.length) (hEnd : blk.ending = .ret operand)
    (hC : s.callers = caller :: rest)
    (hV : ∀ p ∈ caller.destination.toList, memory.classAt caller.caller.frame p.2.logical.root = some .virtual) :
    memory.ChoiceFree s := by
  have hNone : blk.body[s.instruction]? = none := by rw [hPC]; exact List.getElem?_eq_none (Nat.le_refl _)
  refine ⟨fun c n h => ?_, fun r hr => ?_⟩
  · obtain ⟨p, ex, blk', hK', hM⟩ := h.outcome
    rw [hK] at hK'; cases hK'
    rw [hNone] at hM
    exact hM.2.1
  · obtain ⟨blk', hK', hM⟩ := hr
    rw [hK] at hK'; cases hK'
    rw [hNone] at hM
    obtain ⟨-, hM⟩ := hM
    rw [hEnd] at hM
    obtain ⟨caller', rest', vs, a, ended, hC', -, -, rfl⟩ := hM
    rw [hC] at hC'; cases hC'
    apply freshLayoutsFrom_nil_of_virtual
    intro r hr
    obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hr
    exact hV p hp

/-- **A source operation step consumes no placement and does not exhaust**, and its answer is an
outcome of the language's operation on the step's reads: a `Memory` step neither starts nor
logically writes, so the destination is written in place (`DestOutcomeWith` at `start = false`). -/
theorem StepWith.op_choice {memory : Memory lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} {blk : MemoryBlock lang} {op : LocatedOp (MemoryInst lang)}
    {opcode types ty dst opv args checks addresses}
    (hK : memory.blockAt s = some blk) (hO : blk.body[s.instruction]? = some op)
    (hI : op.instruction = @MemoryInst.op _ _ opcode types ty dst opv args checks addresses)
    (h : memory.StepWith c s n) :
    c.placements = [] ∧ n.resourceExhausted = false ∧ ∃ values afterReads operands result effects changed,
      c.answer = some (result, effects, changed) ∧ memory.readArgs args s = some (values, afterReads) ∧
      addresses.mapM (memory.resolveAddress (prepareAddresses afterReads addresses) false) = some operands ∧
      language.operation memory.declarations opcode types ty values profile.memoryTarget operands
        (operationStore (prepareAddresses afterReads addresses) false) result effects changed := by
  have hOp : ∀ p ex, memory.StepOutcomeChoice c s p ex → c.placements = [] ∧ ex = false ∧
      ∃ values afterReads operands result effects changed,
        c.answer = some (result, effects, changed) ∧ memory.readArgs args s = some (values, afterReads) ∧
        addresses.mapM (memory.resolveAddress (prepareAddresses afterReads addresses) false) = some operands ∧
        language.operation memory.declarations opcode types ty values profile.memoryTarget operands
          (operationStore (prepareAddresses afterReads addresses) false) result effects changed := by
    rintro p ex ⟨blk', hK', hM⟩
    rw [hK] at hK'; cases hK'
    rw [hO] at hM; dsimp only at hM; rw [hI] at hM; dsimp only [InstructionStepChoice] at hM
    obtain ⟨values, afterReads, operands, result, effects, changed, stored, hA, hR, -, hAd, hOpn, -, hD, -⟩ := hM
    simp only [Bool.or_false, DestOutcomeWith, Bool.false_eq_true, ↓reduceIte] at hD
    cases ex
    · exact ⟨hD.1, rfl, values, afterReads, operands, result, effects, changed, hA, hR, hAd, hOpn⟩
    · exact hD.elim
  unfold StepWith at h
  split at h
  · exact h.elim
  split at h
  · obtain ⟨-, p, hp⟩ := h
    exact Bool.noConfusion (hOp p true hp).2.1
  · rename_i hx
    obtain ⟨hP, -, rest⟩ := hOp n false h
    exact ⟨hP, by simpa using hx, rest⟩

end Concrete.Interfaces.Memory

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **An exhausting register-view step has an unfittable request** and consumes no placement. -/
theorem SpikeRegView.StepWith.exhausted_request {rv : SpikeRegView lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile}
    (h : rv.StepWith c s n) (hx : n.resourceExhausted = true) :
    c.placements = [] ∧ ∃ r, rv.StepRequest c.answer s r ∧ ∀ pls, ¬ r.Fits profile pls := by
  unfold SpikeRegView.StepWith at h
  by_cases hs : s.resourceExhausted = true
  · simp [hs] at h
  simp only [hs, hx, Bool.false_eq_true, ↓reduceIte] at h
  obtain ⟨-, p, body, blk, hb, hk, h⟩ := h
  split at h
  · rename_i op hop
    cases op with
    | located o inst =>
      obtain ⟨hP, r, hr, hu⟩ := Memory.InstructionStepChoice.exhausted_request h
      exact ⟨hP, r, ⟨body, blk, hb, hk, by rw [hop]; exact hr⟩, hu⟩
    | synthetic site syn =>
      cases syn with
      | transfer dests args =>
        obtain ⟨-, vs, a, st, hr, -, hp, -⟩ := h
        exact ⟨hp.1, _, ⟨body, blk, hb, hk, by rw [hop]; exact ⟨vs, a, hr, rfl⟩⟩,
          Memory.ParamOutcomeWith.exhausted_unfit hp⟩
      | load mode dst src =>
        obtain ⟨-, v, a, st, hr, hp, -⟩ := h
        exact ⟨hp.1, _, ⟨body, blk, hb, hk, by rw [hop]; exact ⟨v, a, hr, rfl⟩⟩,
          Memory.ParamOutcomeWith.exhausted_unfit hp⟩
  · rename_i hop
    obtain ⟨hP, r, hr, hu⟩ := Memory.ControlStepChoice.exhausted_request h.2
    exact ⟨hP, r, ⟨body, blk, hb, hk, by rw [hop]; exact ⟨h.1, hr⟩⟩, hu⟩

/-- **Exhaustion is choice-independent across the two sides (rd20; review item 5).** A source step
at `c₀` and a target step at `ch` with the same answer and agreeing requests exhaust together, and
when they exhaust the source steps at the target's choice. Each side's checkpoint
(`StateCore`, `ResidentHandles`) is its own reachable invariant. Every per-kind backward step uses
this for its exhausted case; it supplies only the request agreement. -/
theorem exhaustion_bridge {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {c₀ ch : StepChoice language} {q q' n₀ qT : MemoryRegisters language profile}
    (wf : mem.LayoutsWF) (wf' : rv.metaView.LayoutsWF)
    (hC : Memory.StateCore q) (rh : ResidentHandles mem q)
    (hC' : Memory.StateCore q') (rh' : ResidentHandles rv.metaView q')
    (hS : mem.StepWith c₀ q n₀) (hT : rv.StepWith ch q' qT) (hAns : c₀.answer = ch.answer)
    (hAgree : ∀ rS rT, mem.StepRequest c₀.answer q rS → rv.StepRequest ch.answer q' rT → rS = rT) :
    n₀.resourceExhausted = qT.resourceExhausted ∧ (qT.resourceExhausted = true → mem.StepWith ch q n₀) := by
  cases hn : n₀.resourceExhausted <;> cases hq : qT.resourceExhausted
  · exact ⟨rfl, nofun⟩
  · obtain ⟨rS, hrS, fitS⟩ := Memory.StepWith.request wf hC rh hS hn
    obtain ⟨-, rT, hrT, hu⟩ := SpikeRegView.StepWith.exhausted_request hT hq
    exact (hu _ (hAgree _ _ hrS hrT ▸ fitS)).elim
  · obtain ⟨rT, hrT, fitT⟩ := SpikeRegView.StepWith.request wf' hC' rh' hT hq
    obtain ⟨-, rS, hrS, hu⟩ := Memory.StepWith.exhausted_request hS hn
    exact (hu _ ((hAgree _ _ hrS hrT).symm ▸ fitT)).elim
  · refine ⟨rfl, fun _ => ?_⟩
    have h₀ := (Memory.StepWith.exhausted_request hS hn).1
    have h₁ := (SpikeRegView.StepWith.exhausted_request hT hq).1
    have hc : c₀ = ch := by
      obtain ⟨p₀, a₀⟩ := c₀
      obtain ⟨p₁, a₁⟩ := ch
      dsimp only at hAns h₀ h₁
      subst hAns h₀ h₁
      rfl
    exact hc ▸ hS

end Concrete.Memory.SSARenamingSpike
