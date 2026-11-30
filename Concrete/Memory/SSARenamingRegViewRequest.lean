import Concrete.Memory.SSARenamingRequest

/-!
# The allocation request of a register-view step (IR1 spike, unsealed; rd18 task 3, rd17 gap 3)

The register-view counterpart of `SSARenamingRequest`. A register-view step runs a located
instruction (with `startDefinitions = true`), a synthetic `transfer` (the materialized
destinations after the capture reads), a synthetic `load` (one destination after the read), or a
block ending. Each requests the fresh layouts it reserves on the heap it reserves them on, and
every request is stated with the `Memory` request vocabulary on `rv.metaView`:

- `SpikeRegView.OpRequest`, `SpikeRegView.StepRequest`, with `.det`;
- `SpikeRegView.opStepChoice_request`, `SpikeRegView.StepWith.request`: a normal step at a choice
  makes its request fit the choice's placements;
- `SpikeRegView.opStepChoice_swap`, `SpikeRegView.StepWith.swap`: a normal step runs at every
  placement list its request fits, with the same answer.

The checkpoint hypothesis is `ResidentHandles` of the register-view state.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open Concrete.Interfaces.Memory (Request InstructionRequest ControlRequest)
open Concrete.Memory (ResidentHandles)
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **The request of a register-view operation** at the operation answer `answer`. -/
def SpikeRegView.OpRequest (rv : SpikeRegView lang profile)
    (answer : Option (language.operands.Val × List language.operands.Event × OperationStore language.operands.Val))
    (state : MemoryRegisters language profile) (r : Request) : MemoryViewOp lang → Prop
  | .located _ inst => rv.metaView.InstructionRequest answer state false true r inst
  | .synthetic _ (.transfer dests args) => ∃ values afterRead,
      rv.metaView.readOperands args state = some (values, afterRead) ∧
      r = rv.metaView.writeRequest afterRead (dests.map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩)
  | .synthetic _ (.load mode dst src) => ∃ value afterRead,
      rv.metaView.readValue state (mode.toMemoryRead src) = some (value, afterRead) ∧
      r = rv.metaView.writeRequest afterRead [⟨_, dst⟩]

/-- **The request of a register-view step** from `state` at the operation answer `answer`. -/
def SpikeRegView.StepRequest (rv : SpikeRegView lang profile)
    (answer : Option (language.operands.Val × List language.operands.Event × OperationStore language.operands.Val))
    (state : MemoryRegisters language profile) (r : Request) : Prop :=
  ∃ body blk, rv.bodyAt state.frame state.block = some body ∧ rv.metaView.blockAt state = some blk ∧
    match body[state.instruction]? with
    | some op => rv.OpRequest answer state r op
    | none => state.instruction = body.length ∧ rv.metaView.ControlRequest state r blk.ending

theorem SpikeRegView.OpRequest.det {rv : SpikeRegView lang profile} {answer}
    {s : MemoryRegisters language profile} {op : MemoryViewOp lang} {r₁ r₂ : Request}
    (h₁ : rv.OpRequest answer s r₁ op) (h₂ : rv.OpRequest answer s r₂ op) : r₁ = r₂ := by
  match op with
  | .located _ inst => exact Memory.InstructionRequest.det h₁ h₂
  | .synthetic _ (.transfer dests args) =>
    obtain ⟨v, a, hr, rfl⟩ := h₁
    obtain ⟨v', a', hr', rfl⟩ := h₂
    obtain ⟨rfl, rfl⟩ := Memory.readOperands_det hr hr'
    rfl
  | .synthetic _ (.load mode dst src) =>
    obtain ⟨v, a, hr, rfl⟩ := h₁
    obtain ⟨v', a', hr', rfl⟩ := h₂
    obtain ⟨rfl, rfl⟩ := Memory.readValue_det hr hr'
    rfl

theorem SpikeRegView.StepRequest.det {rv : SpikeRegView lang profile} {answer}
    {s : MemoryRegisters language profile} {r₁ r₂ : Request} (hM : rv.metaView.MatSized s)
    (h₁ : rv.StepRequest answer s r₁) (h₂ : rv.StepRequest answer s r₂) : r₁ = r₂ := by
  obtain ⟨body, blk, hb, hk, h₁⟩ := h₁
  obtain ⟨body', blk', hb', hk', h₂⟩ := h₂
  rw [hb] at hb'; cases hb'
  rw [hk] at hk'; cases hk'
  cases hop : body[s.instruction]? with
  | some op =>
    rw [hop] at h₁ h₂
    exact SpikeRegView.OpRequest.det h₁ h₂
  | none =>
    rw [hop] at h₁ h₂
    exact Memory.ControlRequest.det hM h₁.2 h₂.2

/-- **The request of a register-view operation** fits the placements it consumes. -/
theorem SpikeRegView.opStepChoice_request {rv : SpikeRegView lang profile} (wf : rv.metaView.LayoutsWF)
    {c : StepChoice language} {s n : MemoryRegisters language profile} {op : MemoryViewOp lang}
    (rh : ResidentHandles rv.metaView s) (h : rv.opStepChoice c s n op false) :
    ∃ r, rv.OpRequest c.answer s r op ∧ r.Fits profile c.placements := by
  match op with
  | .located _ inst => exact Memory.InstructionStepChoice.request wf rh h
  | .synthetic _ (.transfer dests args) =>
    obtain ⟨-, v, a, st, hr, -, hp, -⟩ := h
    exact ⟨_, ⟨v, a, hr, rfl⟩, Memory.ParamOutcomeWith.request wf
      (Concrete.Memory.residentHandles_of_readOperands rh hr).ck hp⟩
  | .synthetic _ (.load mode dst src) =>
    obtain ⟨-, v, a, st, hr, hp, -⟩ := h
    exact ⟨_, ⟨v, a, hr, rfl⟩, Memory.ParamOutcomeWith.request wf
      (Concrete.Memory.residentHandles_of_readValue rh hr).ck hp⟩

/-- **Choice swap for a register-view operation**: a normal operation at `c` runs normally at
every placement list its request fits, with the same answer. -/
theorem SpikeRegView.opStepChoice_swap {rv : SpikeRegView lang profile} (wf : rv.metaView.LayoutsWF)
    {c : StepChoice language} {pls : List Placement} {s n₀ : MemoryRegisters language profile}
    {op : MemoryViewOp lang} (rh : ResidentHandles rv.metaView s) (h : rv.opStepChoice c s n₀ op false)
    (fits : ∀ r, rv.OpRequest c.answer s r op → r.Fits profile pls) :
    ∃ n, rv.opStepChoice {c with placements := pls} s n op false ∧
      n.resourceExhausted = n₀.resourceExhausted := by
  match op with
  | .located _ inst => exact Memory.InstructionStepChoice.swap wf rh h fits
  | .synthetic _ (.transfer dests args) =>
    obtain ⟨ha, v, a, st, hr, hty, hp, rfl⟩ := h
    obtain ⟨st', hp'⟩ := Memory.ParamOutcomeWith.swap wf
      (Concrete.Memory.residentHandles_of_readOperands rh hr).ck hp (fits _ ⟨v, a, hr, rfl⟩)
    exact ⟨st'.advance, ⟨ha, v, a, st', hr, hty, hp', rfl⟩,
      (Memory.WriteParamsWith.flag hp').trans (Memory.WriteParamsWith.flag hp).symm⟩
  | .synthetic _ (.load mode dst src) =>
    obtain ⟨ha, v, a, st, hr, hp, rfl⟩ := h
    obtain ⟨st', hp'⟩ := Memory.ParamOutcomeWith.swap wf
      (Concrete.Memory.residentHandles_of_readValue rh hr).ck hp (fits _ ⟨v, a, hr, rfl⟩)
    exact ⟨st'.advance, ⟨ha, v, a, st', hr, hp', rfl⟩,
      (Memory.WriteParamsWith.flag hp').trans (Memory.WriteParamsWith.flag hp).symm⟩

theorem SpikeRegView.StepWith.normal {rv : SpikeRegView lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} (h : rv.StepWith c s n) (hn : n.resourceExhausted = false) :
    s.resourceExhausted = false ∧ rv.StepOutcomeChoice c s n false := by
  unfold SpikeRegView.StepWith at h
  cases hs : s.resourceExhausted
  · rw [hs, hn] at h; simp only [Bool.false_eq_true, ↓reduceIte] at h; exact ⟨rfl, h⟩
  · rw [hs] at h; simp at h

theorem SpikeRegView.StepWith.of_normal {rv : SpikeRegView lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} (hs : s.resourceExhausted = false)
    (hn : n.resourceExhausted = false) (h : rv.StepOutcomeChoice c s n false) : rv.StepWith c s n := by
  unfold SpikeRegView.StepWith
  rw [hs, hn]; simp only [Bool.false_eq_true, ↓reduceIte]; exact h

/-- **A register-view step at a located instruction** is the instruction's step at the same choice:
normal, or exhausting from some outcome. -/
theorem SpikeRegView.StepWith.located_inv {rv : SpikeRegView lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} {body : List (MemoryViewOp lang)} {orig : Origin}
    {inst : MemoryInst lang} (hB : rv.bodyAt s.frame s.block = some body)
    (hOp : body[s.instruction]? = some (.located orig inst)) (h : rv.StepWith c s n) :
    s.resourceExhausted = false ∧
      ((n.resourceExhausted = false ∧ rv.metaView.InstructionStepChoice c s n false true inst false) ∨
        (n = {s with resourceExhausted := true} ∧
          ∃ p, rv.metaView.InstructionStepChoice c s p false true inst true)) := by
  unfold SpikeRegView.StepWith at h
  cases hs : s.resourceExhausted
  · refine ⟨rfl, ?_⟩
    cases hn : n.resourceExhausted
    · simp only [hs, hn, Bool.false_eq_true, ↓reduceIte] at h
      obtain ⟨b, k, hb, -, hM⟩ := h
      rw [hB] at hb; cases hb
      rw [hOp] at hM
      exact .inl ⟨rfl, hM⟩
    · simp only [hs, hn, Bool.false_eq_true, ↓reduceIte] at h
      obtain ⟨rfl, p, b, k, hb, -, hM⟩ := h
      rw [hB] at hb; cases hb
      rw [hOp] at hM
      exact .inr ⟨rfl, p, hM⟩
  · simp [hs] at h

/-- **The request of a register-view step** fits the placements a normal step consumes. -/
theorem SpikeRegView.StepWith.request {rv : SpikeRegView lang profile} (wf : rv.metaView.LayoutsWF)
    {c : StepChoice language} {s n : MemoryRegisters language profile}
    (hC : Memory.StateCore s) (rh : ResidentHandles rv.metaView s) (h : rv.StepWith c s n) (hn : n.resourceExhausted = false) :
    ∃ r, rv.StepRequest c.answer s r ∧ r.Fits profile c.placements := by
  obtain ⟨hRun, body, blk, hb, hk, h⟩ := h.normal hn
  cases hop : body[s.instruction]? with
  | some op =>
    rw [hop] at h
    obtain ⟨r, hr, fits⟩ := SpikeRegView.opStepChoice_request wf rh h
    exact ⟨r, ⟨body, blk, hb, hk, by rw [hop]; exact hr⟩, fits⟩
  | none =>
    rw [hop] at h
    obtain ⟨r, hr, fits⟩ := Memory.ControlStepChoice.request wf hC rh h.2
    exact ⟨r, ⟨body, blk, hb, hk, by rw [hop]; exact ⟨h.1, hr⟩⟩, fits⟩

/-- **Choice swap for a register-view step**: a normal step at `c` runs normally at every
placement list its request fits, with the same answer. -/
theorem SpikeRegView.StepWith.swap {rv : SpikeRegView lang profile} (wf : rv.metaView.LayoutsWF)
    {c : StepChoice language} {pls : List Placement} {s n₀ : MemoryRegisters language profile}
    (hC : Memory.StateCore s) (rh : ResidentHandles rv.metaView s) (h : rv.StepWith c s n₀) (hn : n₀.resourceExhausted = false)
    (fits : ∀ r, rv.StepRequest c.answer s r → r.Fits profile pls) :
    ∃ n, rv.StepWith {c with placements := pls} s n ∧ n.resourceExhausted = false := by
  obtain ⟨hRun, body, blk, hb, hk, h⟩ := h.normal hn
  cases hop : body[s.instruction]? with
  | some op =>
    rw [hop] at h
    obtain ⟨n, h', hf⟩ := SpikeRegView.opStepChoice_swap wf rh h
      (fun r hr => fits r ⟨body, blk, hb, hk, by rw [hop]; exact hr⟩)
    have hn' : n.resourceExhausted = false := hf.trans hn
    exact ⟨n, SpikeRegView.StepWith.of_normal hRun hn' ⟨body, blk, hb, hk, by rw [hop]; exact h'⟩, hn'⟩
  | none =>
    rw [hop] at h
    obtain ⟨n, h', hf⟩ := Memory.ControlStepChoice.swap wf hC rh h.2
      (fun r hr => fits r ⟨body, blk, hb, hk, by rw [hop]; exact ⟨h.1, hr⟩⟩)
    have hn' : n.resourceExhausted = false := hf.trans hn
    exact ⟨n, SpikeRegView.StepWith.of_normal hRun hn' ⟨body, blk, hb, hk, by rw [hop]; exact ⟨h.1, h'⟩⟩, hn'⟩

end Concrete.Memory.SSARenamingSpike
