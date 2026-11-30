import Concrete.Memory.SSARenamingProgramStep

/-!
# The register view at a choice (IR1 spike, unsealed)

`SpikeRegView.opStepChoice`, `SpikeRegView.StepOutcomeChoice` and `SpikeRegView.StepWith`, built
from the shared choice-threaded primitives (`SSARenamingStepChoice`), and the anti-vacuity lemma
`SpikeRegView.step_iff_stepWith`. Early in the import order so the program-level progress lemmas
(`return_progress_at`) can state the register view's step at a choice.
-/
namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! ## The register view at a choice -/

/-- `SpikeRegView.opStep` at the choice `c`: `.located` is `InstructionStepChoice` with
`startDefinitions`, and the synthetic transfer and load use `ParamOutcomeWith`. -/
def SpikeRegView.opStepChoice (rv : SpikeRegView lang profile) (c : StepChoice language)
    (state next : MemoryRegisters language profile) (op : MemoryViewOp lang) (exhausting : Bool) : Prop :=
  match op with
  | .located _ inst => rv.metaView.InstructionStepChoice c state next false true inst exhausting
  | .synthetic _ (.transfer dests args) =>
    let mDests : List (Sigma (MemoryPlace language.operands.Ty)) :=
      dests.map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩
    c.answer = none ∧ ∃ values afterRead stored,
      rv.metaView.readOperands args state = some (values, afterRead) ∧
      args.map Sigma.fst = dests.map Sigma.fst ∧
      rv.metaView.ParamOutcomeWith mDests values c.placements afterRead stored exhausting ∧
      next = stored.advance
  | .synthetic _ (.load mode dst src) =>
    c.answer = none ∧ ∃ value afterRead stored,
      rv.metaView.readValue state (mode.toMemoryRead src) = some (value, afterRead) ∧
      rv.metaView.ParamOutcomeWith [⟨_, dst⟩] [value] c.placements afterRead stored exhausting ∧
      next = stored.advance

def SpikeRegView.StepOutcomeChoice (rv : SpikeRegView lang profile) (c : StepChoice language)
    (s n : MemoryRegisters language profile) (exhausting : Bool) : Prop :=
  ∃ body blk, rv.bodyAt s.frame s.block = some body ∧ rv.metaView.blockAt s = some blk ∧
    match body[s.instruction]? with
    | some op => rv.opStepChoice c s n op exhausting
    | none => s.instruction = body.length ∧ rv.metaView.ControlStepChoice c s n blk.ending exhausting

/-- **`SpikeRegView.Step` at the choice `c`.** -/
def SpikeRegView.StepWith (rv : SpikeRegView lang profile) (c : StepChoice language)
    (s n : MemoryRegisters language profile) : Prop :=
  if s.resourceExhausted then False else if n.resourceExhausted then
    n = {s with resourceExhausted := true} ∧ ∃ p, rv.StepOutcomeChoice c s p true
  else rv.StepOutcomeChoice c s n false

theorem SpikeRegView.opStep_iff {rv : SpikeRegView lang profile} {s n : MemoryRegisters language profile}
    {op : MemoryViewOp lang} {ex : Bool} :
    rv.opStep s n op ex ↔ ∃ c : StepChoice language, rv.opStepChoice c s n op ex := by
  match op with
  | .located _ inst => exact Memory.instructionStepWith_iff
  | .synthetic _ (.transfer dests args) =>
    simp only [SpikeRegView.opStep, SpikeRegView.opStepChoice]
    constructor
    · rintro ⟨v, a, st, h1, h2, h3, h4⟩
      obtain ⟨pls, h⟩ := Memory.paramOutcome_iff.mp h3
      exact ⟨⟨pls, none⟩, rfl, v, a, st, h1, h2, h, h4⟩
    · rintro ⟨c, -, v, a, st, h1, h2, h3, h4⟩
      exact ⟨v, a, st, h1, h2, Memory.paramOutcome_iff.mpr ⟨_, h3⟩, h4⟩
  | .synthetic _ (.load mode dst src) =>
    simp only [SpikeRegView.opStep, SpikeRegView.opStepChoice]
    constructor
    · rintro ⟨v, a, st, h1, h2, h3⟩
      obtain ⟨pls, h⟩ := Memory.paramOutcome_iff.mp h2
      exact ⟨⟨pls, none⟩, rfl, v, a, st, h1, h, h3⟩
    · rintro ⟨c, -, v, a, st, h1, h2, h3⟩
      exact ⟨v, a, st, h1, Memory.paramOutcome_iff.mpr ⟨_, h2⟩, h3⟩

theorem SpikeRegView.stepOutcome_iff {rv : SpikeRegView lang profile} {s n : MemoryRegisters language profile}
    {ex : Bool} :
    rv.StepOutcome s n ex ↔ ∃ c : StepChoice language, rv.StepOutcomeChoice c s n ex := by
  constructor
  · rintro ⟨body, b, hbd, hb, h⟩
    cases hop : body[s.instruction]? with
    | some op =>
      rw [hop] at h
      obtain ⟨c, h⟩ := SpikeRegView.opStep_iff.mp h
      exact ⟨c, body, b, hbd, hb, by rw [hop]; exact h⟩
    | none =>
      rw [hop] at h
      obtain ⟨c, h'⟩ := Memory.controlStep_iff.mp h.2
      exact ⟨c, body, b, hbd, hb, by rw [hop]; exact ⟨h.1, h'⟩⟩
  · rintro ⟨c, body, b, hbd, hb, h⟩
    refine ⟨body, b, hbd, hb, ?_⟩
    cases hop : body[s.instruction]? with
    | some op => rw [hop] at h; exact SpikeRegView.opStep_iff.mpr ⟨c, h⟩
    | none => rw [hop] at h; exact ⟨h.1, Memory.controlStep_iff.mpr ⟨c, h.2⟩⟩

/-- **Anti-vacuity, register view**: a step is a step at some choice, and conversely. -/
theorem SpikeRegView.step_iff_stepWith {rv : SpikeRegView lang profile} {s n : MemoryRegisters language profile} :
    rv.Step s n ↔ ∃ c : StepChoice language, rv.StepWith c s n := by
  unfold SpikeRegView.Step SpikeRegView.StepWith
  by_cases h1 : s.resourceExhausted = true
  · simp [h1]
  · by_cases h2 : n.resourceExhausted = true
    · simp only [h1, h2, Bool.false_eq_true, ↓reduceIte]
      constructor
      · rintro ⟨rfl, p, hp⟩
        obtain ⟨c, h⟩ := SpikeRegView.stepOutcome_iff.mp hp
        exact ⟨c, rfl, p, h⟩
      · rintro ⟨c, rfl, p, hp⟩
        exact ⟨rfl, p, SpikeRegView.stepOutcome_iff.mpr ⟨c, hp⟩⟩
    · simp only [h1, h2, Bool.false_eq_true, ↓reduceIte]
      exact SpikeRegView.stepOutcome_iff

end Concrete.Memory.SSARenamingSpike
