import Concrete.Memory.SSARenamingProgramStep

/-!
# Choice-indexed steps (IR1 spike, unsealed; rd15 allocation option 1)

`Memory.Step` and `SpikeRegView.Step` are not deterministic (`SSARenamingNondetWitness`): the
allocator picks the address of each fresh nonempty materialized root (C8, `Mem.Memory.alloc`),
and `CoreLanguage.operation` is a relation (the environment answers an operation). Both are
intended. The choice is explicit (the definitions and the anti-vacuity lemmas are in
`SSARenamingStepChoice`, so the simulation lemmas can state their steps at a choice; the register
view at a choice and determinism per choice are here):

- `StepChoice`: the ordered allocator placements of one step, one per `Begins` of a fresh nonempty
  materialized root (including each inside `WriteParams.cons`), consumed exactly, plus the
  operation answer `(result, effects, after)` of an `.op`.
- One choice-threaded definition for both semantics: `Memory.BeginsAt`, `Memory.WriteParamsWith`,
  `Memory.ParamOutcomeWith`, `Memory.InstructionStepChoice`, `Memory.ControlStepChoice`;
  `Memory.StepWith` and `SpikeRegView.StepWith` are built from them (`.located` delegates to the
  same `InstructionStepChoice`, the synthetic transfer and load use the same `ParamOutcomeWith`).
- **Anti-vacuity**: `Memory.step_iff_stepWith` and `SpikeRegView.step_iff_stepWith`
  (`Step s n ↔ ∃ c, StepWith c s n`, both directions).
- **Determinism per choice**: `Memory.StepWith.det`, `SpikeRegView.StepWith.det`. It includes the
  exclusion of the exhausted and normal outcomes at one choice.
- An exhausted outcome consumes no placement (`ParamOutcomeWith` and `.beginLifetime` require
  `placements = []` when exhausting): a bad placement has no successor and never exhausts.
  Exhaustion is the sealed choice-free condition (`¬ ParamSpaceFits`, `¬ ∃ next, Begins`).

At the reseal the sealed `Begins`/`WriteParams` take the placement explicitly and
`Step := ∃ c, StepWith c`; the `↔` lemmas then become `Iff.rfl` (reseal decision 6).

Determinism needs two facts beyond the choice: `memory.LayoutsWF` (static; a normal
parameter write witnesses a joint placement, `ParamsValid.spaceFits`) and `MatSized` (every
backing handle of the active frame belongs to a nonempty layout, so `Ends` frees or not by the
layout alone). `MatSized` is `FrameWF.matNonempty` of `StateWF`.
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

namespace Concrete.Interfaces.Memory

open Concrete.Memory.SSARenamingSpike
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! ## Determinism per choice -/

/-- Every backing handle of the active frame belongs to a root with a nonempty layout. A
reachable fact (`FrameWF.matNonempty`): `Begins` backs only nonempty layouts. -/
def MatSized (memory : Memory lang profile) (q : MemoryRegisters language profile) : Prop :=
  ∀ e ∈ q.materialized, ∃ l, memory.layoutAt q.frame e.1 = some l ∧ 0 < l.size

theorem readValue_frame_materialized {memory : Memory lang profile} {s s' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {rd : MemoryRead language.operands.Ty lang.literal ty}
    {v : language.operands.Val} (h : memory.readValue s rd = some (v, s')) :
    s'.frame = s.frame ∧ s'.materialized = s.materialized := by
  cases rd with
  | literal lit =>
    rw [Memory.readLiteral_eq] at h
    obtain ⟨_, _, h⟩ := Option.map_eq_some_iff.mp h
    cases (Prod.mk.inj h).2
    exact ⟨rfl, rfl⟩
  | copy p =>
    obtain rfl := ((Memory.copyRead_iff memory s p v s').mp h).2.2.2
    exact ⟨rfl, rfl⟩
  | move p =>
    simp only [Memory.readValue, bind, Option.bind] at h
    cases ho : Own.move (memory.ownerView s p.logical.root ty .owned).1
        (memory.ownerView s p.logical.root ty .owned).2 <;>
      cases hv : memory.loadValue s p <;> simp only [ho, hv] at h <;> try contradiction
    split at h
    · obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj h); exact ⟨rfl, rfl⟩
    · obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj h); exact ⟨rfl, rfl⟩

theorem MatSized.readValue {memory : Memory lang profile} {s s' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {rd : MemoryRead language.operands.Ty lang.literal ty}
    {v : language.operands.Val} (hM : memory.MatSized s) (h : memory.readValue s rd = some (v, s')) :
    memory.MatSized s' := by
  obtain ⟨hF, hMat⟩ := readValue_frame_materialized h
  intro e he
  rw [hF]; exact hM e (hMat ▸ he)

theorem MatSized.readOperands {memory : Memory lang profile} :
    ∀ {xs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
      {s s' : MemoryRegisters language profile} {vs : List language.operands.Val},
      memory.MatSized s → memory.readOperands xs s = some (vs, s') → memory.MatSized s'
  | [], s, s', vs, hM, h => by
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨_, rfl⟩ := h; exact hM
  | ⟨_, rd⟩ :: rest, s, s', vs, hM, h => by
    simp only [Memory.readOperands, bind, Option.bind] at h
    cases h1 : memory.readValue s rd with
    | none => simp [h1] at h
    | some p =>
      obtain ⟨v, mid⟩ := p
      simp only [h1] at h
      cases h2 : memory.readOperands rest mid with
      | none => simp [h2] at h
      | some q =>
        obtain ⟨vs', fin⟩ := q
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨_, rfl⟩ := h
        exact MatSized.readOperands (hM.readValue h1) h2

theorem Ends.det {memory : Memory lang profile} {s n1 n2 : MemoryRegisters language profile} {p : PlaceId}
    (hM : memory.MatSized s) (h1 : memory.Ends s p n1) (h2 : memory.Ends s p n2) : n1 = n2 := by
  obtain ⟨-, h1⟩ := h1
  obtain ⟨-, h2⟩ := h2
  rcases h1 with ⟨hv1, rfl⟩ | ⟨hm1, ⟨l1, hl1, hz1, rfl⟩ | ⟨r1, b1, y1, hr1, hp1, hf1, rfl⟩⟩ <;>
  rcases h2 with ⟨hv2, rfl⟩ | ⟨hm2, ⟨l2, hl2, hz2, rfl⟩ | ⟨r2, b2, y2, hr2, hp2, hf2, rfl⟩⟩
  · rfl
  · first | rfl | (rw [hv1] at hm2; cases hm2)
  · first | rfl | (rw [hv1] at hm2; cases hm2)
  · first | rfl | (rw [hv2] at hm1; cases hm1)
  · rfl
  · obtain ⟨l, hl, hpos⟩ := hM _ (alist_lookup_mem hr2)
    rw [hl1] at hl; cases hl; omega
  · first | rfl | (rw [hv2] at hm1; cases hm1)
  · obtain ⟨l, hl, hpos⟩ := hM _ (alist_lookup_mem hr1)
    rw [hl2] at hl; cases hl; omega
  · rw [hr1] at hr2; cases hr2
    rw [hp1] at hp2; cases hp2
    rw [hf1] at hf2; cases hf2
    rfl

theorem MatSized.ends {memory : Memory lang profile} {s n : MemoryRegisters language profile} {p : PlaceId}
    (hM : memory.MatSized s) (h : memory.Ends s p n) : memory.MatSized n := by
  obtain ⟨-, h⟩ := h
  rcases h with ⟨-, rfl⟩ | ⟨-, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;>
    exact fun e he => hM e (alist_mem_erase_of_mem he)

theorem EndLocals.det {memory : Memory lang profile} {xs : List PlaceId}
    {s n1 : MemoryRegisters language profile} (h1 : memory.EndLocals xs s n1) :
    ∀ {n2}, memory.MatSized s → memory.EndLocals xs s n2 → n1 = n2 := by
  induction h1 with
  | nil => intro n2 _ h2; cases h2; rfl
  | cons he _ ih =>
    intro n2 hM h2
    cases h2 with
    | cons he' hr' =>
      cases Ends.det hM he he'
      exact ih (hM.ends he) hr'

theorem Writes.det {memory : Memory lang profile} {s n1 n2 : MemoryRegisters language profile}
    {ty : language.operands.Ty} {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    (h1 : memory.Writes s p v n1) (h2 : memory.Writes s p v n2) : n1 = n2 :=
  Option.some.inj (h1.2.2.1.symm.trans h2.2.2.1)

theorem BeginsAt.det {memory : Memory lang profile} {s n1 n2 : MemoryRegisters language profile}
    {p : PlaceId} {pl1 pl2 : Option Placement} {L1 L2 : List Placement}
    (h1 : memory.BeginsAt s p pl1 n1) (h2 : memory.BeginsAt s p pl2 n2)
    (hL : pl1.toList ++ L1 = pl2.toList ++ L2) : pl1 = pl2 ∧ L1 = L2 ∧ n1 = n2 := by
  obtain ⟨-, hA | ⟨hm1, l1, hl1, hB1⟩⟩ := h1 <;> obtain ⟨-, hC | ⟨hm2, l2, hl2, hB2⟩⟩ := h2
  · obtain ⟨-, rfl, rfl⟩ := hA
    obtain ⟨-, rfl, rfl⟩ := hC
    simpa using hL
  · rw [hA.1] at hm2; cases hm2
  · rw [hC.1] at hm1; cases hm1
  · rw [hl1] at hl2; cases hl2
    rcases hB1 with ⟨hz1, rfl, rfl⟩ | ⟨hp1, sp1, b1, k1, y1, rfl, ha1, rfl⟩ <;>
    rcases hB2 with ⟨hz2, rfl, rfl⟩ | ⟨hp2, sp2, b2, k2, y2, rfl, ha2, rfl⟩
    · simpa using hL
    · omega
    · omega
    · simp only [Option.toList_some, List.singleton_append, List.cons.injEq, Prod.mk.injEq] at hL
      obtain ⟨⟨rfl, rfl⟩, rfl⟩ := hL
      rw [ha1] at ha2; cases ha2
      exact ⟨rfl, rfl, rfl⟩

theorem WriteParamsWith.det {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {L1 : List Placement} {s n1 : MemoryRegisters language profile}
    (h1 : memory.WriteParamsWith ps vs L1 s n1) :
    ∀ {L2 n2}, memory.WriteParamsWith ps vs L2 s n2 → L1 = L2 → n1 = n2 := by
  induction h1 with
  | nil => intro L2 n2 h2 _; cases h2; rfl
  | cons hs hw _ ih =>
    intro L2 n2 h2 hL
    cases h2 with
    | cons hs' hw' hr' =>
      split at hs
      · rename_i hc
        rw [ite_eq_left hc] at hs'
        obtain ⟨rfl, rfl⟩ := hs
        obtain ⟨rfl, rfl⟩ := hs'
        cases hw.det hw'
        exact ih hr' (by simpa using hL)
      · rename_i hc
        rw [ite_eq_right hc] at hs'
        obtain ⟨rfl, hLL, rfl⟩ := hs.det hs' hL
        cases hw.det hw'
        exact ih hr' hLL

/-- A normal parameter write witnesses a joint placement, so the same transfer cannot exhaust. -/
theorem ParamOutcome.not_with {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {pls : List Placement} {s p n : MemoryRegisters language profile}
    (hx : memory.ParamOutcome ps vs s p true) (hn : memory.WriteParamsWith ps vs pls s n) : False := by
  obtain ⟨-, hv, hnf⟩ := hx
  have tc : memory.TransferCheckpoint s profile.memoryTarget.addressCeiling :=
    hv.1.atCeiling (Nat.min_le_left ..)
  exact hnf (ParamsValid.spaceFits wf (c := profile.memoryTarget.addressCeiling) ⟨tc, n, hn.writeParams⟩)

theorem ParamOutcomeWith.det {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {pls : List Placement} {s n1 n2 : MemoryRegisters language profile}
    (h1 : memory.ParamOutcomeWith ps vs pls s n1 false) (h2 : memory.ParamOutcomeWith ps vs pls s n2 false) :
    n1 = n2 :=
  WriteParamsWith.det h1 h2 rfl

theorem ParamOutcomeWith.excl {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {pls : List Placement} {s p n : MemoryRegisters language profile}
    (h1 : memory.ParamOutcomeWith ps vs pls s p true) (h2 : memory.ParamOutcomeWith ps vs pls s n false) :
    False :=
  ParamOutcome.not_with wf h1.2 h2

theorem outcome_det {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {pls : List Placement} {s n1 n2 : MemoryRegisters language profile} {b : Bool} {P1 P2 : Prop}
    (hP : P1 → P2 → n1 = n2)
    (h1 : if b then memory.ParamOutcomeWith ps vs pls s n1 false else if false then False else pls = [] ∧ P1)
    (h2 : if b then memory.ParamOutcomeWith ps vs pls s n2 false else if false then False else pls = [] ∧ P2) :
    n1 = n2 := by
  cases b with
  | true => exact ParamOutcomeWith.det h1 h2
  | false => exact hP h1.2 h2.2

theorem outcome_excl {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {pls : List Placement} {s p n : MemoryRegisters language profile} {b : Bool} {P1 P2 : Prop}
    (h1 : if b then memory.ParamOutcomeWith ps vs pls s p true else if true then False else pls = [] ∧ P1)
    (h2 : if b then memory.ParamOutcomeWith ps vs pls s n false else if false then False else pls = [] ∧ P2) :
    False := by
  cases b with
  | true => exact ParamOutcomeWith.excl wf h1 h2
  | false => exact h1

theorem readValue_det {memory : Memory lang profile} {s : MemoryRegisters language profile}
    {ty : language.operands.Ty} {rd : MemoryRead language.operands.Ty lang.literal ty}
    {v1 v2 : language.operands.Val} {a1 a2 : MemoryRegisters language profile}
    (h1 : memory.readValue s rd = some (v1, a1)) (h2 : memory.readValue s rd = some (v2, a2)) :
    v1 = v2 ∧ a1 = a2 := by
  rw [h1] at h2; cases h2; exact ⟨rfl, rfl⟩

theorem readOperands_det {memory : Memory lang profile} {s : MemoryRegisters language profile}
    {xs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {v1 v2 : List language.operands.Val} {a1 a2 : MemoryRegisters language profile}
    (h1 : memory.readOperands xs s = some (v1, a1)) (h2 : memory.readOperands xs s = some (v2, a2)) :
    v1 = v2 ∧ a1 = a2 := by
  rw [h1] at h2; cases h2; exact ⟨rfl, rfl⟩

theorem CallWith.det {memory : Memory lang profile} {callee : FnId}
    {dst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {args : List (Sigma (MemoryRead _ lang.literal))} {pls : List Placement}
    {s n1 n2 : MemoryRegisters language profile}
    (h1 : memory.CallWith callee dst args pls s n1 false) (h2 : memory.CallWith callee dst args pls s n2 false) :
    n1 = n2 := by
  obtain ⟨v, a, g, e, hr, hg, he, -, hp⟩ := h1
  obtain ⟨v', a', g', e', hr', hg', he', -, hp'⟩ := h2
  obtain ⟨rfl, rfl⟩ := readOperands_det hr hr'
  rw [hg] at hg'; cases hg'
  rw [he] at he'; cases he'
  exact hp.det hp'

theorem CallWith.excl {memory : Memory lang profile} (wf : memory.LayoutsWF) {callee : FnId}
    {dst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {args : List (Sigma (MemoryRead _ lang.literal))} {pls : List Placement}
    {s p n : MemoryRegisters language profile}
    (h1 : memory.CallWith callee dst args pls s p true) (h2 : memory.CallWith callee dst args pls s n false) :
    False := by
  obtain ⟨v, a, g, e, hr, hg, he, -, hp⟩ := h1
  obtain ⟨v', a', g', e', hr', hg', he', -, hp'⟩ := h2
  obtain ⟨rfl, rfl⟩ := readOperands_det hr hr'
  rw [hg] at hg'; cases hg'
  rw [he] at he'; cases he'
  exact ParamOutcomeWith.excl wf hp hp'

theorem ReturnWith.det {memory : Memory lang profile} {operand : Option (Sigma (MemoryRead _ lang.literal))}
    {pls : List Placement} {s n1 n2 : MemoryRegisters language profile} (hM : memory.MatSized s)
    (h1 : memory.ReturnWith operand pls s n1 false) (h2 : memory.ReturnWith operand pls s n2 false) :
    n1 = n2 := by
  obtain ⟨c, r, v, a, e, hc, hr, he, -, hp⟩ := h1
  obtain ⟨c', r', v', a', e', hc', hr', he', -, hp'⟩ := h2
  rw [hc] at hc'; cases hc'
  obtain ⟨rfl, rfl⟩ := readOperands_det hr hr'
  cases he.det (hM.readOperands hr) he'
  exact hp.det hp'

theorem ReturnWith.excl {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {operand : Option (Sigma (MemoryRead _ lang.literal))}
    {pls : List Placement} {s p n : MemoryRegisters language profile} (hM : memory.MatSized s)
    (h1 : memory.ReturnWith operand pls s p true) (h2 : memory.ReturnWith operand pls s n false) :
    False := by
  obtain ⟨c, r, v, a, e, hc, hr, he, -, hp⟩ := h1
  obtain ⟨c', r', v', a', e', hc', hr', he', -, hp'⟩ := h2
  rw [hc] at hc'; cases hc'
  obtain ⟨rfl, rfl⟩ := readOperands_det hr hr'
  cases he.det (hM.readOperands hr) he'
  exact ParamOutcomeWith.excl wf hp hp'

theorem TransferWith.det {memory : Memory lang profile} {edge : CFGEdge (Sigma (MemoryRead _ lang.literal))}
    {pls : List Placement} {s n1 n2 : MemoryRegisters language profile}
    (h1 : memory.TransferWith edge pls s n1 false) (h2 : memory.TransferWith edge pls s n2 false) :
    n1 = n2 := by
  obtain ⟨v, a, b, hr, hb, -, hp⟩ := h1
  obtain ⟨v', a', b', hr', hb', -, hp'⟩ := h2
  obtain ⟨rfl, rfl⟩ := readOperands_det hr hr'
  rw [hb] at hb'; cases hb'
  exact hp.det hp'

theorem TransferWith.excl {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {edge : CFGEdge (Sigma (MemoryRead _ lang.literal))}
    {pls : List Placement} {s p n : MemoryRegisters language profile}
    (h1 : memory.TransferWith edge pls s p true) (h2 : memory.TransferWith edge pls s n false) :
    False := by
  obtain ⟨v, a, b, hr, hb, -, hp⟩ := h1
  obtain ⟨v', a', b', hr', hb', -, hp'⟩ := h2
  obtain ⟨rfl, rfl⟩ := readOperands_det hr hr'
  rw [hb] at hb'; cases hb'
  exact ParamOutcomeWith.excl wf hp hp'

theorem InstructionStepChoice.det {memory : Memory lang profile} {c : StepChoice language}
    {s n1 n2 : MemoryRegisters language profile} {logical sd : Bool} {inst : MemoryInst lang}
    (hM : memory.MatSized s)
    (h1 : memory.InstructionStepChoice c s n1 logical sd inst false)
    (h2 : memory.InstructionStepChoice c s n2 logical sd inst false) : n1 = n2 := by
  cases inst with
  | bind dst src =>
    obtain ⟨-, v, a, st, hr, hd, rfl⟩ := h1
    obtain ⟨-, v', a', st', hr', hd', rfl⟩ := h2
    obtain ⟨rfl, rfl⟩ := readValue_det hr hr'
    unfold DestOutcomeWith at hd hd'
    cases outcome_det (fun h h' => Writes.det h h') hd hd'
    rfl
  | assign dst src =>
    simp only [InstructionStepChoice, Bool.false_eq_true, ↓reduceIte] at h1 h2
    obtain ⟨-, -, v, a, st, hr, hw, rfl⟩ := h1
    obtain ⟨-, -, v', a', st', hr', hw', rfl⟩ := h2
    obtain ⟨rfl, rfl⟩ := readValue_det hr hr'
    cases hw.det hw'
    rfl
  | op =>
    obtain ⟨vs, ar, ops, r, e, ch, st, hc, h1a, -, -, -, -, hd, rfl⟩ := h1
    obtain ⟨vs', ar', ops', r', e', ch', st', hc', h2a, -, -, -, -, hd', rfl⟩ := h2
    rw [hc] at hc'; cases hc'
    rw [h1a] at h2a; cases h2a
    unfold DestOutcomeWith at hd hd'
    cases outcome_det (fun h h' => Writes.det h h') hd hd'
    rfl
  | addWithOverflow =>
    obtain ⟨-, -, -, -, lv, al, rv, ar, x, y, st, hl, hr, hx, hy, hd, rfl⟩ := h1
    obtain ⟨-, -, -, -, lv', al', rv', ar', x', y', st', hl', hr', hx', hy', hd', rfl⟩ := h2
    obtain ⟨rfl, rfl⟩ := readValue_det hl hl'
    obtain ⟨rfl, rfl⟩ := readValue_det hr hr'
    cases hx.symm.trans hx'
    cases hy.symm.trans hy'
    cases outcome_det (fun ⟨_, w1, w2⟩ ⟨_, w1', w2'⟩ => by cases w1.det w1'; exact w2.det w2') hd hd'
    rfl
  | beginLifetime place =>
    obtain ⟨-, h1⟩ := h1
    obtain ⟨-, h2⟩ := h2
    simp only [Bool.false_eq_true, ↓reduceIte] at h1 h2
    obtain ⟨pl, st, hp, hb, rfl⟩ := h1
    obtain ⟨pl', st', hp', hb', rfl⟩ := h2
    obtain ⟨-, -, rfl⟩ := hb.det hb' (L1 := []) (L2 := []) (by simp [← hp, ← hp'])
    rfl
  | endLifetime place =>
    simp only [InstructionStepChoice, Bool.false_eq_true, ↓reduceIte] at h1 h2
    obtain ⟨-, -, e, he, rfl⟩ := h1
    obtain ⟨-, -, e', he', rfl⟩ := h2
    cases Ends.det hM he he'
    rfl
  | destructure =>
    obtain ⟨-, v, a, fs, st, hr, -, hf, hp, rfl⟩ := h1
    obtain ⟨-, v', a', fs', st', hr', -, hf', hp', rfl⟩ := h2
    obtain ⟨rfl, rfl⟩ := readValue_det hr hr'
    rw [hf] at hf'; cases hf'
    cases hp.det hp'
    rfl
  | call =>
    exact CallWith.det h1.2.2 h2.2.2

theorem InstructionStepChoice.excl {memory : Memory lang profile} (wf : memory.LayoutsWF)
    {c : StepChoice language}
    {s p n : MemoryRegisters language profile} {logical sd : Bool} {inst : MemoryInst lang}
    (h1 : memory.InstructionStepChoice c s p logical sd inst true)
    (h2 : memory.InstructionStepChoice c s n logical sd inst false) : False := by
  cases inst with
  | bind dst src =>
    obtain ⟨-, v, a, st, hr, hd, -⟩ := h1
    obtain ⟨-, v', a', st', hr', hd', -⟩ := h2
    obtain ⟨rfl, rfl⟩ := readValue_det hr hr'
    unfold DestOutcomeWith at hd hd'
    exact outcome_excl wf hd hd'
  | assign dst src => simp [InstructionStepChoice] at h1
  | op =>
    obtain ⟨vs, ar, ops, r, e, ch, st, hc, h1a, -, -, -, -, hd, -⟩ := h1
    obtain ⟨vs', ar', ops', r', e', ch', st', hc', h2a, -, -, -, -, hd', -⟩ := h2
    rw [hc] at hc'; cases hc'
    rw [h1a] at h2a; cases h2a
    unfold DestOutcomeWith at hd hd'
    exact outcome_excl wf hd hd'
  | addWithOverflow =>
    obtain ⟨-, -, -, -, lv, al, rv, ar, x, y, st, hl, hr, hx, hy, hd, -⟩ := h1
    obtain ⟨-, -, -, -, lv', al', rv', ar', x', y', st', hl', hr', hx', hy', hd', -⟩ := h2
    obtain ⟨rfl, rfl⟩ := readValue_det hl hl'
    obtain ⟨rfl, rfl⟩ := readValue_det hr hr'
    cases hx.symm.trans hx'
    cases hy.symm.trans hy'
    exact outcome_excl wf hd hd'
  | beginLifetime place =>
    obtain ⟨-, h1⟩ := h1
    obtain ⟨-, h2⟩ := h2
    simp only [Bool.false_eq_true, ↓reduceIte] at h1 h2
    obtain ⟨pl, st, -, hb, -⟩ := h2
    exact h1.2.unavailable ⟨_, hb.begins⟩
  | endLifetime place => simp [InstructionStepChoice] at h1
  | destructure =>
    obtain ⟨-, v, a, fs, st, hr, -, hf, hp, -⟩ := h1
    obtain ⟨-, v', a', fs', st', hr', -, hf', hp', -⟩ := h2
    obtain ⟨rfl, rfl⟩ := readValue_det hr hr'
    rw [hf] at hf'; cases hf'
    exact ParamOutcomeWith.excl wf hp hp'
  | call =>
    exact CallWith.excl wf h1.2.2 h2.2.2

theorem ControlStepChoice.det {memory : Memory lang profile} {c : StepChoice language}
    {s n1 n2 : MemoryRegisters language profile} {ending : MemoryTerm lang} (hM : memory.MatSized s)
    (h1 : memory.ControlStepChoice c s n1 ending false) (h2 : memory.ControlStepChoice c s n2 ending false) :
    n1 = n2 := by
  obtain ⟨-, h1⟩ := h1
  obtain ⟨-, h2⟩ := h2
  cases ending with
  | jump edge => exact TransferWith.det h1 h2
  | branch test yes no =>
    obtain ⟨v, a, f, hr, ht, h1⟩ := h1
    obtain ⟨v', a', f', hr', ht', h2⟩ := h2
    obtain ⟨rfl, rfl⟩ := readValue_det hr hr'
    rw [ht] at ht'; cases ht'
    exact TransferWith.det h1 h2
  | ret value => exact ReturnWith.det hM h1 h2
  | trap => exact h1.elim
  | invalid => exact h1.elim

theorem ControlStepChoice.excl {memory : Memory lang profile} (wf : memory.LayoutsWF) {c : StepChoice language}
    {s p n : MemoryRegisters language profile} {ending : MemoryTerm lang} (hM : memory.MatSized s)
    (h1 : memory.ControlStepChoice c s p ending true) (h2 : memory.ControlStepChoice c s n ending false) :
    False := by
  obtain ⟨-, h1⟩ := h1
  obtain ⟨-, h2⟩ := h2
  cases ending with
  | jump edge => exact TransferWith.excl wf h1 h2
  | branch test yes no =>
    obtain ⟨v, a, f, hr, ht, h1⟩ := h1
    obtain ⟨v', a', f', hr', ht', h2⟩ := h2
    obtain ⟨rfl, rfl⟩ := readValue_det hr hr'
    rw [ht] at ht'; cases ht'
    exact TransferWith.excl wf h1 h2
  | ret value => exact ReturnWith.excl wf hM h1 h2
  | trap => exact h1.elim
  | invalid => exact h1.elim

theorem StepOutcomeChoice.det {memory : Memory lang profile} {c : StepChoice language}
    {s n1 n2 : MemoryRegisters language profile} {sd : Bool} (hM : memory.MatSized s)
    (h1 : memory.StepOutcomeChoice c s n1 false sd) (h2 : memory.StepOutcomeChoice c s n2 false sd) :
    n1 = n2 := by
  obtain ⟨b, hb, h1⟩ := h1
  obtain ⟨b', hb', h2⟩ := h2
  rw [hb] at hb'; cases hb'
  cases hop : b.body[s.instruction]? with
  | some op =>
    rw [hop] at h1 h2
    exact InstructionStepChoice.det hM h1 h2
  | none =>
    rw [hop] at h1 h2
    exact ControlStepChoice.det hM h1.2 h2.2

theorem StepOutcomeChoice.excl {memory : Memory lang profile} (wf : memory.LayoutsWF) {c : StepChoice language}
    {s p n : MemoryRegisters language profile} {sd : Bool} (hM : memory.MatSized s)
    (h1 : memory.StepOutcomeChoice c s p true sd) (h2 : memory.StepOutcomeChoice c s n false sd) :
    False := by
  obtain ⟨b, hb, h1⟩ := h1
  obtain ⟨b', hb', h2⟩ := h2
  rw [hb] at hb'; cases hb'
  cases hop : b.body[s.instruction]? with
  | some op =>
    rw [hop] at h1 h2
    exact InstructionStepChoice.excl wf h1 h2
  | none =>
    rw [hop] at h1 h2
    exact ControlStepChoice.excl wf hM h1.2 h2.2

/-- The step relation's exhaustion rule, generic in the outcome relation: per-choice determinism
of the normal outcome plus its exclusion with the exhausted outcome is determinism of the step. -/
theorem exhaustionRule_det {O : MemoryRegisters language profile → MemoryRegisters language profile → Bool → Prop}
    {s n1 n2 : MemoryRegisters language profile}
    (hdet : ∀ {a b}, O s a false → O s b false → a = b)
    (hexcl : ∀ {a b}, O s a true → O s b false → False)
    (h1 : if s.resourceExhausted then False else if n1.resourceExhausted then
      n1 = {s with resourceExhausted := true} ∧ ∃ p, O s p true else O s n1 false)
    (h2 : if s.resourceExhausted then False else if n2.resourceExhausted then
      n2 = {s with resourceExhausted := true} ∧ ∃ p, O s p true else O s n2 false) :
    n1 = n2 := by
  by_cases hs : s.resourceExhausted = true
  · simp [hs] at h1
  simp only [hs, Bool.false_eq_true, ↓reduceIte] at h1 h2
  by_cases e1 : n1.resourceExhausted = true <;> by_cases e2 : n2.resourceExhausted = true <;>
    simp only [e1, e2, Bool.false_eq_true, ↓reduceIte] at h1 h2
  · rw [h1.1, h2.1]
  · obtain ⟨_, p, hp⟩ := h1; exact (hexcl hp h2).elim
  · obtain ⟨_, p, hp⟩ := h2; exact (hexcl hp h1).elim
  · exact hdet h1 h2

/-- **Determinism of `Memory.StepWith` per choice**, including the exclusion of the exhausted
and normal outcomes. -/
theorem StepWith.det {memory : Memory lang profile} (wf : memory.LayoutsWF) {c : StepChoice language}
    {s n1 n2 : MemoryRegisters language profile} {sd : Bool} (hM : memory.MatSized s)
    (h1 : memory.StepWith c s n1 sd) (h2 : memory.StepWith c s n2 sd) : n1 = n2 :=
  exhaustionRule_det (O := fun a b ex => memory.StepOutcomeChoice c a b ex sd)
    (StepOutcomeChoice.det hM) (StepOutcomeChoice.excl wf hM) h1 h2

/-- A step at choice `c` that exhausts consumed no placement: a bad placement never exhausts. -/
theorem StepWith.exhausted_placements {memory : Memory lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} {sd : Bool}
    (h : memory.StepWith c s n sd) (hx : n.resourceExhausted = true) : c.placements = [] := by
  unfold StepWith at h
  by_cases hs : s.resourceExhausted = true
  · simp [hs] at h
  simp only [hs, hx, Bool.false_eq_true, ↓reduceIte] at h
  obtain ⟨-, p, b, -, h⟩ := h
  have pow : ∀ {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs pls a q},
      memory.ParamOutcomeWith ps vs pls a q true → pls = [] := fun h => h.1
  have out : ∀ {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs pls a q} {b : Bool} {P : Prop},
      (if b then memory.ParamOutcomeWith ps vs pls a q true else if true then False else pls = [] ∧ P) →
      pls = [] := by
    intro _ _ _ _ _ b _ h; cases b
    · exact h.elim
    · exact pow h
  split at h
  · rename_i op _
    cases hi : op.instruction <;> rw [hi] at h
    · obtain ⟨_, _, _, _, _, h, _⟩ := h; exact out h
    · simp [InstructionStepChoice] at h
    · obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, _, h, _⟩ := h; exact out h
    · obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, h, _⟩ := h; exact out h
    · simp only [InstructionStepChoice, ↓reduceIte] at h; exact h.2.1
    · simp [InstructionStepChoice] at h
    · obtain ⟨_, _, _, _, _, _, _, _, h, _⟩ := h; exact pow h
    · obtain ⟨_, _, _, _, _, _, _, _, _, _, h⟩ := h; exact pow h
  · obtain ⟨-, -, h⟩ := h
    cases hb : b.ending <;> rw [hb] at h
    · obtain ⟨_, _, _, _, _, _, h⟩ := h; exact pow h
    · obtain ⟨_, _, _, _, _, _, _, _, _, _, _, h⟩ := h; exact pow h
    · obtain ⟨_, _, _, _, _, _, _, _, _, h⟩ := h; exact pow h
    · exact h.elim
    · exact h.elim

end Concrete.Interfaces.Memory

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

theorem SpikeRegView.opStepChoice_det {rv : SpikeRegView lang profile} {c : StepChoice language}
    {s n1 n2 : MemoryRegisters language profile} {op : MemoryViewOp lang} (hM : rv.metaView.MatSized s)
    (h1 : rv.opStepChoice c s n1 op false) (h2 : rv.opStepChoice c s n2 op false) : n1 = n2 := by
  match op with
  | .located _ inst => exact Memory.InstructionStepChoice.det hM h1 h2
  | .synthetic _ (.transfer dests args) =>
    obtain ⟨-, v, a, st, hr, -, hp, rfl⟩ := h1
    obtain ⟨-, v', a', st', hr', -, hp', rfl⟩ := h2
    obtain ⟨rfl, rfl⟩ := Memory.readOperands_det hr hr'
    cases hp.det hp'
    rfl
  | .synthetic _ (.load mode dst src) =>
    obtain ⟨-, v, a, st, hr, hp, rfl⟩ := h1
    obtain ⟨-, v', a', st', hr', hp', rfl⟩ := h2
    obtain ⟨rfl, rfl⟩ := Memory.readValue_det hr hr'
    cases hp.det hp'
    rfl

theorem SpikeRegView.opStepChoice_excl {rv : SpikeRegView lang profile} (wf : rv.metaView.LayoutsWF)
    {c : StepChoice language} {s p n : MemoryRegisters language profile} {op : MemoryViewOp lang}
    (h1 : rv.opStepChoice c s p op true) (h2 : rv.opStepChoice c s n op false) : False := by
  match op with
  | .located _ inst => exact Memory.InstructionStepChoice.excl wf h1 h2
  | .synthetic _ (.transfer dests args) =>
    obtain ⟨-, v, a, st, hr, -, hp, -⟩ := h1
    obtain ⟨-, v', a', st', hr', -, hp', -⟩ := h2
    obtain ⟨rfl, rfl⟩ := Memory.readOperands_det hr hr'
    exact Memory.ParamOutcomeWith.excl wf hp hp'
  | .synthetic _ (.load mode dst src) =>
    obtain ⟨-, v, a, st, hr, hp, -⟩ := h1
    obtain ⟨-, v', a', st', hr', hp', -⟩ := h2
    obtain ⟨rfl, rfl⟩ := Memory.readValue_det hr hr'
    exact Memory.ParamOutcomeWith.excl wf hp hp'

theorem SpikeRegView.StepOutcomeChoice.det {rv : SpikeRegView lang profile} {c : StepChoice language}
    {s n1 n2 : MemoryRegisters language profile} (hM : rv.metaView.MatSized s)
    (h1 : rv.StepOutcomeChoice c s n1 false) (h2 : rv.StepOutcomeChoice c s n2 false) : n1 = n2 := by
  obtain ⟨body, b, hbd, hb, h1⟩ := h1
  obtain ⟨body', b', hbd', hb', h2⟩ := h2
  rw [hbd] at hbd'; cases hbd'
  rw [hb] at hb'; cases hb'
  cases hop : body[s.instruction]? with
  | some op => rw [hop] at h1 h2; exact SpikeRegView.opStepChoice_det hM h1 h2
  | none => rw [hop] at h1 h2; exact Memory.ControlStepChoice.det hM h1.2 h2.2

theorem SpikeRegView.StepOutcomeChoice.excl {rv : SpikeRegView lang profile} (wf : rv.metaView.LayoutsWF)
    {c : StepChoice language} {s p n : MemoryRegisters language profile} (hM : rv.metaView.MatSized s)
    (h1 : rv.StepOutcomeChoice c s p true) (h2 : rv.StepOutcomeChoice c s n false) : False := by
  obtain ⟨body, b, hbd, hb, h1⟩ := h1
  obtain ⟨body', b', hbd', hb', h2⟩ := h2
  rw [hbd] at hbd'; cases hbd'
  rw [hb] at hb'; cases hb'
  cases hop : body[s.instruction]? with
  | some op => rw [hop] at h1 h2; exact SpikeRegView.opStepChoice_excl wf h1 h2
  | none => rw [hop] at h1 h2; exact Memory.ControlStepChoice.excl wf hM h1.2 h2.2

/-- **Determinism of `SpikeRegView.StepWith` per choice**, including the exclusion of the
exhausted and normal outcomes. -/
theorem SpikeRegView.StepWith.det {rv : SpikeRegView lang profile} (wf : rv.metaView.LayoutsWF)
    {c : StepChoice language} {s n1 n2 : MemoryRegisters language profile} (hM : rv.metaView.MatSized s)
    (h1 : rv.StepWith c s n1) (h2 : rv.StepWith c s n2) : n1 = n2 :=
  Memory.exhaustionRule_det (O := fun a b ex => rv.StepOutcomeChoice c a b ex)
    (SpikeRegView.StepOutcomeChoice.det hM) (SpikeRegView.StepOutcomeChoice.excl wf hM) h1 h2

end Concrete.Memory.SSARenamingSpike

namespace Concrete.Interfaces.Memory

open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- `MatSized` holds at every reachable state. -/
theorem StateWF.matSized {memory : Memory lang profile} {q : MemoryRegisters language profile}
    (h : memory.StateWF q) : memory.MatSized q :=
  h.current.matNonempty

end Concrete.Interfaces.Memory

/-! ## Allocation requests: the placements of a parameter write are read off its backing handles -/

namespace Concrete.Interfaces.Memory

open Concrete.Memory.SSARenamingSpike
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

theorem writeValue_materialized {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {ty : language.operands.Ty} {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {c : Nat} (h : memory.writeValue s p v c = some n) : n.materialized = s.materialized := by
  unfold Memory.writeValue at h
  dsimp only at h
  split at h
  · cases h
  cases hA : memory.authorizeWrite s p c with
  | none => rw [hA] at h; cases h
  | some owners =>
    rw [hA] at h
    simp only [bind, Option.bind] at h
    split at h
    · split at h
      · cases h
      · cases h; rfl
    · split at h
      · split at h
        · cases h
        · cases h; rfl
      · split at h
        · cases h
        · cases hb : byteRuns profile.memoryTarget ty v with
          | none => simp only [hb] at h; cases h
          | some runs =>
            simp only [hb] at h
            split at h
            · cases h
            · cases h; rfl

theorem Writes.materialized {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {ty : language.operands.Ty} {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    (h : memory.Writes s p v n) : n.materialized = s.materialized :=
  writeValue_materialized h.2.2.1

/-- A begin backs at most one new handle, at exactly its placement. -/
theorem BeginsAt.trace {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {p : PlaceId} {pl : Option Placement} (h : memory.BeginsAt s p pl n) :
    ∃ new : List (PlaceId × Hybrid.Range), n.materialized = new ++ s.materialized ∧
      pl.toList = (new.map placementOf).reverse := by
  rcases h with ⟨_, ⟨_, rfl, rfl⟩ | ⟨_, l, _, ⟨_, rfl, rfl⟩ | ⟨_, sp, b, k, y, rfl, _, rfl⟩⟩⟩
  · exact ⟨[], rfl, rfl⟩
  · exact ⟨[], rfl, rfl⟩
  · exact ⟨[_], rfl, rfl⟩

/-- **The allocation trace of a parameter write**: the consumed placements are exactly the
placements of the new backing handles, in reservation order. -/
theorem WriteParamsWith.trace {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {pls : List Placement} {s n : MemoryRegisters language profile}
    (h : memory.WriteParamsWith ps vs pls s n) :
    ∃ new : List (PlaceId × Hybrid.Range), n.materialized = new ++ s.materialized ∧
      pls = (new.map placementOf).reverse := by
  induction h with
  | nil => exact ⟨[], rfl, rfl⟩
  | @cons _ _ _ _ _ pl _ st started _ _ hs hw _ ih =>
    obtain ⟨new2, h2, rfl⟩ := ih
    have hstart : ∃ new1 : List (PlaceId × Hybrid.Range), started.materialized = new1 ++ st.materialized ∧
        pl.toList = (new1.map placementOf).reverse := by
      split at hs
      · obtain ⟨rfl, rfl⟩ := hs; exact ⟨[], rfl, rfl⟩
      · exact hs.trace
    obtain ⟨new1, h1, hp⟩ := hstart
    refine ⟨new2 ++ new1, ?_, ?_⟩
    · rw [h2, hw.materialized, h1, List.append_assoc]
    · rw [hp]; simp [List.reverse_append]

/-- **Matching allocation requests.** Two parameter writes that start from the same backing
handles and end at the same backing handles consumed the same placements. Under `StateRel`
(equal `materialized` before and after a matched pair of steps) this makes the target's choice
the source's choice. -/
theorem WriteParamsWith.placements_eq {memory₁ memory₂ : Memory lang profile}
    {ps₁ ps₂ : List (Sigma (MemoryPlace language.operands.Ty))} {vs₁ vs₂ : List language.operands.Val}
    {pls₁ pls₂ : List Placement} {s₁ n₁ s₂ n₂ : MemoryRegisters language profile}
    (h₁ : memory₁.WriteParamsWith ps₁ vs₁ pls₁ s₁ n₁) (h₂ : memory₂.WriteParamsWith ps₂ vs₂ pls₂ s₂ n₂)
    (hs : s₁.materialized = s₂.materialized) (hn : n₁.materialized = n₂.materialized) : pls₁ = pls₂ := by
  obtain ⟨a, ha, rfl⟩ := h₁.trace
  obtain ⟨b, hb, rfl⟩ := h₂.trace
  rw [ha, hb, hs] at hn
  rw [List.append_cancel_right hn]

/-- The sealed parameter write consumes the placements of its allocation trace. -/
theorem WriteParams.with_trace {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s n : MemoryRegisters language profile} (h : memory.WriteParams ps vs s n false) :
    ∃ new : List (PlaceId × Hybrid.Range), n.materialized = new ++ s.materialized ∧
      memory.WriteParamsWith ps vs (new.map placementOf).reverse s n := by
  obtain ⟨pls, hw⟩ := writeParams_iff.mp h
  obtain ⟨new, hn, rfl⟩ := hw.trace
  exact ⟨new, hn, hw⟩

/-- **Choice transfer for a parameter write.** If a parameter write runs at some placements and
another parameter write (of the matched step) runs at `pls` with the same handles before and
after, the first one runs at `pls`. -/
theorem WriteParamsWith.at_matched {memory₁ memory₂ : Memory lang profile}
    {ps₁ ps₂ : List (Sigma (MemoryPlace language.operands.Ty))} {vs₁ vs₂ : List language.operands.Val}
    {pls₀ pls : List Placement} {s₁ n₁ s₂ n₂ : MemoryRegisters language profile}
    (h₁ : memory₁.WriteParamsWith ps₁ vs₁ pls₀ s₁ n₁) (h₂ : memory₂.WriteParamsWith ps₂ vs₂ pls s₂ n₂)
    (hs : s₁.materialized = s₂.materialized) (hn : n₁.materialized = n₂.materialized) :
    memory₁.WriteParamsWith ps₁ vs₁ pls s₁ n₁ :=
  WriteParamsWith.placements_eq h₁ h₂ hs hn ▸ h₁

theorem readOperands_materialized {memory : Memory lang profile} :
    ∀ {xs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
      {s s' : MemoryRegisters language profile} {vs : List language.operands.Val},
      memory.readOperands xs s = some (vs, s') → s'.materialized = s.materialized
  | [], s, s', vs, h => by
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨_, rfl⟩ := h; rfl
  | ⟨_, rd⟩ :: rest, s, s', vs, h => by
    simp only [Memory.readOperands, bind, Option.bind] at h
    cases h1 : memory.readValue s rd with
    | none => simp [h1] at h
    | some p =>
      obtain ⟨v, mid⟩ := p
      simp only [h1] at h
      cases h2 : memory.readOperands rest mid with
      | none => simp [h2] at h
      | some q =>
        obtain ⟨vs', fin⟩ := q
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨_, rfl⟩ := h
        exact (readOperands_materialized h2).trans (readValue_frame_materialized h1).2

end Concrete.Interfaces.Memory
