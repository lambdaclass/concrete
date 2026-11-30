import Concrete.Memory.SSARenamingProgramStep
import Concrete.Memory.SSARenamingEdgeWitness
import Concrete.Memory.SSARenamingLoopWitness
import Concrete.Memory.SSARenamingChoice

/-!
# Step nondeterminism witness (IR1 spike, unsealed)

rd14 task C3(a) asked for `SpikeRegView.Step` determinism. It does not hold, and neither does
`Memory.Step` determinism: `Memory.Begins` (Contracts.lean, `Begins`) takes the allocator's
`space` and `base` existentially (`Mem.Memory.alloc` takes "the address the allocator chose", an
environment choice, C8, ConcreteSpec/Spec/Memory.lean). Every rule that begins a fresh nonempty
materialized root inherits the choice: `.beginLifetime`, `WriteParams.cons` (block-parameter
transfers, the synthetic `transfer` and `load`, `bind`/`op` destinations with
`startDefinitions`, call entry and return destinations).

The witness: one function whose block `1` begins the one-byte materialized root `1`. From the
same state `eQT`, both semantics step to a state with the root at address `16` and to a state
with the root at address `32`.

The fix (rd15, allocation option 1, `SSARenamingChoice`): both steps are steps at a `StepChoice`,
and the two choices differ (`begin_choices_differ`): at one choice the step is deterministic.

The negative control for the operation answer: `coinLanguage` has one relational operation,
`coin`, answering `true` or `false`. From one state, `Memory.Step` reaches two states
(`coin_step_nondeterministic`), and no single choice reaches both (`coin_choices_differ`): the
answer is part of the choice.
-/

namespace Concrete.Memory.SSARenamingSpike
namespace NondetWitness
open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface
open EdgeWitness

variable (o : Origin)

/-- `eMem` with block `1`'s body set to `beginLifetime 1`. -/
def nMem : Memory witnessLowering witnessProfile :=
  { eMem with
    functions := [(witnessFn,
      [(⟨0⟩, u8), (⟨1⟩, u8), (⟨2⟩, u8)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], [], eTerm, []⟩,
        ⟨⟨1⟩, [], [⟨o, .beginLifetime ⟨1⟩⟩], eTerm, []⟩]⟩)] }

/-- The lowered program whose block `1` is the same located `beginLifetime 1`. -/
def nSSA : SpikeSSA witnessLowering witnessProfile :=
  { eSSA with
    functions := [(witnessFn, [(⟨1⟩, u8)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], [], eSTerm, []⟩, ⟨⟨1⟩, [], [.located o (.beginLifetime ⟨1⟩)], eSTerm, []⟩]⟩)] }

theorem nFormed : SpikeSSA.Formed (language := r2Language) (nSSA o) := SpikeSSA.Formed.of_decide (language := r2Language) (nSSA o) rfl

/-- Its register view. -/
abbrev nRV : SpikeRegView witnessLowering witnessProfile := (nSSA o).regView (language := r2Language)

/-- The started state with the root placed at `base`. -/
def startedAt (base : Nat) : MemoryRegisters r2Language witnessProfile :=
  { eQT with
    live := ⟨1⟩ :: eQT.live
    bytes := ⟨[(⟨0⟩, Mem.candidate ⟨0⟩ base 1 1)], 1⟩
    materialized := [(⟨1⟩, ⟨⟨⟨0⟩, base, some ⟨0⟩⟩, 1, 1⟩)] }

theorem begins16 : (nMem o).Begins (language := r2Language) eQT ⟨1⟩ (startedAt 16) := by
  refine ⟨by decide, Or.inr ⟨by with_unfolding_all rfl, ⟨1, 1, .nil⟩, by with_unfolding_all rfl,
    Or.inr ⟨by decide, ⟨0⟩, 16, ⟨0⟩, _, by with_unfolding_all rfl, rfl⟩⟩⟩

theorem begins32 : (nMem o).Begins (language := r2Language) eQT ⟨1⟩ (startedAt 32) := by
  refine ⟨by decide, Or.inr ⟨by with_unfolding_all rfl, ⟨1, 1, .nil⟩, by with_unfolding_all rfl,
    Or.inr ⟨by decide, ⟨0⟩, 32, ⟨0⟩, _, by with_unfolding_all rfl, rfl⟩⟩⟩

theorem startedAt_ne : (startedAt 16).advance ≠ (startedAt 32).advance := by
  intro h
  have := congrArg (fun s : MemoryRegisters r2Language witnessProfile =>
    (AList.lookup s.materialized ⟨1⟩).map fun r => r.ptr.addr) h
  exact absurd this (by with_unfolding_all decide)

theorem mem_step_at (base : Nat)
    (hB : (nMem o).Begins (language := r2Language) eQT ⟨1⟩ (startedAt base)) :
    (nMem o).Step (language := r2Language) eQT (startedAt base).advance := by
  unfold Memory.Step
  simp only [show eQT.resourceExhausted = false from rfl,
    show (startedAt base).advance.resourceExhausted = false from rfl, Bool.false_eq_true,
    ↓reduceIte]
  exact ⟨⟨⟨1⟩, [], [⟨o, .beginLifetime ⟨1⟩⟩], eTerm, []⟩, by with_unfolding_all rfl,
    Exists.intro _ ⟨hB, rfl⟩⟩

theorem rv_begins16 : (nRV o).metaView.Begins (language := r2Language) eQT ⟨1⟩ (startedAt 16) := by
  refine ⟨by decide, Or.inr ⟨by with_unfolding_all rfl, ⟨1, 1, .nil⟩, by with_unfolding_all rfl,
    Or.inr ⟨by decide, ⟨0⟩, 16, ⟨0⟩, _, by with_unfolding_all rfl, rfl⟩⟩⟩

theorem rv_begins32 : (nRV o).metaView.Begins (language := r2Language) eQT ⟨1⟩ (startedAt 32) := by
  refine ⟨by decide, Or.inr ⟨by with_unfolding_all rfl, ⟨1, 1, .nil⟩, by with_unfolding_all rfl,
    Or.inr ⟨by decide, ⟨0⟩, 32, ⟨0⟩, _, by with_unfolding_all rfl, rfl⟩⟩⟩

theorem rv_step_at (base : Nat)
    (hB : (nRV o).metaView.Begins (language := r2Language) eQT ⟨1⟩ (startedAt base)) :
    (nRV o).Step (language := r2Language) eQT (startedAt base).advance :=
  SpikeRegView.step_op (body := [.located o (.beginLifetime ⟨1⟩)]) (op := .located o (.beginLifetime ⟨1⟩))
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl rfl rfl ⟨_, hB, rfl⟩

/-- **`Memory.Step` is not deterministic**: the allocator's address choice. -/
theorem memory_step_nondeterministic :
    ∃ s a b : MemoryRegisters r2Language witnessProfile,
      (nMem o).Step (language := r2Language) s a ∧ (nMem o).Step (language := r2Language) s b ∧ a ≠ b :=
  ⟨_, _, _, mem_step_at o 16 (begins16 o), mem_step_at o 32 (begins32 o), startedAt_ne⟩

/-- **`SpikeRegView.Step` is not deterministic**, for the same reason (rd14 C3(a) STOP). -/
theorem regview_step_nondeterministic :
    ∃ s a b : MemoryRegisters r2Language witnessProfile,
      (nRV o).Step (language := r2Language) s a ∧ (nRV o).Step (language := r2Language) s b ∧ a ≠ b :=
  ⟨_, _, _, rv_step_at o 16 (rv_begins16 o), rv_step_at o 32 (rv_begins32 o), startedAt_ne⟩


/-! ## The choice separates the two placements -/

theorem nMem_layoutsWF : (nMem o).LayoutsWF := by
  intro t ht sl hs
  simp only [nMem, eMem, List.mem_cons, List.mem_nil_iff, or_false] at ht
  subst ht
  simp only [List.mem_cons, List.mem_nil_iff, or_false] at hs
  rcases hs with rfl | rfl | rfl <;> with_unfolding_all decide

/-- **The two placements are two choices**: no single choice reaches both successors. -/
theorem begin_choices_differ (c : StepChoice r2Language)
    (h16 : (nMem o).StepWith (language := r2Language) c eQT (startedAt 16).advance)
    (h32 : (nMem o).StepWith (language := r2Language) c eQT (startedAt 32).advance) : False :=
  startedAt_ne (Memory.StepWith.det (language := r2Language) (memory := nMem o) (s := eQT) (nMem_layoutsWF o)
    (fun e h => by change e ∈ ([] : List _) at h; nomatch h) h16 h32)

/-- Each placement is a step at some choice. -/
theorem begin_steps_at_choices (base : Nat)
    (hB : (nMem o).Begins (language := r2Language) eQT ⟨1⟩ (startedAt base)) :
    ∃ c : StepChoice r2Language, (nMem o).StepWith (language := r2Language) c eQT (startedAt base).advance :=
  Memory.step_iff_stepWith.mp (mem_step_at o base hB)

/-! ## Negative control: a relational operation -/

abbrev bt : EarlyTy := witnessLowering.bool

/-- One operation, `coin`, that may answer `true` or `false`. -/
abbrev coinLanguage : CoreLanguage :=
  { sliceLanguage slice0 with
    operation := fun _ op inputs output values _ addresses before result effects after =>
      op = .named ⟨"coin"⟩ ∧ inputs = [] ∧ output = bt ∧ values = [] ∧ addresses = [] ∧
        (result = .scalar (.bool true) ∨ result = .scalar (.bool false)) ∧ effects = [] ∧ after = before
    preservesResidentHandles := by
      intro _ _ _ _ _ _ _ before _ _ after h hwf
      obtain ⟨_, _, _, _, _, _, _, rfl⟩ := h
      exact ⟨hwf, Nat.le_refl _, fun _ _ hb hl => ⟨_, hb, hl, rfl, rfl, rfl, rfl⟩⟩ }

/-- `x = coin()` into the virtual local `0`. -/
def coinMem : Memory witnessLowering witnessProfile where
  project := witnessProject
  entry := witnessFn
  signatures := [(witnessFn, ⟨[], none⟩)]
  functions := [(witnessFn, [(⟨0⟩, bt)],
    ⟨⟨0⟩, #[⟨⟨0⟩, [], [LoopWitness.nullOp o "coin" bt 0], .ret none, []⟩]⟩)]
  layouts := [(witnessFn, [])]
  storage := [(witnessFn, [(⟨0⟩, .virtual)])]
  mutableLocals := [(witnessFn, [])]
  declarations := []

def cq (i : Nat) (vv : List (PlaceId × coinLanguage.operands.Val)) (init : List PlaceId) :
    MemoryRegisters coinLanguage witnessProfile :=
  ⟨⟨witnessFn, ⟨0⟩, i, vv, [], [⟨0⟩], init, [], [], []⟩, Mem.Memory.empty, [], [], {}, 0, false⟩

def coinOut (b : Bool) : MemoryRegisters coinLanguage witnessProfile :=
  cq 1 [(⟨0⟩, .scalar (.bool b))] [⟨0⟩]

theorem coin_step (b : Bool) : (coinMem o).Step (language := coinLanguage) (cq 0 [] []) (coinOut b) := by
  refine LoopWitness.step_inst (language := coinLanguage) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) rfl rfl ?_
  refine ⟨[], _, [], .scalar (.bool b), [], Memory.operationStore (cq 0 [] []) false,
    cq 0 [(⟨0⟩, .scalar (.bool b))] [⟨0⟩], by with_unfolding_all rfl, rfl, rfl,
    ⟨rfl, rfl, rfl, rfl, rfl, by cases b <;> first | exact .inl rfl | exact .inr rfl, rfl, rfl⟩, rfl, ?_, rfl⟩
  exact ⟨⟨by with_unfolding_all rfl, fun h => by with_unfolding_all cases h⟩,
    (fun h => by cases h), by with_unfolding_all rfl, ⟨by with_unfolding_all rfl, fun h => by cases h⟩⟩

theorem coinOut_ne : coinOut true ≠ coinOut false := by
  intro h
  have := congrArg (fun s : MemoryRegisters coinLanguage witnessProfile => s.virtualValues) h
  simp only [coinOut, cq, List.cons.injEq, and_true] at this
  cases (Prod.mk.inj this).2

/-- **The relational operation makes `Memory.Step` nondeterministic.** -/
theorem coin_step_nondeterministic :
    ∃ s a b : MemoryRegisters coinLanguage witnessProfile,
      (coinMem o).Step (language := coinLanguage) s a ∧ (coinMem o).Step (language := coinLanguage) s b ∧ a ≠ b :=
  ⟨_, _, _, coin_step o true, coin_step o false, coinOut_ne⟩

/-- **Negative control**: no single choice reaches both answers; the answer is in the choice. -/
theorem coin_choices_differ (c : StepChoice coinLanguage)
    (h1 : (coinMem o).StepWith (language := coinLanguage) c (cq 0 [] []) (coinOut true))
    (h2 : (coinMem o).StepWith (language := coinLanguage) c (cq 0 [] []) (coinOut false)) : False :=
  coinOut_ne (Memory.StepWith.det (fun _ ht _ hs => by
      simp only [coinMem, List.mem_cons, List.mem_nil_iff, or_false] at ht; subst ht; nomatch hs)
    (fun e h => by change e ∈ ([] : List _) at h; nomatch h) h1 h2)

/-- Each answer is a step at some choice. -/
theorem coin_steps_at_choices (b : Bool) :
    ∃ c : StepChoice coinLanguage, (coinMem o).StepWith (language := coinLanguage) c (cq 0 [] []) (coinOut b) :=
  Memory.step_iff_stepWith.mp (coin_step o b)

end NondetWitness
end Concrete.Memory.SSARenamingSpike
