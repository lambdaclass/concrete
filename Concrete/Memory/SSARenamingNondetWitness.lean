import Concrete.Memory.SSARenamingProgramStep
import Concrete.Memory.SSARenamingEdgeWitness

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

/-- The register view whose block `1` is the same located `beginLifetime 1`. -/
def nRV : SpikeRegView witnessLowering witnessProfile where
  metaView := nMem o
  bodies := [(witnessFn, [(⟨1⟩, [.located o (.beginLifetime ⟨1⟩)])])]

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

theorem rv_step_at (base : Nat)
    (hB : (nMem o).Begins (language := r2Language) eQT ⟨1⟩ (startedAt base)) :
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
  ⟨_, _, _, rv_step_at o 16 (begins16 o), rv_step_at o 32 (begins32 o), startedAt_ne⟩

end NondetWitness
end Concrete.Memory.SSARenamingSpike
