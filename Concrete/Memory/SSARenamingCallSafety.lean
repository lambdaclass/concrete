import Concrete.Memory.SSARenamingCallWitness
import Concrete.Memory.SSARenamingExhaust

/-!
# Source safety of the call witness (IR1 spike, unsealed; C6)

`CallWitness.cMem` is safe at every allocator choice (rd48 ruling Q1.4): every step after
`begin m` is indexed by the base `b` the allocator picks for `m`, and every other source step is
pinned by its choice.

- **Choice-free states.** The source states whose step requests no layout and answers nothing:
  `begin x` (`cQ0`), the call (`cA1`), `begin y` (`cG2 b`), the jump into `B1` (`cG4 b`) and the
  return into `x` (`cH0 b`). Each comes from the generic `Memory.choiceFree_*` lemma of its step
  kind; `Memory.ChoiceFree.choice` then pins the step at the empty choice.
-/

namespace Concrete.Memory.SSARenamingSpike
namespace CallWitness
open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface
open EdgeWitness (u8)
open ProgWitness (pLanguage)

/-! ## Choice-free source states -/

/-- `begin x` (virtual) is choice-free. -/
theorem cFree0 : cMem.ChoiceFree (language := pLanguage) cQ0 :=
  Memory.choiceFree_begin (blk := mBlk) (op := ⟨co, .beginLifetime ⟨0⟩⟩) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) rfl (by with_unfolding_all rfl)

/-- The call into `f`, whose entry `B0` has no parameters, is choice-free. -/
theorem cFree1 : cMem.ChoiceFree (language := pLanguage) cA1 := by
  refine Memory.choiceFree_call (blk := mBlk) (op := ⟨co, .call fnF (some ⟨u8, xP⟩) [] []⟩)
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl ?_
  intro graph entry hG hE p hp
  rw [show cMem.graphAt (language := pLanguage) fnF = some ⟨⟨0⟩, #[fB0, fB1]⟩ by with_unfolding_all rfl] at hG
  cases hG
  obtain rfl : entry = fB0 := Option.some.inj (hE.symm.trans (by with_unfolding_all rfl))
  exact absurd hp (by with_unfolding_all exact List.not_mem_nil)

/-- `begin y` (virtual) is choice-free at every base. -/
theorem cFree2 (b : Nat) : cMem.ChoiceFree (language := pLanguage) (cG2 b) :=
  Memory.choiceFree_begin (blk := fB0) (op := ⟨co, .beginLifetime ⟨1⟩⟩) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) rfl (by with_unfolding_all rfl)

/-- The jump into `B1(z)` (`z` virtual) is choice-free at every base. -/
theorem cFree4 (b : Nat) : cMem.ChoiceFree (language := pLanguage) (cG4 b) := by
  refine Memory.choiceFree_jump (blk := fB0) (tgt := fB1) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) rfl (by with_unfolding_all rfl) ?_
  bdecide

/-- The return into `main`'s `x` (virtual) is choice-free at every base. -/
theorem cFree7 (b : Nat) : cMem.ChoiceFree (language := pLanguage) (cH0 b) := by
  refine Memory.choiceFree_ret (blk := fB1) (caller := cK) (rest := []) (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) rfl (by with_unfolding_all rfl) ?_
  bdecide

end CallWitness
end Concrete.Memory.SSARenamingSpike
