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
- **The answered and allocating steps.** `begin m` places `m` at a base that fits and never
  exhausts (`cInvBegin`); the two `seven()` steps take `seven`'s forced answer with no placement
  (`cInvG1`, `cInvG3`, through the generic `Memory.StepWith.op_choice`).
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

/-! ## The steps that consume a choice: `begin m`, `m := seven()`, `y := seven()`

Each is inverted at an arbitrary choice: `begin m` places `m` at some base `b` that fits (its only
address space is `0`) and never exhausts, since a placement exists (`cBeginAvailable`); an `op`
consumes no placement and never exhausts (`Memory.StepWith.op_choice`), and `pLanguage` forces
`seven`'s answer. Per-choice determinism (`Memory.StepWith.det`) then names the successor. -/

/-- **`begin m` can always place `m`** (at `16`), so `begin m` never exhausts. -/
theorem cBeginAvailable : ∃ n, cMem.Begins (language := pLanguage) cF0 ⟨0⟩ n :=
  ⟨_, Memory.begins_fresh (memory := cMem) (l := ⟨1, 1, .nil⟩) List.not_mem_nil (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) Nat.one_pos cFits16⟩

/-- **The inversion of `begin m`**: a step at any choice places `m` at a base `b` that fits, and
lands at `cG1 b`. -/
theorem cInvBegin {c : StepChoice pLanguage} {n : MemoryRegisters pLanguage witnessProfile}
    (h : cMem.StepWith (language := pLanguage) c cF0 n) : ∃ b, CFits b ∧ c = cCh0 b ∧ n = cG1 b := by
  have hc : ∃ b, CFits b ∧ c = cCh0 b := by
    have hO := h.outcome
    obtain ⟨p, ex, blk, hK, hM⟩ := hO
    rw [show cMem.blockAt (language := pLanguage) cF0 = some fB0 by with_unfolding_all rfl] at hK
    cases hK
    rw [show cF0.instruction = 0 by with_unfolding_all rfl] at hM
    obtain ⟨hA, hM⟩ := hM
    cases ex
    · simp only [Bool.false_eq_true, ↓reduceIte] at hM
      obtain ⟨pl, started, hP, hBA, -⟩ := hM
      obtain ⟨-, hB⟩ := hBA
      rcases hB with ⟨hv, -, -⟩ | ⟨-, l, hL, ⟨hz, -, -⟩ | ⟨-, sp, b, blk, bytes, rfl, ha, -⟩⟩
      · exact absurd hv (by with_unfolding_all decide)
      · rw [show cMem.layoutAt (language := pLanguage) cF0.frame ⟨0⟩ = some ⟨1, 1, .nil⟩ by
          with_unfolding_all rfl] at hL
        cases hL; exact absurd hz (by decide)
      · rw [show cMem.layoutAt (language := pLanguage) cF0.frame ⟨0⟩ = some ⟨1, 1, .nil⟩ by
          with_unfolding_all rfl] at hL
        cases hL
        obtain ⟨-, -, fits⟩ := Mem.alloc_result _ _ _ _ _ _ _ _ ha
        have hsp : sp = ⟨0⟩ := by
          have hs : sp ∈ witnessProfile.memoryTarget.spaces := fits.2.2.2.2.2.2
          rw [show witnessProfile.memoryTarget.spaces = [⟨0⟩] by with_unfolding_all rfl] at hs
          exact List.mem_singleton.mp hs
        subst hsp
        refine ⟨b, fits, ?_⟩
        obtain ⟨pls, a⟩ := c
        dsimp only at hA hP
        subst hA hP
        rfl
    · exact absurd cBeginAvailable hM.2.unavailable
  obtain ⟨b, fits, rfl⟩ := hc
  exact ⟨b, fits, rfl, Memory.StepWith.det (language := pLanguage) cLayoutsWF cSrc2.wf.matSized h (cM3 fits)⟩

/-- **The inversion of an answered `seven()`** at `s`, from an operation step at `s`'s
instruction: the choice is `seven`'s forced answer with no placement. -/
theorem cInvSeven {c : StepChoice pLanguage} {s n : MemoryRegisters pLanguage witnessProfile} {i : Nat}
    {dst : MemoryPlace EarlyTy u8}
    (hK : cMem.blockAt (language := pLanguage) s = some fB0) (hI : s.instruction = i)
    (hO : fB0.body[i]? = some ⟨co, .op (ty := u8) dst (opcode := .named ⟨"seven"⟩) () .nil [] []⟩)
    (h : cMem.StepWith (language := pLanguage) c s n) :
    c = ⟨[], some (ProgWitness.p7, [], Memory.operationStore (Memory.prepareAddresses s []) false)⟩ := by
  obtain ⟨hP, -, values, afterReads, operands, result, effects, changed, hA, hR, -, hOp⟩ :=
    Memory.StepWith.op_choice hK (hI ▸ hO) rfl h
  cases hR
  obtain ⟨-, -, -, -, -, rfl, rfl, rfl⟩ := hOp
  obtain ⟨pls, a⟩ := c
  dsimp only at hA hP
  subst hA hP
  rfl

/-- The inversion of `m := seven()` at `cG1 b`. -/
theorem cInvG1 {b : Nat} (fits : CFits b) {c : StepChoice pLanguage} {n : MemoryRegisters pLanguage witnessProfile}
    (h : cMem.StepWith (language := pLanguage) c (cG1 b) n) : c = cCh1 b ∧ n = cG2 b := by
  have hc : c = cCh1 b := cInvSeven (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl h
  subst hc
  exact ⟨rfl, Memory.StepWith.det (language := pLanguage) cLayoutsWF (cSrc3 fits).wf.matSized h (cM4 fits)⟩

/-- The inversion of `y := seven()` at `cG3 b`. -/
theorem cInvG3 {b : Nat} (fits : CFits b) {c : StepChoice pLanguage} {n : MemoryRegisters pLanguage witnessProfile}
    (h : cMem.StepWith (language := pLanguage) c (cG3 b) n) : c = cCh2 b ∧ n = cG4 b := by
  have hc : c = cCh2 b := cInvSeven (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl h
  subst hc
  exact ⟨rfl, Memory.StepWith.det (language := pLanguage) cLayoutsWF (cSrc5 fits).wf.matSized h (cM6 (b := b))⟩

end CallWitness
end Concrete.Memory.SSARenamingSpike
