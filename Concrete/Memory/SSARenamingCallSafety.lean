import Concrete.Memory.SSARenamingCallWitness
import Concrete.Memory.SSARenamingExhaust
import Concrete.Memory.SSARenamingRefines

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
- **The shapes.** `CShape` lists the reachable source states, every one after `begin m` indexed
  by a fitting base; `CShape.step` closes them under the source's steps, `cShape_of_finite` reaches
  every finite state (`finite_invariant`). No exhausted shape exists: `begin m` always has a
  placement. The bases range up to `2^64 - 2` (`cFitsTop`, `cRunTop`).
- **Safety and refinement.** `cSafe : ProgramSafe Memory.Execution cMem`; `cRefines` is
  `ssaRenaming_refines cStatic cP`; `cTargetSafe` and `cTargetReturn` (every target result is the
  source's return of `7`) are its corollaries at `cSafe`; `cTargetObserves` shows a target run
  that does return `7` (`Semantics.observes`), through the execution access lemmas only.
-/

namespace Concrete.Memory.SSARenamingSpike
namespace CallWitness
open Concrete.Interfaces
open Concrete.Contracts (Steps)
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
  Memory.choiceFree_begin (blk := fB0) (op := ⟨co, .beginLifetime ⟨1⟩⟩) (by simp only [cStepFields,
      cAfterOp_G1 b, Memory.blockAt, List.contains_nil, List.filter_nil, Bool.false_eq_true,
      ↓reduceIte] <;> exact cBlockF0)
    (by simp only [cStepFields, cAfterOp_G1 b, List.contains_nil, List.filter_nil, Bool.false_eq_true,
        ↓reduceIte] <;> exact cBodyF0_2) rfl (by simp only [cStepFields, cAfterOp_G1 b, List.contains_nil,
        List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide)

/-- The jump into `B1(z)` (`z` virtual) is choice-free at every base. -/
theorem cFree4 (b : Nat) : cMem.ChoiceFree (language := pLanguage) (cG4 b) := by
  refine Memory.choiceFree_jump (blk := fB0) (tgt := fB1) (by simp only [cStepFields, cAfterOp_G3 b,
      cAfterOp_G1 b, Memory.blockAt, List.contains_nil, List.filter_nil, Bool.false_eq_true,
      ↓reduceIte] <;> exact cBlockF0)
    (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil, List.filter_nil,
        Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide) rfl (by simp only [cStepFields,
        cAfterOp_G3 b, cAfterOp_G1 b, Memory.blockAt, List.contains_nil, List.filter_nil, Bool.false_eq_true,
        ↓reduceIte] <;> exact cBlockF1) ?_
  simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil, List.filter_nil,
      Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide

/-- The return into `main`'s `x` (virtual) is choice-free at every base. -/
theorem cFree7 (b : Nat) : cMem.ChoiceFree (language := pLanguage) (cH0 b) := by
  refine Memory.choiceFree_ret (blk := fB1) (caller := cK) (rest := []) (by simp only [cStepFields,
      cAfterOp_G3 b, cAfterOp_G1 b, Memory.blockAt, List.contains_nil, List.filter_nil, Bool.false_eq_true,
      ↓reduceIte] <;> exact cBlockF1)
    (by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, List.contains_nil, List.filter_nil,
        Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide) rfl (by simp only [cStepFields, cK,
        cQ0_callers, cAfterOp_G3 b, cAfterOp_G1 b]) ?_
  with_unfolding_all decide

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
  have hc : c = cCh1 b := cInvSeven (i := 1) (by simp only [cStepFields,
      Memory.blockAt] <;> exact cBlockF0) (by simp only [cStepFields] <;> with_unfolding_all decide) rfl h
  subst hc
  exact ⟨rfl, Memory.StepWith.det (language := pLanguage) cLayoutsWF (cSrc3 fits).wf.matSized h (cM4 fits)⟩

/-- The inversion of `y := seven()` at `cG3 b`. -/
theorem cInvG3 {b : Nat} (fits : CFits b) {c : StepChoice pLanguage} {n : MemoryRegisters pLanguage witnessProfile}
    (h : cMem.StepWith (language := pLanguage) c (cG3 b) n) : c = cCh2 b ∧ n = cG4 b := by
  have hc : c = cCh2 b := cInvSeven (i := 3) (by simp only [cStepFields, cAfterOp_G1 b, Memory.blockAt,
      List.contains_nil, List.filter_nil, Bool.false_eq_true,
      ↓reduceIte] <;> exact cBlockF0) (by simp only [cStepFields, cAfterOp_G1 b, List.contains_nil,
      List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide)
    rfl h
  subst hc
  exact ⟨rfl, Memory.StepWith.det (language := pLanguage) cLayoutsWF (cSrc5 fits).wf.matSized h (cM6 (b := b))⟩

/-! ## The reachable source states, and source safety -/

/-- **The source's reachable shapes**: the fixed prefix up to `begin m`, then every state after it
at a base `b` the allocator may pick (`CFits b`). No shape is exhausted: `begin m` always has a
placement (`cBeginAvailable`), and every other step is choice-free or consumes no placement. -/
inductive CShape : MemoryRegisters pLanguage witnessProfile → Prop
  | q0 : CShape cQ0
  | a1 : CShape cA1
  | f0 : CShape cF0
  | g1 {b : Nat} : CFits b → CShape (cG1 b)
  | g2 {b : Nat} : CFits b → CShape (cG2 b)
  | g3 {b : Nat} : CFits b → CShape (cG3 b)
  | g4 {b : Nat} : CFits b → CShape (cG4 b)
  | h0 {b : Nat} : CFits b → CShape (cH0 b)
  | n {b : Nat} : CFits b → CShape (cN b)

/-- Every shape carries the source's invariants. -/
theorem CShape.src {q : MemoryRegisters pLanguage witnessProfile} : CShape q → CSrc q
  | .q0 => CSrc.initial
  | .a1 => cSrc1
  | .f0 => cSrc2
  | .g1 fits => cSrc3 fits
  | .g2 fits => cSrc4 fits
  | .g3 fits => cSrc5 fits
  | .g4 fits => cSrc6 fits
  | .h0 fits => cSrc7 fits
  | .n fits => cSrc8 fits

/-- `main`'s `ret x` reads `x`'s value `7` (virtual: no byte is read). -/
theorem cReadX (b : Nat) :
    cMem.readValue (language := pLanguage) (cN b) (.copy xP) = some (ProgWitness.p7, cN b) :=
  (Memory.copyRead_iff (language := pLanguage) (lang := witnessLowering) cMem (cN b) xP _ (cN b)).mpr
    ⟨rfl, by simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, cOwn_G1 b, Memory.ownerView,
        List.contains_nil, List.filter_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide,
      (virtual_loadValue_eq (language := pLanguage) (lang := witnessLowering) (memory := cMem) (state := cN b)
        (ty := u8) (r := ⟨0⟩) (by simp only [cStepFields] <;> with_unfolding_all decide) (by simp only [cStepFields] <;> (letI := pLanguage.typeDecidableEq; with_unfolding_all decide))
        (by simp only [cStepFields] <;> with_unfolding_all decide) (by simp only [cStepFields,
            cQ0_initialized, List.contains_nil, Bool.false_eq_true, ↓reduceIte] <;> with_unfolding_all decide)
        (fun _ h => absurd h (by simp only [cStepFields, cQ0_movedFields, List.not_mem_nil,
            not_false_eq_true]))).trans (by simp only [cStepFields, AList.lookup, ↓reduceIte]), rfl⟩

/-- `main`'s return from `cN b` observes `7` at every base. -/
theorem cObsN (b : Nat) :
    cMem.terminalObservation (language := pLanguage) (cN b) = some (.returned 7 ByteArray.empty) := by
  have running : (cN b).resourceExhausted = false := by simp only [cStepFields] <;> with_unfolding_all decide
  -- `mBlk` is typed at the lowering's `EarlyTy`; `blockAt` returns blocks at the language's own type.
  -- Name the found block at that type so the unfolded observation rewrites syntactically.
  obtain ⟨blk, found, hblk⟩ : ∃ blk, cMem.blockAt (language := pLanguage) (cN b) = some blk ∧ blk = mBlk :=
    ⟨_, by simp only [cStepFields, Memory.blockAt] <;> exact cBlockM, rfl⟩
  have pc : (cN b).instruction = blk.body.length := by subst hblk; simp only [cStepFields] <;> with_unfolding_all decide
  have endPC : blk.body[blk.body.length]? = none := List.getElem?_eq_none (Nat.le_refl _)
  have ending : blk.ending = .ret (some ⟨u8, .copy xP⟩) := by subst hblk; rfl
  have callers : (cN b).callers = [] := by simp only [cStepFields] <;> with_unfolding_all decide
  have frame : ((cN b).frame != cMem.entry) = false := by simp only [cStepFields] <;> with_unfolding_all decide
  have ended : (cN b).live.all (cMem.canEnd (language := pLanguage) (cN b)) = true := by
    simp only [cStepFields, cAfterOp_G3 b, cAfterOp_G1 b, cOwn_G1 b, List.all_cons, List.all_nil,
        Bool.and_true, Memory.canEnd, Memory.endOwnerView, Memory.ownerView, cQ0_initialized,
        cQ0_movedFields, List.filterMap_nil, List.isEmpty_nil, List.contains_nil, List.filter_nil,
        Bool.not_true, Bool.false_and, Bool.or_false, Bool.false_eq_true,
        ↓reduceIte] <;> with_unfolding_all decide
  unfold Memory.terminalObservation
  simp only [running, Bool.false_eq_true, ite_false, found, Option.bind_eq_bind, Option.bind_some, pc, endPC,
    bne_self_eq_false, ending, callers, List.isEmpty_nil, Bool.not_true, Bool.or_false, frame, cReadX b, ended]
  rw [cHostedP7]
  rfl

theorem cHostedN (b : Nat) : memHostedResult (language := pLanguage) cMem (cN b) = some (.returned 7 ByteArray.empty) := by
  refine (memHostedResult_eq (language := pLanguage) cMem (cN b)).trans ?_
  exact congrArg (fun o => hostedOf cMem.project o _) (cObsN b)

/-- A choice-free shape steps only to the successor its empty-choice step names. -/
theorem cFreeNext {q n m : MemoryRegisters pLanguage witnessProfile} (hS : CSrc q)
    (hF : cMem.ChoiceFree (language := pLanguage) q) (hM : cMem.StepWith (language := pLanguage) cC q m)
    (h : cMem.Step (language := pLanguage) q n) : n = m :=
  Memory.ChoiceFree.det (language := pLanguage) cLayoutsWF hF hS.core hS.res hS.wf.matSized h (Memory.step_iff_stepWith.mpr ⟨_, hM⟩)

/-- **The shapes are closed under the source's steps.** Each step goes through `step_iff_stepWith`:
a choice-free shape runs at the empty choice, `begin m` at a fitting base, and the two `seven()`
steps at `seven`'s forced answer; per-choice determinism names the successor. `main`'s return
does not step. -/
theorem CShape.step {q n : MemoryRegisters pLanguage witnessProfile} (hq : CShape q)
    (h : cMem.Step (language := pLanguage) q n) : CShape n := by
  cases hq with
  | q0 => rw [cFreeNext CSrc.initial cFree0 cM1 h]; exact .a1
  | a1 => rw [cFreeNext cSrc1 cFree1 cM2 h]; exact .f0
  | f0 =>
    obtain ⟨c, h⟩ := Memory.step_iff_stepWith.mp h
    obtain ⟨b, fits, -, rfl⟩ := cInvBegin h
    exact .g1 fits
  | g1 fits =>
    obtain ⟨c, h⟩ := Memory.step_iff_stepWith.mp h
    rw [(cInvG1 fits h).2]; exact .g2 fits
  | g2 fits => rw [cFreeNext (cSrc4 fits) (cFree2 _) cM5 h]; exact .g3 fits
  | g3 fits =>
    obtain ⟨c, h⟩ := Memory.step_iff_stepWith.mp h
    rw [(cInvG3 fits h).2]; exact .g4 fits
  | g4 fits => rw [cFreeNext (cSrc6 fits) (cFree4 _) (cM7 fits) h]; exact .h0 fits
  | h0 fits => rw [cFreeNext (cSrc7 fits) (cFree7 _) cM8 h]; exact .n fits
  | n fits =>
    have := Memory.terminalObservation_none_of_step h
    rw [cObsN] at this
    cases this

/-- **Every finite source state has a shape** (`finite_invariant`). -/
theorem cShape_of_finite {q : MemoryRegisters pLanguage witnessProfile}
    (h : (Memory.Execution (language := pLanguage)).finite cMem q) : CShape q :=
  finite_invariant _ _ CShape
    (fun q hq => by
      rw [Memory.execution_initial_iff.mp hq, show memEntryState (language := pLanguage) cMem = cQ0 by with_unfolding_all rfl]
      exact .q0)
    (fun _ _ hp hs => hp.step (Memory.execution_step_iff.mp hs)) h

/-- **The source is safe at every allocator choice**: every finite state has a shape, and every
shape steps (`cM1` … `cM8`, at its base) or, at `main`'s return, observes `7`. -/
theorem cSafe : ProgramSafe (Memory.Execution (language := pLanguage)) cMem := by
  rintro q ⟨hFin, hNoStep, hNoRes⟩
  have go : ∀ {c n}, cMem.StepWith (language := pLanguage) c q n → False := fun hM =>
    hNoStep _ (Memory.execution_step_iff.mpr (Memory.step_iff_stepWith.mpr ⟨_, hM⟩))
  cases cShape_of_finite hFin with
  | q0 => exact go cM1
  | a1 => exact go cM2
  | f0 => exact go (cM3 cFits16)
  | g1 fits => exact go (cM4 fits)
  | g2 fits => exact go cM5
  | g3 fits => exact go cM6
  | g4 fits => exact go (cM7 fits)
  | h0 fits => exact go cM8
  | n fits => exact hNoRes _ (Memory.execution_result_iff.mpr (cHostedN _))

/-! ### Edge bases

The shapes are indexed by every fitting base, up to the last one below the ceiling. -/

/-- The highest base `m` fits at: its one byte ends one below the 64-bit ceiling. -/
theorem cFitsTop : CFits (2 ^ 64 - 2) := by decide
/-- One higher, `m`'s one-past address is the ceiling: no fit. -/
theorem cFitsTop_not : ¬ CFits (2 ^ 64 - 1) := by decide
/-- The null address never fits a nonempty block. -/
theorem cFitsNull_not : ¬ CFits 0 := by decide

/-- **The run at the top base** reaches `main`'s return. -/
theorem cRunTop : Steps (cMem.Step (language := pLanguage)) cQ0 (cN (2 ^ 64 - 2)) :=
  have s := fun {c q n} (h : cMem.StepWith (language := pLanguage) c q n) => Memory.step_iff_stepWith.mpr ⟨c, h⟩
  .cons (s cM1) (.cons (s cM2) (.cons (s (cM3 cFitsTop)) (.cons (s (cM4 cFitsTop)) (.cons (s cM5)
    (.cons (s cM6) (.cons (s (cM7 cFitsTop)) (.cons (s cM8) (.nil _))))))))

/-! ## The refinement, end to end -/

/-- **The call witness refines**: `ssaRenaming_refines` at the witness's one `SimStatic`, its
`ProgramRenaming`, and its source safety. -/
theorem cRefines : BehaviorRefinement (Memory.Execution (language := pLanguage))
    (SpikeSSA.Execution (language := pLanguage)) (Memory.Execution (language := pLanguage)).result
    (SpikeSSA.Execution (language := pLanguage)).result cMem cSSA :=
  ssaRenaming_refines cStatic cP

/-- **The lowered program is safe**, from the refinement at the source's safety. -/
theorem cTargetSafe : ProgramSafe (SpikeSSA.Execution (language := pLanguage)) cSSA :=
  (cRefines cSafe).2.2

/-- **The target's observed return is the source's**: every finite target state with a result
observes `main`'s return of `7`, the result of the source's only final shape `cN b` (at every base). -/
theorem cTargetReturn {q : MemoryRegisters pLanguage witnessProfile} {o : Concrete.Contracts.Observation}
    (hF : (SpikeSSA.Execution (language := pLanguage)).finite cSSA q)
    (hR : (SpikeSSA.Execution (language := pLanguage)).result cSSA q o) :
    o = .returned 7 ByteArray.empty ∧ ∃ p, (Memory.Execution (language := pLanguage)).finite cMem p ∧
      (Memory.Execution (language := pLanguage)).result cMem p o := by
  obtain ⟨p, hp, hr, -⟩ := (cRefines cSafe).1 q o hF hR
  refine ⟨?_, p, hp, hr⟩
  have hr' := Memory.execution_result_iff.mp hr
  have stepped : ∀ {c n}, cMem.StepWith (language := pLanguage) c p n → False := fun hM => by
    rw [memHostedResult_none_of_step (Memory.step_iff_stepWith.mpr ⟨_, hM⟩)] at hr'; cases hr'
  cases cShape_of_finite hp with
  | q0 => exact (stepped cM1).elim
  | a1 => exact (stepped cM2).elim
  | f0 => exact (stepped (cM3 cFits16)).elim
  | g1 fits => exact (stepped (cM4 fits)).elim
  | g2 fits => exact (stepped cM5).elim
  | g3 fits => exact (stepped cM6).elim
  | g4 fits => exact (stepped (cM7 fits)).elim
  | h0 fits => exact (stepped cM8).elim
  | n fits => rw [cHostedN] at hr'; exact (Option.some.inj hr').symm

/-- **The lowered program returns `7`, at the execution level** (rd53 item 5): some reachable
target state has the hosted result `main`'s return of `7` (`Semantics.observes`, which is
`∃ q, finite ∧ result`). The run is the register view's matched run `cSteps12`, lifted through
`SpikeSSA.execution_step_iff`; the result is the source's at the related state `cN 16` (`cHostedN`), carried over
by `hostedResult_returned_agree` and read through `SpikeSSA.execution_result_iff`. -/
theorem cTargetObserves :
    (SpikeSSA.Execution (language := pLanguage)).observes cSSA (.returned 7 ByteArray.empty) := by
  have lift : ∀ {a c}, Steps (cRV.Step (language := pLanguage)) a c →
      Steps ((SpikeSSA.Execution (language := pLanguage)).step cSSA) a c := fun h => by
    induction h with
    | nil s => exact .nil s
    | cons hs _ ih => exact .cons (SpikeSSA.execution_step_iff.mpr hs) ih
  obtain ⟨rho, hR⟩ := cRel8
  exact ⟨cN', ⟨cQ0, SpikeSSA.execution_initial_iff.mpr rfl, lift cSteps12⟩,
    SpikeSSA.execution_result_iff.mpr (hostedResult_returned_agree cP cFormed hR (srcM := mBlk)
      (by with_unfolding_all rfl) (by with_unfolding_all rfl) rfl
      ⟨by with_unfolding_all rfl, by with_unfolding_all rfl, by with_unfolding_all decide,
        by with_unfolding_all decide, rfl⟩ (cSrc8 cFits16).wf (cReach cSteps12).1 (cHostedN 16))⟩

end CallWitness
end Concrete.Memory.SSARenamingSpike
