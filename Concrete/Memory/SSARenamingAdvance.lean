import Concrete.Memory.SSARenamingLiftAll
import Concrete.Memory.SSARenamingTarget

/-!
# The target advances (IR1 spike, unsealed; rd39 rank ruling, rd42 observing ruling)

The program-level simulation's `targetAdvance`, stated over a raw register-view step and the
explicit related state (`SimState`), so that it plugs into whichever target `Semantics` the stage
uses. The source moves by hosted steps (`Memory.Execution.step`), as `CheckpointSimulation` asks.

- `SimHyps`: the static hypotheses (`SimStatic`: formation and the `Memory` well-formedness facts
  the lifts use) plus source safety, the hypothesis of `BehaviorRefinement`; only the descent and
  its corollaries take it.
- `SimState.sourceInv`, `SimState.targetInv`: the invariant components move with each side's step
  (each from its own step lemma); `SimState.source`, `.target`, `.both` supply the new position.
- `Landed.simPos`: where a matched step lands.
- `simRank_le_liftPre`: at a checkpoint the rank is at most the source plan's `pre` (a fresh lift
  at the current target state is the witness).
- `AtEvent`, `Descent`, `SimState.descend`: the shared descent (rd45 progress ruling, rd48 ruling
  Q2): source stutters reach a state where the target steps (and every step stays related), stands
  at a matched lift's point, or agrees with an observing source. The one recursion is
  `SimState.descendFrom` (a lift's point, by induction on `remainingInstructions`, calling
  `ProgRel.liftStep` only at the current target state); `SimState.descendVia` is the dispatch.
- `catchUp`: at a lift's point (the target ran the lift's forced prefix), a target step is matched
  after a run of source stutters, each related to the unchanged target state; a corollary of
  `descendFrom`;
- `SimState.settle`: the `targetFinish` core (a target with a result is matched by a source run
  of stutters to a state with the same result), a corollary of `descend`;
- `SimState.progress`: the target has a result or steps, a corollary of `descend`.
- `SimState.advance`: the `targetAdvance` core. A pending target with forced steps left takes a
  forced step and the rank drops; at index 0, or at a checkpoint (where the plan's `pre` is 0, or
  the state would be pending), `catchUp`.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

section Advance

variable {mem : Memory lang profile} {ssa : SpikeSSA lang profile}

/-- **The hypotheses of the descent** (rd48 ruling Q3): the static hypotheses (`SimStatic`) and
source safety, the hypothesis `BehaviorRefinement` gives. Only the descent, `advance`, `settle`,
`progress`, the rank bound and `targetInitial` use safety. -/
structure SimHyps (mem : Memory lang profile) (ssa : SpikeSSA lang profile) : Prop extends SimStatic mem ssa where
  safe : ProgramSafe (Memory.Execution (language := language)) mem

/-- A register-view state that steps is not exhausted. -/
theorem SpikeRegView.not_exhausted_of_step {rv : SpikeRegView lang profile}
    {s n : MemoryRegisters language profile} (h : rv.Step s n) : s.resourceExhausted = false := by
  cases hX : s.resourceExhausted with
  | false => rfl
  | true => unfold SpikeRegView.Step at h; rw [hX] at h; exact h.elim

/-- A source step at a choice is a hosted step (`Memory.execution_step_iff`). -/
theorem Memory.execution_step_of_stepWith {c : StepChoice language} {p n : MemoryRegisters language profile}
    (h : mem.StepWith c p n) : (Memory.Execution (language := language)).step mem p n :=
  Memory.execution_step_iff.mpr (Memory.step_iff_stepWith.mpr ⟨c, h⟩)

/-- **A source step moves the source's invariants**, each by its own step lemma. -/
theorem SimState.sourceInv (H : SimStatic mem ssa) {P : ProgramRenaming mem ssa}
    {p n q : MemoryRegisters language profile} (hS : SimState P p q) (hM : mem.Step p n) :
    mem.StateWF n ∧ Memory.StateCore n ∧ ResidentHandles mem n ∧ CertBound mem n :=
  have hR := ResidentHandles.reachableStep ⟨hS.core, hS.res⟩ hM
  ⟨hS.wf.step H.own (Memory.VirtualPlacesWhole.of_promotionPlacesWF H.pp) hM, hR.1, hR.2,
    hS.cert.step H.db hM⟩

/-- **A target step moves the target's invariants**, each by its own step lemma. -/
theorem SimState.targetInv (H : SimStatic mem ssa) {P : ProgramRenaming mem ssa}
    {p q q' : MemoryRegisters language profile} (hS : SimState P p q) (hT : ssa.regView.Step q q') :
    ssa.regView.metaView.StateWF q' ∧ Memory.StateCore q' ∧ ResidentHandles ssa.regView.metaView q' :=
  ⟨SpikeRegView.stateWF_step H.own ssa.regView_virtualPlacesWhole hS.wf' hT,
    SpikeRegView.residentHandles_step ⟨hS.core', hS.res'⟩ hT⟩

/-- A source step; the target stays. -/
theorem SimState.source (H : SimStatic mem ssa) {P : ProgramRenaming mem ssa}
    {p n q : MemoryRegisters language profile} (hS : SimState P p q) (hM : mem.Step p n)
    (pos : SimPos P n q) : SimState P n q :=
  have h := hS.sourceInv H hM
  ⟨pos, h.1, h.2.1, h.2.2.1, hS.wf', hS.core', hS.res', h.2.2.2⟩

/-- A target step; the source stays. -/
theorem SimState.target (H : SimStatic mem ssa) {P : ProgramRenaming mem ssa}
    {p q q' : MemoryRegisters language profile} (hS : SimState P p q) (hT : ssa.regView.Step q q')
    (pos : SimPos P p q') : SimState P p q' :=
  have h := hS.targetInv H hT
  ⟨pos, hS.wf, hS.core, hS.res, h.1, h.2.1, h.2.2, hS.cert⟩

/-- Both sides step. -/
theorem SimState.both (H : SimStatic mem ssa) {P : ProgramRenaming mem ssa}
    {p n q q' : MemoryRegisters language profile} (hS : SimState P p q) (hM : mem.Step p n)
    (hT : ssa.regView.Step q q') (pos : SimPos P n q') : SimState P n q' :=
  have h := hS.sourceInv H hM
  have h' := hS.targetInv H hT
  ⟨pos, h.1, h.2.1, h.2.2.1, h'.1, h'.2.1, h'.2.2, h.2.2.2⟩

/-- **Where a matched step lands**: both exhausted; related with no forced suffix; or pending
before the suffix. -/
theorem Landed.simPos {P : ProgramRenaming mem ssa} {post : Nat} {n qT : MemoryRegisters language profile}
    (h : Landed P post n qT) : SimPos P n qT := by
  cases h with
  | exhausted h => exact .exhausted h
  | rel _ run hR =>
    cases post with
    | zero => obtain rfl := run.zero; exact .rel hR
    | succ k => exact .pending (.suffix run hR)

/-- An exhausted target is pending at index 0 only: forced steps left need a step. -/
theorem Left.eq_zero_of_exhausted {P : ProgramRenaming mem ssa} {p q : MemoryRegisters language profile}
    {m : Nat} (h : Left P p q m) (hX : q.resourceExhausted = true) : m = 0 := by
  cases h with
  | inPrefix _ _ _ _ left =>
    cases left with
    | refl => rfl
    | step _ hS _ _ => rw [SpikeRegView.not_exhausted_of_step hS] at hX; cases hX
  | suffix run _ => rw [run.head.2] at hX; cases hX

/-- **At a checkpoint the rank is at most the source plan's `pre`.** A fresh lift at the current
target state is a prefix witness of index `pre`. A planless safe source state is not pending
(`Left.none_of_noPlan`), and an exhausted pair is pending at index 0 only. -/
theorem simRank_le_liftPre (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa}
    {rho : Rho language.operands.Ty lang.literal} {stk : List (SavedFrame lang)}
    {p q : MemoryRegisters language profile} (hFin : (Memory.Execution (language := language)).finite mem p)
    (h : ProgRel mem ssa P rho [] [] stk p q) (hS : SimState P p q) :
    simRank P p q ≤ mem.liftPre p := by
  by_cases hL : ∃ m, Left P p q m
  · obtain ⟨m, hm⟩ := hL
    cases hX : p.resourceExhausted with
    | true =>
      have hq : q.resourceExhausted = true := (R.to_checkpoint h.1.1).exhaustedEq.trans hX
      have := simRank_le hm
      rw [hm.eq_zero_of_exhausted hq] at this
      omega
    | false =>
      cases hPl : mem.liftPlan p with
      | none => exact (Left.none_of_noPlan P H.safe h hFin hPl hm).elim
      | some plan =>
        have lift := ProgRel.liftStep H.toSimStatic P h hS.wf hS.res hS.cert
          hS.wf' hS.res' (Memory.acts_of_safe H.safe hFin hX) hPl
        obtain ⟨L, toL⟩ := lift.run
        rw [Memory.liftPre_of_plan hPl]
        exact simRank_le (.inPrefix h hPl lift toL toL)
  · unfold simRank
    rw [dite_eq_right hL]
    exact Nat.zero_le _

/-- **The target's next event at a related pair** (rd45 progress ruling): the target steps, and
every target step lands related to the unchanged source (`steps`), or it stands at the point of a
matched lift built at the source state (`point`: the lift plus the target's run of its forced
prefix), or the two sides' hosted results agree and the source observes (`agree`).
`SimState.descend` reaches one by source stutters. -/
inductive AtEvent (P : ProgramRenaming mem ssa) (p q : MemoryRegisters language profile) : Prop where
  | steps {q₀ : MemoryRegisters language profile} (hT : ssa.regView.Step q q₀)
      (next : ∀ q', ssa.regView.Step q q' → SimState P p q')
  | point {stk : List (SavedFrame lang)} {q0 : MemoryRegisters language profile} {pre post : Nat}
      (lift : LiftStep P stk p q0 ⟨.matched, pre, post⟩) (toLift : ssa.regView.ForcedRun ssa.Forced pre q0 q)
  | agree (res : ssa.regView.hostedResult q = memHostedResult mem p) (obs : memHostedResult mem p ≠ none)

/-- **A descent from `p` against the unchanged target `q`**: the source reaches, by stutters each
related to `q`, a related state at which the target's next event is fixed (`AtEvent`). -/
abbrev Descent (P : ProgramRenaming mem ssa) (p q : MemoryRegisters language profile) : Prop :=
  ∃ p', Steps (fun x y => (Memory.Execution (language := language)).step mem x y ∧ SimState P y q) p p' ∧
    SimState P p' q ∧ AtEvent P p' q

/-- **The descent's dispatch** (no recursion): at a related pair at a reachable source state, the
target's next event is fixed at once, except at a lift's point, which `atLift` handles.
- an exhausted pair agrees (`hostedResult_exhausted_agree`), and an exhausted source observes (it
  does not step, `Memory.step_of_safe`);
- a pending target with forced steps left steps, and every step stays pending (or, on a suffix's
  last forced step, lands at its checkpoint); one at index 0 stands at its lift's point;
- at a checkpoint, a planless source agrees and observes (`ProgRel.noPlan_result_agree`), a fresh
  lift with `pre > 0` steps the target onto its forced prefix, and one with `pre = 0` puts it at
  its point. -/
theorem SimState.descendVia (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa}
    {p q : MemoryRegisters language profile}
    (hFin : (Memory.Execution (language := language)).finite mem p) (hS : SimState P p q)
    (atLift : ∀ {stk : List (SavedFrame lang)} {q0 : MemoryRegisters language profile} {plan : LiftPlan},
      LiftStep P stk p q0 plan → ssa.regView.ForcedRun ssa.Forced plan.pre q0 q → Descent P p q) :
    Descent P p q := by
  have exhaustedAgree : p.resourceExhausted = true → ssa.regView.hostedResult q = memHostedResult mem p →
      Descent P p q := fun hX hRes =>
    ⟨p, .nil _, hS, .agree hRes fun h => by
      obtain ⟨n, hn⟩ := Memory.step_of_safe H.safe hFin h
      rw [Memory.not_exhausted_of_step hn] at hX; cases hX⟩
  cases hS.pos with
  | exhausted h => exact exhaustedAgree h.exhausted (hostedResult_exhausted_agree h)
  | @pending m h =>
    cases h with
    | inPrefix h hPlan lift toLift left =>
      cases m with
      | zero => obtain rfl := left.zero; exact atLift lift toLift
      | succ m =>
        have left' := left
        cases left' with
        | step _ hT _ _ =>
          exact ⟨p, .nil _, hS, .steps hT fun _ hT' =>
            hS.target H.toSimStatic hT' (.pending (.inPrefix h hPlan lift toLift (left.next hT')))⟩
    | @suffix rho stk qR k run h =>
      have run' := run
      cases run' with
      | step _ hT _ _ =>
        refine ⟨p, .nil _, hS, .steps hT fun q' hT' => hS.target H.toSimStatic hT' ?_⟩
        cases k with
        | zero => obtain rfl : q' = qR := (run.next hT').zero; exact .rel h
        | succ k => exact .pending (.suffix (run.next hT') h)
  | rel h =>
    cases hX : p.resourceExhausted with
    | true =>
      exact exhaustedAgree hX (hostedResult_exhausted_agree
        ⟨hX, (R.to_checkpoint h.1.1).exhaustedEq.trans hX, h.effectsEq⟩)
    | false =>
      cases hPl : mem.liftPlan p with
      | none =>
        obtain ⟨hRes, hObs⟩ := ProgRel.noPlan_result_agree P H.safe h hFin hPl
        exact ⟨p, .nil _, hS, .agree hRes hObs⟩
      | some plan =>
        have lift := ProgRel.liftStep H.toSimStatic P h hS.wf hS.res hS.cert
          hS.wf' hS.res' (Memory.acts_of_safe H.safe hFin hX) hPl
        obtain ⟨L, toL⟩ := lift.run
        cases hpre : plan.pre with
        | zero => exact atLift lift (by rw [hpre]; exact .refl _)
        | succ j =>
          have toL' := toL
          rw [hpre] at toL'
          cases toL' with
          | step _ hT _ _ =>
            have toL'' := toL
            rw [hpre] at toL''
            exact ⟨p, .nil _, hS, .steps hT fun _ hT' =>
              hS.target H.toSimStatic hT' (.pending (.inPrefix h hPl lift toL (toL''.next hT')))⟩

/-- The outcome of `SimState.descendFrom` is a descent. -/
theorem Descent.ofFrom {P : ProgramRenaming mem ssa} {stk : List (SavedFrame lang)}
    {p q0 q : MemoryRegisters language profile}
    (h : (∃ pre post, LiftStep P stk p q0 ⟨.matched, pre, post⟩ ∧ ssa.regView.ForcedRun ssa.Forced pre q0 q) ∨
      ∃ n, (Memory.Execution (language := language)).step mem p n ∧ SimState P n q ∧ Descent P n q)
    (hS : SimState P p q) : Descent P p q := by
  rcases h with ⟨_, _, lift, toLift⟩ | ⟨n, hEx, hSN, p', hSteps, hS', hE⟩
  · exact ⟨p, .nil _, hS, .point lift toLift⟩
  · exact ⟨p', .cons ⟨hEx, hSN⟩ hSteps, hS', hE⟩

/-- **The descent from a lift's point** (rd48 ruling Q2): the target has run the forced prefix of
a lift built at `q0` and stands at its point `q`. Either the lift is matched (the target's next
event is that point), or the lift is a stutter: one source step, related to the unchanged `q`,
then a descent from there. By induction on `remainingInstructions` (each stutter decreases it),
calling `ProgRel.liftStep` only at the current target state `q`; the first stutter is explicit,
since `catchUp` needs at least one source step. -/
theorem SimState.descendFrom (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa} (k : Nat) :
    ∀ {stk : List (SavedFrame lang)} {p q0 q : MemoryRegisters language profile} {plan : LiftPlan},
      remainingInstructions mem p < k → (Memory.Execution (language := language)).finite mem p →
      LiftStep P stk p q0 plan → ssa.regView.ForcedRun ssa.Forced plan.pre q0 q → SimState P p q →
      (∃ pre post, LiftStep P stk p q0 ⟨.matched, pre, post⟩ ∧ ssa.regView.ForcedRun ssa.Forced pre q0 q) ∨
      ∃ n, (Memory.Execution (language := language)).step mem p n ∧ SimState P n q ∧ Descent P n q := by
  induction k with
  | zero => intro _ _ _ _ _ hk; exact absurd hk (Nat.not_lt_zero _)
  | succ k ih =>
    intro stk p q0 q plan hk hFin lift toLift hS
    cases lift with
    | @stutter pre q'L n rho' run hM dec hR =>
      obtain rfl : q'L = q := run.det toLift
      have hEx := Memory.execution_step_of_stepWith hM
      have hFinN := finite_next hFin hEx
      have hSN : SimState P n q'L := hS.source H.toSimStatic (Memory.step_iff_stepWith.mpr ⟨_, hM⟩) (.rel hR)
      exact .inr ⟨n, hEx, hSN, hSN.descendVia H hFinN fun lift' toLift' =>
        Descent.ofFrom (ih (by omega) hFinN lift' toLift' hSN) hSN⟩
    | matched run res sim prog => exact .inl ⟨_, _, .matched run res sim prog, toLift⟩

/-- **The shared descent** (rd45 progress ruling): from a related pair at a reachable source state,
the source reaches a state where the target's next event is fixed: `SimState.descendVia`, with
`SimState.descendFrom` at a lift's point. `SimState.settle`, `SimState.progress` and `catchUp` are
its corollaries. -/
theorem SimState.descend (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa}
    {p q : MemoryRegisters language profile}
    (hFin : (Memory.Execution (language := language)).finite mem p) (hS : SimState P p q) :
    Descent P p q :=
  hS.descendVia H hFin fun lift toLift =>
    Descent.ofFrom (SimState.descendFrom H _ (Nat.lt_succ_self _) hFin lift toLift hS) hS

/-- **Catch-up at a lift's point** (rd39 rank ruling), a corollary of `SimState.descendFrom`: the
target has run the forced prefix of a lift built at `q0` and stands at its point `q`; a target step
from `q` is matched by the source: after a run of stutters, each landing related to the unchanged
`q`, one source step lands related to the target's successor. A matched lift takes the target's
choice (`sim`); after a stutter, an event where the target steps relates its successor to the
last stutter's end, and an agreeing event would give the stepping target a result. -/
theorem catchUp (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa}
    {stk : List (SavedFrame lang)} {p q0 q q' : MemoryRegisters language profile} {plan : LiftPlan}
    (hFin : (Memory.Execution (language := language)).finite mem p)
    (lift : LiftStep P stk p q0 plan) (toLift : ssa.regView.ForcedRun ssa.Forced plan.pre q0 q)
    (hS : SimState P p q) (hT : ssa.regView.Step q q') :
    ∃ before after, Steps (fun x y => (Memory.Execution (language := language)).step mem x y ∧
        SimState P y q) p before ∧
      (Memory.Execution (language := language)).step mem before after ∧ SimState P after q' := by
  have matchedAt : ∀ {stk : List (SavedFrame lang)} {b q0 : MemoryRegisters language profile} {pre post : Nat},
      LiftStep P stk b q0 ⟨.matched, pre, post⟩ → ssa.regView.ForcedRun ssa.Forced pre q0 q →
      SimState P b q → ∃ after, (Memory.Execution (language := language)).step mem b after ∧
        SimState P after q' := fun lift toLift hS => by
    obtain ⟨_, run, -, sim, -⟩ := lift.matched_inv
    obtain rfl := run.det toLift
    obtain ⟨ch, hTW⟩ := SpikeRegView.step_iff_stepWith.mp hT
    obtain ⟨n, hM, hL⟩ := sim ch q' hTW
    exact ⟨n, Memory.execution_step_of_stepWith hM,
      hS.both H.toSimStatic (Memory.step_iff_stepWith.mpr ⟨_, hM⟩) hT hL.simPos⟩
  rcases SimState.descendFrom H _ (Nat.lt_succ_self _) hFin lift toLift hS with
    ⟨_, _, lift', toLift'⟩ | ⟨n, hEx, hSN, p', hSteps, hS', hE⟩
  · obtain ⟨a, hA, hSA⟩ := matchedAt lift' toLift' hS
    exact ⟨p, a, .nil _, hA, hSA⟩
  · cases hE with
    | steps _ next =>
      obtain ⟨b, hb, hLast⟩ := steps_last ⟨hEx, hSN⟩ hSteps
      exact ⟨b, p', hb, hLast.1, next q' hT⟩
    | point lift'' toLift'' =>
      obtain ⟨a, hA, hSA⟩ := matchedAt lift'' toLift'' hS'
      exact ⟨p', a, .cons ⟨hEx, hSN⟩ hSteps, hA, hSA⟩
    | agree res obs => exact (obs (res ▸ SpikeRegView.hostedResult_none_of_step hT)).elim

/-- **The `targetAdvance` core** (rd39 rank ruling, rd42 observing ruling), over a raw register-view
step from a related pair at a reachable source state. Either the source catches up (a run of
stutters related to the unchanged target, then one step related to the target's successor), or
the target took a forced step: still related, at a strictly smaller rank.
- Pending at index `m + 1`: a prefix takes its next forced step (index `m`); a suffix with forced
  steps left does too, and one at its last forced step lands at the checkpoint, where the rank is at
  most the plan's `pre` (`simRank_le_liftPre`), which is `m`.
- Pending at index `0`: the target stands at the point of the prefix's lift, so `catchUp`.
- Not pending: at a checkpoint the plan's `pre` is `0` (a positive one would be a pending witness),
  so `catchUp` with the fresh lift; a planless source state does not let the target step
  (`ProgRel.noPlan_noStep`), and an exhausted target does not step. -/
theorem SimState.advance (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa}
    {p q q' : MemoryRegisters language profile}
    (hFin : (Memory.Execution (language := language)).finite mem p) (hS : SimState P p q)
    (hT : ssa.regView.Step q q') :
    (∃ before after, Steps (fun x y => (Memory.Execution (language := language)).step mem x y ∧
        SimState P y q) p before ∧
      (Memory.Execution (language := language)).step mem before after ∧ SimState P after q') ∨
    (SimState P p q' ∧ simRank P p q' < simRank P p q) := by
  by_cases hL : ∃ m, Left P p q m
  · obtain ⟨hk, -⟩ := simRank_spec hL
    generalize hr : simRank P p q = r at hk
    cases r with
    | succ m =>
      right
      generalize hm : m + 1 = idx at hk
      cases hk with
      | inPrefix h hPlan lift toLift left =>
        subst hm
        have hL' := Left.inPrefix h hPlan lift toLift (left.next hT)
        exact ⟨hS.target H.toSimStatic hT (.pending hL'), by have := simRank_le hL'; omega⟩
      | @suffix rho stk qR k run h =>
        cases k with
        | zero =>
          obtain rfl : q' = qR := (run.next hT).zero
          have hS' := hS.target H.toSimStatic hT (.rel h)
          exact ⟨hS', by have := simRank_le_liftPre H hFin h hS'; omega⟩
        | succ k =>
          have hL' := Left.suffix (run.next hT) h
          exact ⟨hS.target H.toSimStatic hT (.pending hL'), by have := simRank_le hL'; omega⟩
    | zero =>
      left
      generalize hm : 0 = idx at hk
      cases hk with
      | inPrefix h hPlan lift toLift left =>
        subst hm
        obtain rfl := left.zero
        exact catchUp H hFin lift toLift hS hT
      | suffix run h => omega
  · left
    cases hS.pos with
    | pending h => exact (hL ⟨_, h⟩).elim
    | exhausted h =>
      have hX := h.exhausted'
      rw [SpikeRegView.not_exhausted_of_step hT] at hX
      cases hX
    | rel h =>
      have hpX : p.resourceExhausted = false :=
        (R.to_checkpoint h.1.1).exhaustedEq.symm.trans (SpikeRegView.not_exhausted_of_step hT)
      cases hPl : mem.liftPlan p with
      | none => exact (h.noPlan_noStep P H.safe hFin hPl hT).elim
      | some plan =>
        have lift := ProgRel.liftStep H.toSimStatic P h hS.wf hS.res hS.cert
          hS.wf' hS.res' (Memory.acts_of_safe H.safe hFin hpX) hPl
        obtain ⟨L, toL⟩ := lift.run
        cases hpre : plan.pre with
        | zero => exact catchUp H hFin lift (by rw [hpre]; exact .refl _) hS hT
        | succ j => exact (hL ⟨_, .inPrefix h hPl lift toL toL⟩).elim

/-- **The `targetFinish` core** (rd42 observing ruling), a corollary of `SimState.descend`: at a
related pair whose target has a hosted result, the source reaches, by stutters each related to the
unchanged target, a state with the same hosted result, still related. The target does not step
(`SpikeRegView.hostedResult_none_of_step`), and a matched lift's point agrees by its `res`. -/
theorem SimState.settle (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa}
    {p q : MemoryRegisters language profile}
    (hFin : (Memory.Execution (language := language)).finite mem p) (hS : SimState P p q)
    (hRes : ssa.regView.hostedResult q ≠ none) :
    ∃ p', Steps (fun x y => (Memory.Execution (language := language)).step mem x y ∧
        SimState P y q) p p' ∧
      memHostedResult mem p' = ssa.regView.hostedResult q ∧ SimState P p' q := by
  obtain ⟨p', hSteps, hS', hE⟩ := SimState.descend H hFin hS
  refine ⟨p', hSteps, ?_, hS'⟩
  cases hE with
  | steps hT _ => exact (hRes (SpikeRegView.hostedResult_none_of_step hT)).elim
  | point lift toLift =>
    obtain ⟨_, run, res, -⟩ := lift.matched_inv
    obtain rfl := run.det toLift
    exact res.symm
  | agree res _ => exact res.symm

/-- **The target progresses** (rd45 progress ruling), a corollary of `SimState.descend`: at a
related pair at a reachable source state, the target has a hosted result or steps. At a matched
lift's point a source with a result gives the target one (`res`), and a source without one steps
(safety, `Memory.step_of_safe`), so the target steps (`prog`). -/
theorem SimState.progress (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa}
    {p q : MemoryRegisters language profile}
    (hFin : (Memory.Execution (language := language)).finite mem p) (hS : SimState P p q) :
    ssa.regView.hostedResult q ≠ none ∨ ∃ q', ssa.regView.Step q q' := by
  obtain ⟨p', hSteps, -, hE⟩ := SimState.descend H hFin hS
  have hFin' : (Memory.Execution (language := language)).finite mem p' :=
    finite_steps hFin (steps_weaken (fun _ _ h => h.1) hSteps)
  cases hE with
  | steps hT _ => exact .inr ⟨_, hT⟩
  | agree res obs => exact .inl (by rw [res]; exact obs)
  | point lift toLift =>
    obtain ⟨_, run, res, -, prog⟩ := lift.matched_inv
    obtain rfl := run.det toLift
    by_cases hR : memHostedResult mem p' = none
    · obtain ⟨n, hn⟩ := Memory.step_of_safe H.safe hFin' hR
      exact .inr (prog n hn)
    · exact .inl (by rw [res]; exact hR)

end Advance

end Concrete.Memory.SSARenamingSpike
