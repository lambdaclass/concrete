import Concrete.Memory.SSARenamingLiftAll
import Concrete.Memory.SSARenamingTarget

/-!
# The target advances (IR1 spike, unsealed; rd39 rank ruling, rd42 observing ruling)

The program-level simulation's `targetAdvance`, stated over a raw register-view step and the
explicit related state (`SimState`), so that it plugs into whichever target `Semantics` the stage
uses. The source moves by hosted steps (`Memory.Execution.step`), as `CheckpointSimulation` asks.

- `SimHyps`: the static hypotheses of the program and its renaming (formation, the `Memory`
  well-formedness facts the lifts use, and source safety, the hypothesis of `BehaviorRefinement`).
- `SimState.sourceInv`, `SimState.targetInv`: the invariant components move with each side's step
  (each from its own step lemma); `SimState.source`, `.target`, `.both` supply the new position.
- `Landed.simPos`: where a matched step lands.
- `simRank_le_liftPre`: at a checkpoint the rank is at most the source plan's `pre` (a fresh lift
  at the current target state is the witness).
- `catchUp`: at a lift's point (the target ran the lift's forced prefix), a target step is matched
  after a run of source stutters, each related to the unchanged target state; by induction on
  `remainingInstructions`, calling `ProgRel.liftStep` only at the current target state.
- `AtEvent`, `SimState.descend`: the shared descent (rd45 progress ruling): source stutters reach a
  state where the target steps, stands at a matched lift's point, or agrees with an observing source;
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

/-- **The static hypotheses of the program-level simulation**: the lowered program is formed, the
operations preserve bounded ownership ids, the `Memory` program's well-formedness facts that the
lifts and the invariant steps use, and source safety (the hypothesis `BehaviorRefinement` gives). -/
structure SimHyps (mem : Memory lang profile) (ssa : SpikeSSA lang profile) : Prop where
  form : ssa.Formed
  own : PreservesOwnIdsBounded language
  db : mem.DefinitelyBound
  vp : mem.VirtualParamsWF
  pp : mem.PromotionPlacesWF language
  layouts : mem.LayoutsWF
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
theorem SimState.sourceInv (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa}
    {p n q : MemoryRegisters language profile} (hS : SimState P p q) (hM : mem.Step p n) :
    mem.StateWF n ∧ Memory.StateCore n ∧ ResidentHandles mem n ∧ CertBound mem n :=
  have hR := ResidentHandles.reachableStep ⟨hS.core, hS.res⟩ hM
  ⟨hS.wf.step H.own (Memory.VirtualPlacesWhole.of_promotionPlacesWF H.pp) hM, hR.1, hR.2,
    hS.cert.step H.db hM⟩

/-- **A target step moves the target's invariants**, each by its own step lemma. -/
theorem SimState.targetInv (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa}
    {p q q' : MemoryRegisters language profile} (hS : SimState P p q) (hT : ssa.regView.Step q q') :
    ssa.regView.metaView.StateWF q' ∧ Memory.StateCore q' ∧ ResidentHandles ssa.regView.metaView q' :=
  ⟨SpikeRegView.stateWF_step H.own ssa.regView_virtualPlacesWhole hS.wf' hT,
    SpikeRegView.residentHandles_step ⟨hS.core', hS.res'⟩ hT⟩

/-- A source step; the target stays. -/
theorem SimState.source (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa}
    {p n q : MemoryRegisters language profile} (hS : SimState P p q) (hM : mem.Step p n)
    (pos : SimPos P n q) : SimState P n q :=
  have h := hS.sourceInv H hM
  ⟨pos, h.1, h.2.1, h.2.2.1, hS.wf', hS.core', hS.res', h.2.2.2⟩

/-- A target step; the source stays. -/
theorem SimState.target (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa}
    {p q q' : MemoryRegisters language profile} (hS : SimState P p q) (hT : ssa.regView.Step q q')
    (pos : SimPos P p q') : SimState P p q' :=
  have h := hS.targetInv H hT
  ⟨pos, hS.wf, hS.core, hS.res, h.1, h.2.1, h.2.2, hS.cert⟩

/-- Both sides step. -/
theorem SimState.both (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa}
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
  | «prefix» _ _ _ _ left =>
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
        have lift := ProgRel.liftStep P H.form H.own H.db H.vp H.pp H.layouts h hS.wf hS.res hS.cert
          hS.wf' hS.res' (Memory.acts_of_safe H.safe hFin hX) hPl
        obtain ⟨L, toL⟩ := lift.run
        rw [Memory.liftPre_of_plan hPl]
        exact simRank_le (.prefix h hPl lift toL toL)
  · unfold simRank
    rw [dite_eq_right hL]
    exact Nat.zero_le _

/-- **Catch-up at a lift's point** (rd39 rank ruling). The target has run the forced prefix of a
lift built at `q0` and stands at its point `q`; a target step from `q` is matched by the source:
after a run of stutters, each landing related (`SimState`) to the unchanged `q`, one source step
lands related to the target's successor. By induction on `remainingInstructions` (each stutter
decreases it), calling `ProgRel.liftStep` only at the current target state `q`: a stutter's
successor with a plan of `pre = 0` recurses, one with `pre > 0` is pending on its fresh lift's
forced prefix (the target step is its first forced step); a matched lift takes the target's
choice (`sim`). -/
theorem catchUp (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa} (k : Nat) :
    ∀ {stk : List (SavedFrame lang)} {p q0 q q' : MemoryRegisters language profile} {plan : LiftPlan},
      remainingInstructions mem p < k → (Memory.Execution (language := language)).finite mem p →
      LiftStep P stk p q0 plan → ssa.regView.ForcedRun ssa.Forced plan.pre q0 q →
      SimState P p q → ssa.regView.Step q q' →
      ∃ before after, Steps (fun x y => (Memory.Execution (language := language)).step mem x y ∧
          SimState P y q) p before ∧
        (Memory.Execution (language := language)).step mem before after ∧ SimState P after q' := by
  induction k with
  | zero => intro _ _ _ _ _ _ hk; exact absurd hk (Nat.not_lt_zero _)
  | succ k ih =>
    intro stk p q0 q q' plan hk hFin lift toLift hS hT
    cases lift with
    | @stutter pre q'L n rho' run hM dec hR =>
      obtain rfl : q'L = q := run.det toLift
      have hSt : mem.Step p n := Memory.step_iff_stepWith.mpr ⟨_, hM⟩
      have hEx := Memory.execution_step_of_stepWith hM
      have hFinN := finite_next hFin hEx
      have hSN : SimState P n q'L := hS.source H hSt (.rel hR)
      have hnX : n.resourceExhausted = false :=
        (R.to_checkpoint hR.1.1).exhaustedEq.symm.trans (SpikeRegView.not_exhausted_of_step hT)
      cases hPl : mem.liftPlan n with
      | none => exact (hR.noPlan_noStep P H.safe hFinN hPl hT).elim
      | some plan' =>
        have lift' := ProgRel.liftStep P H.form H.own H.db H.vp H.pp H.layouts hR hSN.wf hSN.res
          hSN.cert hSN.wf' hSN.res' (Memory.acts_of_safe H.safe hFinN hnX) hPl
        obtain ⟨L, toL⟩ := lift'.run
        cases hpre : plan'.pre with
        | zero =>
          obtain ⟨b, a, hSteps, hStep, hSA⟩ :=
            ih (by omega) hFinN lift' (by rw [hpre]; exact .refl _) hSN hT
          exact ⟨b, a, .cons ⟨hEx, hSN⟩ hSteps, hStep, hSA⟩
        | succ j =>
          have toL' := toL
          rw [hpre] at toL'
          exact ⟨p, n, .nil _, hEx, hSN.target H hT (.pending (.prefix hR hPl lift' toL (toL'.next hT)))⟩
    | matched run res sim _ =>
      obtain rfl := run.det toLift
      obtain ⟨ch, hTW⟩ := SpikeRegView.step_iff_stepWith.mp hT
      obtain ⟨n, hM, hL⟩ := sim ch q' hTW
      exact ⟨p, n, .nil _, Memory.execution_step_of_stepWith hM,
        hS.both H (Memory.step_iff_stepWith.mpr ⟨_, hM⟩) hT hL.simPos⟩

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
      | «prefix» h hPlan lift toLift left =>
        subst hm
        have hL' := Left.prefix h hPlan lift toLift (left.next hT)
        exact ⟨hS.target H hT (.pending hL'), by have := simRank_le hL'; omega⟩
      | @suffix rho stk qR k run h =>
        cases k with
        | zero =>
          obtain rfl : q' = qR := (run.next hT).zero
          have hS' := hS.target H hT (.rel h)
          exact ⟨hS', by have := simRank_le_liftPre H hFin h hS'; omega⟩
        | succ k =>
          have hL' := Left.suffix (run.next hT) h
          exact ⟨hS.target H hT (.pending hL'), by have := simRank_le hL'; omega⟩
    | zero =>
      left
      generalize hm : 0 = idx at hk
      cases hk with
      | «prefix» h hPlan lift toLift left =>
        subst hm
        obtain rfl := left.zero
        exact catchUp H _ (Nat.lt_succ_self _) hFin lift toLift hS hT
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
        have lift := ProgRel.liftStep P H.form H.own H.db H.vp H.pp H.layouts h hS.wf hS.res hS.cert
          hS.wf' hS.res' (Memory.acts_of_safe H.safe hFin hpX) hPl
        obtain ⟨L, toL⟩ := lift.run
        cases hpre : plan.pre with
        | zero => exact catchUp H _ (Nat.lt_succ_self _) hFin lift (by rw [hpre]; exact .refl _) hS hT
        | succ j => exact (hL ⟨_, .prefix h hPl lift toL toL⟩).elim

/-- **The target's next event at a related pair** (rd45 progress ruling): the target steps
(`steps`), or it stands at the point of a matched lift built at the source state (`point`: the lift
plus the target's run of its forced prefix), or the two sides' hosted results agree and the source
observes (`agree`). `SimState.descend` reaches one by source stutters. -/
inductive AtEvent (P : ProgramRenaming mem ssa) (p q : MemoryRegisters language profile) : Prop where
  | steps {q' : MemoryRegisters language profile} (hT : ssa.regView.Step q q')
  | point {stk : List (SavedFrame lang)} {q0 : MemoryRegisters language profile} {pre post : Nat}
      (lift : LiftStep P stk p q0 ⟨.matched, pre, post⟩) (toLift : ssa.regView.ForcedRun ssa.Forced pre q0 q)
  | agree (res : ssa.regView.hostedResult q = memHostedResult mem p) (obs : memHostedResult mem p ≠ none)

/-- **The shared descent** (rd45 progress ruling): from a related pair at a reachable source state,
the source reaches, by stutters each related to the unchanged target, a state at which the target's
next event is fixed (`AtEvent`). By induction on `remainingInstructions`:
- an exhausted pair agrees (`hostedResult_exhausted_agree`), and an exhausted source observes (it
  does not step, `Memory.step_of_safe`);
- a pending target with forced steps left steps; one at index 0 stands at its lift's point;
- at a checkpoint, a planless source agrees and observes (`ProgRel.noPlan_result_agree`), a fresh
  lift with `pre > 0` steps the target, and one with `pre = 0` puts it at its point;
- at a lift's point a stutter recurses and a matched lift is the event.
`SimState.settle` and `SimState.progress` are its corollaries. -/
theorem SimState.descend (H : SimHyps mem ssa) {P : ProgramRenaming mem ssa} (k : Nat) :
    ∀ {p q : MemoryRegisters language profile}, remainingInstructions mem p < k →
      (Memory.Execution (language := language)).finite mem p → SimState P p q →
      ∃ p', Steps (fun x y => (Memory.Execution (language := language)).step mem x y ∧
          SimState P y q) p p' ∧ SimState P p' q ∧ AtEvent P p' q := by
  induction k with
  | zero => intro _ _ hk; exact absurd hk (Nat.not_lt_zero _)
  | succ k ih =>
    intro p q hk hFin hS
    have atLift : ∀ {stk : List (SavedFrame lang)} {q0 : MemoryRegisters language profile} {plan : LiftPlan},
        LiftStep P stk p q0 plan → ssa.regView.ForcedRun ssa.Forced plan.pre q0 q →
        ∃ p', Steps (fun x y => (Memory.Execution (language := language)).step mem x y ∧
            SimState P y q) p p' ∧ SimState P p' q ∧ AtEvent P p' q := by
      intro stk q0 plan lift toLift
      cases lift with
      | @stutter pre q'L n rho' run hM dec hR =>
        obtain rfl : q'L = q := run.det toLift
        have hEx := Memory.execution_step_of_stepWith hM
        have hSN : SimState P n q'L := hS.source H (Memory.step_iff_stepWith.mpr ⟨_, hM⟩) (.rel hR)
        obtain ⟨p', hSteps, hS', hE⟩ := ih (by omega) (finite_next hFin hEx) hSN
        exact ⟨p', .cons ⟨hEx, hSN⟩ hSteps, hS', hE⟩
      | matched run res sim prog => exact ⟨p, .nil _, hS, .point (stk := stk) (.matched run res sim prog) toLift⟩
    have exhaustedAgree : p.resourceExhausted = true → ssa.regView.hostedResult q = memHostedResult mem p →
        ∃ p', Steps (fun x y => (Memory.Execution (language := language)).step mem x y ∧
            SimState P y q) p p' ∧ SimState P p' q ∧ AtEvent P p' q := fun hX hRes =>
      ⟨p, .nil _, hS, .agree hRes fun h => by
        obtain ⟨n, hn⟩ := Memory.step_of_safe H.safe hFin h
        rw [Memory.not_exhausted_of_step hn] at hX; cases hX⟩
    cases hS.pos with
    | exhausted h => exact exhaustedAgree h.exhausted (hostedResult_exhausted_agree h)
    | pending h =>
      cases h with
      | «prefix» _ _ lift toLift left =>
        cases left with
        | refl => exact atLift lift toLift
        | step _ hT _ _ => exact ⟨p, .nil _, hS, .steps hT⟩
      | suffix run _ =>
        cases run with
        | step _ hT _ _ => exact ⟨p, .nil _, hS, .steps hT⟩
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
          have lift := ProgRel.liftStep P H.form H.own H.db H.vp H.pp H.layouts h hS.wf hS.res hS.cert
            hS.wf' hS.res' (Memory.acts_of_safe H.safe hFin hX) hPl
          obtain ⟨L, toL⟩ := lift.run
          cases hpre : plan.pre with
          | zero => exact atLift lift (by rw [hpre]; exact .refl _)
          | succ j =>
            rw [hpre] at toL
            cases toL with
            | step _ hT _ _ => exact ⟨p, .nil _, hS, .steps hT⟩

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
  obtain ⟨p', hSteps, hS', hE⟩ := SimState.descend H _ (Nat.lt_succ_self _) hFin hS
  refine ⟨p', hSteps, ?_, hS'⟩
  cases hE with
  | steps hT => exact (hRes (SpikeRegView.hostedResult_none_of_step hT)).elim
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
  obtain ⟨p', hSteps, -, hE⟩ := SimState.descend H _ (Nat.lt_succ_self _) hFin hS
  have hFin' : (Memory.Execution (language := language)).finite mem p' := by
    clear hE hS
    induction hSteps with
    | nil => exact hFin
    | cons hab _ ih => exact ih (finite_next hFin hab.1)
  cases hE with
  | steps hT => exact .inr ⟨_, hT⟩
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
