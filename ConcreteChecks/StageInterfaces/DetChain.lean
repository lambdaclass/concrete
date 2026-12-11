import Concrete.Interfaces.Behavior

namespace StageInterfaceControls
open Concrete.Contracts ConcreteSpec.Transition Concrete.Interfaces

/-! ## Constructive deterministic-chain helpers (no `Classical.choice`) -/

inductive DetChain {S : Type} (step : S → S → Prop) : S → S → Prop where
  | nil (s : S) : DetChain step s s
  | cons {a b c : S} : step a b → (∀ x, step a x → x = b) → DetChain step b c → DetChain step a c

theorem DetChain.append {S : Type} {step : S → S → Prop} {p q r : S}
    (a : DetChain step p q) (b : DetChain step q r) : DetChain step p r := by
  induction a with
  | nil => exact b
  | cons go uniq _ ih => exact .cons go uniq (ih b)

theorem DetChain.toSteps {S : Type} {step : S → S → Prop} {a b : S}
    (h : DetChain step a b) : Steps step a b := by
  induction h with
  | nil s => exact .nil s
  | cons hab _ _ ih => exact .cons hab ih

theorem DetChain.progress {A E : Type} {S : Semantics A E} {a : A}
    {p qEnd : S.State} {obs : ConcreteSpec.Transition.Observation}
    (h : DetChain (S.step a) p qEnd) (hEnd : S.result a qEnd obs)
    {q : S.State} (hSteps : Steps (S.step a) p q) :
    q = qEnd ∨ ∃ q', S.step a q q' := by
  induction h generalizing q with
  | nil s =>
    cases hSteps with
    | nil => exact .inl rfl
    | cons hst _ => exact (S.terminal a s obs hEnd _ hst).elim
  | cons hab huniq _ ih =>
    cases hSteps with
    | nil => exact .inr ⟨_, hab⟩
    | cons hst hrest =>
      rw [huniq _ hst] at hrest
      exact ih hEnd hrest

theorem DetChain.noDiverge {A E : Type} {S : Semantics A E} {a : A}
    {q0 qEnd : S.State} {obs : ConcreteSpec.Transition.Observation}
    (hInit : ∀ q, S.initial a q → q = q0)
    (h : DetChain (S.step a) q0 qEnd) (hEnd : S.result a qEnd obs) :
    ¬ ∃ run, S.diverges a run := by
  rintro ⟨run, h0, hstep⟩
  have hfollow : ∀ {p r : S.State}, DetChain (S.step a) p r →
      ∀ k, run k = p → ∃ n, run n = r := by
    intro p r hc
    induction hc with
    | nil _ => intro k hk; exact ⟨k, hk⟩
    | cons _ huniq _ ih =>
      intro k hk
      have hnext : run (k + 1) = _ := huniq _ (hk ▸ hstep k)
      exact ih (k + 1) hnext
  obtain ⟨n, hn⟩ := hfollow h 0 (hInit (run 0) h0)
  exact S.terminal a qEnd obs hEnd (run (n + 1)) (hn ▸ hstep n)

theorem DetChain.safe {A E : Type} {S : Semantics A E} {a : A}
    {q0 qEnd : S.State} {obs : ConcreteSpec.Transition.Observation}
    (hInit : ∀ q, S.initial a q → q = q0)
    (h : DetChain (S.step a) q0 qEnd) (hEnd : S.result a qEnd obs) :
    ProgramSafe S a := by
  intro q hstuck
  obtain ⟨start, hs, hsteps⟩ := hstuck.1
  rw [hInit start hs] at hsteps
  rcases h.progress hEnd hsteps with rfl | ⟨q', hst⟩
  · exact hstuck.2.2 obs hEnd
  · exact hstuck.2.1 q' hst

theorem DetChain.observes_iff {A E : Type} {S : Semantics A E} {a : A}
    {q0 qEnd : S.State} {obs : ConcreteSpec.Transition.Observation}
    (hInit : S.initial a q0) (hInitUniq : ∀ q, S.initial a q → q = q0)
    (h : DetChain (S.step a) q0 qEnd)
    (hEnd : ∀ o, S.result a qEnd o ↔ o = obs) :
    ∀ o, S.observes a o ↔ o = obs := by
  intro o
  constructor
  · rintro ⟨q, ⟨start, hs, hsteps⟩, hres⟩
    rw [hInitUniq start hs] at hsteps
    rcases h.progress ((hEnd obs).mpr rfl) hsteps with rfl | ⟨q', hst⟩
    · exact (hEnd o).mp hres
    · exact (S.terminal a q o hres q' hst).elim
  · rintro rfl
    exact ⟨qEnd, ⟨q0, hInit, h.toSteps⟩, (hEnd o).mpr rfl⟩

theorem DetChain.refines {A B E : Type} {S : Semantics A E} {T : Semantics B E}
    {a : A} {b : B} {pEnd : S.State} {q0 qEnd : T.State} {obs : ConcreteSpec.Transition.Observation}
    (hpFin : S.finite a pEnd) (hpRes : S.result a pEnd obs)
    (hqInitUniq : ∀ q, T.initial b q → q = q0)
    (hqChain : DetChain (T.step b) q0 qEnd)
    (hqEnd : ∀ o, T.result b qEnd o ↔ o = obs)
    (hTrace : S.trace a pEnd = T.trace b qEnd) :
    BehaviorRefinement S T S.result T.result a b := by
  intro _
  refine ⟨?_, ?_, hqChain.safe hqInitUniq ((hqEnd obs).mpr rfl)⟩
  · intro q o ⟨start, hs, hsteps⟩ hres
    rw [hqInitUniq start hs] at hsteps
    rcases hqChain.progress ((hqEnd obs).mpr rfl) hsteps with rfl | ⟨q', hst⟩
    · have ho := (hqEnd o).mp hres
      subst ho
      exact ⟨pEnd, hpFin, hpRes, hTrace⟩
    · exact (T.terminal b q o hres q' hst).elim
  · intro run hdiv
    exact (hqChain.noDiverge hqInitUniq ((hqEnd obs).mpr rfl) ⟨run, hdiv⟩).elim

theorem DetChain.rejects_refinement {A B E : Type} {S : Semantics A E} {T : Semantics B E}
    {a : A} {b : B} {p0 pEnd : S.State} {obsS obsT : ConcreteSpec.Transition.Observation}
    (hpInit : S.initial a p0) (hpInitUniq : ∀ p, S.initial a p → p = p0)
    (hpChain : DetChain (S.step a) p0 pEnd)
    (hpEnd : ∀ o, S.result a pEnd o ↔ o = obsS)
    (hqObs : T.observes b obsT) (hne : obsT ≠ obsS) :
    ¬ BehaviorRefinement S T S.result T.result a b := by
  intro href
  obtain ⟨q, hqFin, hqRes⟩ := hqObs
  obtain ⟨p, hpFin, hpRes, _⟩ :=
    (href (hpChain.safe hpInitUniq ((hpEnd obsS).mpr rfl))).1 q obsT hqFin hqRes
  have heq := (hpChain.observes_iff hpInit hpInitUniq hpEnd obsT).mp ⟨p, hpFin, hpRes⟩
  exact hne heq

end StageInterfaceControls
