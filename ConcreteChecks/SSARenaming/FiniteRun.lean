import Concrete.Memory.RunLemmas

namespace ConcreteChecks.SSARenaming

open Concrete.Contracts Concrete.Interfaces

/-- A finite path with a proof of every outgoing step at its running states.
This covers target progress, all possible terminal runs and absence of divergence. -/
inductive ClosedRun {A E : Type} (sem : Semantics A E) (a : A) :
    sem.State → sem.State → Concrete.Contracts.Observation → Prop where
  | finish {q o} : sem.result a q o → ClosedRun sem a q q o
  | next {q q' last o} :
      sem.step a q q' → (∀ n, sem.step a q n → n = q') →
      ClosedRun sem a q' last o → ClosedRun sem a q last o

private theorem ClosedRun.reachable {A E : Type} {sem : Semantics A E} {a : A}
    {q last n : sem.State} {o} (run : ClosedRun sem a q last o) (steps : Steps (sem.step a) q n) :
    (n = last ∧ sem.result a n o) ∨
      (∃ after, sem.step a n after) := by
  induction run with
  | finish result =>
    cases steps with
    | nil => exact .inl ⟨rfl, result⟩
    | cons tick => exact (sem.terminal a _ _ result _ tick).elim
  | next tick onlyLast rest ih =>
    cases steps with
    | nil => exact .inr ⟨_, tick⟩
    | cons first tail =>
      cases onlyLast _ first
      exact ih tail

private theorem ClosedRun.noInfinite {A E : Type} {sem : Semantics A E} {a : A}
    {q last : sem.State} {o} (path : ClosedRun sem a q last o) :
    ∀ run : Nat → sem.State, run 0 = q → (∀ i, sem.step a (run i) (run (i + 1))) → False := by
  induction path with
  | finish result =>
    intro run atStart step
    exact sem.terminal a _ _ result _ (atStart ▸ step 0)
  | next tick onlyNext rest ih =>
    intro run atStart step
    exact ih (fun i => run (i + 1)) (onlyNext _ (atStart ▸ step 0)) fun i => step (i + 1)

/-- Every target observation is the witnessed result. The source run gives
the corresponding reachable result and trace. -/
theorem ClosedRun.refines {A B E : Type} {src : Semantics A E} {tgt : Semantics B E}
    {a : A} {b : B} {p : src.State} {q last : tgt.State} {o}
    (initial : ∀ start, tgt.initial b start → start = q)
    (targetRun : ClosedRun tgt b q last o)
    (sourceResult : src.finite a p ∧ src.result a p o)
    (observable : ∀ final observed, tgt.result b last final → tgt.result b last observed → final = observed)
    (trace : src.trace a p = tgt.trace b last) :
    BehaviorRefinement src tgt src.result tgt.result a b := by
  intro _
  refine ⟨?_, ?_, ?_⟩
  · intro state result reached observed
    obtain ⟨start, atStart, steps⟩ := reached
    cases initial start atStart
    rcases targetRun.reachable steps with ⟨rfl, atEnd⟩ | ⟨after, tick⟩
    · cases observable _ _ atEnd observed
      exact ⟨p, sourceResult.1, sourceResult.2, trace⟩
    · exact (tgt.terminal b state result observed after tick).elim
  · intro run diverges
    exact (targetRun.noInfinite run (initial _ diverges.1) diverges.2).elim
  · rintro state ⟨⟨start, atStart, steps⟩, noStep, noResult⟩
    cases initial start atStart
    rcases targetRun.reachable steps with ⟨_, result⟩ | ⟨after, tick⟩
    · exact noResult _ result
    · exact noStep after tick

/-- A finite simulation can allow nondeterministic placements and stuttering
without choosing one run. The remaining target depth is part of the relation. -/
structure FiniteSimulation {A B E : Type} (s : Semantics A E) (t : Semantics B E) (a : A) (b : B) where
  related : Nat → s.State → t.State → Prop
  initial : ∀ q, t.initial b q → ∃ depth p, s.initial a p ∧ related depth p q
  advance : ∀ {depth p q q'}, related depth p q → t.step b q q' →
    ∃ nextDepth p', nextDepth < depth ∧ (p = p' ∨ s.step a p p') ∧ related nextDepth p' q'
  result : ∀ {depth p q o}, related depth p q → t.result b q o →
    s.result a p o ∧ s.trace a p = t.trace b q
  progress : ∀ {depth p q}, s.finite a p → related depth p q →
    (∃ o, t.result b q o) ∨ ∃ q', t.step b q q'

theorem FiniteSimulation.refines {A B E : Type} {s : Semantics A E} {t : Semantics B E} {a : A} {b : B}
    (sim : ProgramSafe s a → FiniteSimulation s t a b) :
    BehaviorRefinement s t s.result t.result a b := by
  intro safe
  let v := sim safe
  have finite : ∀ q, t.finite b q → ∃ depth p, s.finite a p ∧ v.related depth p q := by
    apply Concrete.Memory.finite_invariant
    · intro q start
      obtain ⟨d, p, initial, r⟩ := v.initial q start
      exact ⟨d, p, ⟨p, initial, .nil p⟩, r⟩
    · rintro q q' ⟨depth, p, reached, r⟩ step
      obtain ⟨nextDepth, p', _, eq | moved, next⟩ := v.advance r step
      · exact ⟨nextDepth, p', eq ▸ reached, next⟩
      · exact ⟨nextDepth, p', Concrete.Memory.finite_next reached moved, next⟩
  refine ⟨?_, ?_, ?_⟩
  · intro q o reach result
    obtain ⟨_, p, reached, r⟩ := finite q reach
    exact ⟨p, reached, v.result r result⟩
  · intro run inf
    exfalso
    have ends : ∀ depth i p, v.related depth p (run i) → False := by
      intro depth
      induction depth using Nat.strongRecOn with
      | ind depth ih =>
        intro i p r
        obtain ⟨nextDepth, p', smaller, _, next⟩ := v.advance r (inf.2 i)
        exact ih nextDepth smaller (i + 1) p' next
    obtain ⟨depth, p, _, r⟩ := v.initial _ inf.1
    exact ends depth 0 p r
  · rintro q ⟨reaches, noStep, noResult⟩
    obtain ⟨_, p, reached, r⟩ := finite q reaches
    rcases v.progress reached r with ⟨o, result⟩ | ⟨q', step⟩
    · exact noResult o result
    · exact noStep q' step

end ConcreteChecks.SSARenaming
