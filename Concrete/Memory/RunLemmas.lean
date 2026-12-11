import Concrete.Interfaces.Contracts

/-! # Generic run lemmas

Generic over a `Semantics`: reachability (`finite`) is preserved by steps and runs, every state of
a diverging run is reachable, and the traces along a diverging run grow. The one owner of these
lemmas for every stage's refinement proof. -/

namespace Concrete.Memory

open ConcreteSpec.Transition (Steps Semantics TracePrefix)

theorem finite_invariant {A E : Type} (sem : Semantics A E) (program : A) (P : sem.State → Prop)
    (initial : ∀ q, sem.initial program q → P q)
    (advance : ∀ p q, P p → sem.step program p q → P q) {q} (finite : sem.finite program q) : P q := by
  obtain ⟨start, atStart, path⟩ := finite
  have follow {p q} (steps : Steps (sem.step program) p q) (h : P p) : P q := by
    induction steps with
    | nil => exact h
    | cons tick _ ih => exact ih (advance _ _ h tick)
  exact follow path (initial _ atStart)

theorem finite_next {A E : Type} {s : Semantics A E} {a : A} {p q : s.State}
    (reached : s.finite a p) (tick : s.step a p q) : s.finite a q := by
  obtain ⟨start, atEntry, path⟩ := reached
  refine ⟨start, atEntry, ?_⟩
  clear atEntry
  induction path with
  | nil => exact .cons tick (.nil _)
  | cons h _ ih => exact .cons h (ih tick)

theorem run_finite {A E : Type} {s : Semantics A E} {a : A} {run}
    (infinite : s.diverges a run) (i : Nat) : s.finite a (run i) := by
  induction i with
  | zero => exact ⟨_, infinite.1, .nil _⟩
  | succ i ih => exact finite_next ih (infinite.2 i)

theorem tracePrefix_trans {α : Type} {xs ys zs : List α}
    (a : TracePrefix xs ys) (b : TracePrefix ys zs) : TracePrefix xs zs := by
  obtain ⟨left, rfl⟩ := a
  obtain ⟨right, rfl⟩ := b
  exact ⟨left ++ right, (List.append_assoc ..).symm⟩

theorem run_trace_mono {A E : Type} {s : Semantics A E} {a : A} {run}
    (infinite : s.diverges a run) {i j : Nat} (order : i ≤ j) :
    TracePrefix (s.trace a (run i)) (s.trace a (run j)) := by
  induction order with
  | refl => exact ⟨[], List.append_nil _⟩
  | step _ ih => exact tracePrefix_trans ih (s.traceGrows _ _ _ (infinite.2 _))

end Concrete.Memory
