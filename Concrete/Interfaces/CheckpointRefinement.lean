import Concrete.Interfaces.Contracts

/-! # From a checkpoint simulation to behavior refinement

Generic over the two semantics: the stage-specific work is a `CheckpointSimulation`, trace
agreement at related running states and target progress at related states. Termination comes
from `targetFinish`, divergence from `targetAdvance` and the well-founded `rank`, and target
safety from progress. The reachability and trace lemmas here are the one owner for every stage. -/

namespace Concrete.Interfaces

open Concrete.Contracts (Steps Semantics TracePrefix SameInfiniteTrace)

theorem steps_append {S : Type} {r : S → S → Prop} {a b c : S}
    (left : Steps r a b) (right : Steps r b c) : Steps r a c := by
  induction left with
  | nil => exact right
  | cons h _ ih => exact .cons h (ih right)

theorem steps_weaken {S : Type} {r r' : S → S → Prop} (f : ∀ x y, r x y → r' x y) {a b : S}
    (path : Steps r a b) : Steps r' a b := by
  induction path with
  | nil => exact .nil _
  | cons h _ ih => exact .cons (f _ _ h) ih

/-- A run that starts with a step splits at its last step. -/
theorem steps_last {S : Type} {r : S → S → Prop} {a b c : S} (first : r a b) (rest : Steps r b c) :
    ∃ x, Steps r a x ∧ r x c := by
  induction rest generalizing a with
  | nil => exact ⟨a, .nil _, first⟩
  | cons h _ ih =>
    obtain ⟨x, path, last⟩ := ih h
    exact ⟨x, .cons first path, last⟩

theorem finite_invariant {A E : Type} (sem : Semantics A E) (program : A) (P : sem.State → Prop)
    (initial : ∀ q, sem.initial program q → P q)
    (advance : ∀ p q, P p → sem.step program p q → P q) {q} (finite : sem.finite program q) : P q := by
  obtain ⟨start, atStart, path⟩ := finite
  have follow {p q} (steps : Steps (sem.step program) p q) (h : P p) : P q := by
    induction steps with
    | nil => exact h
    | cons tick _ ih => exact ih (advance _ _ h tick)
  exact follow path (initial _ atStart)

theorem finite_steps {A E : Type} {s : Semantics A E} {a : A} {p q : s.State}
    (reached : s.finite a p) (path : Steps (s.step a) p q) : s.finite a q :=
  let ⟨start, atEntry, history⟩ := reached
  ⟨start, atEntry, steps_append history path⟩

theorem finite_next {A E : Type} {s : Semantics A E} {a : A} {p q : s.State}
    (reached : s.finite a p) (tick : s.step a p q) : s.finite a q :=
  finite_steps reached (.cons tick (.nil _))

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

/-- Steps counted by length, so that a committed source path can be consumed one step at a time. -/
private inductive StepsN {S : Type} (r : S → S → Prop) : Nat → S → S → Prop where
  | nil (s : S) : StepsN r 0 s s
  | cons {n : Nat} {a b c : S} : r a b → StepsN r n b c → StepsN r (n + 1) a c

private theorem StepsN.of_steps {S : Type} {r : S → S → Prop} {a b : S} (path : Steps r a b) :
    ∃ n, StepsN r n a b := by
  induction path with
  | nil => exact ⟨0, .nil _⟩
  | cons h _ ih =>
    obtain ⟨n, rest⟩ := ih
    exact ⟨n + 1, .cons h rest⟩

section
variable {A B E O : Type} {s : Semantics A E} {t : Semantics B E}
  {sourceResult : A → s.State → O → Prop} {targetResult : B → t.State → O → Prop} {a : A} {b : B}

/-- Every reachable target state is related to some reachable source state. -/
theorem CheckpointSimulation.reached
    (sim : CheckpointSimulation s t sourceResult targetResult a b) {q : t.State}
    (finite : t.finite b q) : ∃ p, s.finite a p ∧ sim.related p q := by
  obtain ⟨start, initial, path⟩ := finite
  obtain ⟨p0, hp0, hr0⟩ := sim.targetInitial start initial
  have follow : ∀ {x y}, Steps (t.step b) x y → t.finite b x →
      ∀ p, s.finite a p → sim.related p x → ∃ p', s.finite a p' ∧ sim.related p' y := by
    intro x y steps
    induction steps with
    | nil => exact fun _ p hp hr => ⟨p, hp, hr⟩
    | cons tick _ ih =>
      intro hx p hp hr
      rcases sim.targetAdvance p _ _ hp hx hr tick with
        ⟨before, after, hOld, hStep, hRel⟩ | ⟨hRel, _⟩
      · have hBefore : s.finite a before := finite_steps hp (steps_weaken (fun _ _ h => h.1) hOld)
        exact ih (finite_next hx tick) after (finite_next hBefore hStep) hRel
      · exact ih (finite_next hx tick) p hp hRel
  exact follow path ⟨start, initial, .nil _⟩ p0 ⟨p0, hp0, .nil _⟩ hr0

/-- A source state related to the target run at `time`, together with the source path that
`targetAdvance` committed to at that time: `left` steps related to `run time`, then one step to a
state related to `run (time + 1)`. The path is kept because `targetAdvance` is re-chosen at every
use and could otherwise stall the source forever. -/
private structure Pending (sim : CheckpointSimulation s t sourceResult targetResult a b)
    (run : Nat → t.State) where
  time : Nat
  logical : s.State
  finite : s.finite a logical
  related : sim.related logical (run time)
  left : Nat
  commit : ∃ before after,
    StepsN (fun x y => s.step a x y ∧ sim.related y (run time)) left logical before ∧
    s.step a before after ∧ sim.related after (run (time + 1))

/-- Source divergence from target divergence. The rank bounds the target steps the source may
skip; each source step of the matching run is related to the target at some time, and those times
are unbounded. -/
theorem CheckpointSimulation.divergence
    (sim : CheckpointSimulation s t sourceResult targetResult a b)
    (trace : ∀ p q p' q', s.finite a p → t.finite b q → sim.related p q →
      s.step a p p' → t.step b q q' → s.trace a p = t.trace b q)
    {run} (infinite : t.diverges b run) :
    ∃ matching, s.diverges a matching ∧ SameInfiniteTrace
      (fun i => s.trace a (matching i)) (fun i => t.trace b (run i)) := by
  let Point := Pending sim run
  have seek : ∀ time p, s.finite a p → sim.related p (run time) →
      ∃ c : Point, c.logical = p ∧ time ≤ c.time := by
    intro time p hp
    generalize rankEq : sim.rank p (run time) = n
    induction n using Nat.strongRecOn generalizing time with
    | ind n ih =>
      intro hr
      rcases sim.targetAdvance p _ _ hp (run_finite infinite time) hr (infinite.2 time) with
        ⟨before, after, hOld, hStep, hRel⟩ | ⟨hRel, lower⟩
      · obtain ⟨k, path⟩ := StepsN.of_steps hOld
        exact ⟨⟨time, p, hp, hr, k, before, after, path, hStep, hRel⟩, rfl, Nat.le_refl _⟩
      · obtain ⟨c, hc, le⟩ := ih _ (rankEq ▸ lower) (time + 1) rfl hRel
        exact ⟨c, hc, Nat.le_of_succ_le le⟩
  have advance : ∀ c : Point, ∃ c' : Point, s.step a c.logical c'.logical ∧
      (c.time < c'.time ∨ (c'.time = c.time ∧ c'.left < c.left)) := by
    rintro ⟨time, logical, hp, hr, left, before, after, path, hStep, hRel⟩
    cases path with
    | nil =>
      obtain ⟨c', hc, le⟩ := seek (time + 1) after (finite_next hp hStep) hRel
      exact ⟨c', hc ▸ hStep, .inl le⟩
    | @cons k _ y _ first rest =>
      exact ⟨⟨time, y, finite_next hp first.1, first.2, k, before, after, rest, hStep, hRel⟩,
        first.1, .inr ⟨rfl, Nat.lt_succ_self _⟩⟩
  obtain ⟨p, initial, related⟩ := sim.targetInitial _ infinite.1
  obtain ⟨start, startEq, _⟩ := seek 0 p ⟨p, initial, .nil _⟩ related
  let points : Nat → Point := Nat.rec start (fun _ c => (advance c).choose)
  have moves (i : Nat) : s.step a (points i).logical (points (i + 1)).logical ∧
      ((points i).time < (points (i + 1)).time ∨
        ((points (i + 1)).time = (points i).time ∧ (points (i + 1)).left < (points i).left)) :=
    (advance (points i)).choose_spec
  have later : ∀ n i, (points i).left = n → ∃ j, (points i).time < (points j).time := by
    intro n
    induction n using Nat.strongRecOn with
    | ind n ih =>
      intro i hn
      rcases (moves i).2 with lt | ⟨same, fewer⟩
      · exact ⟨i + 1, lt⟩
      · obtain ⟨j, lt⟩ := ih _ (hn ▸ fewer) (i + 1) rfl
        exact ⟨j, same ▸ lt⟩
  have cofinal : ∀ time, ∃ i, time ≤ (points i).time := by
    intro time
    induction time with
    | zero => exact ⟨0, Nat.zero_le _⟩
    | succ time ih =>
      obtain ⟨i, le⟩ := ih
      obtain ⟨j, lt⟩ := later _ i rfl
      exact ⟨j, Nat.lt_of_le_of_lt le lt⟩
  have traces (i : Nat) : s.trace a (points i).logical = t.trace b (run (points i).time) :=
    trace _ _ _ _ (points i).finite (run_finite infinite _) (points i).related (moves i).1
      (infinite.2 _)
  refine ⟨fun i => (points i).logical, ⟨?_, fun i => (moves i).1⟩, ?_⟩
  · change s.initial a start.logical
    rw [startEq]
    exact initial
  · intro events
    constructor
    · rintro ⟨i, h⟩
      exact ⟨(points i).time, by simpa only [← traces i] using h⟩
    · rintro ⟨j, h⟩
      obtain ⟨i, le⟩ := cofinal j
      exact ⟨i, by simpa only [traces i] using tracePrefix_trans h (run_trace_mono infinite le)⟩

/-- **Termination from a checkpoint simulation**: a reachable target result is matched by a reachable
source result with the same trace (`reached`, then `targetFinish`). Constructive. -/
theorem CheckpointSimulation.termination
    (sim : CheckpointSimulation s t sourceResult targetResult a b) :
    ∀ q o, t.finite b q → targetResult b q o →
      ∃ p, s.finite a p ∧ sourceResult a p o ∧ s.trace a p = t.trace b q := by
  intro q o finite outcome
  obtain ⟨p, hp, r⟩ := sim.reached finite
  obtain ⟨p', path, result, sameTrace⟩ := sim.targetFinish p q o hp finite r outcome
  exact ⟨p', finite_steps hp (steps_weaken (fun _ _ h => h.1) path), result, sameTrace⟩

/-- **Target safety from a checkpoint simulation**: every reachable target state is related to a
reachable source state (`reached`), where the stage's progress says it steps or has a result.
Constructive. -/
theorem CheckpointSimulation.targetSafe
    (sim : CheckpointSimulation s t sourceResult targetResult a b)
    (progress : ∀ p q, s.finite a p → t.finite b q → sim.related p q →
      (∃ o, t.result b q o) ∨ ∃ q', t.step b q q') :
    ProgramSafe t b := by
  intro q stuck
  obtain ⟨p, hp, r⟩ := sim.reached stuck.1
  rcases progress p q hp stuck.1 r with ⟨o, outcome⟩ | ⟨q', tick⟩
  · exact stuck.2.2 o outcome
  · exact stuck.2.1 q' tick

/-- **Behavior refinement from a checkpoint simulation.** The stage supplies trace agreement at
related states that both step, and progress of the target at related states; source safety is not
used here because the stage uses it to build `sim`. -/
theorem CheckpointSimulation.toBehaviorRefinement
    (sim : CheckpointSimulation s t sourceResult targetResult a b)
    (trace : ∀ p q p' q', s.finite a p → t.finite b q → sim.related p q →
      s.step a p p' → t.step b q q' → s.trace a p = t.trace b q)
    (progress : ∀ p q, s.finite a p → t.finite b q → sim.related p q →
      (∃ o, t.result b q o) ∨ ∃ q', t.step b q q') :
    BehaviorRefinement s t sourceResult targetResult a b :=
  fun _ => ⟨sim.termination, fun _ run => sim.divergence trace run, sim.targetSafe progress⟩

end

end Concrete.Interfaces
