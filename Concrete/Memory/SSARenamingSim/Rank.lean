import Concrete.Memory.RunLemmas

namespace Concrete.Memory.SSARenaming

open Concrete.Contracts (Semantics Steps SameInfiniteTrace)
open Concrete.Interfaces
open Concrete.Memory (finite_next run_finite run_trace_mono tracePrefix_trans)

/-- One scheduling decision for an actual target tick. A source-only
decision keeps the same pending tick. Each side has a rank for steps
that leave the other side in place. -/
inductive SimStep {P Q : Type}
    (source : P → P → Prop) (related : P → Q → Prop)
    (sourceRank targetRank : P → Q → Nat) (p : P) (q next : Q) : Prop
  | paired (p' : P) (tick : source p p') (point : related p' next)
  | sourceOnly (p' : P) (tick : source p p') (point : related p' q)
      (decreases : sourceRank p' q < sourceRank p q)
  | targetOnly (point : related p next) (decreases : targetRank p next < targetRank p q)

/-- Local simulation obligations for two programs. Source-only steps expose
the source instruction boundary paired with the next actual target tick. -/
structure ProgRel {A B E : Type} (source : Semantics A E) (target : Semantics B E)
    (memory : A) (ssa : B) where
  related : source.State → target.State → Prop
  sourceRank : source.State → target.State → Nat
  targetRank : source.State → target.State → Nat
  initial : ∀ q, target.initial ssa q → ∃ p, source.initial memory p ∧ related p q
  step : ∀ p q next, source.finite memory p → target.finite ssa q →
    related p q → target.step ssa q next →
    SimStep (source.step memory) related sourceRank targetRank p q next
  finish : ∀ p q o, source.finite memory p → target.finite ssa q → related p q →
    target.result ssa q o → ∃ p', Steps (source.step memory) p p' ∧
      source.result memory p' o ∧ source.trace memory p' = target.trace ssa q
  progress : ∀ p q, source.finite memory p → target.finite ssa q → related p q →
    (∃ next, target.step ssa q next) ∨ (∃ o, target.result ssa q o)
  runningTrace : ∀ p q p' q', source.finite memory p → target.finite ssa q →
    related p q → source.step memory p p' → target.step ssa q q' →
    source.trace memory p = target.trace ssa q

/-- A scheduling decision that charges target stuttering to the current
phase's remaining ticks. The global relation can contain several phases at
the same pair of states. -/
inductive PhaseStep {P Q : Type}
    (source : P → P → Prop) (related : Nat → P → Q → Prop) (sourceRank : P → Q → Nat)
    (p : P) (q : Q) (ticks : Nat) (next : Q) : Prop
  | paired {after : P} {rest : Nat} (step : source p after) (point : related rest after next)
  | sourceOnly {after : P} {rest : Nat} (step : source p after) (point : related rest after q)
      (decreases : sourceRank after q < sourceRank p q)
  | targetOnly {rest : Nat} (point : related rest p next) (decreases : rest < ticks)

private theorem existsLeast {property : Nat → Prop} (existsWitness : ∃ n, property n) :
    ∃ n, property n ∧ ∀ m, property m → n ≤ m := by
  classical
  obtain ⟨witness, holds⟩ := existsWitness
  induction witness using Nat.strongRecOn with
  | ind n ih =>
    by_cases smaller : ∃ m, m < n ∧ property m
    · obtain ⟨m, less, valid⟩ := smaller
      exact ih m less valid
    · exact ⟨n, holds, fun m valid => Nat.le_of_not_gt fun less => smaller ⟨m, less, valid⟩⟩

private noncomputable def phaseRank {P Q : Type} (related : Nat → P → Q → Prop) (p : P) (q : Q) : Nat := by
  classical
  exact if h : ∃ n, related n p q then (existsLeast h).choose else 0

private theorem phaseRank_spec {P Q : Type} {related : Nat → P → Q → Prop} {p : P} {q : Q}
    (h : ∃ n, related n p q) :
    related (phaseRank related p q) p q ∧ ∀ m, related m p q → phaseRank related p q ≤ m := by
  simp only [phaseRank, dite_eq_left h]
  exact (existsLeast h).choose_spec

/-- Assemble a ranked simulation from local phases. At each pair of states
the smallest valid remaining interval is sufficient, even if its phase is
not unique. -/
noncomputable def ProgRel.ofPhases {A B E : Type} {source : Semantics A E} {target : Semantics B E}
    {memory ssa} (phase : Nat → source.State → target.State → Prop)
    (sourceRank : source.State → target.State → Nat)
    (initial : ∀ q, target.initial ssa q → ∃ p ticks, source.initial memory p ∧ phase ticks p q)
    (step : ∀ p q next ticks, source.finite memory p → target.finite ssa q →
      phase ticks p q → target.step ssa q next → PhaseStep (source.step memory) phase sourceRank p q ticks next)
    (finish : ∀ p q o ticks, source.finite memory p → target.finite ssa q → phase ticks p q →
      target.result ssa q o → ∃ p', Steps (source.step memory) p p' ∧
        source.result memory p' o ∧ source.trace memory p' = target.trace ssa q)
    (progress : ∀ p q ticks, source.finite memory p → target.finite ssa q → phase ticks p q →
      (∃ next, target.step ssa q next) ∨ (∃ o, target.result ssa q o))
    (trace : ∀ p q p' q' ticks, source.finite memory p → target.finite ssa q →
      phase ticks p q → source.step memory p p' → target.step ssa q q' →
      source.trace memory p = target.trace ssa q) :
    ProgRel source target memory ssa where
  related p q := ∃ ticks, phase ticks p q
  sourceRank := sourceRank
  targetRank := phaseRank phase
  initial q atEntry := by
    obtain ⟨p, ticks, sourceEntry, point⟩ := initial q atEntry
    exact ⟨p, sourceEntry, ticks, point⟩
  step p q next reachedP reachedQ point actual := by
    have ranked := (phaseRank_spec point).1
    cases step p q next _ reachedP reachedQ ranked actual with
    | paired tick after => exact .paired _ tick ⟨_, after⟩
    | sourceOnly tick after lower => exact .sourceOnly _ tick ⟨_, after⟩ lower
    | targetOnly after lower =>
      exact .targetOnly ⟨_, after⟩ (Nat.lt_of_le_of_lt ((phaseRank_spec ⟨_, after⟩).2 _ after) lower)
  finish p q o reachedP reachedQ point result := by
    obtain ⟨ticks, point⟩ := point
    exact finish p q o ticks reachedP reachedQ point result
  progress p q reachedP reachedQ point := by
    obtain ⟨ticks, point⟩ := point
    exact progress p q ticks reachedP reachedQ point
  runningTrace p q p' q' reachedP reachedQ point pTick qTick := by
    obtain ⟨ticks, point⟩ := point
    exact trace p q p' q' ticks reachedP reachedQ point pTick qTick

/-- A finite schedule up to the next paired step or a hosted result.
Prefix ticks hold the opposite state fixed. The final paired tick may have
several outcomes, each with its own matched successor. -/
inductive PhasePlan {A B E : Type} (source : Semantics A E) (target : Semantics B E)
    (memory : A) (ssa : B) (boundary : source.State → target.State → Prop)
    (sourceRank : source.State → target.State → Nat) :
    Nat → source.State → target.State → Prop where
  | paired {p q} (progress : ∃ actual, target.step ssa q actual)
      (matchStep : ∀ actual, target.step ssa q actual →
        ∃ next, source.step memory p next ∧ boundary next actual) :
      PhasePlan source target memory ssa boundary sourceRank 0 p q
  | result {p q observation} (sourceResult : source.result memory p observation)
      (targetResult : target.result ssa q observation) :
      PhasePlan source target memory ssa boundary sourceRank 0 p q
  | sourceOnly {n p p' q} (tick : source.step memory p p')
      (decreases : sourceRank p' q < sourceRank p q)
      (rest : PhasePlan source target memory ssa boundary sourceRank n p' q) :
      PhasePlan source target memory ssa boundary sourceRank n p q
  | targetOnly {n p q q'} (tick : target.step ssa q q')
      (only : ∀ actual, target.step ssa q actual → actual = q')
      (rest : PhasePlan source target memory ssa boundary sourceRank n p q') :
      PhasePlan source target memory ssa boundary sourceRank (n + 1) p q

private theorem PhasePlan.progress {A B E : Type} {source : Semantics A E} {target : Semantics B E}
    {memory ssa boundary sourceRank n p q}
    (plan : PhasePlan source target memory ssa boundary sourceRank n p q) :
    (∃ actual, target.step ssa q actual) ∨ (∃ o, target.result ssa q o) := by
  induction plan with
  | paired step _ => exact .inl step
  | result _ result => exact .inr ⟨_, result⟩
  | sourceOnly _ _ _ ih => exact ih
  | targetOnly step _ _ _ => exact .inl ⟨_, step⟩

private theorem PhasePlan.finish {A B E : Type} {source : Semantics A E} {target : Semantics B E}
    {memory ssa boundary sourceRank n p q observation}
    (plan : PhasePlan source target memory ssa boundary sourceRank n p q)
    (disjoint : ∀ q next o, target.step ssa q next → ¬ target.result ssa q o)
    (unique : ∀ q a b, target.result ssa q a → target.result ssa q b → a = b)
    (done : target.result ssa q observation) :
    ∃ last, Steps (source.step memory) p last ∧ source.result memory last observation ∧
      PhasePlan source target memory ssa boundary sourceRank 0 last q := by
  induction plan with
  | paired step _ =>
    obtain ⟨next, tick⟩ := step
    exact (disjoint _ next _ tick done).elim
  | result sourceResult targetResult =>
    exact ⟨_, .nil _, unique _ _ _ targetResult done ▸ sourceResult, .result sourceResult targetResult⟩
  | sourceOnly tick _ _ ih =>
    obtain ⟨last, path, result, terminal⟩ := ih done
    exact ⟨last, .cons tick path, result, terminal⟩
  | targetOnly tick _ _ _ => exact (disjoint _ _ _ tick done).elim

/-- Close the program simulation using the same finite plans at entry,
after an actual paired step, and for progress and termination. -/
noncomputable def ProgRel.ofPlans {A B E : Type} {source : Semantics A E} {target : Semantics B E}
    {memory ssa} (boundary : source.State → target.State → Prop)
    (sourceRank : source.State → target.State → Nat)
    (initial : ∀ q, target.initial ssa q → ∃ p, source.initial memory p ∧ boundary p q)
    (prepare : ∀ p q, source.finite memory p → target.finite ssa q → boundary p q →
      ∃ n, PhasePlan source target memory ssa boundary sourceRank n p q)
    (disjoint : ∀ q next o, target.step ssa q next → ¬ target.result ssa q o)
    (unique : ∀ q a b, target.result ssa q a → target.result ssa q b → a = b)
    (finishTrace : ∀ p q o, source.finite memory p → target.finite ssa q →
      PhasePlan source target memory ssa boundary sourceRank 0 p q →
      source.result memory p o → target.result ssa q o → source.trace memory p = target.trace ssa q)
    (runningTrace : ∀ p q p' q' n, source.finite memory p → target.finite ssa q →
      PhasePlan source target memory ssa boundary sourceRank n p q →
      source.step memory p p' → target.step ssa q q' → source.trace memory p = target.trace ssa q) :
    ProgRel source target memory ssa := by
  refine ProgRel.ofPhases (PhasePlan source target memory ssa boundary sourceRank) sourceRank
    ?_ ?_ ?_ (fun _ _ _ _ _ plan => plan.progress) (fun _ _ _ _ _ rp rq plan => runningTrace _ _ _ _ _ rp rq plan)
  · intro q targetEntry
    obtain ⟨p, sourceEntry, point⟩ := initial q targetEntry
    obtain ⟨n, plan⟩ := prepare p q ⟨p, sourceEntry, .nil _⟩ ⟨q, targetEntry, .nil _⟩ point
    exact ⟨p, n, sourceEntry, plan⟩
  · intro p q actual n rp rq plan tick
    cases plan with
    | paired _ reflect =>
      obtain ⟨next, sourceTick, point⟩ := reflect actual tick
      obtain ⟨_, rest⟩ := prepare next actual (finite_next rp sourceTick) (finite_next rq tick) point
      exact .paired sourceTick rest
    | result _ done => exact (disjoint _ _ _ tick done).elim
    | sourceOnly move less rest => exact .sourceOnly move rest less
    | targetOnly _ only rest => exact .targetOnly (only actual tick ▸ rest) (Nat.lt_succ_self _)
  · intro p q o _ rp rq plan observed
    obtain ⟨last, path, done, terminal⟩ := plan.finish disjoint unique observed
    have reached : source.finite memory last := by
      clear plan done terminal
      induction path with
      | nil => exact rp
      | cons tick _ ih => exact ih (finite_next rp tick)
    exact ⟨last, path, done, finishTrace _ _ _ reached rq terminal done observed⟩

theorem ProgRel.liftStep {A B E : Type} {source : Semantics A E} {target : Semantics B E}
    {memory ssa} (relation : ProgRel source target memory ssa)
    {p q next} (reachedP : source.finite memory p) (reachedQ : target.finite ssa q)
    (point : relation.related p q) (targetTick : target.step ssa q next) :
    (∃ before after,
      Steps (fun a b => source.step memory a b ∧ relation.related b q) p before ∧
      source.step memory before after ∧ relation.related after next) ∨
    (∃ after, Steps (fun a b => source.step memory a b ∧ relation.related b q) p after ∧
      relation.related after next ∧ relation.targetRank after next < relation.targetRank after q) := by
  generalize rankEq : relation.sourceRank p q = rank
  induction rank using Nat.strongRecOn generalizing p with
  | ind rank recurse =>
    cases relation.step _ _ _ reachedP reachedQ point targetTick with
    | paired after tick matched => exact .inl ⟨p, after, .nil _, tick, matched⟩
    | targetOnly matched lower => exact .inr ⟨p, .nil _, matched, lower⟩
    | sourceOnly mid tick matched lower =>
      rcases recurse _ (rankEq ▸ lower) (finite_next reachedP tick) matched rfl with
        ⟨before, after, lead, last, endPoint⟩ | ⟨after, lead, endPoint, smaller⟩
      · exact .inl ⟨before, after, .cons ⟨tick, matched⟩ lead, last, endPoint⟩
      · exact .inr ⟨after, .cons ⟨tick, matched⟩ lead, endPoint, smaller⟩

private theorem reachedAfter {A E : Type} {s : Semantics A E} {a p q}
    {advance : s.State → s.State → Prop} (reached : s.finite a p) (path : Steps advance p q)
    (sound : ∀ {before after}, advance before after → s.step a before after) :
    s.finite a q := by
  induction path with
  | nil => exact reached
  | cons tick _ ih => exact ih (finite_next reached (sound tick))

theorem ProgRel.reached {A B E : Type} {source : Semantics A E} {target : Semantics B E}
    {memory ssa} (relation : ProgRel source target memory ssa)
    {q} (reached : target.finite ssa q) :
    ∃ p, source.finite memory p ∧ relation.related p q := by
  obtain ⟨entry, initial, path⟩ := reached
  have follow {p q next} (path : Steps (target.step ssa) q next)
      (reached : target.finite ssa q) (reachedP : source.finite memory p)
      (point : relation.related p q) :
      ∃ p', source.finite memory p' ∧ relation.related p' next := by
    induction path generalizing p with
    | nil => exact ⟨p, reachedP, point⟩
    | cons tick _ ih =>
      rcases relation.liftStep reachedP reached point tick with
        ⟨before, after, lead, last, matched⟩ | ⟨after, lead, matched, _⟩
      · exact ih (finite_next reached tick) (finite_next (reachedAfter reachedP lead And.left) last) matched
      · exact ih (finite_next reached tick) (reachedAfter reachedP lead And.left) matched
  obtain ⟨p, atEntry, atTarget⟩ := relation.initial entry initial
  exact follow path ⟨entry, initial, .nil _⟩ ⟨p, atEntry, .nil _⟩ atTarget

private structure RunPoint {A B E : Type} {source : Semantics A E} {target : Semantics B E}
    {memory ssa} (relation : ProgRel source target memory ssa) (run : Nat → target.State) where
  time : Nat
  state : source.State
  reached : source.finite memory state
  related : relation.related state (run time)

private theorem ProgRel.nextRunPoint {A B E : Type} {source : Semantics A E} {target : Semantics B E}
    {memory ssa} (relation : ProgRel source target memory ssa) {run}
    (infinite : target.diverges ssa run) (current : RunPoint relation run) :
    ∃ next : RunPoint relation run, source.step memory current.state next.state ∧ current.time ≤ next.time ∧
      (current.time = next.time → relation.sourceRank next.state (run next.time) <
        relation.sourceRank current.state (run current.time)) := by
  generalize rankEq : relation.targetRank current.state (run current.time) = rank
  induction rank using Nat.strongRecOn generalizing current with
  | ind rank recurse =>
    cases relation.step _ _ _ current.reached (run_finite infinite current.time) current.related (infinite.2 current.time) with
    | paired state tick point =>
      exact ⟨⟨current.time + 1, state, finite_next current.reached tick, point⟩, tick, Nat.le_succ _,
        fun eq => (Nat.succ_ne_self _ eq.symm).elim⟩
    | sourceOnly state tick point lower =>
      exact ⟨⟨current.time, state, finite_next current.reached tick, point⟩, tick, Nat.le_refl _, fun _ => lower⟩
    | targetOnly point lower =>
      let later : RunPoint relation run := ⟨current.time + 1, current.state, current.reached, point⟩
      obtain ⟨next, tick, timeOrder, _⟩ := recurse _ (rankEq ▸ lower) later rfl
      have forward : current.time < next.time := Nat.lt_of_lt_of_le (Nat.lt_succ_self _) timeOrder
      exact ⟨next, tick, Nat.le_of_lt forward, fun eq => (Nat.ne_of_lt forward eq).elim⟩

theorem ProgRel.divergence {A B E : Type} {source : Semantics A E} {target : Semantics B E}
    {memory ssa} (relation : ProgRel source target memory ssa)
    {run} (infinite : target.diverges ssa run) :
    ∃ matching, source.diverges memory matching ∧ SameInfiniteTrace
      (fun i => source.trace memory (matching i)) (fun i => target.trace ssa (run i)) := by
  obtain ⟨start, initial, related⟩ := relation.initial _ infinite.1
  let first : RunPoint relation run := ⟨0, start, ⟨start, initial, .nil _⟩, related⟩
  let points : Nat → RunPoint relation run := Nat.rec first (fun _ point => (relation.nextRunPoint infinite point).choose)
  have advances (n : Nat) : source.step memory (points n).state (points (n + 1)).state ∧
      (points n).time ≤ (points (n + 1)).time ∧
      ((points n).time = (points (n + 1)).time →
        relation.sourceRank (points (n + 1)).state (run (points (n + 1)).time) <
          relation.sourceRank (points n).state (run (points n).time)) :=
    (relation.nextRunPoint infinite (points n)).choose_spec
  have later (n : Nat) : ∃ m, (points n).time < (points m).time := by
    generalize rankEq : relation.sourceRank (points n).state (run (points n).time) = rank
    induction rank using Nat.strongRecOn generalizing n with
    | ind rank recurse =>
      rcases Nat.eq_or_lt_of_le (advances n).2.1 with same | higher
      · obtain ⟨m, reached⟩ := recurse _ (rankEq ▸ (advances n).2.2 same) (n + 1) rfl
        exact ⟨m, same ▸ reached⟩
      · exact ⟨n + 1, higher⟩
  have cofinal (n : Nat) : ∃ m, n ≤ (points m).time := by
    induction n with
    | zero => exact ⟨0, Nat.zero_le _⟩
    | succ n ih =>
      obtain ⟨m, reached⟩ := ih
      obtain ⟨k, higher⟩ := later m
      exact ⟨k, Nat.lt_of_le_of_lt reached higher⟩
  have traces (n : Nat) : source.trace memory (points n).state = target.trace ssa (run (points n).time) :=
    relation.runningTrace _ _ _ _ (points n).reached (run_finite infinite _) (points n).related (advances n).1 (infinite.2 (points n).time)
  refine ⟨fun n => (points n).state, ⟨initial, fun n => (advances n).1⟩, ?_⟩
  intro events
  constructor
  · rintro ⟨n, before⟩
    refine ⟨(points n).time, ?_⟩
    change Concrete.Contracts.TracePrefix events (target.trace ssa (run (points n).time))
    exact traces n ▸ before
  · rintro ⟨n, before⟩
    obtain ⟨m, order⟩ := cofinal n
    refine ⟨m, ?_⟩
    change Concrete.Contracts.TracePrefix events (source.trace memory (points m).state)
    exact (traces m).symm ▸ tracePrefix_trans before (run_trace_mono infinite order)

/-- A ranked local proof gives finite result reflection, infinite trace
reflection, and target safety on the same registered programs. -/
theorem ProgRel.refines {A B E : Type} {source : Semantics A E} {target : Semantics B E}
    {memory ssa} (relation : ProgRel source target memory ssa) :
    BehaviorRefinement source target source.result target.result memory ssa := by
  intro _
  refine ⟨?_, fun _ => relation.divergence, ?_⟩
  · intro q o reached done
    obtain ⟨p, sourceReached, point⟩ := relation.reached reached
    obtain ⟨last, path, done, trace⟩ := relation.finish p q o sourceReached reached point done
    exact ⟨last, reachedAfter sourceReached path id, done, trace⟩
  · intro q stuck
    obtain ⟨p, reached, point⟩ := relation.reached stuck.1
    rcases relation.progress p q reached stuck.1 point with ⟨next, tick⟩ | ⟨o, done⟩
    · exact stuck.2.1 next tick
    · exact stuck.2.2 o done

end Concrete.Memory.SSARenaming
