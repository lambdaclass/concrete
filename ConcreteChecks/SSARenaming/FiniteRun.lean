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

end ConcreteChecks.SSARenaming
