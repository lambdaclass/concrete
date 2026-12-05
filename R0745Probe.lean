import Concrete.Admission
import Concrete.Parse
import Concrete.Interfaces.Contracts

open Concrete Concrete.Interfaces ConcreteSpec ConcreteSpec.StageInterface
open ConcreteSpec.StageGrammar
open ConcreteSpec.Core
set_option maxRecDepth 4096
set_option maxHeartbeats 1000000

private def bytes := "fn main() -> u8 { return 256; }".toUTF8
private def span (a b : Nat) : Surface0.Span := ⟨a, b, 1, a + 1, ⟨0⟩⟩
private def ast : Surface0.Program :=
  ⟨"main", span 3 7, [.ret (.integer 256 none (span 25 28)) (span 18 29)], span 30 31⟩
private def input : AdmissionInput (sliceLanguage slice0) :=
  .pending (Parse.sourceOfBytes bytes).project (.zero ast) rfl
private def core := (input.prepare .eligibility).toOption.get (by decide)

theorem boundary :
    Parse.parseBytes bytes = .ok ast ∧
    input.prepare .eligibility = .ok core ∧ Slice0Source.run ast = .ok 256 := by
  refine ⟨Parse.KernelEval.parseBytes_eq_ok_of_sparse ?_, rfl, rfl⟩
  decide +kernel

private abbrev m := core.machineProgram
private def next (q : ConcreteSpec.Core.Exec.Config m.machine) :=
  match ConcreteSpec.Core.Exec.step m.body q with
  | some (.next r) => r
  | _ => q

private abbrev S := CoreInput.Execution (language := sliceLanguage slice0)
private def state (q : ConcreteSpec.Core.Exec.Config m.machine) : S.State :=
  (⟨(m.ownership, m.declarations), q⟩, [])

private theorem edge {p q : ConcreteSpec.Core.Exec.Config m.machine}
    (tick : ConcreteSpec.Core.Exec.step m.body p = some (.next q))
    (before : S.trace core (state p) = []) (after : S.trace core (state q) = [])
    (unseen : ∀ o, ¬ S.result core (state p) o) :
    S.step core (state p) (state q) := by
  refine ⟨?_, ⟨p, q, .silent, rfl, rfl, .silent tick, rfl⟩, ?_⟩
  · exact Option.eq_none_iff_forall_ne_some.mpr unseen
  · change Concrete.Contracts.TracePrefix (S.trace core (state p)) (S.trace core (state q))
    rw [before, after]
    exact ⟨[], rfl⟩

set_option maxRecDepth 4096 in
theorem targetStuck : ¬ ProgramSafe S core := by
  let p := m.initial
  let q := next p
  let r := next q
  let s := next r
  have stop : ConcreteSpec.Core.Exec.step m.body s = none := rfl
  have finite : S.finite core (state s) :=
    ⟨state p, rfl, .cons (edge rfl rfl rfl (fun _ h => by cases h))
      (.cons (edge rfl rfl rfl (fun _ h => by cases h))
        (.cons (edge rfl rfl rfl (fun _ h => by cases h)) (.nil _)))⟩
  intro safe
  apply safe (state s)
  refine ⟨finite, ?_, fun _ h => by cases h⟩
  rintro _ ⟨_, ⟨a, b, label, ha, _, tick, _⟩, _⟩
  have eq : s = a := by
    change (⟨(m.ownership, m.declarations), s⟩ : (env : AList Var ConcreteSpec.Core.Own.Descriptor × Declarations) × ConcreteSpec.Core.Exec.Config ((sliceLanguage slice0).instrumented env.1 env.2)) = ⟨(m.ownership, m.declarations), a⟩ at ha
    cases ha
    rfl
  subst a
  cases tick with
  | silent h => rw [stop] at h; cases h
  | prim h => rw [stop] at h; cases h

theorem rejectedByCoreTyping : core.checkStatic.isOk = false := rfl

theorem noRefinementFromSafeSource
    {A : Type} (source : Concrete.Contracts.Semantics A (sliceLanguage slice0).operands.Event)
    (input : A) (safe : ProgramSafe source input) :
    ¬ BehaviorRefinement source S source.result S.result input core :=
  fun refines => targetStuck (refines safe).2.2

#print axioms boundary
#print axioms targetStuck
#print axioms rejectedByCoreTyping
#print axioms noRefinementFromSafeSource
