import Concrete.Memory.ReferenceSSA
import Concrete.Memory.ReferenceSSAResidualCoverage

namespace Concrete.Memory.ReferenceSSA

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

open SSARenamingCheck

private theorem buildSSAImage_of_result {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile}
    {result : Except StageFailure (Register.EarlySSA slice profile × Nat)}
    (ran : buildSSAWithWork memory = result) (ordinary : result ≠ .error promotionRefusal) :
    buildSSAImage memory = result := by
  unfold buildSSAWithWork at ran
  split at ran
  · exact ran
  · exact (ordinary ran.symm).elim

/-- The carrier of an accepted run is that of a run with its work. -/
theorem buildSSA_withWork {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ∃ remaining, buildSSAWithWork memory = .ok (ssa, remaining) := by
  unfold buildSSA at built
  cases ran : buildSSAWithWork memory with
  | error => rw [ran] at built; cases built
  | ok result =>
    rw [ran] at built
    cases built
    exact ⟨result.2, rfl⟩

theorem buildSSA_of_withWork {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} {remaining : Nat}
    (built : buildSSAWithWork memory = .ok (ssa, remaining)) : buildSSA memory = .ok ssa := by
  unfold buildSSA
  rw [built]
  rfl

/-- The lowerer determines the payload of any accepted producer run. This lets
a closed acceptance check use the Boolean verdict while payload observations
reduce only the lowerer. -/
theorem buildSSAImage_eq_candidate {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {functions}
    (lowered : Register.lowerFunctions memory.storage memory.functions = .ok functions)
    (accepted : (buildSSAImage memory).isOk = true) :
    Prod.fst <$> buildSSAImage memory = .ok (Register.candidate memory functions) := by
  unfold buildSSAImage at accepted ⊢
  cases policy : preflightResidualChecks memory with
  | error => simp [policy, bind, Except.bind, Except.isOk, Except.toBool] at accepted
  | ok =>
    cases lifetimes : preflightLifetimes memory with
    | error => simp [policy, lifetimes, bind, Except.bind, Except.isOk, Except.toBool] at accepted
    | ok =>
      let candidate := Register.candidate memory functions
      cases formed : Concrete.SSA.checkHandoff (language := EarlyLang slice) candidate with
      | false =>
        simp [candidate] at formed
        simp [policy, lifetimes, lowered, formed, Except.mapError, bind, Except.bind, throw,
          Except.isOk, Except.toBool] at accepted
      | true =>
        cases checked : checkProducerRenaming memory candidate rfl with
        | error =>
          simp [candidate] at formed checked
          simp [policy, lifetimes, lowered, formed, checked, Except.mapError, bind, Except.bind,
            Except.isOk, Except.toBool] at accepted
        | ok result =>
          simp [candidate] at formed checked
          simp [lowered, formed, checked, Except.mapError, bind, Except.bind,
            pure, Except.pure, Functor.map, Except.map]

theorem except_eq_ok_get {ε α : Type} (run : Except ε α)
    (accepted : run.toOption.isSome = true) :
    run = .ok (run.toOption.get accepted) := by
  cases run with
  | error => cases accepted
  | ok => rfl

theorem buildSSA_eq_candidate {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {functions}
    (lowered : Register.lowerFunctions memory.storage memory.functions = .ok functions)
    (accepted : (buildSSA memory).isOk = true) :
    buildSSA memory = .ok (Register.candidate memory functions) := by
  unfold buildSSA buildSSAWithWork at accepted ⊢
  split at accepted
  · rename_i copy
    rw [ite_eq_left copy]
    apply buildSSAImage_eq_candidate lowered
    cases image : buildSSAImage memory with
    | error => rw [image] at accepted; cases accepted
    | ok => rfl
  · cases accepted

/-- Successful production carries the result of the program renaming checker, whose remaining
budget is the work handed on. -/
private theorem buildSSAImage_result {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} {remaining : Nat}
    (built : buildSSAImage memory = .ok (ssa, remaining)) :
    ssa.WF (language := EarlyLang slice) ∧
      ∃ shared checked, checkProducerRenaming memory ssa shared = .ok (checked, remaining) := by
  unfold buildSSAImage at built
  cases pre : preflightResidualChecks memory with
  | error => simp [pre, bind, Except.bind] at built
  | ok =>
    cases lifetimes : preflightLifetimes memory with
    | error => simp [pre, lifetimes, bind, Except.bind] at built
    | ok =>
      cases lowered : Register.lowerFunctions memory.storage memory.functions with
      | error => simp [pre, lifetimes, lowered, Except.mapError, bind, Except.bind] at built
      | ok functions =>
        let candidate := Register.candidate memory functions
        cases formed : Concrete.SSA.checkHandoff (language := EarlyLang slice) candidate with
        | false =>
          simp [candidate] at formed
          simp [pre, lifetimes, lowered, formed, Except.mapError, bind, Except.bind, throw] at built
        | true =>
          cases checked : checkProducerRenaming memory candidate rfl with
          | error =>
            simp [candidate] at formed checked
            simp [pre, lifetimes, lowered, formed, checked, Except.mapError, bind, Except.bind] at built
          | ok result =>
            simp [candidate] at formed checked
            simp [pre, lifetimes, lowered, formed, checked, Except.mapError, bind, Except.bind, pure, Except.pure] at built
            obtain ⟨rfl, rfl⟩ := built
            exact ⟨(Concrete.SSA.checkHandoff_iff _).mp formed, rfl, result.1, checked⟩

/-- **The work handed on** by the registered producer is exactly what its program renaming check
left of `profile.maxSSAWork`. -/
theorem buildSSAWithWork_renaming {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {remaining : Nat}
    (built : buildSSAWithWork memory = .ok (ssa, remaining)) :
    ∃ shared checked, checkProducerRenaming memory ssa shared = .ok (checked, remaining) :=
  (buildSSAImage_result (buildSSAImage_of_result built (by intro impossible; cases impossible))).2

/-- The work handed on is at most the profile's SSA work. -/
theorem buildSSAWithWork_within {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {remaining : Nat}
    (built : buildSSAWithWork memory = .ok (ssa, remaining)) : remaining ≤ profile.maxSSAWork := by
  obtain ⟨_, _, checked⟩ := buildSSAWithWork_renaming built
  exact CheckM.run_le checked

theorem buildSSAImage_renaming {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} {remaining : Nat}
    (built : buildSSAImage memory = .ok (ssa, remaining)) :
    Nonempty (CheckedRenaming memory ssa (producerWitness memory)) :=
  let ⟨_, checked, _⟩ := (buildSSAImage_result built).2
  ⟨checked⟩

theorem buildSSA_renaming {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    Nonempty (CheckedRenaming memory ssa (producerWitness memory)) :=
  let ⟨_, built⟩ := buildSSA_withWork built
  buildSSAImage_renaming (buildSSAImage_of_result built (by intro impossible; cases impossible))

theorem buildSSA_instruction {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa)
    {fn graph block idx inst} (graphAt : memory.graphAt fn = some graph)
    (member : block ∈ graph.blocks.toList) (fetched : block.body[idx]? = some inst) :
    InstructionEvidence memory ssa fn block.id idx inst := by
  obtain ⟨checked⟩ := buildSSA_renaming built
  exact checked.instruction graphAt member fetched

theorem buildSSA_static {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    SSAStaticCheck.StaticFacts memory ssa := by
  obtain ⟨checked⟩ := buildSSA_renaming built
  exact checked.static

theorem buildSSA_wf {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ssa.WF (language := EarlyLang slice) :=
  let ⟨_, built⟩ := buildSSA_withWork built
  (buildSSAImage_result (buildSSAImage_of_result built (by intro impossible; cases impossible))).1

end Concrete.Memory.ReferenceSSA
