import Concrete.Memory.ReferenceSSA
import Concrete.Memory.ReferenceSSAResidualCoverage

namespace Concrete.Memory.ReferenceSSA

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

open SSARenamingCheck

private theorem buildSSAImage_of_result {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {result : Except StageFailure (Register.EarlySSA slice profile)}
    (ran : buildSSA memory = result) (ordinary : result ≠ .error promotionRefusal) :
    buildSSAImage memory = result := by
  unfold buildSSA at ran
  split at ran
  · exact ran
  · exact (ordinary ran.symm).elim

/-- A registered resource refusal comes from exhausting the checker fuel. -/
theorem buildSSA_resource {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {bound : ResourceRefusal} (refused : buildSSA memory = .error (.resource bound)) :
    bound.rule = ⟨``Profile.maxSSAWork, 1⟩ ∧ bound.limit = profile.maxSSAWork ∧ bound.limit < bound.measured := by
  have refused := buildSSAImage_of_result refused (by intro impossible; cases impossible)
  unfold buildSSAImage at refused
  by_cases policy : memory.SSAResidualChecksSupported
  · by_cases live : SSALifetimes.check memory
    · simp only [bind, Except.bind, preflightResidualChecks, policy, preflightLifetimes, live, ↓reduceIte] at refused
      cases lowered : Register.lowerFunctions memory.storage memory.functions with
      | error => simp [lowered, Except.mapError] at refused
      | ok functions =>
        cases formed : Concrete.SSA.checkHandoff (language := EarlyLang slice)
            (Register.candidate memory functions) with
        | false => simp [lowered, formed, Except.mapError, throw, throwThe, MonadExceptOf.throw] at refused
        | true =>
          cases checked : checkProducerRenaming memory (Register.candidate memory functions) with
          | ok => simp [lowered, formed, checked, Except.mapError, pure, Except.pure] at refused
          | error failure =>
            exact failure.resource_spec (by simpa [lowered, formed, checked, Except.mapError] using refused)
    · simp [preflightResidualChecks, policy, preflightLifetimes, live, lifetimeRefusal, bind, Except.bind] at refused
  · simp [preflightResidualChecks, policy, residualCheckRefusal, bind, Except.bind] at refused

/-- The lowerer determines the payload of any accepted producer run. This lets
a closed acceptance check use the Boolean verdict while payload observations
reduce only the lowerer. -/
theorem buildSSAImage_eq_candidate {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {functions}
    (lowered : Register.lowerFunctions memory.storage memory.functions = .ok functions)
    (accepted : (buildSSAImage memory).isOk = true) :
    buildSSAImage memory = .ok (Register.candidate memory functions) := by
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
        cases checked : checkProducerRenaming memory candidate with
        | error =>
          simp [candidate] at formed checked
          simp [policy, lifetimes, lowered, formed, checked, Except.mapError, bind, Except.bind,
            Except.isOk, Except.toBool] at accepted
        | ok result =>
          simp [candidate] at formed checked
          simp [lowered, formed, checked, Except.mapError, bind, Except.bind,
            pure, Except.pure]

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
  unfold buildSSA at accepted ⊢
  split at accepted
  · rename_i copy
    rw [ite_eq_left copy]
    exact buildSSAImage_eq_candidate lowered accepted
  · cases accepted

/-- Successful production carries the result of the program renaming checker. -/
private theorem buildSSAImage_result {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSAImage memory = .ok ssa) :
    ssa.WF (language := EarlyLang slice) ∧
      Nonempty (CheckedRenaming memory ssa (producerWitness memory)) := by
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
          cases checked : checkProducerRenaming memory candidate with
          | error =>
            simp [candidate] at formed checked
            simp [pre, lifetimes, lowered, formed, checked, Except.mapError, bind, Except.bind] at built
          | ok result =>
            simp [candidate] at formed checked
            simp [pre, lifetimes, lowered, formed, checked, Except.mapError, bind, Except.bind, pure, Except.pure] at built
            subst ssa
            exact ⟨(Concrete.SSA.checkHandoff_iff _).mp formed, ⟨result.1⟩⟩

theorem buildSSAImage_renaming {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSAImage memory = .ok ssa) :
    Nonempty (CheckedRenaming memory ssa (producerWitness memory)) :=
  (buildSSAImage_result built).2

theorem buildSSA_renaming {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    Nonempty (CheckedRenaming memory ssa (producerWitness memory)) :=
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
  (buildSSAImage_result (buildSSAImage_of_result built (by intro impossible; cases impossible))).1

end Concrete.Memory.ReferenceSSA
