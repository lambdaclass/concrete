import Concrete.Memory.ReferenceSSARegisterTotal
import Concrete.Memory.ReferenceSSAResidualCoverage

namespace Concrete.Memory.ReferenceSSA

open Concrete.Interfaces ConcreteSpec.StageInterface

/-- The reference producer reports residual-check and validation failures. -/
theorem buildSSA_ne_resource {slice : Slice} {profile : Profile} (memory : EarlyMem slice profile)
    (bound : ResourceRefusal) : buildSSA memory ≠ .error (.resource bound) := by
  unfold buildSSA
  by_cases supported : memory.SSAResidualChecksSupported
  · by_cases lifetimes : SSALifetimes.check memory
    · simp only [bind, Except.bind, preflightResidualChecks, supported, preflightLifetimes, lifetimes,
        ↓reduceIte]
      cases lowered : Register.lowerFunctions memory.storage memory.functions with
      | error => simp [Except.mapError]
      | ok functions =>
        cases formed : Concrete.SSA.checkHandoff (language := EarlyLang slice)
            (Register.candidate memory functions) <;>
          cases adds : Register.checkAdds memory (Register.candidate memory functions) <;>
          simp [formed, adds, Except.mapError, throw, throwThe, MonadExceptOf.throw, pure, Except.pure]
    · simp [preflightResidualChecks, supported, preflightLifetimes, lifetimes,
        lifetimeRefusal, bind, Except.bind]
  · simp [preflightResidualChecks, supported, residualCheckRefusal, bind, Except.bind]

/-- Every result of the reference producer has passed final-carrier handoff validation. -/
private theorem buildSSA_result {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ∃ functions, Register.lowerFunctions memory.storage memory.functions = .ok functions ∧
      ssa = Register.candidate memory functions ∧ ssa.WF (language := EarlyLang slice) := by
  unfold buildSSA at built
  cases pre : preflightResidualChecks memory with
  | error => simp [pre, bind, Except.bind] at built
  | ok ready =>
    cases lifetimes : preflightLifetimes memory with
    | error => simp [pre, lifetimes, bind, Except.bind] at built
    | ok =>
      cases lowered : Register.lowerFunctions memory.storage memory.functions with
      | error => simp [pre, lifetimes, lowered, Except.mapError, bind, Except.bind] at built
      | ok functions =>
        cases formed : Concrete.SSA.checkHandoff (language := EarlyLang slice)
            (Register.candidate memory functions) with
        | false =>
          simp [pre, lifetimes, lowered, formed, Except.mapError, bind, Except.bind, throw] at built
        | true =>
          cases adds : Register.checkAdds memory (Register.candidate memory functions) with
          | false =>
            simp [pre, lifetimes, lowered, formed, adds, Except.mapError, bind, Except.bind, throw] at built
          | true =>
            simp [pre, lifetimes, lowered, formed, adds, Except.mapError, bind, Except.bind, pure, Except.pure] at built
            exact ⟨functions, rfl, built.symm, built ▸ (Concrete.SSA.checkHandoff_iff _).mp formed⟩

theorem buildSSA_wf {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ssa.WF (language := EarlyLang slice) :=
  (buildSSA_result built).choose_spec.2.2

/-- Invert successful production to recover the function table actually
passed to the handoff checker. -/
theorem buildSSA_lowered {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ∃ functions, Register.lowerFunctions memory.storage memory.functions = .ok functions ∧
      ssa = Register.candidate memory functions := by
  obtain ⟨functions, lowered, stored, _⟩ := buildSSA_result built
  exact ⟨functions, lowered, stored⟩

private theorem lowerFunctions_pair {slice : Slice} {storage source target}
    (lowered : Register.lowerFunctions (slice := slice) storage source = .ok target) :
    source.length = target.length ∧
      ∀ pair ∈ source.zip target, Register.lowerFunction storage pair.1 = .ok pair.2 := by
  induction source generalizing target with
  | nil =>
    cases lowered
    exact ⟨rfl, nofun⟩
  | cons entry rest ih =>
    cases head : Register.lowerFunction storage entry with
    | error rule => simp [Register.lowerFunctions, head, bind, Except.bind] at lowered
    | ok first =>
      cases tail : Register.lowerFunctions storage rest with
      | error rule => simp [Register.lowerFunctions, head, tail, bind, Except.bind] at lowered
      | ok more =>
        simp [Register.lowerFunctions, head, tail, bind, Except.bind, pure, Except.pure] at lowered
        subst target
        obtain ⟨length, pairs⟩ := ih tail
        refine ⟨congrArg Nat.succ length, ?_⟩
        intro pair member
        rcases List.mem_cons.mp member with rfl | member
        · exact head
        · exact pairs pair member

theorem buildSSA_functions {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    memory.functions.length = ssa.functions.length ∧
      ∀ pair ∈ memory.functions.zip ssa.functions, Register.lowerFunction memory.storage pair.1 = .ok pair.2 := by
  obtain ⟨functions, lowered, rfl⟩ := buildSSA_lowered built
  exact lowerFunctions_pair lowered

theorem buildSSA_blockIdsNodup {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa)
    {fn locals graph} (member : (fn, locals, graph) ∈ ssa.functions) :
    (graph.blocks.toList.map (fun block => block.id)).Nodup := by
  have formed : (RegisterIR.ssa ssa).normalize.Formed (EarlyLang slice) := (buildSSA_wf built).1
  have row := formed.2.2.2.2.2.2.2.2.2.2 (fn, locals, normalizeSSAGraph graph)
    (List.mem_map_of_mem member)
  have same : (normalizeSSAGraph graph).blocks.map Block.id = graph.blocks.toList.map Block.id := by
    simp only [normalizeSSAGraph, List.map_map]
    apply List.map_congr_left
    intro block _
    rfl
  exact same ▸ row.2.2.1

/-- A successful build has checked the original Memory body before promotion. -/
theorem buildSSA_checkedLifetime {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    SSALifetimes.check memory = true := by
  cases checked : SSALifetimes.check memory with
  | true => rfl
  | false =>
    have refused := (preflightLifetimes_refuses_iff memory).mpr checked
    cases residual : preflightResidualChecks memory with
    | error => simp [buildSSA, residual, bind, Except.bind] at built
    | ok => simp [buildSSA, residual, refused, bind, Except.bind] at built

end Concrete.Memory.ReferenceSSA
