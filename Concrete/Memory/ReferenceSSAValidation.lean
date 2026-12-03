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
theorem buildSSA_wf {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ssa.WF (language := EarlyLang slice) := by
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
            cases built
            exact (Concrete.SSA.checkHandoff_iff _).mp formed

/-- Invert successful production to recover the function lowering and its
validation. The function table is the one actually passed to the checker. -/
theorem buildSSA_lowered {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ∃ functions, Register.lowerFunctions memory.storage memory.functions = .ok functions ∧
      ssa = Register.candidate memory functions := by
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
            exact ⟨functions, rfl, built.symm⟩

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
