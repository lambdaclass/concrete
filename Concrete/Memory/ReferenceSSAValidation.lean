import Concrete.Memory.ReferenceSSARegisterTotal
import Concrete.Memory.ReferenceSSAResidualCoverage

namespace Concrete.Memory.ReferenceSSA

open Concrete.Interfaces ConcreteSpec.StageInterface

/-- Every result of the reference producer has passed final-carrier handoff validation. -/
theorem buildSSA_wf {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ssa.WF (language := EarlyLang slice) := by
  unfold buildSSA at built
  cases pre : preflightResidualChecks memory with
  | error => simp [pre, bind, Except.bind] at built
  | ok ready =>
    cases lowered : Register.lowerFunctions memory.storage memory.functions with
    | error => simp [pre, lowered, Except.mapError, bind, Except.bind] at built
    | ok functions =>
      cases formed : Concrete.SSA.checkHandoff (language := EarlyLang slice)
          (Register.candidate memory functions) with
      | false =>
        simp [pre, lowered, formed, Except.mapError, bind, Except.bind, throw] at built
      | true =>
        cases adds : Register.checkAdds memory (Register.candidate memory functions) with
        | false =>
          simp [pre, lowered, formed, adds, Except.mapError, bind, Except.bind, throw] at built
        | true =>
          simp [pre, lowered, formed, adds, Except.mapError, bind, Except.bind, pure, Except.pure] at built
          cases built
          exact (Concrete.SSA.checkHandoff_iff _).mp formed

end Concrete.Memory.ReferenceSSA
