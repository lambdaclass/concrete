import Concrete.Memory.ReferenceInsts
import Concrete.Memory.ReferenceSSAOrigins
import Concrete.Memory.ReferenceSSARegisterTotal
import Concrete.Memory.ReferenceSSAResidualCoverage

namespace Concrete.Memory.ReferenceSSA

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

/-- The compatibility registry still uses the legacy producer until the final carrier cutover. -/
theorem buildSSA_refusal_of_handoffWF {slice : Slice} {profile : Profile}
    (p : Passes slice profile) (reference : p.buildSSA = ReferenceSSA.buildLegacySSA)
    {m : EarlyMem slice profile}
    (wf : m.HandoffWF (language := sliceLanguage slice))
    {r : StageFailure} (failed : (registry p).buildSSA.run m = .error r) :
    (registry p).buildSSA.refusal m r := by
  obtain ⟨functions, ran⟩ := lowerFunctions_total wf (regularBodiesTotal wf) m.origins.head?
  change p.buildSSA m = .error r at failed
  rw [reference] at failed
  unfold buildLegacySSA at failed
  simp only [bind, Except.bind] at failed
  with_unfolding_all rw [ran] at failed
  simp only [pure, Except.pure, throw] at failed
  split at failed
  · contradiction
  · exact .inr ⟨_, _, (Except.error.inj failed).symm⟩

end Concrete.Memory.ReferenceSSA
