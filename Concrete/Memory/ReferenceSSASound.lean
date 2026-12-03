import Concrete.Memory.ReferenceInsts
import Concrete.Memory.ReferenceSSAResult
import Concrete.Memory.ViewFormation

namespace Concrete.Memory.ReferenceSSA

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

theorem buildSSA_of_functionsFormed {slice : Slice} {profile : Profile} {m : EarlyMem slice profile}
    (wf : m.HandoffWF (language := sliceLanguage slice))
    (formed : ∀ rows, lowerFunctions m.storage m.origins.head? m.functions = .ok rows →
      ∀ r ∈ (LegacyRegisterIR.ssa (candidate m rows)).normalize.functions,
        LegacyFunctionRegisterFormed (EarlyLang slice) (LegacyRegisterIR.ssa (candidate m rows)).normalize r.1 r.2.1 r.2.2) :
    ∃ s, buildSSA m = .ok s ∧ s.WF (language := sliceLanguage slice) ∧ LegacyBuildsSSAStructure m s ∧
      s.mutableLocals = m.materializedMutableLocals := by
  obtain ⟨rows,run⟩ := lowerFunctions_total wf (regularBodiesTotal wf) m.origins.head?
  let s := candidate m rows
  have reg : s.RegisterFormation (language := EarlyLang slice) := candidate_registerFormation wf run (formed rows run)
  have success : buildSSA m = .ok s := by
    unfold buildSSA
    simp only [run,bind,Except.bind]
    change (if s.checkRegisterFormation (language := EarlyLang slice) then _ else _) = (Except.ok s : Except StageFailure _)
    rw [ite_eq_left ((LegacySSA.checkRegisterFormation_eq_true_iff _).mpr reg)]
    rfl
  have origins := buildSSA_preservesOrigins success
  have view := reg.memoryView_viewWF wf.declarationsWF (fun o ho => wf.origins_bind o (origins.1 o ho))
  exact ⟨s,success,⟨reg,view⟩,⟨rfl,rfl,rfl,⟨rfl,rfl⟩,origins,candidate_residualAddsMatch wf run,trivial⟩,rfl⟩

end Concrete.Memory.ReferenceSSA
