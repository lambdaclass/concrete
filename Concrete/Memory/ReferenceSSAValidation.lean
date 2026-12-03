import Concrete.Memory.OriginlessFormation
import Concrete.Memory.ReferenceCFGFormation
import Concrete.Memory.ReferenceGraphFormation
import Concrete.Memory.ReferenceSSASound

namespace Concrete.Memory.ReferenceSSA

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

/-- The executable reference builder succeeds on the registered input domain. Its
result satisfies register and view formation, the structural lowering contract,
and the exact projection of mutable roots to the physical frame. -/
theorem buildSSA_structural {slice : Slice} {profile : Profile}
    (m : Interfaces.Memory (sliceLoweringLanguage slice) profile)
    (wf : m.HandoffWF (language := sliceLanguage slice)) :
    ∃ s, buildSSA m = .ok s ∧ s.WF (language := sliceLanguage slice) ∧
      LegacyBuildsSSAStructure m s ∧ s.mutableLocals = m.materializedMutableLocals := by
  apply buildSSA_of_functionsFormed wf
  intro rows run row hr
  obtain ⟨⟨fn, sl, sg⟩, member, rfl⟩ := List.mem_map.mp hr
  obtain ⟨⟨source, ls, g⟩, hm, ok⟩ := lowerFunctions_backward run _ member
  simp only [lowerFunction, bind, Except.bind, pure, Except.pure] at ok
  split at ok <;> try contradiction
  rename_i entry found
  split at ok
  ·
    cases Except.ok.inj ok
    exact originlessGraph_formed wf hm found _ rfl rfl
  · rename_i regular
    split at ok <;> try contradiction
    rename_i result ran
    obtain ⟨blocks, nr, nb⟩ := result
    split at ok <;> try contradiction
    rename_i pro pr
    cases Except.ok.inj ok
    have localFacts := regularGraph_local wf (fun _ _ _ hf _ hb => regularSegments_formed wf hf hb) hm regular ran
    have formed := regularGraph_formed_of_local wf hm (LegacyRegisterIR.ssa (candidate m rows)).normalize rfl rfl found ran pr (by
      intro b hb
      rcases List.mem_cons.mp hb with rfl | h
      · exact prologue_local wf hm (Array.mem_def.mp (Array.mem_of_find?_eq_some found)) pr
      · exact localFacts _ h)
    simpa only [normalizedBlocks, List.toList_toArray] using formed

/-- Structural realizability for every input admitted by the Memory → SSA handoff. -/
theorem buildSSA_structurallySatisfiable {slice : Slice} {profile : Profile}
    (m : Interfaces.Memory (sliceLoweringLanguage slice) profile)
    (wf : m.HandoffWF (language := sliceLanguage slice)) :
    ∃ s, s.WF (language := sliceLanguage slice) ∧ LegacyBuildsSSAStructure m s ∧
      s.mutableLocals = m.materializedMutableLocals := by
  obtain ⟨s, _, formed, structureOK, mutableOK⟩ := buildSSA_structural m wf
  exact ⟨s, formed, structureOK, mutableOK⟩

/-- The reference builder reaches its success branch on the registered domain. -/
theorem registered_buildSSA_reachable {slice : Slice} {profile : Profile}
    (p : Passes slice profile) (reference : p.buildSSA = ReferenceSSA.buildSSA)
    (m : Interfaces.Memory (sliceLoweringLanguage slice) profile)
    (wf : m.HandoffWF (language := sliceLanguage slice)) :
    ∃ s, (registry p).buildSSA.run m = .ok s := by
  obtain ⟨s, ran, _⟩ := buildSSA_structural m wf
  exact ⟨s, show p.buildSSA m = .ok s from reference ▸ ran⟩

theorem buildSSA_refusal_of_handoffWF {slice : Slice} {profile : Profile}
    (p : Passes slice profile) (reference : p.buildSSA = ReferenceSSA.buildSSA)
    {m : Interfaces.Memory (sliceLoweringLanguage slice) profile}
    (wf : m.HandoffWF (language := sliceLanguage slice))
    {r : StageFailure} (failed : (registry p).buildSSA.run m = .error r) :
    (registry p).buildSSA.refusal m r := by
  obtain ⟨_, ran⟩ := registered_buildSSA_reachable p reference m wf
  cases ran.symm.trans failed

end Concrete.Memory.ReferenceSSA
