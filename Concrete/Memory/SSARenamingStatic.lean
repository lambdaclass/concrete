import Concrete.Memory.ReferenceSSAValidation
import Concrete.Memory.SSARenaming

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Core operations preserve the bound on the ownership identifiers already in use. -/
def PreservesOwnIdsBounded (core : CoreLanguage) : Prop :=
  ∀ env op inputs output values target addresses before result effects after,
    core.operation env op inputs output values target addresses before result effects after →
    Own.OwnIdsBounded before.ownership →
    Own.OwnIdsBounded after.ownership

theorem sliceLanguage_preservesOwnIdsBounded (slice : Slice) :
    PreservesOwnIdsBounded (sliceLanguage slice) := by
  intro _ _ _ _ _ _ _ before _ _ after step bounded
  obtain ⟨_, _, _, rfl⟩ := step
  exact bounded

/-- Formation and ownership facts available before the simulation starts. -/
structure SimStatic (m : Memory lang profile) (s : SSA lang profile) : Prop where
  wf : s.WF (language := language)
  handoff : m.HandoffWF (language := language)
  own : PreservesOwnIdsBounded language

variable {m : Memory lang profile} {s : SSA lang profile}

theorem SimStatic.defsNodup (h : SimStatic (language := language) m s) :
    ∀ row ∈ s.functions, ((graphDefs row.2.2).map (·.2.id)).Nodup :=
  h.wf.1.formed.defsNodup

theorem SimStatic.fnNodup (h : SimStatic (language := language) m s) :
    (List.map Prod.fst s.functions).Nodup :=
  h.wf.1.formed.functionsNodup

theorem SimStatic.layoutSlotsLocal (h : SimStatic (language := language) m s) :
    ∀ row ∈ s.layouts, s.LayoutOwnersLocal row :=
  h.wf.1.formed.layoutSlotsLocal

theorem SimStatic.db (h : SimStatic (language := language) m s) :
    m.DefinitelyBound (language := language) :=
  h.handoff.promotion.2.2.1

theorem SimStatic.vp (h : SimStatic (language := language) m s) :
    m.VirtualParamsWF :=
  h.handoff.promotion.2.1

theorem SimStatic.pp (h : SimStatic (language := language) m s) :
    m.PromotionPlacesWF language :=
  h.handoff.promotion.2.2.2.1

theorem SimStatic.layouts (h : SimStatic (language := language) m s) :
    m.LayoutsWF :=
  h.handoff.layoutsWF

open ReferenceSSA in
theorem buildSSA_simStatic {slice : Slice}
    {m : EarlyMem slice profile} {s : Register.EarlySSA slice profile}
    (h : m.HandoffWF (language := sliceLanguage slice)) (built : buildSSA m = .ok s) :
    SimStatic (language := sliceLanguage slice) m s :=
  ⟨buildSSA_wf built, h, sliceLanguage_preservesOwnIdsBounded slice⟩

#guard_msgs (drop info) in #print axioms PreservesOwnIdsBounded.eq_1

end Concrete.Memory.SSARenaming
