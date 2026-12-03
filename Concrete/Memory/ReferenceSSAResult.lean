import Concrete.Memory.ReferenceSSAGraph
import Concrete.Memory.ReferenceSSATables

namespace Concrete.Memory.ReferenceSSA
open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

/-- Forward residual guards and backward checked-add accounting hold for the
function table returned by the constructor. -/
theorem candidate_residualAddsMatch {slice : Slice} {profile : Profile} {m : EarlyMem slice profile}
    (wf : m.HandoffWF (language := sliceLanguage slice)) {rows}
    (run : lowerFunctions m.storage m.origins.head? m.functions = .ok rows) :
    LegacyResidualAddsMatch m (candidate m rows) := by
  constructor
  · intro fn ls mg hm res
    obtain ⟨⟨fn',ls',sg⟩,hs,ok⟩ := lowerFunctions_forward run (fn,ls,mg) hm
    have key : fn' = fn := (lowerFunction_tables ok).1
    subst fn'
    rcases lowerFunction_correspondence wf hm ok with lower | ⟨absent,_⟩
    · exact ⟨ls',sg,hs,lower⟩
    · exact False.elim (absent res)
  · intro fn ls' sg hs sb hb op hit
    obtain ⟨⟨fn',ls,mg⟩,hm,ok⟩ := lowerFunctions_backward run (fn,ls',sg) hs
    have key : fn = fn' := (lowerFunction_tables ok).1
    subst fn'
    rcases lowerFunction_correspondence wf hm ok with lower | ⟨_,empty⟩
    · obtain ⟨o,si⟩ := op
      cases si with
      | addWithOverflow t d f l r =>
        obtain ⟨distinct,mb,hmb,mop,hmo,orig,source⟩ := lower.addWithOverflow_accounted hb hit
        refine ⟨distinct,ls,mg,hm,?_⟩
        by_cases res : mg.HasResidualAdd
        · exact .inl ⟨res,lower⟩
        · refine .inr ⟨res,mb,hmb,mop,hmo,orig,?_⟩
          rcases source with ⟨_,_,_,_,_,_,_,_,rp,_⟩ | ⟨md,mf,ml,mr,_,_,eq,_⟩
          · exact False.elim (res ⟨mb,hmb,mop,hmo,rp.hasResidualAdd⟩)
          · rw [eq]
      | _ => trivial
    · rw [empty sb hb] at hit
      exact (List.not_mem_nil hit).elim

end Concrete.Memory.ReferenceSSA
