import Concrete.Memory.ReferencePlanFormation
import Concrete.Memory.ReferenceSegment

/-! Formation of every generated block, including detached components and residual
continuations, from the local certificates for each successful segment lowering. -/
namespace Concrete.Memory.ReferenceSSA
open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
variable {slice : Slice} {profile : Profile}

def RegularSegmentsFormed (m : EarlyMem slice profile) : Prop :=
  ∀ fn ls g, (fn,ls,g) ∈ m.functions → ∀ b ∈ g.blocks.toList, ∀ origin nr nb first,
    ∃ seg, lowerInsts ((AList.lookup m.storage fn).getD []) g (computeBlockPlans g).1 (some origin)
      (makePlan g b first).1.env b.body b.ending nr nb = .ok seg ∧ (functionFrame m fn ls).segment seg

private theorem lowerBlocks_formed {m : EarlyMem slice profile} (wf : m.HandoffWF (language := sliceLanguage slice))
    (bodies : RegularSegmentsFormed m) {fn ls g} (hf : (fn,ls,g) ∈ m.functions)
    {input : List (EarlyMemBlock slice)} (members : ∀ b ∈ input, b ∈ g.blocks.toList)
    {o nr nb output nr' nb'} (run : lowerBlocks ((AList.lookup m.storage fn).getD []) g
      (computeBlockPlans g).1 (some o) input nr nb = .ok (output,nr',nb')) :
    ∀ b ∈ output, (functionFrame m fn ls).block b := by
  let f := functionFrame m fn ls
  change ∀ b ∈ output, f.block b
  induction input generalizing nr nb output nr' nb' with
  | nil => cases run; exact nofun
  | cons b rest ih =>
    have hb := members b (.head _)
    have unique := (wf.tablesWF.2.2.2.2.2.2 fn ls g hf).2.1.1
    obtain ⟨first,hit⟩ := lookupPlan_buildBlockPlansAux (g := g) unique hb 0
    have lookup : lookupPlan (computeBlockPlans g).1 b.id = some (makePlan g b first).1 := hit
    obtain ⟨origin, fb⟩ : ∃ origin, blockFallbackOrigin (some o) b = some origin := by
      unfold blockFallbackOrigin
      cases b.boundaryOrigins.head? <;> cases b.body.head? <;> cases b.ending.origins.head? <;> exact ⟨_,rfl⟩
    obtain ⟨seg, lowered, facts⟩ := bodies _ _ _ hf b hb origin nr nb first
    have header := (makePlan_formed wf hf hb first).1
    simp only [lowerBlocks,lookup,fb,lowered,bind,Except.bind,pure,Except.pure] at run
    split at run <;> try contradiction
    rename_i result tail
    obtain ⟨others,r,k⟩ := result
    cases Except.ok.inj run
    intro block h
    rcases List.mem_cons.mp h with rfl | h
    · exact ⟨header,facts.1,facts.2.1⟩
    · exact (List.mem_append.mp h).elim (facts.2.2 block)
        (ih (fun r hr => members r (.tail _ hr)) tail block)

theorem regularGraph_local {m : EarlyMem slice profile} (wf : m.HandoffWF (language := sliceLanguage slice))
    (bodies : RegularSegmentsFormed m) {fn ls g} (hf : (fn,ls,g) ∈ m.functions)
    {fallback nr nb output nr' nb'}
    (regular : ¬ (fallback.isNone && (g.origins Terminator.origins).isEmpty) = true)
    (run : lowerBlocks ((AList.lookup m.storage fn).getD []) g (computeBlockPlans g).1
      ((g.origins Terminator.origins).head?.orElse (fun _ => fallback)) g.blocks.toList nr nb = .ok (output,nr',nb')) :
    ∀ b ∈ output, (functionFrame m fn ls).block b := by
  obtain ⟨o,ho⟩ : ∃ o, (g.origins Terminator.origins).head?.orElse (fun _ => fallback) = some o := by
    cases eq : g.origins Terminator.origins <;> cases fallback <;> simp_all
  rw [ho] at run
  exact lowerBlocks_formed wf bodies hf (fun _ => id) run

theorem prologue_local {m : EarlyMem slice profile} (wf : m.HandoffWF (language := sliceLanguage slice))
    {fn ls g entry pro fb nr nb} (hf : (fn,ls,g) ∈ m.functions) (mem : entry ∈ g.blocks.toList)
    (pr : lowerPrologue entry fb nr nb = .ok pro) : (functionFrame m fn ls).block pro := by
  let f := functionFrame m fn ls
  obtain ⟨_,pars,store,jump,_⟩ := lowerPrologue_result pr
  have good := fun p hp => functionFrame_place wf hf mem (List.mem_append_left _ (List.mem_append_left _ (a := p) hp))
  have reads : LocalFrame.reads (paramReads (slice := slice) pro.params) := by
    intro x hx
    obtain ⟨p,_,rfl⟩ := List.mem_map.mp hx
    rfl
  refine ⟨?_,f.paramStores (lowerParamStores_sound store).1 good reads,?_⟩
  · intro p hp
    have hit := List.mem_map_of_mem (f := Sigma.fst) hp
    rw [pars,allocFreshParams_types] at hit
    obtain ⟨q,hq,eq⟩ := List.mem_map.mp hit
    exact eq ▸ (good q hq).1
  · rw [jump]
    intro x hx
    obtain ⟨⟨p,a⟩,mem,eq⟩ := List.mem_filterMap.mp hx
    change (if p.2.storage == .virtual then some a else none) = some x at eq
    split at eq <;> try contradiction
    cases Option.some.inj eq
    exact reads _ (List.of_mem_zip mem).2

end Concrete.Memory.ReferenceSSA
