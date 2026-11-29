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
    let regs := (makePlan g b first).1.params
    let args := regs.map (fun p => (⟨p.1,.value p.2⟩ : Sigma (SSARead EarlyTy (EarlyLowering slice).literal)))
    have prepared : ∃ pre, (if b.id == g.entry then lowerParamStores (some origin) true b.params args else pure []) = .ok pre ∧ f.ops pre := by
      by_cases entry : b.id = g.entry
      · have types : b.params.map Sigma.fst = args.map Sigma.fst := by
          simp [args,regs,makePlan,entry,List.map_map,Function.comp_def,allocFreshParams_types]
        obtain ⟨pre,go⟩ := lowerParamStores_total origin true _ _ types
        have store := f.paramStores (lowerParamStores_sound go).1
          (fun p hp => functionFrame_place wf hf hb (List.mem_append_left _ (List.mem_append_left _ hp)))
          (by intro p hp; obtain ⟨v,_,rfl⟩ := List.mem_map.mp hp; rfl)
        exact ⟨pre,by simpa only [beq_iff_eq.mpr entry,↓reduceIte] using go,store⟩
      · exact ⟨[],by simp only [beq_false_of_ne entry,Bool.false_eq_true,↓reduceIte]; rfl,nofun⟩
    obtain ⟨pre,go,preOk⟩ := prepared
    dsimp only [args,regs] at go
    cases tail : lowerBlocks ((AList.lookup m.storage fn).getD []) g (computeBlockPlans g).1 (some o) rest seg.nextReg seg.nextBlock with
    | error =>
      by_cases entry : (b.id == g.entry) = true
      · simp only [entry,↓reduceIte] at go
        simp only [lowerBlocks,lookup,fb,entry,↓reduceIte,go,lowered,tail,bind,Except.bind] at run
        cases run
      · simp only [lowerBlocks,lookup,fb,entry,Bool.false_eq_true,↓reduceIte,lowered,tail,bind,Except.bind,pure,Except.pure] at run
        cases run
    | ok result =>
      obtain ⟨restBlocks, nextR, nextB⟩ := result
      have shape : output = (⟨b.id,regs,pre ++ seg.body,seg.ending,b.boundaryOrigins ++ seg.boundaryOrigins⟩ : EarlySSABlock slice) ::
          (seg.extraBlocks ++ restBlocks) := by
        by_cases entry : (b.id == g.entry) = true
        · simp only [entry,↓reduceIte] at go
          simp only [lowerBlocks,lookup,fb,entry,↓reduceIte,go,lowered,tail,bind,Except.bind,pure,Except.pure] at run
          cases run; rfl
        · simp only [entry,Bool.false_eq_true,↓reduceIte,pure,Except.pure,Except.ok.injEq] at go
          subst pre
          simp only [lowerBlocks,lookup,fb,entry,Bool.false_eq_true,↓reduceIte,lowered,tail,bind,Except.bind,pure,Except.pure] at run
          cases run; rfl
      rw [shape]
      intro block h
      rcases List.mem_cons.mp h with rfl | h
      · exact ⟨header,f.ops_append preOk facts.1,facts.2.1⟩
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

end Concrete.Memory.ReferenceSSA
