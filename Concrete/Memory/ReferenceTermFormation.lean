import Concrete.Memory.ReferencePlanFormation
import Concrete.Memory.ReferenceSegment

namespace Concrete.Memory.ReferenceSSA
open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {slice : Slice} (f : LocalFrame slice)

private theorem bindsFormed {env : EarlySSAEnv slice} (he : env.LiteralsFormed (language := sliceLanguage slice))
    (ps : List (Sigma (MemoryPlace EarlyTy))) (ss : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal)))
    (reads : LocalFrame.reads ss) : (SSAEnv.bindParams env ps ss).LiteralsFormed (language := sliceLanguage slice) := by
  induction ps generalizing ss with
  | nil => exact he
  | cons p ps ih =>
    cases ss with
    | nil => exact he
    | cons s ss =>
      obtain ⟨t,⟨pl,cls⟩⟩ := p
      have tail := ih ss (fun a h => reads a (.tail _ h))
      cases cls with
      | virtual => exact tail.set (reads _ (.head _))
      | materialized => exact tail

private theorem gatherFormed {env : EarlySSAEnv slice} (he : env.LiteralsFormed (language := sliceLanguage slice))
    {slots args} (run : gatherSlotArgs env slots = .ok args) : LocalFrame.reads args := by
  induction slots generalizing args with
  | nil => cases run; exact nofun
  | cons slot rest ih =>
    obtain ⟨r,t⟩ := slot
    simp only [gatherSlotArgs,bind,Except.bind,pure,Except.pure] at run
    split at run <;> try contradiction
    rename_i v lookup
    split at run <;> try contradiction
    rename_i vs tail
    cases run
    intro a h
    rcases List.mem_cons.mp h with rfl | hm
    · exact he _ _ _ (lookupTyped_eq_some_iff.mp lookup)
    · exact ih tail _ hm

theorem LocalFrame.lowerEdge {g : EarlyMemGraph slice} {plans fb env e first prefixOps edge nr}
    (run : lowerEdge g plans fb env e first = .ok (prefixOps,edge,nr)) (he : env.LiteralsFormed (language := sliceLanguage slice))
    (params : ∀ b ∈ g.blocks.toList, ∀ p ∈ b.params, f.place p.2)
    (reads : ∀ r ∈ e.arguments, r.2.formationOperand.check (sliceLanguage slice) f.source = true)
    (places : ∀ r ∈ e.arguments, ∀ p ∈ r.2.promotionPlaces, f.place p.2) :
    f.ops prefixOps ∧ LocalFrame.reads edge.arguments := by
  unfold Concrete.Memory.ReferenceSSA.lowerEdge at run
  cases ht : g.blocks.find? (·.id == e.target) with
  | none => simp [ht] at run
  | some target =>
    have hm := Array.mem_def.mp (Array.mem_of_find?_eq_some ht)
    simp only [ht,bind,Except.bind,pure,Except.pure] at run
    split at run <;> try contradiction
    rename_i plan _
    cases hr : lowerOperands fb env e.arguments first with
    | error => simp [hr] at run
    | ok result =>
      obtain ⟨loads, args, nr'⟩ := result
      simp only [hr] at run
      cases hs : lowerParamStores fb false target.params args with
      | error => simp [hs] at run
      | ok stores =>
        simp only [hs] at run
        have out := f.operandLoads (lowerOperands_sound hr) he reads places
        have ops := f.ops_append out.1 (f.paramStores (lowerParamStores_sound hs).1 (params _ hm) out.2)
        split at run
        · split at run <;> try contradiction
          cases run
          exact ⟨ops,out.2⟩
        · cases hg : gatherSlotArgs (SSAEnv.bindParams env target.params args) plan.virtSlots with
          | error => simp [hg] at run
          | ok vals =>
            simp only [hg] at run
            cases run
            exact ⟨ops,gatherFormed (bindsFormed he _ _ out.2) hg⟩

theorem LocalFrame.lowerRead {env : EarlySSAEnv slice} {t fb first} {mr : MemoryRead EarlyTy (EarlyLowering slice).literal t}
    {ops sr nr} (run : lowerRead fb env mr first = .ok (ops,sr,nr)) (he : env.LiteralsFormed (language := sliceLanguage slice))
    (read : mr.formationOperand.check (sliceLanguage slice) f.source = true)
    (places : ∀ p ∈ mr.promotionPlaces, f.place p.2) :
    f.ops ops ∧ sr.formationOperand.check (sliceLanguage slice) [] = true := by
  obtain ⟨formed,reads⟩ := f.operandLoads (lowerRead_sound run .nil) he
    (by intro x h; cases List.mem_singleton.mp h; exact read)
    (by intro x h; cases List.mem_singleton.mp h; exact places)
  exact ⟨by simpa only [List.append_nil] using formed, reads _ (.head _)⟩

theorem LocalFrame.lowerTerm {g : EarlyMemGraph slice} {cs plans fb env e first nb seg}
    (run : lowerTerm cs g plans fb env e first nb = .ok seg) (he : f.env env)
    (params : ∀ b ∈ g.blocks.toList, ∀ p ∈ b.params, f.place p.2)
    (reads : ∀ o ∈ e.formationOperands, o.check (sliceLanguage slice) f.source = true)
    (places : ∀ p ∈ e.promotionPlaces, f.place p.2) : f.segment seg := by
  have edge {e n k result} (h : lowerEdgeBlock cs g plans fb env e n k = .ok result)
      (argR : ∀ r ∈ e.arguments, r.2.formationOperand.check (sliceLanguage slice) f.source = true)
      (argP : ∀ r ∈ e.arguments, ∀ p ∈ r.2.promotionPlaces, f.place p.2) :
      LocalFrame.reads result.incoming.arguments ∧ f.block result.block := by
    obtain ⟨ops,outgoing,next,body,rfl⟩ := lowerEdgeBlock_result h
    obtain ⟨ps,args,formed⟩ := f.edgePlan cs (edgeEnvironment g e env) n
      ⟨fun _ _ _ m => he.1 _ _ _ (edgeEnvironment_lookup m), fun _ _ _ m => he.2 _ _ _ (edgeEnvironment_lookup m)⟩
    obtain ⟨ok,rs⟩ := f.lowerEdge body formed.1 params argR argP
    exact ⟨args,ps,ok,rs⟩
  cases lowerTerm_emits run with
  | void | trap => exact ⟨nofun,nofun,nofun⟩
  | ret h =>
    obtain ⟨ops,read⟩ := f.lowerRead h he.1 (reads _ (.head _)) (fun p hp =>
      places p (List.mem_flatMap.mpr ⟨_,.head _,hp⟩))
    exact ⟨ops,fun _ m => List.mem_singleton.mp m ▸ read,nofun⟩
  | jump h =>
    have good := edge h (fun r m => reads _ (List.mem_map_of_mem (f := fun p => p.2.formationOperand) m))
      (fun r m p hp => places p (List.mem_flatMap.mpr ⟨r,m,hp⟩))
    refine ⟨(fun _ m => nomatch m),good.1,?_⟩
    intro b m; cases List.mem_singleton.mp m; exact good.2
  | @branch t y n _ _ _ _ _ ht hy hn =>
    have argR (r) (h : r ∈ y.arguments ++ n.arguments) :=
      reads _ (.tail _ (List.mem_map_of_mem (f := fun r => r.2.formationOperand) h))
    have argP (r) (h : r ∈ y.arguments ++ n.arguments) (p) (hp : p ∈ r.2.promotionPlaces) :=
      places p (List.mem_append_right _ (List.mem_flatMap.mpr ⟨r,h,hp⟩))
    have test := f.lowerRead ht he.1 (reads _ (.head _)) (fun p hp => places p (List.mem_append_left _ hp))
    have left := edge hy (fun _ h => argR _ (List.mem_append_left _ h)) (fun _ h => argP _ (List.mem_append_left _ h))
    have right := edge hn (fun _ h => argR _ (List.mem_append_right _ h)) (fun _ h => argP _ (List.mem_append_right _ h))
    refine ⟨test.1,?_,?_⟩
    · intro r hr
      rcases List.mem_cons.mp hr with rfl | h
      · exact test.2
      · exact (List.mem_append.mp h).elim (left.1 r) (right.1 r)
    · intro b m
      rcases List.mem_cons.mp m with rfl | m
      · exact left.2
      · cases List.mem_singleton.mp m; exact right.2

end Concrete.Memory.ReferenceSSA
