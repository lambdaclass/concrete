import Concrete.Memory.ReferenceLocalFormation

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

theorem LocalFrame.lowerTerm {g : EarlyMemGraph slice} {plans fb env e first prefixOps term nr}
    (run : lowerTerm g plans fb env e first = .ok (prefixOps,term,nr)) (he : env.LiteralsFormed (language := sliceLanguage slice))
    (params : ∀ b ∈ g.blocks.toList, ∀ p ∈ b.params, f.place p.2)
    (reads : ∀ o ∈ e.formationOperands, o.check (sliceLanguage slice) f.source = true)
    (places : ∀ p ∈ e.promotionPlaces, f.place p.2) :
    f.ops prefixOps ∧ LocalFrame.reads (RegTerminator.ofSSA term).reads := by
  cases e with
  | invalid => cases run
  | trap => cases run; exact ⟨nofun,nofun⟩
  | ret value =>
    cases value with
    | none => cases run; exact ⟨nofun,nofun⟩
    | some v =>
      obtain ⟨t, mr⟩ := v
      simp only [Concrete.Memory.ReferenceSSA.lowerTerm, bind, Except.bind,pure,Except.pure] at run
      split at run <;> try contradiction
      rename_i result go
      obtain ⟨ops,s,nr⟩ := result
      cases run
      obtain ⟨op,read⟩ := f.lowerRead go he (reads _ (.head _)) (fun p hp =>
        places p (List.mem_flatMap.mpr ⟨_, .head _, hp⟩))
      exact ⟨op,fun _ h => List.mem_singleton.mp h ▸ read⟩
  | jump e =>
    simp only [Concrete.Memory.ReferenceSSA.lowerTerm, bind, Except.bind,pure,Except.pure] at run
    split at run <;> try contradiction
    rename_i result go
    obtain ⟨ops,se,nr⟩ := result
    cases run
    exact f.lowerEdge go he params (fun r h => reads _ (List.mem_map_of_mem (f := fun p => p.2.formationOperand) h))
      (fun r h p hp => places p (List.mem_flatMap.mpr ⟨r,h,hp⟩))
  | branch t y n =>
    simp only [Concrete.Memory.ReferenceSSA.lowerTerm, bind, Except.bind,pure,Except.pure] at run
    split at run <;> try contradiction
    rename_i result go
    obtain ⟨ops,st,nr₁⟩ := result
    split at run <;> try contradiction
    rename_i result yes
    obtain ⟨yops,sy,nr₂⟩ := result
    split at run <;> try contradiction
    rename_i result no
    obtain ⟨nops,sn,nr₃⟩ := result
    cases run
    have argR (r) (h : r ∈ y.arguments ++ n.arguments) :=
      reads _ (.tail _ (List.mem_map_of_mem (f := fun r => r.2.formationOperand) h))
    have argP (r) (h : r ∈ y.arguments ++ n.arguments) (p) (hp : p ∈ r.2.promotionPlaces) :=
      places p (List.mem_append_right _ (List.mem_flatMap.mpr ⟨r,h,hp⟩))
    have test := f.lowerRead go he (reads _ (.head _)) (fun p hp => places p (List.mem_append_left _ hp))
    have left := f.lowerEdge yes he params (fun _ h => argR _ (List.mem_append_left _ h))
      (fun _ h => argP _ (List.mem_append_left _ h))
    have right := f.lowerEdge no he params (fun _ h => argR _ (List.mem_append_right _ h))
      (fun _ h => argP _ (List.mem_append_right _ h))
    refine ⟨f.ops_append (f.ops_append test.1 left.1) right.1, fun r hr => ?_⟩
    rcases List.mem_cons.mp hr with rfl | h
    · exact test.2
    · exact (List.mem_append.mp h).elim (left.2 r) (right.2 r)
end Concrete.Memory.ReferenceSSA
