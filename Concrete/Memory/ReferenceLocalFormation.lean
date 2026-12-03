import Concrete.Memory.ReferenceFunctions
import Concrete.Memory.ReferenceSSATables
import Concrete.Interfaces.Formation

/-! Local typing of the instructions and register definitions introduced by promotion. -/
namespace Concrete.Memory.ReferenceSSA

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {slice : Slice} {profile : Profile}

structure LocalFrame (slice : Slice) where
  source : LocalTypes EarlyTy
  physical : LocalTypes EarlyTy
  signatures : AList FnId (FunctionSignature EarlyTy)
  declarations : Declarations
  target : Target

namespace LocalFrame
variable (f : LocalFrame slice)

def valid (t : EarlyTy) := typeValid (sliceLanguage slice) f.declarations f.target t = true

def place {t} (p : MemoryPlace EarlyTy t) : Prop :=
  f.valid t ∧ (p.storage = .materialized → placeValid (sliceLanguage slice) f.physical p.logical = true)

def reads (ss : List (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal))) : Prop :=
  ∀ s ∈ ss, legacyReadLiteralOk (sliceLanguage slice) s = true

def ops (operations : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))) : Prop :=
  ∀ o ∈ operations, legacyInstLocalOk (sliceLanguage slice) f.declarations f.target f.signatures f.physical o.instruction = true ∧
    ∀ d ∈ o.instruction.defs, f.valid d.2

def env (bindings : EarlySSAEnv slice) : Prop :=
  bindings.LiteralsFormed (language := sliceLanguage slice) ∧
  ∀ k t v, bindings k = some ⟨t,v⟩ → f.valid t

theorem ops_append {xs ys} (a : f.ops xs) (b : f.ops ys) : f.ops (xs ++ ys) :=
  fun o h => (List.mem_append.mp h).elim (a o) (b o)

theorem ops_singleton {o : LocatedOp (LegacySSAInst (EarlyLowering slice))}
    (localOk : legacyInstLocalOk (sliceLanguage slice) f.declarations f.target f.signatures f.physical o.instruction = true)
    (defs : ∀ d ∈ o.instruction.defs, f.valid d.2) : f.ops [o] :=
  fun _ h => List.mem_singleton.mp h ▸ ⟨localOk, defs⟩

theorem env_set {bindings : EarlySSAEnv slice} (he : f.env bindings) {k t} {v : LegacySSARead EarlyTy (EarlyLowering slice).literal t}
    (ht : f.valid t) (hv : v.formationOperand.check (sliceLanguage slice) [] = true) :
    f.env (bindings.set k ⟨t,v⟩) := by
  refine ⟨he.1.set hv, fun r u w hit => ?_⟩
  unfold LegacySSAEnv.set at hit
  split at hit
  · cases Option.some.inj hit; exact ht
  · exact he.2 _ _ _ hit

theorem operandLoads {env : EarlySSAEnv slice} {ms ss loads} (img : LegacyOperandLoads env ms ss loads)
    (he : env.LiteralsFormed (language := sliceLanguage slice))
    (hm : ∀ r ∈ ms, r.2.formationOperand.check (sliceLanguage slice) f.source = true)
    (places : ∀ r ∈ ms, ∀ p ∈ r.2.promotionPlaces, f.place p.2) :
    f.ops loads ∧ reads ss := by
  induction img with
  | nil => exact ⟨nofun, nofun⟩
  | direct img _ ih =>
    obtain ⟨ops, reads⟩ := ih (fun r h => hm r (.tail _ h)) (fun r h => places r (.tail _ h))
    refine ⟨ops, fun a mem => ?_⟩
    rcases List.mem_cons.mp mem with rfl | h
    · exact img.check he (hm _ (.head _))
    · exact reads _ h
  | @load t read p v o _ _ _ physical _ ih =>
    obtain ⟨ops, reads⟩ := ih (fun r h => hm r (.tail _ h)) (fun r h => places r (.tail _ h))
    have h : f.valid t ∧ placeValid (sliceLanguage slice) f.physical p = true := by
      cases read with
      | literal => cases physical
      | copy mp | move mp =>
        obtain ⟨pl,cls⟩ := mp
        cases cls <;> simp [MemoryRead.loadSource] at physical
        subst p
        have h := places _ (.head _) _ (.head _)
        exact ⟨h.1,h.2 rfl⟩
    refine ⟨?_, fun a ha => ?_⟩
    · apply f.ops_append (ys := _) (xs := [_]) _ ops
      apply f.ops_singleton
      · simpa [legacyInstLocalOk, LegacySSAInst.formationFacts, InstructionFacts.check, OperandFact.check, InstructionAction.check] using h.2
      · intro d hd
        cases List.mem_singleton.mp hd
        exact h.1
    · rcases List.mem_cons.mp ha with rfl | h
      · rfl
      · exact reads _ h

theorem store (o : Origin) {t} (p : Place EarlyTy t) (s : LegacySSARead EarlyTy (EarlyLowering slice).literal t)
    (valid : placeValid (sliceLanguage slice) f.physical p = true)
    (read : s.formationOperand.check (sliceLanguage slice) [] = true) :
    f.ops [⟨o, .store p s⟩] := by
  refine f.ops_singleton ?_ (fun d h => List.not_mem_nil h |>.elim)
  change (s.formationOperand.check (sliceLanguage slice) f.physical && (placeValid (sliceLanguage slice) f.physical p && true) && true) = true
  have eq : s.formationOperand.check (sliceLanguage slice) f.physical =
      s.formationOperand.check (sliceLanguage slice) [] := by cases s <;> rfl
  rw [eq,read,valid]
  rfl

theorem write {env env' : EarlySSAEnv slice} {o t} {p : MemoryPlace EarlyTy t} {s stores}
    (img : LegacyWriteDest o p s env env' stores) (he : f.env env) (hp : f.place p)
    (read : s.formationOperand.check (sliceLanguage slice) [] = true) :
    f.ops stores ∧ f.env env' := by
  obtain ⟨pl, cls⟩ := p
  cases cls with
  | virtual =>
    obtain ⟨_,rfl,rfl⟩ := img
    exact ⟨nofun, f.env_set he hp.1 read⟩
  | materialized =>
    obtain ⟨rfl,rfl⟩ := img
    exact ⟨f.store o pl s (hp.2 rfl) read, he⟩

theorem paramStores {ms ss stores} (img : LegacyParamStores (lang := EarlyLowering slice) ms ss stores)
    (ps : ∀ p ∈ ms, f.place p.2) (args : reads ss) : f.ops stores := by
  induction img with
  | nil => exact nofun
  | consVirtual _ _ ih => exact ih (fun p h => ps p (.tail _ h)) (fun s h => args s (.tail _ h))
  | @consMaterialized t p s _ _ o pre _ physical cases' _ ih =>
    apply f.ops_append _ (ih (fun p h => ps p (.tail _ h)) (fun s h => args s (.tail _ h)))
    have valid := (ps _ (.head _)).2 physical
    have store := f.store o p.logical s valid (args _ (.head _))
    rcases cases' with rfl | rfl
    · exact store
    · apply f.ops_append (xs := [_]) _ store
      refine f.ops_singleton ?_ (fun d h => List.not_mem_nil h |>.elim)
      obtain ⟨_,found,_⟩ := placeValid_lookup (language := sliceLanguage slice) p.logical valid
      simp [legacyInstLocalOk, LegacySSAInst.formationFacts, InstructionFacts.check,InstructionAction.check,found]

end LocalFrame

def functionFrame (m : EarlyMem slice profile) (fn : FnId) (ls : LocalTypes EarlyTy) : LocalFrame slice :=
  ⟨ls, physicalLocals m.storage fn ls, m.signatures, m.declarations, profile.memoryTarget⟩

private theorem placeValid_of_lookup {language : CoreLanguage} {ls : LocalTypes language.operands.Ty}
    {t u : language.operands.Ty} (p : Place language.operands.Ty t) (look : AList.lookup ls p.root = some u)
    (resolved : p.path.foldlM language.fieldType u = some t) : placeValid language ls p = true := by
  simp [placeValid,look,resolved]

theorem functionFrame_place {m : EarlyMem slice profile} (wf : m.HandoffWF (language := sliceLanguage slice))
    {fn ls g} (hf : (fn,ls,g) ∈ m.functions) {b} (hb : b ∈ g.blocks.toList) {p} (hp : p ∈ MemoryBlock.promotionPlaces b) :
    (functionFrame m fn ls).place p.2 := by
  obtain ⟨tag, valid⟩ := wf.promotion.2.2.2.2.2 _ hf _ hb _ hp
  refine ⟨valid, fun physical => ?_⟩
  have src := promotionPlace_valid wf.promotion.1 hf hb hp
  obtain ⟨t,lookup,resolved⟩ := placeValid_lookup (language := sliceLanguage slice) p.2.logical src
  have nd : (List.map Prod.fst (physicalLocals m.storage fn ls)).Nodup :=
    (wf.tablesWF.2.2.2.2.2.2 _ _ _ hf).1.sublist ((List.filter_sublist ..).map Prod.fst)
  have keep : AList.lookup ((m.storage.lookup fn).getD []) p.2.logical.root = some .materialized :=
    tag.trans (congrArg some physical)
  have member : (p.2.logical.root, t) ∈ physicalLocals m.storage fn ls :=
    List.mem_filter.mpr ⟨AList.lookup_mem lookup, beq_iff_eq.mpr keep⟩
  have kept := AList.lookup_of_mem nd member
  change placeValid (sliceLanguage slice) (physicalLocals m.storage fn ls) p.2.logical = true
  exact placeValid_of_lookup (language := sliceLanguage slice) p.2.logical kept resolved

end Concrete.Memory.ReferenceSSA
