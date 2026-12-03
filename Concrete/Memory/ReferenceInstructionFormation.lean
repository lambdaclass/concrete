import Concrete.Memory.ReferenceTermFormation
import Concrete.Memory.ReferencePlanFormation
import Concrete.Interfaces.Formation

namespace Concrete.Memory.ReferenceSSA
open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
variable {slice : Slice} (f : LocalFrame slice)

private theorem signature_no_addresses {lang : CoreLanguage} {d target op tys t addrs}
    (ok : opcodeSignatureOk lang d target op tys t addrs = true) : addrs = [] := by
  cases addrs with
  | nil => rfl
  | cons =>
    unfold opcodeSignatureOk at ok
    cases op <;> simp_all

theorem LocalFrame.ordinaryOp (o : Origin) {code ts t} (sv : LegacySSAValue EarlyTy t)
    (op : (EarlyLowering slice).operation code ts t) (args : Args (LegacySSARead EarlyTy (EarlyLowering slice).literal) ts)
    (addresses : List (Sigma (MemoryPlace EarlyTy))) {dst mArgs checks}
    (formed : (MemoryInst.op dst op mArgs checks addresses).formationFacts.check (sliceLanguage slice)
      f.declarations f.target f.signatures f.source = true) (valid : f.valid t) (reads : LocalFrame.reads args.toReads) :
    f.ops [⟨o,.op sv op args (addresses.map fun p => ⟨p.1,p.2.logical⟩)⟩] := by
  have sig := (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp formed).2).1
  obtain empty := signature_no_addresses sig
  cases addresses with
  | cons => cases empty
  | nil =>
    apply f.ops_singleton
    · apply (legacyInstLocalOk_eq (sliceLanguage slice) (lang := EarlyLowering slice) f.declarations f.target f.signatures f.physical _).trans
      change (args.toReads.all _ && (opcodeSignatureOk (sliceLanguage slice) f.declarations f.target code ts t [] && true)) = true
      exact Bool.and_eq_true_iff.mpr ⟨List.all_eq_true.mpr reads,Bool.and_eq_true_iff.mpr ⟨sig,rfl⟩⟩
    · intro d hd; cases List.mem_singleton.mp hd; exact valid

theorem LocalFrame.overflow (o : Origin) (t : IntTy) (dst : LegacySSAValue EarlyTy (.scalar (.int t)))
    (flag : LegacySSAValue EarlyTy (.scalar .bool)) (l r : LegacySSARead EarlyTy (EarlyLowering slice).literal (.scalar (.int t)))
    (left : l.formationOperand.check (sliceLanguage slice) [] = true)
    (right : r.formationOperand.check (sliceLanguage slice) [] = true) :
    f.ops [⟨o,.addWithOverflow t dst flag l r⟩] := by
  apply f.ops_singleton
  · apply (legacyInstLocalOk_eq (sliceLanguage slice) (lang := EarlyLowering slice) f.declarations f.target f.signatures f.physical _).trans
    apply Bool.and_eq_true_iff.mpr
    constructor
    · exact Bool.and_eq_true_iff.mpr ⟨left,Bool.and_eq_true_iff.mpr ⟨right,rfl⟩⟩
    · change ((some (CTy.int t) == some (.int t)) && (some CTy.bool == some .bool)) = true
      simp
  · intro d h
    rcases List.mem_cons.mp h with rfl | h
    · rfl
    · cases List.mem_singleton.mp h; rfl

theorem LocalFrame.writeBindings {o mb sb env env' stores} (img : LegacyWriteBindings (lang := EarlyLowering slice) o mb sb env env' stores)
    (he : f.env env) (places : ∀ b ∈ mb, f.place b.2.2) :
    f.ops stores ∧ f.env env' ∧ mb.map (fun b => (b.1,b.2.1)) = sb.map (fun b => (b.1,b.2.1)) ∧
    ∀ b ∈ sb, f.valid b.2.1 := by
  induction img with
  | nil => exact ⟨nofun,he,rfl,nofun⟩
  | cons write _ ih =>
    have one := f.write write he (places _ (.head _)) rfl
    obtain ⟨ops,env,fields,valid⟩ := ih one.2 (fun p hp => places p (.tail _ hp))
    refine ⟨f.ops_append one.1 ops,env,congrArg (_ :: ·) fields,fun b h => ?_⟩
    rcases List.mem_cons.mp h with rfl | h
    · exact (places _ (.head _)).1
    · exact valid _ h

theorem LocalFrame.destructure (o : Origin) {t} (src : MemoryPlace EarlyTy t) (agg : LegacySSAAggregate EarlyTy t)
    {mb sb} (formed : (MemoryInst.destructure (lang := EarlyLowering slice) src mb).formationFacts.check
      (sliceLanguage slice) f.declarations f.target f.signatures f.source = true)
    (backing : match agg with | .register _ => True | .materialized p => placeValid (sliceLanguage slice) f.physical p = true)
    (fields : mb.map (fun b => (b.1,b.2.1)) = sb.map (fun b : FieldId × Sigma (LegacySSAValue EarlyTy) => (b.1,b.2.1)))
    (valid : ∀ b ∈ sb, f.valid b.2.1) : f.ops [⟨o,.destructure agg sb⟩] := by
  have checked := (Bool.and_eq_true_iff.mp formed).2
  apply f.ops_singleton
  · change (LegacySSAInst.destructure (lang := EarlyLowering slice) agg sb).formationFacts.check (sliceLanguage slice) f.declarations f.target f.signatures f.physical = true
    unfold InstructionFacts.check
    apply Bool.and_eq_true_iff.mpr
    constructor
    · cases agg with
      | register => rfl
      | materialized => exact Bool.and_eq_true_iff.mpr ⟨backing,rfl⟩
    · change (InstructionAction.destructure t (sb.map _)).check (sliceLanguage slice) f.declarations f.target f.signatures f.physical = true
      rw [← fields]
      exact checked
  · intro d hd
    obtain ⟨b,hb,rfl⟩ := List.mem_map.mp hd
    exact valid b hb

theorem LocalFrame.call (o : Origin) (fn : FnId) (dst : Option (Sigma (LegacySSAValue EarlyTy)))
    (args : List (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal))) {md ma ck}
    (formed : (MemoryInst.call (lang := EarlyLowering slice) fn md ma ck).formationFacts.check
      (sliceLanguage slice) f.declarations f.target f.signatures f.source = true)
    (reads : LocalFrame.reads args) (argTypes : ma.map Sigma.fst = args.map Sigma.fst)
    (result : md.map Sigma.fst = dst.map Sigma.fst) (valid : ∀ d ∈ dst.toList, f.valid d.1) :
    f.ops [⟨o,.call fn dst args⟩] := by
  have checked := (Bool.and_eq_true_iff.mp formed).2
  apply f.ops_singleton
  · apply (legacyInstLocalOk_eq (sliceLanguage slice) (lang := EarlyLowering slice) f.declarations f.target f.signatures f.physical _).trans
    apply Bool.and_eq_true_iff.mpr
    refine ⟨List.all_eq_true.mpr reads,?_⟩
    change (InstructionAction.call fn (args.map Sigma.fst) (dst.map Sigma.fst)).check (sliceLanguage slice) f.declarations f.target f.signatures f.physical = true
    rw [← argTypes, ← result]
    exact checked
  · cases dst with
    | none => exact nofun
    | some d =>
      intro defn h
      cases List.mem_singleton.mp h
      exact valid d (.head _)

end Concrete.Memory.ReferenceSSA
