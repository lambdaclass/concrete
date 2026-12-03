import Concrete.Memory.ReferenceLocalFormation

namespace Concrete.Memory.ReferenceSSA
open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

namespace LocalFrame
variable {slice : Slice} (f : LocalFrame slice)

def block (b : EarlySSABlock slice) : Prop :=
  (∀ p ∈ b.params, f.valid p.1) ∧ f.ops b.body ∧ reads (LegacyRegTerminator.ofSSA b.ending).reads

def segment (s : LoweredSegment slice) : Prop :=
  f.ops s.body ∧ reads (LegacyRegTerminator.ofSSA s.ending).reads ∧ ∀ b ∈ s.extraBlocks, f.block b

theorem prependOps {s : LoweredSegment slice} (tail : f.segment s)
    {xs} (front : f.ops xs) (boundaries : List Origin) :
    f.segment ⟨xs ++ s.body,s.ending,boundaries,s.extraBlocks,s.nextReg,s.nextBlock⟩ :=
  ⟨f.ops_append front tail.1,tail.2⟩

theorem unchanged {s : LoweredSegment slice} (tail : f.segment s) (boundaries : List Origin) :
    f.segment ⟨s.body,s.ending,boundaries,s.extraBlocks,s.nextReg,s.nextBlock⟩ := tail

theorem lifetime {r} (physical : (AList.lookup f.physical r).isSome = true) (origin : Origin) :
    f.ops [⟨origin,.beginLifetime r⟩] ∧ f.ops [⟨origin,.endLifetime r⟩] := by
  constructor <;> apply f.ops_singleton <;> first | exact physical | exact nofun

theorem forget_env {env : EarlySSAEnv slice} (h : f.env env) (r : PlaceId) :
    f.env (fun k => if k = r then none else env k) := by
  constructor
  all_goals intro k t v lookup; dsimp only at lookup; split at lookup <;> try contradiction
  · exact h.1 _ _ _ lookup
  · exact h.2 _ _ _ lookup

theorem splitSegment (seg : LoweredSegment slice) (tail : f.segment seg)
    (t : IntTy) (o : Origin) (nr nb : Nat) (d : MemoryPlace EarlyTy (.scalar (.int t)))
    (cs : AList PlaceId StorageClass) (env : EarlySSAEnv slice)
    (l r : LegacySSARead EarlyTy (EarlyLowering slice).literal (.scalar (.int t))) {ls rs stores}
    (left : f.ops ls) (right : f.ops rs) (writes : f.ops stores)
    (added : f.ops [⟨o,.addWithOverflow t ⟨nr⟩ ⟨nr+1⟩ l r⟩])
    (params : ∀ p ∈ (continuationPlan cs env d ⟨nr⟩ (nr+2)).params, f.valid p.1)
    (args : reads (continuationPlan cs env d ⟨nr⟩ (nr+2)).arguments) :
    let c := continuationPlan cs env d ⟨nr⟩ (nr+2)
    let guard : EarlySSATerm slice := .branch (.value ⟨nr+1⟩) ⟨⟨nb⟩,[]⟩ ⟨⟨nb+1⟩,c.arguments⟩
    let trap : EarlySSABlock slice := ⟨⟨nb⟩,[],[],.trap .overflow o,[]⟩
    let cont : EarlySSABlock slice := ⟨⟨nb+1⟩,c.params,stores++seg.body,seg.ending,seg.boundaryOrigins⟩
    f.segment ⟨ls ++ rs ++ [⟨o,.addWithOverflow t ⟨nr⟩ ⟨nr+1⟩ l r⟩],guard,[],trap :: cont :: seg.extraBlocks,seg.nextReg,seg.nextBlock⟩ := by
  refine ⟨f.ops_append (f.ops_append left right) added,?_,?_⟩
  · intro s h
    obtain (rfl | h) := List.mem_cons.mp h
    · rfl
    · exact args s h
  · intro b h
    obtain (rfl | h) := List.mem_cons.mp h
    · exact ⟨nofun,nofun,nofun⟩
    obtain (rfl | h) := List.mem_cons.mp h
    · exact ⟨params,f.ops_append writes tail.1,tail.2.1⟩
    · exact tail.2.2 b h

end LocalFrame
end Concrete.Memory.ReferenceSSA
