import Concrete.Memory.ReferenceLocalFormation
import Concrete.Memory.ReferenceSSAContinuations

namespace Concrete.Memory.ReferenceSSA
open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
variable {slice : Slice} {profile : Profile} (f : LocalFrame slice)

private theorem fresh_typed {types} {first} (valid : ∀ t ∈ types, f.valid t) :
    ∀ p ∈ (allocFreshParams types first).1, f.valid p.1 := by
  intro p hp
  apply valid p.1
  rw [← allocFreshParams_types types first]
  exact List.mem_map_of_mem (f := Sigma.fst) hp

private theorem fromSlots_typed {slots regs} (types : regs.map Sigma.fst = slots.map Prod.snd)
    (valid : ∀ p ∈ regs, f.valid p.1) : f.env (envFromSlots slots regs) := by
  constructor
  · intro r t v h
    obtain ⟨_,_,rfl,_,_⟩ := envFromSlots_some types h
    rfl
  · intro r t v h
    obtain ⟨_,reg,_,_,get⟩ := envFromSlots_some types h
    exact valid ⟨_,reg⟩ (List.mem_of_getElem? get)

private theorem bindParams_typed {env : EarlySSAEnv slice} (he : f.env env)
    (ps : List (Sigma (MemoryPlace EarlyTy))) (vs : List (Sigma (SSAValue EarlyTy)))
    (valid : ∀ v ∈ vs, f.valid v.1) :
    f.env (SSAEnv.bindParams env ps (vs.map fun v => ⟨v.1,.value v.2⟩)) := by
  induction ps generalizing vs with
  | nil => exact he
  | cons p ps ih =>
    cases vs with
    | nil => exact he
    | cons v vs =>
      obtain ⟨t,⟨pl,cls⟩⟩ := p
      have tail := ih vs (fun v h => valid v (.tail _ h))
      cases cls with
      | virtual => exact f.env_set tail (valid v (.head _)) rfl
      | materialized => exact tail

theorem makePlan_formed {m : EarlyMem slice profile} (wf : m.HandoffWF (language := sliceLanguage slice))
    {fn ls g} (hf : (fn,ls,g) ∈ m.functions) {b} (hb : b ∈ g.blocks.toList) (first : Nat) :
    let f := functionFrame m fn ls
    (∀ p ∈ (makePlan g b first).1.params, f.valid p.1) ∧ f.env (makePlan g b first).1.env := by
  let f := functionFrame m fn ls
  change (∀ p ∈ (makePlan g b first).1.params, f.valid p.1) ∧ f.env (makePlan g b first).1.env
  unfold makePlan
  split
  · have valid (t) (h : t ∈ b.params.map Sigma.fst) : f.valid t := by
      obtain ⟨p,hp,rfl⟩ := List.mem_map.mp h
      exact (functionFrame_place wf hf hb (List.mem_append_left _ (List.mem_append_left _ hp))).1
    have regs := fresh_typed (first := first) f valid
    have empty : f.env SSAEnv.empty := by
      constructor <;> intro _ _ _ impossible <;> cases impossible
    exact ⟨regs,bindParams_typed f empty _ _ regs⟩
  · have valid (t) (h : t ∈ (incomingSlots g b).map Prod.snd) : f.valid t := by
      obtain ⟨p,hp,rfl⟩ := List.mem_map.mp h
      exact (incomingSlot_valid wf hf hb hp).2
    have regs := fresh_typed (first := first) f valid
    exact ⟨regs,fromSlots_typed f (allocFreshParams_types _ first) regs⟩

theorem makePlan_envFormed {m : EarlyMem slice profile} (wf : m.HandoffWF (language := sliceLanguage slice))
    {fn ls g} (hf : (fn,ls,g) ∈ m.functions) {b} (hb : b ∈ g.blocks.toList) (first : Nat) :
    (functionFrame m fn ls).env (makePlan g b first).1.env := (makePlan_formed wf hf hb first).2

theorem LocalFrame.edgePlan (classes : AList PlaceId StorageClass) (env : EarlySSAEnv slice)
    (first : Nat) (he : f.env env) :
    let p := ReferenceSSA.edgePlan classes env first
    (∀ v ∈ p.params, f.valid v.1) ∧ LocalFrame.reads p.arguments ∧ f.env p.env := by
  let carried := carryBindings classes env none
  let slots := carried.map fun p => (p.1,p.2.1)
  have valid (t) (h : t ∈ slots.map Prod.snd) : f.valid t := by
    obtain ⟨pair,member,rfl⟩ := List.mem_map.mp h
    obtain ⟨p,hp,rfl⟩ := List.mem_map.mp member
    exact he.2 _ _ _ (carryBindings_mem (show p ∈ carried from hp)).2
  have typed := fresh_typed (first := first) f valid
  refine ⟨typed, ?_, fromSlots_typed f (allocFreshParams_types _ first) typed⟩
  intro a h
  obtain ⟨p,hp,rfl⟩ := List.mem_map.mp h
  exact he.1 _ _ _ (carryBindings_mem hp).2

theorem LocalFrame.continuation (classes : AList PlaceId StorageClass) (env : EarlySSAEnv slice)
    {t} (dst : MemoryPlace EarlyTy t) (wrapped : SSAValue EarlyTy t) (first : Nat)
    (he : f.env env) (ht : f.valid t) :
    let c := continuationPlan classes env dst wrapped first
    (∀ p ∈ c.params, f.valid p.1) ∧ LocalFrame.reads c.arguments ∧ f.env c.env := by
  let skip := if dst.storage = .virtual then some dst.logical.root else none
  let carried := carryBindings classes env skip
  let slots := carried.map fun p => (p.1,p.2.1)
  let regs := (allocFreshParams (slots.map Prod.snd) (first + 1)).1
  have valid (t) (h : t ∈ slots.map Prod.snd) : f.valid t := by
    obtain ⟨pair,member,rfl⟩ := List.mem_map.mp h
    change pair ∈ carried.map (fun p => (p.1,p.2.1)) at member
    obtain ⟨p,hp,rfl⟩ := List.mem_map.mp member
    exact he.2 _ _ _ (carryBindings_mem (show p ∈ carried from hp)).2
  have typed : ∀ p ∈ regs, f.valid p.1 := fresh_typed f valid
  refine ⟨fun p hp => ?_,fun a ha => ?_,?_⟩
  · rcases List.mem_cons.mp hp with rfl | h
    · exact ht
    · exact typed _ h
  · rcases List.mem_cons.mp ha with rfl | h
    · rfl
    · obtain ⟨p,hp,rfl⟩ := List.mem_map.mp h
      exact he.1 _ _ _ (carryBindings_mem hp).2
  · have full := fromSlots_typed f (allocFreshParams_types _ (first+1)) typed
    change f.env (if dst.storage = .virtual then
      (envFromSlots slots regs).set dst.logical.root ⟨t,.value ⟨first⟩⟩ else envFromSlots slots regs)
    split
    · exact f.env_set full ht rfl
    · exact full

end Concrete.Memory.ReferenceSSA
