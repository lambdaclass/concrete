import Concrete.Memory.ReferenceSSAEdges

/-! The overflow continuation receives the wrapped result and every carried rooted
value through its own parameter list. -/

namespace Concrete.Memory.ReferenceSSA

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

private theorem carryBindings_mem {slice : Slice} {classes : AList PlaceId StorageClass} {env : EarlySSAEnv slice}
    {skip : Option PlaceId} {r v} (h : (r,v) ∈ carryBindings classes env skip) :
    skip ≠ some r ∧ env r = some v := by
  obtain ⟨⟨root, cls⟩, _, eq⟩ := List.mem_filterMap.mp h
  dsimp only at eq
  split at eq <;> try contradiction
  rename_i ne
  cases got : env root with
  | none => simp [got] at eq
  | some val =>
    simp only [got, Option.map_some, Option.some.injEq, Prod.mk.injEq] at eq
    rcases eq with ⟨rfl,rfl⟩
    exact ⟨fun e => ne (beq_iff_eq.mpr e), got⟩

theorem continuation_types {slice : Slice} (classes : AList PlaceId StorageClass) (env : EarlySSAEnv slice)
    {ty} (dst : MemoryPlace EarlyTy ty) (w : SSAValue EarlyTy ty) (first : Nat) :
    let c := continuationPlan classes env dst w first
    c.arguments.map Sigma.fst = c.params.map Sigma.fst := by
  simp [continuationPlan, allocFreshParams_types, List.map_map, Function.comp_def]

theorem continuation_transfer {slice : Slice} (classes : AList PlaceId StorageClass) (env : EarlySSAEnv slice)
    {ty} (dst : MemoryPlace EarlyTy ty) (w : SSAValue EarlyTy ty) (first : Nat)
    (block : EarlySSABlock slice) (id : BlockId) (eqId : block.id = id)
    (params : block.params = (continuationPlan classes env dst w first).params) :
    let before := if dst.storage = .virtual then env.set dst.logical.root ⟨ty, .value w⟩ else env
    let c := continuationPlan classes env dst w first
    EdgeTransfersEnv before ⟨id, c.arguments⟩ block c.env := by
  dsimp only
  refine ⟨eqId, params ▸ continuation_types .., ?_⟩
  intro root resultTy targetRead found
  let skip := if dst.storage = .virtual then some dst.logical.root else none
  let carried := carryBindings classes env skip
  let slots := carried.map (fun (r, v) => (r, v.1))
  let extra := (allocFreshParams (slots.map Prod.snd) (first + 1)).1
  let restEnv : EarlySSAEnv slice := envFromSlots slots extra
  have tyEq : extra.map Sigma.fst = slots.map Prod.snd := allocFreshParams_types .. 
  change (if dst.storage = .virtual then restEnv.set dst.logical.root ⟨ty, .value ⟨first⟩⟩ else restEnv)
      root = some ⟨resultTy, targetRead⟩ at found
  have tail (inRest : restEnv root = some ⟨resultTy, targetRead⟩) :
      ∃ (i : Nat) (pv : SSAValue EarlyTy resultTy) (av : SSARead EarlyTy (EarlyLowering slice).literal resultTy),
        targetRead = .value pv ∧ extra[i]? = some ⟨resultTy, pv⟩ ∧
        (carried.map Prod.snd)[i]? = some ⟨resultTy, av⟩ ∧ env root = some ⟨resultTy, av⟩ ∧ skip ≠ some root := by
    obtain ⟨i,v,readEq,hs,hp⟩ := envFromSlots_some tyEq inRest
    have hsi : (carried.map (fun (r,v) => (r,v.1)))[i]? = some (root,resultTy) := hs
    rw [List.getElem?_map] at hsi
    cases e : carried[i]? with
    | none => simp [e] at hsi
    | some x =>
      rcases x with ⟨r, t, a⟩
      simp only [e, Option.map_some, Option.some.injEq, Prod.mk.injEq] at hsi
      rcases hsi with ⟨rfl,rfl⟩
      have h := carryBindings_mem (List.mem_of_getElem? e)
      exact ⟨i,v,a,readEq,hp,by simp [e],h.2,h.1⟩
  rw [params]
  cases hst : dst.storage with
  | virtual =>
    simp only [hst, ↓reduceIte] at found ⊢
    by_cases eq : root = dst.logical.root
    · subst root
      simp only [SSAEnv.set, ↓reduceIte, Option.some.injEq] at found
      cases found
      exact .inl ⟨0,⟨first⟩, .value w,rfl,rfl,rfl, by simp [SSAEnv.set]⟩
    · simp only [SSAEnv.set,eq,↓reduceIte] at found
      obtain ⟨i,p,a,hp,hpi,hai,has,_⟩ := tail found
      exact .inl ⟨i+1,p,a,hp,hpi,hai,by simpa [SSAEnv.set,eq] using has⟩
  | materialized =>
    simp only [hst, reduceCtorEq, ↓reduceIte] at found ⊢
    obtain ⟨i,p,a,hp,hpi,hai,has,_⟩ := tail found
    exact .inl ⟨i+1,p,a,hp,hpi,hai,has⟩

end Concrete.Memory.ReferenceSSA
