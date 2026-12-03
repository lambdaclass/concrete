import Concrete.Memory.ReferenceSSAEdges

/-! The overflow continuation receives the wrapped result and every carried rooted
value through its own parameter list. -/

namespace Concrete.Memory.ReferenceSSA

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

theorem continuation_types {slice : Slice} (classes : AList PlaceId StorageClass) (env : EarlySSAEnv slice)
    {ty} (dst : MemoryPlace EarlyTy ty) (w : LegacySSAValue EarlyTy ty) (first : Nat) :
    let c := continuationPlan classes env dst w first
    c.arguments.map Sigma.fst = c.params.map Sigma.fst := by
  simp [continuationPlan, allocFreshParams_types, List.map_map, Function.comp_def]

theorem continuation_transfer {slice : Slice} (classes : AList PlaceId StorageClass) (env : EarlySSAEnv slice)
    {ty} (dst : MemoryPlace EarlyTy ty) (w : LegacySSAValue EarlyTy ty) (first : Nat)
    (block : EarlySSABlock slice) (id : BlockId) (eqId : block.id = id)
    (params : block.params = (continuationPlan classes env dst w first).params) :
    let before := if dst.storage = .virtual then env.set dst.logical.root ⟨ty, .value w⟩ else env
    let c := continuationPlan classes env dst w first
    LegacyEdgeTransfersEnv before ⟨id, c.arguments⟩ block c.env := by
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
      ∃ (i : Nat) (pv : LegacySSAValue EarlyTy resultTy) (av : LegacySSARead EarlyTy (EarlyLowering slice).literal resultTy),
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
      simp only [LegacySSAEnv.set, ↓reduceIte, Option.some.injEq] at found
      cases found
      exact ⟨0,⟨first⟩, .value w,rfl,rfl,rfl, by simp [LegacySSAEnv.set]⟩
    · simp only [LegacySSAEnv.set,eq,↓reduceIte] at found
      obtain ⟨i,p,a,hp,hpi,hai,has,_⟩ := tail found
      exact ⟨i+1,p,a,hp,hpi,hai,by simpa [LegacySSAEnv.set,eq] using has⟩
  | materialized =>
    simp only [hst, reduceCtorEq, ↓reduceIte] at found ⊢
    obtain ⟨i,p,a,hp,hpi,hai,has,_⟩ := tail found
    exact ⟨i+1,p,a,hp,hpi,hai,has⟩

end Concrete.Memory.ReferenceSSA
