import Concrete.Memory.ReferenceBindings
import Concrete.Memory.ReferenceSSAContinuations
import Concrete.Memory.Promotion

/-! Simulation of typed binding facts during constructive promotion. -/

namespace Concrete.Memory.ReferenceSSA

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

variable {slice : Slice}

abbrev Facts := PlaceId → EarlyTy → Prop

structure Available (classes : AList PlaceId StorageClass) (env : EarlySSAEnv slice) (facts : Facts) : Prop where
  covers : Covers env facts
  stored : ∀ r t, facts r t → AList.lookup classes r = some .virtual
  formed : SSAEnv.LiteralsFormed (language := sliceLanguage slice) env

def Classified (classes : AList PlaceId StorageClass) (ps : List (Sigma (MemoryPlace EarlyTy))) : Prop :=
  ∀ p ∈ ps, AList.lookup classes p.2.logical.root = some p.2.storage ∧
    (p.2.storage = .virtual → p.2.logical.path = [])

theorem Classified.whole {classes ps} (h : Classified classes ps) : WholeVirtual ps :=
  fun p hp => (h p hp).2

theorem Available.after_read {cs} {env : EarlySSAEnv slice} {facts} (av : Available cs env facts)
    {ty} (r : MemoryRead EarlyTy (EarlyLowering slice).literal ty) :
    Available cs env (BindingEvent.after facts r.bindingEvents) :=
  ⟨av.covers.after_read r, fun k t h => av.stored k t (after_read_subset r facts k t h), av.formed⟩

theorem Available.after_reads {cs} {env : EarlySSAEnv slice} {facts} (av : Available cs env facts)
    (rs : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))) :
    Available cs env (BindingEvent.after facts (rs.flatMap fun r => r.2.bindingEvents)) := by
  induction rs generalizing facts with
  | nil => exact av
  | cons r rs ih =>
    rw [List.flatMap_cons, BindingEvent.after_append]
    exact ih (av.after_read r.2)

theorem Available.set {cs} {env : EarlySSAEnv slice} {facts} (av : Available cs env facts)
    {r ty} {s : SSARead EarlyTy (EarlyLowering slice).literal ty}
    (stored : AList.lookup cs r = some .virtual)
    (formed : s.formationOperand.check (sliceLanguage slice) [] = true) :
    Available cs (env.set r ⟨ty,s⟩) (BindingEvent.after facts [.write r ty]) := by
  refine ⟨?_,?_,av.formed.set formed⟩
  · intro k t h
    change (if r = k then ty = t else facts k t) at h
    by_cases eq : r = k
    · subst k; rw [ite_eq_left rfl] at h; subst t; exact ⟨s,by simp [SSAEnv.set]⟩
    · simpa [SSAEnv.set,Ne.symm eq] using av.covers k t (by simpa [eq] using h)
  · intro k t h
    change (if r = k then ty = t else facts k t) at h
    by_cases eq : r = k
    · exact eq ▸ stored
    · exact av.stored k t (by simpa [eq] using h)

theorem Available.forget {cs} {env : EarlySSAEnv slice} {facts} (av : Available cs env facts) (r : PlaceId) :
    Available cs (fun k => if k = r then none else env k) (BindingEvent.after facts [.forget r]) := by
  refine ⟨?_,?_,?_⟩
  · intro k t h
    change (if r = k then False else facts k t) at h
    by_cases eq : r = k <;> simp [eq] at h
    simpa [Ne.symm eq] using av.covers k t h
  · intro k t h
    change (if r = k then False else facts k t) at h
    split at h <;> first | contradiction | exact av.stored k t h
  · intro k t s h
    dsimp only at h
    split at h <;> first | contradiction | exact av.formed k t s h

theorem lowerWrite_total {cs} {env : EarlySSAEnv slice} {facts} (av : Available cs env facts)
    (o : Origin) {ty} (d : MemoryPlace EarlyTy ty) (s : SSARead EarlyTy (EarlyLowering slice).literal ty)
    (ok : AList.lookup cs d.logical.root = some d.storage ∧ (d.storage = .virtual → d.logical.path = []))
    (formed : s.formationOperand.check (sliceLanguage slice) [] = true) :
    ∃ stores env', lowerWrite o env d s = .ok (stores,env') ∧ Available cs env' (BindingEvent.after facts d.bindingWrites) := by
  obtain ⟨p,cls⟩ := d
  cases cls with
  | materialized => exact ⟨_,_,rfl,av⟩
  | virtual =>
    refine ⟨[],env.set p.root ⟨ty,s⟩,?_,av.set ok.1 formed⟩
    simp [lowerWrite,show p.path = [] from ok.2 rfl]

theorem lowerDestructureBindings_total {cs} {env : EarlySSAEnv slice} {facts} (av : Available cs env facts)
    (o : Origin) (ds : List (FieldId × Sigma (MemoryPlace EarlyTy))) (first : Nat)
    (ok : Classified cs (ds.map Prod.snd)) :
    ∃ bs stores env' nr, lowerDestructureBindings o env ds first = .ok (bs,stores,env',nr) ∧
      Available cs env' (BindingEvent.after facts (ds.flatMap fun d => d.2.2.bindingWrites)) := by
  induction ds generalizing env facts first with
  | nil => exact ⟨[],[],env,first,rfl,av⟩
  | cons d ds ih =>
    obtain ⟨field,ty,d⟩ := d
    obtain ⟨stores1,mid,write,avail⟩ := lowerWrite_total av o d (.value ⟨first⟩) (ok _ (.head _)) rfl
    obtain ⟨bs,stores2,final,nr,tail,done⟩ := ih avail (first+1) (fun p h => ok p (.tail _ h))
    refine ⟨(field,⟨ty,⟨first⟩⟩)::bs,stores1++stores2,final,nr,?_,?_⟩
    · simp [lowerDestructureBindings,write,tail,bind,Except.bind,pure,Except.pure]
    · simpa only [List.flatMap_cons,BindingEvent.after_append] using done

private theorem carried_keys {env : EarlySSAEnv slice} {skip : Option PlaceId}
    (cs : AList PlaceId StorageClass) : (List.map Prod.fst (carryBindings cs env skip)).Sublist (List.map Prod.fst cs) := by
  induction cs with
  | nil => exact .slnil
  | cons c cs ih =>
    obtain ⟨r,cls⟩ := c
    by_cases eq : skip = some r
    · simpa only [carryBindings,List.filterMap_cons,beq_iff_eq.mpr eq,↓reduceIte,List.map_cons] using ih.cons r
    · cases found : env r with
      | none => simpa only [carryBindings,List.filterMap_cons,beq_false_of_ne eq,Bool.false_eq_true,↓reduceIte,found,Option.map_none,List.map_cons] using ih.cons r
      | some val => simpa only [carryBindings,List.filterMap_cons,beq_false_of_ne eq,Bool.false_eq_true,↓reduceIte,found,Option.map_some,List.map_cons] using ih.cons_cons r

theorem Available.continuation {cs} {env : EarlySSAEnv slice} {facts} (av : Available cs env facts)
    (nd : (List.map Prod.fst cs).Nodup) {ty} (d : MemoryPlace EarlyTy ty) (wrapped : SSAValue EarlyTy ty)
    (first : Nat) (stored : AList.lookup cs d.logical.root = some d.storage) :
    Available cs (continuationPlan cs env d wrapped first).env (BindingEvent.after facts d.bindingWrites) := by
  let skip := if d.storage = .virtual then some d.logical.root else none
  let carried := carryBindings cs env skip
  let slots := carried.map (fun (r,v) => (r,v.1))
  let extra := (allocFreshParams (slots.map Prod.snd) (first+1)).1
  let rest : EarlySSAEnv slice := envFromSlots slots extra
  let live := fun r t => facts r t ∧ skip ≠ some r
  have types : extra.map Sigma.fst = slots.map Prod.snd := allocFreshParams_types ..
  have restOk : Available cs rest live := by
    refine ⟨?_,fun r t h => av.stored r t h.1,?_⟩
    · intro r t h
      obtain ⟨v,hv⟩ := av.covers r t h.1
      have hr := AList.lookup_mem (av.stored r t h.1)
      have member : (r,(⟨t,v⟩ : Sigma (SSARead EarlyTy (EarlyLowering slice).literal))) ∈ carried := by
        apply List.mem_filterMap.mpr
        exact ⟨(r,.virtual),hr,by simp [beq_false_of_ne h.2,hv]⟩
      have inSlots : (r,t) ∈ slots := List.mem_map.mpr ⟨_,member,rfl⟩
      obtain ⟨i,hi⟩ := List.mem_iff_getElem?.mp inSlots
      have keys : (slots.map Prod.fst).Nodup := by
        simpa [slots,List.map_map,Function.comp_def] using nd.sublist (carried_keys (env := env) (skip := skip) cs)
      obtain ⟨val,_,hit⟩ := envFromSlots_getElem (slice := slice) keys types hi
      exact ⟨.value val,hit⟩
    · intro r t v hit
      obtain ⟨_,pv,rfl,_,_⟩ := envFromSlots_some types hit
      rfl
  cases hs : d.storage with
  | virtual =>
    have write : d.bindingWrites = [.write d.logical.root ty] := by cases d; simp_all [MemoryPlace.bindingWrites]; rfl
    have eq : BindingEvent.after facts [.write d.logical.root ty] = BindingEvent.after live [.write d.logical.root ty] := by
      funext r t; change (if d.logical.root = r then ty = t else facts r t) = (if d.logical.root = r then ty = t else facts r t ∧ skip ≠ some r)
      by_cases e : d.logical.root = r <;> simp [skip,hs,e]
    rw [write,eq]
    simpa only [rest,extra,slots,carried,skip,continuationPlan,hs,↓reduceIte] using restOk.set (ty := ty) (hs ▸ stored) (s := .value ⟨first⟩) rfl
  | materialized =>
    have eq : live = facts := by funext r t; simp [live,skip,hs]
    have write : d.bindingWrites = [] := by cases d; simp_all [MemoryPlace.bindingWrites]; rfl
    rw [write]
    change Available cs _ facts
    rw [← eq]
    simpa only [rest,extra,slots,carried,skip,continuationPlan,hs,reduceCtorEq,↓reduceIte] using restOk

end Concrete.Memory.ReferenceSSA
