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
  formed : LegacySSAEnv.LiteralsFormed (language := sliceLanguage slice) env

def Classified (classes : AList PlaceId StorageClass) (ps : List (Sigma (MemoryPlace EarlyTy))) : Prop :=
  (∀ p ∈ ps, AList.lookup classes p.2.logical.root = some p.2.storage) ∧ WholeVirtual ps

theorem Classified.whole {classes ps} (h : Classified classes ps) : WholeVirtual ps :=
  h.2

theorem Classified.place {classes ps} (h : Classified classes ps) (p) (member : p ∈ ps) :
    AList.lookup classes p.2.logical.root = some p.2.storage ∧
      (p.2.storage = .virtual → p.2.logical.path = []) :=
  ⟨h.1 p member, h.whole p member⟩

theorem Classified.mono {classes ps qs} (h : Classified classes ps) (subset : qs ⊆ ps) :
    Classified classes qs :=
  ⟨fun p hp => h.1 p (subset hp), fun p hp => h.whole p (subset hp)⟩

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
    {r ty} {s : LegacySSARead EarlyTy (EarlyLowering slice).literal ty}
    (stored : AList.lookup cs r = some .virtual)
    (formed : s.formationOperand.check (sliceLanguage slice) [] = true) :
    Available cs (env.set r ⟨ty,s⟩) (BindingEvent.after facts [.write r ty]) := by
  refine ⟨?_,?_,av.formed.set formed⟩
  · intro k t h
    change (if r = k then ty = t else facts k t) at h
    by_cases eq : r = k
    · subst k; rw [ite_eq_left rfl] at h; subst t; exact ⟨s,by simp [LegacySSAEnv.set]⟩
    · simpa [LegacySSAEnv.set,Ne.symm eq] using av.covers k t (by simpa [eq] using h)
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
    (o : Origin) {ty} (d : MemoryPlace EarlyTy ty) (s : LegacySSARead EarlyTy (EarlyLowering slice).literal ty)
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
    obtain ⟨stores1,mid,write,avail⟩ := lowerWrite_total av o d (.value ⟨first⟩) (ok.place _ (.head _)) rfl
    obtain ⟨bs,stores2,final,nr,tail,done⟩ := ih avail (first+1) (ok.mono fun _ h => .tail _ h)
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

private theorem carried_available {cs} {env : EarlySSAEnv slice} {facts} (av : Available cs env facts)
    (nd : (List.map Prod.fst cs).Nodup) (skip : Option PlaceId) (first : Nat) :
    let carried := carryBindings cs env skip
    let slots := carried.map (fun (r,v) => (r,v.1))
    let extra := (allocFreshParams (slots.map Prod.snd) first).1
    Available (slice := slice) cs (envFromSlots slots extra) (fun r t => facts r t ∧ skip ≠ some r) := by
  dsimp only
  let carried := carryBindings cs env skip
  let slots := carried.map (fun (r,v) => (r,v.1))
  have types := allocFreshParams_types (slots.map Prod.snd) first
  refine ⟨?_,fun r t h => av.stored r t h.1,?_⟩
  · intro r t h
    obtain ⟨v,hv⟩ := av.covers r t h.1
    have hr := AList.lookup_mem (av.stored r t h.1)
    have member : (r,(⟨t,v⟩ : Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal))) ∈ carried := by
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

theorem Available.continuation {cs} {env : EarlySSAEnv slice} {facts} (av : Available cs env facts)
    (nd : (List.map Prod.fst cs).Nodup) {ty} (d : MemoryPlace EarlyTy ty) (wrapped : LegacySSAValue EarlyTy ty)
    (first : Nat) (stored : AList.lookup cs d.logical.root = some d.storage) :
    Available cs (continuationPlan cs env d wrapped first).env (BindingEvent.after facts d.bindingWrites) := by
  let skip := if d.storage = .virtual then some d.logical.root else none
  let carried := carryBindings cs env skip
  let slots := carried.map (fun (r,v) => (r,v.1))
  let extra := (allocFreshParams (slots.map Prod.snd) (first+1)).1
  let rest : EarlySSAEnv slice := envFromSlots slots extra
  let live := fun r t => facts r t ∧ skip ≠ some r
  have restOk : Available cs rest live := carried_available av nd skip (first+1)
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

theorem Available.edgePlan {cs} {env : EarlySSAEnv slice} {facts} (av : Available cs env facts)
    (roots : List PlaceId) (first : Nat) :
    Available cs (edgePlan roots env first).env (fun r t => facts r t ∧ r ∈ roots) := by
  let carried := captureBindings roots env
  let slots := carried.map fun (r,v) => (r,v.1)
  have types := allocFreshParams_types (slots.map Prod.snd) first
  refine ⟨?_,fun r t h => av.stored r t h.1,?_⟩
  · intro r t h
    obtain ⟨v,hit⟩ := av.covers r t h.1
    have member := captureBindings_mem.mpr ⟨h.2,hit⟩
    obtain ⟨i,found⟩ := List.mem_iff_getElem?.mp member
    have slot : slots[i]? = some (r,t) := by simp [slots,carried,found]
    have keys : (slots.map Prod.fst).Nodup := by
      simpa [slots,carried,List.map_map,Function.comp_def] using captureBindings_unique roots env
    obtain ⟨reg,_,localHit⟩ := envFromSlots_getElem keys types slot
    exact ⟨.value reg,localHit⟩
  · intro r t v h
    obtain ⟨_,_,rfl,_,_⟩ := envFromSlots_some types h
    rfl

theorem lowerTerm_total {profile : Profile} {m : Interfaces.Memory (EarlyLowering slice) profile}
    (wf : m.HandoffWF (language := sliceLanguage slice)) {fn ls g} (hf : (fn, ls, g) ∈ m.functions)
    {b : EarlyMemBlock slice} (hb : b ∈ g.blocks.toList) (origin : Origin) (env : EarlySSAEnv slice)
    {cs facts} (av : Available cs env facts) (ready : TermReady g facts b.ending)
    (next block : Nat) :
    ∃ seg, lowerTerm g (computeBlockPlans g).1 (some origin) env b.ending next block = .ok seg := by
  have edgeTotal {e} (he : e ∈ b.ending.successors) (n k : Nat) {fs} (available : Available cs env fs)
      (args : BindingEvent.Ready fs (e.arguments.flatMap fun a => a.2.bindingEvents))
      (paths : WholeVirtual (e.arguments.flatMap fun a => a.2.promotionPlaces))
      (supplies : ∀ r t, (r,t) ∈ g.incomingBindings (sliceLanguage slice).operands.isCopy e.target →
        BindingEvent.after fs (e.arguments.flatMap fun a => a.2.bindingEvents) r t) :
      ∃ result, lowerEdgeBlock g (computeBlockPlans g).1 (some origin) env e n k = .ok result := by
    let plans := (computeBlockPlans g).1
    let needed := edgeInputs plans e
    let fs' := fun r t => fs r t ∧ r ∈ needed
    let events := e.arguments.flatMap fun a => a.2.bindingEvents
    have args' : BindingEvent.Ready fs' events := by
      intro r t
      by_cases hit : r ∈ needed
      · simpa only [fs',hit,and_true] using args r t
      · apply BindingEvent.ready_of_no_read
        intro used
        exact hit (List.mem_append_left _ (List.mem_filterMap.mpr ⟨.read r t,used,rfl⟩))
    have supplies' (r t) (h : (r,t) ∈ g.incomingBindings (sliceLanguage slice).operands.isCopy e.target) :
        BindingEvent.after fs' events r t := by
      have cfg := (wf.tablesWF.2.2.2.2.2.2 _ _ _ hf).2.1
      obtain ⟨dst,hd,id,_⟩ := cfg.2.2 b hb e he
      obtain ⟨first,found⟩ := lookupPlan_buildBlockPlansAux (g := g) cfg.1 hd 0
      have hin : (r,t) ∈ g.incomingBindings (sliceLanguage slice).operands.isCopy dst.id := id ▸ h
      let incoming : Facts := fun k v => (k,v) ∈ g.incomingBindings (sliceLanguage slice).operands.isCopy dst.id
      have survives : ∃ u, BindingEvent.after incoming (dst.params.reverse.flatMap fun p => p.2.bindingWrites) r u := by
        cases lookup : AList.lookup (virtualParamsOf dst.params) r with
        | none => exact ⟨t,(after_params dst.params incoming r t).mpr (by rw [lookup]; exact hin)⟩
        | some u => exact ⟨u,(after_params dst.params incoming r u).mpr (by rw [lookup])⟩
      obtain ⟨u,afterParams⟩ := survives
      obtain ⟨v,image⟩ := makePlan_available wf hf hd first r u afterParams
      have hit : r ∈ needed := by
        apply List.mem_append_right
        have atTarget : lookupPlan plans e.target = some (makePlan g dst first).1 := id ▸ found
        rw [atTarget]
        apply List.mem_filter.mpr
        refine ⟨?_,by simp [image]⟩
        have member := List.mem_map_of_mem (f := Prod.fst) hin
        exact member
      simpa only [BindingEvent.after,fs',hit,and_true] using supplies r t h
    let p := edgePlan needed env n
    obtain ⟨ops,outgoing,nr,ok⟩ := lowerEdge_total wf hf hb origin p.env e he p.nextReg fs'
      (available.edgePlan needed n).covers args' paths supplies'
    simp only [p,needed,plans] at ok
    simp only [lowerEdgeBlock,ok,bind,Except.bind,pure,Except.pure,Except.ok.injEq]; exact ⟨_,rfl⟩
  have paths : WholeVirtual b.ending.promotionPlaces :=
    fun p h => wf.promotion.2.2.2.1 _ hf b hb p (List.mem_append_right _ h)
  have sig := (wf.tablesWF.2.2.2.2.2.2 fn ls g hf).2.2
  cases eq : b.ending with
  | invalid =>
    obtain ⟨_, _, _, terms⟩ := sig
    have h := (terms b hb).1
    rw [eq] at h
    exact h.elim
  | trap k o => exact ⟨_, rfl⟩
  | ret arg =>
    rw [eq] at ready paths
    cases arg with
    | none => exact ⟨_, rfl⟩
    | some a =>
      obtain ⟨ty, x⟩ := a
      have ok := ready _ (.head _)
      have can : BindingEvent.Ready facts x.bindingEvents := by
        simpa [termRoutes] using ok.1
      have whole : WholeVirtual x.promotionPlaces := by simpa [MemoryTerm.promotionPlaces] using paths
      obtain ⟨ops, sr, nr, done⟩ := lowerRead_total env facts origin x next av.covers can whole
      simp only [lowerTerm,done,bind,Except.bind,pure,Except.pure,Except.ok.injEq]; exact ⟨_,rfl⟩
  | jump e =>
    rw [eq] at ready paths
    have ok := ready _ (.head _)
    obtain ⟨edge, done⟩ := edgeTotal (e := e) (by simp [eq, Terminator.successors])
      next block av ok.1 paths (ok.2 _ rfl)
    simp only [lowerTerm,done,bind,Except.bind,pure,Except.pure,Except.ok.injEq]; exact ⟨_,rfl⟩
  | branch test yes no =>
    rw [eq] at ready paths
    have y := ready _ (.head _)
    have n := ready _ (.tail _ (.head _))
    have ry := (BindingEvent.ready_append ..).mp y.1
    have rn := (BindingEvent.ready_append ..).mp n.1
    simp only [MemoryTerm.promotionPlaces, List.flatMap_append] at paths
    obtain ⟨ls, cond, nr, testDone⟩ := lowerRead_total env facts origin test next av.covers ry.1
      (fun p hp => paths p (List.mem_append_left _ hp))
    obtain ⟨e1, yesDone⟩ := edgeTotal (e := yes) (by simp [eq, Terminator.successors])
      nr block (av.after_read test) ry.2 (fun p hp => paths p (List.mem_append_right _ (List.mem_append_left _ hp)))
      (fun r t h => by
        rw [← BindingEvent.after_append]
        exact y.2 _ rfl r t h)
    obtain ⟨e2, noDone⟩ := edgeTotal (e := no) (by simp [eq, Terminator.successors])
      e1.nextReg (e1.block.id.id+1) (av.after_read test) rn.2 (fun p hp => paths p (List.mem_append_right _ (List.mem_append_right _ hp)))
      (fun r t h => by
        rw [← BindingEvent.after_append]
        exact n.2 _ rfl r t h)
    simp only [lowerTerm,testDone,yesDone,noDone,bind,Except.bind,pure,Except.pure,Except.ok.injEq]; exact ⟨_,rfl⟩

end Concrete.Memory.ReferenceSSA
