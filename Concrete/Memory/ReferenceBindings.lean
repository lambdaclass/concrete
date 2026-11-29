import Concrete.Memory.ReferenceSSAEdges
import Concrete.Memory.Lowering

/-! Typed incoming slots for the reference SSA builder. -/
namespace Concrete.Memory.ReferenceSSA

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {slice : Slice} {profile : Profile}

private theorem virtualParams_keys (ps : List (Sigma (MemoryPlace EarlyTy))) :
    List.map Prod.fst (virtualParamsOf ps) =
      (ps.filter fun p => p.2.storage == .virtual).map (fun p => p.2.logical.root) := by
  induction ps with
  | nil => rfl
  | cons p ps ih =>
    obtain ⟨ty, ⟨pl, cls⟩⟩ := p
    cases cls <;> simpa [virtualParamsOf, List.filter_cons] using ih

private theorem virtualPlace_lookup (ls : LocalTypes EarlyTy) {ty} (p : Place EarlyTy ty)
    (path : p.path = []) (valid : placeValid (sliceLanguage slice) ls p = true) :
    AList.lookup ls p.root = some ty := by
  obtain ⟨u, found, resolved⟩ := placeValid_lookup (language := sliceLanguage slice) p valid
  rw [path] at resolved
  change some u = some ty at resolved
  cases resolved
  exact found

theorem incoming_fact_lookup {m : Interfaces.Memory (EarlyLowering slice) profile}
    (wf : m.HandoffWF (language := sliceLanguage slice))
    {fn ls g} (hf : (fn, ls, g) ∈ m.functions) {id r t}
    (h : (r,t) ∈ MemoryGraph.incomingBindings g (sliceLanguage slice).operands.isCopy id) :
    AList.lookup ls r = some t := by
  obtain ⟨b, hb, p, hp, vir, rfl⟩ := MemoryGraph.incomingBindings_source h
  have property := wf.2.2.2.2 _ hf _ hb _ hp
  exact virtualPlace_lookup ls p.logical (property.2.1 vir)
    (promotionPlace_valid wf.2.1 hf hb hp)

private theorem typedKeys_nodup {facts : List (PlaceId × EarlyTy)} (ls : LocalTypes EarlyTy)
    (nd : facts.Nodup) (typed : ∀ f ∈ facts, AList.lookup ls f.1 = some f.2) :
    (List.map Prod.fst facts).Nodup := by
  induction facts with
  | nil => exact .nil
  | cons f fs ih =>
    obtain ⟨r, ty⟩ := f
    obtain ⟨fresh, tail⟩ := List.nodup_cons.mp nd
    refine List.nodup_cons.mpr ⟨?_, ih tail (fun f h => typed f (.tail _ h))⟩
    intro h
    obtain ⟨⟨_, ty'⟩, hf, eq⟩ := List.mem_map.mp h
    dsimp only at eq
    subst eq
    have ht := typed _ (.tail _ hf)
    have hfirst := typed _ (.head _)
    have heq : ty = ty' := Option.some.inj (hfirst.symm.trans ht)
    cases heq
    exact fresh hf

theorem incomingSlots_keys {m : Interfaces.Memory (EarlyLowering slice) profile}
    (wf : m.HandoffWF (language := sliceLanguage slice))
    {fn ls g} (hf : (fn, ls, g) ∈ m.functions) {b : EarlyMemBlock slice} (hb : b ∈ g.blocks.toList) :
    (List.map Prod.fst (incomingSlots g b)).Nodup := by
  let params := virtualParamsOf b.params
  let input := MemoryGraph.incomingBindings g (sliceLanguage slice).operands.isCopy b.id
  have pn : (List.map Prod.fst params).Nodup := by
    rw [show List.map Prod.fst params = _ from virtualParams_keys b.params]
    exact (wf.2.2.1 _ hf _ hb).1
  have inNd := typedKeys_nodup ls (MemoryGraph.incomingBindings_nodup g _ b.id)
      (fun f h => incoming_fact_lookup wf hf h)
  unfold incomingSlots
  rw [List.map_append]
  apply List.nodup_append.mpr
  refine ⟨pn, (List.filter_sublist.map Prod.fst).nodup inNd, ?_⟩
  intro r hr s hs eq
  obtain ⟨f, hf, rfl⟩ := List.mem_map.mp hr
  obtain ⟨a, ha, rfl⟩ := List.mem_map.mp hs
  have no := (List.mem_filter.mp ha).2
  have has : (virtualParamsOf b.params).any (·.1 == a.1) = true :=
    List.any_eq_true.mpr ⟨f, hf, beq_iff_eq.mpr eq⟩
  simp [has] at no

/-- The first parallel parameter write for a root wins. The executable binding scan
uses reversed writes to agree with the SSA environment's recursive update. -/
theorem after_params (ps : List (Sigma (MemoryPlace EarlyTy))) (incoming : PlaceId → EarlyTy → Prop)
    (r : PlaceId) (t : EarlyTy) :
    BindingEvent.after incoming (ps.reverse.flatMap fun p => p.2.bindingWrites) r t ↔
    match AList.lookup (virtualParamsOf ps) r with
    | none => incoming r t
    | some u => u = t := by
  induction ps with
  | nil => rfl
  | cons p ps ih =>
    obtain ⟨ty, ⟨pl, cls⟩⟩ := p
    cases cls with
    | materialized =>
      have empty : MemoryPlace.bindingWrites (MemoryPlace.mk pl .materialized) = [] := rfl
      simpa [List.reverse_cons, virtualParamsOf, empty] using ih
    | virtual =>
      simp only [List.reverse_cons, List.flatMap_append, List.flatMap_cons, List.flatMap_nil, List.append_nil,
        BindingEvent.after_append]
      change (if pl.root = r then ty = t else BindingEvent.after incoming _ r t) ↔ _
      by_cases same : pl.root = r
      · simp [virtualParamsOf, AList.lookup, same]
      · simpa [virtualParamsOf, AList.lookup, same, Ne.symm same] using ih

theorem gatherSlotArgs_total (env : EarlySSAEnv slice) (slots : List (PlaceId × EarlyTy))
    (covers : ∀ fact ∈ slots, ∃ v, env fact.1 = some ⟨fact.2, v⟩) :
    ∃ reads, gatherSlotArgs env slots = .ok reads := by
  induction slots with
  | nil => exact ⟨[], rfl⟩
  | cons slot slots ih =>
    obtain ⟨r, t⟩ := slot
    obtain ⟨v, h⟩ := covers _ (.head _)
    obtain ⟨tail, ht⟩ := ih (fun f h => covers f (.tail _ h))
    exact ⟨⟨t, v⟩ :: tail, by simp [gatherSlotArgs, (lookupTyped_eq_some_iff.mpr h), ht, bind, Except.bind, pure, Except.pure]⟩

end Concrete.Memory.ReferenceSSA
