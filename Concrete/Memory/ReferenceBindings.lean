import Concrete.Memory.ReferenceSSAEdges
import Concrete.Memory.Lowering

/-! Typed incoming slots for the reference SSA builder. -/
namespace Concrete.Memory.ReferenceSSA

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {slice : Slice} {profile : Profile}

/-- Every abstractly available typed root has a concrete SSA read image. -/
def Covers (env : EarlySSAEnv slice) (facts : PlaceId → EarlyTy → Prop) : Prop :=
  ∀ r t, facts r t → ∃ v, env r = some ⟨t,v⟩

def WholeVirtual (places : List (Sigma (MemoryPlace EarlyTy))) : Prop :=
  ∀ p ∈ places, p.2.storage = .virtual → p.2.logical.path = []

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

/-- Binding the ordered SSA arguments installs exactly the virtual parameter writes. -/
theorem bindParams_available {base : EarlySSAEnv slice} {incoming : PlaceId → EarlyTy → Prop}
    (baseOK : ∀ r t, incoming r t → ∃ v, base r = some ⟨t, v⟩)
    (params : List (Sigma (MemoryPlace EarlyTy)))
    (args : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal)))
    (types : params.map Sigma.fst = args.map Sigma.fst) (r : PlaceId) (t : EarlyTy)
    (need : BindingEvent.after incoming (params.reverse.flatMap fun p => p.2.bindingWrites) r t) :
    ∃ v, SSAEnv.bindParams base params args r = some ⟨t,v⟩ := by
  have seen := (after_params params incoming r t).mp need
  clear need
  induction params generalizing args with
  | nil =>
    cases args with
    | nil => exact baseOK r t seen
    | cons => cases types
  | cons p ps ih =>
    cases args with
    | nil => cases types
    | cons a rest =>
      obtain ⟨ty, ⟨pl, cls⟩⟩ := p
      obtain ⟨atTy, arg⟩ := a
      simp only [List.map_cons, List.cons.injEq] at types
      obtain ⟨rfl, tps⟩ := types
      cases cls with
      | materialized => exact ih rest tps seen
      | virtual =>
        by_cases hr : r = pl.root
        · subst r
          have eq : ty = t := by simpa [virtualParamsOf, AList.lookup] using seen
          subst t
          exact ⟨arg, by simp [SSAEnv.bindParams, SSAEnv.set]⟩
        · have tail := ih rest tps (by simpa [virtualParamsOf, AList.lookup, Ne.symm hr] using seen)
          simpa [SSAEnv.bindParams, SSAEnv.set, hr] using tail

private theorem param_absent {params : List (PlaceId × EarlyTy)} {r : PlaceId}
    (absent : AList.lookup params r = none) : params.any (·.1 == r) = false := by
  cases found : params.any (·.1 == r) with
  | false => rfl
  | true =>
    obtain ⟨⟨k,ty⟩, h, eq⟩ := List.any_eq_true.mp found
    have eq : k = r := beq_iff_eq.mp eq
    subst k
    obtain ⟨_, hit⟩ := AList.lookup_isSome_of_mem h
    simp [absent] at hit

theorem incomingSlots_iff {m : Interfaces.Memory (EarlyLowering slice) profile}
    (wf : m.HandoffWF (language := sliceLanguage slice)) {fn ls g} (hf : (fn, ls, g) ∈ m.functions)
    {b : EarlyMemBlock slice} (hb : b ∈ g.blocks.toList) (r : PlaceId) (t : EarlyTy) :
    (r,t) ∈ incomingSlots g b ↔
      BindingEvent.after (fun k u => (k,u) ∈ MemoryGraph.incomingBindings g (sliceLanguage slice).operands.isCopy b.id)
        (b.params.reverse.flatMap fun p => p.2.bindingWrites) r t := by
  rw [after_params]
  let params := virtualParamsOf b.params
  have unique : (List.map Prod.fst params).Nodup := (virtualParams_keys _).symm ▸ (wf.2.2.1 _ hf _ hb).1
  unfold incomingSlots
  change (r,t) ∈ params ++ ((g.incomingBindings _ b.id).filter fun fact => !(params.any (·.1 == fact.1))) ↔ _
  rw [List.mem_append]
  cases found : AList.lookup params r with
  | none =>
    have missing : (r,t) ∉ params := fun h => by
      obtain ⟨_, hit⟩ := AList.lookup_isSome_of_mem h
      simp [found] at hit
    simp only [missing, false_or, List.mem_filter, param_absent found, Bool.not_false, and_true]
  | some u =>
    have has : params.any (·.1 == r) = true :=
      List.any_eq_true.mpr ⟨(r,u), AList.lookup_mem found, by simp⟩
    simp only [List.mem_filter, has, Bool.not_true, Bool.false_eq_true, and_false, or_false]
    exact ⟨fun hit => Option.some.inj (found.symm.trans (AList.lookup_of_mem unique hit)),
      fun eq => eq ▸ AList.lookup_mem found⟩

/-- Each planned block begins with typed SSA images for every root supplied by
the block's certified incoming environment and its parallel parameter writes. -/
theorem makePlan_available {m : Interfaces.Memory (EarlyLowering slice) profile}
    (wf : m.HandoffWF (language := sliceLanguage slice)) {fn ls g} (hf : (fn, ls, g) ∈ m.functions)
    {b : EarlyMemBlock slice} (hb : b ∈ g.blocks.toList) (nextReg : Nat) (r : PlaceId) (t : EarlyTy)
    (need : BindingEvent.after (fun k u => (k,u) ∈ MemoryGraph.incomingBindings g (sliceLanguage slice).operands.isCopy b.id)
      (b.params.reverse.flatMap fun p => p.2.bindingWrites) r t) :
    ∃ v, (makePlan g b nextReg).1.env r = some ⟨t,v⟩ := by
  unfold makePlan
  by_cases entry : b.id = g.entry
  · rw [ite_eq_left entry]
    apply bindParams_available (incoming := fun k u =>
      (k,u) ∈ MemoryGraph.incomingBindings g (sliceLanguage slice).operands.isCopy b.id) _ _ _ _ _ _ need
    · have start : b.id ∈ MemoryGraph.bindingStarts g := by
        unfold MemoryGraph.bindingStarts cfgBindingStarts
        dsimp only
        split
        · simp [entry]
        · apply List.mem_filter.mpr
          exact ⟨List.mem_map.mpr ⟨b, hb, rfl⟩, by simp [entry]⟩
      have bound : MemoryGraph.DefinitelyBound g (sliceLanguage slice).operands.isCopy := wf.2.2.2.1 _ hf
      have empty := bound.start_empty start
      intro k u h
      exact (List.not_mem_nil (empty ▸ h)).elim
    · simp [List.map_map, Function.comp_def, allocFreshParams_types]
  · rw [ite_eq_right entry]
    have inSlots := (incomingSlots_iff wf hf hb r t).mpr need
    obtain ⟨i, idx⟩ := List.mem_iff_getElem?.mp inSlots
    obtain ⟨v, _, he⟩ := envFromSlots_getElem (slice := slice) (incomingSlots_keys wf hf hb)
      (allocFreshParams_types _ nextReg) idx
    exact ⟨.value v, he⟩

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

theorem after_read_subset {ty} (r : MemoryRead EarlyTy (EarlyLowering slice).literal ty)
    (facts : PlaceId → EarlyTy → Prop) (k t) :
    BindingEvent.after facts r.bindingEvents k t → facts k t := by
  cases r with
  | literal => exact id
  | copy p | move p =>
    obtain ⟨pl, cls⟩ := p
    cases cls <;> first | exact id | (change (if pl.root = k then False else facts k t) → _; split <;> simp_all)

theorem Covers.after_read {env : EarlySSAEnv slice} {facts : PlaceId → EarlyTy → Prop}
    (covers : Covers env facts) {ty} (r : MemoryRead EarlyTy (EarlyLowering slice).literal ty) :
    Covers env (BindingEvent.after facts r.bindingEvents) :=
  fun k t h => covers k t (after_read_subset r facts k t h)

theorem lowerRead_total (env : EarlySSAEnv slice) (facts : PlaceId → EarlyTy → Prop) (origin : Origin)
    {t} (r : MemoryRead EarlyTy (EarlyLowering slice).literal t) (next : Nat) (covers : Covers env facts)
    (ready : BindingEvent.Ready facts r.bindingEvents) (paths : WholeVirtual r.promotionPlaces) :
    ∃ loads sr nr, lowerRead (some origin) env r next = .ok (loads, sr, nr) := by
  cases r with
  | literal l => exact ⟨[], .literal l, next, rfl⟩
  | copy p | move p =>
    obtain ⟨pl, cls⟩ := p
    cases cls with
    | materialized => exact ⟨_, _, _, rfl⟩
    | virtual =>
      have path := paths _ (.head _) rfl
      have avail := ready pl.root t
      have read : facts pl.root t := avail.1 ⟨rfl, rfl⟩
      obtain ⟨v, found⟩ := covers _ _ read
      exact ⟨[], v, next, by simp [lowerRead, show pl.path = [] from path, lookupTyped_eq_some_iff.mpr found]⟩

theorem lowerOperands_total (env : EarlySSAEnv slice) (origin : Origin)
    (xs : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal)))
    (next : Nat) (facts : PlaceId → EarlyTy → Prop) (covers : Covers env facts)
    (ready : BindingEvent.Ready facts (xs.flatMap fun a => a.2.bindingEvents))
    (paths : WholeVirtual (xs.flatMap fun a => a.2.promotionPlaces)) :
    ∃ ops args nr, lowerOperands (some origin) env xs next = .ok (ops, args, nr) ∧
      args.map Sigma.fst = xs.map Sigma.fst := by
  induction xs generalizing facts next with
  | nil => exact ⟨[], [], next, rfl, rfl⟩
  | cons x xs ih =>
    obtain ⟨ty, x⟩ := x
    obtain ⟨rx, rxs⟩ := (BindingEvent.ready_append ..).mp ready
    obtain ⟨loads, v, nr, first⟩ := lowerRead_total env facts origin x next covers rx (fun _ h => paths _ (List.mem_append_left _ h))
    obtain ⟨rest, args, last, tail, types⟩ := ih nr _ (covers.after_read x) rxs
      (fun _ h => paths _ (List.mem_append_right _ h))
    exact ⟨loads ++ rest, ⟨ty,v⟩ :: args, last, by simp [lowerOperands, first, tail, bind, Except.bind, pure, Except.pure],
      by simp [types]⟩

theorem lowerArgs_total (env : EarlySSAEnv slice) (origin : Origin) {tys}
    (xs : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) tys)
    (next : Nat) (facts : PlaceId → EarlyTy → Prop) (covers : Covers env facts)
    (ready : BindingEvent.Ready facts (xs.memoryReads.flatMap fun a => a.2.bindingEvents))
    (paths : WholeVirtual xs.promotionPlaces) :
    ∃ ops args nr, lowerArgs origin env xs next = .ok (ops, args, nr) := by
  induction xs generalizing facts next with
  | nil => exact ⟨[], .nil, next, rfl⟩
  | cons x xs ih =>
    obtain ⟨rx, rxs⟩ := (BindingEvent.ready_append ..).mp ready
    obtain ⟨loads, v, nr, first⟩ := lowerRead_total env facts origin x next covers rx (fun _ h => paths _ (List.mem_append_left _ h))
    obtain ⟨rest, args, last, tail⟩ := ih nr _ (covers.after_read x) rxs
      (fun _ h => paths _ (List.mem_append_right _ h))
    exact ⟨loads ++ rest, .cons v args, last, by simp [lowerArgs, first, tail, bind, Except.bind, pure, Except.pure]⟩

theorem lowerParamStores_total (origin : Origin) (beginLife : Bool)
    (params : List (Sigma (MemoryPlace EarlyTy)))
    (args : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal)))
    (types : params.map Sigma.fst = args.map Sigma.fst) :
    ∃ stores, lowerParamStores (some origin) beginLife params args = .ok stores := by
  induction params generalizing args with
  | nil => cases args with
           | nil => exact ⟨[], rfl⟩
           | cons => cases types
  | cons p ps ih =>
    cases args with
    | nil => cases types
    | cons a as =>
      obtain ⟨_, ⟨pl, cls⟩⟩ := p
      obtain ⟨_, v⟩ := a
      simp only [List.map_cons, List.cons.injEq] at types
      obtain ⟨rfl, tailTypes⟩ := types
      obtain ⟨stores, tail⟩ := ih as tailTypes
      cases cls <;> simp [lowerParamStores, tail, bind, Except.bind, pure, Except.pure]

def termRoutes (ending : MemoryTerm (EarlyLowering slice)) :
    List (List (BindingEvent EarlyTy) × Option BlockId) :=
  let args := fun (edge : CFGEdge (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))) =>
    edge.arguments.flatMap fun p => p.2.bindingEvents
  match ending with
  | .ret opt => [(opt.toList.flatMap (fun p => p.2.bindingEvents), none)]
  | .jump e => [(args e, some e.target)]
  | .branch test yes no =>
    [(test.bindingEvents ++ args yes, some yes.target), (test.bindingEvents ++ args no, some no.target)]
  | .trap .. | .invalid => [([], none)]

def TermReady (g : EarlyMemGraph slice) (facts : PlaceId → EarlyTy → Prop)
    (ending : MemoryTerm (EarlyLowering slice)) : Prop :=
  ∀ route ∈ termRoutes ending, BindingEvent.Ready facts route.1 ∧
    ∀ dst, route.2 = some dst → ∀ r t,
      (r,t) ∈ MemoryGraph.incomingBindings g (sliceLanguage slice).operands.isCopy dst →
      BindingEvent.after facts route.1 r t

theorem block_binding_ready {g : EarlyMemGraph slice}
    (bound : g.DefinitelyBound (sliceLanguage slice).operands.isCopy)
    {b : EarlyMemBlock slice} (hb : b ∈ g.blocks.toList) :
    let incoming := fun r t => (r,t) ∈ g.incomingBindings (sliceLanguage slice).operands.isCopy b.id
    let input := BindingEvent.after incoming (b.params.reverse.flatMap fun p => p.2.bindingWrites)
    let body : List (BindingEvent EarlyTy) := b.body.flatMap fun op => op.instruction.bindingEvents (sliceLanguage slice).operands.isCopy
    BindingEvent.Ready input body ∧ TermReady g (BindingEvent.after input body) b.ending := by
  let start := fun r t => (r,t) ∈ g.incomingBindings (sliceLanguage slice).operands.isCopy b.id
  let params := b.params.reverse.flatMap fun p => p.2.bindingWrites
  let body : List (BindingEvent EarlyTy) := b.body.flatMap fun op => op.instruction.bindingEvents (sliceLanguage slice).operands.isCopy
  have mapped {es target} (route : (es,target) ∈ termRoutes b.ending) :
      ((params ++ body) ++ es, target) ∈ MemoryBlock.bindingRoutes b (sliceLanguage slice).operands.isCopy := by
    cases e : b.ending <;> simp only [termRoutes, e, List.mem_cons, List.not_mem_nil, or_false] at route
    all_goals first | rcases route with (eq | eq) <;> cases eq | cases route
    all_goals simp [MemoryBlock.bindingRoutes, e, params, body, List.append_assoc]
  have present : ∃ route, route ∈ termRoutes b.ending := by
    cases e : b.ending <;> exact ⟨_, .head _⟩
  obtain ⟨⟨ev, dst⟩, member⟩ := present
  obtain ⟨ready, _⟩ := bound.route hb (mapped member)
  constructor
  · exact ((BindingEvent.ready_append ..).mp ((BindingEvent.ready_append ..).mp ready).1).2
  · intro ⟨ev, dst⟩ hr
    obtain ⟨ready, supplies⟩ := bound.route hb (mapped hr)
    simpa only [BindingEvent.ready_append, BindingEvent.after_append] using And.intro
      ((BindingEvent.ready_append ..).mp ready).2 supplies

private theorem Covers.after_reads {env : EarlySSAEnv slice} {facts : PlaceId → EarlyTy → Prop}
    (covers : Covers env facts) (xs : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))) :
    Covers env (BindingEvent.after facts (xs.flatMap fun a => a.2.bindingEvents)) := by
  induction xs generalizing facts with
  | nil => exact covers
  | cons x xs ih =>
    simp only [List.flatMap_cons, BindingEvent.after_append]
    exact ih (covers.after_read x.2)

private theorem lowerEdge_total {m : Interfaces.Memory (EarlyLowering slice) profile}
    (wf : m.HandoffWF (language := sliceLanguage slice)) {fn ls g} (hf : (fn, ls, g) ∈ m.functions)
    {b : EarlyMemBlock slice} (hb : b ∈ g.blocks.toList) (origin : Origin) (env : EarlySSAEnv slice)
    (e : CFGEdge (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))) (he : e ∈ b.ending.successors)
    (next : Nat) (facts : PlaceId → EarlyTy → Prop) (covers : Covers env facts)
    (ready : BindingEvent.Ready facts (e.arguments.flatMap fun a => a.2.bindingEvents))
    (paths : WholeVirtual (e.arguments.flatMap fun a => a.2.promotionPlaces))
    (supplies : ∀ r t, (r,t) ∈ g.incomingBindings (sliceLanguage slice).operands.isCopy e.target →
      BindingEvent.after facts (e.arguments.flatMap fun a => a.2.bindingEvents) r t) :
    ∃ ops edge nr, lowerEdge g (computeBlockPlans g).1 (some origin) env e next = .ok (ops,edge,nr) := by
  have cfg : g.WF Terminator.successors (fun p : Sigma (MemoryPlace EarlyTy) => p.1) Sigma.fst := (wf.tablesWF.2.2.2.2.2.2 fn ls g hf).2.1
  obtain ⟨target, ht, id, types⟩ := cfg.2.2 b hb e he
  have atTarget := findBlock_of_mem cfg.1 ht
  rw [id] at atTarget
  obtain ⟨start, plan⟩ := lookupPlan_buildBlockPlansAux (g := g) cfg.1 ht 0
  rw [id] at plan
  obtain ⟨ls, args, nr, reads, readTypes⟩ := lowerOperands_total env origin _ next facts covers ready paths
  have types := readTypes.trans types
  obtain ⟨stores, stored⟩ := lowerParamStores_total origin false target.params args types.symm
  unfold lowerEdge
  simp only [computeBlockPlans, atTarget, plan, reads, stored, bind, Except.bind]
  by_cases entry : e.target = g.entry
  · have tp : (makePlan g target start).1.params.map Sigma.fst = target.params.map Sigma.fst := by
      simp [makePlan, id.trans entry, allocFreshParams_types]
    simp [entry, tp, types, pure, Except.pure]
  · have other : target.id ≠ g.entry := fun eq => entry (id.symm.trans eq)
    have slots : (makePlan g target start).1.virtSlots = incomingSlots g target := by simp [makePlan, other]
    have source : Covers env (fun r t => (r,t) ∈ g.incomingBindings (sliceLanguage slice).operands.isCopy target.id) :=
      fun r t hin => covers.after_reads e.arguments r t (supplies r t (id ▸ hin))
    obtain ⟨send, gathered⟩ := gatherSlotArgs_total (SSAEnv.bindParams env target.params args) (incomingSlots g target)
      (fun f h => bindParams_available source _ _ types.symm f.1 f.2 ((incomingSlots_iff wf hf ht _ _).mp h))
    simp [entry, slots, gathered, pure, Except.pure]

theorem lowerTerm_total {m : Interfaces.Memory (EarlyLowering slice) profile}
    (wf : m.HandoffWF (language := sliceLanguage slice)) {fn ls g} (hf : (fn, ls, g) ∈ m.functions)
    {b : EarlyMemBlock slice} (hb : b ∈ g.blocks.toList) (origin : Origin) (env : EarlySSAEnv slice)
    (facts : PlaceId → EarlyTy → Prop) (covers : Covers env facts) (ready : TermReady g facts b.ending)
    (next : Nat) :
    ∃ ops ending nr, lowerTerm g (computeBlockPlans g).1 (some origin) env b.ending next = .ok (ops, ending, nr) := by
  have paths : WholeVirtual b.ending.promotionPlaces :=
    fun p h => (wf.2.2.2.2 _ hf b hb p (List.mem_append_right _ h)).2.1
  have sig := (wf.tablesWF.2.2.2.2.2.2 fn ls g hf).2.2
  cases eq : b.ending with
  | invalid =>
    obtain ⟨_, _, _, terms⟩ := sig
    have h := (terms b hb).1
    rw [eq] at h
    exact h.elim
  | trap k o => exact ⟨[], .trap k o, next, rfl⟩
  | ret arg =>
    rw [eq] at ready paths
    cases arg with
    | none => exact ⟨[], .ret none, next, rfl⟩
    | some a =>
      obtain ⟨ty, x⟩ := a
      have ok := ready _ (.head _)
      have can : BindingEvent.Ready facts x.bindingEvents := by
        simpa [termRoutes] using ok.1
      have whole : WholeVirtual x.promotionPlaces := by simpa [MemoryTerm.promotionPlaces] using paths
      obtain ⟨ops, sr, nr, done⟩ := lowerRead_total env facts origin x next covers can whole
      exact ⟨ops, .ret (some ⟨ty,sr⟩), nr, by simp [lowerTerm, done, bind, Except.bind, pure, Except.pure]⟩
  | jump e =>
    rw [eq] at ready paths
    have ok := ready _ (.head _)
    obtain ⟨ops, edge, nr, done⟩ := lowerEdge_total wf hf hb origin env e (by simp [eq, Terminator.successors])
      next facts covers ok.1 paths (ok.2 _ rfl)
    exact ⟨ops, .jump edge, nr, by simp [lowerTerm, done, bind, Except.bind, pure, Except.pure]⟩
  | branch test yes no =>
    rw [eq] at ready paths
    have y := ready _ (.head _)
    have n := ready _ (.tail _ (.head _))
    have ry := (BindingEvent.ready_append ..).mp y.1
    have rn := (BindingEvent.ready_append ..).mp n.1
    simp only [MemoryTerm.promotionPlaces, List.flatMap_append] at paths
    obtain ⟨ls, cond, nr, testDone⟩ := lowerRead_total env facts origin test next covers ry.1
      (fun p hp => paths p (List.mem_append_left _ hp))
    obtain ⟨ys, e1, nr', yesDone⟩ := lowerEdge_total wf hf hb origin env yes (by simp [eq, Terminator.successors])
      nr _ (covers.after_read test) ry.2 (fun p hp => paths p (List.mem_append_right _ (List.mem_append_left _ hp)))
      (fun r t h => by
        rw [← BindingEvent.after_append]
        exact y.2 _ rfl r t h)
    obtain ⟨ns, e2, fin, noDone⟩ := lowerEdge_total wf hf hb origin env no (by simp [eq, Terminator.successors])
      nr' _ (covers.after_read test) rn.2 (fun p hp => paths p (List.mem_append_right _ (List.mem_append_right _ hp)))
      (fun r t h => by
        rw [← BindingEvent.after_append]
        exact n.2 _ rfl r t h)
    exact ⟨ls ++ ys ++ ns, .branch cond e1 e2, fin, by simp [lowerTerm, testDone, yesDone, noDone,
      bind, Except.bind, pure, Except.pure]⟩

end Concrete.Memory.ReferenceSSA
