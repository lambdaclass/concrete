import Concrete.Memory.ReferenceSSAEdges
import Concrete.Memory.Lowering
import Concrete.Interfaces.Contracts

/-! Typed incoming slots for the reference SSA builder. -/
namespace Concrete.Memory.ReferenceSSA

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {slice : Slice} {profile : Profile}

/-- Every abstractly available typed root has a concrete SSA read image. -/
def Covers (env : EarlySSAEnv slice) (facts : PlaceId → EarlyTy → Prop) : Prop :=
  ∀ r t, facts r t → ∃ v, env r = some ⟨t,v⟩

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
  exact virtualPlace_lookup ls p.logical (wf.promotion.2.2.2.1 _ hf _ hb _ hp vir)
    (promotionPlace_valid wf.promotion.1 hf hb hp)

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
    exact wf.promotion.2.1 _ hf _ hb
  have inNd := typedKeys_nodup ls (MemoryGraph.incomingBindings_nodup g _ b.id)
      (fun f h => incoming_fact_lookup wf hf h)
  change (List.map Prod.fst (params ++ input.filter (fun fact => !(params.any (·.1 == fact.1))))).Nodup
  rw [List.map_append]
  apply List.nodup_append.mpr
  refine ⟨pn, (List.filter_sublist.map Prod.fst).nodup inNd, ?_⟩
  intro r hr s hs eq
  obtain ⟨f, hf, rfl⟩ := List.mem_map.mp hr
  obtain ⟨a, ha, rfl⟩ := List.mem_map.mp hs
  have no := (List.mem_filter.mp ha).2
  have has : params.any (·.1 == a.1) = true :=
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

/-- Distinct virtual destinations make the binding scan independent of parameter order. -/
theorem after_params_permutation {ps qs : List (Sigma (MemoryPlace EarlyTy))}
    (wf : VirtualParamDestinations ps) (permutation : ps.Perm qs)
    (incoming : PlaceId → EarlyTy → Prop) (root : PlaceId) (ty : EarlyTy) :
    BindingEvent.after incoming (ps.reverse.flatMap fun p => p.2.bindingWrites) root ty ↔
      BindingEvent.after incoming (qs.reverse.flatMap fun p => p.2.bindingWrites) root ty := by
  rw [after_params, after_params]
  have perm : (virtualParamsOf ps).Perm (virtualParamsOf qs) :=
    permutation.filterMap _
  have psUnique : (List.map Prod.fst (virtualParamsOf ps)).Nodup :=
    (virtualParams_keys ps).symm ▸ wf
  have qsUnique := (perm.map Prod.fst).nodup psUnique
  have lookupEq : AList.lookup (virtualParamsOf ps) root = AList.lookup (virtualParamsOf qs) root := by
    cases source : AList.lookup (virtualParamsOf ps) root with
    | some t => exact (AList.lookup_of_mem qsUnique (perm.mem_iff.mp (AList.lookup_mem source))).symm
    | none =>
      cases target : AList.lookup (virtualParamsOf qs) root with
      | none => rfl
      | some t =>
        have found := AList.lookup_of_mem psUnique (perm.mem_iff.mpr (AList.lookup_mem target))
        rw [source] at found
        cases found
  rw [lookupEq]

/-- Binding the ordered SSA arguments installs exactly the virtual parameter writes. -/
theorem bindParams_available {base : EarlySSAEnv slice} {incoming : PlaceId → EarlyTy → Prop}
    (baseOK : ∀ r t, incoming r t → ∃ v, base r = some ⟨t, v⟩)
    (params : List (Sigma (MemoryPlace EarlyTy)))
    (args : List (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal)))
    (types : params.map Sigma.fst = args.map Sigma.fst) (r : PlaceId) (t : EarlyTy)
    (need : BindingEvent.after incoming (params.reverse.flatMap fun p => p.2.bindingWrites) r t) :
    ∃ v, LegacySSAEnv.bindParams base params args r = some ⟨t,v⟩ := by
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
          exact ⟨arg, by simp [LegacySSAEnv.bindParams, LegacySSAEnv.set]⟩
        · have tail := ih rest tps (by simpa [virtualParamsOf, AList.lookup, Ne.symm hr] using seen)
          simpa [LegacySSAEnv.bindParams, LegacySSAEnv.set, hr] using tail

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
  have unique : (List.map Prod.fst params).Nodup := (virtualParams_keys _).symm ▸ wf.promotion.2.1 _ hf _ hb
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
  obtain ⟨i, idx⟩ := List.mem_iff_getElem?.mp ((incomingSlots_iff wf hf hb r t).mpr need)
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
    (args : List (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal)))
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

theorem lowerEdge_total {m : Interfaces.Memory (EarlyLowering slice) profile}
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
  have slots : (makePlan g target start).1.virtSlots = incomingSlots g target := rfl
  have source : Covers env (fun r t => (r,t) ∈ g.incomingBindings (sliceLanguage slice).operands.isCopy target.id) :=
    fun r t hin => covers.after_reads e.arguments r t (supplies r t (id ▸ hin))
  obtain ⟨send, gathered⟩ := gatherSlotArgs_total (LegacySSAEnv.bindParams env target.params args) (incomingSlots g target)
    (fun f h => bindParams_available source _ _ types.symm f.1 f.2 ((incomingSlots_iff wf hf ht _ _).mp h))
  simp [slots, gathered, pure, Except.pure]


theorem entrySlots {g : EarlyMemGraph slice} (bound : g.DefinitelyBound (sliceLanguage slice).operands.isCopy)
    {b : EarlyMemBlock slice} (hb : b ∈ g.blocks.toList) (entry : b.id = g.entry) :
    incomingSlots g b = virtualParamsOf b.params := by
  have start : b.id ∈ MemoryGraph.bindingStarts g := by
    unfold MemoryGraph.bindingStarts cfgBindingStarts
    dsimp only
    split
    · simp [entry]
    · exact List.mem_filter.mpr ⟨List.mem_map.mpr ⟨b,hb,rfl⟩, by simp [entry]⟩
  have empty := bound.start_empty start
  change MemoryGraph.incomingBindings g _ b.id = [] at empty
  unfold incomingSlots
  rw [empty]
  exact List.append_nil _

/-- Each forwarded entry argument corresponds to the same virtual root in the
call environment. Distinct source destinations make this true at every index. -/
theorem forwardedParams_slots (ps : List (Sigma (MemoryPlace EarlyTy))) (args : List (TypedRead slice))
    (nd : ((virtualParamsOf ps).map Prod.fst).Nodup) (types : args.map Sigma.fst = ps.map Sigma.fst) :
    (forwardedParams ps args).map Sigma.fst = (virtualParamsOf ps).map Prod.snd ∧
      ∀ (i : Nat) r t, (virtualParamsOf ps)[i]? = some (r,t) →
        ∃ v : LegacySSARead EarlyTy (EarlyLowering slice).literal t, (forwardedParams ps args)[i]? = some (⟨t,v⟩ : TypedRead slice) ∧
          LegacySSAEnv.bindParams LegacySSAEnv.empty ps args r = some ⟨t,v⟩ := by
  induction ps generalizing args with
  | nil => cases args <;> simp_all [virtualParamsOf,forwardedParams]
  | cons p ps ih =>
    cases args with
    | nil => cases types
    | cons x xs =>
      obtain ⟨t,⟨pl,cls⟩⟩ := p
      obtain ⟨u,x⟩ := x
      simp only [List.map_cons,List.cons.injEq] at types
      obtain ⟨rfl,ts⟩ := types
      cases cls with
      | materialized =>
        exact ih xs nd ts
      | virtual =>
        change (pl.root :: (virtualParamsOf ps).map Prod.fst).Nodup at nd
        obtain ⟨absent,unique⟩ := List.nodup_cons.mp nd
        obtain ⟨tail,elems⟩ := ih xs unique ts
        refine ⟨congrArg (_ :: ·) tail,?_⟩
        intro i r ty idx
        cases i with
        | zero =>
          cases Option.some.inj idx
          exact ⟨x,rfl,by simp [LegacySSAEnv.bindParams,LegacySSAEnv.set]⟩
        | succ k =>
          change (virtualParamsOf ps)[k]? = some (r,ty) at idx
          obtain ⟨v,atArg,hit⟩ := elems k r ty idx
          have ne : r ≠ pl.root := by
            rintro rfl
            exact absent (List.mem_map_of_mem (f := Prod.fst) (List.mem_of_getElem? idx))
          exact ⟨v,atArg,by simpa [LegacySSAEnv.bindParams,LegacySSAEnv.set,ne] using hit⟩

end Concrete.Memory.ReferenceSSA
