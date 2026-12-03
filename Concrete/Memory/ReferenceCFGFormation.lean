import Concrete.Memory.ReferenceBindings
import Concrete.Memory.ReferenceRegisters
import Concrete.Memory.ReferenceSSATables

/-! # Successor and signature formation of regular SSA graphs -/

namespace Concrete.Memory.ReferenceSSA
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface Concrete.Interfaces

private def sourceReturn {slice : Slice} (result : Option EarlyTy) : MemoryTerm (EarlyLowering slice) → Prop
  | .ret x => x.map Sigma.fst = result
  | .invalid => False
  | _ => True

private def targetTerm {slice : Slice} (blocks : List (EarlySSABlock slice)) (result : Option EarlyTy)
    (term : EarlySSATerm slice) : Prop :=
  (∀ edge ∈ term.successors, ∃ b ∈ blocks,
    b.id = edge.target ∧ edge.arguments.map Sigma.fst = b.params.map Sigma.fst) ∧
  (match term with | .ret x => x.map Sigma.fst = result | .invalid => False | _ => True)

private theorem termLower_formed {slice : Slice} {g : EarlyMemGraph slice} {sg : EarlySSAGraph slice}
    {f starts env ops mt st result} (initial : sourceReturn (slice := slice) result mt)
    (lowered : LegacyTermLowers g sg f starts env ops mt st) : targetTerm sg.blocks.toList result st := by
  have edge {env mEdge sEdge} (h : LegacyEdgeLowers g sg f starts env mEdge sEdge) :
      ∃ b ∈ sg.blocks.toList, b.id = sEdge.target ∧ sEdge.arguments.map Sigma.fst = b.params.map Sigma.fst := by
    obtain ⟨b,m,_,_,_,transfer,_⟩ := h
    exact ⟨b, m, transfer.1, transfer.2.1⟩
  cases mt with
  | ret arg =>
    cases arg with
    | none => obtain ⟨_, rfl⟩ := lowered; exact ⟨(fun _ m => nomatch m), initial⟩
    | some p => obtain ⟨ty, r⟩ := p; obtain ⟨_, _, rfl⟩ := lowered; exact ⟨(fun _ m => nomatch m), initial⟩
  | trap => obtain ⟨_, rfl⟩ := lowered; exact ⟨(fun _ m => nomatch m), trivial⟩
  | invalid => exact False.elim initial
  | jump e =>
    obtain ⟨_, _, rfl, h⟩ := lowered
    exact ⟨(fun _ m => by cases List.mem_singleton.mp m; exact edge h), trivial⟩
  | branch t y n =>
    obtain ⟨_, _, _, _, rfl, yes, no⟩ := lowered
    refine ⟨?_, trivial⟩
    intro e m
    rcases List.mem_cons.mp m with rfl | h
    · exact edge yes
    · cases List.mem_singleton.mp h; exact edge no

private theorem bind_ok {E α β : Type} (m : Except E α) (f : α → Except E β) (b : β) :
    (m >>= f) = .ok b ↔ ∃ a, m = .ok a ∧ f a = .ok b := by
  cases m <;> simp [bind, Except.bind]

private theorem segment_termFormation {slice : Slice} {g : EarlyMemGraph slice} {sg : EarlySSAGraph slice}
    {plans classes fallback} {result} {srcTerm : MemoryTerm (EarlyLowering slice)}
    (direct : ∀ env nr nb seg, lowerTerm g plans fallback env srcTerm nr nb = .ok seg →
      (∀ b ∈ seg.extraBlocks, b ∈ sg.blocks.toList) →
      targetTerm sg.blocks.toList result seg.ending ∧ ∀ b ∈ seg.extraBlocks, targetTerm sg.blocks.toList result b.ending)
    {env instructions nr nb seg}
    (run : lowerInsts classes g plans fallback env instructions srcTerm nr nb = .ok seg)
    (members : ∀ b ∈ seg.extraBlocks, b ∈ sg.blocks.toList) :
    targetTerm sg.blocks.toList result seg.ending ∧
      ∀ b ∈ seg.extraBlocks, targetTerm sg.blocks.toList result b.ending := by
  induction instructions generalizing env nr nb seg with
  | nil => exact direct _ _ _ _ run members
  | cons head body ih =>
    obtain ⟨o, op⟩ := head
    simp only [lowerInsts] at run
    cases c : classifyResidualAdd op with
    | malformed => rw [c] at run; cases run
    | residual t dst lhs rhs opcode checks addresses hResidual =>
      rw [c] at run
      dsimp only at run
      rw [bind_ok] at run; obtain ⟨⟨ls, l, n1⟩, _, run⟩ := run
      rw [bind_ok] at run; obtain ⟨⟨rs, r, n2⟩, _, run⟩ := run
      let cont := continuationPlan classes env dst ⟨n2⟩ (n2 + 2)
      have step : ∃ (stores : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))) (tail : LoweredSegment slice),
          lowerInsts classes g plans fallback cont.env body srcTerm cont.nextReg (nb+2) = .ok tail ∧
          seg.ending = .branch (.value ⟨n2+1⟩) ⟨⟨nb⟩, []⟩ ⟨⟨nb+1⟩, cont.arguments⟩ ∧
          seg.extraBlocks = ⟨⟨nb⟩, [], [], .trap .overflow o, []⟩ ::
            ⟨⟨nb+1⟩, cont.params, stores ++ tail.body, tail.ending, tail.boundaryOrigins⟩ :: tail.extraBlocks := by
        cases hs : dst.storage with
        | materialized =>
          simp only [hs, bind, Except.bind, pure, Except.pure] at run
          split at run <;> try contradiction
          rename_i tail ht
          cases Except.ok.inj run
          exact ⟨_, tail, ht, rfl, rfl⟩
        | virtual =>
          simp only [hs, bind, Except.bind, pure, Except.pure] at run
          split at run <;> try contradiction
          split at run <;> try contradiction
          rename_i tail ht
          cases Except.ok.inj run
          exact ⟨[], tail, ht, rfl, rfl⟩
      obtain ⟨stores, tail, ht, e, bs⟩ := step
      let trap : EarlySSABlock slice := ⟨⟨nb⟩, [], [], .trap .overflow o, []⟩
      let next : EarlySSABlock slice := ⟨⟨nb+1⟩, cont.params, stores ++ tail.body, tail.ending, tail.boundaryOrigins⟩
      have htmem : trap ∈ sg.blocks.toList := members _ (bs ▸ List.mem_cons_self)
      have hnmem : next ∈ sg.blocks.toList := members _ (bs ▸ .tail _ List.mem_cons_self)
      have after := ih ht (fun b m => members _ (bs ▸ .tail _ (.tail _ m)))
      rw [e,bs]
      constructor
      · refine ⟨?_, trivial⟩
        intro edge mem
        rcases List.mem_cons.mp mem with rfl | mem
        · exact ⟨trap, htmem, rfl, rfl⟩
        · cases List.mem_singleton.mp mem
          exact ⟨next, hnmem, rfl, continuation_types classes env dst ⟨n2⟩ (n2+2)⟩
      · intro b m
        rcases List.mem_cons.mp m with rfl | m
        · exact ⟨(fun _ m => nomatch m), trivial⟩
        rcases List.mem_cons.mp m with rfl | m
        · exact after.1
        · exact after.2 _ m
    | other h =>
      rw [c] at run
      cases op <;> simp only [bind, Except.bind, pure, Except.pure] at run
      all_goals
        repeat' first | contradiction | split at run
        all_goals
          cases Except.ok.inj run
          have tail := ih (by assumption)
          exact tail members


private theorem lowerBlocks_termFormation {slice : Slice} {g : EarlyMemGraph slice} {sg : EarlySSAGraph slice}
    {classes plans fallback result}
    (directValid : ∀ b ∈ g.blocks.toList, ∀ env nr nb seg,
      lowerTerm g plans (blockFallbackOrigin fallback b) env b.ending nr nb = .ok seg →
      (∀ sb ∈ seg.extraBlocks, sb ∈ sg.blocks.toList) →
      targetTerm sg.blocks.toList result seg.ending ∧ ∀ sb ∈ seg.extraBlocks, targetTerm sg.blocks.toList result sb.ending)
    {src : List (EarlyMemBlock slice)} {dst : List (EarlySSABlock slice)} {r0 b0 r1 b1}
    (srcMem : ∀ b ∈ src, b ∈ g.blocks.toList) (dstMem : ∀ b ∈ dst, b ∈ sg.blocks.toList)
    (run : lowerBlocks classes g plans fallback src r0 b0 = .ok (dst,r1,b1)) :
    ∀ b ∈ dst, targetTerm sg.blocks.toList result b.ending := by
  induction src generalizing dst r0 b0 with
  | nil => cases Except.ok.inj run; intro b m; cases m
  | cons b rest ih =>
    simp only [lowerBlocks] at run
    cases hp : lookupPlan plans b.id with
    | none => simp only [hp] at run; cases run
    | some plan =>
      simp only [hp] at run
      rw [bind_ok] at run
      obtain ⟨seg,he,run⟩ := run
      rw [bind_ok] at run
      obtain ⟨⟨others,rf,bf⟩,hr,eq⟩ := run
      cases Except.ok.inj eq
      have fromSeg := segment_termFormation (directValid b (srcMem _ List.mem_cons_self)) he
        (fun b m => dstMem _ (.tail _ (List.mem_append_left _ m)))
      have fromRest := ih (fun b m => srcMem b (.tail _ m)) (fun b m => dstMem b (.tail _ (List.mem_append_right _ m))) hr
      intro blk mem
      rcases List.mem_cons.mp mem with rfl | mem
      · exact fromSeg.1
      · rcases List.mem_append.mp mem with h | h
        · exact fromSeg.2 _ h
        · exact fromRest _ h

private theorem successors_ofSSA {slice : Slice} (t : EarlySSATerm slice) :
    (LegacyRegTerminator.ofSSA t).successors = t.successors := by cases t <;> rfl

/-- Formation of the regular lowering; local instruction and literal checks are
separate from graph edge, return, and register proofs. -/
theorem regularGraph_formed_of_local {slice : Slice} {profile : Profile} {m : EarlyMem slice profile}
    (wf : m.HandoffWF (language := EarlyLang slice)) {fn ls g} (hm : (fn,ls,g) ∈ m.functions)
    (prog : LegacyNormalizedRegProgram (EarlyLowering slice) profile)
    (decls : prog.declarations = m.declarations) (sigs : prog.signatures = m.signatures)
    {fallback blocks nr nb pro entry}
    (found : g.blocks.find? (·.id == g.entry) = some entry)
    (run : lowerBlocks (AList.lookup m.storage fn |>.getD []) g (computeBlockPlans g).1 fallback g.blocks.toList
      (computeBlockPlans g).2 (g.blocks.toList.foldl (fun n b => max n (b.id.id + 1)) 0) = .ok (blocks,nr,nb))
    (pr : lowerPrologue entry fallback nr nb = .ok pro)
    (localFacts : ∀ b ∈ pro :: blocks,
      (∀ p ∈ b.params, typeValid (EarlyLang slice) m.declarations profile.memoryTarget p.1 = true) ∧
      (∀ op ∈ b.body, legacyInstLocalOk (EarlyLang slice) m.declarations profile.memoryTarget m.signatures
        (physicalLocals m.storage fn ls) op.instruction = true ∧
        ∀ d ∈ op.instruction.defs, typeValid (EarlyLang slice) m.declarations profile.memoryTarget d.2 = true) ∧
      (∀ r ∈ (LegacyRegTerminator.ofSSA b.ending).reads, legacyReadLiteralOk (EarlyLang slice) r = true)) :
    LegacyFunctionRegisterFormed (EarlyLang slice) prog fn (physicalLocals m.storage fn ls) (normalizedBlocks pro.id (pro :: blocks)) := by
  let sg : EarlySSAGraph slice := ⟨pro.id, (pro :: blocks).toArray⟩
  obtain ⟨_, cfg, sig, hs, ⟨ent, mem, id, params⟩, all⟩ := wf.tablesWF.2.2.2.2.2.2 _ _ _ hm
  have scope := (prologueScope cfg.1 run pr).1
  obtain ⟨_,pars,_,jump,_⟩ := lowerPrologue_result pr
  have entryMem := Array.mem_def.mp (Array.mem_of_find?_eq_some found)
  have entryMatches := Array.find?_some found
  have eid : entry.id = g.entry := eq_of_beq entryMatches
  have same := findBlock_of_mem cfg.1 mem
  rw [id] at same
  cases Option.some.inj (found.symm.trans same)
  have heads := lowerBlocks_has_heads run
  have terms : ∀ b ∈ pro :: blocks, targetTerm (pro :: blocks) sig.result b.ending := by
    intro x member
    rcases List.mem_cons.mp member with rfl | member
    · rw [jump]
      obtain ⟨p,head,hit,mem,i,hp⟩ := heads entry entryMem
      obtain ⟨first,h⟩ := lookupPlan_buildBlockPlansAux (g := g) cfg.1 entryMem 0
      change lookupPlan (computeBlockPlans g).1 entry.id = _ at h
      cases Option.some.inj (hit.symm.trans h)
      have slots := entrySlots (wf.promotion.2.2.1 _ hm) entryMem eid
      have nd := incomingSlots_keys wf hm entryMem
      rw [slots] at nd
      have argsTy : (paramReads (slice := slice) x.params).map Sigma.fst = entry.params.map Sigma.fst := by
        rw [pars]; simp [paramReads,List.map_map,Function.comp_def,allocFreshParams_types]
      have types := (forwardedParams_slots _ _ nd argsTy).1
      refine ⟨fun e he => ?_,trivial⟩
      cases List.mem_singleton.mp he
      exact ⟨head,List.mem_cons_of_mem _ mem,i,by rw [hp]; simpa only [makePlan,slots,allocFreshParams_types] using types⟩
    apply lowerBlocks_termFormation (sg := sg) (fun b hb env n nb seg ht mem => ?_) (fun _ h => h)
      (fun _ h => List.mem_cons_of_mem _ h) run x member
    have heads' : ∀ b ∈ g.blocks.toList, ∃ p s, lookupPlan (computeBlockPlans g).1 b.id = some p ∧
        s ∈ sg.blocks.toList ∧ s.id = b.id ∧ s.params = p.params := by
      intro b hb
      obtain ⟨p,s,hit,mem,i,params⟩ := heads b hb
      exact ⟨p,s,hit,List.mem_cons_of_mem _ mem,i,params⟩
    obtain ⟨term,_,extras⟩ := lowerTerm_sound (sGraph := sg) rfl cfg.1 heads' ht mem
    constructor
    · apply termLower_formed (lowered := term)
      have ret := (all b hb).1
      cases h : b.ending <;> simp only [sourceReturn, h] at ret ⊢ <;> assumption
    · intro sb m
      obtain ⟨e,dst,ends,hd,i,args⟩ := (extras sb m).2
      rw [ends]
      exact ⟨fun _ h => by cases List.mem_singleton.mp h; exact ⟨dst,hd,i,args⟩,trivial⟩
  have locals := physicalLocals_formed wf hm
  refine ⟨locals.1, (decls ▸ locals.2), scope.nodes, sig, (sigs ▸ hs), ?_, scope.definitions, ?_, ?_⟩
  · refine ⟨_,List.mem_map_of_mem (List.mem_cons_self (a := pro) (l := blocks)),rfl,?_⟩
    change pro.params.map Sigma.fst = sig.parameters
    rw [pars,allocFreshParams_types]
    exact params
  · intro d md
    obtain ⟨blk, mb, hd⟩ := List.mem_flatMap.mp md
    obtain ⟨b, mem, rfl⟩ := List.mem_map.mp mb
    rw [decls]
    rcases List.mem_append.mp hd with hp | hi
    · obtain ⟨p, mp, rfl⟩ := List.mem_map.mp hp
      exact (localFacts b mem).1 p mp
    · obtain ⟨⟨op,i⟩, get, used⟩ := List.mem_flatMap.mp hi
      obtain ⟨⟨r,ty⟩, formed, eq⟩ := List.mem_map.mp used
      cases eq
      exact ((localFacts b mem).2.1 op (List.mem_iff_getElem?.mpr ⟨i, List.mem_zipIdx_iff_getElem?.mp get⟩)).2 _ formed
  · intro blk mb
    obtain ⟨b, mem, rfl⟩ := List.mem_map.mp mb
    have localOk := localFacts b mem
    have good := terms b mem
    refine ⟨?_, ?_, localOk.2.2, scope.endingUses _ mb, ?_⟩
    · intro edge me
      change edge ∈ (LegacyRegTerminator.ofSSA b.ending).successors at me
      obtain ⟨target, mt, id, args⟩ := good.1 edge ((successors_ofSSA _ ▸ me) : edge ∈ b.ending.successors)
      exact ⟨_, List.mem_map_of_mem mt, id, args⟩
    · dsimp only
      have ret := good.2
      cases h : b.ending <;> simp only [h, LegacyRegTerminator.ofSSA] at ret ⊢ <;> assumption
    · intro p mp
      have inBody := List.mem_iff_getElem?.mpr ⟨p.2, List.mem_zipIdx_iff_getElem?.mp mp⟩
      exact ⟨by rw [decls,sigs]; exact (localOk.2.1 _ inBody).1, scope.bodyUses _ mb p mp⟩

end Concrete.Memory.ReferenceSSA
