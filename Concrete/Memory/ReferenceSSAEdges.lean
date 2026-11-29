import Concrete.Memory.ReferenceSSA

/-! The reference builder implements edge parallel copies by promoting virtual
parameters and inserting the exact operand loads and materialized stores. -/

namespace Concrete.Memory.ReferenceSSA

open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Interfaces

theorem allocFreshParams_types (types : List EarlyTy) (nextReg : Nat) :
    (allocFreshParams types nextReg).1.map Sigma.fst = types := by
  induction types generalizing nextReg with
  | nil => rfl
  | cons ty rest ih =>
    simp only [allocFreshParams, List.map_cons, ih (nextReg + 1)]

theorem envFromSlots_some {slice : Slice}
    {slots : List (PlaceId × EarlyTy)} {params : List (Sigma (SSAValue EarlyTy))}
    (hTypes : params.map Sigma.fst = slots.map Prod.snd)
    {root : PlaceId} {ty : EarlyTy} {sRead : SSARead EarlyTy (EarlyLowering slice).literal ty}
    (hEq : envFromSlots (slice := slice) slots params root = some ⟨ty, sRead⟩) :
    ∃ (idx : Nat) (v : SSAValue EarlyTy ty),
      sRead = .value v ∧ slots[idx]? = some (root, ty) ∧ params[idx]? = some ⟨ty, v⟩ := by
  induction slots generalizing params with
  | nil =>
    cases params <;> simp [envFromSlots, SSAEnv.empty] at hEq
  | cons sl sRest ih =>
    cases params with
    | nil => cases hTypes
    | cons pa pRest =>
      rcases sl with ⟨r, sty⟩
      rcases pa with ⟨pty, v⟩
      simp only [List.map_cons, List.cons.injEq] at hTypes
      rcases hTypes with ⟨rfl, hTailTypes⟩
      unfold envFromSlots SSAEnv.set at hEq
      by_cases hr : root = r
      · subst hr
        simp only [↓reduceIte, Option.some.injEq, Sigma.mk.injEq] at hEq
        rcases hEq with ⟨rfl, hReadEq⟩
        cases eq_of_heq hReadEq
        exact ⟨0, v, rfl, rfl, rfl⟩
      · simp only [hr, ↓reduceIte] at hEq
        obtain ⟨idx, v', hsr, hsGet, hpGet⟩ := ih hTailTypes hEq
        exact ⟨idx + 1, v', hsr, hsGet, hpGet⟩

theorem envFromSlots_getElem {slice : Slice}
    {slots : List (PlaceId × EarlyTy)} {params : List (Sigma (SSAValue EarlyTy))}
    (hNd : (List.map Prod.fst slots).Nodup)
    (hTypes : params.map Sigma.fst = slots.map Prod.snd)
    {idx : Nat} {root : PlaceId} {ty : EarlyTy}
    (hGet : slots[idx]? = some (root, ty)) :
    ∃ v : SSAValue EarlyTy ty,
      params[idx]? = some ⟨ty, v⟩ ∧
      envFromSlots (slice := slice) slots params root = some ⟨ty, .value v⟩ := by
  induction slots generalizing params idx with
  | nil => simp at hGet
  | cons sl sRest ih =>
    cases params with
    | nil => cases hTypes
    | cons pa pRest =>
      rcases sl with ⟨r, sty⟩
      rcases pa with ⟨pty, v⟩
      simp only [List.map_cons, List.cons.injEq] at hTypes
      rcases hTypes with ⟨rfl, hTailTypes⟩
      simp only [List.map_cons, List.nodup_cons] at hNd
      cases idx with
      | zero =>
        simp only [List.getElem?_cons_zero, Option.some.injEq, Prod.mk.injEq] at hGet
        rcases hGet with ⟨rfl, rfl⟩
        exact ⟨v, rfl, by simp [envFromSlots, SSAEnv.set]⟩
      | succ k =>
        simp only [List.getElem?_cons_succ] at hGet
        obtain ⟨v', hpGet, hEnv⟩ := ih hNd.2 hTailTypes hGet
        have hNe : root ≠ r := by
          intro heq
          subst heq
          have hMem : (root, ty) ∈ sRest := List.mem_of_getElem? hGet
          exact hNd.1 (List.mem_map.mpr ⟨(root, ty), hMem, rfl⟩)
        exact ⟨v', hpGet, by simp [envFromSlots, SSAEnv.set, hNe, hEnv]⟩

theorem gatherSlotArgs_sound {slice : Slice} {envAfter : EarlySSAEnv slice}
    {slots : List (PlaceId × EarlyTy)}
    {args : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))}
    (h : gatherSlotArgs envAfter slots = .ok args) :
    args.map Sigma.fst = slots.map Prod.snd ∧
    ∀ (idx : Nat) (root : PlaceId) (ty : EarlyTy), slots[idx]? = some (root, ty) →
      ∃ argRead : SSARead EarlyTy (EarlyLowering slice).literal ty,
        args[idx]? = some (⟨ty, argRead⟩ : Sigma (SSARead EarlyTy (EarlyLowering slice).literal)) ∧
        envAfter root = some ⟨ty, argRead⟩ := by
  induction slots generalizing args with
  | nil =>
    simp only [gatherSlotArgs] at h
    cases Except.ok.inj h
    exact ⟨rfl, fun _ _ _ hGet => by cases hGet⟩
  | cons sl sRest ih =>
    rcases sl with ⟨r, sty⟩
    simp only [gatherSlotArgs] at h
    cases hlk : lookupTyped envAfter r sty with
    | none => simp [hlk] at h
    | some argRead =>
      simp only [hlk, bind, Except.bind] at h
      cases hTail : gatherSlotArgs envAfter sRest with
      | error e => simp [hTail] at h
      | ok tail =>
        simp only [hTail, pure, Except.pure, Except.ok.injEq] at h
        subst h
        obtain ⟨hTypes, hElem⟩ := ih hTail
        refine ⟨by simp [hTypes], fun idx root ty hGet => ?_⟩
        cases idx with
        | zero =>
          simp only [List.getElem?_cons_zero, Option.some.injEq, Prod.mk.injEq] at hGet
          rcases hGet with ⟨rfl, rfl⟩
          exact ⟨argRead, rfl, (lookupTyped_eq_some_iff).mp hlk⟩
        | succ k =>
          exact hElem k root ty hGet

theorem bindParams_entry_transfer {slice : Slice}
    {env : EarlySSAEnv slice}
    {mParams : List (Sigma (MemoryPlace EarlyTy))}
    {sParams : List (Sigma (SSAValue EarlyTy))}
    {sArgReads : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))}
    (hParTypes : sParams.map Sigma.fst = mParams.map Sigma.fst)
    (hArgTypes : sArgReads.map Sigma.fst = sParams.map Sigma.fst)
    {sTarget : EarlySSABlock slice} {targetId : BlockId}
    (hId : sTarget.id = targetId) (hPar : sTarget.params = sParams) :
    EdgeTransfersEnv (SSAEnv.bindParams env mParams sArgReads) ⟨targetId, sArgReads⟩ sTarget
      (SSAEnv.bindParams SSAEnv.empty mParams (sParams.map fun p => ⟨p.1, .value p.2⟩)) := by
  refine ⟨hId, by rw [hPar]; exact hArgTypes, ?_⟩
  rw [hPar]
  intro root ty targetRead hLook
  left
  have hAux : ∀ (mp : List (Sigma (MemoryPlace EarlyTy)))
      (sp : List (Sigma (SSAValue EarlyTy)))
      (sa : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))),
      sp.map Sigma.fst = mp.map Sigma.fst →
      sa.map Sigma.fst = sp.map Sigma.fst →
      SSAEnv.bindParams SSAEnv.empty mp (sp.map fun p => ⟨p.1, .value p.2⟩) root = some ⟨ty, targetRead⟩ →
      ∃ (idx : Nat) (paramVal : SSAValue EarlyTy ty)
        (argRead : SSARead EarlyTy (EarlyLowering slice).literal ty),
        targetRead = .value paramVal ∧
        sp[idx]? = some ⟨ty, paramVal⟩ ∧
        sa[idx]? = some ⟨ty, argRead⟩ ∧
        SSAEnv.bindParams env mp sa root = some ⟨ty, argRead⟩ := by
    intro mp
    induction mp with
    | nil =>
      intro sp sa _ _ hL
      cases sp <;> simp [SSAEnv.bindParams, SSAEnv.empty] at hL
    | cons mHd mTl ih =>
      intro sp sa hPT hAT hL
      cases sp with
      | nil => cases hPT
      | cons sHd sTl =>
        cases sa with
        | nil => cases hAT
        | cons aHd aTl =>
          rcases mHd with ⟨mty, mPlace⟩
          rcases sHd with ⟨sty, sVal⟩
          rcases aHd with ⟨aty, aRead⟩
          simp only [List.map_cons, List.cons.injEq] at hPT hAT
          rcases hPT with ⟨rfl, hPTtl⟩
          rcases hAT with ⟨rfl, hATtl⟩
          cases hst : mPlace.storage with
          | materialized =>
            simp only [SSAEnv.bindParams, hst, List.map_cons] at hL ⊢
            obtain ⟨idx, pv, ar, htr, hsp, hsa, hba⟩ := ih sTl aTl hPTtl hATtl hL
            exact ⟨idx + 1, pv, ar, htr, hsp, hsa, hba⟩
          | virtual =>
            simp only [SSAEnv.bindParams, hst, List.map_cons, SSAEnv.set] at hL ⊢
            by_cases hr : root = mPlace.logical.root
            · subst hr
              simp only [↓reduceIte, Option.some.injEq, Sigma.mk.injEq] at hL ⊢
              rcases hL with ⟨rfl, hReadEq⟩
              cases eq_of_heq hReadEq
              exact ⟨0, sVal, aRead, rfl, rfl, rfl, by simp⟩
            · simp only [hr, ↓reduceIte] at hL ⊢
              obtain ⟨idx, pv, ar, htr, hsp, hsa, hba⟩ := ih sTl aTl hPTtl hATtl hL
              exact ⟨idx + 1, pv, ar, htr, hsp, hsa, hba⟩
  exact hAux mParams sParams sArgReads hParTypes hArgTypes hLook

theorem makePlan_id {slice : Slice} (g : EarlyMemGraph slice) (b : EarlyMemBlock slice) (n : Nat) :
    (makePlan g b n).1.blockId = b.id := by simp [makePlan]; split <;> rfl

theorem lookupPlan_buildBlockPlansAux {slice : Slice} {g : EarlyMemGraph slice}
    {blocks : List (EarlyMemBlock slice)} (nd : (blocks.map Block.id).Nodup) {b} (hb : b ∈ blocks)
    (nextReg : Nat) :
    ∃ first, lookupPlan (buildBlockPlansAux g blocks nextReg).1 b.id = some (makePlan g b first).1 := by
  induction blocks generalizing nextReg with
  | nil => cases hb
  | cons a as ih =>
    have nd := List.nodup_cons.mp nd
    rcases List.mem_cons.mp hb with rfl | hs
    · exact ⟨nextReg, by simp [lookupPlan, buildBlockPlansAux, makePlan_id]⟩
    · have ne : a.id ≠ b.id := fun eq => nd.1 (eq ▸ List.mem_map.mpr ⟨b,hs,rfl⟩)
      obtain ⟨first, good⟩ := ih nd.2 hs (makePlan g a nextReg).2
      exact ⟨first, by simpa [buildBlockPlansAux, lookupPlan, makePlan_id, ne] using good⟩

def planEnv {slice : Slice} (plans : List (BlockPlan slice)) (id : BlockId) : EarlySSAEnv slice :=
  match lookupPlan plans id with | some plan => plan.env | none => SSAEnv.empty

theorem lowerBlocks_has_heads {slice : Slice}
    {classes : AList PlaceId StorageClass} {mGraph : EarlyMemGraph slice}
    {plans : List (BlockPlan slice)} {globalFallback : Option Origin}
    {mBlocks : List (EarlyMemBlock slice)} {nextReg nextBlock : Nat}
    {sBlocks : List (EarlySSABlock slice)} {nr nb : Nat}
    (h : lowerBlocks classes mGraph plans globalFallback mBlocks nextReg nextBlock = .ok (sBlocks, nr, nb)) :
    ∀ mBlock ∈ mBlocks, ∃ plan sBlock,
      lookupPlan plans mBlock.id = some plan ∧
      sBlock ∈ sBlocks ∧ sBlock.id = mBlock.id ∧ sBlock.params = plan.params := by
  induction mBlocks generalizing nextReg nextBlock sBlocks nr nb with
  | nil => intro _ hm; cases hm
  | cons hd rest ih =>
    simp only [lowerBlocks, bind, Except.bind] at h
    cases hp : lookupPlan plans hd.id with
    | none => simp [hp] at h
    | some plan =>
      simp only [hp] at h
      have hStep : ∃ (entryStores : List (LocatedOp (SSAInst (EarlyLowering slice))))
          (seg : LoweredSegment slice) (restBlocks : List (EarlySSABlock slice)),
          sBlocks = ⟨hd.id, plan.params, entryStores ++ seg.body, seg.ending,
            hd.boundaryOrigins ++ seg.boundaryOrigins⟩ :: (seg.extraBlocks ++ restBlocks) ∧
          lowerBlocks classes mGraph plans globalFallback rest seg.nextReg seg.nextBlock = .ok (restBlocks, nr, nb) := by
        split at h
        · split at h
          · cases h
          · rename_i _ entryStores _
            split at h
            · cases h
            · rename_i _ seg _
              split at h
              · cases h
              · rename_i _ restRes hRest
                rcases restRes with ⟨restBlocks, nrF, nbF⟩
                simp only [pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
                rcases h with ⟨rfl, rfl, rfl⟩
                exact ⟨entryStores, seg, restBlocks, rfl, hRest⟩
        · simp only [pure, Except.pure] at h
          split at h
          · cases h
          · rename_i _ seg _
            split at h
            · cases h
            · rename_i _ restRes hRest
              rcases restRes with ⟨restBlocks, nrF, nbF⟩
              simp only [Except.ok.injEq, Prod.mk.injEq] at h
              rcases h with ⟨rfl, rfl, rfl⟩
              exact ⟨[], seg, restBlocks, rfl, hRest⟩
      obtain ⟨entryStores, seg, restBlocks, rfl, hRest⟩ := hStep
      intro mBlock hMem
      rcases List.mem_cons.mp hMem with rfl | hTail
      · exact ⟨plan, _, hp, List.mem_cons_self, rfl, rfl⟩
      · obtain ⟨plan', sb', hp', hsb', hid', hpar'⟩ := ih hRest mBlock hTail
        exact ⟨plan', sb', hp', List.mem_cons_of_mem _ (List.mem_append_right _ hsb'), hid', hpar'⟩

theorem allLoads_auxiliary {slice : Slice}
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))} (h : AllLoads ops)
    {op : LocatedOp (SSAInst (EarlyLowering slice))} (hMem : op ∈ ops) :
    Auxiliary op.instruction := by
  induction ops with
  | nil => cases hMem
  | cons hd tl ih =>
    rcases List.mem_cons.mp hMem with rfl | hTl
    · obtain ⟨ty, dst, src, heq⟩ := h.1
      rw [heq]; trivial
    · exact ih h.2 hTl

theorem lowerEdge_sound {slice : Slice}
    {mGraph : EarlyMemGraph slice} {sGraph : EarlySSAGraph slice}
    {plans : List (BlockPlan slice)} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice}
    {mEdge : CFGEdge (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))} {nextReg : Nat}
    {sPrefix : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    {sEdge : CFGEdge (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))} {nextReg' : Nat}
    (hPlans : plans = (buildBlockPlansAux mGraph mGraph.blocks.toList 0).1)
    (hNd : (mGraph.blocks.toList.map Block.id).Nodup)
    (hHeads : ∀ mBlock ∈ mGraph.blocks.toList, ∃ plan sBlock,
      lookupPlan plans mBlock.id = some plan ∧
      sBlock ∈ sGraph.blocks.toList ∧ sBlock.id = mBlock.id ∧ sBlock.params = plan.params)
    (h : lowerEdge mGraph plans fallbackOrigin env mEdge nextReg = .ok (sPrefix, sEdge, nextReg')) :
    EdgeBodyLowers mGraph sGraph id
      (fun bid => match lookupPlan plans bid with | some p => p.env | none => SSAEnv.empty)
      env sPrefix mEdge sEdge ∧
    ∀ op ∈ sPrefix, Auxiliary op.instruction := by
  unfold lowerEdge at h
  cases hTgt : mGraph.blocks.find? (·.id == mEdge.target) with
  | none => simp [hTgt] at h
  | some mTarget =>
    simp only [hTgt, bind, Except.bind] at h
    have hTgtMem : mTarget ∈ mGraph.blocks.toList := by
      have h1 := Array.mem_of_find?_eq_some hTgt
      exact Array.mem_def.mp h1
    have hTgtId : mTarget.id = mEdge.target := by
      have h1 := Array.find?_some hTgt
      exact eq_of_beq h1
    cases hPlan : lookupPlan plans mEdge.target with
    | none => simp [hPlan] at h
    | some targetPlan =>
      simp only [hPlan] at h
      cases hOps : lowerOperands fallbackOrigin env mEdge.arguments nextReg with
      | error e => simp [hOps] at h
      | ok rOps =>
        rcases rOps with ⟨opLoads, sArgReads, nr1⟩
        simp only [hOps] at h
        cases hSt : lowerParamStores fallbackOrigin false mTarget.params sArgReads with
        | error e => simp [hSt] at h
        | ok stores =>
          simp only [hSt] at h
          have hOpsImg := lowerOperands_sound hOps
          have hAllL := hOpsImg.allLoads
          obtain ⟨hPSt, hStNoAdd⟩ := lowerParamStores_sound hSt
          obtain ⟨plan', sTarget, hLook', hSTgtMem, hSTgtId, hSTgtParams⟩ := hHeads mTarget hTgtMem
          rw [hTgtId, hPlan] at hLook'
          cases Option.some.inj hLook'
          obtain ⟨first, hLook2⟩ := lookupPlan_buildBlockPlansAux (g := mGraph) hNd hTgtMem 0
          rw [← hPlans, hTgtId, hPlan] at hLook2
          have planEq := Option.some.inj hLook2
          by_cases hIsEntry : mEdge.target = mGraph.entry
          · simp only [hIsEntry, beq_self_eq_true, ↓reduceIte] at h
            split at h
            · rename_i hTypesEq
              simp only [pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
              rcases h with ⟨rfl, rfl, _⟩
              have hParTy : targetPlan.params.map Sigma.fst = mTarget.params.map Sigma.fst := by
                simp [planEq, makePlan, hTgtId.trans hIsEntry, allocFreshParams_types]
              have hEnvEq : targetPlan.env = SSAEnv.bindParams SSAEnv.empty mTarget.params
                  (targetPlan.params.map fun p => ⟨p.1, .value p.2⟩) := by
                simp [planEq, makePlan, hTgtId.trans hIsEntry]
              have hTrans : EdgeTransfersEnv (SSAEnv.bindParams env mTarget.params sArgReads)
                  ⟨mEdge.target, sArgReads⟩ sTarget targetPlan.env := by
                rw [hEnvEq]
                exact bindParams_entry_transfer hParTy (eq_of_beq hTypesEq)
                  (hSTgtId.trans hTgtId) hSTgtParams
              refine ⟨⟨mTarget, hTgtMem, hTgtId, opLoads, stores, sArgReads,
                rfl, hOpsImg, hPSt, sTarget, hSTgtMem, hSTgtId.trans hTgtId, ?_⟩, ?_⟩
              · dsimp only
                rw [hPlan, ← hIsEntry]
                exact hTrans
              · intro op hm
                rcases List.mem_append.mp hm with hL | hR
                · exact allLoads_auxiliary hAllL hL
                · exact hStNoAdd op hR
            · cases h
          · have hBeq : (mEdge.target == mGraph.entry) = false := beq_false_of_ne hIsEntry
            simp only [hBeq, Bool.false_eq_true, ↓reduceIte] at h
            cases hG : gatherSlotArgs (SSAEnv.bindParams env mTarget.params sArgReads) targetPlan.virtSlots with
            | error e => simp [hG] at h
            | ok sEdgeArgs =>
              simp only [hG, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
              rcases h with ⟨rfl, rfl, _⟩
              have notEntry : mTarget.id ≠ mGraph.entry := fun eq => hIsEntry (hTgtId.symm.trans eq)
              have hParTy : targetPlan.params.map Sigma.fst = targetPlan.virtSlots.map Prod.snd := by
                simp [planEq, makePlan, notEntry, allocFreshParams_types]
              have hEnvEq : targetPlan.env = envFromSlots targetPlan.virtSlots targetPlan.params := by
                simp [planEq, makePlan, notEntry]
              obtain ⟨hArgTy, hArgElem⟩ := gatherSlotArgs_sound hG
              have hTrans : EdgeTransfersEnv (SSAEnv.bindParams env mTarget.params sArgReads)
                  ⟨mEdge.target, sEdgeArgs⟩ sTarget targetPlan.env := by
                refine ⟨hSTgtId.trans hTgtId, by rw [hSTgtParams, hArgTy, hParTy], ?_⟩
                intro root ty targetRead hLookEnv
                rw [hEnvEq] at hLookEnv
                obtain ⟨idx, v, hsr, hsGet, hpGet⟩ := envFromSlots_some hParTy hLookEnv
                obtain ⟨argRead, haGet, hEnvAfter⟩ := hArgElem idx root ty hsGet
                exact .inl ⟨idx, v, argRead, hsr, hSTgtParams.symm ▸ hpGet, haGet, hEnvAfter⟩
              refine ⟨⟨mTarget, hTgtMem, hTgtId, opLoads, stores, sArgReads,
                rfl, hOpsImg, hPSt, sTarget, hSTgtMem, hSTgtId.trans hTgtId, ?_⟩, ?_⟩
              · dsimp only
                rw [hPlan]
                exact hTrans
              · intro op hm
                rcases List.mem_append.mp hm with hL | hR
                · exact allLoads_auxiliary hAllL hL
                · exact hStNoAdd op hR

theorem carryBindings_mem {slice : Slice} {classes : AList PlaceId StorageClass} {env : EarlySSAEnv slice}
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

theorem inputBlock_bound {slice : Slice} (src : List (EarlyMemBlock slice)) (initial : Nat) :
    let finish := src.foldl (fun n b => max n (b.id.id + 1)) initial
    initial ≤ finish ∧ ∀ b ∈ src, b.id.id < finish := by
  induction src generalizing initial with
  | nil => exact ⟨Nat.le_refl _, fun _ m => nomatch m⟩
  | cons b bs ih =>
    obtain ⟨maxLe, inside⟩ := ih (max initial (b.id.id + 1))
    refine ⟨Nat.le_trans (Nat.le_max_left _ _) maxLe, ?_⟩
    intro x m
    rcases List.mem_cons.mp m with rfl | m
    · exact Nat.lt_of_lt_of_le (Nat.lt_of_lt_of_le (Nat.lt_succ_self _) (Nat.le_max_right _ _)) maxLe
    · exact inside _ m

theorem captureBindings_mem {slice : Slice} {roots r v} {env : EarlySSAEnv slice} :
    (r,v) ∈ captureBindings roots env ↔ r ∈ roots ∧ env r = some v := by
  constructor
  · intro h
    obtain ⟨k,hk,hit⟩ := List.mem_filterMap.mp h
    cases got : env k with
    | none => simp [got] at hit
    | some val =>
      simp only [got,Option.map_some,Option.some.injEq,Prod.mk.injEq] at hit
      obtain ⟨rfl,rfl⟩ := hit
      exact ⟨List.mem_eraseDups.mp hk,got⟩
  · rintro ⟨hr,hit⟩
    exact List.mem_filterMap.mpr ⟨r,List.mem_eraseDups.mpr hr,by simp [hit]⟩

theorem captureBindings_unique {slice : Slice} (roots : List PlaceId) (env : EarlySSAEnv slice) :
    ((captureBindings roots env).map Prod.fst).Nodup := by
  suffices sub : ((captureBindings roots env).map Prod.fst).Sublist roots.eraseDups from
    sub.nodup (eraseDups_nodup roots)
  unfold captureBindings
  generalize roots.eraseDups = keys
  induction keys with
  | nil => exact .slnil
  | cons k ks ih =>
    cases h : env k with
    | none => simpa [h] using ih.cons k
    | some v => simpa [h] using ih.cons_cons k

theorem edgePlan_transfer {slice : Slice} (plans) (env : EarlySSAEnv slice) (edge) (nr : Nat)
    (id : BlockId) (ops outgoing next) :
    let p := edgePlan (edgeInputs plans edge) env nr
    let e := LoweredEdge.mkBlock id p ops outgoing next
    EdgeTransfersEnv env e.incoming e.block p.env ∧
      EdgeCaptures env p.env (planEnv plans edge.target) edge e.incoming e.block := by
  let roots := edgeInputs plans edge
  let carried := captureBindings roots env
  let slots := carried.map (fun (r,v) => (r,v.1))
  have types := allocFreshParams_types (slots.map Prod.snd) nr
  have keys := captureBindings_unique roots env
  refine ⟨⟨rfl, ?_, ?_⟩,carried,keys,rfl,?_⟩
  · simp [LoweredEdge.mkBlock, edgePlan, allocFreshParams_types, List.map_map, Function.comp_def]
  · intro root ty r hit
    obtain ⟨i,v,rfl,hs,hp⟩ := envFromSlots_some types hit
    change (carried.map (fun (r,v) => (r,v.1)))[i]? = some (root,ty) at hs
    rw [List.getElem?_map] at hs
    cases found : carried[i]? with
    | none => simp [found] at hs
    | some pair =>
      obtain ⟨k,t,a⟩ := pair
      simp only [found, Option.map_some, Option.some.injEq, Prod.mk.injEq] at hs
      obtain ⟨rfl,rfl⟩ := hs
      exact .inl ⟨i,v,a,rfl,hp,by change (carried.map Prod.snd)[i]? = _; simp [found],
        (captureBindings_mem.mp (List.mem_of_getElem? found)).2⟩
  · intro i root ty read found
    obtain ⟨needed,hit⟩ := captureBindings_mem.mp (List.mem_of_getElem? found)
    have slot : slots[i]? = some (root,ty) := by simp [slots,found]
    have nd : (slots.map Prod.fst).Nodup := by simpa [slots,carried,List.map_map,Function.comp_def] using keys
    obtain ⟨v,param,localHit⟩ := envFromSlots_getElem nd types slot
    refine ⟨hit,?_,v,param,localHit⟩
    rcases List.mem_append.mp needed with readRoot | live
    · obtain ⟨event,h,eq⟩ := List.mem_filterMap.mp readRoot
      cases event with
      | read k t => cases Option.some.inj eq; exact .inl ⟨t,h⟩
      | write | forget => cases eq
    · right
      cases target : lookupPlan plans edge.target with
      | none => simp [target] at live
      | some plan =>
        simpa only [planEnv,target] using (List.mem_filter.mp (show root ∈ plan.incomingRoots.filter _ from target ▸ live)).2

theorem lowerEdgeBlock_sound {slice : Slice} {mGraph : EarlyMemGraph slice} {sGraph : EarlySSAGraph slice}
    {plans : List (BlockPlan slice)} {o} {env : EarlySSAEnv slice} {nr nb edge e}
    (hPlans : plans = (buildBlockPlansAux mGraph mGraph.blocks.toList 0).1)
    (hNd : (mGraph.blocks.toList.map Block.id).Nodup)
    (hHeads : ∀ mBlock ∈ mGraph.blocks.toList, ∃ plan sBlock,
      lookupPlan plans mBlock.id = some plan ∧
      sBlock ∈ sGraph.blocks.toList ∧ sBlock.id = mBlock.id ∧ sBlock.params = plan.params)
    (run : lowerEdgeBlock mGraph plans o env edge nr nb = .ok e) (member : e.block ∈ sGraph.blocks.toList) :
    EdgeLowers mGraph sGraph id
      (fun bid => match lookupPlan plans bid with | some p => p.env | none => SSAEnv.empty)
      env edge e.incoming ∧
    (∀ op ∈ e.block.body, Auxiliary op.instruction) ∧
    ∃ outgoing target, e.block.ending = .jump outgoing ∧ target ∈ sGraph.blocks.toList ∧
      target.id = outgoing.target ∧ outgoing.arguments.map Sigma.fst = target.params.map Sigma.fst := by
  obtain ⟨ops,outgoing,next,body,rfl⟩ := lowerEdgeBlock_result run
  obtain ⟨formed,aux⟩ := lowerEdge_sound hPlans hNd hHeads body
  obtain ⟨transfer,args⟩ := edgePlan_transfer plans env edge nr (freshEdgeId mGraph nb) ops outgoing next
  refine ⟨⟨_,member,?_,_,outgoing,transfer,args,rfl,formed⟩,aux,?_⟩
  · intro m hm eq
    exact (Nat.ne_of_gt ((inputBlock_bound _ nb).2 m hm)) (congrArg BlockId.id eq)
  · obtain ⟨_,_,_,_,_,_,_,_,_,dst,hb,_,tr⟩ := formed
    exact ⟨_,dst,rfl,hb,tr.1,tr.2.1⟩

theorem lowerTerm_sound {slice : Slice} {mGraph : EarlyMemGraph slice} {sGraph : EarlySSAGraph slice}
    {plans : List (BlockPlan slice)} {o} {env : EarlySSAEnv slice} {nr nb term seg}
    (hPlans : plans = (buildBlockPlansAux mGraph mGraph.blocks.toList 0).1)
    (hNd : (mGraph.blocks.toList.map Block.id).Nodup)
    (hHeads : ∀ mBlock ∈ mGraph.blocks.toList, ∃ plan sBlock,
      lookupPlan plans mBlock.id = some plan ∧
      sBlock ∈ sGraph.blocks.toList ∧ sBlock.id = mBlock.id ∧ sBlock.params = plan.params)
    (run : lowerTerm mGraph plans o env term nr nb = .ok seg)
    (extra : ∀ b ∈ seg.extraBlocks, b ∈ sGraph.blocks.toList) :
    TermLowers mGraph sGraph id
      (fun bid => match lookupPlan plans bid with | some p => p.env | none => SSAEnv.empty)
      env seg.body term seg.ending ∧
    (∀ op ∈ seg.body, Auxiliary op.instruction) ∧
    ∀ b ∈ seg.extraBlocks, (∀ op ∈ b.body, Auxiliary op.instruction) ∧
      ∃ outgoing target, b.ending = .jump outgoing ∧ target ∈ sGraph.blocks.toList ∧
        target.id = outgoing.target ∧ outgoing.arguments.map Sigma.fst = target.params.map Sigma.fst := by
  cases lowerTerm_emits run with
  | void | trap => exact ⟨⟨rfl,rfl⟩,nofun,nofun⟩
  | ret h =>
    have hl := lowerRead_sound h .nil
    simp only [List.append_nil] at hl
    exact ⟨⟨_,hl,rfl⟩,fun _ hop => allLoads_auxiliary hl.allLoads hop,nofun⟩
  | jump he =>
    have h := lowerEdgeBlock_sound hPlans hNd hHeads he (extra _ (.head _))
    refine ⟨⟨rfl,_,rfl,h.1⟩,(fun _ m => nomatch m),?_⟩
    intro b m; cases List.mem_singleton.mp m; exact h.2
  | branch ht hy hn =>
    have hl := lowerRead_sound ht .nil
    simp only [List.append_nil] at hl
    have y := lowerEdgeBlock_sound hPlans hNd hHeads hy (extra _ (.head _))
    have n := lowerEdgeBlock_sound hPlans hNd hHeads hn (extra _ (.tail _ (.head _)))
    refine ⟨⟨_,_,_,hl,rfl,y.1,n.1⟩,fun _ hop => allLoads_auxiliary hl.allLoads hop,?_⟩
    intro b mem
    rcases List.mem_cons.mp mem with rfl | m
    · exact y.2
    · cases List.mem_singleton.mp m; exact n.2

end Concrete.Memory.ReferenceSSA
