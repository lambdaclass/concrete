import Concrete.Memory.ReferenceRegisters
import Concrete.Memory.ReferenceSSAOrigins
import Concrete.Memory.ReferenceSSATrace
import Concrete.Memory.ReferenceBindings
import Concrete.Memory.BindingStarts
import Concrete.Interfaces.Contracts

/-! The generated segments cover all source blocks and every emitted add belongs
to its owning source block's trace. -/

namespace Concrete.Memory.ReferenceSSA

open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Interfaces

private def countVirtsBefore : List (Sigma (MemoryPlace EarlyTy)) → Nat → Nat
  | [], _ => 0
  | _, 0 => 0
  | ⟨_, p⟩ :: tl, n + 1 =>
    (match p.storage with | .virtual => 1 | .materialized => 0) + countVirtsBefore tl n

private theorem virtualParamSlot_exists (params : List (Sigma (MemoryPlace EarlyTy)))
    (whole : WholeVirtual params)
    (extraVirts : List (PlaceId × EarlyTy)) :
    ∃ slot : Nat → Nat,
      (∀ i j, i < params.length → j < params.length → slot i = slot j → i = j) ∧
      ∀ i ty (mParam : MemoryPlace EarlyTy ty),
        params[i]? = some ⟨ty, mParam⟩ → mParam.storage = .virtual →
        mParam.logical.path = [] ∧
        (virtualParamsOf params ++ extraVirts)[slot i]? = some (mParam.logical.root, ty) := by
  let rawVirts := virtualParamsOf params
  have hCountGet : ∀ (ps : List (Sigma (MemoryPlace EarlyTy))) (i : Nat) (ty : EarlyTy)
      (mParam : MemoryPlace EarlyTy ty),
      ps[i]? = some ⟨ty, mParam⟩ → mParam.storage = .virtual →
      countVirtsBefore ps i <
        (ps.filterMap fun ⟨ty, p⟩ => match p.storage with | .virtual => some (p.logical.root, ty) | .materialized => none).length ∧
      (ps.filterMap fun ⟨ty, p⟩ => match p.storage with | .virtual => some (p.logical.root, ty) | .materialized => none)[countVirtsBefore ps i]? =
        some (mParam.logical.root, ty) := by
    intro ps
    induction ps with
    | nil => intro i _ _ hGet; simp at hGet
    | cons hd tl ih =>
      intro i ty mParam hGet hVirt
      rcases hd with ⟨ty', p'⟩
      cases i with
      | zero =>
        simp only [List.getElem?_cons_zero, Option.some.injEq, Sigma.mk.injEq] at hGet
        rcases hGet with ⟨rfl, hpEq⟩
        cases eq_of_heq hpEq
        simp [countVirtsBefore, hVirt]
      | succ k =>
        simp only [List.getElem?_cons_succ] at hGet
        obtain ⟨hLt, hG⟩ := ih k ty mParam hGet hVirt
        cases hst : p'.storage with
        | virtual =>
          simp only [countVirtsBefore, List.filterMap_cons, hst, List.length_cons]
          refine ⟨by rw [Nat.add_comm 1]; exact Nat.add_lt_add_right hLt 1, ?_⟩
          rw [Nat.add_comm 1]
          exact hG
        | materialized =>
          simp only [countVirtsBefore, List.filterMap_cons, hst, Nat.zero_add]
          exact ⟨hLt, hG⟩
  have hCountStrict : ∀ (ps : List (Sigma (MemoryPlace EarlyTy))) (i j : Nat)
      (tyi : EarlyTy) (pi : MemoryPlace EarlyTy tyi),
      i < j → ps[i]? = some ⟨tyi, pi⟩ → pi.storage = .virtual →
      countVirtsBefore ps i < countVirtsBefore ps j := by
    intro ps
    induction ps with
    | nil => intro i _ _ _ _ hGet; simp at hGet
    | cons hd tl ih =>
      intro i j tyi pi hLt hGet hVirt
      rcases hd with ⟨ty', p'⟩
      cases j with
      | zero => omega
      | succ j' =>
        cases i with
        | zero =>
          simp only [List.getElem?_cons_zero, Option.some.injEq, Sigma.mk.injEq] at hGet
          rcases hGet with ⟨rfl, hpEq⟩
          cases eq_of_heq hpEq
          simp only [countVirtsBefore, hVirt]
          omega
        | succ i' =>
          simp only [List.getElem?_cons_succ] at hGet
          have hSub := ih i' j' tyi pi (by omega) hGet hVirt
          simp only [countVirtsBefore]
          omega
  let slot : Nat → Nat := fun i =>
    match params[i]? with
    | some ⟨_, p⟩ =>
      match p.storage with
      | .virtual => countVirtsBefore params i
      | .materialized => rawVirts.length + i
    | none => rawVirts.length + i
  refine ⟨slot, ?_, ?_⟩
  · intro i j hi hj hEq
    have hSlotCase : ∀ k, k < params.length →
        (∃ (ty : EarlyTy) (p : MemoryPlace EarlyTy ty), params[k]? = some ⟨ty, p⟩ ∧ p.storage = .virtual ∧
          slot k = countVirtsBefore params k ∧ slot k < rawVirts.length) ∨
        slot k = rawVirts.length + k := by
      intro k hk
      have hGet : params[k]? = some params[k] := List.getElem?_eq_getElem hk
      rcases hP : params[k] with ⟨ty, p⟩
      have hG' : params[k]? = some ⟨ty, p⟩ := by rw [hGet, hP]
      cases hst : p.storage with
      | virtual =>
        have hLt := (hCountGet params k ty p hG' hst).1
        have hSlotK : slot k = countVirtsBefore params k := by simp [slot, hG', hst]
        exact .inl ⟨ty, p, hG', hst, hSlotK, hSlotK.symm ▸ hLt⟩
      | materialized =>
        exact .inr (by simp [slot, hG', hst])
    rcases hSlotCase i hi with ⟨tyi, pi, hGi, hVi, hSi, hLti⟩ | hSi
    · rcases hSlotCase j hj with ⟨tyj, pj, hGj, hVj, hSj, hLtj⟩ | hSj
      · cases Nat.lt_trichotomy i j with
        | inl hLt =>
          have h := hCountStrict params i j tyi pi hLt hGi hVi
          omega
        | inr hGe =>
          cases hGe with
          | inl hE => exact hE
          | inr hGt =>
            have h := hCountStrict params j i tyj pj hGt hGj hVj
            omega
      · omega
    · rcases hSlotCase j hj with ⟨_, _, _, _, _, hLtj⟩ | hSj
      · omega
      · omega
  · intro i ty mParam hGet hVirt
    have hPath : mParam.logical.path = [] := by
      have hMem := List.mem_of_getElem? hGet
      exact whole _ hMem hVirt
    obtain ⟨hLt, hRawGet⟩ := hCountGet params i ty mParam hGet hVirt
    refine ⟨hPath, ?_⟩
    have hSlotEq : slot i = countVirtsBefore params i := by simp [slot, hGet, hVirt]
    rw [hSlotEq]
    exact (List.getElem?_append_left (l₂ := extraVirts) (show countVirtsBefore params i < (virtualParamsOf params).length from hLt)).trans hRawGet

private theorem orphan_start {slice : Slice} {g : EarlyMemGraph slice} {b : EarlyMemBlock slice}
    (entry : ∃ a ∈ g.blocks.toList, a.id = g.entry) (mem : b ∈ g.blocks.toList)
    (orphan : ∀ a ∈ g.blocks.toList, ∀ e ∈ a.ending.successors, e.target ≠ b.id) :
    b.id ∈ g.bindingStarts := by
  obtain ⟨a, ha, aid⟩ := entry
  obtain ⟨start, hs, reaches⟩ := cfgBindingStarts_cover (g.blocks.toList.map Block.id)
    (g.blocks.toList.flatMap fun blk => blk.ending.successors.map fun e => (blk.id,e.target)) g.entry b.id
    (List.mem_map.mpr ⟨a,ha,aid⟩) (List.mem_map.mpr ⟨b,mem,rfl⟩)
  cases reaches with
  | refl => exact hs
  | snoc _ edge _ _ =>
    obtain ⟨blk,hb,atBlock⟩ := List.mem_flatMap.mp edge
    obtain ⟨e,he,eq⟩ := List.mem_map.mp atBlock
    exact False.elim (orphan blk hb e he (congrArg Prod.snd eq))

private theorem member_recorded {slice : Slice} (k) (sb : EarlySSABlock slice)
    {ops : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))} {op}
    (member : op ∈ ops) (r : recorded k op.instruction) :
    (sb,op) ∈ addOpsOfBody k sb ops :=
  List.mem_filterMap.mpr ⟨op, member, by simp [r]⟩

private theorem recorded_aux_false {slice : Slice} (k) {i : LegacySSAInst (EarlyLowering slice)}
    (aux : Auxiliary i) : recorded k i = false := by
  cases i <;> first | rfl | exact aux.elim

private def targets {A B : Type} (t : Terminator A B) := t.successors.map CFGEdge.target

private theorem edgeBlock_targets {slice : Slice} {g ps o} {env : EarlySSAEnv slice} {e n k out}
    (run : lowerEdgeBlock g ps o env e n k = .ok out) :
    out.incoming.target = out.block.id ∧ targets out.block.ending = [e.target] := by
  obtain ⟨ops,outgoing,next,body,rfl⟩ := lowerEdgeBlock_result run
  refine ⟨rfl,?_⟩
  suffices outgoing.target = e.target by exact congrArg (fun id => [id]) this
  simp only [lowerEdge,bind,Except.bind,pure,Except.pure] at body
  repeat' first | contradiction | split at body
  all_goals cases body; rfl

private theorem segment_targets {slice : Slice} {cs g plans o} {env : EarlySSAEnv slice} {ops term nr nb seg}
    (run : lowerInsts cs g plans o env ops term nr nb = .ok seg) (id : BlockId) :
    (targets seg.ending).count id + (seg.extraBlocks.flatMap fun b => targets b.ending).count id =
      (seg.extraBlocks.map Block.id).count id + (targets term).count id := by
  induction ops generalizing env nr nb seg with
  | nil =>
    cases lowerTerm_emits run with
    | ret | void | trap => simp [targets,Terminator.successors]
    | @jump e out he =>
      obtain ⟨i,t⟩ := edgeBlock_targets he
      change [out.incoming.target].count id + (targets out.block.ending ++ []).count id =
        [out.block.id].count id + [e.target].count id
      rw [i,t,List.append_nil]
    | @branch _ y n _ _ _ yes no _ hy hn =>
      obtain ⟨iy,ty⟩ := edgeBlock_targets hy
      obtain ⟨in',tn⟩ := edgeBlock_targets hn
      change [yes.incoming.target,no.incoming.target].count id +
          (targets yes.block.ending ++ (targets no.block.ending ++ [])).count id =
        [yes.block.id,no.block.id].count id + [y.target,n.target].count id
      rw [iy,in',ty,tn]; rfl
  | cons op rest ih =>
    obtain ⟨origin,inst⟩ := op
    simp only [lowerInsts] at run
    cases c : classifyResidualAdd inst with
    | malformed => rw [c] at run; cases run
    | residual t dst lhs rhs op checks addresses check =>
      rw [c] at run
      cases ds : dst.storage <;> simp only [ds,bind,Except.bind,pure,Except.pure] at run
      all_goals
        repeat' first | contradiction | split at run
        all_goals
          cases Except.ok.inj run
          have tail := ih (by assumption)
          simp only [targets,Terminator.successors,List.map_cons,List.map_nil,List.flatMap_cons,
            List.nil_append,List.count_append,List.count_cons,List.count_nil] at tail ⊢
          omega
    | other =>
      rw [c] at run
      cases inst <;> simp only [bind,Except.bind,pure,Except.pure] at run
      all_goals
        repeat' first | contradiction | split at run
        all_goals
          cases Except.ok.inj run
          have tail := ih (by assumption)
          exact tail

private theorem lowerBlocks_targets {slice : Slice} {cs g plans o} {src : List (EarlyMemBlock slice)}
    {nr nb dst nr' nb'} (run : lowerBlocks cs g plans o src nr nb = .ok (dst,nr',nb')) (id : BlockId) :
    (src.map Block.id).count id + (dst.flatMap fun b => targets b.ending).count id =
      (dst.map Block.id).count id + (src.flatMap fun b => targets b.ending).count id := by
  induction src generalizing nr nb dst with
  | nil => cases run; rfl
  | cons b bs ih =>
    simp only [lowerBlocks,bind,Except.bind,pure,Except.pure] at run
    repeat' first | contradiction | split at run
    all_goals
      cases Except.ok.inj run
      have seg := segment_targets (by assumption) id
      have rest := ih (by assumption)
      simp only [List.map_cons,List.map_append,List.flatMap_cons,List.flatMap_append,List.count_cons,List.count_append] at *
      omega

theorem regularGraph_lowersFrom {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    (wf : memory.HandoffWF (language := sliceLanguage slice))
    {fn mLocals mGraph} (hf : (fn,mLocals,mGraph) ∈ memory.functions)
    {classes globalFallback blocks nr nb entry pro}
    (found : mGraph.blocks.find? (·.id == mGraph.entry) = some entry)
    (hb : lowerBlocks classes mGraph (computeBlockPlans mGraph).1
      ((mGraph.origins Terminator.origins).head?.orElse (fun _ => globalFallback))
      mGraph.blocks.toList (computeBlockPlans mGraph).2
      (mGraph.blocks.toList.foldl (fun n b => max n (b.id.id + 1)) 0) = .ok (blocks,nr,nb))
    (pr : lowerPrologue entry ((mGraph.origins Terminator.origins).head?.orElse (fun _ => globalFallback)) nr nb = .ok pro) :
    LegacySSAGraph.LowersFrom mGraph (⟨pro.id, (pro :: blocks).toArray⟩ : EarlySSAGraph slice) := by
  have cfg := ((wf.tablesWF.2.2.2.2.2.2 _ _ _ hf).2.1)
  have hNd := cfg.1
  let plans := (computeBlockPlans mGraph).1
  let sGraph : EarlySSAGraph slice := ⟨pro.id, (pro :: blocks).toArray⟩
  have hHeads : ∀ mBlock ∈ mGraph.blocks.toList, ∃ plan sBlock,
      lookupPlan plans mBlock.id = some plan ∧
      sBlock ∈ sGraph.blocks.toList ∧ sBlock.id = mBlock.id ∧ sBlock.params = plan.params := by
    intro m hm
    obtain ⟨pl,s,hit,mem,i,ps⟩ := lowerBlocks_has_heads hb m hm
    exact ⟨pl,s,hit,List.mem_cons_of_mem _ mem,i,ps⟩
  let envAt : BlockId → EarlySSAEnv slice :=
    fun bid => match lookupPlan plans bid with | some p => p.env | none => LegacySSAEnv.empty
  -- Inductively build the finite `emittedTable` and verify every block and every `addWithOverflow`.
  have hBlksLowers :
      ∀ (mBlocks : List (EarlyMemBlock slice)) (nReg nBlk : Nat)
        (sBlks : List (EarlySSABlock slice)) (nrF nbF : Nat),
        (mBlocks.map Block.id).Nodup →
        (∀ b ∈ mBlocks, b ∈ mGraph.blocks.toList) →
        (∀ sb ∈ sBlks, sb ∈ sGraph.blocks.toList) →
        lowerBlocks classes mGraph plans
          ((mGraph.origins Terminator.origins).head?.orElse (fun _ => globalFallback))
          mBlocks nReg nBlk = .ok (sBlks, nrF, nbF) →
        ∃ table : AList BlockId (OccurrenceKind → LegacyAddOccurrences (EarlyLowering slice)),
          (List.map Prod.fst table = mBlocks.map Block.id) ∧
          (∀ mBlock ∈ mBlocks,
            ∃ sBlock ∈ sBlks, sBlock.id = mBlock.id ∧
                (∃ slot : Nat → Nat,
                  (∀ i j, i < mBlock.params.length → j < mBlock.params.length → slot i = slot j → i = j) ∧
                  ∀ i ty (mParam : MemoryPlace EarlyTy ty),
                    mBlock.params[i]? = some ⟨ty, mParam⟩ → mParam.storage = .virtual →
                    mParam.logical.path = [] ∧
                    ∃ v : LegacySSAValue EarlyTy ty, sBlock.params[slot i]? = some ⟨ty, v⟩ ∧
                      envAt mBlock.id mParam.logical.root = some ⟨ty, .value v⟩) ∧
                ((∀ b ∈ mGraph.blocks.toList, ∀ e ∈ b.ending.successors, e.target ≠ mBlock.id) →
                  ∀ root val, envAt mBlock.id root = some val →
                    ∃ p ∈ mBlock.params, p.2.storage = .virtual ∧ p.2.logical.root = root) ∧
                LegacySSAGraph.InstsLowerTrace mGraph sGraph id envAt sBlock (envAt mBlock.id)
                  mBlock.body mBlock.ending sBlock.body (((AList.lookup table mBlock.id).getD (fun _ => [])) .overflow)
                          (((AList.lookup table mBlock.id).getD (fun _ => [])) .plain)) ∧
          (∀ k sBlock, sBlock ∈ sBlks → ∀ sOp ∈ sBlock.body, recorded k sOp.instruction →
            ∃ mBlock ∈ mBlocks, (sBlock, sOp) ∈ ((AList.lookup table mBlock.id).getD (fun _ => [])) k) := by
    intro mBlocks
    induction mBlocks with
    | nil =>
      intro nReg nBlk sBlks nrF nbF _ _ _ hLB
      simp only [lowerBlocks] at hLB
      rcases Prod.mk.inj (Except.ok.inj hLB) with ⟨rfl, _⟩
      exact ⟨[], rfl, fun _ hm => (List.not_mem_nil hm).elim, fun _ _ hm => (List.not_mem_nil hm).elim⟩
    | cons mBlock rest ih =>
      intro nReg nBlk sBlks nrF nbF hSubNd hSubIn hSBlksIn hLB
      simp only [List.map_cons, List.nodup_cons] at hSubNd
      have hMIn : mBlock ∈ mGraph.blocks.toList := hSubIn mBlock List.mem_cons_self
      simp only [lowerBlocks, bind, Except.bind] at hLB
      cases hp : lookupPlan plans mBlock.id with
      | none => simp [hp] at hLB
      | some plan =>
        simp only [hp] at hLB
        split at hLB <;> try contradiction
        rename_i seg hSeg
        split at hLB <;> try contradiction
        rename_i res hRest
        obtain ⟨restBlks,nEnd,bEnd⟩ := res
        cases Except.ok.inj hLB
        let headBlock : EarlySSABlock slice :=
          ⟨mBlock.id, plan.params, seg.body, seg.ending,
            mBlock.boundaryOrigins ++ seg.boundaryOrigins⟩
        have hExtraIn : ∀ eb ∈ seg.extraBlocks, eb ∈ sGraph.blocks.toList :=
          fun eb heb => hSBlksIn eb (List.mem_cons_of_mem _ (List.mem_append_left _ heb))
        have hRestIn : ∀ sb ∈ restBlks, sb ∈ sGraph.blocks.toList :=
          fun sb hsb => hSBlksIn sb (List.mem_cons_of_mem _ (List.mem_append_right _ hsb))
        obtain ⟨restTable, hRestKeys, hRestLowers, hRestAcc⟩ :=
          ih seg.nextReg seg.nextBlock restBlks nEnd bEnd hSubNd.2
            (fun b hb => hSubIn b (List.mem_cons_of_mem _ hb)) hRestIn hRest
        have hHeadLowers : LegacySSAGraph.InstsLowerTrace mGraph sGraph id envAt headBlock plan.env
            mBlock.body mBlock.ending seg.body (segmentAddOps .overflow headBlock seg) (segmentAddOps .plain headBlock seg) :=
          lowerInsts_lowers rfl hNd hHeads hSeg
            (sBlock := headBlock) (preOps := []) rfl rfl hExtraIn
        obtain ⟨first, hLook2⟩ := lookupPlan_buildBlockPlansAux (g := mGraph) hNd hMIn 0
        change lookupPlan plans mBlock.id = _ at hLook2
        rw [hp] at hLook2
        have planEq := Option.some.inj hLook2
        let table := (mBlock.id, fun k => segmentAddOps k headBlock seg) :: restTable
        refine ⟨table, by simp [table, hRestKeys], ?_, ?_⟩
        · intro mb hmb
          rcases List.mem_cons.mp hmb with rfl | hMbRest
          · let extraVirts := (MemoryGraph.incomingBindings mGraph (sliceLanguage slice).operands.isCopy mb.id).filter
              fun f => !((virtualParamsOf mb.params).any (·.1 == f.1))
            have slots : plan.virtSlots = incomingSlots mGraph mb := by simp [planEq,makePlan]
            have hSlotsEq : plan.virtSlots = virtualParamsOf mb.params ++ extraVirts := slots
            have hSlotsNd := slots ▸ incomingSlots_keys wf hf hMIn
            have hParTy : plan.params.map Sigma.fst = plan.virtSlots.map Prod.snd := by
              simp [planEq, makePlan, allocFreshParams_types]
            have hEnvEq : plan.env = envFromSlots plan.virtSlots plan.params := by simp [planEq,makePlan]
            have hNoPred (none : ∀ b ∈ mGraph.blocks.toList, ∀ e ∈ b.ending.successors, e.target ≠ mb.id) :
                extraVirts = [] := by
              letI : DecidableEq (sliceLanguage slice).operands.Ty := inferInstanceAs (DecidableEq EarlyTy)
              have empty := (wf.promotion.2.2.1 _ hf).start_empty (orphan_start cfg.2.1 hMIn none)
              change MemoryGraph.incomingBindings mGraph _ mb.id = [] at empty
              unfold extraVirts
              rw [empty]
              rfl
            obtain ⟨slot, hSlotInj, hSlotGet⟩ :=
              virtualParamSlot_exists mb.params
                (fun p hp => wf.promotion.2.2.2.1 _ hf _ hMIn p
                  (List.mem_append_left _ (List.mem_append_left _ hp))) extraVirts
            refine ⟨headBlock,List.mem_cons_self,rfl,⟨slot, hSlotInj, fun i ty mParam hGet hVirt => ?_⟩, ?_, ?_⟩
            · obtain ⟨hPath, hSlotAt⟩ := hSlotGet i ty mParam hGet hVirt
              rw [← hSlotsEq] at hSlotAt
              obtain ⟨v, hParGet, hEnvGet⟩ := envFromSlots_getElem hSlotsNd hParTy hSlotAt
              refine ⟨hPath, v, hParGet, ?_⟩
              dsimp only [envAt]
              rw [hp]
              dsimp only
              rw [hEnvEq]
              exact hEnvGet
            · intro hNone root val hEnvVal
              simp only [envAt, hp, hEnvEq] at hEnvVal
              rcases val with ⟨vty, sRead⟩
              obtain ⟨idx, v, _, hSlGet, _⟩ := envFromSlots_some hParTy hEnvVal
              rw [hSlotsEq, hNoPred hNone, List.append_nil] at hSlGet
              have hMemVP := List.mem_of_getElem? hSlGet

              obtain ⟨⟨pty, p⟩, hPMem, hCond⟩ := List.mem_filterMap.mp hMemVP
              cases hst : p.storage with
              | virtual =>
                simp only [hst, Option.some.injEq, Prod.mk.injEq] at hCond
                exact ⟨⟨pty, p⟩, hPMem, hst, hCond.1⟩
              | materialized => simp [hst] at hCond
            · simpa [table,AList.lookup,envAt,hp] using hHeadLowers
          · obtain ⟨sb, hsbMem, hsbId, grounded⟩ := hRestLowers mb hMbRest
            have hMbNe : mBlock.id ≠ mb.id := by
              intro heq
              exact hSubNd.1 (heq ▸ List.mem_map.mpr ⟨mb, hMbRest, rfl⟩)
            have hTblEq : AList.lookup table mb.id = AList.lookup restTable mb.id := by
              simp [table, AList.lookup, hMbNe]
            refine ⟨sb,List.mem_cons_of_mem _ (List.mem_append_right _ hsbMem),hsbId,?_⟩
            rw [hTblEq]
            exact grounded
        · intro k sb hsb sOp hsOp occurs
          rcases List.mem_cons.mp hsb with rfl | hSbTail
          · refine ⟨mBlock, .head _, ?_⟩
            simp only [table, AList.lookup, ↓reduceIte, Option.getD_some, segmentAddOps]
            exact List.mem_append_left _ (member_recorded k headBlock hsOp occurs)
          · rcases List.mem_append.mp hSbTail with hEx | hR
            · refine ⟨mBlock, .head _, ?_⟩
              simp only [table, AList.lookup, ↓reduceIte, Option.getD_some, segmentAddOps]
              exact List.mem_append_right _ (List.mem_flatMap.mpr ⟨sb,hEx,member_recorded k sb hsOp occurs⟩)
            · obtain ⟨mb,hmb,hm⟩ := hRestAcc k sb hR sOp hsOp occurs
              have ne : mBlock.id ≠ mb.id := fun eq => hSubNd.1 (eq ▸ List.mem_map.mpr ⟨mb,hmb,rfl⟩)
              exact ⟨mb,.tail _ hmb,by simpa [table,AList.lookup,ne] using hm⟩
  obtain ⟨table,_,byBlock,cover⟩ :=
    hBlksLowers mGraph.blocks.toList _ _ blocks nr nb hNd (fun _ h => h) (fun _ h => List.mem_cons_of_mem _ h) hb
  have hm := Array.mem_def.mp (Array.mem_of_find?_eq_some found)
  have entryMatches := Array.find?_some found
  have eid : entry.id = mGraph.entry := eq_of_beq entryMatches
  obtain ⟨_,pars,stores,jump,_⟩ := lowerPrologue_result pr
  obtain ⟨pst,aux⟩ := lowerParamStores_sound stores
  have countCover k sb (hs : sb ∈ sGraph.blocks.toList) op (ho : op ∈ sb.body) (r : recorded k op.instruction) :
      ∃ m ∈ mGraph.blocks.toList, (sb,op) ∈ ((AList.lookup table m.id).getD (fun _ => [])) k := by
    rcases List.mem_cons.mp hs with rfl | hs
    · exact Bool.noConfusion ((recorded_aux_false k (aux op ho)).symm.trans r)
    · exact cover k sb hs op ho r
  refine ⟨id,envAt,fun b => ((AList.lookup table b).getD (fun _ => [])) .overflow,
    fun b => ((AList.lookup table b).getD (fun _ => [])) .plain,?_,?_,?_,?_,?_⟩
  · have types : pro.params.map Sigma.fst = entry.params.map Sigma.fst := pars ▸ allocFreshParams_types _ _
    obtain ⟨plan,head,hit,mem,i,ps⟩ := hHeads entry hm
    obtain ⟨first,hplan⟩ := lookupPlan_buildBlockPlansAux (g := mGraph) hNd hm 0
    change lookupPlan plans entry.id = _ at hplan
    cases Option.some.inj (hit.symm.trans hplan)
    have slots := entrySlots (wf.promotion.2.2.1 _ hf) hm eid
    have nd := incomingSlots_keys wf hf hm
    rw [slots] at nd
    have argsTy : (paramReads (slice := slice) pro.params).map Sigma.fst = entry.params.map Sigma.fst := by
      simpa [paramReads,List.map_map,Function.comp_def] using types
    obtain ⟨outTypes,send⟩ := forwardedParams_slots _ _ nd argsTy
    refine ⟨entry,hm,eid,pro,.head _,rfl,(prologueScope hNd hb pr).2,types,pst,head,mem,i.trans eid,?_,?_⟩
    · simpa [id_eq,← eid, forwardedParams, paramReads] using jump
    · rw [← eid]
      refine ⟨i,?_,?_⟩
      · rw [ps]
        simpa [makePlan,slots,allocFreshParams_types,forwardedParams,paramReads] using outTypes
      · intro root ty rd has
        simp only [envAt,hit,makePlan,slots] at has
        obtain ⟨idx,v,rfl,slot,param⟩ := envFromSlots_some (allocFreshParams_types _ _) has
        obtain ⟨arg,atArg,hitArg⟩ := send idx root ty slot
        refine ⟨idx,v,arg,rfl,?_,?_,hitArg⟩
        · simpa only [ps,makePlan,slots] using param
        · simpa [forwardedParams,paramReads] using atArg
  · intro b h
    obtain ⟨sb,hm,eq,ok⟩ := byBlock b h
    exact ⟨sb,List.mem_cons_of_mem _ hm,eq,ok⟩
  · intro sb hs op ho
    cases eq : op.instruction with
    | addWithOverflow => exact countCover .overflow sb hs op ho (by simp [recorded,eq])
    | _ => trivial
  · intro sb hs op ho p
    apply countCover .plain sb hs op ho
    cases eq : op.instruction with
    | op => simpa [eq,recorded,LegacySSAInst.IsPlainAdd] using p
    | _ => rw [eq] at p; exact False.elim p
  · apply List.perm_iff_count.mpr
    intro k
    have counts := lowerBlocks_targets hb k
    have one : targets pro.ending = [mGraph.entry] := by rw [jump]; exact congrArg List.singleton eid
    change ((pro.id :: mGraph.blocks.toList.map Block.id) ++
      ((pro :: blocks).flatMap fun b => targets b.ending)).count k =
      ((mGraph.entry :: (pro :: blocks).map Block.id) ++
        (mGraph.blocks.toList.flatMap fun b => targets b.ending)).count k
    simp only [List.count_append,List.flatMap_cons,List.map_cons,one,List.singleton_append,List.count_cons]
    have balance (a b c d x y : Nat) (eq : a + b = c + d) :
        (a + x) + (b + y) = ((c + x) + y) + d := by omega
    exact balance _ _ _ _ _ _ counts

private theorem body_empty_of_origins_empty {P I T : Type} (g : CFG P (LocatedOp I) T)
    (terms : T → List Origin) (empty : g.origins terms = []) {b} (hb : b ∈ g.blocks.toList) :
    b.body = [] := by
  have eq := List.flatMap_eq_nil_iff.mp empty b hb
  exact List.map_eq_nil_iff.mp (List.append_eq_nil_iff.mp (List.append_eq_nil_iff.mp eq).1).1

/-- A regular function has the full graph correspondence. An originless function
has empty instruction lists in both representations. -/
theorem lowerFunction_correspondence {slice : Slice} {profile : Profile}
    {m : EarlyMem slice profile} (wf : Memory.HandoffWF m) {fn ls mg}
    (member : (fn,ls,mg) ∈ m.functions) {fallback fn' ls' sg}
    (ok : lowerFunction m.storage fallback (fn,ls,mg) = .ok (fn',ls',sg)) :
    sg.LowersFrom mg ∨ (¬ mg.HasResidualAdd ∧ ∀ b ∈ sg.blocks.toList, b.body = []) := by
  simp only [lowerFunction, bind, Except.bind, pure, Except.pure] at ok
  split at ok <;> try contradiction
  rename_i entry found
  split at ok
  next h =>
    injection ok with eq
    cases eq
    have empty := List.isEmpty_iff.mp (Bool.and_eq_true_iff.mp h).2
    refine .inr ⟨?_,fun b hb => body_empty_of_origins_empty _ _ (originlessGraph_origins ..) hb⟩
    rintro ⟨b,hb,op,ho,_⟩
    rw [body_empty_of_origins_empty mg _ empty hb] at ho
    exact List.not_mem_nil ho
  next =>
    split at ok <;> try contradiction
    rename_i out hb
    rcases out with ⟨blocks, nr, nb⟩
    split at ok <;> try contradiction
    rename_i pro pr
    cases Except.ok.inj ok
    exact .inl (regularGraph_lowersFrom wf member found hb pr)

end Concrete.Memory.ReferenceSSA
