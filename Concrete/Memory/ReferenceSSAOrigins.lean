import Concrete.Memory.ReferenceSSA

/-! Every origin in a reference SSA graph comes from the Memory input. Eliminated
virtual writes and lifetime operations retain their origins on block boundaries. -/

namespace Concrete.Memory.ReferenceSSA

open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Interfaces

/-- Helper: every origin emitted by `lowerRead` equals the supplied `fallbackOrigin`. -/
private theorem lowerRead_origins {slice : Slice} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice} {ty : EarlyTy}
    {mRead : MemoryRead EarlyTy (EarlyLowering slice).literal ty} {nextReg : Nat}
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    {sRead : SSARead EarlyTy (EarlyLowering slice).literal ty} {nextReg' : Nat}
    (h : lowerRead fallbackOrigin env mRead nextReg = .ok (ops, sRead, nextReg')) :
    ∀ op ∈ ops, ∃ o, fallbackOrigin = some o ∧ op.origin = o := by
  unfold lowerRead at h
  cases mRead with
  | literal _ =>
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
    intro _ hmem; cases hmem
  | copy p | move p =>
    cases hst : p.storage with
    | virtual =>
      simp only [hst] at h
      split at h
      · cases h
      · cases hlook : lookupTyped env p.logical.root ty with
        | none => simp [hlook] at h
        | some sr =>
          simp only [hlook] at h
          rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
          intro _ hmem; cases hmem
    | materialized =>
      simp only [hst] at h
      cases hfb : fallbackOrigin with
      | none => simp [hfb] at h
      | some o =>
        simp only [hfb] at h
        rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
        intro op hmem
        rcases List.mem_singleton.mp hmem with rfl
        exact ⟨o, rfl, rfl⟩

private theorem lowerArgs_origins {slice : Slice} {origin : Origin}
    {env : EarlySSAEnv slice} {types : List EarlyTy}
    {args : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types} {nextReg : Nat}
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    {sArgs : Args (SSARead EarlyTy (EarlyLowering slice).literal) types} {nextReg' : Nat}
    (h : lowerArgs origin env args nextReg = .ok (ops, sArgs, nextReg')) :
    ∀ op ∈ ops, op.origin = origin := by
  induction args generalizing nextReg ops nextReg' with
  | nil =>
    simp only [lowerArgs] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
    intro _ hmem; cases hmem
  | cons arg rest ih =>
    simp only [lowerArgs, bind, Except.bind] at h
    cases h1 : lowerRead (some origin) env arg nextReg with
    | error e => simp [h1] at h
    | ok r1 =>
      rcases r1 with ⟨l1, sArg, nr1⟩
      simp only [h1] at h
      cases h2 : lowerArgs origin env rest nr1 with
      | error e => simp [h2] at h
      | ok r2 =>
        rcases r2 with ⟨l2, sRest, nr2⟩
        simp only [h2, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
        rcases h with ⟨rfl, _⟩
        intro op hmem
        rcases List.mem_append.mp hmem with hL | hR
        · obtain ⟨o, hEq, hOp⟩ := lowerRead_origins h1 op hL
          exact hOp.trans (Option.some.inj hEq).symm
        · exact ih h2 op hR

private theorem lowerOperands_origins {slice : Slice} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice}
    {args : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))} {nextReg : Nat}
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    {sArgs : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))} {nextReg' : Nat}
    (h : lowerOperands fallbackOrigin env args nextReg = .ok (ops, sArgs, nextReg')) :
    ∀ op ∈ ops, ∃ o, fallbackOrigin = some o ∧ op.origin = o := by
  induction args generalizing nextReg ops sArgs nextReg' with
  | nil =>
    simp only [lowerOperands] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
    intro _ hmem; cases hmem
  | cons hd rest ih =>
    rcases hd with ⟨ty, arg⟩
    simp only [lowerOperands, bind, Except.bind] at h
    cases h1 : lowerRead fallbackOrigin env arg nextReg with
    | error e => simp [h1] at h
    | ok r1 =>
      rcases r1 with ⟨l1, sArg, nr1⟩
      simp only [h1] at h
      cases h2 : lowerOperands fallbackOrigin env rest nr1 with
      | error e => simp [h2] at h
      | ok r2 =>
        rcases r2 with ⟨l2, sRest, nr2⟩
        simp only [h2, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
        rcases h with ⟨rfl, _⟩
        intro op hmem
        rcases List.mem_append.mp hmem with hL | hR
        · exact lowerRead_origins h1 op hL
        · exact ih h2 op hR

private theorem lowerWrite_origins {slice : Slice} {origin : Origin} {env : EarlySSAEnv slice}
    {ty : EarlyTy} {mDst : MemoryPlace EarlyTy ty}
    {sRead : SSARead EarlyTy (EarlyLowering slice).literal ty}
    {stores : List (LocatedOp (SSAInst (EarlyLowering slice)))} {env' : EarlySSAEnv slice}
    (h : lowerWrite origin env mDst sRead = .ok (stores, env')) :
    ∀ op ∈ stores, op.origin = origin := by
  unfold lowerWrite at h
  cases hst : mDst.storage with
  | virtual =>
    simp only [hst] at h
    split at h
    · cases h
    · rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
      intro _ hmem; cases hmem
  | materialized =>
    simp only [hst] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
    intro op hmem
    rcases List.mem_singleton.mp hmem with rfl
    rfl

private theorem lowerDestructureBindings_origins {slice : Slice} {origin : Origin}
    {env : EarlySSAEnv slice} {bindings : List (FieldId × Sigma (MemoryPlace EarlyTy))}
    {nextReg : Nat} {sBindings : List (FieldId × Sigma (SSAValue EarlyTy))}
    {stores : List (LocatedOp (SSAInst (EarlyLowering slice)))} {env' : EarlySSAEnv slice}
    {nextReg' : Nat}
    (h : lowerDestructureBindings origin env bindings nextReg = .ok (sBindings, stores, env', nextReg')) :
    ∀ op ∈ stores, op.origin = origin := by
  induction bindings generalizing env nextReg sBindings stores env' nextReg' with
  | nil =>
    simp only [lowerDestructureBindings] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨_, h2⟩
    rcases Prod.mk.inj h2 with ⟨rfl, _⟩
    intro _ hmem; cases hmem
  | cons hd rest ih =>
    rcases hd with ⟨field, ⟨ty, mDst⟩⟩
    simp only [lowerDestructureBindings, bind, Except.bind] at h
    cases h1 : lowerWrite origin env mDst (.value ⟨nextReg⟩) with
    | error e => simp [h1] at h
    | ok r1 =>
      rcases r1 with ⟨s1, envMid⟩
      simp only [h1] at h
      cases h2 : lowerDestructureBindings origin envMid rest (nextReg + 1) with
      | error e => simp [h2] at h
      | ok r2 =>
        rcases r2 with ⟨rb, s2, ef, nr⟩
        simp only [h2, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
        rcases h with ⟨_, rfl, _⟩
        intro op hmem
        rcases List.mem_append.mp hmem with hL | hR
        · exact lowerWrite_origins h1 op hL
        · exact ih h2 op hR

private theorem lowerParamStores_origins {slice : Slice} {fallbackOrigin : Option Origin}
    {beginLife : Bool} {mParams : List (Sigma (MemoryPlace EarlyTy))}
    {sArgs : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))}
    {stores : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    (h : lowerParamStores fallbackOrigin beginLife mParams sArgs = .ok stores) :
    ∀ op ∈ stores, ∃ o, fallbackOrigin = some o ∧ op.origin = o := by
  induction mParams generalizing fallbackOrigin sArgs stores with
  | nil =>
    cases sArgs with
    | nil =>
      simp only [lowerParamStores] at h
      cases Except.ok.inj h
      intro _ hmem; cases hmem
    | cons _ _ => simp [lowerParamStores] at h
  | cons mp mRest ih =>
    cases sArgs with
    | nil => simp [lowerParamStores] at h
    | cons sa sRest =>
      rcases mp with ⟨ty, mParam⟩
      rcases sa with ⟨ty', sArg⟩
      simp only [lowerParamStores] at h
      split at h
      · cases hst : mParam.storage with
        | virtual =>
          simp only [hst] at h
          exact ih h
        | materialized =>
          simp only [hst] at h
          cases hfb : fallbackOrigin with
          | none => simp [hfb] at h
          | some o =>
            simp only [hfb, bind, Except.bind] at h
            cases h2 : lowerParamStores (some o) beginLife mRest sRest with
            | error e => simp [h2] at h
            | ok restStores =>
              simp only [h2, pure, Except.pure, Except.ok.injEq] at h
              subst h
              intro op hmem
              rcases List.mem_append.mp hmem with hL | hR
              · cases beginLife with
                | true =>
                  simp only [↓reduceIte, List.mem_cons, List.not_mem_nil, or_false] at hL
                  rcases hL with rfl | rfl <;> exact ⟨o, rfl, rfl⟩
                | false =>
                  simp only [Bool.false_eq_true, ↓reduceIte, List.mem_singleton] at hL
                  rcases hL with rfl; exact ⟨o, rfl, rfl⟩
              · exact ih h2 op hR
      · cases h

private theorem lowerEdge_origins {slice : Slice} {mGraph : EarlyMemGraph slice}
    {plans : List (BlockPlan slice)} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice} {mEdge : CFGEdge (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))}
    {nextReg : Nat} {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    {sEdge : CFGEdge (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))} {nextReg' : Nat}
    (h : lowerEdge mGraph plans fallbackOrigin env mEdge nextReg = .ok (ops, sEdge, nextReg')) :
    ∀ op ∈ ops, ∃ o, fallbackOrigin = some o ∧ op.origin = o := by
  unfold lowerEdge at h
  cases hTgt : mGraph.blocks.find? (·.id == mEdge.target) with
  | none => simp [hTgt] at h
  | some mTarget =>
    simp only [hTgt, bind, Except.bind] at h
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
          have hSplit : ops = opLoads ++ stores := by
            split at h
            · split at h
              · simp only [pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
                exact h.1.symm
              · cases h
            · cases hG : gatherSlotArgs (SSAEnv.bindParams env mTarget.params sArgReads) targetPlan.virtSlots with
              | error e => simp [hG] at h
              | ok sEdgeArgs =>
                simp only [hG, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
                exact h.1.symm
          subst hSplit
          intro op hmem
          rcases List.mem_append.mp hmem with hL | hR
          · exact lowerOperands_origins hOps op hL
          · exact lowerParamStores_origins hSt op hR

private theorem lowerTerm_origins {slice : Slice} {mGraph : EarlyMemGraph slice}
    {plans : List (BlockPlan slice)} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice} {mEnding : MemoryTerm (EarlyLowering slice)} {nextReg : Nat}
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))} {sEnding : EarlySSATerm slice}
    {nextReg' : Nat}
    (h : lowerTerm mGraph plans fallbackOrigin env mEnding nextReg = .ok (ops, sEnding, nextReg')) :
    (∀ op ∈ ops, ∃ o, fallbackOrigin = some o ∧ op.origin = o) ∧
    sEnding.origins = mEnding.origins := by
  unfold lowerTerm at h
  cases mEnding with
  | ret opt =>
    cases opt with
    | none =>
      rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, h2⟩
      rcases Prod.mk.inj h2 with ⟨rfl, _⟩
      exact ⟨fun _ hm => (List.not_mem_nil hm).elim, rfl⟩
    | some p =>
      rcases p with ⟨ty, mRead⟩
      simp only [bind, Except.bind] at h
      cases hr : lowerRead fallbackOrigin env mRead nextReg with
      | error e => simp [hr] at h
      | ok r =>
        rcases r with ⟨opLoads, sRead, nr⟩
        simp only [hr, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
        rcases h with ⟨rfl, rfl, _⟩
        exact ⟨lowerRead_origins hr, rfl⟩
  | trap kind origin =>
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, h2⟩
    rcases Prod.mk.inj h2 with ⟨rfl, _⟩
    exact ⟨fun _ hm => (List.not_mem_nil hm).elim, rfl⟩
  | invalid => cases h
  | jump mEdge =>
    simp only [bind, Except.bind] at h
    cases he : lowerEdge mGraph plans fallbackOrigin env mEdge nextReg with
    | error e => simp [he] at h
    | ok r =>
      rcases r with ⟨sRem, sEdge, nr⟩
      simp only [he, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
      rcases h with ⟨rfl, rfl, _⟩
      exact ⟨lowerEdge_origins he, rfl⟩
  | branch mTest mYes mNo =>
    simp only [bind, Except.bind] at h
    cases ht : lowerRead fallbackOrigin env mTest nextReg with
    | error e => simp [ht] at h
    | ok rt =>
      rcases rt with ⟨testLoads, sTest, nr1⟩
      simp only [ht] at h
      cases hy : lowerEdge mGraph plans fallbackOrigin env mYes nr1 with
      | error e => simp [hy] at h
      | ok ry =>
        rcases ry with ⟨yesPrefix, sYes, nr2⟩
        simp only [hy] at h
        cases hn : lowerEdge mGraph plans fallbackOrigin env mNo nr2 with
        | error e => simp [hn] at h
        | ok rn =>
          rcases rn with ⟨noPrefix, sNo, nr3⟩
          simp only [hn, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
          rcases h with ⟨rfl, rfl, _⟩
          refine ⟨fun op hm => ?_, rfl⟩
          rcases List.mem_append.mp hm with hLY | hN
          · rcases List.mem_append.mp hLY with hT | hY
            · exact lowerRead_origins ht op hT
            · exact lowerEdge_origins hy op hY
          · exact lowerEdge_origins hn op hN

private def segmentOrigins {slice : Slice} (seg : LoweredSegment slice) : List Origin :=
  seg.body.map LocatedOp.origin ++ seg.boundaryOrigins ++ seg.ending.origins ++
    seg.extraBlocks.flatMap fun blk =>
      blk.body.map LocatedOp.origin ++ blk.boundaryOrigins ++ blk.ending.origins

private theorem segmentOrigins_prepend {slice : Slice} {mOrigin : Origin}
    {mInst : MemoryInst (EarlyLowering slice)}
    {mPost : List (LocatedOp (MemoryInst (EarlyLowering slice)))}
    {mEnding : MemoryTerm (EarlyLowering slice)} {fallbackOrigin : Option Origin}
    {preOps : List (LocatedOp (SSAInst (EarlyLowering slice)))} {preBound : List Origin}
    {seg' : LoweredSegment slice}
    (hPreOps : ∀ op ∈ preOps, op.origin = mOrigin)
    (hPreBound : ∀ o ∈ preBound, o = mOrigin)
    (hWitness : mOrigin ∈ preOps.map LocatedOp.origin ∨ mOrigin ∈ preBound)
    (ihBack : ∀ o ∈ segmentOrigins seg',
      o ∈ mPost.map LocatedOp.origin ∨ o ∈ mEnding.origins ∨ fallbackOrigin = some o)
    (ihFwd : ∀ o, o ∈ mPost.map LocatedOp.origin ∨ o ∈ mEnding.origins → o ∈ segmentOrigins seg') :
    let seg : LoweredSegment slice :=
      ⟨preOps ++ seg'.body, seg'.ending, preBound ++ seg'.boundaryOrigins,
        seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩
    (∀ o ∈ segmentOrigins seg,
      o ∈ (⟨mOrigin, mInst⟩ :: mPost).map LocatedOp.origin ∨ o ∈ mEnding.origins ∨ fallbackOrigin = some o) ∧
    (∀ o, o ∈ (⟨mOrigin, mInst⟩ :: mPost).map LocatedOp.origin ∨ o ∈ mEnding.origins → o ∈ segmentOrigins seg) := by
  intro seg
  have liftBack : ∀ o, o ∈ segmentOrigins seg' →
      o ∈ (⟨mOrigin, mInst⟩ :: mPost).map LocatedOp.origin ∨ o ∈ mEnding.origins ∨ fallbackOrigin = some o := by
    intro o ho
    rcases ihBack o ho with hP | hE | hF
    · exact .inl (List.mem_cons_of_mem _ hP)
    · exact .inr (.inl hE)
    · exact .inr (.inr hF)
  have liftFwd : ∀ o, o ∈ segmentOrigins seg' → o ∈ segmentOrigins seg := by
    intro o ho
    unfold segmentOrigins at ho ⊢
    simp only [seg, List.map_append, List.mem_append] at ho ⊢
    rcases ho with ((h1 | h2) | h3) | h4
    · exact .inl (.inl (.inl (.inr h1)))
    · exact .inl (.inl (.inr (.inr h2)))
    · exact .inl (.inr h3)
    · exact .inr h4
  constructor
  · intro o ho
    unfold segmentOrigins at ho
    simp only [seg, List.map_append, List.mem_append] at ho
    rcases ho with ((((hPO | hB) | (hPB | hBO)) | hEnd) | hEx)
    · obtain ⟨op, hop, rfl⟩ := List.mem_map.mp hPO
      exact .inl (by rw [hPreOps op hop]; exact List.mem_cons_self)
    · exact liftBack o (List.mem_append_left _ (List.mem_append_left _ (List.mem_append_left _ hB)))
    · exact .inl (by rw [hPreBound o hPB]; exact List.mem_cons_self)
    · exact liftBack o (List.mem_append_left _ (List.mem_append_left _ (List.mem_append_right _ hBO)))
    · exact liftBack o (List.mem_append_left _ (List.mem_append_right _ hEnd))
    · exact liftBack o (List.mem_append_right _ hEx)
  · intro o ho
    rcases ho with hBody | hEndO
    · rcases List.mem_cons.mp hBody with rfl | hTail
      · unfold segmentOrigins
        simp only [seg, List.map_append, List.mem_append]
        rcases hWitness with hW | hW
        · exact .inl (.inl (.inl (.inl hW)))
        · exact .inl (.inl (.inr (.inl hW)))
      · exact liftFwd o (ihFwd o (.inl hTail))
    · exact liftFwd o (ihFwd o (.inr hEndO))

private theorem lowerInsts_origins {slice : Slice}
    {classes : AList PlaceId StorageClass} {mGraph : EarlyMemGraph slice}
    {plans : List (BlockPlan slice)} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice} {mBody : List (LocatedOp (MemoryInst (EarlyLowering slice)))}
    {mEnding : MemoryTerm (EarlyLowering slice)} {nextReg nextBlock : Nat}
    {seg : LoweredSegment slice}
    (h : lowerInsts classes mGraph plans fallbackOrigin env mBody mEnding nextReg nextBlock = .ok seg) :
    (∀ o ∈ segmentOrigins seg,
      o ∈ mBody.map LocatedOp.origin ∨ o ∈ mEnding.origins ∨ fallbackOrigin = some o) ∧
    (∀ o, o ∈ mBody.map LocatedOp.origin ∨ o ∈ mEnding.origins → o ∈ segmentOrigins seg) := by
  induction mBody generalizing env nextReg nextBlock seg with
  | nil =>
    simp only [lowerInsts, bind, Except.bind] at h
    cases ht : lowerTerm mGraph plans fallbackOrigin env mEnding nextReg with
    | error e => simp [ht] at h
    | ok r =>
      rcases r with ⟨sRem, sEnding, nr⟩
      simp only [ht, pure, Except.pure, Except.ok.injEq] at h
      subst h
      obtain ⟨hOps, hEnd⟩ := lowerTerm_origins ht
      constructor
      · intro o ho
        simp only [segmentOrigins, List.flatMap_nil, List.append_nil, List.mem_append] at ho
        rcases ho with hBody | hEndO
        · obtain ⟨op, hop, rfl⟩ := List.mem_map.mp hBody
          obtain ⟨o', hfb, heq⟩ := hOps op hop
          exact .inr (.inr (heq ▸ hfb))
        · exact .inr (.inl (hEnd ▸ hEndO))
      · intro o ho
        rcases ho with hNil | hEndO
        · cases hNil
        · simp only [segmentOrigins, List.flatMap_nil, List.append_nil, List.mem_append]
          exact .inr (hEnd.symm ▸ hEndO)
  | cons hd mPost ih =>
    rcases hd with ⟨mOrigin, mInst⟩
    simp only [lowerInsts] at h
    cases hCls : classifyResidualAdd mInst with
    | malformed _ =>
      rw [hCls] at h; cases h
    | residual t mDst mLhs mRhs op checks addresses hRes =>
      rw [hCls] at h
      dsimp only at h
      simp only [bind, Except.bind] at h
      cases hl : lowerRead (some mOrigin) env mLhs nextReg with
      | error e => simp [hl] at h
      | ok rl =>
        rcases rl with ⟨lhsLoads, sLhs, nr1⟩
        simp only [hl] at h
        cases hr : lowerRead (some mOrigin) env mRhs nr1 with
        | error e => simp [hr] at h
        | ok rr =>
          rcases rr with ⟨rhsLoads, sRhs, nr2⟩
          simp only [hr] at h
          have hContRes : ∃ (contStores : List (LocatedOp (SSAInst (EarlyLowering slice))))
              (envCont : EarlySSAEnv slice),
              (∀ x ∈ contStores, x.origin = mOrigin) ∧
              (do
                let contSeg ← lowerInsts classes mGraph plans fallbackOrigin envCont mPost mEnding
                  (nr2 + 3) (nextBlock + 2)
                let trapBlock : EarlySSABlock slice :=
                  ⟨⟨nextBlock⟩, [], [], .trap .overflow mOrigin, []⟩
                let contBlock : EarlySSABlock slice :=
                  ⟨⟨nextBlock + 1⟩, [⟨.scalar (.int t), ⟨nr2 + 2⟩⟩],
                    contStores ++ contSeg.body, contSeg.ending, contSeg.boundaryOrigins⟩
                let addOp : LocatedOp (SSAInst (EarlyLowering slice)) :=
                  ⟨mOrigin, .addWithOverflow t ⟨nr2⟩ ⟨nr2 + 1⟩ sLhs sRhs⟩
                let guardTerm : EarlySSATerm slice :=
                  .branch (.value ⟨nr2 + 1⟩) ⟨⟨nextBlock⟩, []⟩ ⟨⟨nextBlock + 1⟩, [⟨.scalar (.int t), .value ⟨nr2⟩⟩]⟩
                return (⟨lhsLoads ++ rhsLoads ++ [addOp], guardTerm, [],
                  trapBlock :: contBlock :: contSeg.extraBlocks, contSeg.nextReg, contSeg.nextBlock⟩ : LoweredSegment slice)) = .ok seg := by
            cases hst : mDst.storage with
            | virtual =>
              simp only [hst] at h
              split at h
              · cases h
              · exact ⟨[], env.set mDst.logical.root ⟨.scalar (.int t), .value ⟨nr2 + 2⟩⟩,
                  fun _ hm => (List.not_mem_nil hm).elim, h⟩
            | materialized =>
              simp only [hst] at h
              exact ⟨[⟨mOrigin, .store mDst.logical (.value ⟨nr2 + 2⟩)⟩], env,
                fun x hx => by rcases List.mem_singleton.mp hx with rfl; rfl, h⟩
          obtain ⟨contStores, envCont, hContStoreOrig, h⟩ := hContRes
          simp only [bind, Except.bind] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin envCont mPost mEnding
              (nr2 + 3) (nextBlock + 2) with
          | error e => simp [hSeg] at h
          | ok contSeg =>
            simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
            subst h
            obtain ⟨ihBack, ihFwd⟩ := ih hSeg
            have liftCont : ∀ o, o ∈ segmentOrigins contSeg →
                o ∈ mOrigin :: mPost.map LocatedOp.origin ∨ o ∈ mEnding.origins ∨ fallbackOrigin = some o := by
              intro o ho
              rcases ihBack o ho with hP | hE | hF
              · exact .inl (List.mem_cons_of_mem _ hP)
              · exact .inr (.inl hE)
              · exact .inr (.inr hF)
            constructor
            · intro o ho
              simp only [segmentOrigins, List.flatMap_cons, List.map_append, List.map_cons,
                List.map_nil, Terminator.origins, List.append_nil, List.mem_append,
                List.mem_singleton] at ho
              rcases ho with (((hL | hR) | rfl) | hTrap | (((hCS | hCB) | hCBO) | hCE) | hRest)
              · obtain ⟨op', hop', rfl⟩ := List.mem_map.mp hL
                obtain ⟨o', hEq, hOp⟩ := lowerRead_origins hl op' hop'
                exact .inl (by rw [hOp, ← Option.some.inj hEq]; exact List.mem_cons_self)
              · obtain ⟨op', hop', rfl⟩ := List.mem_map.mp hR
                obtain ⟨o', hEq, hOp⟩ := lowerRead_origins hr op' hop'
                exact .inl (by rw [hOp, ← Option.some.inj hEq]; exact List.mem_cons_self)
              · exact .inl List.mem_cons_self
              · rcases hTrap with hNil | rfl
                · cases hNil
                · exact .inl List.mem_cons_self
              · obtain ⟨op', hop', rfl⟩ := List.mem_map.mp hCS
                exact .inl (by rw [hContStoreOrig op' hop']; exact List.mem_cons_self)
              · exact liftCont o (List.mem_append_left _ (List.mem_append_left _ (List.mem_append_left _ hCB)))
              · exact liftCont o (List.mem_append_left _ (List.mem_append_left _ (List.mem_append_right _ hCBO)))
              · exact liftCont o (List.mem_append_left _ (List.mem_append_right _ hCE))
              · exact liftCont o (List.mem_append_right _ hRest)
            · intro o ho
              simp only [segmentOrigins, List.flatMap_cons, List.map_append, List.map_cons,
                List.map_nil, Terminator.origins, List.append_nil, List.mem_append,
                List.mem_singleton]
              rcases ho with hBody | hEndO
              · rcases List.mem_cons.mp hBody with rfl | hTail
                · exact .inl (.inr rfl)
                · have hCSeg := ihFwd o (.inl hTail)
                  simp only [segmentOrigins, List.mem_append] at hCSeg
                  rcases hCSeg with ((h1 | h2) | h3) | h4
                  · exact .inr (.inr (.inl (.inl (.inl (.inr h1)))))
                  · exact .inr (.inr (.inl (.inl (.inr h2))))
                  · exact .inr (.inr (.inl (.inr h3)))
                  · exact .inr (.inr (.inr h4))
              · have hCSeg := ihFwd o (.inr hEndO)
                simp only [segmentOrigins, List.mem_append] at hCSeg
                rcases hCSeg with ((h1 | h2) | h3) | h4
                · exact .inr (.inr (.inl (.inl (.inl (.inr h1)))))
                · exact .inr (.inr (.inl (.inl (.inr h2))))
                · exact .inr (.inr (.inl (.inr h3)))
                · exact .inr (.inr (.inr h4))
    | other hNotRes =>
      rw [hCls] at h
      dsimp only at h
      cases mInst with
      | bind mDst mSrc =>
        simp only [bind, Except.bind] at h
        cases hr : lowerRead (some mOrigin) env mSrc nextReg with
        | error e => simp [hr] at h
        | ok rr =>
          rcases rr with ⟨opLoads, sRead, nr1⟩
          simp only [hr] at h
          cases hw : lowerWrite mOrigin env mDst sRead with
          | error e => simp [hw] at h
          | ok rw' =>
            rcases rw' with ⟨stores, env'⟩
            simp only [hw] at h
            cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock with
            | error e => simp [hSeg] at h
            | ok seg' =>
              simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
              subst h
              obtain ⟨ihBack, ihFwd⟩ := ih hSeg
              have hPre : ∀ op ∈ opLoads ++ stores, op.origin = mOrigin := by
                intro op hop
                rcases List.mem_append.mp hop with hL | hR
                · obtain ⟨o', hEq, hOp⟩ := lowerRead_origins hr op hL
                  exact hOp.trans (Option.some.inj hEq).symm
                · exact lowerWrite_origins hw op hR
              have hWit : mOrigin ∈ (opLoads ++ stores).map LocatedOp.origin ∨
                  mOrigin ∈ (if opLoads.isEmpty && stores.isEmpty then [mOrigin] else []) := by
                cases opLoads with
                | nil =>
                  cases stores with
                  | nil => exact .inr (by simp)
                  | cons st _ => exact .inl (List.mem_map.mpr ⟨st, List.mem_cons_self, hPre st List.mem_cons_self⟩)
                | cons ld _ => exact .inl (List.mem_map.mpr ⟨ld, List.mem_cons_self, hPre ld List.mem_cons_self⟩)
              have hDrop : ∀ o ∈ (if opLoads.isEmpty && stores.isEmpty then [mOrigin] else []), o = mOrigin := by
                intro o ho
                split at ho
                · exact List.mem_singleton.mp ho
                · cases ho
              simpa only [List.append_assoc] using
                segmentOrigins_prepend (mInst := .bind mDst mSrc) hPre hDrop
                  hWit ihBack ihFwd
      | assign mDst mSrc =>
        simp only [bind, Except.bind] at h
        cases hr : lowerRead (some mOrigin) env mSrc nextReg with
        | error e => simp [hr] at h
        | ok rr =>
          rcases rr with ⟨opLoads, sRead, nr1⟩
          simp only [hr] at h
          cases hw : lowerWrite mOrigin env mDst sRead with
          | error e => simp [hw] at h
          | ok rw' =>
            rcases rw' with ⟨stores, env'⟩
            simp only [hw] at h
            cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock with
            | error e => simp [hSeg] at h
            | ok seg' =>
              simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
              subst h
              obtain ⟨ihBack, ihFwd⟩ := ih hSeg
              have hPre : ∀ op ∈ opLoads ++ stores, op.origin = mOrigin := by
                intro op hop
                rcases List.mem_append.mp hop with hL | hR
                · obtain ⟨o', hEq, hOp⟩ := lowerRead_origins hr op hL
                  exact hOp.trans (Option.some.inj hEq).symm
                · exact lowerWrite_origins hw op hR
              have hWit : mOrigin ∈ (opLoads ++ stores).map LocatedOp.origin ∨
                  mOrigin ∈ (if opLoads.isEmpty && stores.isEmpty then [mOrigin] else []) := by
                cases opLoads with
                | nil =>
                  cases stores with
                  | nil => exact .inr (by simp)
                  | cons st _ => exact .inl (List.mem_map.mpr ⟨st, List.mem_cons_self, hPre st List.mem_cons_self⟩)
                | cons ld _ => exact .inl (List.mem_map.mpr ⟨ld, List.mem_cons_self, hPre ld List.mem_cons_self⟩)
              have hDrop : ∀ o ∈ (if opLoads.isEmpty && stores.isEmpty then [mOrigin] else []), o = mOrigin := by
                intro o ho
                split at ho
                · exact List.mem_singleton.mp ho
                · cases ho
              simpa only [List.append_assoc] using
                segmentOrigins_prepend (mInst := .assign mDst mSrc) hPre hDrop
                  hWit ihBack ihFwd
      | op mDst op mArgs checks addresses =>
        simp only [bind, Except.bind] at h
        cases ha : lowerArgs mOrigin env mArgs nextReg with
        | error e => simp [ha] at h
        | ok ra =>
          rcases ra with ⟨opLoads, sArgs, nr1⟩
          simp only [ha] at h
          cases hw : lowerWrite mOrigin env mDst (.value ⟨nr1⟩) with
          | error e => simp [hw] at h
          | ok rw' =>
            rcases rw' with ⟨stores, env'⟩
            simp only [hw] at h
            cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding (nr1 + 1) nextBlock with
            | error e => simp [hSeg] at h
            | ok seg' =>
              simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
              subst h
              obtain ⟨ihBack, ihFwd⟩ := ih hSeg
              let sOp : LocatedOp (SSAInst (EarlyLowering slice)) :=
                ⟨mOrigin, .op ⟨nr1⟩ op sArgs (addresses.map fun p => ⟨p.1, p.2.logical⟩)⟩
              have hPre : ∀ x ∈ opLoads ++ [sOp] ++ stores, x.origin = mOrigin := by
                intro x hx
                rcases List.mem_append.mp hx with hLS | hSt
                · rcases List.mem_append.mp hLS with hL | hS
                  · exact lowerArgs_origins ha x hL
                  · rcases List.mem_singleton.mp hS with rfl; rfl
                · exact lowerWrite_origins hw x hSt
              have hWit : mOrigin ∈ (opLoads ++ [sOp] ++ stores).map LocatedOp.origin ∨ mOrigin ∈ [] :=
                .inl (List.mem_map.mpr ⟨sOp, List.mem_append_left _ (List.mem_append_right _ List.mem_cons_self), rfl⟩)
              simpa only [List.append_assoc, List.nil_append] using
                segmentOrigins_prepend (mInst := .op mDst op mArgs checks addresses) (preBound := [])
                  hPre (fun _ hm => (List.not_mem_nil hm).elim) hWit ihBack ihFwd
      | addWithOverflow t mDst mFlag mLhs mRhs =>
        simp only [bind, Except.bind] at h
        cases hl : lowerRead (some mOrigin) env mLhs nextReg with
        | error e => simp [hl] at h
        | ok rl =>
          rcases rl with ⟨lhsLoads, sLhs, nr1⟩
          simp only [hl] at h
          cases hr : lowerRead (some mOrigin) env mRhs nr1 with
          | error e => simp [hr] at h
          | ok rr =>
            rcases rr with ⟨rhsLoads, sRhs, nr2⟩
            simp only [hr] at h
            split at h
            · cases h
            · rename_i _ rw1 hw1
              rcases rw1 with ⟨dstStores, envMid⟩
              split at h
              · cases h
              · rename_i _ rw2 hw2
                rcases rw2 with ⟨flagStores, env'⟩
                cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding (nr2 + 2) nextBlock with
                | error e => simp [hSeg] at h
                | ok seg' =>
                  simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
                  subst h
                  obtain ⟨ihBack, ihFwd⟩ := ih hSeg
                  let addOp : LocatedOp (SSAInst (EarlyLowering slice)) :=
                    ⟨mOrigin, .addWithOverflow t ⟨nr2⟩ ⟨nr2 + 1⟩ sLhs sRhs⟩
                  have hPre : ∀ x ∈ lhsLoads ++ rhsLoads ++ [addOp] ++ dstStores ++ flagStores, x.origin = mOrigin := by
                    intro x hx
                    rcases List.mem_append.mp hx with h1 | hF
                    · rcases List.mem_append.mp h1 with h2 | hD
                      · rcases List.mem_append.mp h2 with h3 | hA
                        · rcases List.mem_append.mp h3 with hL | hR
                          · obtain ⟨o', hEq, hOp⟩ := lowerRead_origins hl x hL
                            exact hOp.trans (Option.some.inj hEq).symm
                          · obtain ⟨o', hEq, hOp⟩ := lowerRead_origins hr x hR
                            exact hOp.trans (Option.some.inj hEq).symm
                        · rcases List.mem_singleton.mp hA with rfl; rfl
                      · exact lowerWrite_origins hw1 x hD
                    · exact lowerWrite_origins hw2 x hF
                  have hWit : mOrigin ∈ (lhsLoads ++ rhsLoads ++ [addOp] ++ dstStores ++ flagStores).map LocatedOp.origin ∨
                      mOrigin ∈ [] :=
                    .inl (List.mem_map.mpr ⟨addOp,
                      List.mem_append_left _ (List.mem_append_left _ (List.mem_append_right _ List.mem_cons_self)), rfl⟩)
                  have hRes := segmentOrigins_prepend (mInst := .addWithOverflow t mDst mFlag mLhs mRhs)
                    (preBound := []) hPre (fun _ hm => (List.not_mem_nil hm).elim) hWit ihBack ihFwd
                  simp only [addOp, List.append_assoc, List.nil_append] at hRes ⊢
                  exact hRes
      | beginLifetime place =>
        cases hcls : AList.lookup classes place with
        | none => simp [hcls] at h
        | some cls =>
          simp only [hcls, bind, Except.bind] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env mPost mEnding nextReg nextBlock with
          | error e => simp [hSeg] at h
          | ok seg' =>
            simp only [hSeg] at h
            obtain ⟨ihBack, ihFwd⟩ := ih hSeg
            cases cls with
            | virtual =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              simpa only [List.nil_append, List.cons_append] using
                segmentOrigins_prepend (mInst := .beginLifetime place) (preOps := []) (preBound := [mOrigin])
                  (fun _ hm => (List.not_mem_nil hm).elim) (fun _ hm => List.mem_singleton.mp hm)
                  (.inr List.mem_cons_self) ihBack ihFwd
            | materialized =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              simpa only [List.nil_append, List.cons_append] using
                segmentOrigins_prepend (mInst := .beginLifetime place)
                  (preOps := [⟨mOrigin, .beginLifetime place⟩]) (preBound := [])
                  (fun _ hm => by rcases List.mem_singleton.mp hm with rfl; rfl)
                  (fun _ hm => (List.not_mem_nil hm).elim)
                  (.inl List.mem_cons_self) ihBack ihFwd
      | endLifetime place =>
        cases hcls : AList.lookup classes place with
        | none => simp [hcls] at h
        | some cls =>
          simp only [hcls, bind, Except.bind] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin
              (fun p => if p = place then none else env p) mPost mEnding nextReg nextBlock with
          | error e => simp [hSeg] at h
          | ok seg' =>
            simp only [hSeg] at h
            obtain ⟨ihBack, ihFwd⟩ := ih hSeg
            cases cls with
            | virtual =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              simpa only [List.nil_append, List.cons_append] using
                segmentOrigins_prepend (mInst := .endLifetime place) (preOps := []) (preBound := [mOrigin])
                  (fun _ hm => (List.not_mem_nil hm).elim) (fun _ hm => List.mem_singleton.mp hm)
                  (.inr List.mem_cons_self) ihBack ihFwd
            | materialized =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              simpa only [List.nil_append, List.cons_append] using
                segmentOrigins_prepend (mInst := .endLifetime place)
                  (preOps := [⟨mOrigin, .endLifetime place⟩]) (preBound := [])
                  (fun _ hm => by rcases List.mem_singleton.mp hm with rfl; rfl)
                  (fun _ hm => (List.not_mem_nil hm).elim)
                  (.inl List.mem_cons_self) ihBack ihFwd
      | @destructure ty mSrc mBindings =>
        simp only [bind, Except.bind] at h
        have hAggRes : ∃ sAgg : SSAAggregate EarlyTy ty,
            (do
              let (sBindings, stores, env', nr1) ← lowerDestructureBindings mOrigin env mBindings nextReg
              let seg' ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock
              let destrOp : LocatedOp (SSAInst (EarlyLowering slice)) := ⟨mOrigin, .destructure sAgg sBindings⟩
              return (⟨destrOp :: (stores ++ seg'.body), seg'.ending, seg'.boundaryOrigins,
                seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ : LoweredSegment slice)) = .ok seg := by
          cases hst : mSrc.storage with
          | virtual =>
            simp only [hst] at h
            split at h
            · cases h
            · cases hlk : lookupTyped env mSrc.logical.root ty with
              | none => simp [hlk] at h
              | some sr =>
                simp only [hlk] at h
                cases sr with
                | literal _ => cases h
                | value v => exact ⟨.register v, h⟩
          | materialized =>
            simp only [hst] at h
            exact ⟨.materialized mSrc.logical, h⟩
        obtain ⟨sAgg, h⟩ := hAggRes
        simp only [bind, Except.bind] at h
        cases hDb : lowerDestructureBindings mOrigin env mBindings nextReg with
        | error e => simp [hDb] at h
        | ok rDb =>
          rcases rDb with ⟨sBindings, stores, env', nr1⟩
          simp only [hDb] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock with
          | error e => simp [hSeg] at h
          | ok seg' =>
            simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
            subst h
            obtain ⟨ihBack, ihFwd⟩ := ih hSeg
            let destrOp : LocatedOp (SSAInst (EarlyLowering slice)) := ⟨mOrigin, .destructure sAgg sBindings⟩
            have hPre : ∀ x ∈ destrOp :: stores, x.origin = mOrigin := by
              intro x hx
              rcases List.mem_cons.mp hx with rfl | hS
              · rfl
              · exact lowerDestructureBindings_origins hDb x hS
            simpa only [List.cons_append, List.nil_append] using
              segmentOrigins_prepend (mInst := .destructure mSrc mBindings) (preOps := destrOp :: stores)
                (preBound := []) hPre (fun _ hm => (List.not_mem_nil hm).elim)
                (.inl List.mem_cons_self) ihBack ihFwd
      | call callee mDst mArgs checks =>
        simp only [bind, Except.bind] at h
        cases hOps : lowerOperands (some mOrigin) env mArgs nextReg with
        | error e => simp [hOps] at h
        | ok rOps =>
          rcases rOps with ⟨opLoads, sArgs, nr1⟩
          simp only [hOps] at h
          have hDstRes : ∃ (sDst : Option (Sigma (SSAValue EarlyTy)))
              (stores : List (LocatedOp (SSAInst (EarlyLowering slice))))
              (env' : EarlySSAEnv slice) (nr2 : Nat),
              (∀ x ∈ stores, x.origin = mOrigin) ∧
              (do
                let seg' ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr2 nextBlock
                let callOp : LocatedOp (SSAInst (EarlyLowering slice)) := ⟨mOrigin, .call callee sDst sArgs⟩
                return (⟨opLoads ++ [callOp] ++ stores ++ seg'.body, seg'.ending, seg'.boundaryOrigins,
                  seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ : LoweredSegment slice)) = .ok seg := by
            cases mDst with
            | none => exact ⟨none, [], env, nr1, fun _ hm => (List.not_mem_nil hm).elim, h⟩
            | some p =>
              rcases p with ⟨ty, dstPlace⟩
              cases hw : lowerWrite mOrigin env dstPlace (.value ⟨nr1⟩) with
              | error e => simp [hw] at h
              | ok rw' =>
                rcases rw' with ⟨st, envNext⟩
                simp only [hw] at h
                exact ⟨some ⟨ty, ⟨nr1⟩⟩, st, envNext, nr1 + 1, lowerWrite_origins hw, h⟩
          obtain ⟨sDst, stores, env', nr2, hDstOrig, h⟩ := hDstRes
          simp only [bind, Except.bind] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr2 nextBlock with
          | error e => simp [hSeg] at h
          | ok seg' =>
            simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
            subst h
            obtain ⟨ihBack, ihFwd⟩ := ih hSeg
            let callOp : LocatedOp (SSAInst (EarlyLowering slice)) := ⟨mOrigin, .call callee sDst sArgs⟩
            have hPre : ∀ x ∈ opLoads ++ [callOp] ++ stores, x.origin = mOrigin := by
              intro x hx
              rcases List.mem_append.mp hx with hLC | hSt
              · rcases List.mem_append.mp hLC with hL | hC
                · obtain ⟨o', hEq, hOp⟩ := lowerOperands_origins hOps x hL
                  exact hOp.trans (Option.some.inj hEq).symm
                · rcases List.mem_singleton.mp hC with rfl; rfl
              · exact hDstOrig x hSt
            have hWit : mOrigin ∈ (opLoads ++ [callOp] ++ stores).map LocatedOp.origin ∨ mOrigin ∈ [] :=
              .inl (List.mem_map.mpr ⟨callOp, List.mem_append_left _ (List.mem_append_right _ List.mem_cons_self), rfl⟩)
            simpa only [List.append_assoc, List.nil_append] using
              segmentOrigins_prepend (mInst := .call callee mDst mArgs checks) (preBound := [])
                hPre (fun _ hm => (List.not_mem_nil hm).elim) hWit ihBack ihFwd

private theorem blockFallbackOrigin_mem {slice : Slice} {globalFallback : Option Origin}
    {mBlock : EarlyMemBlock slice} {o : Origin}
    (h : blockFallbackOrigin globalFallback mBlock = some o) :
    o ∈ (mBlock.body.map LocatedOp.origin ++ mBlock.boundaryOrigins ++ mBlock.ending.origins) ∨
      globalFallback = some o := by
  unfold blockFallbackOrigin at h
  cases h1 : mBlock.boundaryOrigins with
  | cons b _ =>
    simp only [h1, List.head?_cons, Option.orElse_some, Option.some.injEq] at h
    subst h
    exact .inl (by simp)
  | nil =>
    simp only [h1, List.head?_nil, Option.orElse_none] at h
    cases h2 : mBlock.body with
    | cons op _ =>
      simp only [h2, List.head?_cons, Option.map_some, Option.orElse_some, Option.some.injEq] at h
      subst h
      exact .inl (by simp)
    | nil =>
      simp only [h2, List.head?_nil, Option.map_none, Option.orElse_none] at h
      cases h3 : mBlock.ending.origins with
      | cons e _ =>
        simp only [h3, List.head?_cons, Option.orElse_some, Option.some.injEq] at h
        subst h
        exact .inl (by simp)
      | nil =>
        simp only [h3, List.head?_nil, Option.orElse_none] at h
        exact .inr h

private theorem lowerBlocks_origins {slice : Slice}
    {classes : AList PlaceId StorageClass} {mGraph : EarlyMemGraph slice}
    {plans : List (BlockPlan slice)} {globalFallback : Option Origin}
    {mBlocks : List (EarlyMemBlock slice)} {nextReg nextBlock : Nat}
    {sBlocks : List (EarlySSABlock slice)} {nr nb : Nat}
    (h : lowerBlocks classes mGraph plans globalFallback mBlocks nextReg nextBlock = .ok (sBlocks, nr, nb)) :
    (∀ o ∈ sBlocks.flatMap (fun b => b.body.map LocatedOp.origin ++ b.boundaryOrigins ++ b.ending.origins),
      o ∈ mBlocks.flatMap (fun b => b.body.map LocatedOp.origin ++ b.boundaryOrigins ++ b.ending.origins) ∨
      globalFallback = some o) ∧
    (∀ o ∈ mBlocks.flatMap (fun b => b.body.map LocatedOp.origin ++ b.boundaryOrigins ++ b.ending.origins),
      o ∈ sBlocks.flatMap (fun b => b.body.map LocatedOp.origin ++ b.boundaryOrigins ++ b.ending.origins)) := by
  induction mBlocks generalizing nextReg nextBlock sBlocks nr nb with
  | nil =>
    simp only [lowerBlocks] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
    exact ⟨fun _ hm => (List.not_mem_nil hm).elim, fun _ hm => (List.not_mem_nil hm).elim⟩
  | cons mBlock rest ih =>
    simp only [lowerBlocks, bind, Except.bind] at h
    cases hp : lookupPlan plans mBlock.id with
    | none => simp [hp] at h
    | some plan =>
      simp only [hp] at h
      have hEntryRes : ∃ entryStores,
          (∀ op ∈ entryStores, ∃ o, blockFallbackOrigin globalFallback mBlock = some o ∧ op.origin = o) ∧
          (do
            let seg ← lowerInsts classes mGraph plans (blockFallbackOrigin globalFallback mBlock)
              plan.env mBlock.body mBlock.ending nextReg nextBlock
            let headBlock : EarlySSABlock slice :=
              ⟨mBlock.id, plan.params, entryStores ++ seg.body, seg.ending,
                mBlock.boundaryOrigins ++ seg.boundaryOrigins⟩
            let (restBlocks, nrFinal, nbFinal) ←
              lowerBlocks classes mGraph plans globalFallback rest seg.nextReg seg.nextBlock
            return (headBlock :: (seg.extraBlocks ++ restBlocks), nrFinal, nbFinal)) = .ok (sBlocks, nr, nb) := by
        split at h
        · split at h
          · cases h
          · rename_i entryStores he
            exact ⟨entryStores, lowerParamStores_origins he, h⟩
        · exact ⟨[], fun _ hm => (List.not_mem_nil hm).elim, h⟩
      obtain ⟨entryStores, hEntryOrig, h⟩ := hEntryRes
      simp only [bind, Except.bind] at h
      cases hSeg : lowerInsts classes mGraph plans (blockFallbackOrigin globalFallback mBlock)
          plan.env mBlock.body mBlock.ending nextReg nextBlock with
      | error e => simp [hSeg] at h
      | ok seg =>
        simp only [hSeg] at h
        cases hRest : lowerBlocks classes mGraph plans globalFallback rest seg.nextReg seg.nextBlock with
        | error e => simp [hRest] at h
        | ok rRest =>
          rcases rRest with ⟨restBlocks, nrF, nbF⟩
          simp only [hRest, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
          rcases h with ⟨rfl, _⟩
          obtain ⟨segBack, segFwd⟩ := lowerInsts_origins hSeg
          obtain ⟨restBack, restFwd⟩ := ih hRest
          have liftSeg : ∀ o, o ∈ segmentOrigins seg →
              o ∈ mBlock.body.map LocatedOp.origin ++ mBlock.boundaryOrigins ++ mBlock.ending.origins ∨
              globalFallback = some o := by
            intro o ho
            rcases segBack o ho with hB | hE | hFb
            · exact .inl (List.mem_append_left _ (List.mem_append_left _ hB))
            · exact .inl (List.mem_append_right _ hE)
            · exact blockFallbackOrigin_mem hFb
          constructor
          · intro o ho
            rw [List.flatMap_cons, List.flatMap_append, List.map_append] at ho
            rw [List.flatMap_cons, List.mem_append]
            have hIn : o ∈ entryStores.map LocatedOp.origin ∨ o ∈ mBlock.boundaryOrigins ∨
                o ∈ segmentOrigins seg ∨
                o ∈ restBlocks.flatMap (fun b => b.body.map LocatedOp.origin ++ b.boundaryOrigins ++ b.ending.origins) := by
              simp only [List.mem_append] at ho
              rcases ho with ((((hES | hSB) | (hMBO | hSBO)) | hSEnd) | (hEx | hR))
              · exact .inl hES
              · exact .inr (.inr (.inl (List.mem_append_left _ (List.mem_append_left _ (List.mem_append_left _ hSB)))))
              · exact .inr (.inl hMBO)
              · exact .inr (.inr (.inl (List.mem_append_left _ (List.mem_append_left _ (List.mem_append_right _ hSBO)))))
              · exact .inr (.inr (.inl (List.mem_append_left _ (List.mem_append_right _ hSEnd))))
              · exact .inr (.inr (.inl (List.mem_append_right _ hEx)))
              · exact .inr (.inr (.inr hR))
            rcases hIn with hES | hMBO | hSegO | hR
            · obtain ⟨op', hop', rfl⟩ := List.mem_map.mp hES
              obtain ⟨o', hFb, hOp⟩ := hEntryOrig op' hop'
              rcases blockFallbackOrigin_mem (hOp ▸ hFb) with hMB | hGF
              · exact .inl (.inl hMB)
              · exact .inr hGF
            · exact .inl (.inl (List.mem_append_left _ (List.mem_append_right _ hMBO)))
            · rcases liftSeg o hSegO with hMB | hGF
              · exact .inl (.inl hMB)
              · exact .inr hGF
            · rcases restBack o hR with hRM | hGF
              · exact .inl (.inr hRM)
              · exact .inr hGF
          · intro o ho
            simp only [List.flatMap_cons, List.flatMap_append, List.map_append, List.mem_append] at ho ⊢
            rcases ho with (((hMB | hMBO) | hME) | hRM)
            · have hS := segFwd o (.inl hMB)
              simp only [segmentOrigins, List.mem_append] at hS
              rcases hS with ((h1 | h2) | h3) | h4
              · exact .inl (.inl (.inl (.inr h1)))
              · exact .inl (.inl (.inr (.inr h2)))
              · exact .inl (.inr h3)
              · exact .inr (.inl h4)
            · exact .inl (.inl (.inr (.inl hMBO)))
            · have hS := segFwd o (.inr hME)
              simp only [segmentOrigins, List.mem_append] at hS
              rcases hS with ((h1 | h2) | h3) | h4
              · exact .inl (.inl (.inl (.inr h1)))
              · exact .inl (.inl (.inr (.inr h2)))
              · exact .inl (.inr h3)
              · exact .inr (.inl h4)
            · exact .inr (.inr (restFwd o hRM))


private theorem originlessTerm_origins {slice : Slice} (graph : EarlyMemGraph slice)
    (roots : List (PlaceId × EarlyTy)) (env : EarlySSAEnv slice) (sink) (t : MemoryTerm (EarlyLowering slice)) :
    (originlessTerm graph roots env sink t).origins = [] := by
  cases t <;> simp only [originlessTerm]
  all_goals first | rfl | split <;> first | rfl | split <;> rfl

private theorem originlessGraph_origins {slice : Slice} (g : EarlyMemGraph slice) (ls : LocalTypes EarlyTy)
    (entry : EarlyMemBlock slice) : (originlessGraph g ls entry).origins Terminator.origins = [] := by
  simp only [originlessGraph, CFG.origins, List.toList_toArray, List.flatMap_cons, List.map_nil,
    Terminator.origins, List.nil_append, List.flatMap_append, List.flatMap_map,
    List.append_eq_nil_iff, List.flatMap_eq_nil_iff]
  split <;> refine ⟨fun _ _ => originlessTerm_origins .., ?_⟩ <;> simp

private theorem lowerFunction_origins {slice : Slice}
    {storage : AList FnId (AList PlaceId StorageClass)} {globalFallback : Option Origin}
    {fn : FnId} {mLocals : LocalTypes EarlyTy} {mGraph : EarlyMemGraph slice}
    {fn' : FnId} {sLocals : LocalTypes EarlyTy} {sGraph : EarlySSAGraph slice}
    (h : lowerFunction storage globalFallback (fn, mLocals, mGraph) = .ok (fn', sLocals, sGraph)) :
    fn' = fn ∧
    (∀ o ∈ sGraph.origins Terminator.origins,
      o ∈ mGraph.origins Terminator.origins ∨ globalFallback = some o) ∧
    (∀ o ∈ mGraph.origins Terminator.origins, o ∈ sGraph.origins Terminator.origins) := by
  simp only [lowerFunction, bind, Except.bind, pure, Except.pure] at h
  split at h
  next hNo =>
    split at h <;> try contradiction
    simp only [Except.ok.injEq, Prod.mk.injEq] at h
    rcases h with ⟨rfl, rfl, rfl⟩
    have hEmpty := List.isEmpty_iff.mp (Bool.and_eq_true_iff.mp hNo).2
    rw [originlessGraph_origins, hEmpty]
    simp
  next =>
    split at h <;> try contradiction
    rename_i out hb
    rcases out with ⟨blocks, nr, nb⟩
    simp only [Except.ok.injEq, Prod.mk.injEq] at h
    rcases h with ⟨rfl, rfl, rfl⟩
    obtain ⟨hBack, hFwd⟩ := lowerBlocks_origins hb
    refine ⟨rfl, ?_, ?_⟩
    · intro o ho
      unfold CFG.origins at ho ⊢
      rcases hBack o ho with hM | hFnFb
      · exact .inl hM
      · cases hHead : mGraph.origins Terminator.origins with
        | nil =>
          simp only [hHead, List.head?_nil, Option.orElse_none] at hFnFb
          exact .inr hFnFb
        | cons o0 _ =>
          simp only [hHead, List.head?_cons, Option.orElse_some, Option.some.injEq] at hFnFb
          subst hFnFb
          exact .inl (by unfold CFG.origins at hHead; rw [hHead]; exact List.mem_cons_self)
    · intro o ho
      unfold CFG.origins at ho ⊢
      exact hFwd o ho

private theorem lowerFunctions_origins {slice : Slice}
    {storage : AList FnId (AList PlaceId StorageClass)} {globalFallback : Option Origin}
    {mFns : AList FnId (LocalTypes EarlyTy × EarlyMemGraph slice)}
    {sFns : AList FnId (LocalTypes EarlyTy × EarlySSAGraph slice)}
    (h : lowerFunctions storage globalFallback mFns = .ok sFns) :
    (∀ o ∈ sFns.flatMap (fun f => f.2.2.origins Terminator.origins),
      o ∈ mFns.flatMap (fun f => f.2.2.origins Terminator.origins) ∨ globalFallback = some o) ∧
    (∀ o ∈ mFns.flatMap (fun f => f.2.2.origins Terminator.origins),
      o ∈ sFns.flatMap (fun f => f.2.2.origins Terminator.origins)) := by
  induction mFns generalizing sFns with
  | nil =>
    simp only [lowerFunctions] at h
    cases Except.ok.inj h
    exact ⟨fun _ hm => (List.not_mem_nil hm).elim, fun _ hm => (List.not_mem_nil hm).elim⟩
  | cons hd rest ih =>
    rcases hd with ⟨fn, mLocals, mGraph⟩
    simp only [lowerFunctions, bind, Except.bind] at h
    cases h1 : lowerFunction storage globalFallback (fn, mLocals, mGraph) with
    | error e => simp [h1] at h
    | ok lf =>
      rcases lf with ⟨fn', sLocals, sGraph⟩
      simp only [h1] at h
      cases h2 : lowerFunctions storage globalFallback rest with
      | error e => simp [h2] at h
      | ok tail =>
        simp only [h2, pure, Except.pure, Except.ok.injEq] at h
        subst h
        obtain ⟨_, hBack1, hFwd1⟩ := lowerFunction_origins h1
        obtain ⟨hBack2, hFwd2⟩ := ih h2
        constructor
        · intro o ho
          simp only [List.flatMap_cons, List.mem_append] at ho ⊢
          rcases ho with hL | hR
          · rcases hBack1 o hL with hM | hGF
            · exact .inl (.inl hM)
            · exact .inr hGF
          · rcases hBack2 o hR with hM | hGF
            · exact .inl (.inr hM)
            · exact .inr hGF
        · intro o ho
          simp only [List.flatMap_cons, List.mem_append] at ho ⊢
          rcases ho with hL | hR
          · exact .inl (hFwd1 o hL)
          · exact .inr (hFwd2 o hR)

/-- `buildSSA` preserves the exact set of origins unconditionally (`PreservesOrigins`). -/
theorem buildSSA_preservesOrigins {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    (hOk : buildSSA memory = .ok ssa) :
    PreservesOrigins memory.origins ssa.origins := by
  unfold buildSSA at hOk
  cases hFns : lowerFunctions memory.storage memory.origins.head? memory.functions with
  | error e => simp [hFns, bind, Except.bind] at hOk
  | ok functions =>
    simp only [hFns, bind, Except.bind] at hOk
    split at hOk
    · cases Except.ok.inj hOk
      obtain ⟨hBack, hFwd⟩ := lowerFunctions_origins hFns
      constructor
      · intro o ho
        rcases hBack o ho with hM | hHead
        · exact hM
        · cases hOrig : memory.origins with
          | nil => simp [hOrig] at hHead
          | cons o0 _ =>
            simp only [hOrig, List.head?_cons, Option.some.injEq] at hHead
            subst hHead
            exact List.mem_cons_self
      · exact hFwd
    · cases hOk


end Concrete.Memory.ReferenceSSA
