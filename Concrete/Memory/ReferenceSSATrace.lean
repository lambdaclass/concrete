import Concrete.Memory.ReferenceSSAContinuations

/-! The reference lowering records each checked or plain addition in the block that
actually contains it, including the extra segments of a split block. -/

namespace Concrete.Memory.ReferenceSSA

open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Interfaces

inductive OccurrenceKind where | overflow | plain deriving DecidableEq

def recorded {slice : Slice} (k : OccurrenceKind) : LegacySSAInst (EarlyLowering slice) → Bool
  | .addWithOverflow .. => decide (k = .overflow)
  | .op (opcode := code) .. => decide (k = .plain ∧ code = .arithmetic (.plain .add))
  | _ => false

def addOpsOfBody {slice : Slice} (k : OccurrenceKind) (sBlock : EarlySSABlock slice)
    (ops : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))) : LegacyAddOccurrences (EarlyLowering slice) :=
  ops.filterMap fun op => if recorded k op.instruction then some (sBlock, op) else none

def segmentAddOps {slice : Slice} (k : OccurrenceKind) (sBlock : EarlySSABlock slice)
    (seg : LoweredSegment slice) : LegacyAddOccurrences (EarlyLowering slice) :=
  addOpsOfBody k sBlock seg.body ++ seg.extraBlocks.flatMap fun eb => addOpsOfBody k eb eb.body

theorem addOpsOfBody_append {slice : Slice} (k : OccurrenceKind) (sBlock : EarlySSABlock slice)
    (xs ys : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))) :
    addOpsOfBody k sBlock (xs ++ ys) = addOpsOfBody k sBlock xs ++ addOpsOfBody k sBlock ys :=
  List.filterMap_append

theorem addOpsOfBody_eq_nil {slice : Slice} (k : OccurrenceKind) (sBlock : EarlySSABlock slice)
    {ops : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))} (aux : ∀ op ∈ ops, Auxiliary op.instruction) :
    addOpsOfBody k sBlock ops = [] := by
  apply List.filterMap_eq_nil_iff.mpr
  intro op ho
  have ok := aux op ho
  change (if recorded k op.instruction then _ else _) = _
  cases e : op.instruction <;> rw [e] at ok <;> first | rfl | exact ok.elim

theorem lowerInsts_lowers {slice : Slice}
    {classes : AList PlaceId StorageClass}
    {mGraph : EarlyMemGraph slice} {sGraph : EarlySSAGraph slice}
    {plans : List (BlockPlan slice)} {fallbackOrigin : Option Origin}
    (hPlans : plans = (buildBlockPlansAux mGraph mGraph.blocks.toList 0).1)
    (hNd : (mGraph.blocks.toList.map Block.id).Nodup)
    (hHeads : ∀ mBlock ∈ mGraph.blocks.toList, ∃ plan sBlock,
      lookupPlan plans mBlock.id = some plan ∧
      sBlock ∈ sGraph.blocks.toList ∧ sBlock.id = mBlock.id ∧ sBlock.params = plan.params)
    {env : EarlySSAEnv slice}
    {mBody : List (LocatedOp (MemoryInst (EarlyLowering slice)))}
    {mEnding : MemoryTerm (EarlyLowering slice)} {nextReg nextBlock : Nat}
    {seg : LoweredSegment slice}
    (h : lowerInsts classes mGraph plans fallbackOrigin env mBody mEnding nextReg nextBlock = .ok seg)
    {sBlock : EarlySSABlock slice} {preOps : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))}
    (hBodyEq : sBlock.body = preOps ++ seg.body)
    (hEndEq : sBlock.ending = seg.ending)
    (hExtraIn : ∀ eb ∈ seg.extraBlocks, eb ∈ sGraph.blocks.toList) :
    LegacySSAGraph.InstsLowerTrace mGraph sGraph id
      (fun bid => match lookupPlan plans bid with | some p => p.env | none => LegacySSAEnv.empty)
      sBlock env mBody mEnding seg.body (segmentAddOps .overflow sBlock seg) (segmentAddOps .plain sBlock seg) := by
  let envAt : BlockId → EarlySSAEnv slice :=
    fun bid => match lookupPlan plans bid with | some p => p.env | none => LegacySSAEnv.empty
  induction mBody generalizing env nextReg nextBlock seg sBlock preOps with
  | nil =>
    obtain ⟨term,head,aux⟩ := lowerTerm_sound hPlans hNd hHeads h hExtraIn
    have empty (k) : segmentAddOps k sBlock seg = [] := by
      simp only [segmentAddOps,addOpsOfBody_eq_nil k sBlock head,List.nil_append]
      exact List.flatMap_eq_nil_iff.mpr fun eb m => addOpsOfBody_eq_nil k eb (aux eb m).1
    rw [empty .overflow, empty .plain]
    exact .nil (hEndEq.symm ▸ term)
  | cons hd mPost ih =>
    rcases hd with ⟨mOrigin, mInst⟩
    simp only [lowerInsts] at h
    cases hCls : classifyResidualAdd mInst with
    | malformed _ => rw [hCls] at h; cases h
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
          let sDst : LegacySSAValue EarlyTy (.scalar (.int t)) := ⟨nr2⟩
          let sFlag : LegacySSAValue EarlyTy (.scalar .bool) := ⟨nr2 + 1⟩
          let contVal : LegacySSAValue EarlyTy (.scalar (.int t)) := ⟨nr2 + 2⟩
          let trapId : BlockId := ⟨nextBlock⟩
          let contId : BlockId := ⟨nextBlock + 1⟩
          let addOp : LocatedOp (LegacySSAInst (EarlyLowering slice)) :=
            ⟨mOrigin, .addWithOverflow t sDst sFlag sLhs sRhs⟩
          let cont := continuationPlan classes env mDst sDst (nr2+2)
          let noEdge : CFGEdge (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal)) :=
            ⟨contId, cont.arguments⟩
          let guardTerm : EarlySSATerm slice :=
            .branch (.value sFlag) ⟨trapId, []⟩ noEdge
          have hContRes : ∃ (contStores : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))),
              (∀ op ∈ contStores, Auxiliary op.instruction) ∧
              (match mDst.storage with
               | .virtual =>
                 mDst.logical.path = [] ∧
                 contStores = []
               | .materialized =>
                 contStores = [⟨mOrigin, .store mDst.logical (.value contVal)⟩]) ∧
              (do
                let contSeg ← lowerInsts classes mGraph plans fallbackOrigin cont.env mPost mEnding
                  cont.nextReg (nextBlock + 2)
                let trapBlock : EarlySSABlock slice :=
                  ⟨trapId, [], [], .trap .overflow mOrigin, []⟩
                let contBlock : EarlySSABlock slice :=
                  ⟨contId, cont.params,
                    contStores ++ contSeg.body, contSeg.ending, contSeg.boundaryOrigins⟩
                return (⟨lhsLoads ++ rhsLoads ++ [addOp], guardTerm, [],
                  trapBlock :: contBlock :: contSeg.extraBlocks, contSeg.nextReg, contSeg.nextBlock⟩ : LoweredSegment slice)) = .ok seg := by
            cases hst : mDst.storage with
            | virtual =>
              simp only [hst] at h
              split at h
              · cases h
              · rename_i hPath
                have hPathEmpty : mDst.logical.path = [] := by
                  cases hp : mDst.logical.path with
                  | nil => rfl
                  | cons _ _ => simp [hp] at hPath
                exact ⟨[],
                  fun _ hm => (List.not_mem_nil hm).elim, ⟨hPathEmpty, rfl⟩, h⟩
            | materialized =>
              simp only [hst] at h
              exact ⟨[⟨mOrigin, .store mDst.logical (.value contVal)⟩],
                fun x hx => by rcases List.mem_singleton.mp hx with rfl; trivial, rfl, h⟩
          obtain ⟨contStores, hCSNoAdd, hCSMatch, h⟩ := hContRes
          simp only [bind, Except.bind] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin cont.env mPost mEnding
              cont.nextReg (nextBlock + 2) with
          | error e => simp [hSeg] at h
          | ok contSeg =>
            simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
            subst h
            have hLI := lowerRead_sound hl .nil
            have hRI := lowerRead_sound hr .nil
            simp only [List.append_nil] at hLI hRI
            have hLL := hLI.allLoads
            have hRL := hRI.allLoads
            have hPair := lowerRead_sound hl hRI
            let trapBlock : EarlySSABlock slice := ⟨trapId, [], [], .trap .overflow mOrigin, []⟩
            let contBlock : EarlySSABlock slice :=
              ⟨contId, cont.params,
                contStores ++ contSeg.body, contSeg.ending, contSeg.boundaryOrigins⟩
            have hTrapIn : trapBlock ∈ sGraph.blocks.toList := hExtraIn trapBlock List.mem_cons_self
            have hContIn : contBlock ∈ sGraph.blocks.toList :=
              hExtraIn contBlock (List.mem_cons_of_mem _ List.mem_cons_self)
            have hContExtraIn : ∀ eb ∈ contSeg.extraBlocks, eb ∈ sGraph.blocks.toList :=
              fun eb heb => hExtraIn eb (List.mem_cons_of_mem _ (List.mem_cons_of_mem _ heb))
            have hGuard : sGraph.BlockGuardsAddWithOverflow sBlock t mOrigin sDst sFlag sLhs sRhs
                noEdge contBlock contVal := by
              refine ⟨by intro heq; dsimp only [sDst, sFlag] at heq; omega, ?_, ⟨trapId, []⟩, trapBlock,
                hEndEq, rfl, hTrapIn, rfl, rfl, rfl, rfl, hContIn, rfl,
                by intro heq; have h1 := BlockId.mk.inj heq; omega,
                continuation_types .., 0, rfl, rfl⟩
              rw [hBodyEq, ← List.append_assoc]
              exact List.getLast?_concat
            have hContLowers := ih hSeg (sBlock := contBlock) (preOps := contStores) rfl rfl hContExtraIn
            have hEmEq (k) : segmentAddOps k sBlock
                ⟨lhsLoads ++ rhsLoads ++ [addOp], guardTerm, [],
                  trapBlock :: contBlock :: contSeg.extraBlocks, contSeg.nextReg, contSeg.nextBlock⟩ =
                (if k = .overflow then [(sBlock, addOp)] else []) ++ segmentAddOps k contBlock contSeg := by
              unfold segmentAddOps
              dsimp only
              rw [addOpsOfBody_append, addOpsOfBody_append,
                addOpsOfBody_eq_nil k sBlock (fun op hm => allLoads_auxiliary hLL hm),
                addOpsOfBody_eq_nil k sBlock (fun op hm => allLoads_auxiliary hRL hm)]
              simp only [List.nil_append, List.flatMap_cons, trapBlock, contBlock,
                addOpsOfBody_append, addOpsOfBody_eq_nil k _ hCSNoAdd]
              cases k <;> rfl
            rw [hEmEq .overflow,hEmEq .plain]
            have trans := continuation_transfer classes env mDst sDst (nr2+2) contBlock contId rfl rfl
            apply LegacySSAGraph.InstsLowerTrace.residualAdd (.mk hRes) hPair hGuard (envCont := cont.env)
              (envAfter := if mDst.storage = .virtual then env.set mDst.logical.root ⟨_,.value sDst⟩ else env)
              _ rfl hContLowers
            cases hst : mDst.storage with
            | virtual =>
              simp only [hst, ↓reduceIte] at trans hCSMatch ⊢
              exact ⟨hCSMatch.1,rfl,trans,by simp [cont, continuationPlan,hst,LegacySSAEnv.set,contVal]; rfl,hCSMatch.2⟩
            | materialized =>
              simp only [hst, reduceCtorEq, ↓reduceIte] at trans hCSMatch ⊢
              exact ⟨trivial,trans,hCSMatch⟩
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
              have hImg := lowerRead_sound hr .nil
              simp only [List.append_nil] at hImg
              have hAllL := hImg.allLoads
              obtain ⟨hWD, hStNoAdd⟩ := lowerWrite_sound hw
              have hEmEq (k) : ∀ bo, segmentAddOps k sBlock
                  ⟨opLoads ++ stores ++ seg'.body, seg'.ending, bo, seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                  segmentAddOps k sBlock seg' := by
                intro bo
                simp only [segmentAddOps, addOpsOfBody_append,
                  addOpsOfBody_eq_nil k sBlock (fun op hm => allLoads_auxiliary hAllL hm),
                  addOpsOfBody_eq_nil k sBlock hStNoAdd, List.nil_append]
              rw [hEmEq .overflow,hEmEq .plain]
              exact .bind hImg hWD
                (ih hSeg (preOps := preOps ++ opLoads ++ stores)
                  (by simpa [List.append_assoc] using hBodyEq) hEndEq hExtraIn)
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
              have hImg := lowerRead_sound hr .nil
              simp only [List.append_nil] at hImg
              have hAllL := hImg.allLoads
              obtain ⟨hWD, hStNoAdd⟩ := lowerWrite_sound hw
              have hEmEq (k) : ∀ bo, segmentAddOps k sBlock
                  ⟨opLoads ++ stores ++ seg'.body, seg'.ending, bo, seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                  segmentAddOps k sBlock seg' := by
                intro bo
                simp only [segmentAddOps, addOpsOfBody_append,
                  addOpsOfBody_eq_nil k sBlock (fun op hm => allLoads_auxiliary hAllL hm),
                  addOpsOfBody_eq_nil k sBlock hStNoAdd, List.nil_append]
              rw [hEmEq .overflow,hEmEq .plain]
              exact .assign hImg hWD
                (ih hSeg (preOps := preOps ++ opLoads ++ stores)
                  (by simpa [List.append_assoc] using hBodyEq) hEndEq hExtraIn)
      | @op opcode types ty mDst op mArgs checks addresses =>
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
              have hArgsImg := lowerArgs_sound ha
              have hAllL := hArgsImg.allLoads
              obtain ⟨hWD, hStNoAdd⟩ := lowerWrite_sound hw
              let sOp : LocatedOp (LegacySSAInst (EarlyLowering slice)) :=
                ⟨mOrigin, .op ⟨nr1⟩ op sArgs (addresses.map fun p => ⟨p.1, p.2.logical⟩)⟩
              have hEmEq (k) : segmentAddOps k sBlock
                  ⟨opLoads ++ [sOp] ++ stores ++ seg'.body, seg'.ending, seg'.boundaryOrigins,
                    seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                  (if k = .plain ∧ opcode = .arithmetic (.plain .add) then [(sBlock,sOp)] else []) ++
                    segmentAddOps k sBlock seg' := by
                simp only [segmentAddOps, addOpsOfBody_append,
                  addOpsOfBody_eq_nil k sBlock (fun op hm => allLoads_auxiliary hAllL hm),
                  addOpsOfBody_eq_nil k sBlock hStNoAdd, List.nil_append]
                cases k <;> by_cases ar : opcode = .arithmetic (.plain .add) <;> simp [sOp, addOpsOfBody, recorded, ar]
              rw [hEmEq .overflow,hEmEq .plain]
              have hLow := LegacySSAGraph.InstsLowerTrace.op hNotRes hArgsImg hWD
                (ih hSeg (preOps := preOps ++ opLoads ++ [sOp] ++ stores)
                  (by simpa [sOp, List.append_assoc] using hBodyEq) hEndEq hExtraIn)
              by_cases ar : opcode = .arithmetic (.plain .add) <;> simpa [ar,sOp] using hLow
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
                  have hLI := lowerRead_sound hl .nil
                  have hRI := lowerRead_sound hr .nil
                  simp only [List.append_nil] at hLI hRI
                  have hLL := hLI.allLoads
                  have hRL := hRI.allLoads
                  have hPair := lowerRead_sound hl hRI
                  obtain ⟨hWD1, hNA1⟩ := lowerWrite_sound hw1
                  obtain ⟨hWD2, hNA2⟩ := lowerWrite_sound hw2
                  let addOp : LocatedOp (LegacySSAInst (EarlyLowering slice)) :=
                    ⟨mOrigin, .addWithOverflow t ⟨nr2⟩ ⟨nr2 + 1⟩ sLhs sRhs⟩
                  have hEmEq (k) : segmentAddOps k sBlock
                      ⟨lhsLoads ++ rhsLoads ++ [addOp] ++ dstStores ++ flagStores ++ seg'.body,
                        seg'.ending, seg'.boundaryOrigins, seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                      (if k = .overflow then [(sBlock,addOp)] else []) ++ segmentAddOps k sBlock seg' := by
                    simp only [segmentAddOps, addOpsOfBody_append,
                      addOpsOfBody_eq_nil k sBlock (fun op hm => allLoads_auxiliary hLL hm),
                      addOpsOfBody_eq_nil k sBlock (fun op hm => allLoads_auxiliary hRL hm),
                      addOpsOfBody_eq_nil k sBlock hNA1,
                      addOpsOfBody_eq_nil k sBlock hNA2, List.nil_append]
                    cases k <;> rfl
                  have hLow := LegacySSAGraph.InstsLowerTrace.addWithOverflow
                    (sDst := (⟨nr2⟩ : LegacySSAValue EarlyTy (.scalar (.int t))))
                    (sFlag := (⟨nr2 + 1⟩ : LegacySSAValue EarlyTy (.scalar .bool)))
                    (by intro hEq; dsimp only at hEq; omega) hPair
                    hWD1 hWD2
                    (ih hSeg (preOps := preOps ++ lhsLoads ++ rhsLoads ++ [addOp] ++ dstStores ++ flagStores)
                      (by
                        rw [hBodyEq]
                        simp only [addOp, List.append_assoc]
                        rfl) hEndEq hExtraIn)
                  have ov := hEmEq .overflow
                  have pl := hEmEq .plain
                  exact ov ▸ pl ▸ hLow
      | beginLifetime place =>
        cases hcls : AList.lookup classes place with
        | none => simp [hcls] at h
        | some cls =>
          simp only [hcls, bind, Except.bind] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env mPost mEnding nextReg nextBlock with
          | error e => simp [hSeg] at h
          | ok seg' =>
            simp only [hSeg] at h
            cases cls with
            | virtual =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              have hEmEq (k) : segmentAddOps k sBlock
                  ⟨seg'.body, seg'.ending, mOrigin :: seg'.boundaryOrigins,
                    seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                  segmentAddOps k sBlock seg' := rfl
              rw [hEmEq .overflow,hEmEq .plain]
              have hL := LegacySSAGraph.InstsLowerTrace.beginLifetime (mOrigin := mOrigin) (place := place)
                (sPrefix := []) (.inl rfl)
                (ih hSeg (preOps := preOps) hBodyEq hEndEq hExtraIn)
              simpa only [List.nil_append] using hL
            | materialized =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              have hEmEq (k) : segmentAddOps k sBlock
                  ⟨⟨mOrigin, .beginLifetime place⟩ :: seg'.body, seg'.ending, seg'.boundaryOrigins,
                    seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                  segmentAddOps k sBlock seg' := by
                simp [segmentAddOps, addOpsOfBody, recorded]
              rw [hEmEq .overflow,hEmEq .plain]
              simpa only [List.singleton_append] using
                LegacySSAGraph.InstsLowerTrace.beginLifetime (.inr rfl)
                  (ih hSeg (preOps := preOps ++ [⟨mOrigin, .beginLifetime place⟩])
                    (by simpa [List.append_assoc] using hBodyEq) hEndEq hExtraIn)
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
            cases cls with
            | virtual =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              have hEmEq (k) : segmentAddOps k sBlock
                  ⟨seg'.body, seg'.ending, mOrigin :: seg'.boundaryOrigins,
                    seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                  segmentAddOps k sBlock seg' := rfl
              rw [hEmEq .overflow,hEmEq .plain]
              have hL := LegacySSAGraph.InstsLowerTrace.endLifetime (mOrigin := mOrigin) (place := place)
                (sPrefix := []) (.inl rfl)
                (ih hSeg (preOps := preOps) hBodyEq hEndEq hExtraIn)
              simpa only [List.nil_append] using hL
            | materialized =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              have hEmEq (k) : segmentAddOps k sBlock
                  ⟨⟨mOrigin, .endLifetime place⟩ :: seg'.body, seg'.ending, seg'.boundaryOrigins,
                    seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                  segmentAddOps k sBlock seg' := by
                simp [segmentAddOps, addOpsOfBody, recorded]
              rw [hEmEq .overflow,hEmEq .plain]
              simpa only [List.singleton_append] using
                LegacySSAGraph.InstsLowerTrace.endLifetime (.inr rfl)
                  (ih hSeg (preOps := preOps ++ [⟨mOrigin, .endLifetime place⟩])
                    (by simpa [List.append_assoc] using hBodyEq) hEndEq hExtraIn)
      | @destructure ty mSrc mBindings =>
        simp only [bind, Except.bind] at h
        have hAggRes : ∃ sAgg : LegacySSAAggregate EarlyTy ty,
            (match mSrc.storage with
             | .virtual =>
               mSrc.logical.path = [] ∧
               ∃ v, env mSrc.logical.root = some ⟨ty, .value v⟩ ∧ sAgg = .register v
             | .materialized => sAgg = .materialized mSrc.logical) ∧
            (do
              let (sBindings, stores, env', nr1) ← lowerDestructureBindings mOrigin env mBindings nextReg
              let seg' ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock
              let destrOp : LocatedOp (LegacySSAInst (EarlyLowering slice)) := ⟨mOrigin, .destructure sAgg sBindings⟩
              return (⟨destrOp :: (stores ++ seg'.body), seg'.ending, seg'.boundaryOrigins,
                seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ : LoweredSegment slice)) = .ok seg := by
          cases hst : mSrc.storage with
          | virtual =>
            simp only [hst] at h
            split at h
            · cases h
            · rename_i hPath
              have hPathEmpty : mSrc.logical.path = [] := by
                cases hp : mSrc.logical.path with
                | nil => rfl
                | cons _ _ => simp [hp] at hPath
              cases hlk : lookupTyped env mSrc.logical.root ty with
              | none => simp [hlk] at h
              | some sr =>
                simp only [hlk] at h
                cases sr with
                | literal _ => cases h
                | value v =>
                  exact ⟨.register v, by simp [hPathEmpty, (lookupTyped_eq_some_iff).mp hlk], h⟩
          | materialized =>
            simp only [hst] at h
            exact ⟨.materialized mSrc.logical, by simp, h⟩
        obtain ⟨sAgg, hAggCond, h⟩ := hAggRes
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
            obtain ⟨hWB, hStNoAdd⟩ := lowerDestructureBindings_sound hDb
            let destrOp : LocatedOp (LegacySSAInst (EarlyLowering slice)) := ⟨mOrigin, .destructure sAgg sBindings⟩
            have hEmEq (k) : segmentAddOps k sBlock
                ⟨destrOp :: (stores ++ seg'.body), seg'.ending, seg'.boundaryOrigins,
                  seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                segmentAddOps k sBlock seg' := by
              unfold segmentAddOps
              dsimp only
              have hHead : addOpsOfBody k sBlock (destrOp :: (stores ++ seg'.body)) =
                  addOpsOfBody k sBlock (stores ++ seg'.body) := rfl
              rw [hHead, addOpsOfBody_append, addOpsOfBody_eq_nil k sBlock hStNoAdd, List.nil_append]
            rw [hEmEq .overflow,hEmEq .plain]
            exact .destructure hAggCond hWB
              (ih hSeg (preOps := preOps ++ (destrOp :: stores))
                (by simpa [destrOp, List.append_assoc] using hBodyEq) hEndEq hExtraIn)
      | call callee mDst mArgs checks =>
        simp only [bind, Except.bind] at h
        cases hOps : lowerOperands (some mOrigin) env mArgs nextReg with
        | error e => simp [hOps] at h
        | ok rOps =>
          rcases rOps with ⟨opLoads, sArgs, nr1⟩
          simp only [hOps] at h
          have hDstRes : ∃ (sDst : Option (Sigma (LegacySSAValue EarlyTy)))
              (stores : List (LocatedOp (LegacySSAInst (EarlyLowering slice))))
              (env' : EarlySSAEnv slice) (nr2 : Nat),
              (∀ op ∈ stores, Auxiliary op.instruction) ∧
              (match mDst with
               | none => sDst = none ∧ stores = [] ∧ env' = env
               | some ⟨ty, dstPlace⟩ =>
                 ∃ sVal : LegacySSAValue EarlyTy ty, sDst = some ⟨ty, sVal⟩ ∧
                   LegacyWriteDest mOrigin dstPlace (.value sVal) env env' stores) ∧
              (do
                let seg' ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr2 nextBlock
                let callOp : LocatedOp (LegacySSAInst (EarlyLowering slice)) := ⟨mOrigin, .call callee sDst sArgs⟩
                return (⟨opLoads ++ [callOp] ++ stores ++ seg'.body, seg'.ending, seg'.boundaryOrigins,
                  seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ : LoweredSegment slice)) = .ok seg := by
            cases mDst with
            | none => exact ⟨none, [], env, nr1, fun _ hm => (List.not_mem_nil hm).elim, ⟨rfl, rfl, rfl⟩, h⟩
            | some p =>
              rcases p with ⟨ty, dstPlace⟩
              cases hw : lowerWrite mOrigin env dstPlace (.value ⟨nr1⟩) with
              | error e => simp [hw] at h
              | ok rw' =>
                rcases rw' with ⟨st, envNext⟩
                simp only [hw] at h
                obtain ⟨hWD, hNA⟩ := lowerWrite_sound hw
                exact ⟨some ⟨ty, ⟨nr1⟩⟩, st, envNext, nr1 + 1, hNA, ⟨⟨nr1⟩, rfl, hWD⟩, h⟩
          obtain ⟨sDst, stores, env', nr2, hStNoAdd, hDstCond, h⟩ := hDstRes
          simp only [bind, Except.bind] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr2 nextBlock with
          | error e => simp [hSeg] at h
          | ok seg' =>
            simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
            subst h
            have hOpsImg := lowerOperands_sound hOps
            have hAllL := hOpsImg.allLoads
            let callOp : LocatedOp (LegacySSAInst (EarlyLowering slice)) := ⟨mOrigin, .call callee sDst sArgs⟩
            have hEmEq (k) : segmentAddOps k sBlock
                ⟨opLoads ++ [callOp] ++ stores ++ seg'.body, seg'.ending, seg'.boundaryOrigins,
                  seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                segmentAddOps k sBlock seg' := by
              simp only [segmentAddOps, addOpsOfBody_append,
                addOpsOfBody_eq_nil k sBlock (fun op hm => allLoads_auxiliary hAllL hm),
                addOpsOfBody_eq_nil k sBlock hStNoAdd, List.nil_append]
              simp [callOp, addOpsOfBody, recorded]
            rw [hEmEq .overflow,hEmEq .plain]
            cases mDst with
            | none =>
              exact LegacySSAGraph.InstsLowerTrace.call hOpsImg hDstCond
                (ih hSeg (preOps := preOps ++ opLoads ++ [callOp] ++ stores)
                  (by rw [hBodyEq]; simp only [callOp, List.append_assoc]) hEndEq hExtraIn)
            | some p =>
              exact LegacySSAGraph.InstsLowerTrace.call hOpsImg hDstCond
                (ih hSeg (preOps := preOps ++ opLoads ++ [callOp] ++ stores)
                  (by rw [hBodyEq]; simp only [callOp, List.append_assoc]) hEndEq hExtraIn)


end Concrete.Memory.ReferenceSSA
