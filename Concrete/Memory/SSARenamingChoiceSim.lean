import Concrete.Memory.SSARenamingReady
import Concrete.Memory.SSARenamingChoice
import Concrete.Memory.SSARenamingChoiceSwap
import Concrete.Memory.SSARenamingRequest

/-!
# Choice-indexed backward steps (IR1 spike, unsealed; rd15 task 2)

The backward proof takes the target's choice (`SSARenamingChoice`). The existing backward lemmas
(`*_simulates`: a `RegView` step gives a `Memory` step) build the `Memory` step with the same
allocations. `WriteParamsWith.at_matched` (matching allocation requests: equal backing handles
before and after give equal placements) turns each of them into the same step at the target's
choice. `StateRel.materializedEq` supplies the equal handles.

- `edge_transfer_simulates_at`: the source's `Transfer` is matched at the register view's
  synthetic transfer sub-step, at that sub-step's placements.
- `return_target_step` (rd13 gap 4): a register-view return at a choice `ch`, with the source
  stepping normally at `ch`, lands in `ProgRel`; progress at `ch` (`return_progress_at`) and
  determinism per choice (`SpikeRegView.StepWith.det`) single out the target's successor.
- `return_target_step_safe` (rd16 gap 3): the same with the source step derived. Source safety
  gives some source step; the target's placements fit the target's request (its checkpoint is the
  source's, through `StateRel`), the requests agree (`dest_request_agree`), so the source swaps to
  the target's choice (`StepWith.swap_at`). An exhausted target return is matched by an exhausted
  source return at the same choice (exhaust and fit exclude each other on the common request).
  The return operand's readiness comes from the source's read (`VirtualReadReady.of_readValue`).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **Backward edge at the target's choice.** The register view's synthetic transfer writes its
materialized parameters at the placements `pls`; the source's `Transfer` runs at the same `pls`
(the capture and register jumps before it are stutters that consume no placement). -/
theorem edge_transfer_simulates_at {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q qMid q' q'a n' : MemoryRegisters language profile}
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (edge : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal)))
    {blk : MemoryBlock lang} {vals : List language.operands.Val} {vs : List language.operands.Val}
    {pls : List Placement}
    (hVF : mem.VirtualRootsFieldless) (hVF' : rv.metaView.VirtualRootsFieldless)
    (hCompat : FrameCompat mem rv q.frame base)
    (hRead : mem.readOperands edge.arguments q = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hRel : StateRel mem rv base rho (EdgeSlot.allCaps slots) qMid q')
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    (hBlock : mem.blockAt { q with block := edge.target } = some blk)
    (hParams : blk.params = slots.map EdgeSlot.memParam)
    (hArgTys : edge.arguments.map Sigma.fst = (EdgeSlot.allCaps slots).map Sigma.fst)
    (hOK : SlotsOK mem qMid slots)
    (hRead' : rv.metaView.readOperands (EdgeSlot.capReads (lang := lang) base slots) q' = some (vs, q'a))
    (hW' : rv.metaView.ParamOutcomeWith
      ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs pls q'a n' false) :
    ∃ n, mem.TransferWith edge pls q n false ∧
      StateRel mem rv base (EdgeSlot.rhoAfter rho slots) [] n n' ∧
      n.frame = q.frame ∧ n.block = edge.target ∧ n.instruction = 0 := by
  obtain ⟨n, hT, hR, rest⟩ := edge_transfer_simulates slots edge hVF hVF' hCompat hRead hVals hRel
    hWF hWF' hBlock hParams hArgTys hOK hRead' (Memory.paramOutcome_iff.mpr ⟨pls, hW'⟩)
  obtain ⟨vals2, a2, blk2, hr2, hb2, hm2, hp2⟩ := hT
  obtain ⟨pls0, hw0⟩ := Memory.paramOutcome_iff.mp hp2
  obtain ⟨-, rfl⟩ := Memory.readOperands_det hRead hr2
  refine ⟨n, ⟨vals2, qMid, blk2, hr2, hb2, hm2, Memory.WriteParamsWith.at_matched hw0 hW' ?_ ?_⟩, hR, rest⟩
  · show qMid.materialized = q'a.materialized
    rw [Memory.readOperands_materialized hRead']
    first | exact hRel.materializedEq | exact hRel.materializedEq.symm
  · first | exact hR.materializedEq | exact hR.materializedEq.symm

/-- **The callee-return target step (rd13 gap 4).** At a returning block end related by
`ProgRel` under `s :: stk`, every register-view step at a choice `ch` is matched: if the source
steps normally at the same `ch` (source safety plus the choice swap, `ReturnWith.swap`), the
target's successor is related to the source's by `ProgRel` under `stk`. Progress at `ch` gives
one related register-view successor, and the register view is deterministic at `ch`. -/
theorem return_target_step {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    (P : ProgramRenaming mem rv) {rho : Rho language.operands.Ty lang.literal}
    {s : SavedFrame lang} {stk : List (SavedFrame lang)} {q q' n qT : MemoryRegisters language profile}
    (hPR : ProgRel mem rv P rho [] [] (s :: stk) q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {op : Option (Sigma (MemoryRead language.operands.Ty lang.literal))} (hEnd : srcM.ending = .ret op)
    (hReady : ∀ ty (rd : MemoryRead language.operands.Ty lang.literal ty), op = some ⟨ty, rd⟩ → VirtualReadReady mem q rd)
    (hVF : mem.VirtualRootsFieldless) (hVF' : rv.metaView.VirtualRootsFieldless)
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q') (wf' : rv.metaView.LayoutsWF)
    (hDest : ∀ c rest, q.callers = c :: rest → DestOK mem rv (P.baseOf c.caller.frame) c.caller s)
    (ch : StepChoice language) (hT : rv.StepWith ch q' qT)
    (hStep : mem.StepWith ch q n) (hNX : n.resourceExhausted = false) :
    ProgRel mem rv P s.rho2 [] [] stk n qT := by
  obtain ⟨n', hS', hR⟩ := return_progress_at P hPR hBlk hPC hEnd hReady hVF hVF' hWF hWF' hDest ch hStep hNX
  rwa [SpikeRegView.StepWith.det wf' hWF'.matSized hT hS']

/-- A `Memory` step at a choice at the end of a block: a normal or an exhausting block ending. -/
theorem Memory.StepWith.ctrl {mem : Memory lang profile} {ch : StepChoice language}
    {q n : MemoryRegisters language profile} {mBlk : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some mBlk) (hPC : q.instruction = mBlk.body.length)
    (h : mem.StepWith ch q n) :
    q.resourceExhausted = false ∧
      ((n.resourceExhausted = false ∧ mem.ControlStepChoice ch q n mBlk.ending false) ∨
        (n = {q with resourceExhausted := true} ∧ ∃ p, mem.ControlStepChoice ch q p mBlk.ending true)) := by
  unfold Memory.StepWith at h
  cases hQ : q.resourceExhausted
  · rw [hQ] at h
    simp only [Bool.false_eq_true, ↓reduceIte] at h
    refine ⟨rfl, ?_⟩
    have get : ∀ {p : MemoryRegisters language profile} {ex : Bool}, mem.StepOutcomeChoice ch q p ex →
        mem.ControlStepChoice ch q p mBlk.ending ex := by
      intro p ex ⟨blk, hB, hM⟩
      rw [blockAt_eq_blockOf, hBlk] at hB
      cases Option.some.inj hB
      rw [hPC, List.getElem?_eq_none (Nat.le_refl _)] at hM
      exact hM.2
    cases hN : n.resourceExhausted
    · rw [hN] at h; simp only [Bool.false_eq_true, ↓reduceIte] at h; exact .inl ⟨rfl, get h⟩
    · rw [hN] at h; simp only [↓reduceIte] at h
      obtain ⟨rfl, p, hp⟩ := h
      exact .inr ⟨rfl, p, get hp⟩
  · rw [hQ] at h; simp at h

/-- A register-view step at a choice at the end of a lowered block. -/
theorem SpikeRegView.StepWith.ctrl {rv : SpikeRegView lang profile} {ch : StepChoice language}
    {s n : MemoryRegisters language profile} {body : List (MemoryViewOp lang)} {blk : MemoryBlock lang}
    (hBody : rv.bodyAt s.frame s.block = some body) (hBlk : rv.metaView.blockAt s = some blk)
    (hLen : s.instruction = body.length) (h : rv.StepWith ch s n) :
    (n.resourceExhausted = false ∧ rv.metaView.ControlStepChoice ch s n blk.ending false) ∨
      (n = {s with resourceExhausted := true} ∧ ∃ p, rv.metaView.ControlStepChoice ch s p blk.ending true) := by
  unfold SpikeRegView.StepWith at h
  cases hQ : s.resourceExhausted
  · rw [hQ] at h
    simp only [Bool.false_eq_true, ↓reduceIte] at h
    have get : ∀ {p : MemoryRegisters language profile} {ex : Bool}, rv.StepOutcomeChoice ch s p ex →
        rv.metaView.ControlStepChoice ch s p blk.ending ex := by
      intro p ex ⟨body', blk', hb', hk', hM⟩
      rw [hBody] at hb'; cases hb'
      rw [hBlk] at hk'; cases hk'
      rw [hLen, List.getElem?_eq_none (Nat.le_refl _)] at hM
      exact hM.2
    cases hN : n.resourceExhausted
    · rw [hN] at h; simp only [Bool.false_eq_true, ↓reduceIte] at h; exact .inl ⟨rfl, get h⟩
    · rw [hN] at h; simp only [↓reduceIte] at h
      obtain ⟨rfl, p, hp⟩ := h
      exact .inr ⟨rfl, p, get hp⟩
  · rw [hQ] at h; simp at h

/-- Two choices of a step with no operation answer are equal when their placements are. -/
theorem StepChoice.eq_of_answers {c₀ c : StepChoice language} (h₀ : c₀.answer = none)
    (h : c.answer = none) : {c₀ with placements := c.placements} = c := by
  obtain ⟨p₀, a₀⟩ := c₀
  obtain ⟨p, a⟩ := c
  cases h₀; cases h; rfl

/-- **The callee-return target step from source safety (rd16 gap 3; review C3b).** At a returning
block end related by `ProgRel` under `s :: stk`, every register-view step at a choice `ch` is
matched by a source step at the same `ch`: a normal target return by a normal source return with
the successors related by `ProgRel` under `stk`, an exhausted one by an exhausted source return
(`ExhaustedRel`). The source's step is not assumed: source safety (`hSafe`) gives some step, and
the choice swap moves it to `ch`. The return operand's readiness is derived from the source's
read. Side conditions: the reachable invariants (`StateWF` of both sides, `ResidentHandles` of
the source), the layouts of both programs, and `DestOK` of the saved destination. -/
theorem return_target_step_safe {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    (P : ProgramRenaming mem rv) {rho : Rho language.operands.Ty lang.literal}
    {s : SavedFrame lang} {stk : List (SavedFrame lang)} {q q' qT : MemoryRegisters language profile}
    (hPR : ProgRel mem rv P rho [] [] (s :: stk) q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {op : Option (Sigma (MemoryRead language.operands.Ty lang.literal))} (hEnd : srcM.ending = .ret op)
    (hVF : mem.VirtualRootsFieldless) (hVF' : rv.metaView.VirtualRootsFieldless)
    (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    (wf : mem.LayoutsWF) (wf' : rv.metaView.LayoutsWF) (rh : ResidentHandles mem q)
    (hDest : ∀ c rest, q.callers = c :: rest → DestOK mem rv (P.baseOf c.caller.frame) c.caller s)
    (hSafe : ∃ n₀, mem.Step q n₀)
    (ch : StepChoice language) (hT : rv.StepWith ch q' qT) :
    ∃ n, mem.StepWith ch q n ∧
      ((qT.resourceExhausted = false ∧ ProgRel mem rv P s.rho2 [] [] stk n qT) ∨ ExhaustedRel n qT) := by
  have hRel := R.to_checkpoint hPR.1.1
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  obtain ⟨hRun, hCtl₀⟩ := Memory.StepWith.ctrl hBlk hPC hW₀
  -- the source's return: caller, operand read, ends, and the destination outcome at `c₀`
  obtain ⟨ex₀, p₀, hCtl, hN₀⟩ : ∃ ex₀ p₀, mem.ControlStepChoice c₀ q p₀ srcM.ending ex₀ ∧
      ((ex₀ = false ∧ p₀ = n₀ ∧ n₀.resourceExhausted = false) ∨
        (ex₀ = true ∧ n₀ = {q with resourceExhausted := true})) := by
    rcases hCtl₀ with ⟨hN, h⟩ | ⟨hN, p, h⟩
    · exact ⟨false, n₀, h, .inl ⟨rfl, rfl, hN⟩⟩
    · exact ⟨true, p, h, .inr ⟨rfl, hN⟩⟩
  rw [hEnd] at hCtl
  obtain ⟨hAns₀, c, rest, values, aR, e, hCq, hRead, hEL, hTys, hPOW₀⟩ := hCtl
  -- the return operand is ready: the source read it
  have hReady : ∀ ty (rd : MemoryRead language.operands.Ty lang.literal ty), op = some ⟨ty, rd⟩ →
      VirtualReadReady mem q rd := by
    intro ty rd hop
    subst hop
    obtain ⟨-, hPt⟩ := hPR.1
    obtain ⟨bodyB, blkB, h1, h2, h3, hTerm⟩ := hPt.at_end hBlk hPC
    rw [hEnd] at hTerm
    obtain ⟨sOp, rho1, hRR, -⟩ := hTerm
    obtain ⟨⟨v, a⟩, hr1, -⟩ := Option.bind_eq_some_iff.mp hRead
    exact VirtualReadReady.of_readValue hRR.whole hRR.isVirtual_of_nil hr1
  obtain ⟨bodyB, blkB, opR, c', rest', aR', e', hBodyB, hPCB, hBlkB', hEndB, -, hCq', hRead', hEL',
    hC, -, hRelC, hWFC, -⟩ := return_site_run P hPR hBlk hPC hEnd hReady hVF hVF' hWF hWF' hCq hRead hEL
  -- the target's return at `ch`: the same caller, reads and ends (determinism)
  obtain ⟨exT, pT, hCtlT, hNT⟩ : ∃ exT pT, rv.metaView.ControlStepChoice ch q' pT blkB.ending exT ∧
      ((exT = false ∧ pT = qT ∧ qT.resourceExhausted = false) ∨
        (exT = true ∧ qT = {q' with resourceExhausted := true})) := by
    rcases SpikeRegView.StepWith.ctrl hBodyB hBlkB' hPCB hT with ⟨hN, h⟩ | ⟨hN, p, h⟩
    · exact ⟨false, qT, h, .inl ⟨rfl, rfl, hN⟩⟩
    · exact ⟨true, p, h, .inr ⟨rfl, hN⟩⟩
  rw [hEndB] at hCtlT
  obtain ⟨hAnsT, c'', rest'', vs'', aR'', e'', hCq'', hRead'', hEL'', -, hPOWT⟩ := hCtlT
  obtain ⟨rfl, rfl⟩ := List.cons.inj (hCq'.symm.trans hCq'')
  obtain ⟨rfl, rfl⟩ := Memory.readOperands_det hRead' hRead''
  cases hEL'.det ((Memory.StateWF.matSized hWF').readOperands hRead') hEL''
  -- the requests agree, and both checkpoints come from the source's
  obtain ⟨mBlkS, -, -, -, -, hBlkS, -, hOD⟩ := hC.site
  obtain ⟨gc, hgc, -, -⟩ := blockOf_mem hBlkS
  have hCompatC : FrameCompat mem rv (retState c rest e).frame (P.baseOf c.caller.frame) :=
    P.compat c.caller.frame (by rw [hgc]; rfl)
  have hAgree : mem.writeRequest (Memory.ReturnAt.resume c rest e) c.destination.toList =
      rv.metaView.writeRequest (Memory.ReturnAt.resume c' rest' e') c'.destination.toList := by
    rw [hC.destM, hC.destR]
    exact dest_request_agree hCompatC hRelC hOD (hDest c rest hCq)
  have hBlkAt : mem.blockAt q = some srcM := by rw [blockAt_eq_blockOf]; exact hBlk
  have ret : mem.ReturnAt q aR e op c rest values := ⟨hRun, ⟨srcM, hBlkAt, hPC, hEnd⟩, hCq, hRead, hEL, hTys⟩
  have ckS := (Concrete.Memory.ResidentHandles.return_resume_transferCheckpoint rh ret (Nat.le_refl _)).2
  have ckT : rv.metaView.TransferCheckpoint (Memory.ReturnAt.resume c' rest' e') profile.memoryTarget.addressCeiling := by
    obtain ⟨hRes, hIns⟩ := ckS
    have hBy : (Memory.ReturnAt.resume c' rest' e').bytes = (Memory.ReturnAt.resume c rest e).bytes := hRelC.bytesEq
    refine ⟨fun e0 he => ?_, by rw [hBy]; exact hIns⟩
    have he' : e0 ∈ (retState c rest e).materialized := by rw [← hRelC.materializedEq]; exact he
    have hk : mem.classAt (retState c rest e).frame e0.1 = some .materialized := hWFC.current.matKeysMat e0 he'
    exact (resident_mat_agree hCompatC hRelC e0.1 e0.2 hk).trans (hRes e0 he')
  rcases hNT with ⟨rfl, rfl, hNTx⟩ | ⟨rfl, rfl⟩
  · -- a normal target return: the target's placements fit the common request
    have fitT := Memory.WriteParamsWith.request wf' ckT hPOWT
    have fitS : (mem.writeRequest (Memory.ReturnAt.resume c rest e) c.destination.toList).Fits profile ch.placements := by
      rw [hAgree]; exact fitT
    rcases hN₀ with ⟨rfl, rfl, hN₀x⟩ | ⟨rfl, -⟩
    · have hReq : mem.StepRequest c₀.answer q (mem.writeRequest (Memory.ReturnAt.resume c rest e) c.destination.toList) :=
        ⟨srcM, hBlkAt, by
          rw [hPC, List.getElem?_eq_none (Nat.le_refl _)]
          refine ⟨rfl, ?_⟩
          rw [hEnd]
          exact ⟨c, rest, values, aR, e, hCq, hRead, hEL, rfl⟩⟩
      obtain ⟨n, hSw, hNx⟩ := Memory.StepWith.swap_at wf rh (Memory.StateWF.matSized hWF) hW₀ hN₀x hReq fitS
      rw [StepChoice.eq_of_answers hAns₀ hAnsT] at hSw
      exact ⟨n, hSw, .inl ⟨hNTx, return_target_step P hPR hBlk hPC hEnd hReady hVF hVF' hWF hWF' wf' hDest
        ch hT hSw hNx⟩⟩
    · -- an exhausted source return would have no joint placement for the same request
      obtain ⟨-, -, -, hNoFit⟩ := hPOW₀
      exact (hNoFit (Memory.reservationsFit_iff_at.mpr ⟨_, fitS⟩)).elim
  · -- an exhausted target return
    obtain ⟨hPlT, -, -, hNoFitT⟩ := hPOWT
    rcases hN₀ with ⟨rfl, rfl, hN₀x⟩ | ⟨rfl, rfl⟩
    · have fitS := Memory.WriteParamsWith.request wf ckS hPOW₀
      have fitT : (rv.metaView.writeRequest (Memory.ReturnAt.resume c' rest' e') c'.destination.toList).Fits profile
          c₀.placements := by
        rw [← hAgree]; exact fitS
      exact (hNoFitT (Memory.reservationsFit_iff_at.mpr ⟨_, fitT⟩)).elim
    · have hP₀ : c₀.placements = [] := hPOW₀.1
      have hc : c₀ = ch := by
        obtain ⟨p₀, a₀⟩ := c₀
        obtain ⟨p₁, a₁⟩ := ch
        dsimp only at hAns₀ hAnsT hPlT hP₀
        subst hAns₀ hAnsT hPlT hP₀
        rfl
      subst hc
      exact ⟨_, hW₀, .inr ⟨rfl, rfl, hRel.effectsEq⟩⟩

end Concrete.Memory.SSARenamingSpike
