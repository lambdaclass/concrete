import Concrete.Memory.SSARenamingReady
import Concrete.Memory.SSARenamingChoice
import Concrete.Memory.SSARenamingChoiceSwap
import Concrete.Memory.SSARenamingRequest
import Concrete.Memory.SSARenamingExhaust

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
  gives some source step; the target's placements fit the target's request (each side's checkpoint
  comes from its own reachable invariant), the requests agree (`dest_request_agree`), so the source
  swaps to the target's choice (`StepWith.swap_at`). An exhausted target return is matched by an exhausted
  source return at the same choice (exhaust and fit exclude each other on the common request).
  The return operand's readiness comes from the source's read (`VirtualReadReady.of_readValue`).
- `op_target_step_safe` (rd20 task 1): the `.op` backward step. Source safety supplies the
  readiness, liveness and write-permission premises of `op_with_loads_simulates_at`
  (`op_source_ready`); the source takes the target's choice directly (same answer, no placement).
- `bindAssign_target_step_safe` (rd21 task 1): a virtual `.bind`/`.assign` is a source stutter.
  The register view runs only the synthetic load prefix of the read (none for a literal or a
  virtual read); the source's own step supplies the read's definedness, liveness and the
  after-read write permission (`bindAssign_source_ready`), and that step chooses nothing.
- `begin_virtual_target_step_safe` (rd21 task 2): a `beginLifetime` of a `Memory`-virtual root is
  dropped by the register view; the source stutters at `⟨[], none⟩` (a virtual root requests no
  layout, `Memory.freshLayouts_single_nil`), keeping `StateRel` (`StateRel.begin_virtual`).
- `begin_mat_target_step_safe` (rd21 task 2): a located `beginLifetime` of a materialized root at
  the target's choice. A normal target begin is matched by the source begin at the same placement
  (`BeginsAt.mat_simulates`); an exhausted one by the exhausted source begin, through
  `exhaustion_bridge` with `begin_request_agree`.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **Backward edge at the target's choice.** The register view's synthetic transfer writes its
materialized parameters at the placements `pls`; the source's `Transfer` runs at the same `pls`
(the capture and register jumps before it are stutters that consume no placement). -/
theorem edge_transfer_simulates_at {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q qMid q' q'a n' : MemoryRegisters language profile}
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (edge : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal)))
    {blk : MemoryBlock lang} {vals : List language.operands.Val} {vs : List language.operands.Val}
    {pls : List Placement}
    (hCompat : FrameCompat mem ssa q.frame base) (hEW : EdgeWhole edge)
    (hRead : mem.readOperands edge.arguments q = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hRel : StateRel mem ssa.regView base rho (EdgeSlot.allCaps slots) qMid q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlock : mem.blockAt { q with block := edge.target } = some blk)
    (hParams : blk.params = slots.map EdgeSlot.memParam)
    (hArgTys : edge.arguments.map Sigma.fst = (EdgeSlot.allCaps slots).map Sigma.fst)
    (hOK : SlotsOK mem qMid slots)
    (hRead' : ssa.regView.metaView.readOperands (EdgeSlot.capReads (lang := lang) base slots) q' = some (vs, q'a))
    (hW' : ssa.regView.metaView.ParamOutcomeWith
      ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) vs pls q'a n' false) :
    ∃ n, mem.TransferWith edge pls q n false ∧
      StateRel mem ssa.regView base (EdgeSlot.rhoAfter rho slots) [] n n' ∧
      n.frame = q.frame ∧ n.block = edge.target ∧ n.instruction = 0 := by
  obtain ⟨n, hT, hR, rest⟩ := edge_transfer_simulates hForm hHdr slots edge hCompat (by whole) hRead hVals hRel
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
theorem return_target_step {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {s : SavedFrame lang} {stk : List (SavedFrame lang)} {q q' n qT : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] (s :: stk) q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {op : Option (Sigma (MemoryRead language.operands.Ty lang.literal))} (hEnd : srcM.ending = .ret op)
    (hReady : ∀ ty (rd : MemoryRead language.operands.Ty lang.literal ty), op = some ⟨ty, rd⟩ → VirtualReadReady mem q rd)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q') (wf : mem.LayoutsWF)
    (ch : StepChoice language) (hT : ssa.regView.StepWith ch q' qT)
    (hStep : mem.StepWith ch q n) (hNX : n.resourceExhausted = false) :
    ProgRel mem ssa P s.rho2 [] [] stk n qT := by
  obtain ⟨n', hS', hR⟩ := return_progress_at P hForm hPR hBlk hPC hEnd hReady hWF hWF' ch hStep hNX
  rwa [SpikeRegView.StepWith.det (ssa.regView_layoutsWF P.header.layoutsEq wf) hWF'.matSized hT hS']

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

/-- A `Memory` step at a choice at an instruction: a normal or an exhausting instruction step. -/
theorem Memory.StepWith.inst {mem : Memory lang profile} {ch : StepChoice language}
    {q n : MemoryRegisters language profile} {mBlk : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hBlk : mem.blockAt q = some mBlk) (hAt : mBlk.body[q.instruction]? = some o)
    (h : mem.StepWith ch q n) :
    q.resourceExhausted = false ∧
      ((n.resourceExhausted = false ∧ mem.InstructionStepChoice ch q n false false o.instruction false) ∨
        (n = {q with resourceExhausted := true} ∧
          ∃ p, mem.InstructionStepChoice ch q p false false o.instruction true)) := by
  unfold Memory.StepWith at h
  cases hQ : q.resourceExhausted
  · rw [hQ] at h
    simp only [Bool.false_eq_true, ↓reduceIte] at h
    refine ⟨rfl, ?_⟩
    have get : ∀ {p : MemoryRegisters language profile} {ex : Bool}, mem.StepOutcomeChoice ch q p ex →
        mem.InstructionStepChoice ch q p false false o.instruction ex := by
      intro p ex ⟨blk, hB, hM⟩
      rw [hBlk] at hB
      cases Option.some.inj hB
      rw [hAt] at hM
      exact hM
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

/-- **A return operand the source reads is ready**: the lowered return renames it to a whole,
virtual read (`ReadRenames`), so a successful read is a ready one (`VirtualReadReady.of_readValue`). -/
theorem ProgRel.ret_operand_ready {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {ty : language.operands.Ty} {rd : MemoryRead language.operands.Ty lang.literal ty}
    (hEnd : srcM.ending = .ret (some ⟨ty, rd⟩)) {v : language.operands.Val}
    {q1 : MemoryRegisters language profile} (hr : mem.readValue q rd = some (v, q1)) :
    VirtualReadReady mem q rd := by
  obtain ⟨-, hPt⟩ := hPR.1
  obtain ⟨bodyB, blkB, -, -, -, hTerm⟩ := hPt.at_end hBlk hPC
  rw [hEnd] at hTerm
  obtain ⟨sOp, rho1, hRR, -⟩ := hTerm
  exact VirtualReadReady.of_readValue hRR.whole hRR.isVirtual_of_nil hr

/-- **The return operand is ready at a returning source step**: the source's return at any choice
(normal or exhausting) read its operand (`ProgRel.ret_operand_ready`). -/
theorem ProgRel.ret_ready_of_step {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' n₀ : MemoryRegisters language profile} {c₀ : StepChoice language}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {op : Option (Sigma (MemoryRead language.operands.Ty lang.literal))} (hEnd : srcM.ending = .ret op)
    (hW₀ : mem.StepWith c₀ q n₀) :
    ∀ ty (rd : MemoryRead language.operands.Ty lang.literal ty), op = some ⟨ty, rd⟩ →
      VirtualReadReady mem q rd := by
  obtain ⟨-, hCtl₀⟩ := Memory.StepWith.ctrl hBlk hPC hW₀
  obtain ⟨ex₀, p₀, hCtl⟩ : ∃ ex₀ p₀, mem.ControlStepChoice c₀ q p₀ srcM.ending ex₀ := by
    rcases hCtl₀ with ⟨-, h⟩ | ⟨-, p, h⟩
    · exact ⟨false, n₀, h⟩
    · exact ⟨true, p, h⟩
  rw [hEnd] at hCtl
  obtain ⟨-, c, rest, values, aR, e, hCq, hRead, -⟩ := hCtl
  intro ty rd hop
  subst hop
  obtain ⟨⟨v, a⟩, hr1, -⟩ := Option.bind_eq_some_iff.mp hRead
  exact hPR.ret_operand_ready hBlk hPC hEnd hr1

/-- **The callee-return target step from source safety (rd16 gap 3; review C3b).** At a returning
block end related by `ProgRel` under `s :: stk`, every register-view step at a choice `ch` is
matched by a source step at the same `ch`: a normal target return by a normal source return with
the successors related by `ProgRel` under `stk`, an exhausted one by an exhausted source return
(`ExhaustedRel`). The source's step is not assumed: source safety (`hSafe`) gives some step, and
the choice swap moves it to `ch`. The return operand's readiness is derived from the source's
read. Side conditions: the reachable invariants (`StateWF` and `ResidentHandles` of each side,
each from its own runs) and the layouts of both programs. The destination's `DestOK` comes from
the source's own destination outcome (`DestOK.of_paramOutcome`). -/
theorem return_target_step_safe {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {s : SavedFrame lang} {stk : List (SavedFrame lang)} {q q' qT : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] (s :: stk) q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {op : Option (Sigma (MemoryRead language.operands.Ty lang.literal))} (hEnd : srcM.ending = .ret op)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (wf : mem.LayoutsWF) (rh : ResidentHandles mem q)
    (rh' : ResidentHandles ssa.regView.metaView q')
    (hSafe : ∃ n₀, mem.Step q n₀)
    (ch : StepChoice language) (hT : ssa.regView.StepWith ch q' qT) :
    ∃ n, mem.StepWith ch q n ∧
      ((qT.resourceExhausted = false ∧ ProgRel mem ssa P s.rho2 [] [] stk n qT) ∨ ExhaustedRel n qT) := by
  have wf' := ssa.regView_layoutsWF P.header.layoutsEq wf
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
  have hReady := hPR.ret_ready_of_step hBlk hPC hEnd hW₀
  obtain ⟨bodyB, blkB, opR, c', rest', aR', e', hBodyB, hPCB, hBlkB', hEndB, -, hCq', hRead', hEL',
    hC, -, hRelC, hWFC, -⟩ := return_site_run P hForm hPR hBlk hPC hEnd hReady hWF hWF' hCq hRead hEL
  -- the destination's `DestOK`, from the source's own destination outcome
  have hOK : DestOK mem (Memory.ReturnAt.resume c rest e).toMemoryFrame s :=
    DestOK.of_paramOutcome hWFC (by rw [← hC.destM]; exact Memory.paramOutcome_iff.mpr ⟨_, hPOW₀⟩)
  -- the target's return at `ch`: the same caller, reads and ends (determinism)
  obtain ⟨exT, pT, hCtlT, hNT⟩ : ∃ exT pT, ssa.regView.metaView.ControlStepChoice ch q' pT blkB.ending exT ∧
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
  -- the requests agree
  obtain ⟨mBlkS, -, -, -, -, hBlkS, -, hOD⟩ := hC.site
  obtain ⟨gc, hgc, -, -⟩ := blockOf_mem hBlkS
  have hCompatC : FrameCompat mem ssa (Memory.ReturnAt.resume c rest e).frame (ssa.baseOf c.caller.frame) :=
    P.frameCompat hgc
  have hAgree : mem.writeRequest (Memory.ReturnAt.resume c rest e) c.destination.toList =
      ssa.regView.metaView.writeRequest (Memory.ReturnAt.resume c' rest' e') c'.destination.toList := by
    rw [hC.destM, hC.destR]
    exact dest_request_agree hForm hCompatC hRelC hOD hOK hC.lowered
  have hBlkAt : mem.blockAt q = some srcM := by rw [blockAt_eq_blockOf]; exact hBlk
  -- each side's checkpoint comes from its own reachable invariant
  have ckT := (rh'.resume_transferCheckpoint hWF'.core hCq' hRead' hEL' (Nat.le_refl _)).2
  have hReqS : mem.StepRequest c₀.answer q
      (mem.writeRequest (Memory.ReturnAt.resume c rest e) c.destination.toList) :=
    ⟨srcM, hBlkAt, by
      rw [hPC, List.getElem?_eq_none (Nat.le_refl _)]
      refine ⟨rfl, ?_⟩
      rw [hEnd]
      exact ⟨c, rest, values, aR, e, hCq, hRead, hEL, rfl⟩⟩
  have hReqT : ssa.regView.StepRequest ch.answer q'
      (ssa.regView.metaView.writeRequest (Memory.ReturnAt.resume c' rest' e') c'.destination.toList) :=
    ⟨bodyB, blkB, hBodyB, hBlkB', by
      rw [hPCB, List.getElem?_eq_none (Nat.le_refl _)]
      refine ⟨rfl, ?_⟩
      rw [hEndB]
      exact ⟨c', rest', _, aR', e', hCq', hRead', hEL', rfl⟩⟩
  -- the exhausted cases, once: both sides exhaust together, and then at the target's choice
  obtain ⟨hFlag, hExh⟩ := exhaustion_bridge wf wf' hWF.core rh hWF'.core rh' hW₀ hT
    (hAns₀.trans hAnsT.symm) fun rS rT hS' hT' => by
      rw [Memory.StepRequest.det (Memory.StateWF.matSized hWF) hS' hReqS,
        SpikeRegView.StepRequest.det (Memory.StateWF.matSized hWF') hT' hReqT]
      exact hAgree
  rcases hNT with ⟨rfl, rfl, hNTx⟩ | ⟨rfl, rfl⟩
  · -- a normal target return: the target's placements fit the common request
    have fitT := Memory.WriteParamsWith.request wf' ckT hPOWT
    have fitS : (mem.writeRequest (Memory.ReturnAt.resume c rest e) c.destination.toList).Fits profile ch.placements := by
      rw [hAgree]; exact fitT
    rcases hN₀ with ⟨rfl, rfl, hN₀x⟩ | ⟨-, hn⟩
    · obtain ⟨n, hSw, hNx⟩ := Memory.StepWith.swap_at wf hWF.core rh (Memory.StateWF.matSized hWF) hW₀ hN₀x hReqS fitS
      rw [StepChoice.eq_of_answers hAns₀ hAnsT] at hSw
      exact ⟨n, hSw, .inl ⟨hNTx, return_target_step P hForm hPR hBlk hPC hEnd hReady hWF hWF' wf
        ch hT hSw hNx⟩⟩
    · subst hn; rw [hNTx] at hFlag; cases hFlag
  · -- an exhausted target return: the source exhausts too, at the target's choice
    rcases hN₀ with ⟨-, -, hN₀x⟩ | ⟨-, hn⟩
    · rw [hN₀x] at hFlag; cases hFlag
    · subst hn
      exact ⟨_, hExh rfl, .inr ⟨rfl, rfl, hRel.effectsEq⟩⟩


/-- **Forward progress at a return to a caller from source safety** (rd45 progress ruling): the
register view steps from `q'`. A normal source return at its choice is matched there
(`return_progress_at`); an exhausting one by the register view's exhausting return
(`return_exhaustion_progress`), whose run leaves `q'` (it ends exhausted, `q'` is not). -/
theorem return_target_progress_safe {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {s : SavedFrame lang} {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] (s :: stk) q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {op : Option (Sigma (MemoryRead language.operands.Ty lang.literal))} (hEnd : srcM.ending = .ret op)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (rh' : ResidentHandles ssa.regView.metaView q')
    (hSafe : ∃ n₀, mem.Step q n₀) : ∃ qT, ssa.regView.Step q' qT := by
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  have hReady := hPR.ret_ready_of_step hBlk hPC hEnd hW₀
  cases hN : n₀.resourceExhausted
  · obtain ⟨n', hT, -⟩ := return_progress_at P hForm hPR hBlk hPC hEnd hReady hWF hWF' c₀ hW₀ hN
    exact ⟨n', SpikeRegView.step_iff_stepWith.mpr ⟨c₀, hT⟩⟩
  · obtain ⟨n', hSteps, -, hX, -⟩ :=
      return_exhaustion_progress P hForm hPR hBlk hPC hEnd hReady hWF hWF' hS₀ hN rh'
    have hQX' : q'.resourceExhausted = false :=
      (R.to_checkpoint hPR.1.1).exhaustedEq.trans (Memory.not_exhausted_of_step hS₀)
    cases hSteps with
    | refl => rw [hX] at hQX'; cases hQX'
    | step hS _ => exact ⟨_, hS⟩

/-- **An `.op` into a virtual root never exhausts**: its request writes only the virtual root, so it
requests no layout (`freshLayoutsFrom_nil_of_virtual`), and the empty request fits `[]`, while an
exhausting step's request fits nothing (`InstructionStepChoice.exhausted_request`). -/
theorem op_virtual_not_exhausted {mem : Memory lang profile} {c : StepChoice language}
    {s p : MemoryRegisters language profile} {logical : Bool} {opcode : Operator}
    {types : List language.operands.Ty} {ty : language.operands.Ty} {dst : MemoryPlace language.operands.Ty ty}
    {fop : lang.operation opcode types ty} {args : Args (MemoryRead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck} {addrs : List (Sigma (MemoryPlace language.operands.Ty))}
    (h : mem.InstructionStepChoice c s p logical true (.op dst fop args checks addrs) true)
    (hV : mem.classAt s.frame dst.logical.root = some .virtual) : False := by
  obtain ⟨-, r, hr, hu⟩ := Memory.InstructionStepChoice.exhausted_request h
  obtain ⟨values, afterReads, result, effects, changed, -, hRead, rfl⟩ := hr
  refine hu [] ?_
  rw [readArgs_eq_readOperands] at hRead
  have hF : (Memory.applyOperation (Memory.prepareAddresses afterReads addrs) logical changed).frame = s.frame :=
    (show _ = (Memory.prepareAddresses afterReads addrs).frame by cases logical <;> rfl).trans
      ((prepareAddresses_fields afterReads addrs).1.trans (readOperands_frame hRead))
  have hL := Memory.freshLayoutsFrom_nil_of_virtual mem
    (Memory.applyOperation (Memory.prepareAddresses afterReads addrs) logical changed).frame
    [dst.logical.root] (Memory.applyOperation (Memory.prepareAddresses afterReads addrs) logical changed).live
    (fun r hr => by rw [List.mem_singleton.mp hr, hF]; exact hV)
  simp only [Memory.destRequest, Bool.or_true, ↓reduceIte, Memory.writeRequest, Memory.freshLayouts,
    List.map_cons, List.map_nil]
  rw [hL]; exact Memory.Request.fits_nil.mpr rfl

/-- **A physical `.op` step without `startDefinitions` never exhausts** (the source's `.op`): its
destination outcome is a plain write, which has no exhausting outcome. -/
theorem op_source_not_exhausted {memory : Memory lang profile} {c : StepChoice language}
    {s p : MemoryRegisters language profile}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {fop : lang.operation opcode types ty}
    {args : Args (MemoryRead language.operands.Ty lang.literal) types} {checks : List OperationCheck}
    {addrs : List (Sigma (MemoryPlace language.operands.Ty))}
    (h : memory.InstructionStepChoice c s p false false (.op dst fop args checks addrs) true) : False := by
  obtain ⟨-, -, -, -, -, -, -, -, -, -, -, -, -, ⟨⟩, -⟩ := h

/-- **A normal `.op` step keeps the exhaustion flag** (either semantics, either
`startDefinitions`): reads, address preparation and the destination outcome all keep it. -/
theorem InstructionStepChoice.op_flag {memory : Memory lang profile} {c : StepChoice language}
    {s n : MemoryRegisters language profile} {sd : Bool}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {dst : MemoryPlace language.operands.Ty ty} {fop : lang.operation opcode types ty}
    {args : Args (MemoryRead language.operands.Ty lang.literal) types} {checks : List OperationCheck}
    {addrs : List (Sigma (MemoryPlace language.operands.Ty))}
    (h : memory.InstructionStepChoice c s n false sd (.op dst fop args checks addrs) false) :
    n.resourceExhausted = s.resourceExhausted := by
  obtain ⟨values, afterReads, operands, result, effects, changed, stored, -, hRead, -, -, -, -,
    hDest, rfl⟩ := h
  rw [readArgs_eq_readOperands] at hRead
  obtain ⟨-, -, -, hXP⟩ := prepareAddresses_fields afterReads addrs
  change stored.resourceExhausted = _
  rw [Memory.DestOutcomeWith.flag hDest]
  change (Memory.prepareAddresses afterReads _).resourceExhausted = _
  rw [hXP, (Memory.readOperands_frame hRead).resourceExhausted]

/-- **A located instruction's step at a choice is a register-view step there** (forward progress):
a normal outcome with a normal successor is the step itself, an exhausting outcome steps to the
exhausted state. -/
theorem SpikeSSA.stepWith_located {ssa : SpikeSSA lang profile} {c : StepChoice language}
    {s p : MemoryRegisters language profile} {body : List (MemoryViewOp lang)} {orig : Origin}
    {inst : MemoryInst lang} {ex : Bool}
    (hB : ssa.regView.bodyAt s.frame s.block = some body)
    (hOp : body[s.instruction]? = some (.located orig inst)) (hs : s.resourceExhausted = false)
    (h : ssa.regView.metaView.InstructionStepChoice c s p false true inst ex)
    (hp : ex = false → p.resourceExhausted = false) : ∃ n, ssa.regView.StepWith c s n := by
  obtain ⟨blk, hK⟩ := ssa.regView_blockAt_of_bodyAt hB
  cases ex with
  | false =>
    exact ⟨p, SpikeRegView.StepWith.of_normal hs (hp rfl) ⟨body, blk, hB, hK, by rw [hOp]; exact h⟩⟩
  | true =>
    refine ⟨{s with resourceExhausted := true}, ?_⟩
    unfold SpikeRegView.StepWith
    simp only [hs, Bool.false_eq_true, ↓reduceIte, true_and]
    exact ⟨p, body, blk, hB, hK, by rw [hOp]; exact h⟩

/-- **The shared opening of the backward instruction steps.** At an instruction `o` of the
running source block of a safe source: the source is running, takes some step of `o` at some
choice (normal or exhausting), every place `o` names has the class its tag says, and the
synthetic loads that `o`'s lowering starts with are well formed. -/
theorem inst_target_step_open {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (hForm : ssa.Formed) {base : Nat} {rho0 : Rho language.operands.Ty lang.literal}
    {q : MemoryRegisters language profile} {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hPP : mem.PromotionPlacesWF language)
    {loads tail : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    (hLow : InstLoweredAt ssa q.frame rho0 (loads ++ tail))
    (hShape : ∀ op ∈ loads, MatLoadIn o.instruction.promotionPlaces op)
    (hSafe : ∃ n₀, mem.Step q n₀) :
    q.resourceExhausted = false ∧
      (∃ c₀ p₀ ex₀, mem.InstructionStepChoice c₀ q p₀ false false o.instruction ex₀) ∧
      (∀ p ∈ o.instruction.promotionPlaces, mem.classAt q.frame p.2.logical.root = some p.2.storage) ∧
      LoadsWellFormed mem ssa.regView q.frame base rho0 loads [] := by
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  obtain ⟨hQX, hI₀⟩ := Memory.StepWith.inst hBlk hAt hW₀
  refine ⟨hQX, ?_, promotionPlaces_classAt hPP hBlk (List.mem_of_getElem? hAt),
    hCompat.baseEq ▸ hLow.loadsWellFormed hForm hPP hBlk (List.mem_of_getElem? hAt) hShape⟩
  rcases hI₀ with ⟨-, h⟩ | ⟨-, p, h⟩
  · exact ⟨c₀, _, _, h⟩
  · exact ⟨c₀, _, _, h⟩

/-- **The source side of a virtual `.op` from source safety**, shared by the backward step
(`op_target_step_safe`) and forward progress (`op_target_progress_safe`): source safety gives a
normal source `.op` step at some choice (an `.op` into a virtual root never exhausts,
`op_virtual_not_exhausted`), and that step supplies the classes, readiness, liveness, write
permission and destination type, and the loads' well-formedness. -/
theorem op_target_open {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck}
    {addrs : List (Sigma (Place language.operands.Ty))}
    {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hWF : mem.StateWF q)
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
      (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩))
    (hPP : mem.PromotionPlacesWF language) {orig : Origin}
    (hLow : InstLoweredAt ssa q.frame rho0 (loads ++ [.located orig (.op (.reg v) fop sArgs checks addrs)]))
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hSafe : ∃ n₀, mem.Step q n₀)
    :
    q.resourceExhausted = false ∧
      (∃ c₀ p₀, mem.InstructionStepChoice c₀ q p₀ false false (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false) ∧
      mem.classAt q.frame x = some .virtual ∧
      (∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized) ∧
      MixedArgsReady mem q mArgs ∧ x ∈ q.live ∧
      (∀ vs a, mem.readArgs mArgs q = some (vs, a) → x ∈ a.initialized →
        language.operands.isCopy ty = true ∧
        ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true) ∧
      mem.rootType q.frame x = some ty ∧
      LoadsWellFormed mem ssa.regView q.frame base rho0 loads [] := by
  obtain ⟨hQX, ⟨c₀, p₀, ex₀, hI⟩, hCls, hLoadsWF⟩ :=
    inst_target_step_open hForm hCompat hBlk hAt hPP hLow (hInst ▸ hArgsRen.matLoads_op) hSafe
  rw [hInst] at hCls hI
  have hXCls : mem.classAt q.frame x = some .virtual := hCls _ List.mem_cons_self
  have hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized := fun p hp =>
    hCls _ (List.mem_cons_of_mem _ (List.mem_append_right _ (List.mem_map_of_mem hp)))
  obtain ⟨hReady, hXLive, hPerm⟩ :=
    op_source_ready hPresOwn hWF hArgsRen.readsWhole hMatAddrs hXCls hI
  -- the destination's type: the source writes the whole root `x` at `ty` (`validPlace`)
  have hXTy : mem.rootType q.frame x = some ty :=
    validPlace_whole_rootType (op_source_dest_ready hArgsRen.readsWhole hI).2.2
  have hI' : mem.InstructionStepChoice c₀ q p₀ false false (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
      (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false := by
    cases ex₀ with
    | false => exact hI
    | true => exact (op_source_not_exhausted hI).elim
  exact ⟨hQX, ⟨c₀, p₀, hI'⟩, hXCls, hMatAddrs, hReady, hXLive, hPerm, hXTy, hLoadsWF⟩

/-- **The `.op` backward step from source safety (rd20 task 1).** At a checkpoint before an `.op`
into a virtual root, the register view's synthetic load prefix and its `.op` at a choice `c` are
matched by one source step at the same `c` (same answer, no placement), related by `R` at the next
checkpoint. Nothing about the source's run is assumed: source safety gives some source step, and
that step supplies the readiness, liveness and write-permission premises of
`op_with_loads_simulates_at` (`op_source_ready`). No choice swap is needed: the source admits the
target's answer because both sides apply the operation to equal arguments and stores, and an `.op`
into a virtual root places nothing. The target's step is any register-view step at `c` from the
loaded state (`hStep`): it is the lowered `.op` (`located_inv`), never exhausting
(`op_virtual_not_exhausted`), and its register `v` is virtual by formation (`InstLoweredAt.defVirtual`,
the op being the tail of the instruction's lowered ops). -/
theorem op_target_step_safe {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'_loaded qT : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck}
    {addrs : List (Sigma (Place language.operands.Ty))}
    {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
      (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩))
    (hPP : mem.PromotionPlacesWF language) {orig : Origin}
    (hLow : InstLoweredAt ssa q.frame rho0 (loads ++ [.located orig (.op (.reg v) fop sArgs checks addrs)]))
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hNonInt : DefNonInterfering rho1 x v.id)
    (hSafe : ∃ n₀, mem.Step q n₀)
    (hLoadsExec : ExecSyntheticLoads ssa.regView base loads q' q'_loaded)
    {body : List (MemoryViewOp lang)}
    (hBodyL : ssa.regView.bodyAt q'_loaded.frame q'_loaded.block = some body)
    (hOpL : body[q'_loaded.instruction]? =
      some (decodeRegOp base (.located orig (.op (.reg v) fop sArgs checks addrs))))
    (c : StepChoice language) (hStep : ssa.regView.StepWith c q'_loaded qT) :
    ∃ q₁, mem.StepWith c q q₁ ∧ q₁.resourceExhausted = false ∧
      R mem ssa.regView base (updateRho rho1 x (some ⟨ty, .value v⟩)) [] [] q₁ qT ∧
      q₁.effects = qT.effects := by
  obtain ⟨hQX, -, hXCls, hMatAddrs, hReady, hXLive, hPerm, hXTy, hLoadsWF⟩ :=
    op_target_open hForm hPresOwn hCompat hWF hBlk hAt hInst hPP hLow hArgsRen hSafe
  -- the register `v` is virtual: the op defines it in a lowered block (`InstLoweredAt.defVirtual`)
  have hFL : q'_loaded.frame = q.frame := (ExecSyntheticLoads.frame hLoadsExec).trans (R.to_checkpoint hR0).frameEq
  have hRegVirtQ : ssa.regView.metaView.classAt q.frame ⟨base + v.id⟩ = some .virtual :=
    hCompat.baseEq ▸ hLow.defVirtual hForm (List.mem_append_right _ List.mem_cons_self) (d := ⟨ty, v⟩)
      (by simp [opDefs, destDefs])
  have hRegVirt : ssa.regView.metaView.classAt q'.frame ⟨base + v.id⟩ = some .virtual := by
    rw [(R.to_checkpoint hR0).frameEq]; exact hRegVirtQ
  -- the target's `.op` at `c` is normal: an `.op` into a register never exhausts
  obtain ⟨-, hCase⟩ := SpikeRegView.StepWith.located_inv (orig := orig)
    (inst := decodeInst base (.op (.reg v) fop sArgs checks addrs)) hBodyL hOpL hStep
  obtain ⟨-, hOpStep⟩ : qT.resourceExhausted = false ∧ ssa.regView.metaView.InstructionStepChoice c q'_loaded qT
      false true (decodeInst base (.op (.reg v) fop sArgs checks addrs)) false := by
    rcases hCase with h | ⟨-, p, h⟩
    · exact h
    · exact (op_virtual_not_exhausted h (by rw [hFL]; exact hRegVirtQ)).elim
  obtain ⟨q₁, hM, hRel, hEff⟩ := op_with_loads_simulates_at hForm hHdr hPresOwn hCompat hR0 hWF hWF'
    hLoadsWF hArgsRen hReady hMatAddrs hXCls hXTy hXLive hPerm hRegVirt hNonInt hLoadsExec c hOpStep
  have hN : q₁.resourceExhausted = false := (InstructionStepChoice.op_flag hM).trans hQX
  exact ⟨q₁, Memory.StepWith.of_normal hQX hN ⟨srcM, hBlk, by rw [hAt]; dsimp only; rw [hInst]; exact hM⟩, hN, hRel, hEff⟩

/-- **Forward progress at a virtual `.op` from source safety** (rd45 progress ruling): the register
view steps from the state after the `.op`'s loads. The source's normal step at some choice
(`op_target_open`) is matched there by the lowered `.op` at the same choice
(`op_progress_after_loads_at`), which keeps the exhaustion flag (`InstructionStepChoice.op_flag`). -/
theorem op_target_progress_safe {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'_loaded : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty}
    {x : PlaceId} {v : SSAValue language.operands.Ty ty}
    {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck}
    {addrs : List (Sigma (Place language.operands.Ty))}
    {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hPresOwn : PreservesOwnIdsBounded language)
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks
      (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩))
    (hPP : mem.PromotionPlacesWF language) {orig : Origin}
    (hLow : InstLoweredAt ssa q.frame rho0 (loads ++ [.located orig (.op (.reg v) fop sArgs checks addrs)]))
    (hArgsRen : ArgsRename (.instOperand fn blk instIdx) 0 rho0 mArgs loads sArgs rho1)
    (hNonInt : DefNonInterfering rho1 x v.id)
    (hSafe : ∃ n₀, mem.Step q n₀)
    (hLoadsExec : ExecSyntheticLoads ssa.regView base loads q' q'_loaded)
    {body : List (MemoryViewOp lang)}
    (hBodyL : ssa.regView.bodyAt q'_loaded.frame q'_loaded.block = some body)
    (hOpL : body[q'_loaded.instruction]? =
      some (decodeRegOp base (.located orig (.op (.reg v) fop sArgs checks addrs))))
    :
    ∃ qT, ssa.regView.Step q'_loaded qT := by
  obtain ⟨hQX, ⟨c₀, p₀, hI⟩, hXCls, hMatAddrs, hReady, hXLive, hPerm, hXTy, hLoadsWF⟩ :=
    op_target_open hForm hPresOwn hCompat hWF hBlk hAt hInst hPP hLow hArgsRen hSafe
  have hRegTy : ssa.regView.metaView.rootType q'.frame ⟨base + v.id⟩ = some ty := by
    rw [(R.to_checkpoint hR0).frameEq]
    exact hCompat.baseEq ▸ hLow.defType hForm (List.mem_append_right _ List.mem_cons_self) (d := ⟨ty, v⟩)
      (by simp [opDefs, destDefs])
  obtain ⟨q'', hOp, -⟩ := op_progress_after_loads_at hForm hHdr hPresOwn hCompat hR0 hWF hWF' hLoadsWF
    hArgsRen hReady hMatAddrs hXCls hXTy hXLive hPerm hRegTy hNonInt hLoadsExec c₀ hI
  have hLX : q'_loaded.resourceExhausted = false :=
    hLoadsExec.exhausted.trans ((R.to_checkpoint hR0).exhaustedEq.trans hQX)
  obtain ⟨n, hW⟩ := SpikeSSA.stepWith_located hBodyL hOpL hLX hOp
    (fun _ => (InstructionStepChoice.op_flag hOp).trans hLX)
  exact ⟨n, SpikeRegView.step_iff_stepWith.mpr ⟨c₀, hW⟩⟩

/-- **A virtual `.bind`/`.assign` from source safety (rd21 task 1).** At a checkpoint before a
`.bind` or `.assign` into a virtual root, after the register view runs the read's synthetic load
prefix (at most one load, none for a literal or virtual read), the source takes the instruction as
a stutter: one step that places nothing and answers nothing (`⟨[], none⟩`), related by `R` at the
next checkpoint. Source safety gives some source step, which supplies the read's definedness, the
destination's liveness and its write permission after the read (`bindAssign_source_ready`); the
self-move `x := move x` of a linear `x` is therefore included. -/
theorem bindAssign_target_step_safe {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat}
    {rho0 rho1 : Rho language.operands.Ty lang.literal}
    {q q' q'_loaded : MemoryRegisters language profile}
    {fn : FnId} {blk : BlockId} {instIdx : Nat}
    {ty : language.operands.Ty} {x : PlaceId}
    {mSrc : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sSrc : SSARead language.operands.Ty lang.literal ty}
    {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hCompat : FrameCompat mem ssa q.frame base)
    (hR0 : R mem ssa.regView base rho0 [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .bind ⟨⟨x, []⟩, .virtual⟩ mSrc ∨
      o.instruction = .assign ⟨⟨x, []⟩, .virtual⟩ mSrc)
    (hPP : mem.PromotionPlacesWF language) {tail : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    (hLow : InstLoweredAt ssa q.frame rho0 (loads ++ tail))
    (hReadRen : ReadRenames (.instOperand fn blk instIdx 0) rho0 mSrc loads sSrc rho1)
    (hSafe : ∃ n₀, mem.Step q n₀)
    (hLoadsExec : ExecSyntheticLoads ssa.regView base loads q' q'_loaded) :
    ∃ q₁, mem.StepWith ⟨[], none⟩ q q₁ ∧
      R mem ssa.regView base (updateRho rho1 x (some ⟨ty, sSrc⟩)) [] [] q₁ q'_loaded ∧
      q₁.effects = q'_loaded.effects := by
  obtain ⟨hQX, ⟨c₀, p₀, ex₀, hI⟩, hCls, hLoadsWF⟩ :=
    inst_target_step_open hForm hCompat hBlk hAt hPP hLow (hReadRen.matLoads_bindAssign hInst) hSafe
  have hXCls : mem.classAt q.frame x = some .virtual := by
    rcases hInst with h | h <;> rw [h] at hCls <;> exact hCls _ List.mem_cons_self
  obtain ⟨-, -, hDef, hXLive, hPerm, hXTy⟩ :=
    bindAssign_source_ready hInst hWF hReadRen.whole hXCls hI
  obtain ⟨pendNew, hRLoaded, hPM, -, -⟩ :=
    synthetic_loads_prefix_simulates hForm (preOps := []) (pending := []) hCompat (fun _ h => nomatch h) hR0 hWF hWF'
      hLoadsWF hLoadsExec
  simp only [List.nil_append] at hRLoaded
  obtain ⟨val, afterRead, stored, hRead, hWrites, hRel, hEff⟩ :=
    virtual_zero_write_core hWF hRLoaded hPM hReadRen hDef hXCls hXTy hXLive hPerm
  have hFlag : stored.advance.resourceExhausted = false := by
    change stored.resourceExhausted = false
    rw [Memory.Writes.flag hWrites, (Memory.readValue_frame hRead).resourceExhausted, hQX]
  refine ⟨stored.advance, Memory.StepWith.of_normal hQX hFlag ⟨srcM, hBlk, ?_⟩, hRel, hEff⟩
  rw [hAt]
  dsimp only
  rcases hInst with h | h <;> rw [h]
  · exact ⟨rfl, val, afterRead, stored, hRead, ⟨rfl, hWrites⟩, rfl⟩
  · exact ⟨rfl, rfl, val, afterRead, stored, hRead, hWrites, rfl⟩

/-- Making a `Memory`-virtual root live keeps `StateRel`: no field constrains the liveness of a
virtual root on the source side, except the materialized and register agreements, which it
only widens. -/
theorem StateRel.begin_virtual {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile} {x : PlaceId}
    (hRel : StateRel mem rv base rho pending q q') (hX : mem.classAt q.frame x = some .virtual) :
    StateRel mem rv base rho pending {q with live := x :: q.live} q' :=
  { hRel with
    matLiveAgree := fun p hp => by
      have hne : p ≠ x := fun e => by rw [e, hX] at hp; cases hp
      change p ∈ q'.live ↔ p ∈ x :: q.live
      rw [List.mem_cons, hRel.matLiveAgree p hp]
      simp [hne]
    regLiveValid := fun p hp =>
      (hRel.regLiveValid p hp).imp (fun h => ⟨h.1, List.mem_cons_of_mem _ h.2⟩) id }

/-- **A `Memory`-virtual `beginLifetime` from source safety (rd21 task 2).** The register view
drops the begin (`InstRenames.beginVirtual`), so the source stutters: one step at `⟨[], none⟩`
(the begin of a virtual root requests no layout and places nothing), related by `R` to the
unchanged register state. The root is not yet live because the source can step. -/
theorem begin_virtual_target_step_safe {mem : Memory lang profile}
    {rv : SpikeRegView lang profile} {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile} {x : PlaceId}
    {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hR0 : R mem rv base rho [] [] q q')
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .beginLifetime x)
    (hX : mem.classAt q.frame x = some .virtual)
    (hSafe : ∃ n₀, mem.Step q n₀) :
    ∃ q₁, mem.StepWith ⟨[], none⟩ q q₁ ∧ R mem rv base rho [] [] q₁ q' ∧ q₁.effects = q'.effects := by
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  obtain ⟨hQX, hI₀⟩ := Memory.StepWith.inst hBlk hAt hW₀
  have hNL : x ∉ q.live := by
    rcases hI₀ with ⟨-, h⟩ | ⟨-, p, h⟩
    · rw [hInst] at h
      obtain ⟨-, pl, started, -, hB, -⟩ := h
      exact hB.1
    · rw [hInst] at h
      obtain ⟨-, -, hE⟩ := h
      obtain ⟨n, hB⟩ := hE.valid
      exact hB.1
  have hRel := R.to_checkpoint hR0
  refine ⟨MemoryRegisters.advance ({q with live := x :: q.live} : MemoryRegisters language profile),
    Memory.StepWith.of_normal hQX hQX ⟨srcM, hBlk, ?_⟩,
    R.of_checkpoint (hRel.begin_virtual hX).advance_mem, hRel.effectsEq.symm⟩
  rw [hAt]
  dsimp only
  rw [hInst]
  exact ⟨rfl, none, _, rfl, ⟨hNL, .inl ⟨hX, rfl, rfl⟩⟩, rfl⟩

/-- **A materialized begin at a placement.** The register view's begin of a materialized root at
placement `pl` is matched by the source's begin at the same `pl`: `begins_mat_simulates` gives the
related source begin, and the two allocation traces (`BeginsAt.trace`) over equal handle tables
name the same placement. -/
theorem BeginsAt.mat_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' n' : MemoryRegisters language profile} {p : PlaceId} {pl : Option Placement}
    (hCompat : FrameCompat mem ssa q.frame base) (hRel : StateRel mem ssa.regView base rho pending q q')
    (hMat : mem.classAt q.frame p = some .materialized) (hBeg : ssa.regView.metaView.BeginsAt q' p pl n') :
    ∃ n, mem.BeginsAt q p pl n ∧ StateRel mem ssa.regView base rho pending n n' := by
  obtain ⟨n, hB, hRelN, -⟩ := begins_mat_simulates hForm hCompat hRel p hMat hBeg.begins
  obtain ⟨pl₀, hB₀⟩ := Memory.begins_iff_beginsAt.mp hB
  obtain ⟨new, hN, hPl⟩ := Memory.BeginsAt.trace hB₀
  obtain ⟨new', hN', hPl'⟩ := Memory.BeginsAt.trace hBeg
  have hNew : new' = new := by
    have e := hRelN.materializedEq
    rw [hN, hN', hRel.materializedEq] at e
    exact List.append_cancel_right e
  have : pl₀ = pl := by
    have e : pl₀.toList = pl.toList := by rw [hPl, hPl', hNew]
    cases pl₀ <;> cases pl <;> simp only [Option.toList, List.cons.injEq, and_true, reduceCtorEq] at e ⊢
    exact congrArg some e
  exact ⟨n, this ▸ hB₀, hRelN⟩

/-- **A materialized begin at a placement, forward** (the mirror of `BeginsAt.mat_simulates`):
the source's begin at placement `pl` is matched by the register view's begin at the same `pl`
(`begins_mat_progress`, then the two allocation traces over equal handle tables). -/
theorem BeginsAt.mat_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed)
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' n : MemoryRegisters language profile} {p : PlaceId} {pl : Option Placement}
    (hCompat : FrameCompat mem ssa q.frame base) (hRel : StateRel mem ssa.regView base rho pending q q')
    (hMat : mem.classAt q.frame p = some .materialized) (hBeg : mem.BeginsAt q p pl n) :
    ∃ n', ssa.regView.metaView.BeginsAt q' p pl n' ∧ StateRel mem ssa.regView base rho pending n n' := by
  obtain ⟨n', hB, hRelN, -⟩ := begins_mat_progress hForm hCompat hRel p hMat hBeg.begins
  obtain ⟨pl₀, hB₀⟩ := Memory.begins_iff_beginsAt.mp hB
  obtain ⟨new, hN, hPl⟩ := Memory.BeginsAt.trace hB₀
  obtain ⟨new', hN', hPl'⟩ := Memory.BeginsAt.trace hBeg
  have hNew : new = new' := by
    have e := hRelN.materializedEq
    rw [hN, hN', hRel.materializedEq] at e
    first | exact List.append_cancel_right e | exact (List.append_cancel_right e).symm
  have : pl₀ = pl := by
    have e : pl₀.toList = pl.toList := by rw [hPl, hPl', hNew]
    cases pl₀ <;> cases pl <;> simp only [Option.toList, List.cons.injEq, and_true, reduceCtorEq] at e ⊢
    exact congrArg some e
  exact ⟨n', this ▸ hB₀, hRelN⟩

/-- **An exhausted materialized begin, forward**: where the source's begin of a materialized root
exhausts, so does the register view's. The fresh layouts agree (`begin_request_agree`), so the
transfer ceilings do; the valid begin moves forward (`begins_mat_progress`) and an available
target begin would give an available source begin (`begins_mat_simulates`). -/
theorem begin_mat_exhausted_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (hForm : ssa.Formed) {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {pending : Pending language.operands.Ty language.operands.Val}
    {q q' : MemoryRegisters language profile} {x : PlaceId}
    (hCompat : FrameCompat mem ssa q.frame base) (hRel : StateRel mem ssa.regView base rho pending q q')
    (hMat : mem.classAt q.frame x = some .materialized) (hE : mem.BeginExhausted q x) :
    ssa.regView.metaView.BeginExhausted q' x := by
  have hFresh : mem.freshLayouts q [x] = ssa.regView.metaView.freshLayouts q' [x] :=
    congrArg Memory.Request.layouts (begin_request_agree hCompat hRel hMat)
  have hCeil : mem.transferCeiling q [x] = ssa.regView.metaView.transferCeiling q' [x] := by
    unfold Memory.transferCeiling; rw [hFresh]
  obtain ⟨n, hB⟩ := hE.valid
  obtain ⟨n', hB', -⟩ := begins_mat_progress hForm hCompat hRel x hMat hB
  refine ⟨⟨n', by rw [← hCeil]; exact hB'⟩, fun ⟨m', hM'⟩ => hE.unavailable ?_⟩
  obtain ⟨m, hM, -⟩ := begins_mat_simulates hForm hCompat hRel x hMat hM'
  exact ⟨m, hM⟩

/-- **A materialized `beginLifetime` at the target's choice, from source safety (rd21 task 2).**
The register view runs `.located (.beginLifetime x)` at `ch`. A normal target begin is matched by
the source's begin at `ch`'s placement, related by `R`; an exhausted target begin by the source's
exhausted begin at `ch` (`exhaustion_bridge`, the requests agreeing by `begin_request_agree`). Each
side's checkpoint is its own reachable invariant. -/
theorem begin_mat_target_step_safe {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q q' qT : MemoryRegisters language profile} {x : PlaceId} {orig : Origin}
    {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    {body : List (MemoryViewOp lang)} {blkR : MemoryBlock lang}
    (hCompat : FrameCompat mem ssa q.frame base) (hR0 : R mem ssa.regView base rho [] [] q q')
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (hHdr : HeaderAgree mem ssa) (wf : mem.LayoutsWF) (rh : ResidentHandles mem q)
    (rh' : ResidentHandles ssa.regView.metaView q')
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .beginLifetime x)
    (hBody : ssa.regView.bodyAt q'.frame q'.block = some body) (hBlkR : ssa.regView.metaView.blockAt q' = some blkR)
    (hAtR : body[q'.instruction]? = some (.located orig (.beginLifetime x)))
    (hMat : mem.classAt q.frame x = some .materialized)
    (hSafe : ∃ n₀, mem.Step q n₀)
    (ch : StepChoice language) (hT : ssa.regView.StepWith ch q' qT) :
    ∃ n, mem.StepWith ch q n ∧
      ((qT.resourceExhausted = false ∧ R mem ssa.regView base rho [] [] n qT ∧ n.effects = qT.effects) ∨
        ExhaustedRel n qT) := by
  have wf' := ssa.regView_layoutsWF hHdr.layoutsEq wf
  have hRel := R.to_checkpoint hR0
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  have hReqS : mem.StepRequest c₀.answer q ⟨q.bytes, mem.freshLayouts q [x]⟩ :=
    ⟨srcM, hBlk, by rw [hAt]; dsimp only; rw [hInst]; rfl⟩
  have hReqT : ssa.regView.StepRequest ch.answer q' ⟨q'.bytes, ssa.regView.metaView.freshLayouts q' [x]⟩ :=
    ⟨body, blkR, hBody, hBlkR, by rw [hAtR]; rfl⟩
  have hAnsT : ch.answer = none := by
    rcases (show qT.resourceExhausted = false ∨ qT.resourceExhausted = true by cases qT.resourceExhausted <;> simp) with hn | hn
    · obtain ⟨-, b, k, hb, hk, h⟩ := hT.normal hn
      rw [hBody] at hb; cases hb
      rw [hAtR] at h
      exact h.1
    · obtain ⟨-, r, ⟨b, k, hb, hk, hr⟩, -⟩ := SpikeRegView.StepWith.exhausted_request hT hn
      unfold SpikeRegView.StepWith at hT
      by_cases hs : q'.resourceExhausted = true
      · simp [hs] at hT
      · simp only [hs, hn, Bool.false_eq_true, ↓reduceIte] at hT
        obtain ⟨-, p, b', k', hb', hk', h⟩ := hT
        rw [hBody] at hb'; cases hb'
        rw [hAtR] at h
        exact h.1
  have hAns₀ : c₀.answer = none := by
    obtain ⟨-, hI⟩ := Memory.StepWith.inst hBlk hAt hW₀
    rcases hI with ⟨-, h⟩ | ⟨-, p, h⟩
    · rw [hInst] at h; exact h.1
    · rw [hInst] at h; exact h.1
  obtain ⟨hFlag, hExh⟩ := exhaustion_bridge wf wf' hWF.core rh hWF'.core rh' hW₀ hT
    (hAns₀.trans hAnsT.symm) fun rS rT hS' hT' => by
      rw [Memory.StepRequest.det (Memory.StateWF.matSized hWF) hS' hReqS,
        SpikeRegView.StepRequest.det (Memory.StateWF.matSized hWF') hT' hReqT]
      exact begin_request_agree hCompat hRel hMat
  cases hq : qT.resourceExhausted
  · -- a normal target begin: the source begins at the same placement
    obtain ⟨hRun', b, k, hb, hk, h⟩ := hT.normal hq
    rw [hBody] at hb; cases hb
    rw [hAtR] at h
    obtain ⟨-, pl, started', hPl, hB', rfl⟩ := h
    obtain ⟨started, hB, hRelS⟩ := BeginsAt.mat_simulates hForm hCompat hRel hMat hB'
    have hQX : q.resourceExhausted = false := by rw [← hRel.exhaustedEq]; exact hRun'
    refine ⟨started.advance, Memory.StepWith.of_normal hQX ?_ ⟨srcM, hBlk, ?_⟩,
      .inl ⟨rfl, R.of_checkpoint hRelS.advance_both, hRelS.effectsEq.symm⟩⟩
    · change started.resourceExhausted = false
      rw [Memory.BeginsAt.flag hB, hQX]
    · rw [hAt]; dsimp only; rw [hInst]
      exact ⟨hAnsT, pl, started, hPl, hB, rfl⟩
  · -- an exhausted target begin: the source exhausts too, at the target's choice
    have hN₀ := hFlag.trans hq
    refine ⟨n₀, hExh hq, .inr ⟨hN₀, hq, ?_⟩⟩
    obtain ⟨rfl, -⟩ := (show n₀ = {q with resourceExhausted := true} ∧ True by
      unfold Memory.StepWith at hW₀
      by_cases hs : q.resourceExhausted = true
      · simp [hs] at hW₀
      · simp only [hs, hN₀, Bool.false_eq_true, ↓reduceIte] at hW₀
        exact ⟨hW₀.1, trivial⟩)
    unfold SpikeRegView.StepWith at hT
    by_cases hs : q'.resourceExhausted = true
    · simp [hs] at hT
    · simp only [hs, hq, Bool.false_eq_true, ↓reduceIte] at hT
      rw [hT.1]
      exact hRel.effectsEq


/-- **Forward progress at a materialized `beginLifetime` from source safety** (rd45 progress
ruling): the register view steps from `q'`. Source safety gives a source begin at some choice; a
normal one is matched by the register view's begin at the same placement (`BeginsAt.mat_progress`),
an exhausted one by the register view's exhausted begin (`begin_mat_exhausted_progress`). -/
theorem begin_mat_target_progress_safe {mem : Memory lang profile}
    {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile} {x : PlaceId} {orig : Origin}
    {srcM : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)} {body : List (MemoryViewOp lang)}
    (hCompat : FrameCompat mem ssa q.frame base) (hR0 : R mem ssa.regView base rho [] [] q q')
    (hBlk : mem.blockAt q = some srcM) (hAt : srcM.body[q.instruction]? = some o)
    (hInst : o.instruction = .beginLifetime x)
    (hBody : ssa.regView.bodyAt q'.frame q'.block = some body)
    (hAtR : body[q'.instruction]? = some (.located orig (.beginLifetime x)))
    (hMat : mem.classAt q.frame x = some .materialized)
    (hSafe : ∃ n₀, mem.Step q n₀) :
    ∃ qT, ssa.regView.Step q' qT := by
  have hRel := R.to_checkpoint hR0
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  obtain ⟨hQX, hI⟩ := Memory.StepWith.inst hBlk hAt hW₀
  have hQX' : q'.resourceExhausted = false := hRel.exhaustedEq.trans hQX
  have key : ∀ {ex : Bool} {p : MemoryRegisters language profile},
      mem.InstructionStepChoice c₀ q p false false o.instruction ex → ∃ n, ssa.regView.StepWith c₀ q' n := by
    intro ex p h
    rw [hInst] at h
    cases ex with
    | false =>
      obtain ⟨hAns, pl, started, hPl, hB, rfl⟩ := h
      obtain ⟨started', hB', -⟩ := BeginsAt.mat_progress hForm hCompat hRel hMat hB
      exact SpikeSSA.stepWith_located hBody hAtR hQX' (p := started'.advance) (ex := false)
        ⟨hAns, pl, started', hPl, hB', rfl⟩
        fun _ => by change started'.resourceExhausted = false; rw [Memory.BeginsAt.flag hB', hQX']
    | true =>
      obtain ⟨hAns, hPl, hE⟩ := h
      exact SpikeSSA.stepWith_located hBody hAtR hQX' (p := q') (ex := true)
        ⟨hAns, hPl, begin_mat_exhausted_progress hForm hCompat hRel hMat hE⟩ fun h => by cases h
  obtain ⟨n, hW⟩ : ∃ n, ssa.regView.StepWith c₀ q' n := by
    rcases hI with ⟨-, h⟩ | ⟨-, p, h⟩
    · exact key h
    · exact key h
  exact ⟨n, SpikeRegView.step_iff_stepWith.mpr ⟨c₀, hW⟩⟩

end Concrete.Memory.SSARenamingSpike
