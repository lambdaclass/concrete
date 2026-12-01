import Concrete.Memory.SSARenamingLiftStep
import Concrete.Memory.SSARenamingStateWFStep

/-!
# The backward edge step at the target's choice (IR1 spike, unsealed; rd23 task 1)

Inside a split edge only `C`'s synthetic transfer chooses. Every other register-view sub-step of
the edge (the entry jump into `S`, `S`'s loads, the capture jump into `C`, the register jump into
`T`) writes registers only, so it requests no layout and answers nothing:

- `SpikeRegView.ChoiceFree` and its generic inversion (`ChoiceFree.choice`, `ChoiceFree.det`): a
  step whose request is empty runs only at the empty choice `⟨[], none⟩`, never exhausts, and is
  deterministic. `SpikeRegView.choiceFree_jump` is the instance at a block end jumping into a block
  whose parameters are virtual.
- `EdgePrefix` (in `SSARenamingEdgeClause`) is the target's own run from `S`'s entry to `C`'s entry,
  read off the clause's lowered code; `EdgePrefix.det` shows it is deterministic
  (`ExecSyntheticLoads.det`, `Transfer.unique_of_virtual`).
- `edge_target_step_safe` (jump) and `branch_target_step_safe`: the backward edge step, a `LiftStep`
  (`SSARenamingLiftStep`) like `call_target_step_safe`. Source safety gives a source step; its argument reads fill the clause's
  slots (`EdgeRenaming.fill_of_transfer`, normal or exhausted). The forward prefix half
  (`EdgeRenaming.prefix_half`) is identified with the target's actual run by determinism. At `C`'s
  transfer the requests agree (`edge_request_agree`): an exhausted target transfer is matched by an
  exhausted source step at the target's choice (`exhaustion_bridge`), a normal one by the source's
  transfer at the target's placements (`edge_transfer_simulates_at`). The register jump is a forced
  suffix (`ChoiceFree`): it exists, and every target step from there lands in `ProgRel` at `T`'s
  entry (`EdgeRenaming.jump_half`).
- Forced runs (`SpikeRegView.ForcedRun`): `ForcedRun.of_steps` folds the per-state inversion to
  runs. `EdgeRenaming.prefix_forcedRun` shows the edge prefix is a forced run through
  `EdgeInterior`, `EdgeRenaming.capJump_choiceFree` covers `C`'s register jump, and
  `EdgeRenaming.prefix_run_not_result` is C3(b) on runs: no target run from `S`'s entry has a result
  before `C`'s transfer.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open Concrete.Contracts (Steps)
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! ## Choice-free steps -/

/-- **A choice-free register-view state**: its steps answer nothing, and its step requests no
layout. -/
def SpikeRegView.ChoiceFree (rv : SpikeRegView lang profile) (s : MemoryRegisters language profile) : Prop :=
  (∀ c n, rv.StepWith c s n → c.answer = none) ∧ ∀ r, rv.StepRequest none s r → r.layouts = []

/-- **The generic inversion (rd23 Q1).** A step from a choice-free state runs only at the empty
choice and does not exhaust: a normal step's placements fit the empty request, and an exhausting
step's request would fit no placement list, but the empty request fits `[]`. -/
theorem SpikeRegView.ChoiceFree.choice {rv : SpikeRegView lang profile} (wf : rv.metaView.LayoutsWF)
    {c : StepChoice language} {s n : MemoryRegisters language profile} (hF : rv.ChoiceFree s)
    (hC : Memory.StateCore s) (rh : ResidentHandles rv.metaView s) (h : rv.StepWith c s n) :
    c = ⟨[], none⟩ ∧ n.resourceExhausted = false := by
  have hA := hF.1 c n h
  cases hn : n.resourceExhausted
  · obtain ⟨⟨heap, ls⟩, hr, fit⟩ := SpikeRegView.StepWith.request wf hC rh h hn
    rw [hA] at hr
    have hl : ls = [] := hF.2 _ hr
    subst hl
    have hp : c.placements = [] := Memory.Request.fits_nil.mp fit
    obtain ⟨p, a⟩ := c
    dsimp only at hA hp
    subst hA hp
    exact ⟨rfl, rfl⟩
  · obtain ⟨-, ⟨heap, ls⟩, hr, hu⟩ := SpikeRegView.StepWith.exhausted_request h hn
    rw [hA] at hr
    have hl : ls = [] := hF.2 _ hr
    subst hl
    exact (hu [] (Memory.Request.fits_nil.mpr rfl)).elim

/-- A step from a choice-free state does not exhaust. -/
theorem SpikeRegView.ChoiceFree.normal {rv : SpikeRegView lang profile} (wf : rv.metaView.LayoutsWF)
    {s n : MemoryRegisters language profile} (hF : rv.ChoiceFree s)
    (hC : Memory.StateCore s) (rh : ResidentHandles rv.metaView s) (h : rv.Step s n) :
    n.resourceExhausted = false := by
  obtain ⟨c, h⟩ := SpikeRegView.step_iff_stepWith.mp h
  exact (hF.choice wf hC rh h).2

/-- **A choice-free step is deterministic**: both steps run at the empty choice
(`ChoiceFree.choice`), and the register view is deterministic per choice. -/
theorem SpikeRegView.ChoiceFree.det {rv : SpikeRegView lang profile} (wf : rv.metaView.LayoutsWF)
    {s n₁ n₂ : MemoryRegisters language profile} (hF : rv.ChoiceFree s)
    (hC : Memory.StateCore s) (rh : ResidentHandles rv.metaView s) (hM : rv.metaView.MatSized s)
    (h₁ : rv.Step s n₁) (h₂ : rv.Step s n₂) : n₁ = n₂ := by
  obtain ⟨c₁, h₁⟩ := SpikeRegView.step_iff_stepWith.mp h₁
  obtain ⟨c₂, h₂⟩ := SpikeRegView.step_iff_stepWith.mp h₂
  obtain ⟨rfl, -⟩ := hF.choice wf hC rh h₁
  obtain ⟨rfl, -⟩ := hF.choice wf hC rh h₂
  exact SpikeRegView.StepWith.det wf hM h₁ h₂

/-- **A block end jumping into a block with virtual parameters is choice-free**: a control step
answers nothing, and the transfer requests the fresh layouts of virtual roots, which are none. -/
theorem SpikeRegView.choiceFree_jump {rv : SpikeRegView lang profile} {s : MemoryRegisters language profile}
    {body : List (MemoryViewOp lang)} {blk tgt : MemoryBlock lang}
    {e : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hB : rv.bodyAt s.frame s.block = some body) (hK : rv.metaView.blockAt s = some blk)
    (hPC : s.instruction = body.length) (hEnd : blk.ending = .jump e)
    (hT : rv.metaView.blockAt {s with block := e.target} = some tgt)
    (hV : ∀ p ∈ tgt.params, rv.metaView.classAt s.frame p.2.logical.root = some .virtual) :
    rv.ChoiceFree s := by
  have hNone : body[s.instruction]? = none := by rw [hPC]; exact List.getElem?_eq_none (Nat.le_refl _)
  refine ⟨fun c n h => ?_, fun r hr => ?_⟩
  · unfold SpikeRegView.StepWith at h
    split at h
    · exact h.elim
    have hO : ∃ p ex, rv.StepOutcomeChoice c s p ex := by
      split at h
      · obtain ⟨-, p, hp⟩ := h; exact ⟨p, _, hp⟩
      · exact ⟨n, _, h⟩
    obtain ⟨p, ex, body', blk', hB', -, hM⟩ := hO
    rw [hB] at hB'; cases hB'
    rw [hNone] at hM
    exact hM.2.1
  · obtain ⟨body', blk', hB', hK', hM⟩ := hr
    rw [hB] at hB'; cases hB'
    rw [hK] at hK'; cases hK'
    rw [hNone] at hM
    obtain ⟨-, hM⟩ := hM
    rw [hEnd] at hM
    obtain ⟨vs, a, tgt', hR, hT', rfl⟩ := hM
    rw [hT] at hT'; cases hT'
    apply Memory.freshLayoutsFrom_nil_of_virtual
    intro r hr
    obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hr
    show rv.metaView.classAt a.frame _ = _
    rw [readOperands_frame hR]; exact hV p hp

/-- **A block end branching into blocks with virtual parameters is choice-free**: a control step
answers nothing, and either arm's transfer requests the fresh layouts of virtual roots. -/
theorem SpikeRegView.choiceFree_branch {rv : SpikeRegView lang profile} {s : MemoryRegisters language profile}
    {body : List (MemoryViewOp lang)} {blk : MemoryBlock lang}
    {test : MemoryRead language.operands.Ty lang.literal lang.bool}
    {yes no : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hB : rv.bodyAt s.frame s.block = some body) (hK : rv.metaView.blockAt s = some blk)
    (hPC : s.instruction = body.length) (hEnd : blk.ending = .branch test yes no)
    (hV : ∀ (a : MemoryRegisters language profile) (flag : Bool) (tgt : MemoryBlock lang), a.frame = s.frame →
      rv.metaView.blockAt {a with block := (if flag then yes else no).target} = some tgt →
      ∀ p ∈ tgt.params, rv.metaView.classAt s.frame p.2.logical.root = some .virtual) :
    rv.ChoiceFree s := by
  have hNone : body[s.instruction]? = none := by rw [hPC]; exact List.getElem?_eq_none (Nat.le_refl _)
  refine ⟨fun c n h => ?_, fun r hr => ?_⟩
  · unfold SpikeRegView.StepWith at h
    split at h
    · exact h.elim
    have hO : ∃ p ex, rv.StepOutcomeChoice c s p ex := by
      split at h
      · obtain ⟨-, p, hp⟩ := h; exact ⟨p, _, hp⟩
      · exact ⟨n, _, h⟩
    obtain ⟨p, ex, body', blk', hB', -, hM⟩ := hO
    rw [hB] at hB'; cases hB'
    rw [hNone] at hM
    exact hM.2.1
  · obtain ⟨body', blk', hB', hK', hM⟩ := hr
    rw [hB] at hB'; cases hB'
    rw [hK] at hK'; cases hK'
    rw [hNone] at hM
    obtain ⟨-, hM⟩ := hM
    rw [hEnd] at hM
    obtain ⟨v, ar, flag, hT, -, vs, a, tgt, hR, hTg, rfl⟩ := hM
    have hFa : ar.frame = s.frame := (readValue_frame_effects_inst hT).1
    apply Memory.freshLayoutsFrom_nil_of_virtual
    intro r hr
    obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hr
    show rv.metaView.classAt a.frame _ = _
    rw [readOperands_frame hR, hFa]; exact hV ar flag tgt hFa hTg p hp

/-- **A jump of a formed lowered program is choice-free**: the target's parameters are registers
(`SpikeSSA.regView_params_virtual`), so `choiceFree_jump`'s side condition is a constructor fact. -/
theorem SpikeSSA.choiceFree_jump {ssa : SpikeSSA lang profile} (hFm : ssa.Formed)
    {s : MemoryRegisters language profile} {body : List (MemoryViewOp lang)} {blk tgt : MemoryBlock lang}
    {e : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hB : ssa.regView.bodyAt s.frame s.block = some body) (hK : ssa.regView.metaView.blockAt s = some blk)
    (hPC : s.instruction = body.length) (hEnd : blk.ending = .jump e)
    (hT : ssa.regView.metaView.blockAt {s with block := e.target} = some tgt) :
    ssa.regView.ChoiceFree s :=
  SpikeRegView.choiceFree_jump hB hK hPC hEnd hT fun p hp => (ssa.regView_params_virtual hFm _ _ hT p hp).2

/-- **A branch of a formed lowered program is choice-free** (`choiceFree_branch` with its side
condition from `SpikeSSA.regView_params_virtual`). -/
theorem SpikeSSA.choiceFree_branch {ssa : SpikeSSA lang profile} (hFm : ssa.Formed)
    {s : MemoryRegisters language profile} {body : List (MemoryViewOp lang)} {blk : MemoryBlock lang}
    {test : MemoryRead language.operands.Ty lang.literal lang.bool}
    {yes no : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hB : ssa.regView.bodyAt s.frame s.block = some body) (hK : ssa.regView.metaView.blockAt s = some blk)
    (hPC : s.instruction = body.length) (hEnd : blk.ending = .branch test yes no) :
    ssa.regView.ChoiceFree s :=
  SpikeRegView.choiceFree_branch hB hK hPC hEnd fun a _ _ ha hb p hp => by
    rw [← ha]; exact (ssa.regView_params_virtual hFm _ _ hb p hp).2

/-- The split block of an edge clause has no parameters. -/
theorem EdgeClause.paramsS_nil {mem : Memory lang profile} {rv : SpikeRegView lang profile} {base : Nat}
    {fn : FnId} {w : RenamingWitness language.operands.Ty lang.literal} {siteOf : Nat → CFGSite}
    {rhoEnd : Rho language.operands.Ty lang.literal} {T : BlockId}
    {mReads : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {S : BlockId}
    (h : EdgeClause mem rv base fn w siteOf rhoEnd T mReads S) (a : MemoryRegisters language profile)
    (ha : a.frame = fn) (tgt : MemoryBlock lang) (hb : rv.metaView.blockAt {a with block := S} = some tgt) :
    tgt.params = [] := by
  obtain ⟨C, tys, mArgs, loads, sArgs, rho1, slots0, ps, ks0, blkS, blkC, blkT, blkM, -, -, hE⟩ := h
  rw [(blockAt_with hE.blockOfS) a ha] at hb; cases hb
  exact hE.paramsS

/-! ## The edge prefix is the target's forced run -/

/-- **A well-formed synthetic load prefix is deterministic**: each load writes one virtual register
(`LoadsWellFormed`), and virtual writes have one result (`WriteParams.unique_of_virtual`). -/
theorem ExecSyntheticLoads.det {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {fn : FnId} {base : Nat} {rho : Rho language.operands.Ty lang.literal} :
    ∀ {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {seen : List Nat}
      {q0 q1 q2 : MemoryRegisters language profile},
      LoadsWellFormed mem rv fn base rho loads seen → q0.frame = fn →
      ExecSyntheticLoads rv base loads q0 q1 → ExecSyntheticLoads rv base loads q0 q2 → q1 = q2 := by
  intro loads seen q0 q1 q2 hW hF h1 h2
  induction h1 generalizing seen q2 with
  | nil => exact (ExecSyntheticLoads.nil_eq h2).symm
  | @load site mode ty dst src rest a b c hS1 _ ih =>
    cases h2 with
    | load hS2 hR2 =>
      obtain ⟨-, hV, -, -, -, hRest⟩ := hW
      have hFb : b.frame = a.frame := (opStep_load_ctx hS1).1
      obtain ⟨v1, a1, s1, hr1, hp1, rfl⟩ := hS1
      obtain ⟨v2, a2, s2, hr2, hp2, rfl⟩ := hS2
      obtain ⟨rfl, rfl⟩ := Memory.readValue_det hr1 hr2
      simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte] at hp1 hp2
      have hFa : a1.frame = a.frame := (readValue_frame_effects_inst hr1).1
      obtain ⟨rfl, -⟩ := WriteParams.unique_of_virtual _ _ (fun p hp => by
        rw [List.mem_singleton] at hp; subst hp
        exact ⟨rfl, by rw [hFa, hF]; exact hV⟩) hp1 hp2
      exact ih hRest (hFb.trans hF) hR2

theorem Transfer.callers {memory : Memory lang profile}
    {e : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} (h : memory.Transfer e s n false) : n.callers = s.callers := by
  obtain ⟨vs, a, b, hr, -, -, hp⟩ := h
  have hp' : memory.WriteParams b.params vs {a with block := e.target, instruction := 0} n false := hp
  rw [WriteParams.callers hp']; exact (readOperands_callers (s' := a) hr :)

/-- **The edge prefix is deterministic**: its loads are (`ExecSyntheticLoads.det`), and its capture
jump writes `C`'s parameters, which are registers of the formed lowered program
(`SpikeSSA.regView_params_virtual`, `Transfer.unique_of_virtual`). -/
theorem EdgePrefix.det {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hFm : ssa.Formed)
    {base : Nat} {fn : FnId} {rho : Rho language.operands.Ty lang.literal} {C : BlockId}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {capArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hLW : LoadsWellFormed mem ssa.regView fn base rho loads [])
    {qS qC₁ qC₂ : MemoryRegisters language profile} (hF : qS.frame = fn)
    (h₁ : EdgePrefix ssa.regView base loads C capArgs qS qC₁)
    (h₂ : EdgePrefix ssa.regView base loads C capArgs qS qC₂) : qC₁ = qC₂ := by
  obtain ⟨qL₁, hL₁, hT₁⟩ := h₁
  obtain ⟨qL₂, hL₂, hT₂⟩ := h₂
  cases ExecSyntheticLoads.det hLW hF hL₁ hL₂
  exact Transfer.unique_of_virtual (fun blk hb => ssa.regView_params_virtual hFm _ _ hb) hT₁ hT₂

theorem EdgePrefix.resident {rv : SpikeRegView lang profile} {base : Nat}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {C : BlockId}
    {capArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {qS qC : MemoryRegisters language profile} (h : EdgePrefix rv base loads C capArgs qS qC)
    (rh : ResidentHandles rv.metaView qS) : ResidentHandles rv.metaView qC := by
  obtain ⟨qL, hL, hT⟩ := h
  exact (hL.resident rh).transfer hT

theorem EdgePrefix.callers {rv : SpikeRegView lang profile} {base : Nat}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {C : BlockId}
    {capArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {qS qC : MemoryRegisters language profile} (h : EdgePrefix rv base loads C capArgs qS qC) :
    qC.callers = qS.callers := by
  obtain ⟨qL, hL, hT⟩ := h
  exact (Transfer.callers hT).trans hL.callers

/-- **The capture block's register jump is choice-free (rd29).** A state of `C` past its transfer
is at `C`'s jump into `T`, whose header parameters are registers of the formed lowered program. -/
theorem EdgeRenaming.capJump_choiceFree {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM) (hFm : ssa.Formed)
    {q : MemoryRegisters language profile} (hF : q.frame = fn) (hC : q.block = C) (hI : q.instruction = 1) :
    ssa.regView.ChoiceFree q := by
  obtain ⟨site, hBodyC⟩ := h.bodyC
  have hB : ssa.regView.bodyAt q.frame q.block = some (captureBody (lang := lang) base site slots0) := by
    rw [hF, hC]; exact hBodyC
  have hK : ssa.regView.metaView.blockAt q = some blkC := by
    have := (blockAt_with h.blockOfC) q hF; rw [← hC] at this; exact this
  exact SpikeSSA.choiceFree_jump hFm hB hK (by simp [captureBody, hI]) h.endC ((blockAt_with h.blockOfT) _ hF)

/-! ## The backward edge step -/

/-- **The backward step at `C`'s synthetic transfer, from a source transfer (rd23 Q1).** The
source state `qr` reads the edge's arguments and transfers into `T` (at some choice, normal or
exhausted: source safety); the register view has run the clause's prefix into `qC`, related to
the source after its reads (`EdgeRenaming.prefix_half`). Every register-view step at a choice `ch`
from `qC` is matched by a source transfer at `ch`: an exhausted one by an exhausted source step
(`exhaustion_bridge`), a normal one by the source's transfer at the target's placements
(`edge_transfer_simulates_at`), after which the register jump is forced (`ChoiceFree`) and lands in
`R` under `T`'s entry `rho` (`EdgeRenaming.jump_half`). Jump and branch share it; they differ only
in how the source reaches `qr` and the target reaches `S`. -/
theorem EdgeRenaming.transfer_target_step {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM)
    {qr qMid qC : MemoryRegisters language profile} {vals : List language.operands.Val}
    (hFrame : qr.frame = fn)
    (hCompat : FrameCompat mem ssa fn base) (hWF : mem.StateWF qr)
    (wf' : ssa.regView.metaView.LayoutsWF) (rhC : ResidentHandles ssa.regView.metaView qC)
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (hShape : slots.map EdgeSlot.shape = slots0)
    (hRead : mem.readOperands mArgs.memoryReads qr = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hOK : SlotsOK mem qMid slots)
    (ks : List (CarriedSlot language.operands.Ty lang.literal language.operands.Val))
    (hKShape : ks.map CarriedSlot.shape = ks0)
    (hKBound : ∀ k ∈ ks, k.x ∈ qMid.live ∧ k.x ∈ qMid.initialized ∧
      AList.lookup qMid.virtualValues k.x = some k.v)
    (hRel1 : StateRel mem ssa.regView base (rhoJump rho1 (ks.map CarriedSlot.capture)) (EdgeSlot.allCaps slots) qMid qC)
    (hWFC : ssa.regView.metaView.StateWF qC)
    (hFC : qC.frame = fn) (hBC : qC.block = C) (hIC : qC.instruction = 0)
    (ch : StepChoice language) {qT : MemoryRegisters language profile} (hT : ssa.regView.StepWith ch qC qT) :
    ch.answer = none ∧
    (∀ rT, ssa.regView.StepRequest ch.answer qC rT → rT = mem.writeRequest { qMid with block := T, instruction := 0 } blkM.params) ∧
    (qT.resourceExhausted = true → qT = {qC with resourceExhausted := true}) ∧
    (qT.resourceExhausted = false → ∃ n n'',
      mem.TransferWith ⟨T, mArgs.memoryReads⟩ ch.placements qr n false ∧ n.resourceExhausted = false ∧
      ssa.Forced qT ∧ ssa.regView.Step qT n'' ∧ (∀ n₂, ssa.regView.Step qT n₂ → n₂ = n'') ∧
      R mem ssa.regView base entry [] [] n n'' ∧
      n.frame = fn ∧ n.block = T ∧ n.instruction = 0 ∧
      n''.frame = fn ∧ n''.block = T ∧ n''.instruction = 0 ∧ n''.callers = qC.callers) := by
  subst hFrame
  obtain ⟨site, hBlkC, hBodyC', hOpC⟩ := h.c_site hFC hBC hIC
  have hBlockM := (blockAt_with h.blockOfM) qr rfl
  have hParams := h.params_eq hShape
  have hArgTys : mArgs.memoryReads.map Sigma.fst = (EdgeSlot.allCaps slots).map Sigma.fst := by
    rw [Args.memoryReads_types, h.tysEq, ← hShape]
    have := congrArg (List.map Sigma.fst) (EdgeSlot.allCaps_shape slots)
    simpa [List.map_map, Function.comp_def] using this
  -- the target's sub-step at `C`: its synthetic transfer, normal or exhausted
  obtain ⟨exT, pT, hOp, hNT⟩ : ∃ exT pT, ssa.regView.opStepChoice ch qC pT
      (.synthetic site (.transfer (EdgeSlot.matDests slots0) (EdgeSlot.capReads (lang := lang) base slots0))) exT ∧
      ((exT = false ∧ pT = qT ∧ qT.resourceExhausted = false) ∨
        (exT = true ∧ qT = {qC with resourceExhausted := true})) := by
    have hT' := hT
    unfold SpikeRegView.StepWith at hT'
    cases hq0 : qC.resourceExhausted
    · rw [hq0] at hT'
      cases hq : qT.resourceExhausted
      · simp only [hq, Bool.false_eq_true, ↓reduceIte] at hT'
        obtain ⟨b, k, hb, -, hM⟩ := hT'
        rw [hBodyC'] at hb; cases hb
        rw [hOpC] at hM
        exact ⟨false, qT, hM, .inl ⟨rfl, rfl, rfl⟩⟩
      · simp only [hq, Bool.false_eq_true, ↓reduceIte] at hT'
        obtain ⟨rfl, p, b, k, hb, -, hM⟩ := hT'
        rw [hBodyC'] at hb; cases hb
        rw [hOpC] at hM
        exact ⟨true, p, hM, .inr ⟨rfl, rfl⟩⟩
    · rw [hq0] at hT'; simp at hT'
  obtain ⟨hAns, vs, qa, st, hReadT0, -, hPOW0, hpT⟩ := hOp
  have hReadT := hReadT0
  rw [← hShape, ← EdgeSlot.capReads_eq] at hReadT
  have hPOW := hPOW0
  rw [← hShape, EdgeSlot.matDests_shape] at hPOW
  -- the requests agree (`edge_request_agree`)
  have hFM : qMid.frame = qr.frame := readOperands_frame hRead
  have hCompatM : FrameCompat mem ssa qMid.frame base := hFM ▸ hCompat
  obtain ⟨hvs, hRelA⟩ := transfer_reads_simulates hForm hCompatM slots [] (by simpa using hRel1) hWFC hReadT
  have hRelA0 : StateRel mem ssa.regView base (rhoJump rho1 (ks.map CarriedSlot.capture)) (EdgeSlot.captures slots)
      qMid qa := by simpa using hRelA
  have hOKT : SlotsOK mem { qMid with block := T, instruction := 0 } slots :=
    SlotsOK.mono_sub (q := qMid) (n := { qMid with block := T, instruction := 0 }) rfl (fun _ hr => hr) hOK
  have hAgree : ssa.regView.metaView.writeRequest qa
      ((EdgeSlot.matDests slots0).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩) =
      mem.writeRequest { qMid with block := T, instruction := 0 } blkM.params := by
    rw [hParams, ← hShape, EdgeSlot.matDests_shape]
    exact (edge_request_agree (qT := { qMid with block := T, instruction := 0 }) slots hCompatM
      (hRelA0.at_point T 0) hOKT).symm
  have hReqT : ssa.regView.StepRequest ch.answer qC (ssa.regView.metaView.writeRequest qa
      ((EdgeSlot.matDests slots0).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩)) :=
    ⟨_, blkC, hBodyC', hBlkC, by rw [hOpC]; exact ⟨vs, qa, hReadT0, rfl⟩⟩
  refine ⟨hAns, fun rT hr => ?_, fun hq => ?_, fun hq => ?_⟩
  · rw [SpikeRegView.StepRequest.det (Memory.StateWF.matSized hWFC) hr hReqT]; exact hAgree
  · rcases hNT with ⟨-, -, hx⟩ | ⟨-, hx⟩
    · rw [hx] at hq; cases hq
    · exact hx
  -- a normal target transfer: the source's transfer at the target's placements
  obtain ⟨rfl, rfl, -⟩ : exT = false ∧ pT = qT ∧ qT.resourceExhausted = false := by
    rcases hNT with h' | ⟨-, hx⟩
    · exact h'
    · rw [hx] at hq; simp at hq
  have hPO : ssa.regView.metaView.ParamOutcome ((EdgeSlot.matDests slots).map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩)
      vs qa st false := Memory.paramOutcome_iff.mpr ⟨_, hPOW⟩
  obtain ⟨n, hTW, hRel2, hFN, hBN, hIN⟩ :=
    edge_transfer_simulates_at hForm hHdr (rho := rhoJump rho1 (ks.map CarriedSlot.capture)) slots ⟨T, mArgs.memoryReads⟩
      hCompat h.argsRename.readsWhole hRead hVals hRel1 hWF hWFC hBlockM hParams hArgTys hOK hReadT hPOW
  obtain ⟨hFt, hBt, hIt, hEt⟩ := readParams_ctx hReadT hPO
  have hSx : st.resourceExhausted = false := by rw [hpT] at hq; exact hq
  have hNx : n.resourceExhausted = false := by
    have := hRel2.exhaustedEq
    first | exact this.symm.trans hSx | exact this.trans hSx
  have hTn : mem.Transfer ⟨T, mArgs.memoryReads⟩ qr n false := by
    obtain ⟨v, a, b, h1, h2, h3, h4⟩ := hTW
    exact ⟨v, a, b, h1, h2, h3, Memory.paramOutcome_iff.mpr ⟨_, h4⟩⟩
  have hWFT' : ssa.regView.metaView.StateWF st :=
    (hWFC.readOperands (EdgeSlot.capReads_whole base slots) hReadT).1.paramOutcome hPO
  obtain ⟨n'', hJ, hR⟩ :=
    h.jump_half hForm rfl hCompat hWF slots hShape hRead hVals hOK hTn hFN ks hKShape hKBound hRel2 hWFT'
  -- the register jump from `qT = st.advance`
  subst hpT
  have hBlkt : ssa.regView.metaView.blockAt st.advance = some blkC := by
    have := (blockAt_with h.blockOfC) st.advance (hFt.trans hFC)
    rwa [regs_with_block (show st.advance.block = C from hBt.trans hBC)] at this
  have hBodyt : ssa.regView.bodyAt st.advance.frame st.advance.block = some (captureBody (lang := lang) base site slots0) := by
    show ssa.regView.bodyAt st.frame st.block = _
    rw [hFt, hBt]; exact hBodyC'
  have hPCt : st.advance.instruction = (captureBody (lang := lang) base site slots0).length := by
    show st.instruction + 1 = 1; rw [hIt, hIC]
  obtain ⟨hFn'', hBn'', hIn'', hEn''⟩ := transfer_ctx hJ
  have hJt : ssa.regView.metaView.ControlStep st.advance n'' blkC.ending false := by
    rw [h.endC]
    have hJ' := Transfer.setPC (st.instruction + 1) hJ
    rwa [jumpReads_shape, List.map_append, EdgeSlot.jumps_shape, hShape, List.map_map,
      show (JumpSlot.shape ∘ CarriedSlot.header) = CarriedSlot.header ∘ CarriedSlot.shape from rfl,
      ← List.map_map, hKShape] at hJ'
  have hStep : ssa.regView.Step st.advance n'' :=
    ssa.regView.step_ctrl hBodyt hBlkt hPCt hSx (hEn''.trans hSx) hJt
  -- it is forced: the register jump writes `T`'s header registers, which are virtual
  have hCF : ssa.regView.ChoiceFree st.advance :=
    h.capJump_choiceFree hForm (hFt.trans hFC) (hBt.trans hBC) (by show st.instruction + 1 = 1; rw [hIt, hIC])
  obtain ⟨hCT, rhT⟩ := SpikeRegView.residentHandles_step ⟨hWFC.core, rhC⟩
    (SpikeRegView.step_iff_stepWith.mpr ⟨ch, hT⟩)
  have hMT : ssa.regView.metaView.MatSized st.advance := fun e he => Memory.StateWF.matSized hWFT' e he
  have hCallers : n''.callers = qC.callers := by
    rw [Transfer.callers hJ, WriteParams.callers (Memory.WriteParamsWith.writeParams hPOW)]
    exact (readOperands_callers (s' := qa) hReadT :)
  exact ⟨n, n'', hTW, hNx, SpikeRegView.forcedAt_end hBodyt hPCt hBlkt (.inl ⟨_, h.endC⟩), hStep,
    fun n₂ h₂ => hCF.det wf' hCT rhT hMT h₂ hStep, hR, hFN, hBN, hIN,
    hFn''.trans (hFt.trans hFC), hBn'', hIn'', hCallers⟩

/-! ## Inside an edge: forced sub-steps and no result (rd28 task 3)

Every register-view state strictly inside a split edge, other than `C`'s transfer, is
choice-free (`SpikeRegView.choiceFree_load` for `S`'s loads, `SpikeSSA.choiceFree_jump` for the
two jumps), so its step is forced (`ChoiceFree.det`, `ChoiceFree.choice`): the interior inversion
`EdgeRenaming.interior_choiceFree`. No state inside an edge is a result (C3(b),
`EdgeRenaming.interior_not_result`): its PC is at a synthetic op or at a jump. -/


/-- **Forward progress at `C`'s synthetic transfer, from a source transfer** (rd45 progress
ruling; the forward mirror of `EdgeRenaming.transfer_target_step`). The source state `qr` reads
the edge's arguments and transfers into `T` (normal or exhausted); the register view's synthetic
transfer at `qC` then steps: normally (`edge_transfer_progress`) or exhausting
(`edge_transfer_exhaustion_progress`). -/
theorem EdgeRenaming.transfer_target_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa)
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM)
    {qr qMid qC : MemoryRegisters language profile} {vals : List language.operands.Val}
    (hFrame : qr.frame = fn)
    (hCompat : FrameCompat mem ssa fn base) (hWF : mem.StateWF qr)
    (rhC : ResidentHandles ssa.regView.metaView qC)
    (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
    (hShape : slots.map EdgeSlot.shape = slots0)
    (hRead : mem.readOperands mArgs.memoryReads qr = some (vals, qMid))
    (hVals : (EdgeSlot.allCaps slots).map (fun e => e.2.2) = vals)
    (hOK : SlotsOK mem qMid slots)
    (ks : List (CarriedSlot language.operands.Ty lang.literal language.operands.Val))
    (hRel1 : StateRel mem ssa.regView base (rhoJump rho1 (ks.map CarriedSlot.capture)) (EdgeSlot.allCaps slots) qMid qC)
    (hWFC : ssa.regView.metaView.StateWF qC)
    (hFC : qC.frame = fn) (hBC : qC.block = C) (hIC : qC.instruction = 0)
    (hX : qr.resourceExhausted = false) {p : MemoryRegisters language profile} {ex : Bool}
    (hTr : mem.Transfer ⟨T, mArgs.memoryReads⟩ qr p ex) :
    ∃ qT, ssa.regView.Step qC qT := by
  subst hFrame
  obtain ⟨site, hBlkC, hBodyC', hOpC⟩ := h.c_site hFC hBC hIC
  have hBlockM := (blockAt_with h.blockOfM) qr rfl
  have hCX : qC.resourceExhausted = false :=
    hRel1.exhaustedEq.trans ((Memory.readOperands_frame hRead).resourceExhausted.trans hX)
  cases ex with
  | false =>
    obtain ⟨vs, qa, qt, hReadT, hPOT, -⟩ :=
      edge_transfer_progress hForm hHdr (rho := rhoJump rho1 (ks.map CarriedSlot.capture)) slots
        ⟨T, mArgs.memoryReads⟩ hCompat h.argsRename.readsWhole hRead hVals hRel1 hWF hWFC hBlockM
        (h.params_eq hShape) hOK hTr
    have hOp : ssa.regView.opStep qC qt.advance
        (.synthetic site (.transfer (EdgeSlot.matDests slots0) (EdgeSlot.capReads (lang := lang) base slots0)))
        false := by
      refine ⟨vs, qa, qt, ?_, EdgeSlot.capReads_tys base slots0, ?_, rfl⟩
      · rw [← hShape, ← EdgeSlot.capReads_eq]; exact hReadT
      · rw [← hShape, EdgeSlot.matDests_shape]; exact hPOT
    obtain ⟨-, -, -, hEt⟩ := readParams_ctx hReadT hPOT
    exact ⟨qt.advance, ssa.regView.step_op (n := qt.advance) hBodyC' hBlkC hOpC hCX (hEt.trans hCX) hOp⟩
  | true =>
    obtain ⟨vs, qa, hReadT, hPOT⟩ :=
      edge_transfer_exhaustion_progress hForm hHdr (rho := rhoJump rho1 (ks.map CarriedSlot.capture)) slots
        ⟨T, mArgs.memoryReads⟩ hCompat h.argsRename.readsWhole hRead hVals hRel1 hWF hWFC hBlockM
        (h.params_eq hShape) hOK hTr rhC
    have hOp : ssa.regView.opStep qC qa.advance
        (.synthetic site (.transfer (EdgeSlot.matDests slots0) (EdgeSlot.capReads (lang := lang) base slots0)))
        true := by
      refine ⟨vs, qa, qa, ?_, EdgeSlot.capReads_tys base slots0, ?_, rfl⟩
      · rw [← hShape, ← EdgeSlot.capReads_eq]; exact hReadT
      · rw [← hShape, EdgeSlot.matDests_shape]; exact hPOT
    exact ⟨_, ssa.regView.step_op_exhausted hBodyC' hBlkC hOpC hCX hOp⟩

/-- **A synthetic load into a virtual register is choice-free**: the op answers nothing, and the
single-register write requests the fresh layout of a virtual root, which is none. -/
theorem SpikeRegView.choiceFree_load {rv : SpikeRegView lang profile} {s : MemoryRegisters language profile}
    {body : List (MemoryViewOp lang)} {site : CFGSite} {mode : ReadMode} {ty : language.operands.Ty}
    {dst src : MemoryPlace language.operands.Ty ty}
    (hB : rv.bodyAt s.frame s.block = some body)
    (hOp : body[s.instruction]? = some (.synthetic site (.load mode dst src)))
    (hV : rv.metaView.classAt s.frame dst.logical.root = some .virtual) :
    rv.ChoiceFree s := by
  refine ⟨fun c n h => ?_, fun r hr => ?_⟩
  · unfold SpikeRegView.StepWith at h
    split at h
    · exact h.elim
    have hO : ∃ p ex, rv.StepOutcomeChoice c s p ex := by
      split at h
      · obtain ⟨-, p, hp⟩ := h; exact ⟨p, _, hp⟩
      · exact ⟨n, _, h⟩
    obtain ⟨p, ex, body', blk', hB', -, hM⟩ := hO
    rw [hB] at hB'; cases hB'
    rw [hOp] at hM
    exact hM.1
  · obtain ⟨body', blk', hB', -, hM⟩ := hr
    rw [hB] at hB'; cases hB'
    rw [hOp] at hM
    obtain ⟨v, a, hR, rfl⟩ := hM
    show rv.metaView.freshLayoutsFrom a.frame a.live _ = []
    apply Memory.freshLayoutsFrom_nil_of_virtual
    intro r hr
    simp only [List.map_cons, List.map_nil, List.mem_singleton] at hr; subst hr
    rw [(readValue_frame_effects_inst hR).1]; exact hV

/-- The ops of a well-formed load prefix are synthetic loads into virtual registers. -/
theorem LoadsWellFormed.get {mem : Memory lang profile} {rv : SpikeRegView lang profile} {fn : FnId}
    {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {seen : List Nat} {i : Nat}
    {l : RegOp (SpikeSSAInst lang) (SyntheticInst lang)}
    (hW : LoadsWellFormed mem rv fn base rho loads seen) (h : loads[i]? = some l) :
    ∃ (site : CFGSite) (mode : ReadMode) (ty : language.operands.Ty)
      (dst : SSAValue language.operands.Ty ty) (src : Place language.operands.Ty ty),
      l = .synthetic site (.load mode dst src) ∧
      rv.metaView.classAt fn ⟨base + dst.id⟩ = some .virtual := by
  induction loads generalizing seen i with
  | nil => cases h
  | cons o rest ih =>
    cases o with
    | located => exact (hW : False).elim
    | synthetic site si =>
      cases si with
      | load mode dst src =>
        obtain ⟨-, hV, -, -, -, hRest⟩ := hW
        cases i with
        | zero =>
          cases h
          exact ⟨site, mode, _, dst, src, rfl, hV⟩
        | succ i => exact ih hRest h
      | _ => exact (hW : False).elim

/-- A state of the split block `S` at `blkS` (`blockAt_with`). -/
theorem EdgeRenaming.blockAt_S {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM)
    {q : MemoryRegisters language profile} (hF : q.frame = fn) (hS : q.block = S) :
    ssa.regView.metaView.blockAt q = some blkS := by
  have := (blockAt_with h.blockOfS) q hF
  rw [← hS] at this; exact this

/-- **Interior inversion (rd23 Q1, rd28 task 3).** Every register-view state of the split block `S`
(at a load or at its end), and `C`'s register jump (`capJump_choiceFree`), is choice-free: its step runs at the empty choice, never exhausts, and is
deterministic (`ChoiceFree.choice`, `ChoiceFree.det`). So the target's run through `S` is forced,
and only `C`'s transfer chooses. -/
theorem EdgeRenaming.interior_choiceFree {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM) (hFm : ssa.Formed)
    (hLW : LoadsWellFormed mem ssa.regView fn base rhoEnd loads [])
    {q : MemoryRegisters language profile} (hF : q.frame = fn)
    (hIn : (q.block = S ∧ q.instruction ≤ loads.length) ∨ (q.block = C ∧ q.instruction = 1)) :
    ssa.regView.ChoiceFree q := by
  rcases hIn with ⟨hS, hI⟩ | ⟨hC, hI⟩
  rotate_left
  · exact h.capJump_choiceFree hFm hF hC hI
  have hB : ssa.regView.bodyAt q.frame q.block = some (loads.map (decodeRegOp base)) := by
    rw [hF, hS]; exact h.bodyS
  rcases Nat.lt_or_ge q.instruction loads.length with hlt | hge
  · obtain ⟨l, hl⟩ : ∃ l, loads[q.instruction]? = some l := ⟨_, List.getElem?_eq_getElem hlt⟩
    obtain ⟨site, mode, ty, dst, src, rfl, hV⟩ := hLW.get hl
    refine SpikeRegView.choiceFree_load (site := site) (mode := mode)
      (dst := BIR.register base dst) (src := ⟨src, .materialized⟩) hB ?_ (by rw [hF]; exact hV)
    rw [List.getElem?_map, hl]; rfl
  · have hPC : q.instruction = (loads.map (decodeRegOp base)).length := by
      rw [List.length_map]; omega
    obtain ⟨tgt, hT⟩ : ∃ tgt, ssa.regView.metaView.blockAt {q with block := C} = some tgt :=
      ⟨blkC, (blockAt_with h.blockOfC) q hF⟩
    exact SpikeSSA.choiceFree_jump hFm hB (h.blockAt_S hF hS) hPC h.endS hT

/-- **States inside an edge are not results (C3(b)).** A non-exhausted register-view state of the
split block `S` (at a load or at its end) or of the capture block `C` (at its transfer or at its
end) has no terminal observation: it is at a synthetic op or at a jump. -/
theorem EdgeRenaming.interior_not_result {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM)
    {q : MemoryRegisters language profile} (hX : q.resourceExhausted = false) (hF : q.frame = fn)
    (hIn : (q.block = S ∧ q.instruction ≤ loads.length) ∨ (q.block = C ∧ q.instruction ≤ 1)) :
    ssa.regView.terminalObservation q = none := by
  rcases hIn with ⟨hS, hI⟩ | ⟨hC, hI⟩
  · have hB : ssa.regView.bodyAt q.frame q.block = some (loads.map (decodeRegOp base)) := by
      rw [hF, hS]; exact h.bodyS
    refine SpikeRegView.terminalObservation_quiet hX hB (h.blockAt_S hF hS) ?_
    rcases Nat.lt_or_ge q.instruction loads.length with hlt | hge
    · obtain ⟨l, hl⟩ : ∃ l, loads[q.instruction]? = some l := ⟨_, List.getElem?_eq_getElem hlt⟩
      obtain ⟨site, mode, ty, dst, src, rfl⟩ := (h.argsRename.matLoads _ (List.mem_of_getElem? hl)).shape
      exact .inl ⟨site, _, by rw [List.getElem?_map, hl]; rfl⟩
    · exact .inr (.inr ⟨by rw [List.length_map]; omega, .inl ⟨_, h.endS⟩⟩)
  · obtain ⟨site, hBodyC⟩ := h.bodyC
    have hB : ssa.regView.bodyAt q.frame q.block = some (captureBody (lang := lang) base site slots0) := by
      rw [hF, hC]; exact hBodyC
    have hK : ssa.regView.metaView.blockAt q = some blkC := by
      have := (blockAt_with h.blockOfC) q hF; rw [← hC] at this; exact this
    refine SpikeRegView.terminalObservation_quiet hX hB hK ?_
    rcases Nat.lt_or_ge q.instruction 1 with hlt | hge
    · have h0 : q.instruction = 0 := by omega
      exact .inl ⟨site, _, by rw [h0]; rfl⟩
    · exact .inr (.inr ⟨by simp [captureBody]; omega, .inl ⟨_, h.endC⟩⟩)

variable {P : MemoryRegisters language profile → Prop}

/-- A step from a choice-free `P`-state is a one-step forced run (`ChoiceFree.det`). -/
theorem SpikeRegView.ChoiceFree.forcedRun {rv : SpikeRegView lang profile} (wf : rv.metaView.LayoutsWF)
    {s n : MemoryRegisters language profile} (hF : rv.ChoiceFree s) (hP : P s)
    (hW : rv.metaView.StateWF s) (rh : ResidentHandles rv.metaView s) (hS : rv.Step s n) :
    rv.ForcedRun P 1 s n :=
  .step hP hS (fun _ h₂ => hF.det wf hW.core rh (fun e he => Memory.StateWF.matSized hW e he) h₂ hS) (.refl _)

/-- **The interior of a split edge**: a state of the edge's frame in the split block `S` (at a
load or at its jump) or at the capture block `C`'s register jump. Every such state is choice-free
(`EdgeRenaming.interior_choiceFree`) and, unless exhausted, not a result
(`EdgeRenaming.interior_not_result`). `C`'s transfer state is the edge's one choosing state. -/
def EdgeInterior (fn : FnId) (S C : BlockId) (len : Nat) (q : MemoryRegisters language profile) : Prop :=
  q.frame = fn ∧ ((q.block = S ∧ q.instruction ≤ len) ∨ (q.block = C ∧ q.instruction = 1))

/-- **The edge prefix is a forced run (rd29, the run-level interior inversion).** From `S`'s entry,
the clause's `EdgePrefix` into `C` is a forced run of `loads.length + 1` steps: each of `S`'s loads
and `S`'s jump is a step from a choice-free state (`interior_choiceFree`), hence its only one
(`ChoiceFree.det`). With `ForcedRun.of_steps`, any target run from `S`'s entry is a prefix of this
run or passes through `C`'s transfer state `qC`. -/
theorem EdgeRenaming.prefix_forcedRun {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM) (hFm : ssa.Formed)
    (hLW : LoadsWellFormed mem ssa.regView fn base rhoEnd loads [])
    (wf' : ssa.regView.metaView.LayoutsWF) {qS qC : MemoryRegisters language profile}
    (hF : qS.frame = fn) (hS : qS.block = S) (hI : qS.instruction = 0) (hX : qS.resourceExhausted = false)
    (hWF : ssa.regView.metaView.StateWF qS) (rh : ResidentHandles ssa.regView.metaView qS)
    (hP : EdgePrefix ssa.regView base loads C (edgeCapArgs (lang := lang) base sArgs ks0) qS qC) :
    ssa.regView.ForcedRun (EdgeInterior fn S C loads.length) (loads.length + 1) qS qC := by
  obtain ⟨qL, hL, hT⟩ := hP
  have hB : ∀ q : MemoryRegisters language profile, q.frame = fn → q.block = S →
      ssa.regView.bodyAt q.frame q.block = some (loads.map (decodeRegOp base)) :=
    fun q hf hs => by rw [hf, hs]; exact h.bodyS
  have hdet : ∀ q n m : MemoryRegisters language profile, q.frame = fn → q.block = S →
      q.instruction ≤ loads.length → ssa.regView.metaView.StateWF q →
      ResidentHandles ssa.regView.metaView q → ssa.regView.Step q m → ssa.regView.Step q n → n = m :=
    fun q n m hf hs hi hW r h₁ h₂ =>
      (h.interior_choiceFree hFm hLW hf (.inl ⟨hs, hi⟩)).det wf' hW.core r
        (fun e he => Memory.StateWF.matSized hW e he) h₂ h₁
  suffices key : ∀ {rest : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {q : MemoryRegisters language profile}, ExecSyntheticLoads ssa.regView base rest q qL →
      q.frame = fn → q.block = S → q.instruction ≤ loads.length → loads.drop q.instruction = rest →
      q.resourceExhausted = false → ssa.regView.metaView.StateWF q →
      ResidentHandles ssa.regView.metaView q →
      ssa.regView.ForcedRun (EdgeInterior fn S C loads.length) (rest.length + 1) q qC by
    exact key hL hF hS (by omega) (by rw [hI, List.drop_zero]) hX hWF rh
  intro rest q hE
  clear hL
  induction hE with
  | @nil q =>
    intro hf hs hi hd hx hW r
    have hEq : q.instruction = (loads.map (decodeRegOp base)).length := by
      have := congrArg List.length hd
      rw [List.length_drop, List.length_nil] at this
      rw [List.length_map]; omega
    have hK := h.blockAt_S hf hs
    obtain ⟨-, -, -, hEC⟩ := transfer_ctx hT
    have hStep : ssa.regView.Step q qC :=
      ssa.regView.step_ctrl (hB q hf hs) hK hEq hx (hEC.trans hx) (by rw [h.endS]; exact hT)
    exact .step ⟨hf, .inl ⟨hs, hi⟩⟩ hStep (fun n hn => hdet q n qC hf hs hi hW r hStep hn) (.refl _)
  | @load site mode ty dst src rest q0 q1 q2 hOp _ ih =>
    intro hf hs hi hd hx hW r
    obtain ⟨hF1, hB1, hI1, hE1⟩ := opStep_load_ctx hOp
    have hGet : (loads.map (decodeRegOp base))[q0.instruction]? =
        some (.synthetic site (.load mode (BIR.register base dst) ⟨src, .materialized⟩)) := by
      rw [List.getElem?_map, ← List.head?_drop, hd]; rfl
    have hlt : q0.instruction < loads.length := by
      have := congrArg List.length hd
      rw [List.length_drop, List.length_cons] at this; omega
    have hStep : ssa.regView.Step q0 q1 :=
      ssa.regView.step_op (hB q0 hf hs) (h.blockAt_S hf hs) hGet hx (hE1.trans hx) hOp
    refine .step ⟨hf, .inl ⟨hs, hi⟩⟩ hStep (fun n hn => hdet q0 n q1 hf hs hi hW r hStep hn) ?_
    exact ih hT (hF1.trans hf) (hB1.trans hs) (by omega)
      (by rw [hI1, ← List.drop_drop, hd]; rfl) (hE1.trans hx)
      (SpikeRegView.stateWF_load (materialized_whole src) hW hOp) (SpikeRegView.residentHandles_load r hOp)

/-- **The edge prefix ends at a state that is not a result**: `C`'s synthetic transfer
(`EdgeRenaming.interior_not_result`). -/
theorem EdgeRenaming.prefix_end_not_result {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM)
    {capArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {qS qC : MemoryRegisters language profile} (hF : qS.frame = fn) (hX : qS.resourceExhausted = false)
    (hP : EdgePrefix ssa.regView base loads C capArgs qS qC) :
    ssa.regView.hostedResult qC = none := by
  obtain ⟨qL, hL, hCap⟩ := hP
  obtain ⟨hFC, hBC, hIC, hEC⟩ := transfer_ctx hCap
  refine SpikeRegView.hostedResult_none_of_observation (h.interior_not_result ?_ ?_ (.inr ⟨hBC, by omega⟩))
  · rw [hEC, hL.exhausted, hX]
  · rw [hFC, hL.frame, hF]

/-- **No result before `C`'s transfer (C3(b) on runs, rd29).** Every register-view run from `S`'s
entry either is at a state with no terminal observation (inside the edge, `interior_not_result`)
or has reached `C`'s transfer state `qC`: the edge's forced prefix (`prefix_forcedRun`) is folded
over the run (`ForcedRun.of_steps`), and a state with forced steps left is a non-exhausted
interior state (`ForcedRun.head`). -/
theorem EdgeRenaming.prefix_run_not_result {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM) (hFm : ssa.Formed)
    (hLW : LoadsWellFormed mem ssa.regView fn base rhoEnd loads [])
    (wf' : ssa.regView.metaView.LayoutsWF) {qS qC q : MemoryRegisters language profile}
    (hF : qS.frame = fn) (hS : qS.block = S) (hI : qS.instruction = 0) (hX : qS.resourceExhausted = false)
    (hWF : ssa.regView.metaView.StateWF qS) (rh : ResidentHandles ssa.regView.metaView qS)
    (hP : EdgePrefix ssa.regView base loads C (edgeCapArgs (lang := lang) base sArgs ks0) qS qC)
    (hR : Steps ssa.regView.Step qS q) :
    ssa.regView.terminalObservation q = none ∨ Steps ssa.regView.Step qC q := by
  rcases (h.prefix_forcedRun hFm hLW wf' hF hS hI hX hWF rh hP).of_steps hR with ⟨j, -, hJ⟩ | hP
  · cases j with
    | zero => exact .inr (hJ.zero ▸ .nil _)
    | succ j =>
      obtain ⟨⟨hf, hIn⟩, hx⟩ := hJ.head
      refine .inl (h.interior_not_result hx hf ?_)
      rcases hIn with hIn | ⟨hc, hi⟩
      · exact .inl hIn
      · exact .inr ⟨hc, by omega⟩
  · exact .inr hP

/-- **A lowered synthetic load prefix is a forced run (rd30).** In a register-view block whose body
from `q0`'s PC on starts with the decoded `L`, a run of `L` from `q0` is a forced run through
synthetic loads (`forcedAt_load`): each load writes a virtual register (`LoadsWellFormed`), so it is choice-free
(`choiceFree_load`) and is the state's only step (`ChoiceFree.det`). -/
theorem ExecSyntheticLoads.forcedRun {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    (wf' : rv.metaView.LayoutsWF) {base : Nat} {rho : Rho language.operands.Ty lang.literal} :
    ∀ {L : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {seen : List Nat}
      {q0 q2 : MemoryRegisters language profile} {body : List (MemoryViewOp lang)} {blk : MemoryBlock lang},
      ExecSyntheticLoads rv base L q0 q2 →
      LoadsWellFormed mem rv q0.frame base rho L seen →
      (∀ s : MemoryRegisters language profile, s.frame = q0.frame → s.block = q0.block →
        rv.bodyAt s.frame s.block = some body ∧ rv.metaView.blockAt s = some blk) →
      body.drop q0.instruction = L.map (decodeRegOp base) ++ body.drop (q0.instruction + L.length) →
      q0.resourceExhausted = false → rv.metaView.StateWF q0 → ResidentHandles rv.metaView q0 →
      rv.ForcedRun (fun s => rv.forcedAt s = true) L.length q0 q2 := by
  intro L seen q0 q2 body blk h hW hAt hDrop hEx hWF rh
  induction h generalizing seen body blk with
  | nil => exact .refl _
  | @load site mode ty dst src rest q0 q1 q2 hStep _ ih =>
    obtain ⟨hF, hB, hI, hE⟩ := opStep_load_ctx hStep
    obtain ⟨hBody, hBlk⟩ := hAt q0 rfl rfl
    have hOp : body[q0.instruction]? =
        some (.synthetic site (.load mode (BIR.register base dst) ⟨src, .materialized⟩)) := by
      have h1 := congrArg List.head? hDrop
      rw [List.head?_drop] at h1
      simpa [decodeRegOp] using h1
    have hDrop' : body.drop q1.instruction =
        rest.map (decodeRegOp base) ++ body.drop (q1.instruction + rest.length) := by
      rw [hI]
      have h1 := congrArg List.tail hDrop
      rw [List.tail_drop] at h1
      simpa [Nat.add_assoc, Nat.add_comm 1] using h1
    obtain ⟨-, hV, -, -, -, hRest⟩ := hW
    have hS1 : rv.Step q0 q1 := rv.step_op hBody hBlk hOp hEx (hE.trans hEx) hStep
    have hCF : rv.ChoiceFree q0 := SpikeRegView.choiceFree_load hBody hOp hV
    refine .step (SpikeRegView.forcedAt_load hBody hOp) hS1
      (fun n hn => hCF.det wf' hWF.core rh (fun e he => Memory.StateWF.matSized hWF e he) hn hS1) ?_
    exact ih (by rw [hF]; exact hRest) (fun s hs hb => hAt s (hs.trans hF) (hb.trans hB)) hDrop'
      (hE.trans hEx) (SpikeRegView.stateWF_load (materialized_whole src) hWF hStep)
      (SpikeRegView.residentHandles_load rh hStep)

/-- **The interior of a split edge is forced** (`SpikeSSA.Forced`): `S`'s loads, `S`'s capture
jump and `C`'s register jump. -/
theorem EdgeRenaming.interior_forced {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM) {q : MemoryRegisters language profile} (hI : EdgeInterior fn S C loads.length q) :
    ssa.Forced q := by
  obtain ⟨hF, ⟨hS, hle⟩ | ⟨hC, hi⟩⟩ := hI
  · have hB : ssa.regView.bodyAt q.frame q.block = some (loads.map (decodeRegOp base)) := by
      rw [hF, hS]; exact h.bodyS
    rcases Nat.lt_or_ge q.instruction loads.length with hlt | hge
    · obtain ⟨l, hl⟩ : ∃ l, loads[q.instruction]? = some l := ⟨_, List.getElem?_eq_getElem hlt⟩
      obtain ⟨site, mode, ty, dst, src, rfl⟩ := (h.argsRename.matLoads _ (List.mem_of_getElem? hl)).shape
      exact SpikeRegView.forcedAt_load hB (by rw [List.getElem?_map, hl]; rfl)
    · exact SpikeRegView.forcedAt_end hB (by rw [List.length_map]; omega) (h.blockAt_S hF hS) (.inl ⟨_, h.endS⟩)
  · obtain ⟨site, hBodyC⟩ := h.bodyC
    have hB : ssa.regView.bodyAt q.frame q.block = some (captureBody (lang := lang) base site slots0) := by
      rw [hF, hC]; exact hBodyC
    have hK : ssa.regView.metaView.blockAt q = some blkC := by
      have := (blockAt_with h.blockOfC) q hF; rw [← hC] at this; exact this
    exact SpikeRegView.forcedAt_end hB (by rw [hi]; rfl) hK (.inl ⟨_, h.endC⟩)

/-- **The edge's whole prefix is forced (rd30).** From the register-view state `q'` at the source
block's lowered end, whose one step `hStep` enters `S` by an argument-free transfer from `qA` (`q'`
itself for a jump, the state after the test read for a branch), the run through `S`'s loads and
jump to `C`'s transfer state `qC` is a forced run of `loads.length + 2` steps
(`EdgeRenaming.prefix_forcedRun` after the forced entry step). -/
theorem EdgeRenaming.entry_forcedRun {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem ssa.regView base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM) (hFm : ssa.Formed)
    (hLW : LoadsWellFormed mem ssa.regView fn base rhoEnd loads [])
    (wf' : ssa.regView.metaView.LayoutsWF) {q' qA qS qC : MemoryRegisters language profile}
    (hWFA : ssa.regView.metaView.StateWF qA) (rhS : ResidentHandles ssa.regView.metaView qS)
    (hF : qS.frame = fn) (hXA : qA.resourceExhausted = false)
    (hEnter : ssa.regView.metaView.Transfer ⟨S, []⟩ qA qS false)
    (hQ' : ssa.Forced q') (hStep : ssa.regView.Step q' qS) (hU : ∀ n, ssa.regView.Step q' n → n = qS)
    (hP : EdgePrefix ssa.regView base loads C (edgeCapArgs (lang := lang) base sArgs ks0) qS qC) :
    ssa.regView.ForcedRun ssa.Forced (loads.length + 2) q' qC := by
  have hEq := transfer_nil_eq hEnter
  subst hEq
  exact .step hQ' hStep hU
    ((h.prefix_forcedRun hFm hLW wf' hF rfl rfl hXA hWFA.congr rhS hP).mono fun _ hs => h.interior_forced hs)

/-- **The backward jump step from source safety (rd23 Q1), as a `LiftStep`.** The plan is
`⟨.matched, readsMatCount mReads + 2, 1⟩`. At the end of a source block that jumps to `T`, related by
`ProgRel`, the register view runs the forced entry jump into `S`, the
clause's forced `EdgePrefix` into `C`, then `C`'s synthetic transfer at a choice `ch`. That step is
matched by one source step at `ch`: a normal target transfer by the source's normal jump, after
which the register jump is a one-step forced run to a state related by `ProgRel` at `T`'s entry
(`Landed.rel`); an exhausted one by the source's exhausted jump (`Landed.exhausted`). The source's step is not
assumed: source safety gives some step, whose argument reads fill the clause's slots. Each side's
checkpoint (`StateWF`, `ResidentHandles`) is its own reachable invariant. -/
theorem edge_target_step_safe {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {T : BlockId} {mReads : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hEnd : srcM.ending = .jump ⟨T, mReads⟩)
    (hDB : mem.DefinitelyBound) (hCert : CertBound mem q)
    (hVP : mem.VirtualParamsWF) (hPP : mem.PromotionPlacesWF language)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (wf : mem.LayoutsWF) (rh : ResidentHandles mem q)
    (rh' : ResidentHandles ssa.regView.metaView q')
    (hSafe : ∃ n₀, mem.Step q n₀) {plan : LiftPlan} (hPlan : mem.liftPlan q = some plan) :
    LiftStep P stk q q' plan := by
  have wf' := ssa.regView_layoutsWF P.header.layoutsEq wf
  have hRel := R.to_checkpoint hPR.1.1
  have hBlkAt : mem.blockAt q = some srcM := by rw [blockAt_eq_blockOf]; exact hBlk
  rw [Memory.liftPlan_term hBlkAt hPC, hEnd] at hPlan
  simp only [Memory.termPlan, Option.some.injEq] at hPlan
  subst hPlan
  obtain ⟨g, hg, -, -⟩ := blockOf_mem hBlk
  have hCompat : FrameCompat mem ssa q.frame (ssa.baseOf q.frame) := P.frameCompat hg
  -- source safety: the source's jump at some choice
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  obtain ⟨hRun, hCtl₀⟩ := Memory.StepWith.ctrl hBlk hPC hW₀
  obtain ⟨ex₀, p₀, hCtl, hN₀⟩ : ∃ ex₀ p₀, mem.ControlStepChoice c₀ q p₀ srcM.ending ex₀ ∧
      ((ex₀ = false ∧ p₀ = n₀ ∧ n₀.resourceExhausted = false) ∨
        (ex₀ = true ∧ n₀ = {q with resourceExhausted := true})) := by
    rcases hCtl₀ with ⟨hN, h⟩ | ⟨hN, p, h⟩
    · exact ⟨false, n₀, h, .inl ⟨rfl, rfl, hN⟩⟩
    · exact ⟨true, p, h, .inr ⟨rfl, hN⟩⟩
  rw [hEnd] at hCtl
  obtain ⟨hAns₀, hTW₀⟩ := hCtl
  -- the jump's clause
  obtain ⟨-, hPt⟩ := hPR.1
  obtain ⟨bodyB, blkB, hBodyB, hPCB, hBlkB, hTerm⟩ := hPt.at_end hBlk hPC
  rw [hEnd] at hTerm
  obtain ⟨S, hEndB, C, tys, mArgs, loads, sArgs, rho1, slots0, ps, ks0, blkS, blkC, blkT, blkM, hMap, hReads,
    h⟩ := hTerm
  subst hReads
  have hCls := edgeArgs_classAt hPP hBlk (.inl hEnd) rfl
  have hLW := h.loadsWellFormed hForm rfl hCls
  -- the source's argument reads fill the slots
  have hTr₀ : mem.Transfer ⟨T, mArgs.memoryReads⟩ q p₀ ex₀ := by
    obtain ⟨v, a, b, h1, h2, h3, h4⟩ := hTW₀
    exact ⟨v, a, b, h1, h2, h3, Memory.paramOutcome_iff.mpr ⟨_, h4⟩⟩
  obtain ⟨vals, qMid, hRead, hReady, hShape, hVals, hOK⟩ := h.fill_of_transfer rfl hVP hWF hTr₀
  generalize EdgeSlot.fill slots0 vals = slots at hShape hVals hOK
  -- the prefix half
  obtain ⟨ks, hKShape, hKBound, qS₁, qC₁, hEnter, hPre₁, hRel1, hWFC⟩ :=
    h.prefix_half hForm rfl hCompat hCls hPR.1.1 hWF hWF' hReady slots hShape hRead hVals
      (fun x t hI hC => CertBound.carried hDB hCert hBlkAt hEnd hPC hRead hI hC)
  -- the entry jump into `S` is forced
  have hF' : q'.frame = q.frame := hRel.frameEq
  have hEx' : q'.resourceExhausted = false := hRel.exhaustedEq.trans hRun
  have hBlkB' : ssa.regView.metaView.blockAt q' = some blkB := by
    have := hBlkB q' hF'; rwa [regs_with_block rfl] at this
  obtain ⟨hFS, -, -, hES⟩ := transfer_ctx hEnter
  have hStepS : ssa.regView.Step q' qS₁ :=
    ssa.regView.step_ctrl hBodyB hBlkB' hPCB hEx' (hES.trans hEx') (by rw [hEndB]; exact hEnter)
  have hCF : ssa.regView.ChoiceFree q' :=
    SpikeSSA.choiceFree_jump hForm hBodyB hBlkB' hPCB hEndB ((blockAt_with h.blockOfS) q' hF')
  -- the whole prefix, from `q'` to `C`'s transfer state, is forced
  have hPre := hPre₁
  have hFwd := h.entry_forcedRun hForm hLW wf' hWF' (SpikeRegView.residentHandles_step ⟨hWF'.core, rh'⟩ hStepS).2
    (hFS.trans hF') hEx' hEnter (SpikeRegView.forcedAt_end hBodyB hPCB hBlkB' (.inl ⟨_, hEndB⟩)) hStepS
    (fun n hn => hCF.det wf' hWF'.core rh' (Memory.StateWF.matSized hWF') hn hStepS) hPre
  rw [h.argsRename.loadCount] at hFwd
  have hRes : ssa.regView.hostedResult qC₁ = memHostedResult mem q := by
    rw [h.prefix_end_not_result (hFS.trans hF') (hES.trans hEx') hPre₁, memHostedResult_none_of_step hS₀]
  have rhC : ResidentHandles ssa.regView.metaView qC₁ :=
    hPre.resident (SpikeRegView.residentHandles_step ⟨hWF'.core, rh'⟩ hStepS).2
  have hCallC : qC₁.callers = q'.callers := hPre.callers.trans (Transfer.callers hEnter)
  obtain ⟨qL, hL, hCap⟩ := hPre
  obtain ⟨hFC, hBC, hIC, -⟩ := transfer_ctx hCap
  have hFC' : qC₁.frame = q.frame := hFC.trans (hL.frame.trans (hFS.trans hF'))
  -- forward progress at `C`'s synthetic transfer, from the source's transfer
  refine .matched hFwd hRes (prog := fun _ _ => h.transfer_target_progress hForm P.header rfl hCompat hWF rhC
    slots hShape hRead hVals hOK ks hRel1 hWFC hFC' hBC hIC hRun hTr₀) fun ch qT hT => ?_
  generalize qC₁ = qC at hT hRel1 hWFC rhC hCallC hCap hFC hBC hIC hFC'
  -- `C`'s synthetic transfer
  obtain ⟨hAnsT, hReqT, hExT, hNormT⟩ :=
    h.transfer_target_step hForm P.header rfl hCompat hWF wf' rhC slots hShape hRead hVals hOK ks hKShape hKBound
      hRel1 hWFC hFC' hBC hIC ch hT
  -- the source's request at `q` is its transfer's
  have hReqS : ∀ rS, mem.StepRequest c₀.answer q rS →
      rS = mem.writeRequest { qMid with block := T, instruction := 0 } blkM.params := by
    rintro rS ⟨b, hb, hr⟩
    rw [hBlkAt] at hb; cases hb
    rw [hPC, List.getElem?_eq_none (Nat.le_refl _)] at hr
    obtain ⟨-, hr⟩ := hr
    rw [hEnd] at hr
    obtain ⟨v, a, b', h1, h2, rfl⟩ := hr
    rw [hRead] at h1
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj h1)
    rw [(blockAt_with h.blockOfM) q rfl] at h2; cases h2; rfl
  obtain ⟨hFlag, hExh⟩ := exhaustion_bridge wf wf' hWF.core rh hWFC.core rhC hW₀ hT
    (hAns₀.trans hAnsT.symm) fun rS rT hS' hT' => (hReqS rS hS').trans (hReqT rT hT').symm
  cases hq : qT.resourceExhausted
  · -- a normal target transfer: the source's normal jump at `ch`, then the forced register jump
    obtain ⟨n, n'', hTW, hNx, hFq, hStep, hForced, hR, hFN, hBN, hIN, hFn'', hBn'', hIn'', hCallers⟩ := hNormT hq
    have hTn : mem.Transfer ⟨T, mArgs.memoryReads⟩ q n false := by
      obtain ⟨v, a, b, h1, h2, h3, h4⟩ := hTW
      exact ⟨v, a, b, h1, h2, h3, Memory.paramOutcome_iff.mpr ⟨_, h4⟩⟩
    refine ⟨n, Memory.StepWith.of_normal hRun hNx ⟨srcM, hBlkAt, ?_⟩,
      .rel (rho' := (P.witnessOf q.frame).entryRho T) (stk' := stk) hq (.step hFq hStep hForced (.refl _)) ?_⟩
    · rw [hPC, List.getElem?_eq_none (Nat.le_refl _)]
      exact ⟨rfl, hAnsT, by rw [hEnd]; exact hTW⟩
    · refine ⟨⟨by rw [hFN]; exact hR, PointRel.of_edge P (blockAt_with h.blockOfM) hMap hFN hBN hIN hFn'' hBn'' hIn''⟩, ?_⟩
      exact CallersRel.of_callers_eq hPR.2 (Transfer.callers hTn) (hCallers.trans hCallC)
  · -- an exhausted target transfer: the source exhausts too, at the target's choice
    have hN₀x : n₀.resourceExhausted = true := hFlag.trans hq
    refine ⟨n₀, hExh hq, .exhausted ⟨hN₀x, hq, ?_⟩⟩
    rcases hN₀ with ⟨-, -, hx⟩ | ⟨-, rfl⟩
    · rw [hx] at hN₀x; cases hN₀x
    rw [hExT hq]
    show qC.effects = q.effects
    have e1 := hRel1.effectsEq
    have e2 := readOperands_effects hRead
    first | exact e1.trans e2 | exact e1.symm.trans e2

/-- **The backward branch step from source safety (rd23 Q1), as a `LiftStep`.** As
`edge_target_step_safe`, with the test read (the plan counts the arm the source's test selects): the source reads the test and takes the arm its value selects; the register view's
branch reads the renamed test, which agrees (`readValue_virtual_forward`), so its forced first step
enters the same arm's split block `S` (`choiceFree_branch`: both arms' split blocks have no
parameters). The arm's clause then gives the prefix, `C`'s transfer at the target's choice and the
forced register jump, from the state after the test read. -/
theorem branch_target_step_safe {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {test : MemoryRead language.operands.Ty lang.literal lang.bool}
    {yes no : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hEnd : srcM.ending = .branch test yes no)
    (hDB : mem.DefinitelyBound) (hCert : CertBound mem q)
    (hVP : mem.VirtualParamsWF) (hPP : mem.PromotionPlacesWF language)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    (wf : mem.LayoutsWF) (rh : ResidentHandles mem q)
    (rh' : ResidentHandles ssa.regView.metaView q')
    (hSafe : ∃ n₀, mem.Step q n₀) {plan : LiftPlan} (hPlan : mem.liftPlan q = some plan) :
    LiftStep P stk q q' plan := by
  have wf' := ssa.regView_layoutsWF P.header.layoutsEq wf
  have hRel := R.to_checkpoint hPR.1.1
  have hBlkAt : mem.blockAt q = some srcM := by rw [blockAt_eq_blockOf]; exact hBlk
  obtain ⟨g, hg, -, -⟩ := blockOf_mem hBlk
  have hCompat : FrameCompat mem ssa q.frame (ssa.baseOf q.frame) := P.frameCompat hg
  -- source safety: the source's branch at some choice
  obtain ⟨n₀, hS₀⟩ := hSafe
  obtain ⟨c₀, hW₀⟩ := Memory.step_iff_stepWith.mp hS₀
  obtain ⟨hRun, hCtl₀⟩ := Memory.StepWith.ctrl hBlk hPC hW₀
  obtain ⟨ex₀, p₀, hCtl, hN₀⟩ : ∃ ex₀ p₀, mem.ControlStepChoice c₀ q p₀ srcM.ending ex₀ ∧
      ((ex₀ = false ∧ p₀ = n₀ ∧ n₀.resourceExhausted = false) ∨
        (ex₀ = true ∧ n₀ = {q with resourceExhausted := true})) := by
    rcases hCtl₀ with ⟨hN, h⟩ | ⟨hN, p, h⟩
    · exact ⟨false, n₀, h, .inl ⟨rfl, rfl, hN⟩⟩
    · exact ⟨true, p, h, .inr ⟨rfl, hN⟩⟩
  rw [hEnd] at hCtl
  obtain ⟨hAns₀, v, afterRead, flag, hTest, hFlag, hTW₀⟩ := hCtl
  -- the renamed test and the taken arm's clause
  obtain ⟨-, hPt⟩ := hPR.1
  obtain ⟨bodyB, blkB, hBodyB, hPCB, hBlkB, hTerm⟩ := hPt.at_end hBlk hPC
  rw [hEnd] at hTerm
  obtain ⟨Ty, rYes⟩ := yes
  obtain ⟨Tn, rNo⟩ := no
  obtain ⟨sTest, rhoT, Sy, Sn, hTestRen, hEndB, hYes, hNo⟩ := hTerm
  obtain ⟨T, S, mReads, hClause, hArm, hArmS⟩ : ∃ T S mReads,
      EdgeClause mem ssa.regView (ssa.baseOf q.frame) q.frame (P.witnessOf q.frame)
        (armSite q.frame q.block ⟨Ty, rYes⟩ ⟨Tn, rNo⟩ flag) rhoT T mReads S ∧
      (if flag then (⟨Ty, rYes⟩ : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))) else ⟨Tn, rNo⟩) =
        ⟨T, mReads⟩ ∧
      (if flag then (⟨Sy, []⟩ : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))) else ⟨Sn, []⟩) =
        ⟨S, []⟩ := by
    cases flag
    · exact ⟨Tn, Sn, rNo, hNo, rfl, rfl⟩
    · exact ⟨Ty, Sy, rYes, hYes, rfl, rfl⟩
  have hClause' := hClause
  obtain ⟨C, tys, mArgs, loads, sArgs, rho1, slots0, ps, ks0, blkS, blkC, blkT, blkM, hMap, hReads, h⟩ :=
    hClause'
  have hCls := branchArm_classAt hPP hBlk hEnd (hReads ▸ hArm)
  have hLW := h.loadsWellFormed hForm rfl hCls
  rw [hArm] at hTW₀
  subst hReads
  have hPlanEq : plan = ⟨.matched, readsMatCount mArgs.memoryReads + 2, 1⟩ := by
    rw [Memory.liftPlan_term hBlkAt hPC, hEnd] at hPlan
    simp only [Memory.termPlan, hTest, hFlag, Option.map_some, Option.some.injEq] at hPlan
    rw [hArm] at hPlan; exact hPlan.symm
  subst hPlanEq
  -- the test read agrees
  have hTestReady : VirtualReadReady mem q test :=
    VirtualReadReady.of_readValue hTestRen.whole hTestRen.isVirtual_of_nil hTest
  obtain ⟨afterRead', hRV, hRelT⟩ := readValue_virtual_forward hForm hCompat hRel hWF hWF' hTestRen hTestReady hTest
  have hFA : afterRead.frame = q.frame := (readValue_frame_effects_inst hTest).1
  have hWFA := hWF.readValue (ReadRenames.whole hTestRen) hTest
  have hWFA' := hWF'.readValue (registerRead_whole (ssa.baseOf q.frame) sTest) hRV
  -- the source's argument reads fill the slots
  have hTr₀ : mem.Transfer ⟨T, mArgs.memoryReads⟩ afterRead p₀ ex₀ := by
    obtain ⟨v, a, b, h1, h2, h3, h4⟩ := hTW₀
    exact ⟨v, a, b, h1, h2, h3, Memory.paramOutcome_iff.mpr ⟨_, h4⟩⟩
  obtain ⟨vals, qMid, hRead, hReady, hShape, hVals, hOK⟩ := h.fill_of_transfer hFA hVP hWFA hTr₀
  generalize EdgeSlot.fill slots0 vals = slots at hShape hVals hOK
  -- the prefix half, from the states after the test reads
  obtain ⟨ks, hKShape, hKBound, qS₁, qC₁, hEnter, hPre₁, hRel1, hWFC⟩ :=
    h.prefix_half hForm hFA hCompat hCls (R.of_stateRel hRelT) hWFA hWFA' hReady slots hShape hRead hVals
      (fun x t hI hC => by
        have hRd : mem.readOperands (if flag then (⟨Ty, rYes⟩ : CFGEdge _) else ⟨Tn, rNo⟩).arguments afterRead =
            some (vals, qMid) := by rw [hArm]; exact hRead
        exact CertBound.carried_branch (flag := flag) hDB hCert hBlkAt hEnd hPC hTest hRd
          (by rw [hArm]; rw [← hFA]; exact hI) (hFA ▸ hC))
  -- the branch into `S` is forced
  have hF' : q'.frame = q.frame := hRel.frameEq
  have hEx' : q'.resourceExhausted = false := hRel.exhaustedEq.trans hRun
  have hBlkB' : ssa.regView.metaView.blockAt q' = some blkB := by
    have := hBlkB q' hF'; rwa [regs_with_block rfl] at this
  have hFA' : afterRead'.frame = q'.frame := (readValue_frame_effects_inst hRV).1
  obtain ⟨hFS, -, -, hES⟩ := transfer_ctx hEnter
  have hExA' : afterRead'.resourceExhausted = false :=
    (readValue_evStep (mem := ssa.regView.metaView) hRV).1.2.2.2.1.trans hEx'
  have hStepS : ssa.regView.Step q' qS₁ :=
    ssa.regView.step_ctrl hBodyB hBlkB' hPCB hEx' (hES.trans hExA')
      (by rw [hEndB]; exact ⟨v, afterRead', flag, hRV, hFlag, by rw [hArmS]; exact hEnter⟩)
  have hCF : ssa.regView.ChoiceFree q' :=
    SpikeSSA.choiceFree_branch hForm hBodyB hBlkB' hPCB hEndB
  -- the whole prefix, from `q'` to `C`'s transfer state, is forced
  have hPre := hPre₁
  have hFwd := h.entry_forcedRun hForm hLW wf' hWFA' (SpikeRegView.residentHandles_step ⟨hWF'.core, rh'⟩ hStepS).2
    (hFS.trans (hFA'.trans hF')) hExA' hEnter
    (SpikeRegView.forcedAt_end hBodyB hPCB hBlkB' (.inr ⟨_, _, _, hEndB⟩)) hStepS
    (fun n hn => hCF.det wf' hWF'.core rh' (Memory.StateWF.matSized hWF') hn hStepS) hPre
  rw [h.argsRename.loadCount] at hFwd
  have hRes : ssa.regView.hostedResult qC₁ = memHostedResult mem q := by
    rw [h.prefix_end_not_result (hFS.trans (hFA'.trans hF')) (hES.trans hExA') hPre₁,
      memHostedResult_none_of_step hS₀]
  have rhC : ResidentHandles ssa.regView.metaView qC₁ :=
    hPre.resident (SpikeRegView.residentHandles_step ⟨hWF'.core, rh'⟩ hStepS).2
  have hCallC : qC₁.callers = q'.callers :=
    hPre.callers.trans ((Transfer.callers hEnter).trans (readValue_callers hRV))
  obtain ⟨qL, hL, hCap⟩ := hPre
  obtain ⟨hFC, hBC, hIC, -⟩ := transfer_ctx hCap
  have hFC' : qC₁.frame = q.frame := hFC.trans (hL.frame.trans (hFS.trans (hFA'.trans hF')))
  -- forward progress at `C`'s synthetic transfer, from the source's transfer after the test read
  refine .matched hFwd hRes (prog := fun _ _ => h.transfer_target_progress hForm P.header hFA hCompat hWFA rhC
    slots hShape hRead hVals hOK ks hRel1 hWFC hFC' hBC hIC
    ((Memory.readValue_frame hTest).resourceExhausted.trans hRun) hTr₀) fun ch qT hT => ?_
  generalize qC₁ = qC at hT hRel1 hWFC rhC hCallC hCap hFC hBC hIC hFC'
  -- `C`'s synthetic transfer
  obtain ⟨hAnsT, hReqT, hExT, hNormT⟩ :=
    h.transfer_target_step hForm P.header hFA hCompat hWFA wf' rhC slots hShape hRead hVals hOK ks hKShape hKBound
      hRel1 hWFC hFC' hBC hIC ch hT
  -- the source's request at `q` is its taken arm's transfer's
  have hReqS : ∀ rS, mem.StepRequest c₀.answer q rS →
      rS = mem.writeRequest { qMid with block := T, instruction := 0 } blkM.params := by
    rintro rS ⟨b, hb, hr⟩
    rw [hBlkAt] at hb; cases hb
    rw [hPC, List.getElem?_eq_none (Nat.le_refl _)] at hr
    obtain ⟨-, hr⟩ := hr
    rw [hEnd] at hr
    obtain ⟨v', ar, fl, ht, hf, hr⟩ := hr
    rw [hTest] at ht
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj ht)
    rw [hFlag] at hf; cases hf
    rw [hArm] at hr
    obtain ⟨vs, a, b', h1, h2, rfl⟩ := hr
    rw [hRead] at h1
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj h1)
    rw [(blockAt_with h.blockOfM) afterRead hFA] at h2; cases h2; rfl
  obtain ⟨hFlagX, hExh⟩ := exhaustion_bridge wf wf' hWF.core rh hWFC.core rhC hW₀ hT
    (hAns₀.trans hAnsT.symm) fun rS rT hS' hT' => (hReqS rS hS').trans (hReqT rT hT').symm
  cases hq : qT.resourceExhausted
  · -- a normal target transfer: the source's normal branch at `ch`, then the forced register jump
    obtain ⟨n, n'', hTW, hNx, hFq, hStep, hForced, hR, hFN, hBN, hIN, hFn'', hBn'', hIn'', hCallers⟩ := hNormT hq
    have hTn : mem.Transfer ⟨T, mArgs.memoryReads⟩ afterRead n false := by
      obtain ⟨v, a, b, h1, h2, h3, h4⟩ := hTW
      exact ⟨v, a, b, h1, h2, h3, Memory.paramOutcome_iff.mpr ⟨_, h4⟩⟩
    refine ⟨n, Memory.StepWith.of_normal hRun hNx ⟨srcM, hBlkAt, ?_⟩,
      .rel (rho' := (P.witnessOf q.frame).entryRho T) (stk' := stk) hq (.step hFq hStep hForced (.refl _)) ?_⟩
    · rw [hPC, List.getElem?_eq_none (Nat.le_refl _)]
      exact ⟨rfl, hAnsT, by rw [hEnd]; exact ⟨v, afterRead, flag, hTest, hFlag, by rw [hArm]; exact hTW⟩⟩
    · refine ⟨⟨by rw [hFN]; exact hR, PointRel.of_edge P (blockAt_with h.blockOfM) hMap hFN hBN hIN hFn'' hBn'' hIn''⟩, ?_⟩
      exact CallersRel.of_callers_eq hPR.2 ((Transfer.callers hTn).trans (readValue_callers hTest))
        (hCallers.trans hCallC)
  · -- an exhausted target transfer: the source exhausts too, at the target's choice
    have hN₀x : n₀.resourceExhausted = true := hFlagX.trans hq
    refine ⟨n₀, hExh hq, .exhausted ⟨hN₀x, hq, ?_⟩⟩
    rcases hN₀ with ⟨-, -, hx⟩ | ⟨-, rfl⟩
    · rw [hx] at hN₀x; cases hN₀x
    rw [hExT hq]
    show qC.effects = q.effects
    have e1 := hRel1.effectsEq
    have e2 := (readOperands_effects hRead).trans (readValue_frame_effects_inst hTest).2.1
    first | exact e1.trans e2 | exact e1.symm.trans e2

end Concrete.Memory.SSARenamingSpike
