import Concrete.Memory.SSARenamingReady
import Concrete.Memory.SSARenamingChoice
import Concrete.Memory.SSARenamingChoiceSwap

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

end Concrete.Memory.SSARenamingSpike
