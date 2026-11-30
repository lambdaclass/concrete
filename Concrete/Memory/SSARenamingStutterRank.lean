import Concrete.Memory.SSARenamingLifetimeProg
import Concrete.Memory.SSARenamingBindAssignProg

/-!
# The source-only stutters are bounded (IR1 spike, unsealed; C3(c))

The backward steps at `ProgRel` let the source step while the target stays put (a zero stutter)
only at an instruction the register view drops: a virtual `.bind`/`.assign` whose read has no load
(`bindAssign_virtual_prog_target_step_safe` with `k = 0`) and a virtual `beginLifetime`/
`endLifetime` (`begin_prog_target_step_safe`, `end_prog_target_step_safe`). Each such step is a
normal step of a straight-line instruction: it keeps the frame and block and advances the
instruction. So the instructions left in the running source block (`stutterRank`) strictly
decrease along consecutive zero stutters, and a terminator is never one (every terminator moves
the target: jump, branch, call, return).

- `stutterRank`: the instructions left in the running source block;
- `stutterRank_lt`: a step in the frame and block, one instruction on, decreases it;
- `stutterRank_step_lt`: so does every normal source step of a `.bind`/`.assign`/`beginLifetime`/
  `endLifetime`;
- `ProgRel.stutter_rank_lt`: in particular every zero stutter at `ProgRel` (the target `q'`
  related to both source states).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **The stutter measure**: the instructions left in the running source block (`0` outside a
block). -/
def stutterRank (mem : Memory lang profile) (q : MemoryRegisters language profile) : Nat :=
  match mem.blockAt q with
  | some b => b.body.length - q.instruction
  | none => 0

/-- A step that keeps the frame and block and advances past an instruction of the block decreases
the measure. -/
theorem stutterRank_lt {mem : Memory lang profile} {q n : MemoryRegisters language profile}
    {b : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hBlk : mem.blockAt q = some b) (hAt : b.body[q.instruction]? = some o)
    (hF : n.frame = q.frame) (hB : n.block = q.block) (hI : n.instruction = q.instruction + 1) :
    stutterRank mem n < stutterRank mem q := by
  have hBlkN : mem.blockAt n = some b := by
    rw [blockAt_eq_blockOf, hF, hB, ← blockAt_eq_blockOf]; exact hBlk
  have hLt : q.instruction < b.body.length := (List.getElem?_eq_some_iff.mp hAt).1
  unfold stutterRank
  rw [hBlkN, hBlk, hI]
  dsimp only
  omega

/-- The straight-line instructions the register view may drop: `.bind`, `.assign`,
`beginLifetime`, `endLifetime`. -/
def DroppableInst : MemoryInst lang → Prop
  | .bind .. => True
  | .assign .. => True
  | .beginLifetime _ => True
  | .endLifetime _ => True
  | _ => False

/-- **Every normal source step of a droppable instruction decreases the measure.** -/
theorem stutterRank_step_lt {mem : Memory lang profile} {c : StepChoice language}
    {q n : MemoryRegisters language profile} {b : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hBlk : mem.blockAt q = some b) (hAt : b.body[q.instruction]? = some o)
    (hD : DroppableInst o.instruction) (hS : mem.StepWith c q n) (hN : n.resourceExhausted = false) :
    stutterRank mem n < stutterRank mem q := by
  obtain ⟨-, ⟨-, hI⟩ | ⟨hq, -⟩⟩ := Memory.StepWith.inst hBlk hAt hS
  · obtain ⟨orig, inst⟩ := o
    have ctx : n.frame = q.frame ∧ n.block = q.block ∧ n.instruction = q.instruction + 1 := by
      cases inst with
      | bind dst src => obtain ⟨h1, h2, h3, -⟩ := InstructionStepChoice.bind_ctx hI; exact ⟨h1, h2, h3⟩
      | assign dst src => obtain ⟨h1, h2, h3, -⟩ := InstructionStepChoice.assign_ctx hI; exact ⟨h1, h2, h3⟩
      | beginLifetime x => obtain ⟨h1, h2, h3, -⟩ := InstructionStepChoice.begin_ctx hI; exact ⟨h1, h2, h3⟩
      | endLifetime x => obtain ⟨h1, h2, h3, -⟩ := InstructionStepChoice.end_ctx hI; exact ⟨h1, h2, h3⟩
      | _ => exact hD.elim
    exact stutterRank_lt hBlk hAt ctx.1 ctx.2.1 ctx.2.2
  · rw [hq] at hN; cases hN

/-- **A zero stutter at `ProgRel` decreases the measure**: a source step of a droppable instruction
from `q` to `n`, with the same target state `q'` related to both, is normal (both sides share the
target's exhaustion flag) and so decreases `stutterRank`. -/
theorem ProgRel.stutter_rank_lt {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {P : ProgramRenaming mem ssa} {rho rho' : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' n : MemoryRegisters language profile} {c : StepChoice language}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') (hPR' : ProgRel mem ssa P rho' [] [] stk n q')
    {b : MemoryBlock lang} {o : LocatedOp (MemoryInst lang)}
    (hBlk : mem.blockAt q = some b) (hAt : b.body[q.instruction]? = some o)
    (hD : DroppableInst o.instruction) (hS : mem.StepWith c q n) :
    stutterRank mem n < stutterRank mem q := by
  obtain ⟨hQX, -⟩ := Memory.StepWith.inst hBlk hAt hS
  have hN : n.resourceExhausted = false := by
    rw [← (R.to_checkpoint hPR'.1.1).exhaustedEq, (R.to_checkpoint hPR.1.1).exhaustedEq, hQX]
  exact stutterRank_step_lt hBlk hAt hD hS hN

end Concrete.Memory.SSARenamingSpike
