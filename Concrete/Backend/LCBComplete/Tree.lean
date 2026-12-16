import Concrete.Memory.Slice0Form
import Concrete.BIR.Build
import Concrete.Backend.EmitLCB

/-!
# The control flow of a slice-0 program is a forward tree

Register lowering numbers a block when it emits the branch that targets it. So in stored order the
blocks' targets are `0, 1, 2, …`: every block but the entry has one incoming edge, from an earlier
block. `Tree` states this for the built BIR graph, with what else the emitter reads of it;
`tree_of_built` derives it from the producer's derivation `Slice0Shape.Lowers`.
-/

namespace Concrete.Backend.LCBComplete

open ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces
open Concrete.Memory.Slice0Shape Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
open Concrete.Core.LowerMIR (byteTy)
open Concrete.Backend.EmitLCB (BIRBlock)

variable {slice : Slice}

/-- The blocks an SSA ending goes to. -/
def goals {Arg Cond : Type} : Terminator Arg Cond → List Nat
  | .jump edge => [edge.target.id]
  | .branch _ yes no => [yes.target.id, no.target.id]
  | _ => []

/-- A segment's targets are the blocks it adds, in order, and each is after the block that names it. -/
private theorem lowers_goals {all rows : List Row} {ret : Slice0.Atom} {env : Env slice} {nr nb : Nat}
    {seg : LoweredSegment slice} (trace : Lowers all ret rows env nr nb seg) :
    nb ≤ seg.nextBlock ∧
      goals seg.ending ++ seg.extraBlocks.flatMap (goals ·.ending) = List.range' nb (seg.nextBlock - nb) ∧
      ∀ b ∈ seg.extraBlocks, ∀ t ∈ goals b.ending, b.id.id < t := by
  induction trace with
  | ret => exact ⟨Nat.le_refl _, by simp [goals], nofun⟩
  | atom _ _ _ ih => exact ih
  | discharged _ _ _ _ ih => exact ih
  | @residual o x l r rest env nr nb left right seg _ _ _ _ ih =>
    obtain ⟨up, targets, forward⟩ := ih
    refine ⟨by change nb ≤ seg.nextBlock; omega, ?_, fun b m t inGoals => ?_⟩
    · change nb :: (nb + 1) :: (goals seg.ending ++ seg.extraBlocks.flatMap (goals ·.ending)) = _
      rw [targets, show seg.nextBlock - nb = seg.nextBlock - (nb + 2) + 1 + 1 by omega]
      rfl
    · rcases List.mem_cons.mp m with rfl | m
      · cases inGoals
      rcases List.mem_cons.mp m with rfl | m
      · have := List.mem_range'_1.mp (targets ▸ List.mem_append_left _ inGoals)
        change nb + 1 < t
        omega
      · exact forward b m t inGoals

def targets (block : BIRBlock (EarlyLowering slice)) : List Nat := block.ending.successors.map (·.target.id)

/-- The registers the ending of a block reads are in `regs`. -/
def EndingReads (regs : Regs) : BIRTerm (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))
    (SSARead EarlyTy (EarlyLowering slice).literal (EarlyLowering slice).bool) → Prop
  | .jump edge => edge.arguments = []
  | .branch test yes no => (∃ flag, test = .value ⟨flag⟩ ∧ (flag, boolTy) ∈ regs) ∧ yes.arguments = [] ∧
      ∀ arg ∈ no.arguments, ArgOk regs arg
  | .ret value => ∃ arg, value = some arg ∧ ArgOk regs arg
  | .trap _ => True

/-- What the emitter reads of the graph of a slice-0 program with `n` blocks after its entry. -/
structure Tree (graph : BIRGraph (EarlyLowering slice)) (n : Nat) : Prop where
  ids : graph.blocks.toList.map (·.id) = ⟨n⟩ :: (List.range n).map BlockId.mk
  entry : graph.entry = ⟨n⟩
  entryParams : ∀ block, graph.blocks.toList[0]? = some block → block.params = []
  edges : graph.blocks.toList.flatMap targets = List.range n
  forward : ∀ (j : Nat) block, graph.blocks.toList[j]? = some block → ∀ t ∈ targets block, j ≤ t
  defs : (graph.blocks.toList.flatMap fun block => block.params.map (·.2.id) ++ bodyIds block.body).Nodup
  code : ∀ block ∈ graph.blocks.toList, ∃ out, BodyOk (paramRegs block.params) block.body out ∧
    EndingReads out block.ending

/-- The graph the build makes of a slice-0 program. -/
theorem tree_of_built {profile : Profile} {ssa : EarlySSA slice profile} {bir : BIR (EarlyLowering slice) profile}
    {all rows : List Row} {ret : Slice0.Atom} {origins : List Origin} {last : Origin} {seg : LoweredSegment slice}
    (trace : Lowers all ret rows Env.empty 0 1 seg) (ok : SegOk [] 0 1 origins seg)
    (functions : ssa.functions = ssaFunctions seg last) (built : BIR.Build.build ssa = .ok bir)
    {locals : LocalTypes EarlyTy} {graph : BIRGraph (EarlyLowering slice)}
    (member : (bir.entry, locals, graph) ∈ bir.functions) : Tree graph seg.nextBlock := by
  have restored := List.mem_map_of_mem (f := BIR.Build.restoreEntry bir.sites) member
  rw [(BIR.Build.build_restores built).1, functions] at restored
  have same := congrArg (fun e => e.2.2) (List.mem_singleton.mp restored)
  have entry : graph.entry = ⟨seg.nextBlock⟩ := congrArg CFG.entry same
  have blocks : graph.blocks.toList.map (BIR.Build.restoreBlock bir.sites) = ssaBlocks seg last := by
    have := congrArg (fun g => g.blocks.toList) same
    simpa [BIR.Build.restoreEntry, BIR.Build.restoreGraph, ssaBlocks] using this
  obtain ⟨up, edges, forward⟩ := lowers_goals trace
  have numbers : List.range seg.nextBlock = 0 :: List.range' 1 (seg.nextBlock - 1) := by
    rw [List.range_eq_range', show seg.nextBlock = seg.nextBlock - 1 + 1 by omega]
    rfl
  have goalsOf (block : BIRBlock (EarlyLowering slice)) : goals (BIR.Build.restoreBlock bir.sites block).ending = targets block := by
    obtain ⟨_, _, _, ending, _⟩ := block
    cases ending with
    | trap slot =>
      simp only [BIR.Build.restoreBlock, BIR.Build.restoreTerm, targets]
      split <;> rfl
    | _ => rfl
  have ids : graph.blocks.toList.map (·.id) = ⟨seg.nextBlock⟩ :: (List.range seg.nextBlock).map BlockId.mk := by
    have := congrArg (List.map (·.id)) blocks
    rw [List.map_map] at this
    refine Eq.trans (by rfl) (this.trans ?_)
    have extra := congrArg (List.map BlockId.mk) ok.ids
    rw [List.map_map] at extra
    change ⟨seg.nextBlock⟩ :: ⟨0⟩ :: seg.extraBlocks.map (BlockId.mk ∘ (·.id.id)) = _
    rw [extra, numbers]
    rfl
  refine ⟨ids, entry, fun block at' => ?_, ?_, fun j block at' t goes => ?_, ?_, fun block inBlocks => ?_⟩
  · have := congrArg (·[0]?) blocks
    simp only [List.getElem?_map, at'] at this
    exact congrArg (·.params) (Option.some.inj this)
  · have := congrArg (List.flatMap (goals ·.ending)) blocks
    rw [List.flatMap_map] at this
    simp only [goalsOf] at this
    refine this.trans ?_
    change 0 :: (goals seg.ending ++ seg.extraBlocks.flatMap (goals ·.ending)) = _
    rw [edges, numbers]
  · have here := congrArg (·[j]?) blocks
    simp only [List.getElem?_map, at', Option.map_some] at here
    rw [← goalsOf] at goes
    match j with
    | 0 => exact Nat.zero_le t
    | 1 =>
      rw [show BIR.Build.restoreBlock bir.sites block = _ from Option.some.inj here] at goes
      exact (List.mem_range'_1.mp (edges ▸ List.mem_append_left _ goes)).1
    | j + 2 =>
      have inExtra : seg.extraBlocks[j]? = some (BIR.Build.restoreBlock bir.sites block) := here.symm
      have number := congrArg (·[j]?) ok.ids
      simp only [List.getElem?_map, inExtra, Option.map_some] at number
      have := forward _ (List.mem_of_getElem? inExtra) t goes
      have := List.mem_range'_1.mp (List.mem_of_getElem? number.symm)
      have := (List.getElem?_eq_some_iff.mp number.symm).2
      simp only [List.getElem_range'] at this
      omega
  · have := congrArg (List.flatMap blockIds) blocks
    rw [List.flatMap_map] at this
    change graph.blocks.toList.flatMap _ = bodyIds seg.body ++ seg.extraBlocks.flatMap blockIds at this
    rw [ok.defs] at this
    exact (show List.flatMap _ _ = _ from this) ▸ List.nodup_range'
  · obtain ⟨-, out, body, ending⟩ := (functionOk_of_seg last ok).each _
      (blocks ▸ List.mem_map_of_mem (f := BIR.Build.restoreBlock bir.sites) inBlocks)
    refine ⟨out, body, ?_⟩
    obtain ⟨_, _, _, term, _⟩ := block
    cases term with
    | jump => cases ending; rfl
    | branch => cases ending with | branch flag _ _ args => exact ⟨⟨_, rfl, flag⟩, rfl, args⟩
    | ret => cases ending with | ret read => exact ⟨_, rfl, _, rfl, read⟩
    | trap => trivial

end Concrete.Backend.LCBComplete
