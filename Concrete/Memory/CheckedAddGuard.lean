import Concrete.Interfaces.Contracts

/-! The exact checked-add guard shape the registered Memory → SSA validator checks.

Before the 2026-12-04 reseal (R-0744 rulings) these definitions were part of the sealed
`ResidualAddsMatch`. They are now internal to the validator: `SSAStaticCheck` establishes
`ResidualAddsGuarded`, the renaming proof consumes `SSA.GuardAt` and
`SSAGraph.BlockGuardsAddWithOverflow`, and `ResidualAddsGuarded.residualAddsMatch` gives the
sealed contract. -/

namespace Concrete.Interfaces

open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- A specific SSA block `block` guards an `addWithOverflow` of width `t` at `origin`
producing distinct `(dst, flag)` from operands `(lhs, rhs)`, branching on `flag` to an
empty `.trap .overflow origin` block on `true` and supplying the wrapped value `.value dst`
along `no` to continuation block `contBlock` as parameter `contVal` on `false`. -/
def SSAGraph.BlockGuardsAddWithOverflow {Ty : Type} {lang : LoweringLanguage Ty}
    (graph : SSAGraph lang) (block : SSABlock lang)
    (t : IntTy) (origin : Origin)
    (dst : SSAValue Ty (lang.intTy t)) (flag : SSAValue Ty lang.bool)
    (lhs rhs : SSARead Ty lang.literal (lang.intTy t))
    (no : CFGEdge (Sigma (SSARead Ty lang.literal)))
    (contBlock : SSABlock lang) (contVal : SSAValue Ty (lang.intTy t)) : Prop :=
  dst.id ≠ flag.id ∧
  block.body.getLast? = some (.located origin (.addWithOverflow t (.reg dst) (.reg flag) lhs rhs)) ∧
  ∃ yes trapBlock,
    block.ending = .branch (.value flag) yes no ∧
    yes.arguments = [] ∧
    trapBlock ∈ graph.blocks.toList ∧ trapBlock.id = yes.target ∧
    trapBlock.params = [] ∧ trapBlock.body = [] ∧
    trapBlock.ending = .trap .overflow origin ∧
    contBlock ∈ graph.blocks.toList ∧ contBlock.id = no.target ∧
    contBlock.id ≠ trapBlock.id ∧
    no.arguments.map Sigma.fst = contBlock.params.map Sigma.fst ∧
    ∃ idx : Nat,
      no.arguments[idx]? = some (⟨lang.intTy t, .value dst⟩ : Sigma (SSARead Ty lang.literal)) ∧
      contBlock.params[idx]? = some (⟨lang.intTy t, contVal⟩ : Sigma (SSAValue Ty))

/-- The guard ending at occurrence `occ`: a located `addWithOverflow` as the last instruction
of its block, guarded by `SSAGraph.BlockGuardsAddWithOverflow`. -/
def SSA.GuardAt (ssa : SSA lang profile) (occ : Occurrence) (t : IntTy) (origin : Origin) : Prop :=
  ∃ locals graph block idx dst flag lhs rhs no next param,
    (occ.fn, locals, graph) ∈ ssa.functions ∧ block ∈ graph.blocks.toList ∧
    block.id = occ.block ∧ occ.slot = .instruction idx ∧ idx + 1 = block.body.length ∧
    block.body[idx]? = some (.located origin (.addWithOverflow t (.reg dst) (.reg flag) lhs rhs)) ∧
    graph.BlockGuardsAddWithOverflow block t origin dst flag lhs rhs no next param

/-- The validator's pairing: a residual Memory add pairs with an exact guard
(`SSA.GuardAt`); an existing overflow instruction pairs as in `CheckedAddPair`. -/
def GuardedAddPair (memory : Memory lang profile) (ssa : SSA lang profile)
    (source target : Occurrence) : Prop :=
  source.fn = target.fn ∧ ∃ origin t,
    (∃ inst, memory.InstructionAt source ⟨origin, inst⟩ ∧ inst.IsResidualPlainAdd t ∧
      ssa.GuardAt target t origin) ∨
    (∃ md mf ml mr dst flag lhs rhs,
      memory.InstructionAt source ⟨origin, .addWithOverflow t md mf ml mr⟩ ∧
      ssa.InstructionAt target (.located origin (.addWithOverflow t dst flag lhs rhs)) ∧
      dst.Disjoint flag)

/-- The validator's correspondence: `ResidualAddsMatch` with every residual add paired with
an exact guard. -/
def ResidualAddsGuarded (memory : Memory lang profile) (ssa : SSA lang profile) : Prop :=
  ∃ pairs : List (Occurrence × Occurrence),
    (pairs.map Prod.fst).Nodup ∧ (pairs.map Prod.snd).Nodup ∧
    (∀ pair ∈ pairs, GuardedAddPair memory ssa pair.1 pair.2 ∨ PlainAddPair memory ssa pair.1 pair.2) ∧
    (∀ occ op, memory.InstructionAt occ op → op.instruction.HasResidualAdd →
      ∃ dst, (occ, dst) ∈ pairs ∧ GuardedAddPair memory ssa occ dst) ∧
    (∀ occ origin t dst flag lhs rhs,
      ssa.InstructionAt occ (.located origin (.addWithOverflow t dst flag lhs rhs)) →
      ∃ src, (src, occ) ∈ pairs ∧ GuardedAddPair memory ssa src occ) ∧
    (∀ occ origin inst ty, ssa.InstructionAt occ (.located origin inst) → inst.IsPlainAddAt ty →
      ∃ src, (src, occ) ∈ pairs ∧ PlainAddPair memory ssa src occ)

/-- An exact guard is a checked addition at its stored position. -/
theorem SSA.GuardAt.instructionAt {ssa : SSA lang profile} {occ : Occurrence} {t : IntTy}
    {origin : Origin} (guard : ssa.GuardAt occ t origin) :
    ∃ dst flag lhs rhs,
      ssa.InstructionAt occ (.located origin (.addWithOverflow t dst flag lhs rhs)) ∧
      dst.Disjoint flag := by
  obtain ⟨locals, graph, block, idx, dst, flag, lhs, rhs, _, _, _, member, inGraph, id, slot, _,
    fetched, guards⟩ := guard
  exact ⟨.reg dst, .reg flag, lhs, rhs, ⟨locals, graph, block, idx, member, inGraph, id, slot, fetched⟩,
    guards.1⟩

/-- The validator's pairing gives the sealed pairing. -/
theorem GuardedAddPair.checkedAddPair {memory : Memory lang profile} {ssa : SSA lang profile}
    {source target : Occurrence} (paired : GuardedAddPair memory ssa source target) :
    CheckedAddPair memory ssa source target := by
  obtain ⟨sameFn, origin, t, residual | existing⟩ := paired
  · obtain ⟨inst, atInst, plain, guard⟩ := residual
    exact ⟨sameFn, origin, t, .inl ⟨inst, atInst, plain⟩, guard.instructionAt⟩
  · obtain ⟨md, mf, ml, mr, dst, flag, lhs, rhs, atInst, atSSA, disjoint⟩ := existing
    exact ⟨sameFn, origin, t, .inr ⟨md, mf, ml, mr, atInst⟩, dst, flag, lhs, rhs, atSSA, disjoint⟩

/-- The validator's correspondence establishes the sealed `ResidualAddsMatch`, with the same
pairs. -/
theorem ResidualAddsGuarded.residualAddsMatch {memory : Memory lang profile}
    {ssa : SSA lang profile} (guarded : ResidualAddsGuarded memory ssa) :
    ResidualAddsMatch memory ssa := by
  obtain ⟨pairs, left, right, valid, residual, checked, plain⟩ := guarded
  refine ⟨pairs, left, right, ?_, ?_, ?_, plain⟩
  · intro pair member
    exact (valid pair member).imp GuardedAddPair.checkedAddPair id
  · intro occ op atOp hasResidual
    obtain ⟨dst, member, paired⟩ := residual occ op atOp hasResidual
    exact ⟨dst, member, paired.checkedAddPair⟩
  · intro occ origin t dst flag lhs rhs atOp
    obtain ⟨src, member, paired⟩ := checked occ origin t dst flag lhs rhs atOp
    exact ⟨src, member, paired.checkedAddPair⟩

end Concrete.Interfaces

-- Equation owners (ISS-0085) for the guard shape, restored here from the sealed definer.
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAGraph.BlockGuardsAddWithOverflow.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSA.GuardAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.GuardedAddPair.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.ResidualAddsGuarded.eq_1
