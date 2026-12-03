import Concrete.Memory.SSARenamingSteps
import ConcreteSpec.Proofs.Scalar

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

section Support

variable {slice : Slice} {profile : Profile}
variable {memory : Memory (sliceLoweringLanguage slice) profile} {occ : Occurrence}
variable {origin : Origin} {t : IntTy}
variable {dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t)}
variable {lhs rhs : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)}
variable {checks : List OperationCheck} {addresses : List (Sigma (MemoryPlace EarlyTy))}

/-- Specialize the registry preflight to a fetched residual plain add. -/
theorem residualSupportAt
    (supported : memory.SSAResidualChecksSupported = true)
    (fetched : memory.InstructionAt occ
      ⟨origin, .op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks addresses⟩)
    (residual : ∃ check ∈ checks, check.disposition = .residual) :
    addresses = [] ∧ ∀ check ∈ checks, check.disposition = .residual →
      check.discriminator = 0 ∧ check.trap = .overflow := by
  obtain ⟨locals, graph, block, idx, fnMem, blockMem, _, _, opAt⟩ := fetched
  unfold Memory.SSAResidualChecksSupported at supported
  dsimp only at supported
  have support := List.all_eq_true.mp
    (List.all_eq_true.mp (List.all_eq_true.mp supported _ fnMem) _ blockMem)
    _ (List.mem_of_getElem? opAt)
  dsimp only at support
  obtain ⟨active, member, disp⟩ := residual
  rw [Bool.or_eq_true] at support
  rcases support with discharged | checked
  · have absent := List.all_eq_true.mp discharged active member
    simp [disp] at absent
  · obtain ⟨shape, each⟩ := Bool.and_eq_true_iff.mp checked
    obtain ⟨shape, _⟩ := Bool.and_eq_true_iff.mp shape
    obtain ⟨_, noAddresses⟩ := Bool.and_eq_true_iff.mp shape
    refine ⟨List.isEmpty_iff.mp noAddresses, fun check member disp => ?_⟩
    have thisCheck := List.all_eq_true.mp each check member
    simpa [disp, Bool.and_eq_true, and_comm] using thisCheck

end Support

/-- Each active check on a supported residual addition is the width-specific
overflow test. Discharged checks can carry arbitrary metadata. -/
private theorem residual_firstTrap {slice : Slice} {checks : List OperationCheck}
    (supported : ∀ check ∈ checks, check.disposition = .residual →
      check.discriminator = 0 ∧ check.trap = .overflow)
    (residual : ∃ check ∈ checks, check.disposition = .residual)
    (t : IntTy) (x y : Int) :
    Memory.firstTrap (language := sliceLanguage slice) (.operator (.arithmetic (.plain .add)))
      [.scalar (.int t x), .scalar (.int t y)] checks =
      if checked t .add x y = .error .overflow then some .overflow else none := by
  unfold Memory.firstTrap
  generalize found : List.find? (fun check =>
    check.disposition == .residual && (sliceLanguage slice).checkTrap
      (.operator (.arithmetic (.plain .add))) check.discriminator
      [.scalar (.int t x), .scalar (.int t y)]) checks = selected
  cases selected with
  | none =>
    obtain ⟨check, member, disp⟩ := residual
    obtain ⟨disc, _⟩ := supported check member disp
    have absent := List.find?_eq_none.mp found check member
    rw [disc] at absent
    change ¬ (check.disposition == .residual &&
      ((t == t) && decide (checked t .add x y = .error .overflow))) = true at absent
    have noOverflow : checked t .add x y ≠ .error .overflow := by
      intro overflow
      simp [disp, overflow] at absent
    simp [noOverflow]
  | some check =>
    have member := List.mem_of_find?_eq_some found
    have active := List.find?_some found
    have disp : check.disposition = .residual :=
      eq_of_beq (Bool.and_eq_true_iff.mp active).1
    obtain ⟨disc, trap⟩ := supported check member disp
    have test := (Bool.and_eq_true_iff.mp active).2
    rw [disc] at test
    change ((t == t) && decide (checked t .add x y = .error .overflow)) = true at test
    have overflow : checked t .add x y = .error .overflow := by
      simpa using test
    simp [trap, overflow]

theorem residual_sum (t : IntTy) (x y : Int)
    (noOverflow : checked t .add x y ≠ .error .overflow) :
    plain t .add x y = .ok (wrapping t .add x y) := by
  have ok : ∃ r, checked t .add x y = .ok r := by
    change ∃ r, inRangeOr t (x + y) = .ok r
    unfold inRangeOr
    split
    · exact ⟨x + y, rfl⟩
    · exact (noOverflow (by simp [checked, inRangeOr, *])).elim
  obtain ⟨r, outcome⟩ := ok
  rw [wrapping_of_checked t .add x y r outcome]
  exact (plain_ok_iff t .add x y r).mpr outcome

section Execute

variable {slice : Slice} {profile : Profile}

/-- The true arm has exactly the source instruction's trap. The result
comparison at program level additionally uses the shared origin and project. -/
theorem residual_trap {memory : Memory (sliceLoweringLanguage slice) profile} {p afterReads : MemoryRegisters (sliceLanguage slice) profile}
    {t : IntTy} {dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t)}
    {lhs rhs : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)} {checks : List OperationCheck}
    {x y : Int} {occ : Occurrence} {origin : Origin}
    (read : memory.readArgs (.cons lhs (.cons rhs .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], afterReads))
    (supported : memory.SSAResidualChecksSupported = true)
    (fetched : memory.InstructionAt occ
      ⟨origin, .op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks []⟩)
    (residual : ∃ check ∈ checks, check.disposition = .residual)
    (overflow : checked t .add x y = .error .overflow) :
    memory.instructionTrap p
      (.op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks []) =
      some .overflow := by
  change (memory.readArgs (.cons lhs (.cons rhs .nil)) p).bind
    (fun r => Memory.firstTrap (.operator (.arithmetic (.plain .add))) r.1 checks) = _
  rw [read]
  simp [residual_firstTrap (residualSupportAt supported fetched residual).2 residual, overflow]

/-- The false arm commits exactly the wrapped sum. The reference continuation
carries it as a register argument and, for a materialized destination, writes
it via its initial assignment. -/
theorem residual_step {memory : Memory (sliceLoweringLanguage slice) profile} {p afterReads stored : MemoryRegisters (sliceLanguage slice) profile}
    {t : IntTy} {dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t)}
    {lhs rhs : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)} {checks : List OperationCheck}
    {x y : Int} {occ : Occurrence} {origin : Origin}
    (read : memory.readArgs (.cons lhs (.cons rhs .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], afterReads))
    (supported : memory.SSAResidualChecksSupported = true)
    (fetched : memory.InstructionAt occ
      ⟨origin, .op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks []⟩)
    (residual : ∃ check ∈ checks, check.disposition = .residual)
    (noOverflow : checked t .add x y ≠ .error .overflow)
    (unaddressed : (Memory.operationStore afterReads false).addressedValues = [])
    (writes : memory.Writes afterReads dst (.scalar (.int t (wrapping t .add x y))) stored) :
    memory.InstructionStep p stored.advance false
      (.op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks []) := by
  refine ⟨_, afterReads, [], .scalar (.int t (wrapping t .add x y)), [], _, stored, read, ?_, rfl, ?_, rfl, ?_, ?_⟩
  · simp [residual_firstTrap (residualSupportAt supported fetched residual).2 residual, noOverflow]
  · refine ⟨rfl, ?_, rfl, rfl⟩
    change (if t = t ∧ t = t ∧ t = t ∧ t = t then
      (plain t .add x y).map (CoreValue.scalar ∘ CVal.int t) else .stuck) = _
    simp [residual_sum t x y noOverflow, Res.map, Res.bind]
  · simpa only [Memory.prepareAddresses_nil, Memory.applyOperation_id unaddressed, Bool.or_self,
      Bool.false_eq_true, ite_false] using writes
  · exact (congrArg (fun effects => { stored.advance with effects }) (List.append_nil stored.effects)).symm

end Execute

end Concrete.Memory.SSARenaming
