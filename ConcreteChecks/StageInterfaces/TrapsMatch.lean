import Concrete.Interfaces.Contracts

/-! Reading `BIR.TrapsMatch` at one SSA trap block, for controls that refuse a substituted
trap site through `BuildsBIR`'s trap clause. -/

open Concrete.Interfaces ConcreteSpec.Core

namespace StageInterfaceControls

variable {Ty : Type} {lang : LoweringLanguage Ty}

/-- A BIR block over the register carrier. -/
abbrev BIRBlockOf (lang : LoweringLanguage Ty) :=
  Block (Sigma (SSAValue Ty)) (SSAOp lang)
    (BIRTerm (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool))

/-- In a list with unique IDs, the first block with an ID is every block with that ID. -/
theorem birBlock_found_unique : ∀ {blocks : List (BIRBlockOf lang)} {id : BlockId}
    {other next : BIRBlockOf lang}, (blocks.map (·.id)).Nodup → other ∈ blocks →
    other.id = id → blocks.find? (·.id == id) = some next → other = next
  | [], _, _, _, _, member, _, _ => nomatch member
  | head :: rest, id, other, next, ids, member, otherId, found => by
    obtain ⟨fresh, ids⟩ := List.nodup_cons.mp ids
    rw [List.find?_cons] at found
    by_cases atHead : head.id = id
    · have hit : (head.id == id) = true := by simpa using atHead
      rw [hit] at found
      cases found
      rcases List.mem_cons.mp member with rfl | later
      · rfl
      · have mapped : other.id ∈ rest.map (·.id) := List.mem_map_of_mem later
        rw [otherId, ← atHead] at mapped
        exact (fresh mapped).elim
    · have miss : (head.id == id) = false := by simpa using atHead
      rw [miss] at found
      rcases List.mem_cons.mp member with rfl | later
      · exact (atHead otherId).elim
      · exact birBlock_found_unique ids later otherId found

/-- `TrapsMatch` read at one SSA trap block of a single-function BIR whose block IDs are
unique: the BIR block with that ID issues a slot whose site has the SSA trap's kind and origin. -/
theorem trapsMatch_site {p : Profile} {ssa : SSA lang p} {bir : BIR lang p}
    (traps : bir.TrapsMatch ssa) {fn : FnId × _} (fnMem : fn ∈ ssa.functions)
    {block : SSABlock lang} (blockMem : block ∈ fn.2.2.blocks.toList) {kind origin}
    (ending : block.ending = .trap kind origin) {locals graph}
    (functions : bir.functions = [(fn.1, locals, graph)])
    (ids : (graph.blocks.toList.map (·.id)).Nodup) {next : BIRBlockOf lang}
    (found : graph.blocks.toList.find? (·.id == block.id) = some next) {slot : TrapIndex}
    (issued : next.ending = BIRTerm.trap slot) :
    ∃ entry, bir.sites[slot.index]? = some entry ∧ entry.kind = kind ∧ entry.origin = origin := by
  obtain ⟨after, afterMem, _, other, otherMem, otherId, otherSlot, otherEnding, entry, site, kinds,
    origins⟩ := traps fn fnMem block blockMem kind origin ending
  rw [functions] at afterMem
  cases List.mem_singleton.mp afterMem
  have same : other = next := birBlock_found_unique ids otherMem otherId found
  subst same
  rw [issued] at otherEnding
  cases otherEnding
  exact ⟨entry, site, kinds, origins⟩

end StageInterfaceControls
