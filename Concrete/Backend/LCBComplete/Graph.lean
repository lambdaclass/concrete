import LeanCompilerBackend.Validate
import Concrete.Backend.LCBComplete.Form

/-!
# The control flow of a named body

Labels are distinct, every edge goes to a known block other than the entry, and a block that an edge
enters has that edge's source as its only predecessor.
-/

namespace Concrete.Backend.LCBComplete

open LeanCompilerBackend LeanCompilerBackend.Verified

theorem eraseDups_of_nodup {α : Type} [BEq α] [LawfulBEq α] : ∀ {xs : List α}, xs.Nodup → xs.eraseDups = xs
  | [], _ => by simp
  | x :: xs, distinct => by
    obtain ⟨fresh, rest⟩ := List.nodup_cons.mp distinct
    rw [List.eraseDups_cons, List.filter_eq_self.mpr fun y m => by
      simpa using fun same : y = x => fresh (same ▸ m), eraseDups_of_nodup rest]

theorem named_block {f : Source.Function} {j : Nat} {block : Block} :
    (named f).blocks[j]? = some block ↔ ∃ source, f.blocks[j]? = some source ∧ block = nameBlock j source := by
  simp only [named, Array.getElem?_mapIdx, Option.map_eq_some_iff]
  exact ⟨fun ⟨s, a, b⟩ => ⟨s, a, b.symm⟩, fun ⟨s, a, b⟩ => ⟨s, a, b.symm⟩⟩

theorem mem_named {f : Source.Function} {block : Block} (inBlocks : block ∈ (named f).blocks) :
    ∃ j source, f.blocks[j]? = some source ∧ block = nameBlock j source := by
  obtain ⟨j, at'⟩ := Array.mem_iff_getElem?.mp inBlocks
  exact ⟨j, named_block.mp at'⟩

/-- The labels in block order. -/
def labels (f : Source.Function) : List String := (List.range f.blocks.size).map blockName

theorem named_labels (f : Source.Function) : (named f).blocks.toList.map (·.label) = labels f := by
  apply List.ext_getElem?
  intro i
  by_cases inside : i < f.blocks.size
  · simp [named, labels, nameBlock, inside]
  · simp [named, labels, Nat.le_of_not_lt inside]

theorem labels_nodup (f : Source.Function) : (labels f).Nodup :=
  List.pairwise_map.mpr (List.nodup_range.imp fun ne same => ne (numbered_injective same))

theorem mem_labels {f : Source.Function} {j : Nat} : blockName j ∈ labels f ↔ j < f.blocks.size := by
  simp only [labels, List.mem_map, List.mem_range]
  exact ⟨fun ⟨_, inside, same⟩ => numbered_injective same ▸ inside, fun inside => ⟨j, inside, rfl⟩⟩

theorem nameTerminator_successors (terminator : Source.Terminator) :
    (nameTerminator terminator).successors = (successors terminator).map blockName := by
  cases terminator <;> rfl

theorem mem_successors {terminator : Source.Terminator} {j : Nat} :
    blockName j ∈ (nameTerminator terminator).successors ↔ j ∈ successors terminator := by
  rw [nameTerminator_successors, List.mem_map]
  exact ⟨fun ⟨_, m, same⟩ => numbered_injective same ▸ m, fun m => ⟨j, m, rfl⟩⟩

/-- Every edge enters a block after the entry. -/
theorem Body.target {f : Source.Function} (ok : Body f) {i target : Nat} {block : Source.Block}
    (at' : f.blocks[i]? = some block) (edge : target ∈ successors block.terminator) :
    0 < target ∧ target < f.blocks.size := by
  have : target ∈ f.blocks.toList.flatMap (successors ·.terminator) :=
    List.mem_flatMap.mpr ⟨block, by simpa using Array.mem_of_getElem? at', edge⟩
  rw [ok.edges, List.mem_range'_1] at this
  omega

/-- Two edges into one block leave the same block. -/
theorem Body.source_unique {f : Source.Function} (ok : Body f) {i j target : Nat} {first second : Source.Block}
    (atI : f.blocks[i]? = some first) (atJ : f.blocks[j]? = some second)
    (edgeI : target ∈ successors first.terminator) (edgeJ : target ∈ successors second.terminator) : i = j := by
  have distinct : (f.blocks.toList.flatMap (successors ·.terminator)).Nodup := ok.edges ▸ List.nodup_range'
  have apart := List.pairwise_iff_getElem.mp (List.pairwise_flatMap.mp distinct).2
  obtain ⟨hi, rfl⟩ := Array.getElem?_eq_some_iff.mp atI
  obtain ⟨hj, rfl⟩ := Array.getElem?_eq_some_iff.mp atJ
  rcases Nat.lt_trichotomy i j with lt | same | lt
  · exact absurd rfl (apart i j hi hj lt target edgeI target edgeJ)
  · exact same
  · exact absurd rfl (apart j i hj hi lt target edgeJ target edgeI)

private theorem filterMap_one {α β : Type} {g : α → Option β} {y : β} :
    ∀ {xs : List α} {p : Nat} {x : α}, xs[p]? = some x → g x = some y →
      (∀ i z, xs[i]? = some z → i ≠ p → g z = none) → xs.filterMap g = [y]
  | x :: xs, 0, _, at', here, other => by
    cases at'
    have rest : xs.filterMap g = [] := List.filterMap_eq_nil_iff.mpr fun z m => by
      obtain ⟨i, at'⟩ := List.mem_iff_getElem?.mp m
      exact other (i + 1) z at' (Nat.succ_ne_zero i)
    rw [List.filterMap_cons, here, rest]
  | x :: xs, p + 1, _, at', here, other => by
    rw [List.filterMap_cons, other 0 x rfl (Nat.succ_ne_zero p).symm]
    exact filterMap_one (p := p) at' here fun i z h ne => other (i + 1) z h (by omega)

/-- A block an edge enters has one predecessor, the edge's source. -/
theorem Body.predecessors {f : Source.Function} (ok : Body f) {p j : Nat} {pred : Source.Block}
    (at' : f.blocks[p]? = some pred) (edge : j ∈ successors pred.terminator) :
    (predecessorLookup (named f)).get (blockName j) = [blockName p] := by
  rw [predecessorLookup_eq_indexed, ← predecessorLookup_eq_indexed_spec]
  refine filterMap_one (p := p) (x := nameBlock p pred) ?_ ?_ ?_
  · simpa using named_block.mpr ⟨pred, at', rfl⟩
  · exact ite_eq_left (List.contains_iff_mem.mpr (mem_successors.mpr edge))
  · intro i block here other
    obtain ⟨source, there, rfl⟩ := (named_block (f := f)).mp (by simpa using here)
    exact ite_eq_right fun found =>
      other (ok.source_unique there at' (mem_successors.mp (List.contains_iff_mem.mp found)) edge)

end Concrete.Backend.LCBComplete
