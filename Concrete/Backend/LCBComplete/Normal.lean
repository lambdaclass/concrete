import Concrete.Backend.LCBComplete.Tree
import Concrete.Backend.ValidateEmit

/-!
# Normalizing the graph of a slice-0 program only renumbers its blocks

The emitter drops unreachable blocks, adds an entry block when the entry has predecessors and splits
a branch with equal targets. On a `Tree` none of these applies (`normalizeGraph_tree`).
-/

namespace Concrete.Backend.LCBComplete

open ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces
open Concrete.Memory.Slice0Shape Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
open Concrete.Backend.EmitLCB Concrete.Backend.Runtime
open Concrete.Backend.ValidateEmit (mem_indexed_getElem? getElem?_indexed_mem nodup_of_mem_flatMap)

variable {slice : Slice}

/-- Block `⟨t⟩` is stored after the entry and the `t` blocks before it. -/
def normalEnding : BIRTerm (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))
    (SSARead EarlyTy (EarlyLowering slice).literal (EarlyLowering slice).bool) → NormTerm (EarlyLowering slice)
  | .ret value => .ret value
  | .trap slot => .trap slot
  | .jump edge => .jump (edge.target.id + 1) edge.arguments
  | .branch test yes no => .branch test (yes.target.id + 1) yes.arguments (no.target.id + 1) no.arguments

def normalBlock (block : BIRBlock (EarlyLowering slice)) : NormBlock (EarlyLowering slice) :=
  { sourceId := some block.id, params := block.params, body := block.body, term := normalEnding block.ending }

theorem indexed_mapM {ε α β : Type} {g : Nat × α → Except ε β} {h : α → β} {xs : List α}
    (each : ∀ i x, xs[i]? = some x → g (i, x) = .ok (h x)) : (indexed xs).mapM g = .ok (xs.map h) := by
  have from' : ∀ (xs : List α) n, (∀ i x, xs[i]? = some x → g (n + i, x) = .ok (h x)) →
      (indexedFrom n xs).mapM g = .ok (xs.map h) := by
    intro xs
    induction xs with
    | nil => exact fun _ _ => rfl
    | cons x xs ih =>
      intro n each
      rw [indexedFrom, List.mapM_cons, show g (n, x) = .ok (h x) from each 0 x rfl, ih (n + 1) fun i y at' => by
        rw [Nat.add_assoc, Nat.add_comm 1]; exact each (i + 1) y at']
      rfl
  exact from' xs 0 fun i x at' => by rw [Nat.zero_add]; exact each i x at'

namespace Tree

variable {graph : BIRGraph (EarlyLowering slice)} {n : Nat}

theorem id_zero (tree : Tree graph n) : ∃ block, graph.blocks.toList[0]? = some block ∧ block.id = graph.entry := by
  have := congrArg (·[0]?) tree.ids
  simp only [List.getElem?_map, List.getElem?_cons_zero, Option.map_eq_some_iff] at this
  obtain ⟨block, at', id⟩ := this
  exact ⟨block, at', id.trans tree.entry.symm⟩

/-- Block `⟨t⟩` is at index `t + 1`. -/
theorem id_succ (tree : Tree graph n) {t : Nat} (inside : t < n) :
    ∃ block, graph.blocks.toList[t + 1]? = some block ∧ block.id = ⟨t⟩ := by
  have := congrArg (·[t + 1]?) tree.ids
  simpa [inside] using this

theorem ids_nodup (tree : Tree graph n) : (graph.blocks.toList.map (·.id)).Nodup := by
  rw [tree.ids]
  refine List.nodup_cons.mpr ⟨by simp, ?_⟩
  exact List.pairwise_map.mpr (List.nodup_range.imp fun ne same => ne (congrArg BlockId.id same))

theorem length (tree : Tree graph n) : graph.blocks.toList.length = n + 1 := by
  simpa using congrArg List.length tree.ids

theorem target_lt (tree : Tree graph n) {block} (inBlocks : block ∈ graph.blocks.toList) {t : Nat}
    (goes : t ∈ targets block) : t < n :=
  List.mem_range.mp (tree.edges ▸ List.mem_flatMap_of_mem inBlocks goes)

/-- Every block is reachable: by induction, as its one predecessor is earlier. -/
theorem reachable (tree : Tree graph n) : ∀ (j : Nat) block, graph.blocks.toList[j]? = some block →
    block.id ∈ BIR.reachableBlocks graph := by
  intro j
  induction j using Nat.strongRecOn with
  | _ j ih =>
    intro block at'
    match j with
    | 0 =>
      obtain ⟨entry, here, id⟩ := tree.id_zero
      cases here.symm.trans at'
      exact id ▸ mem_reachableBlocks_entry (List.mem_of_getElem? at') id
    | t + 1 =>
      have inside : t < n := by
        have := (List.getElem?_eq_some_iff.mp at').1
        rw [tree.length] at this; omega
      obtain ⟨target, here, id⟩ := tree.id_succ inside
      cases here.symm.trans at'
      obtain ⟨source, inBlocks, goes⟩ := List.mem_flatMap.mp (tree.edges ▸ List.mem_range.mpr inside : t ∈ _)
      obtain ⟨i, atI⟩ := List.mem_iff_getElem?.mp inBlocks
      obtain ⟨edge, inEdges, same⟩ := List.mem_map.mp goes
      have named : edge.target = ⟨t⟩ := congrArg BlockId.mk same
      have := mem_reachableBlocks_succ (ih i (Nat.lt_succ_of_le (tree.forward i _ atI t goes)) _ atI)
        inBlocks inEdges (List.mem_of_getElem? at') (id.trans named.symm)
      rwa [named, ← id] at this

theorem ordered (tree : Tree graph n) : orderedReachableBlocks graph = some graph.blocks.toList := by
  obtain ⟨entry, here, id⟩ := tree.id_zero
  have unique := tree.ids_nodup
  have reach := tree.reachable
  unfold orderedReachableBlocks
  generalize graph.blocks.toList = blocks at *
  cases blocks with
  | nil => cases here
  | cons head rest =>
    cases here
    rw [List.find?_cons_of_pos (by simpa using id)]
    dsimp only
    rw [List.filter_cons_of_neg (by simp [id]), List.filter_eq_self.mpr fun block inRest => ?_]
    obtain ⟨j, at'⟩ := List.mem_iff_getElem?.mp inRest
    have := reach (j + 1) block at'
    have other : block.id ≠ graph.entry := fun same =>
      (List.nodup_cons.mp unique).1 (List.mem_map.mpr ⟨block, inRest, same.trans id.symm⟩)
    simp [this, other]

theorem no_entry_edge (tree : Tree graph n) : hasIncomingEdge graph.blocks.toList graph.entry = false := by
  refine List.any_eq_false.mpr fun block inBlocks => ?_
  simp only [List.any_eq_true, not_exists, not_and]
  intro edge inEdges same
  have inside : edge.target.id < n := tree.target_lt inBlocks (List.mem_map_of_mem (f := (·.target.id)) inEdges)
  rw [show edge.target = graph.entry from eq_of_beq same, tree.entry] at inside
  exact Nat.lt_irrefl n inside

theorem index (tree : Tree graph n) {t : Nat} (inside : t < n) :
    AList.lookup (blockIndexTable 0 graph.blocks.toList) ⟨t⟩ = some (t + 1) := by
  obtain ⟨block, at', id⟩ := tree.id_succ inside
  refine AList.lookup_of_mem ?_ (List.mem_map.mpr ⟨(t + 1, block), getElem?_indexed_mem at', by simp [id]⟩)
  have keys : ∀ (blocks : List (BIRBlock (EarlyLowering slice))) k, ((indexedFrom k blocks).map fun p =>
      (p.2.id, 0 + p.1)).map Prod.fst = blocks.map (·.id) := by
    intro blocks
    induction blocks with
    | nil => exact fun _ => rfl
    | cons block blocks ih => intro k; simp only [indexedFrom, List.map_cons, ih]
  exact (keys _ 0) ▸ tree.ids_nodup

theorem no_splits (tree : Tree graph n) (indices : AList BlockId Nat) :
    collectSplitEdges 0 graph.blocks.toList indices = [] := by
  have go : ∀ (rows : List (Nat × BIRBlock (EarlyLowering slice))) next,
      (∀ row ∈ rows, (targets row.2).Nodup) →
      collectSplitEdges.go 0 graph.blocks.toList indices rows next [] = [] := by
    intro rows
    induction rows with
    | nil => exact fun _ _ => rfl
    | cons row rows ih =>
      intro next distinct
      obtain ⟨j, block⟩ := row
      have here := distinct _ (.head _)
      have rest := ih next fun row m => distinct row (.tail _ m)
      unfold collectSplitEdges.go
      split
      · rename_i test yes no ending
        have ne : (yes.target == no.target) = false := by
          refine beq_false_of_ne fun same => ?_
          simp only [targets, ending] at here
          exact (List.nodup_cons.mp here).1 (List.mem_singleton.mpr (congrArg BlockId.id same))
        simp only [ne, Bool.false_and, Bool.false_eq_true, ite_false]
        exact rest
      · exact rest
  refine go _ _ fun row inRows => ?_
  exact nodup_of_mem_flatMap (tree.edges ▸ List.nodup_range)
    (List.mem_of_getElem? (mem_indexed_getElem? inRows).2)

/-- **The normalized graph of a slice-0 program is its blocks in stored order.** -/
theorem normalizeGraph_tree (tree : Tree graph n) :
    normalizeGraph graph = .ok ⟨0, false, graph.blocks.toList.map normalBlock⟩ := by
  unfold normalizeGraph
  simp only [tree.ordered, tree.no_entry_edge, Bool.false_eq_true, ite_false, tree.no_splits]
  rw [indexed_mapM (h := normalBlock) fun i block at' => ?_]
  · obtain ⟨entry, here, -⟩ := tree.id_zero
    have none := tree.entryParams _ here
    generalize graph.blocks.toList = blocks at *
    cases blocks with
    | nil => cases here
    | cons head rest => cases here; simp [none, bind, Except.bind, pure, Except.pure]
  · have inside := fun t => tree.target_lt (List.mem_of_getElem? at') (t := t)
    obtain ⟨id, params, body, ending, origins⟩ := block
    cases ending with
    | ret | trap => rfl
    | jump edge =>
      have := tree.index (inside edge.target.id (.head _))
      simp only [normalizeBlock, normalizeTerm, this]
      rfl
    | branch test yes no =>
      have first := tree.index (inside yes.target.id (.head _))
      have second := tree.index (inside no.target.id (.tail _ (.head _)))
      simp only [normalizeBlock, normalizeTerm, first, second]
      rfl

end Tree

-- Equation lemmas realized here, for the modules that use them (ISS-0085).
#guard_msgs (drop info) in #print axioms Concrete.Backend.LCBComplete.normalBlock.eq_1

end Concrete.Backend.LCBComplete
