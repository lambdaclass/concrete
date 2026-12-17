import LeanCompilerBackend.Verified.Reachability
import Concrete.Backend.LCBComplete.Graph

/-!
# Every block of a named body is reachable

`count_named`: the package's reachability count, run for as many rounds as there are blocks, counts
every block. Each block but the entry has an earlier predecessor, so round `k` has reached the first
`k + 1` blocks.
-/

namespace Concrete.Backend.LCBComplete

open LeanCompilerBackend LeanCompilerBackend.Verified

private def add (seen : Array String) (targets : List String) : Array String :=
  targets.foldl (fun seen target => if seen.contains target then seen else seen.push target) seen

private theorem add_spec : ∀ (targets : List String) {seen : Array String}, seen.toList.Nodup →
    (add seen targets).toList.Nodup ∧ ∀ name, name ∈ add seen targets ↔ name ∈ seen ∨ name ∈ targets
  | [], _, distinct => ⟨distinct, fun _ => by simp [add]⟩
  | target :: targets, seen, distinct => by
    have step : add seen (target :: targets) =
        add (if seen.contains target then seen else seen.push target) targets := rfl
    by_cases known : target ∈ seen
    · rw [step, ite_eq_left (Array.contains_iff_mem.mpr known)]
      obtain ⟨still, all⟩ := add_spec targets distinct
      refine ⟨still, fun name => (all name).trans ?_⟩
      grind
    · rw [step, ite_eq_right (by simpa using known)]
      obtain ⟨still, all⟩ := add_spec targets (seen := seen.push target) (by
        rw [Array.toList_push, List.nodup_append]
        refine ⟨distinct, by simp, fun a inSeen b same => ?_⟩
        exact fun eq => known (by simpa [← List.mem_singleton.mp same, ← eq] using inSeen))
      refine ⟨still, fun name => (all name).trans ?_⟩
      simp [or_assoc]

/-- One round of the package's closure. -/
private def round (edges : List (String × List String)) (reached : Array String) : Array String :=
  edges.foldl (fun seen (source, targets) => if reached.contains source then add seen targets else seen) reached

private theorem round_spec (edges : List (String × List String)) {reached : Array String}
    (distinct : reached.toList.Nodup) : (round edges reached).toList.Nodup ∧
      ∀ name, name ∈ round edges reached ↔ name ∈ reached ∨ ∃ edge ∈ edges, edge.1 ∈ reached ∧ name ∈ edge.2 := by
  have go : ∀ (edges : List (String × List String)) {seen : Array String}, seen.toList.Nodup →
      let out := edges.foldl (fun seen (source, targets) =>
        if reached.contains source then add seen targets else seen) seen
      out.toList.Nodup ∧ ∀ name, name ∈ out ↔ name ∈ seen ∨ ∃ edge ∈ edges, edge.1 ∈ reached ∧ name ∈ edge.2 := by
    intro edges
    induction edges with
    | nil => exact fun distinct => ⟨distinct, fun _ => by simp⟩
    | cons edge edges ih =>
      intro seen distinct
      obtain ⟨source, targets⟩ := edge
      dsimp only [List.foldl_cons]
      by_cases known : source ∈ reached
      · rw [ite_eq_left (Array.contains_iff_mem.mpr known)]
        obtain ⟨more, all⟩ := add_spec targets distinct
        obtain ⟨still, rest⟩ := ih more
        refine ⟨still, fun name => (rest name).trans ?_⟩
        rw [all]
        simp [known, or_assoc]
      · rw [ite_eq_right (by simpa using known)]
        obtain ⟨still, rest⟩ := ih distinct
        refine ⟨still, fun name => (rest name).trans ?_⟩
        simp [known]
  exact go edges distinct

theorem count_named {f : Source.Function} (ok : Body f) :
    Reachability.count ((named f).blocks.toList.map fun block => (block.label, block.terminator.successors))
      (blockName 0) f.blocks.size = f.blocks.size := by
  rw [Reachability.count_eq_frontier, ← Reachability.count_eq_frontier_spec]
  let edges := (named f).blocks.toList.map fun block => (block.label, block.terminator.successors)
  change (Nat.repeat (round edges) f.blocks.size #[blockName 0]).size = _
  have within : ∀ edge ∈ edges, ∀ name ∈ edge.2, name ∈ labels f := by
    intro edge inEdges name target
    obtain ⟨block, inBlocks, rfl⟩ := List.mem_map.mp inEdges
    obtain ⟨j, source, at', rfl⟩ := mem_named (Array.mem_toList_iff.mp inBlocks)
    rw [show (nameBlock j source).terminator = nameTerminator source.terminator from rfl,
      nameTerminator_successors] at target
    obtain ⟨t, edge, rfl⟩ := List.mem_map.mp target
    exact mem_labels.mpr (ok.target at' edge).2
  have rounds : ∀ k, let reached := Nat.repeat (round edges) k #[blockName 0]
      reached.toList.Nodup ∧ (∀ name ∈ reached, name ∈ labels f) ∧
        ∀ i ≤ k, i < f.blocks.size → blockName i ∈ reached := by
    intro k
    induction k with
    | zero =>
      refine ⟨by simp [Nat.repeat], fun name m => ?_, fun i low _ => ?_⟩
      · rw [List.mem_singleton.mp (Array.mem_toList_iff.mpr m)]
        exact mem_labels.mpr ok.nonempty
      · rw [Nat.le_zero.mp low]; exact List.mem_toArray.mpr (.head _)
    | succ k ih =>
      obtain ⟨distinct, known, all⟩ := ih
      obtain ⟨still, mem⟩ := round_spec edges distinct
      refine ⟨still, fun name m => ?_, fun i low inside => (mem _).mpr ?_⟩
      · rcases (mem name).mp m with old | ⟨edge, inEdges, -, target⟩
        · exact known name old
        · exact within edge inEdges name target
      · by_cases old : i ≤ k
        · exact .inl (all i old inside)
        have target : i ∈ f.blocks.toList.flatMap (successors ·.terminator) := by
          rw [ok.edges, List.mem_range'_1]; omega
        obtain ⟨pred, inBlocks, edge⟩ := List.mem_flatMap.mp target
        obtain ⟨p, atP⟩ := Array.mem_iff_getElem?.mp (Array.mem_toList_iff.mp inBlocks)
        have before := ok.forward p pred atP i edge
        refine .inr ⟨_, List.mem_map_of_mem (Array.mem_toList_iff.mpr
          (Array.mem_of_getElem? (named_block.mpr ⟨pred, atP, rfl⟩))), all p (by omega) (by omega), ?_⟩
        exact mem_successors.mpr edge
  obtain ⟨distinct, known, all⟩ := rounds f.blocks.size
  have perm := (List.perm_ext_iff_of_nodup distinct (labels_nodup f)).mpr fun name =>
    ⟨fun m => known name (Array.mem_toList_iff.mp m), fun m => by
      obtain ⟨i, inside, rfl⟩ := List.mem_map.mp m
      have inside := List.mem_range.mp inside
      exact Array.mem_toList_iff.mpr (all i (Nat.le_of_lt inside) inside)⟩
  simpa [labels] using perm.length_eq

end Concrete.Backend.LCBComplete
