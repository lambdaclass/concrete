import Concrete.Interfaces.Contracts
import Concrete.SealedEquations.Interfaces.Formation

/-! The roots of the all-block binding analysis cover the entire stored CFG. -/

namespace Concrete.Interfaces
open ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface

theorem GraphPath.join {α : Type} {ns : List α} {es avoid a b c}
    (p : GraphPath ns es avoid a b) (q : GraphPath ns es avoid b c) :
    GraphPath ns es avoid a c := by
  induction q with
  | refl => exact p
  | snoc _ edge node ok ih => exact .snoc ih edge node ok

theorem GraphPath.start_mem {α : Type} {ns : List α} {es avoid a b}
    (p : GraphPath ns es avoid a b) : a ∈ ns := by
  induction p with
  | refl h _ => exact h
  | snoc _ _ _ _ ih => exact ih

theorem GraphPath.end_mem {α : Type} {ns : List α} {es avoid a b}
    (p : GraphPath ns es avoid a b) : b ∈ ns := by
  cases p with
  | refl h _ => exact h
  | snoc _ _ h _ => exact h

private theorem lookup_tabulate {α β : Type} [DecidableEq α] (f : α → β)
    {a : α} {xs : List α} (h : a ∈ xs) :
    AList.lookup (xs.map fun x => (x, f x)) a = some (f a) := by
  induction xs with
  | nil => cases h
  | cons x xs ih =>
    by_cases eq : x = a
    · simp [AList.lookup, eq]
    · simpa [AList.lookup, eq] using ih ((List.mem_cons.mp h).resolve_left (Ne.symm eq))

/-- Entry is always a start. Outside its reach, starts are the least IDs of components
with no incoming path from another component. -/
theorem cfgBindingStarts_iff {nodes : List BlockId} {edges : List (BlockId × BlockId)}
    {entry b : BlockId} (hb : b ∈ nodes) :
    b ∈ cfgBindingStarts nodes edges entry ↔ b = entry ∨
      (¬ Reachable nodes edges entry b) ∧
      ∀ x ∈ nodes, Reachable nodes edges x b → Reachable nodes edges b x ∧ b.id ≤ x.id := by
  unfold cfgBindingStarts
  dsimp only
  have lookup := lookup_tabulate (fun id => reachGraph nodes edges none id) hb
  split
  next all =>
    have reaches := (mem_reachGraph_iff ..).mp (List.contains_iff_mem.mp (List.all_eq_true.mp all b hb))
    simp [Reachable, reaches]
  next =>
    simp only [List.mem_filter, hb, true_and, Bool.or_eq_true, beq_iff_eq, Bool.and_eq_true,
      Bool.not_eq_true', List.contains_eq_mem, decide_eq_false_iff_not, List.all_map,
      List.all_eq_true, Function.comp_apply, decide_eq_true_eq, lookup, Option.getD_some,
      mem_reachGraph_iff, Reachable]
    constructor
    · rintro (eq | ⟨no, all⟩)
      · exact Or.inl eq
      · exact Or.inr ⟨no, fun x hx path => (all x hx).resolve_left (fun n => n path)⟩
    · rintro (eq | ⟨no, all⟩)
      · exact Or.inl eq
      · refine Or.inr ⟨no, fun x hx => ?_⟩
        by_cases path : b ∈ reachGraph nodes edges none x
        · exact Or.inr (all x hx ((mem_reachGraph_iff ..).mp path))
        · exact Or.inl (fun p => path ((mem_reachGraph_iff ..).mpr p))

private def ancestors (nodes : List BlockId) (edges : List (BlockId × BlockId))
    (b : BlockId) : List BlockId :=
  nodes.filter fun x => (reachGraph nodes edges none x).contains b

private theorem filter_len_subset {α : Type} {xs : List α} {p q : α → Bool}
    (sub : ∀ x ∈ xs, p x → q x) : (xs.filter p).length ≤ (xs.filter q).length := by
  induction xs with
  | nil => exact Nat.le_refl _
  | cons x xs ih =>
    have le := ih (fun a h => sub a (.tail _ h))
    have imp := sub x (.head _)
    cases hp : p x <;> cases hq : q x <;> simp_all <;> omega

private theorem filter_len_strict {α : Type} {xs : List α} {p q : α → Bool}
    (sub : ∀ x ∈ xs, p x → q x) {x} (hx : x ∈ xs) (hp : p x = false) (hq : q x = true) :
    (xs.filter p).length < (xs.filter q).length := by
  induction xs with
  | nil => cases hx
  | cons y ys ih =>
    have tail := fun a ha => sub a (.tail y ha)
    rcases List.mem_cons.mp hx with rfl | mem
    · simpa [hp, hq] using Nat.lt_succ_of_le (filter_len_subset tail)
    · have lt := ih tail mem
      have imp := sub y (.head _)
      cases hp' : p y <;> cases hq' : q y <;> simp_all <;> omega

/-- Every stored block is reached from a selected start. Moving to a strict predecessor
component decreases its finite set of ancestors. Within a component the least ID wins. -/
theorem cfgBindingStarts_cover (nodes : List BlockId) (edges : List (BlockId × BlockId))
    (entry b : BlockId) (he : entry ∈ nodes) (hb : b ∈ nodes) :
    ∃ start ∈ cfgBindingStarts nodes edges entry, Reachable nodes edges start b := by
  by_cases fromEntry : b ∈ reachGraph nodes edges none entry
  · exact ⟨entry, (cfgBindingStarts_iff he).mpr (.inl rfl), (mem_reachGraph_iff ..).mp fromEntry⟩
  by_cases chosen : b ∈ cfgBindingStarts nodes edges entry
  · exact ⟨b, chosen, .refl hb nofun⟩
  have bad : ∃ x ∈ nodes, Reachable nodes edges x b ∧
      ¬ (Reachable nodes edges b x ∧ b.id ≤ x.id) := by
    let violates := fun x : BlockId => (reachGraph nodes edges none x).contains b &&
      !((reachGraph nodes edges none b).contains x && decide (b.id ≤ x.id))
    have spec (x) : violates x = true ↔ Reachable nodes edges x b ∧
        ¬ (Reachable nodes edges b x ∧ b.id ≤ x.id) := by
      simp only [violates, Bool.and_eq_true, Bool.not_eq_true', Bool.eq_false_iff, ne_eq,
        List.contains_iff_mem, decide_eq_true_eq, Reachable, mem_reachGraph_iff]
    cases found : nodes.any violates with
    | true =>
      obtain ⟨x, hx, failed⟩ := List.any_eq_true.mp found
      exact ⟨x, hx, (spec x).mp failed⟩
    | false =>
      apply False.elim (chosen ((cfgBindingStarts_iff hb).mpr (.inr ⟨
        fun p => fromEntry ((mem_reachGraph_iff ..).mpr p), ?_⟩)))
      intro x hx path
      have no := List.any_eq_false.mp found x hx
      by_cases back : x ∈ reachGraph nodes edges none b
      · have rev := (mem_reachGraph_iff ..).mp back
        refine ⟨rev, ?_⟩
        exact Nat.le_of_not_gt fun gt => no ((spec x).mpr ⟨path, fun h => Nat.not_le_of_gt gt h.2⟩)
      · exact False.elim (no ((spec x).mpr ⟨path, fun h => back ((mem_reachGraph_iff ..).mpr h.1)⟩))
  obtain ⟨x, hx, path, strict⟩ := bad
  have sub : ∀ a ∈ nodes, (reachGraph nodes edges none a).contains x = true →
      (reachGraph nodes edges none a).contains b = true := by
    intro a _ m
    exact List.contains_iff_mem.mpr ((mem_reachGraph_iff ..).mpr
      (((mem_reachGraph_iff ..).mp (List.contains_iff_mem.mp m)).join path))
  by_cases back : x ∈ reachGraph nodes edges none b
  · have le : (ancestors nodes edges x).length ≤ (ancestors nodes edges b).length := filter_len_subset sub
    have lt : x.id < b.id := by
      have no : ¬ b.id ≤ x.id := fun ge => strict ⟨(mem_reachGraph_iff ..).mp back, ge⟩
      omega
    obtain ⟨s, hs, p⟩ := cfgBindingStarts_cover nodes edges entry x he hx
    exact ⟨s, hs, p.join path⟩
  · have lt : (ancestors nodes edges x).length < (ancestors nodes edges b).length :=
      filter_len_strict sub hb (by simpa [List.contains_eq_mem] using back)
        (List.contains_iff_mem.mpr ((mem_reachGraph_iff ..).mpr (.refl hb nofun)))
    obtain ⟨s, hs, p⟩ := cfgBindingStarts_cover nodes edges entry x he hx
    exact ⟨s, hs, p.join path⟩
termination_by ((ancestors nodes edges b).length, b.id)
decreasing_by
  · by_cases eq : (ancestors nodes edges x).length = (ancestors nodes edges b).length
    · rw [eq]; exact Prod.Lex.right _ lt
    · exact Prod.Lex.left _ _ (by omega)
  · exact Prod.Lex.left _ _ lt

end Concrete.Interfaces
