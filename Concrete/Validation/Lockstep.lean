import Concrete.Validation.Checker

namespace Concrete.Validation

variable {Rule Site α β : Type}

/-- The lists have equal length and corresponding elements satisfy the indexed relation. -/
inductive Aligned (rel : Nat → α → β → Prop) : Nat → List α → List β → Prop where
  | nil (index : Nat) : Aligned rel index [] []
  | cons {index : Nat} {a : α} {b : β} {as : List α} {bs : List β} :
    rel index a b → Aligned rel (index + 1) as bs → Aligned rel index (a :: as) (b :: bs)

/-- Check aligned lists in order. A step pays for inspecting the next pair of list constructors.
The element checker pays for its own work. On a length mismatch, report the first unpaired index. -/
def forPairs (lengthRule : Rule) (lengthSite : Nat → Site)
    (check : Nat → α → β → Checker Rule Site Unit) (index : Nat) :
    List α → List β → Checker Rule Site Unit
  | as, bs => .step fun () =>
    match as, bs with
    | [], [] => .pure ()
    | a :: as, b :: bs =>
      (check index a b).bind fun () => forPairs lengthRule lengthSite check (index + 1) as bs
    | _, _ => .reject lengthRule (lengthSite index)

/-- Success establishes complete pairwise coverage, using the caller's element soundness proof. -/
theorem forPairs_sound {lengthRule : Rule} {lengthSite : Nat → Site}
    {check : Nat → α → β → Checker Rule Site Unit} {rel : Nat → α → β → Prop}
    (sound : ∀ index a b fuel, (check index a b).Accepts fuel () → rel index a b)
    {index budget : Nat} {as : List α} {bs : List β}
    (ok : (forPairs lengthRule lengthSite check index as bs).Accepts budget ()) :
    Aligned rel index as bs := by
  induction as generalizing bs index budget with
  | nil =>
    cases budget with
    | zero => cases bs <;> simp [forPairs] at ok
    | succ budget =>
      cases bs with
      | nil => exact .nil index
      | cons b bs => simp [forPairs] at ok
  | cons a as ih =>
    cases budget with
    | zero => cases bs <;> simp [forPairs] at ok
    | succ budget =>
      cases bs with
      | nil => simp [forPairs] at ok
      | cons b bs =>
        simp only [forPairs, Checker.accepts_step_succ] at ok
        obtain ⟨⟨⟩, _, head, tail⟩ := Checker.accepts_bind ok
        exact .cons (sound index a b budget (congrArg Prod.fst head)) (ih tail)

end Concrete.Validation
