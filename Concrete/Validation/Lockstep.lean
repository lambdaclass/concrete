import Concrete.Validation.Checker

namespace Concrete.Validation

variable {Rule Site α β State : Type}

/-- The lists have equal length and corresponding elements satisfy the indexed relation. -/
inductive Aligned (rel : Nat → α → β → Prop) : Nat → List α → List β → Prop where
  | nil (index : Nat) : Aligned rel index [] []
  | cons {index : Nat} {a : α} {b : β} {as : List α} {bs : List β} :
    rel index a b → Aligned rel (index + 1) as bs → Aligned rel index (a :: as) (b :: bs)

/-- Thread state through a list in order. Each constructor inspection, including the final
empty list, costs one step. The element checker meters its own work. -/
def foldList (check : Nat → State → α → Checker Rule Site State) (index : Nat)
    (state : State) (items : List α) : Checker Rule Site State :=
  .step fun () =>
    match items with
    | [] => .pure state
    | item :: rest =>
      (check index state item).bind fun state => foldList check (index + 1) state rest
termination_by structural items

/-- Thread state through aligned lists in order. A step pays for inspecting the next pair of
constructors. The element checker meters its own work. A mismatch reports the first unpaired index. -/
def foldPairs (lengthRule : Rule) (lengthSite : Nat → Site)
    (check : Nat → State → α → β → Checker Rule Site State) (index : Nat)
    (state : State) : List α → List β → Checker Rule Site State
  | as, bs => .step fun () =>
    match as, bs with
    | [], [] => .pure state
    | a :: as, b :: bs =>
      (check index state a b).bind fun state =>
        foldPairs lengthRule lengthSite check (index + 1) state as bs
    | _, _ => .reject lengthRule (lengthSite index)

/-- Check aligned lists without carrying state. -/
def forPairs (lengthRule : Rule) (lengthSite : Nat → Site)
    (check : Nat → α → β → Checker Rule Site Unit) (index : Nat) :
    List α → List β → Checker Rule Site Unit :=
  foldPairs lengthRule lengthSite (fun index () => check index) index ()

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
    | zero => cases bs <;> simp [forPairs, foldPairs] at ok
    | succ budget =>
      cases bs with
      | nil => exact .nil index
      | cons b bs => simp [forPairs, foldPairs] at ok
  | cons a as ih =>
    cases budget with
    | zero => cases bs <;> simp [forPairs, foldPairs] at ok
    | succ budget =>
      cases bs with
      | nil => simp [forPairs, foldPairs] at ok
      | cons b bs =>
        simp only [forPairs, foldPairs, Checker.accepts_step_succ] at ok
        obtain ⟨⟨⟩, _, head, tail⟩ := Checker.accepts_bind ok
        exact .cons (sound index a b budget (congrArg Prod.fst head)) (ih tail)

end Concrete.Validation
