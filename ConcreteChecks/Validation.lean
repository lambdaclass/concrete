import Concrete.Validation.Trie
import Concrete.Validation.Lockstep

namespace ConcreteChecks.Validation

open Concrete.Validation

private def checkPair (index left right : Nat) : Checker String Nat Unit :=
  Checker.guard "binding" index fun () => left == right

def checkLists (left right : List Nat) : Checker String Nat Unit :=
  forPairs "length" id checkPair 0 left right

example : (checkLists [3, 7] [3, 7]).run 5 = (.ok (), 5) := rfl
example : (checkLists [3, 7] [3, 7]).run 4 = (.outOfBudget, 5) := rfl
example : (checkLists [3, 7] [3, 8]).run 4 = (.reject "binding" 1, 4) := rfl
example : (checkLists [3, 7] [3, 8]).run 3 = (.outOfBudget, 4) := rfl
example : (checkLists [3] [3, 7]).run 3 = (.reject "length" 1, 3) := rfl

example : (checkLists [3, 7] [3]).run 3 = (.reject "length" 1, 3) := rfl

example : Aligned (fun _ (left right : Nat) => left = right) 0 [3, 7] [3, 7] :=
  forPairs_sound (check := checkPair) (lengthRule := "length") (lengthSite := id)
    (budget := 5) (fun index left right fuel ok => by
      unfold checkPair at ok
      exact beq_iff_eq.mp (Checker.guard_sound (test := fun () => left == right) ok)) rfl

private def collect (index : Nat) (state : List (Nat × Nat)) (value : Nat) :
    Checker String Nat (List (Nat × Nat)) :=
  .step fun () => if value == 0 then .reject "zero" index else .pure ((index, value) :: state)

example : (foldList collect 3 [] [7, 8]).run 5 = (.ok [(4, 8), (3, 7)], 5) := rfl
example : (foldList collect 3 [] [7, 0]).run 4 = (.reject "zero" 4, 4) := rfl
example : (foldList collect 3 [] [7, 0]).run 3 = (.outOfBudget, 4) := rfl

private def bindPairs (keys values : List Nat) : Checker String Nat (Trie Nat) :=
  foldPairs "length" id (fun _ state key value => .step fun () =>
    .pure (state.insert key value)) 0 .empty keys values

example : (match (bindPairs [4, 1, 4] [7, 8, 9]).run 7 with
  | (.ok table, used) => (table.lookup 4, table.lookup 1, used)
  | _ => (none, none, 0)) = (some 9, some 8, 7) := rfl
example : (bindPairs [4, 1, 4] [7, 8, 9]).run 6 = (.outOfBudget, 7) := rfl

set_option maxRecDepth 1024

private def table : Trie Nat :=
  Trie.ofAssoc [(0, 7), (4, 15), (1, 23), (2, 42), (4, 99), (18446744073709551616, 11)]

example : table.lookup 0 = some 7 := rfl
example : table.lookup 1 = some 23 := rfl
example : table.lookup 2 = some 42 := rfl
example : table.lookup 4 = some 15 := rfl
example : table.lookup 3 = none := rfl
example : table.lookup 18446744073709551616 = some 11 := rfl
example : (table.insert 4 77).lookup 4 = some 77 := rfl
example : (table.insert 4 77).lookup 1 = some 23 := rfl
example : (table.insert 4 77).lookup 18446744073709551616 = some 11 := rfl

end ConcreteChecks.Validation
