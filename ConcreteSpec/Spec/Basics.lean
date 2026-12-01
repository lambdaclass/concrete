/-!
# Basics: numeric local identity, diagnostics and association lists

PROPOSED: not normative until the owner freezes Core (ROADMAP A2c). Part of `ConcreteSpec.Spec`;
see `ConcreteSpec/README.md`.

`Var` has its only home here. A local is identified only by its number.
Diagnostics tables belong to a particular elaborated program or function; no semantic definition
takes or refers to the diagnostics spelling table.

Every finite map in the specification (a context, an environment, a memory, a field list) is an
association list: a list of key–value pairs, read from the front. This module is the one
definition of the four operations on them; their lemmas are in `Proofs/Basics.lean`. No other
module defines its own lookup; a table of declarations, each carrying its own name (`findDecl`,
`Authority.Prog.find`), is searched with `List.find?`. `lookup`, `update` and `erase` take the
map first; `map` takes the function first, as `List.map` does. Call them qualified
(`AList.lookup Γ x`): on a plain `List` the dotted form would reach `List.erase` or `List.map`.
-/

namespace ConcreteSpec

/-- A local's fresh numeric identity. For example, `⟨7⟩` denotes local 7 regardless of
its spelling in the source; two different numbers denote different locals. -/
structure Var where
  /-- The identity number; for example, local `⟨7⟩` has number 7. -/
  id : Nat
  deriving DecidableEq

/-- Nominal identity text (Q9.2): a declaration, module component or opaque
identity token, never a local diagnostic spelling. No character, path, version
or normalization policy is imposed by this wrapper.
For example, `⟨"count"⟩ : Name` names a field. -/
structure Name where
  /-- The declaration spelling; for example, `(⟨"count"⟩ : Name).text = "count"`. -/
  text : String
  deriving DecidableEq

-- Keep diagnostic rendering identical to the previous String representation.
instance : Repr Name where
  reprPrec name prec := reprPrec name.text prec

/-- Numeric data rather than source spelling scalars. For example, `[1, 2] : Numbers`
can hold array elements, program text bytes or allocator generations; never identifier spellings. This alias changes no list operation. -/
abbrev Numbers := List Nat

end ConcreteSpec

namespace ConcreteSpec.Core
universe u

/-- Apply a postcondition to an optional successful result. Refusal has no result
on which to impose a postcondition; success must satisfy `P`.
This is proof vocabulary, not a claim that refusal is safe or normal completion
(docs/decisions.md#decided-2026-11-13-lifecycle-refusal). Own and future Grant
postconditions specialize this definition rather than owning copies. -/
def ResultSatisfies {α : Type u} (P : α → Prop) : Option α → Prop
  | none => True
  | some a => P a

instance {α : Type u} (P : α → Prop) [∀ a, Decidable (P a)] (r : Option α) :
    Decidable (ResultSatisfies P r) := by
  cases r <;> unfold ResultSatisfies <;> infer_instance

/-- A finite map as a list of key–value pairs. A key may occur more than once; the first entry
for a key is the one that counts. -/
abbrev AList (κ α : Type) := List (κ × α)

namespace AList

variable {κ α β : Type} [DecidableEq κ]

/-- The value of the first entry for `k`, if there is one. -/
def lookup : AList κ α → κ → Option α
  | [], _ => none
  | (k', a) :: l, k => if k' = k then some a else lookup l k

/-- Apply `f` to the value of the first entry for `k`. A map with no entry for `k` is unchanged. -/
def update : AList κ α → κ → (α → α) → AList κ α
  | [], _, _ => []
  | (k', a) :: l, k, f => if k' = k then (k', f a) :: l else (k', a) :: update l k f

/-- Remove every entry for `k`. -/
def erase : AList κ α → κ → AList κ α
  | [], _ => []
  | (k', a) :: l, k => if k' = k then erase l k else (k', a) :: erase l k

/-- Apply `f` to every value, keeping the keys. -/
def map (f : α → β) (l : AList κ α) : AList κ β := List.map (fun e => (e.1, f e.2)) l

/-! ### Examples -/

/-- The first entry for a key counts. -/
example : lookup [(1, 10), (2, 20), (1, 30)] 1 = some 10 := rfl

example : lookup [(1, 10), (2, 20)] 3 = none := rfl

/-- `update` changes the first entry only. -/
example : update [(1, 10), (2, 20), (1, 30)] 1 (· + 1) = [(1, 11), (2, 20), (1, 30)] := rfl

/-- `erase` removes every entry, so no older entry for the key shows through. -/
example : erase [(1, 10), (2, 20), (1, 30)] 1 = [(2, 20)] := rfl

example : map (· * 2) [(1, 10), (2, 20)] = [(1, 20), (2, 40)] := rfl

end AList

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms AList.erase.eq_def
#guard_msgs (drop info) in #print axioms AList.erase.eq_1
#guard_msgs (drop info) in #print axioms AList.lookup.eq_def
#guard_msgs (drop info) in #print axioms AList.lookup.eq_1
#guard_msgs (drop info) in #print axioms AList.update.eq_def
#guard_msgs (drop info) in #print axioms AList.update.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.AList.map.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Core.ResultSatisfies.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Name.text.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.instDecidableEqName.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.instDecidableEqName.decEq.eq_1
