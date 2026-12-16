import Std.Data.HashSet

/-!
# Exhaustive Slice 0 programs: the hand-chosen families

A program is a list of token spellings. The rendering in `Program.text` separates
them with one space, or with a line break after `{` and `;`, so no two spellings
merge. The expected outcome is computed from these spellings by `Exhaustive.Expect`.

A case is a program and one of the two registered routes of slice 0: the checked route, which
`concrete build` runs, and the unchecked route (`Exhaustive.Unchecked`), which keeps a runtime
check at every addition instead of refusing a possible overflow, so its overflowing programs are
built and trap. The programs of this module are the union of four families, chosen by hand and
described by no theorem; the enumeration of the slice-0 grammar, with its theorem, is
`Exhaustive.Grammar`. The number of programs in the families is fixed by one bound,
`atoms`, the total number of expression leaves in a family-A program. Every family is enumerated
in a fixed order. A case id is the index in the concatenation of every program (A, G, S, T) on the
checked route, then every program on the unchecked route, so an id names the same case for the
same enumerator version and bound.

* **A, grammar.** `fn main() -> u8 {` then `k ≤ 2` bindings `let X: u8 = E;` with
  `X ∈ {a, b}`, then `return E;` and `}`. Every expression is a nonempty `+` tree
  over the leaves `0 1 42 127 128 254 255 256 a b`, in every bracketing, and the
  total leaf count across the program's expressions is at most `atoms`. A left
  operand is never parenthesized and a compound right operand always is. This
  family covers acceptance, the exit status, known overflow (`AdditionFits` on the checked
  route, the overflow trap and its site on the unchecked route),
  out-of-range literals (`LiteralTyped`), unused locals (`LocalsUsed`), unbound
  locals (`LocalBound`) and duplicate binders (`FreshLocal`).
* **G, grouping.** `fn main() -> u8 { return E; }` where `E` has one to three
  leaves over `0 128 255`, every bracketing, and every subset of its subtrees
  (leaves and the whole expression included) wrapped in one extra pair of
  parentheses.
* **S, surface defects.** Each program of family-A shape with at most one binding
  (named `a`), one or two leaves per expression and leaves over `1 255 a`, with one defect applied:
  the entry named `f`; a binder spelled `_`, `Option`, `alloc` or `main`; one
  literal spelled `1u8` or `0x1`; a `return 1;` or `let c: u8 = 1;` after the
  return; the return removed; one `+` spelled `*`.
* **T, token mutations.** Four base programs (`return 1;`, `return 1 + 1;`,
  `let a: u8 = 1; return a;`, `let a: u8 = 1; return a + 1;`), each with one
  token deleted, one alphabet token inserted at any position, or one token
  replaced by another alphabet token.

Each source text (`Program.text`) is enumerated once: a repeated text keeps its first occurrence
in the order A, G, S, T, and its family is that occurrence's. The families produce repeats: G's
66 programs without extra parentheses are A's once `atoms ≥ 3`; S and T each repeat texts among
their own programs (one defect or mutation applied to different bases or positions can give one
text); and some T mutations spell an S or an A program. At `atoms` 3 that leaves 16,395 of the
families' 17,057 programs, and at `atoms` 4 286,395 of 287,057.

Lexical failures (encoding, comments, string literals, unknown characters), other
layouts and backend resource limits are outside this space.

This space complements the seeded random corpus of `scripts/checks/compiler/diff_fuzz`,
which samples larger programs, layouts and lexical defects and predicts each class
with its own generator model rather than the specification.
-/

namespace Exhaustive

/-- One enumerated program. `family` is `A`, `G`, `S` or `T`, or `E` for a program of the grammar's
enumeration (`Grammar.Program.spelled`). -/
structure Program where
  family : Char
  tokens : Array String

/-- What `layout` writes before the spelling `next`, given the spelling before it. -/
def separator (prev : Option String) (next : String) : String :=
  match prev with
  | none => ""
  | some r"{" | some ";" => if next == "}" then "\n" else "\n    "
  | some _ => " "

/-- The spellings, each after its separator, and a final line break. -/
def layout (prev : Option String) : List String → String
  | [] => "\n"
  | t :: ts => separator prev t ++ (t ++ layout (some t) ts)

/-- The bytes given to the compiler. A line break follows `{` and `;`, and the
statements are indented by four spaces. Every other separator is one space. -/
def Program.text (p : Program) : String := layout none p.tokens.toList

/-- Literals of family A: the `u8` boundaries, an ordinary value and the first
value outside `u8`. -/
def literalsA : List String := ["0", "1", "42", "127", "128", "254", "255", "256"]

def namesA : List String := ["a", "b"]

/-- A `+` tree with `n ≥ 1` leaves, as a token list over the given leaves. -/
inductive Tree where
  | leaf (spelling : String)
  | add (left right : Tree)

def Tree.compound : Tree → Bool
  | .leaf _ => false
  | .add .. => true

/-- Left operands are bare (left associativity); a compound right operand is grouped. -/
def Tree.render : Tree → List String
  | .leaf s => [s]
  | .add l r =>
    l.render ++ ["+"] ++ (if r.compound then ["("] ++ r.render ++ [")"] else r.render)

/-- Every tree with exactly `n` leaves over `leaves`. -/
def trees (leaves : List String) : Nat → List Tree
  | 0 => []
  | 1 => leaves.map .leaf
  | n + 1 =>
    (List.range n).attach.flatMap fun ⟨i, h⟩ =>
      have : i < n := List.mem_range.mp h
      (trees leaves (i + 1)).flatMap fun l => (trees leaves (n - i)).map fun r => .add l r

/-- Every list of `k` positive leaf counts whose sum is at most `total`. -/
def compositions : Nat → Nat → List (List Nat)
  | 0, _ => [[]]
  | k + 1, total =>
    (List.range total).flatMap fun i =>
      (compositions k (total - (i + 1))).map fun rest => (i + 1) :: rest

def header : List String := ["fn", "main", "(", ")", "->", "u8", r"{"]

def binding (name : String) (rhs : List String) : List String :=
  ["let", name, ":", "u8", "="] ++ rhs ++ [";"]

def ret (rhs : List String) : List String := ["return"] ++ rhs ++ [";"]

/-- Family-A shaped programs over the given leaves: `bindings` bindings with names
from `names`, expressions of the given leaf counts. -/
def straight (names leaves : List String) (bindings : Nat) (counts : List Nat) :
    List (List String) :=
  let binders : List (List String) := (List.range bindings).foldl
    (fun acc _ => acc.flatMap fun bs => names.map fun n => bs ++ [n]) [[]]
  let exprs : List (List (List String)) := counts.foldl
    (fun acc n => acc.flatMap fun es => (trees leaves n).map fun t => es ++ [t.render]) [[]]
  binders.flatMap fun bs => exprs.filterMap fun es =>
    es.getLast?.map fun r => header ++ (bs.zip es).flatMap (fun (b, e) => binding b e) ++ ret r ++ ["}"]

def familyA (atoms : Nat) : List (List String) :=
  (List.range 3).flatMap fun k =>
    (compositions (k + 1) atoms).flatMap fun counts => straight namesA (literalsA ++ namesA) k counts

/-- Every way to wrap a subset of the subtrees of `t` in one extra pair of parentheses. -/
def groupings : Tree → List (List String)
  | .leaf s => [[s], ["(", s, ")"]]
  | .add l r =>
    let inner := (groupings l).flatMap fun gl => (groupings r).map fun gr =>
      gl ++ ["+"] ++ (if r.compound then ["("] ++ gr ++ [")"] else gr)
    inner.flatMap fun e => [e, ["("] ++ e ++ [")"]]

def familyG : List (List String) :=
  [1, 2, 3].flatMap fun n =>
    (trees ["0", "128", "255"] n).flatMap fun t =>
      (groupings t).map fun e => header ++ ret e ++ ["}"]

/-- Replace the `i`-th occurrence (counting from zero) of a token satisfying `p`. -/
def replaceNth (p : String → Bool) (by_ : String) (ts : List String) (i : Nat) : List String :=
  (ts.foldl (fun (acc, seen) t =>
    if p t then (acc ++ [if seen == i then by_ else t], seen + 1) else (acc ++ [t], seen))
    ([], 0)).1

def isLiteral (t : String) : Bool := !t.isEmpty && t.all Char.isDigit

/-- One defect applied to a base program, each defect at every applicable position. -/
def defects (base : List String) : List (List String) :=
  let lits := (base.filter isLiteral).length
  let pluses := (base.filter (· == "+")).length
  let lets := (base.filter (· == "let")).length
  let body := base.dropLast
  [replaceNth (· == "main") "f" base 0] ++
  ((List.range lets).flatMap fun i =>
    ["_", "Option", "alloc", "main"].map fun b =>
      -- The binder is the token after the `i`-th `let`.
      (base.foldl (fun (acc, seen, next) t =>
        if next then (acc ++ [b], seen, false)
        else if t == "let" then (acc ++ [t], seen + 1, seen == i)
        else (acc ++ [t], seen, false)) ([], 0, false)).1) ++
  ((List.range lits).flatMap fun i => ["1u8", "0x1"].map fun s => replaceNth isLiteral s base i) ++
  [body ++ ret ["1"] ++ ["}"], body ++ binding "c" ["1"] ++ ["}"]] ++
  [-- The return statement removed: everything from `return` to its `;`.
   (body.takeWhile (· != "return")) ++ ["}"]] ++
  ((List.range pluses).map fun i => replaceNth (· == "+") "*" base i)

def familyS : List (List String) :=
  let bases := (List.range 2).flatMap fun k =>
    ((compositions (k + 1) (2 * (k + 1))).filter (·.all (· ≤ 2))).flatMap fun counts =>
      straight ["a"] ["1", "255", "a"] k counts
  bases.flatMap defects

/-- Tokens inserted or substituted by family T. -/
def alphabetT : List String :=
  ["fn", "main", "(", ")", "->", "u8", r"{", "}", "let", ":", "=", ";", "return", "+",
   "a", "1", "f", "_", "Option", "1u8", "0x1", "*"]

def basesT : List (List String) :=
  [header ++ ret ["1"] ++ ["}"], header ++ ret ["1", "+", "1"] ++ ["}"],
   header ++ binding "a" ["1"] ++ ret ["a"] ++ ["}"],
   header ++ binding "a" ["1"] ++ ret ["a", "+", "1"] ++ ["}"]]

def mutations (base : List String) : List (List String) :=
  let n := base.length
  ((List.range n).map fun i => base.eraseIdx i) ++
  ((List.range (n + 1)).flatMap fun i => alphabetT.map fun t => base.take i ++ [t] ++ base.drop i) ++
  ((List.range n).flatMap fun i => (alphabetT.filter (· != base[i]!)).map fun t => base.set i t)

def familyT : List (List String) := basesT.flatMap mutations

/-- Every program for a bound, in the order A, G, S, T, each source text once: a text that a
family produces again, or that an earlier family already produced, is dropped, so it keeps the
family and position of its first occurrence. -/
def programs (atoms : Nat) : Array Program := Id.run do
  let mut seen : Std.HashSet String := {}
  let mut out := #[]
  for (family, ps) in [('A', familyA atoms), ('G', familyG), ('S', familyS), ('T', familyT)] do
    for ts in ps do
      let p : Program := ⟨family, ts.toArray⟩
      unless seen.contains p.text do
        seen := seen.insert p.text
        out := out.push p
  return out

/-- The two registered routes of slice 0. `concrete build` runs the checked one; the unchecked
one is built by `Exhaustive.Unchecked`. -/
inductive Route where
  | checked | unchecked
  deriving BEq, Repr

def Route.render : Route → String
  | .checked => "checked" | .unchecked => "unchecked"

/-- One case of the space: a program built on one route. -/
structure Case where
  route : Route
  program : Program

end Exhaustive

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh).
#guard_msgs (drop info) in #print axioms Exhaustive.Program.text.eq_1
#guard_msgs (drop info) in #print axioms Exhaustive.layout.eq_1
#guard_msgs (drop info) in #print axioms Exhaustive.layout.eq_def
