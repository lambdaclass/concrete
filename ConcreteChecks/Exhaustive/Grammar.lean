import ConcreteChecks.Exhaustive.Programs
import ConcreteSpec.StageInterface

/-!
# Enumerating the slice-0 grammar (ROADMAP R-0756)

`Alphabet.programs bound` lists the program trees of the slice-0 grammar with at most `bound`
tokens whose names and literals come from a finite alphabet. `GrammarText.lean` states what the list
is (`enumeration_correct`, for every bound and every alphabet that lists no name or literal twice, `Distinct`, and
whose names and literals the lexer reads back, `Readable`): the registered lexer and parser read each program's text
back as that program, every slice-0 source they accept within the bound and the alphabet is listed,
and nothing is listed twice. This module defines the trees and the list and proves membership
(`Alphabet.mem_programs`) and the absence of duplicates (`Alphabet.Distinct.programs`);
`GrammarDerives.lean` relates the trees to the grammar's derivations.

The harness (`Harness.lean`) imports this module and not the other two, so it runs, and `lake build`
of it succeeds, whether or not those proofs build; the default `lake build` checks all of them.

**Grammar.** The grammar is the one the compiler implements: the registered recognition catalog
(`StageGrammar.earlySharedGrammar`) at slice 0, which is equivalent to `Surface0.Derives`
(`earlyGrammar_slice0_equiv`):

```
Program   = fn IDENT ( ) -> u8 { Statement* }
Statement = let IDENT : u8 = Expr ;  |  return Expr ;
Expr      = Atom  |  Atom + Expr
Atom      = INTEGER (decimal, with an optional type suffix)  |  IDENT  |  ( Expr )
```

This is the reading the comparison record calls "existing" in its finding F2
(`ConcreteChecks/IndependentSpec/Compare.lean`), which is pending with the owner: the question there
is which slice's grammar decides between "malformed" and "not supported in this slice". Both
answers are about sources outside this grammar, so neither changes the list. Finding F6, also
pending, can change it: the catalog at slice 0 derives suffixed decimals, so the list holds them, and
the parser accepts them. Under the independent reading a suffixed literal is a slice-2 form that the
parser refuses; if the owner rules so, `1u8` leaves the alphabet.

**Size.** The size of a program is its number of tokens (`Program.size`, the length of
`Program.values`); whitespace and the end of the file are not tokens. The smallest program,
`fn f() -> u8 { }`, has 8.

**What is in the list.** A program is listed whatever the later stages do with it: the list holds
programs that are accepted, refused by the checker, and trapping. A token sequence the grammar does
not derive is not a program tree and is not listed (the families of `Programs.lean` sample those).
Layout, comments and other byte-level variation belong to R-0760.

**Representatives.** The grammar has infinitely many names and literals, so a finite list can only
hold representatives. The theorems are stated for any alphabet and say "over the alphabet" in their
hypotheses (`Alphabet.ProgramIn`); the list is never every program of the grammar up to the bound.
No theorem says that the compiler treats two names or two literals alike. The harness runs
`slice0Alphabet`, chosen as follows:

* entry names `main` and `f`: the entry rule accepts exactly `main`, so `f` stands for a refused name;
* local names `a` and `b`: a read of a bound name, a read of another name, and a second binding of a
  bound or of another name need two names. Reserved binders (`main`, `Option`, `alloc`, `_`) are in
  family S only;
* literals `0` and `1`: the identity of `+`, and the smallest step over a boundary;
* `127` and `128`: the largest and smallest bytes without and with the sign bit, so that a signed
  comparison or extension differs from an unsigned one;
* `255` and `256`: the largest `u8`, and the smallest literal outside it;
* `1u8`: a suffixed literal, which slice 0 refuses. The other seven suffixes are not represented.
-/

namespace Exhaustive.Grammar

open ConcreteSpec ConcreteSpec.StageInterface

/-- A one-token operand: a decimal literal with an optional type suffix, or a name. -/
inductive Leaf where
  | integer (value : Nat) (suffix : Option IntTy)
  | name (text : String)
  deriving DecidableEq, Repr

mutual
  /-- An operand: one token, or a parenthesized expression. -/
  inductive Atom where
    | leaf (leaf : Leaf)
    | group (inner : Expr)
  /-- A nonempty `+` sequence of operands, as written. -/
  inductive Expr where
    | atom (atom : Atom)
    | more (head : Atom) (tail : Expr)
end

/-- `let name: u8 = rhs;` or `return value;`. -/
inductive Statement where
  | bind (name : String) (rhs : Expr)
  | ret (value : Expr)

/-- `fn entry() -> u8 { body }`. -/
structure Program where
  entry : String
  body : List Statement

/-- The token of a keyword or of punctuation. -/
def fixed (kind : Terminal) (plain : kind.HasPayload = false := by rfl) : TokenValue := .fixed kind plain

def Leaf.value : Leaf → TokenValue
  | .integer n suffix => .integer n .decimal suffix
  | .name s => .name s

mutual
  def Atom.values : Atom → List TokenValue
    | .leaf l => [l.value]
    | .group e => fixed .lparen :: (e.values ++ [fixed .rparen])
  def Expr.values : Expr → List TokenValue
    | .atom a => a.values
    | .more a e => a.values ++ fixed .plus :: e.values
end

def Statement.values : Statement → List TokenValue
  | .bind x e => fixed .let_ :: .name x :: fixed .colon :: fixed .u8 :: fixed .equal ::
      (e.values ++ [fixed .semi])
  | .ret e => fixed .return_ :: (e.values ++ [fixed .semi])

def bodyValues (body : List Statement) : List TokenValue := body.flatMap Statement.values

/-- The token values of a program, in order. -/
def Program.values (p : Program) : List TokenValue :=
  fixed .fn :: .name p.entry :: fixed .lparen :: fixed .rparen :: fixed .arrow :: fixed .u8 ::
    fixed .lbrace :: (bodyValues p.body ++ [fixed .rbrace])

/-- The size of a program: its number of tokens. -/
def Program.size (p : Program) : Nat := p.values.length

/-- The names and literals a list of programs draws from: names for the entry, names for bindings
and reads, and literals with their optional suffix. -/
structure Alphabet where
  entries : List String
  locals : List String
  literals : List (Nat × Option IntTy)

namespace Alphabet
variable (A : Alphabet)

/-- Every one-token operand of the alphabet. -/
def leaves : List Leaf := A.literals.map (fun (n, s) => .integer n s) ++ A.locals.map .name

mutual
  /-- The names and literals of an operand are in the alphabet. -/
  def AtomIn : Atom → Prop
    | .leaf (.integer n s) => (n, s) ∈ A.literals
    | .leaf (.name x) => x ∈ A.locals
    | .group e => ExprIn e
  /-- The names and literals of an expression are in the alphabet. -/
  def ExprIn : Expr → Prop
    | .atom a => AtomIn a
    | .more a e => AtomIn a ∧ ExprIn e
end

def StatementIn : Statement → Prop
  | .bind x e => x ∈ A.locals ∧ A.ExprIn e
  | .ret e => A.ExprIn e

/-- The names and literals of a program are in the alphabet. -/
def ProgramIn (p : Program) : Prop := p.entry ∈ A.entries ∧ ∀ s ∈ p.body, A.StatementIn s

mutual
  /-- Every operand of exactly the given size. -/
  def atoms : Nat → List Atom
    | 0 => []
    | 1 => A.leaves.map .leaf
    | n + 2 => (exprs n).map .group
  /-- Every expression of exactly the given size: an operand, or an operand of `i + 1` tokens, `+` and
  an expression of the remaining size. -/
  def exprs : Nat → List Expr
    | 0 => []
    | n + 1 =>
      (atoms (n + 1)).map .atom ++
        (List.range n).attach.flatMap fun ⟨i, h⟩ =>
          have : i < n := List.mem_range.mp h
          let tails := exprs (n - 1 - i)
          (atoms (i + 1)).flatMap fun a => tails.map (.more a)
end


/-- Every statement of exactly `n` tokens: `return` and `;` add 2 to the expression's size, a binding
adds 6. (Below those sizes the difference is 0, and no expression has size 0.) -/
def statements (n : Nat) : List Statement :=
  (A.exprs (n - 2)).map .ret ++ A.locals.flatMap fun x => (A.exprs (n - 6)).map (.bind x)

/-- Every statement sequence of exactly the given size. -/
def bodies : Nat → List (List Statement)
  | 0 => [[]]
  | n + 1 =>
    (List.range (n + 1)).attach.flatMap fun ⟨i, h⟩ =>
      have : i < n + 1 := List.mem_range.mp h
      let rests := bodies (n - i)
      (A.statements (i + 1)).flatMap fun s => rests.map (s :: ·)

/-- Every program of the alphabet with at most `bound` tokens: the body has 8 fewer. -/
def programs (bound : Nat) : List Program :=
  (List.range (bound + 1 - 8)).flatMap fun n =>
    let bodies := A.bodies n
    A.entries.flatMap fun f => bodies.map (⟨f, ·⟩)

end Alphabet

/-- The representatives the harness runs. The module's header gives the reason for each. -/
def slice0Alphabet : Alphabet where
  entries := ["main", "f"]
  locals := ["a", "b"]
  literals := [(0, none), (1, none), (127, none), (128, none), (255, none), (256, none), (1, some .u8)]

/-! ## Spelling -/

/-- The spelling of a type suffix. -/
def suffixText : IntTy → String
  | .i8 => "i8" | .i16 => "i16" | .i32 => "i32" | .i64 => "i64"
  | .u8 => "u8" | .u16 => "u16" | .u32 => "u32" | .u64 => "u64"

/-- The canonical spelling of a token of a slice-0 program: a literal in decimal without leading zeros.
Other tokens, which no program has, get the empty text. -/
def spell : StageInterface.TokenValue → String
  | .name x => x
  | .integer n _ suffix => n.repr ++ (match suffix with | some ty => suffixText ty | none => "")
  | .fixed .fn _ => "fn" | .fixed .let_ _ => "let" | .fixed .return_ _ => "return"
  | .fixed .u8 _ => "u8" | .fixed .lparen _ => "(" | .fixed .rparen _ => ")"
  | .fixed .lbrace _ => r"{" | .fixed .rbrace _ => "}" | .fixed .arrow _ => "->"
  | .fixed .colon _ => ":" | .fixed .equal _ => "=" | .fixed .semi _ => ";" | .fixed .plus _ => "+"
  | _ => ""

/-- The program as the harness runs it, in family `E`. -/
def Program.spelled (p : Program) : Exhaustive.Program := ⟨'E', (p.values.map spell).toArray⟩

/-- The canonical printing: the bytes the harness gives the compiler. -/
def Program.text (p : Program) : String := p.spelled.text

namespace Alphabet
variable (A : Alphabet)

/-! ## Membership -/

theorem mem_leaves {l : Leaf} : l ∈ A.leaves ↔ A.AtomIn (.leaf l) := by
  cases l <;> simp [leaves, AtomIn]

mutual
  theorem atom_length_pos : ∀ a : Atom, 0 < a.values.length
    | .leaf _ => by simp [Atom.values]
    | .group _ => by simp [Atom.values]
  theorem expr_length_pos : ∀ e : Expr, 0 < e.values.length
    | .atom a => by simpa [Expr.values] using atom_length_pos a
    | .more _ _ => by simp [Expr.values]; omega
end

private theorem mem_atoms_exprs (n : Nat) :
    (∀ a, a ∈ A.atoms n ↔ A.AtomIn a ∧ a.values.length = n) ∧
      (∀ e, e ∈ A.exprs n ↔ A.ExprIn e ∧ e.values.length = n) := by
  induction n using Nat.strongRecOn with
  | ind n ih =>
    have atoms : ∀ a, a ∈ A.atoms n ↔ A.AtomIn a ∧ a.values.length = n := by
      intro a
      match n, ih with
      | 0, _ => simpa [Alphabet.atoms] using fun _ => List.ne_nil_of_length_pos (atom_length_pos a)
      | 1, _ =>
        cases a with
        | leaf l => simp [Alphabet.atoms, mem_leaves, Atom.values]
        | group e => simp [Alphabet.atoms, Atom.values]
      | n + 2, ih =>
        cases a with
        | leaf l => simp [Alphabet.atoms, Atom.values]
        | group e => simp [Alphabet.atoms, Atom.values, AtomIn, (ih n (by omega)).2 e]
    refine ⟨atoms, fun e => ?_⟩
    match n, ih, atoms with
    | 0, _, _ => simpa [Alphabet.exprs] using fun _ => List.ne_nil_of_length_pos (expr_length_pos e)
    | n + 1, ih, atoms =>
      cases e with
      | atom a => simp [Alphabet.exprs, Expr.values, ExprIn, atoms a]
      | more a e =>
        simp only [Alphabet.exprs, List.mem_append, List.mem_map, reduceCtorEq, and_false, exists_false,
          false_or, List.mem_flatMap, List.mem_attach, true_and, Subtype.exists, List.mem_range,
          Expr.more.injEq, Expr.values, ExprIn, List.length_append, List.length_cons]
        constructor
        · rintro ⟨i, hi, a', ha, e', he, rfl, rfl⟩
          have ha := ((ih (i + 1) (by omega)).1 _).mp ha
          have he := ((ih (n - 1 - i) (by omega)).2 _).mp he
          have := expr_length_pos e'
          exact ⟨⟨ha.1, he.1⟩, by omega⟩
        · rintro ⟨⟨ha, he⟩, size⟩
          have pa := atom_length_pos a
          have pe := expr_length_pos e
          exact ⟨a.values.length - 1, by omega, a,
            ((ih _ (by omega)).1 a).mpr ⟨ha, by omega⟩, e,
            ((ih _ (by omega)).2 e).mpr ⟨he, by omega⟩, rfl, rfl⟩

theorem mem_exprs {n : Nat} {e : Expr} : e ∈ A.exprs n ↔ A.ExprIn e ∧ e.values.length = n :=
  (A.mem_atoms_exprs n).2 e

theorem mem_statements {n : Nat} {s : Statement} :
    s ∈ A.statements n ↔ A.StatementIn s ∧ s.values.length = n := by
  cases s with
  | ret e =>
    have := expr_length_pos e
    simp [statements, mem_exprs, StatementIn, Statement.values]; omega
  | bind x e =>
    have := expr_length_pos e
    simp only [statements, List.mem_append, List.mem_map, reduceCtorEq, and_false, exists_false, false_or,
      List.mem_flatMap, mem_exprs, Statement.bind.injEq, StatementIn, Statement.values, List.length_cons,
      List.length_append, List.length_nil]
    constructor
    · rintro ⟨_, hx, _, ⟨he, size⟩, rfl, rfl⟩
      exact ⟨⟨hx, he⟩, by omega⟩
    · rintro ⟨⟨hx, he⟩, size⟩
      exact ⟨x, hx, e, ⟨he, by omega⟩, rfl, rfl⟩

theorem statement_length_pos (s : Statement) : 0 < s.values.length := by
  cases s <;> simp [Statement.values]

theorem mem_bodies {n : Nat} {body : List Statement} :
    body ∈ A.bodies n ↔ (∀ s ∈ body, A.StatementIn s) ∧ (bodyValues body).length = n := by
  induction n using Nat.strongRecOn generalizing body with
  | ind n ih =>
    match n, ih with
    | 0, _ =>
      cases body with
      | nil => simp [bodies, bodyValues]
      | cons s rest =>
        simpa [bodies, bodyValues] using fun _ _ h =>
          absurd h (List.ne_nil_of_length_pos (statement_length_pos s))
    | n + 1, ih =>
      cases body with
      | nil => simp [bodies, bodyValues]
      | cons s rest =>
        have pos := statement_length_pos s
        have split : (bodyValues (s :: rest)).length = s.values.length + (bodyValues rest).length := by
          simp [bodyValues]
        simp only [bodies, List.mem_flatMap, List.mem_attach, true_and, Subtype.exists, List.mem_range,
          List.mem_map, List.cons.injEq, List.mem_cons, forall_eq_or_imp, split]
        constructor
        · rintro ⟨i, hi, s', hs, rest', hr, rfl, rfl⟩
          have hs := A.mem_statements.mp hs
          have hr := (ih (n - i) (by omega)).mp hr
          exact ⟨⟨hs.1, hr.1⟩, by omega⟩
        · rintro ⟨⟨hs, hr⟩, size⟩
          exact ⟨s.values.length - 1, by omega, s, A.mem_statements.mpr ⟨hs, by omega⟩, rest,
            (ih _ (by omega)).mpr ⟨hr, by omega⟩, rfl, rfl⟩

theorem size_eq (p : Program) : p.size = 8 + (bodyValues p.body).length := by
  simp [Program.size, Program.values]; omega

/-- The list holds exactly the program trees of the alphabet with at most `bound` tokens. -/
theorem mem_programs {bound : Nat} {p : Program} :
    p ∈ A.programs bound ↔ A.ProgramIn p ∧ p.size ≤ bound := by
  obtain ⟨f, body⟩ := p
  simp only [programs, List.mem_flatMap, List.mem_range, List.mem_map, Program.mk.injEq, ProgramIn,
    size_eq, mem_bodies]
  constructor
  · rintro ⟨n, hn, f', hf, body', ⟨hb, size⟩, rfl, rfl⟩
    exact ⟨⟨hf, hb⟩, by omega⟩
  · rintro ⟨⟨hf, hb⟩, size⟩
    exact ⟨_, by omega, f, hf, body, ⟨hb, rfl⟩, rfl, rfl⟩

/-! ## No duplicates -/

/-- Lists indexed by the elements of a duplicate-free list, each duplicate-free, with indices
recoverable from the elements, concatenate without a duplicate. -/
private theorem nodup_flatMap {α β : Type} {l : List α} {f : α → List β} (nodup : l.Nodup)
    (each : ∀ a ∈ l, (f a).Nodup)
    (index : ∀ a ∈ l, ∀ b ∈ l, ∀ x, x ∈ f a → x ∈ f b → a = b) : (l.flatMap f).Nodup := by
  induction l with
  | nil => simp
  | cons a l ih =>
    rw [List.flatMap_cons, List.nodup_append]
    have ⟨fresh, nodup⟩ := List.nodup_cons.mp nodup
    refine ⟨each a (by simp), ih nodup (fun b hb => each b (by simp [hb]))
      (fun b hb c hc => index b (by simp [hb]) c (by simp [hc])), ?_⟩
    rintro x hx _ hy rfl
    obtain ⟨b, hb, hxb⟩ := List.mem_flatMap.mp hy
    exact fresh (index a (by simp) b (by simp [hb]) x hx hxb ▸ hb)

private theorem nodup_map {α β : Type} {f : α → β} {l : List α} (inj : ∀ a b, f a = f b → a = b)
    (nodup : l.Nodup) : (l.map f).Nodup :=
  List.pairwise_map.mpr (nodup.imp fun ne eq => ne (inj _ _ eq))

private theorem nodup_attach {α : Type} {l : List α} (nodup : l.Nodup) : l.attach.Nodup := by
  have : (l.attach.map Subtype.val).Nodup := by simpa using nodup
  exact (List.pairwise_map.mp this).imp fun ne eq => ne (congrArg _ eq)

/-- No representative is listed twice. -/
structure Distinct : Prop where
  entries : A.entries.Nodup
  locals : A.locals.Nodup
  literals : A.literals.Nodup

variable {A}

theorem Distinct.leaves (h : A.Distinct) : A.leaves.Nodup := by
  unfold Alphabet.leaves
  rw [List.nodup_append]
  refine ⟨nodup_map ?_ h.literals, nodup_map ?_ h.locals, ?_⟩
  · rintro ⟨n, s⟩ ⟨m, t⟩ eq; cases eq; rfl
  · intro a b eq; cases eq; rfl
  · intro x hx y hy
    obtain ⟨_, _, rfl⟩ := List.mem_map.mp hx
    obtain ⟨_, _, rfl⟩ := List.mem_map.mp hy
    simp

private theorem nodup_atoms_exprs (h : A.Distinct) (n : Nat) : (A.atoms n).Nodup ∧ (A.exprs n).Nodup := by
  induction n using Nat.strongRecOn with
  | ind n ih =>
    have atoms : (A.atoms n).Nodup := by
      match n, ih with
      | 0, _ => simp [Alphabet.atoms]
      | 1, _ => rw [Alphabet.atoms]; exact nodup_map (by intro a b eq; cases eq; rfl) h.leaves
      | n + 2, ih => rw [Alphabet.atoms]; exact nodup_map (by intro a b eq; cases eq; rfl) (ih n (by omega)).2
    refine ⟨atoms, ?_⟩
    match n, ih, atoms with
    | 0, _, _ => simp [Alphabet.exprs]
    | n + 1, ih, atoms =>
      rw [Alphabet.exprs, List.nodup_append]
      refine ⟨nodup_map (by intro a b eq; cases eq; rfl) atoms, ?_, ?_⟩
      · refine nodup_flatMap (nodup_attach List.nodup_range) ?_ ?_
        · rintro ⟨i, hi⟩ -
          have hi := List.mem_range.mp hi
          refine nodup_flatMap (ih (i + 1) (by omega)).1
            (fun a _ => nodup_map (by intro a b eq; cases eq; rfl) (ih (n - 1 - i) (by omega)).2) ?_
          intro a _ b _ x hx hy
          obtain ⟨_, _, rfl⟩ := List.mem_map.mp hx
          obtain ⟨_, _, eq⟩ := List.mem_map.mp hy
          cases eq; rfl
        · rintro ⟨i, hi⟩ - ⟨j, hj⟩ - x hx hy
          simp only [List.mem_flatMap, List.mem_map] at hx hy
          obtain ⟨a, ha, _, _, rfl⟩ := hx
          obtain ⟨b, hb, _, _, eq⟩ := hy
          cases eq
          have := ((A.mem_atoms_exprs _).1 _).mp ha
          have := ((A.mem_atoms_exprs _).1 _).mp hb
          exact Subtype.ext (by simp only; omega)
      · intro x hx y hy
        simp only [List.mem_flatMap, List.mem_map] at hx hy
        obtain ⟨_, _, rfl⟩ := hx
        obtain ⟨_, _, _, _, _, _, rfl⟩ := hy
        simp

theorem Distinct.statements (h : A.Distinct) (n : Nat) : (A.statements n).Nodup := by
  unfold Alphabet.statements
  rw [List.nodup_append]
  refine ⟨nodup_map (by intro a b eq; cases eq; rfl) (nodup_atoms_exprs h _).2, ?_, ?_⟩
  · refine nodup_flatMap h.locals
      (fun x _ => nodup_map (by intro a b eq; cases eq; rfl) (nodup_atoms_exprs h _).2) ?_
    intro a _ b _ x hx hy
    obtain ⟨_, _, rfl⟩ := List.mem_map.mp hx
    obtain ⟨_, _, eq⟩ := List.mem_map.mp hy
    cases eq; rfl
  · intro x hx y hy
    simp only [List.mem_flatMap, List.mem_map] at hx hy
    obtain ⟨_, _, rfl⟩ := hx
    obtain ⟨_, _, _, _, rfl⟩ := hy
    simp

theorem Distinct.bodies (h : A.Distinct) (n : Nat) : (A.bodies n).Nodup := by
  induction n using Nat.strongRecOn with
  | ind n ih =>
    match n, ih with
    | 0, _ => simp [Alphabet.bodies]
    | n + 1, ih =>
      rw [Alphabet.bodies]
      refine nodup_flatMap (nodup_attach List.nodup_range) ?_ ?_
      · rintro ⟨i, hi⟩ -
        have hi := List.mem_range.mp hi
        refine nodup_flatMap (h.statements _)
          (fun s _ => nodup_map (by intro a b eq; cases eq; rfl) (ih (n - i) (by omega))) ?_
        intro a _ b _ x hx hy
        obtain ⟨_, _, rfl⟩ := List.mem_map.mp hx
        obtain ⟨_, _, eq⟩ := List.mem_map.mp hy
        cases eq; rfl
      · rintro ⟨i, hi⟩ - ⟨j, hj⟩ - x hx hy
        simp only [List.mem_flatMap, List.mem_map] at hx hy
        obtain ⟨a, ha, _, _, rfl⟩ := hx
        obtain ⟨b, hb, _, _, eq⟩ := hy
        cases eq
        have := A.mem_statements.mp ha
        have := A.mem_statements.mp hb
        exact Subtype.ext (by simp only; omega)

theorem Distinct.programs (h : A.Distinct) (bound : Nat) : (A.programs bound).Nodup := by
  unfold Alphabet.programs
  refine nodup_flatMap List.nodup_range ?_ ?_
  · intro n _
    refine nodup_flatMap h.entries
      (fun f _ => nodup_map (by intro a b eq; cases eq; rfl) (h.bodies n)) ?_
    intro a _ b _ x hx hy
    obtain ⟨_, _, rfl⟩ := List.mem_map.mp hx
    obtain ⟨_, _, eq⟩ := List.mem_map.mp hy
    cases eq; rfl
  · intro n _ m _ x hx hy
    simp only [List.mem_flatMap, List.mem_map] at hx hy
    obtain ⟨_, _, _, hn, rfl⟩ := hx
    obtain ⟨_, _, _, hm, eq⟩ := hy
    cases eq
    exact (A.mem_bodies.mp hn).2.symm.trans (A.mem_bodies.mp hm).2

end Alphabet
end Exhaustive.Grammar

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh).
#guard_msgs (drop info) in #print axioms Exhaustive.Grammar.Leaf.value.eq_1
#guard_msgs (drop info) in #print axioms Exhaustive.Grammar.Program.spelled.eq_1
#guard_msgs (drop info) in #print axioms Exhaustive.Grammar.Program.text.eq_1
#guard_msgs (drop info) in #print axioms Exhaustive.Grammar.spell.eq_1
#guard_msgs (drop info) in #print axioms Exhaustive.Grammar.spell._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms Exhaustive.Grammar.spell._sparseCasesOn_4.else_eq
