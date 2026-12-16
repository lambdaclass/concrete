import ConcreteChecks.Exhaustive.Grammar
import ConcreteSpec.Proofs.SliceGrammar
import ConcreteSpec.StageGrammar

/-!
# The enumerated trees are the slice-0 grammar's parse trees

`readTree` reads the registered parser's concrete syntax tree as a `Grammar.Program`, keeping
parentheses (`StageGrammar.decodeSurface0`, the compiler's decoder, drops them).

* `derives_of_values`: every token sequence with a program's token values is derived by the slice-0
  grammar, with a tree that reads as that program.
* `read_of_derives`: every slice-0 derivation's tree reads as a program with exactly the derived token
  values. It goes through `Surface0.Derives` (`earlyGrammar_slice0_decode_some`) and the
  grammar's unambiguity (`derives_unique`).
* `values_injective`: a token sequence is the token values of at most one program.
-/

namespace Exhaustive.Grammar

open ConcreteSpec ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open ConcreteSpec.GrammarData (Nonterminal ProductionId)
open Concrete.LL1

/-! ## Reading the parser's tree -/

mutual
  /-- Read an operand: a decimal literal, a name, or a parenthesized expression. -/
  def readAtom : SyntaxTree → Option Atom
    | .leaf ⟨_, .integer n .decimal suffix⟩ => some (.leaf (.integer n suffix))
    | .node .construct [.leaf ⟨_, .name x⟩, .node .construct []] => some (.leaf (.name x))
    | .node .group [.leaf ⟨_, .fixed .lparen _⟩, inner, .leaf ⟨_, .fixed .rparen _⟩] =>
      (readExpr inner).map .group
    | _ => none
  /-- Read a product of one operand, the only product slice 0 derives. -/
  def readProduct : SyntaxTree → Option Atom
    | .node .product [atom, .node .productTail []] => readAtom atom
    | _ => none
  /-- Read the `+` operands after `head`. -/
  def readTail (head : Atom) : SyntaxTree → Option Expr
    | .node .sumTail [] => some (.atom head)
    | .node .sumTail [.leaf ⟨_, .fixed .plus _⟩, next, rest] =>
      match readProduct next with
      | some a => (readTail a rest).map (.more head)
      | none => none
    | _ => none
  /-- Read an expression. -/
  def readExpr : SyntaxTree → Option Expr
    | .node .expr [head, tail] =>
      match readProduct head with
      | some a => readTail a tail
      | none => none
    | _ => none
end

/-- Read a binding or a `return`. -/
def readStatement : SyntaxTree → Option Statement
  | .node .binding [.leaf ⟨_, .fixed .let_ _⟩,
      .node .letHead [.leaf ⟨_, .name x⟩, .node .letAnnotated [.leaf ⟨_, .fixed .u8 _⟩]],
      rhs, .leaf ⟨_, .fixed .semi _⟩] => (readExpr rhs).map (.bind x)
  | .node .return_ [.leaf ⟨_, .fixed .return_ _⟩, value, .leaf ⟨_, .fixed .semi _⟩] =>
    (readExpr value).map .ret
  | _ => none

/-- Read a statement sequence. -/
def readBody : SyntaxTree → Option (List Statement)
  | .node .body [] => some []
  | .node .body [statement, rest] =>
    match readStatement statement, readBody rest with
    | some s, some body => some (s :: body)
    | _, _ => none
  | _ => none

/-- Read a parse tree as a program, parentheses included. -/
def readTree : SyntaxTree → Option Program
  | .node .program [.node .declList [], .leaf ⟨_, .name f⟩, .leaf ⟨_, .fixed .u8 _⟩, body,
      .leaf ⟨_, .fixed .rbrace _⟩] => (readBody body).map (⟨f, ·⟩)
  | _ => none

/-! ## Every tree is derived -/

private theorem apply (id : ProductionId) {tokens : List SurfaceToken}
    {args : ActionArgs earlyValue (earlyRhs id)} {steps : Nat}
    (slice : (earlyProductionFirstSlice id).val ≤ slice0.val)
    (h : DerivesArgs earlySharedGrammar slice0 (earlyRhs id) tokens args steps) :
    Derives earlySharedGrammar slice0 (earlyNt id.row.lhs) tokens
      ((earlyAction id).eval args).2 (steps + 1 + ((earlyAction id).eval args).1) :=
  Derives.apply (g := earlySharedGrammar) (slice := slice0) (earlyProduction id) tokens args
    (by
      change _ ∈ (GrammarData.productionIds.map earlyProduction).toArray.toList
      exact List.mem_map.mpr ⟨id, GrammarData.productionIds_complete id, rfl⟩)
    slice h

private theorem args_fixed {k : Terminal} {rhs : List (Sym Terminal (Fin Nonterminal.count))}
    {tok : SurfaceToken} {rest : List SurfaceToken} {args : ActionArgs earlyValue rhs} {steps : Nat}
    {plain : k.HasPayload = false} (value : tok.value = .fixed k plain)
    (slice : (earlySharedGrammar.required (.fixed k plain)).val ≤ slice0.val)
    (h : DerivesArgs earlySharedGrammar slice0 rhs rest args steps) :
    DerivesArgs earlySharedGrammar slice0 (.t k :: rhs) (tok :: rest) (tok, args) (steps + 1) :=
  .token (by rw [value]; rfl) (by rw [value]; exact slice) h

private theorem args_name {rhs : List (Sym Terminal (Fin Nonterminal.count))} {tok : SurfaceToken}
    {x : String} {rest : List SurfaceToken} {args : ActionArgs earlyValue rhs} {steps : Nat}
    (value : tok.value = .name x) (h : DerivesArgs earlySharedGrammar slice0 rhs rest args steps) :
    DerivesArgs earlySharedGrammar slice0 (.t .ident :: rhs) (tok :: rest) (tok, args) (steps + 1) :=
  .token (by rw [value]; rfl) (by rw [value]; exact Nat.le_refl 0) h

private theorem args_decimal {rhs : List (Sym Terminal (Fin Nonterminal.count))} {tok : SurfaceToken}
    {n : Nat} {suffix : Option IntTy} {rest : List SurfaceToken} {args : ActionArgs earlyValue rhs}
    {steps : Nat} (value : tok.value = .integer n .decimal suffix)
    (h : DerivesArgs earlySharedGrammar slice0 rhs rest args steps) :
    DerivesArgs earlySharedGrammar slice0 (.t .integer :: rhs) (tok :: rest) (tok, args) (steps + 1) :=
  .token (by rw [value]; rfl)
    (by rw [value]; rcases suffix with _ | ty; exact Nat.le_refl 0; cases ty <;> exact Nat.le_refl 0) h

private abbrev vals (tokens : List SurfaceToken) : List TokenValue := tokens.map (·.value)

private theorem vals_cons {tokens : List SurfaceToken} {v : TokenValue} {vs : List TokenValue}
    (eq : vals tokens = v :: vs) : ∃ span rest, tokens = ⟨span, v⟩ :: rest ∧ vals rest = vs := by
  obtain ⟨⟨span, _⟩, rest, rfl, rfl, tail⟩ := List.map_eq_cons_iff.mp eq
  exact ⟨span, rest, rfl, tail⟩

private theorem vals_append {tokens : List SurfaceToken} {xs ys : List TokenValue}
    (eq : vals tokens = xs ++ ys) : ∃ a b, tokens = a ++ b ∧ vals a = xs ∧ vals b = ys :=
  List.map_eq_append_iff.mp eq

private theorem vals_nil {tokens : List SurfaceToken} (eq : vals tokens = []) : tokens = [] :=
  List.map_eq_nil_iff.mp eq

private theorem product_of_atom {tokens : List SurfaceToken} {tree : SyntaxTree} {steps : Nat}
    (h : Derives earlySharedGrammar slice0 (earlyNt .atom) tokens tree steps) :
    ∃ product steps, Derives earlySharedGrammar slice0 (earlyNt .product) tokens product steps ∧
      readProduct product = readAtom tree := by
  have := apply .product (Nat.le_refl 0) (.child h (.child (apply .endProduct (Nat.le_refl 0) .nil) .nil))
  simp only [List.append_nil] at this
  exact ⟨_, _, this, rfl⟩

mutual
  private theorem atom_derives : ∀ (a : Atom) (tokens : List SurfaceToken), vals tokens = a.values →
      ∃ tree steps, Derives earlySharedGrammar slice0 (earlyNt .atom) tokens tree steps ∧
        readAtom tree = some a
    | .leaf l, tokens, eq => by
      obtain ⟨span, rest, rfl, eqLast⟩ := vals_cons eq
      obtain rfl := vals_nil eqLast
      cases l with
      | integer n suffix => exact ⟨_, _, apply .integer (Nat.le_refl 0) (args_decimal rfl .nil), rfl⟩
      | name x =>
        have := apply .name (Nat.le_refl 0)
          (args_name (tok := ⟨span, .name x⟩) rfl (.child (apply .endName (Nat.le_refl 0) .nil) .nil))
        simp only [List.append_nil] at this
        exact ⟨_, _, this, rfl⟩
    | .group e, tokens, eq => by
      obtain ⟨ls, rest, rfl, eq1⟩ := vals_cons eq
      obtain ⟨inner, last, rfl, innerEq, eq2⟩ := vals_append eq1
      obtain ⟨rs, rest, rfl, eqLast⟩ := vals_cons eq2
      obtain rfl := vals_nil eqLast
      obtain ⟨tree, _, derives, read⟩ := expr_derives e inner innerEq
      refine ⟨_, _, apply .group (Nat.le_refl 0)
        (args_fixed rfl (Nat.le_refl 0) (.child derives (args_fixed rfl (Nat.le_refl 0) .nil))), ?_⟩
      change (readExpr tree).map Atom.group = _
      rw [read]; rfl
  private theorem tail_derives : ∀ (e : Expr) (tokens : List SurfaceToken), vals tokens = e.values →
      ∃ head tail a tree steps, tokens = head ++ tail ∧
        (∃ first steps, Derives earlySharedGrammar slice0 (earlyNt .product) head first steps ∧
          readProduct first = some a) ∧
        Derives earlySharedGrammar slice0 (earlyNt .sumTail) tail tree steps ∧
        readTail a tree = some e
    | .atom a, tokens, eq => by
      obtain ⟨_, _, atom, read⟩ := atom_derives a tokens eq
      obtain ⟨_, _, product, same⟩ := product_of_atom atom
      exact ⟨tokens, [], a, _, _, (List.append_nil _).symm, ⟨_, _, product, same.trans read⟩,
        apply .endSum (Nat.le_refl 0) .nil, rfl⟩
    | .more a e, tokens, eq => by
      obtain ⟨head, rest, rfl, headEq, eq1⟩ := vals_append eq
      obtain ⟨ps, tail, rfl, eq2⟩ := vals_cons eq1
      obtain ⟨_, _, atom, read⟩ := atom_derives a head headEq
      obtain ⟨_, _, product, same⟩ := product_of_atom atom
      obtain ⟨h, t, b, tree, _, rfl, ⟨next, _, nextDerives, nextRead⟩, tailDerives, tailRead⟩ :=
        tail_derives e tail eq2
      have := apply .plus (Nat.le_refl 0) (args_fixed (tok := ⟨ps, fixed .plus⟩) rfl (Nat.le_refl 0)
        (.child nextDerives (.child tailDerives .nil)))
      simp only [List.append_nil] at this
      refine ⟨head, _, a, _, _, rfl, ⟨_, _, product, same.trans read⟩, this, ?_⟩
      change (match readProduct next with
        | some a' => (readTail a' tree).map (Expr.more a) | none => none) = _
      rw [nextRead]; simp only [tailRead, Option.map_some]
  private theorem expr_derives : ∀ (e : Expr) (tokens : List SurfaceToken), vals tokens = e.values →
      ∃ tree steps, Derives earlySharedGrammar slice0 (earlyNt .expr) tokens tree steps ∧
        readExpr tree = some e
    | e, tokens, eq => by
      obtain ⟨head, tail, a, tree, _, rfl, ⟨first, _, derives, read⟩, tailDerives, tailRead⟩ :=
        tail_derives e tokens eq
      have := apply .expr (Nat.le_refl 0) (.child derives (.child tailDerives .nil))
      simp only [List.append_nil] at this
      refine ⟨_, _, this, ?_⟩
      change (match readProduct first with | some a => readTail a tree | none => none) = _
      rw [read]; exact tailRead
end

private theorem body_derives : ∀ (body : List Statement) (tokens : List SurfaceToken),
    vals tokens = bodyValues body →
    ∃ tree steps, Derives earlySharedGrammar slice0 (earlyNt .body) tokens tree steps ∧
      readBody tree = some body
  | [], tokens, eq => by
    obtain rfl := List.map_eq_nil_iff.mp eq
    exact ⟨_, _, apply .endBody (Nat.le_refl 0) .nil, rfl⟩
  | .ret e :: body, tokens, eq => by
    simp only [bodyValues, List.flatMap_cons, Statement.values, List.cons_append, List.append_assoc,
      List.nil_append] at eq
    obtain ⟨s1, _, rfl, eq1⟩ := vals_cons eq
    obtain ⟨value, _, rfl, valueEq, eq2⟩ := vals_append eq1
    obtain ⟨s2, rest, rfl, eq3⟩ := vals_cons eq2
    obtain ⟨eTree, _, eDerives, eRead⟩ := expr_derives e value valueEq
    obtain ⟨bTree, _, bDerives, bRead⟩ := body_derives body rest eq3
    have := apply .retStmt (Nat.le_refl 0) (args_fixed (tok := ⟨s1, fixed .return_⟩) rfl (Nat.le_refl 0)
      (.child eDerives (args_fixed (tok := ⟨s2, fixed .semi⟩) rfl (Nat.le_refl 0) (.child bDerives .nil))))
    simp only [List.append_nil] at this
    refine ⟨_, _, this, ?_⟩
    change (match (readExpr eTree).map Statement.ret, readBody bTree with
      | some s, some body => some (s :: body) | _, _ => none) = _
    rw [eRead, bRead]; rfl
  | .bind x e :: body, tokens, eq => by
    simp only [bodyValues, List.flatMap_cons, Statement.values, List.cons_append, List.append_assoc,
      List.nil_append] at eq
    obtain ⟨s1, _, rfl, eq1⟩ := vals_cons eq
    obtain ⟨s2, _, rfl, eq2⟩ := vals_cons eq1
    obtain ⟨s3, _, rfl, eq3⟩ := vals_cons eq2
    obtain ⟨s4, _, rfl, eq4⟩ := vals_cons eq3
    obtain ⟨s5, _, rfl, eq5⟩ := vals_cons eq4
    obtain ⟨value, _, rfl, valueEq, eq6⟩ := vals_append eq5
    obtain ⟨s6, rest, rfl, eq7⟩ := vals_cons eq6
    obtain ⟨eTree, _, eDerives, eRead⟩ := expr_derives e value valueEq
    obtain ⟨bTree, _, bDerives, bRead⟩ := body_derives body rest eq7
    have type := apply .localU8 (Nat.le_refl 0)
      (args_fixed (tok := ⟨s4, fixed .u8⟩) rfl (Nat.le_refl 0) .nil)
    have annotation := apply .annotated (Nat.le_refl 0)
      (args_fixed (tok := ⟨s3, fixed .colon⟩) rfl (Nat.le_refl 0) (.child type .nil))
    have head := apply .named (Nat.le_refl 0) (args_name (tok := ⟨s2, .name x⟩) rfl (.child annotation .nil))
    have := apply .binding (Nat.le_refl 0) (args_fixed (tok := ⟨s1, fixed .let_⟩) rfl (Nat.le_refl 0)
      (.child head (args_fixed (tok := ⟨s5, fixed .equal⟩) rfl (Nat.le_refl 0)
        (.child eDerives (args_fixed (tok := ⟨s6, fixed .semi⟩) rfl (Nat.le_refl 0)
          (.child bDerives .nil))))))
    simp only [List.append_nil, List.cons_append, List.nil_append] at this
    refine ⟨_, _, this, ?_⟩
    change (match (readExpr eTree).map (Statement.bind x), readBody bTree with
      | some s, some body => some (s :: body) | _, _ => none) = _
    rw [eRead, bRead]; rfl

/-- Tokens with a program's values are derived by the slice-0 grammar, with a tree that reads as that
program. -/
theorem derives_of_values (p : Program) {tokens : List SurfaceToken}
    (eq : tokens.map (·.value) = p.values) :
    ∃ tree steps,
      Derives earlySharedGrammar slice0 earlySharedGrammar.start tokens (.inl tree) steps ∧
      readTree tree = some p := by
  unfold Program.values at eq
  obtain ⟨s1, _, rfl, eq1⟩ := vals_cons eq
  obtain ⟨s2, _, rfl, eq2⟩ := vals_cons eq1
  obtain ⟨s3, _, rfl, eq3⟩ := vals_cons eq2
  obtain ⟨s4, _, rfl, eq4⟩ := vals_cons eq3
  obtain ⟨s5, _, rfl, eq5⟩ := vals_cons eq4
  obtain ⟨s6, _, rfl, eq6⟩ := vals_cons eq5
  obtain ⟨s7, _, rfl, eq7⟩ := vals_cons eq6
  obtain ⟨body, _, rfl, bodyEq, eq8⟩ := vals_append eq7
  obtain ⟨s8, rest, rfl, eqLast⟩ := vals_cons eq8
  obtain rfl := vals_nil eqLast
  obtain ⟨bTree, _, bDerives, bRead⟩ := body_derives p.body body bodyEq
  have := apply .program (Nat.le_refl 0)
    (.child (apply .endDecls (Nat.le_refl 0) .nil)
      (args_fixed (tok := ⟨s1, fixed .fn⟩) rfl (Nat.le_refl 0)
        (args_name (tok := ⟨s2, .name p.entry⟩) rfl
          (args_fixed (tok := ⟨s3, fixed .lparen⟩) rfl (Nat.le_refl 0)
            (args_fixed (tok := ⟨s4, fixed .rparen⟩) rfl (Nat.le_refl 0)
              (args_fixed (tok := ⟨s5, fixed .arrow⟩) rfl (Nat.le_refl 0)
                (.child (apply .retU8 (Nat.le_refl 0)
                    (args_fixed (tok := ⟨s6, fixed .u8⟩) rfl (Nat.le_refl 0) .nil))
                  (args_fixed (tok := ⟨s7, fixed .lbrace⟩) rfl (Nat.le_refl 0)
                    (.child bDerives
                      (args_fixed (tok := ⟨s8, fixed .rbrace⟩) rfl (Nat.le_refl 0) .nil))))))))))
  simp only [List.nil_append, List.cons_append] at this
  refine ⟨_, _, this, ?_⟩
  change (readBody bTree).map (Program.mk p.entry) = _
  rw [bRead]; rfl

/-! ## Every derivation is a tree -/

/-- The lexical projection of a tree's token values. -/
private abbrev vals0 (values : List TokenValue) : List Surface0.TokenValue :=
  values.map toSurface0TokenValue

mutual
  private theorem expr_of_derives : ∀ {tokens : List Surface0.Token} {e : Surface0.Expr},
      Surface0.ExprDerives tokens e → ∃ e : Expr, vals0 e.values = tokens.map (·.value)
    | _, _, .expr head tail => by
      obtain ⟨a, ha⟩ := atom_of_derives head
      obtain ⟨e, he⟩ := tail_of_derives tail a
      exact ⟨e, by rw [he, ha, List.map_append]⟩
  private theorem tail_of_derives : ∀ {lhs : Surface0.Expr} {tokens : List Surface0.Token}
      {e : Surface0.Expr}, Surface0.TailDerives lhs tokens e →
      ∀ a : Atom, ∃ e : Expr, vals0 e.values = vals0 a.values ++ tokens.map (·.value)
    | _, _, _, .nil _, a => ⟨.atom a, by simp [Expr.values]⟩
    | _, _, _, .more head tail, a => by
      obtain ⟨b, hb⟩ := atom_of_derives head
      obtain ⟨e, he⟩ := tail_of_derives tail b
      refine ⟨.more a e, ?_⟩
      simp only [Expr.values, List.map_append, List.map_cons, he, hb]
      rfl
  private theorem atom_of_derives : ∀ {tokens : List Surface0.Token} {e : Surface0.Expr},
      Surface0.AtomDerives tokens e → ∃ a : Atom, vals0 a.values = tokens.map (·.value)
    | _, _, .integer n suffix _ => ⟨.leaf (.integer n suffix), rfl⟩
    | _, _, .local x _ => ⟨.leaf (.name x), rfl⟩
    | _, _, .group _ _ inner => by
      obtain ⟨e, he⟩ := expr_of_derives inner
      refine ⟨.group e, ?_⟩
      simp only [Atom.values, List.map_cons, List.map_append, he]
      rfl
end

private theorem body_of_derives {tokens : List Surface0.Token} {body : List Surface0.Statement}
    (h : Surface0.BodyDerives tokens body) :
    ∃ body : List Statement, vals0 (bodyValues body) = tokens.map (·.value) := by
  induction h with
  | nil => exact ⟨[], rfl⟩
  | ret _ _ value _ ih =>
    obtain ⟨e, he⟩ := expr_of_derives value
    obtain ⟨body, hb⟩ := ih
    refine ⟨.ret e :: body, ?_⟩
    simp only [bodyValues] at hb
    simp only [bodyValues, List.flatMap_cons, Statement.values, List.map_cons, List.map_append,
      he, hb, List.cons_append, List.append_assoc, List.nil_append]
    rfl
  | @bind _ _ _ _ x _ _ _ _ _ _ value _ ih =>
    obtain ⟨e, he⟩ := expr_of_derives value
    obtain ⟨body, hb⟩ := ih
    refine ⟨.bind x e :: body, ?_⟩
    simp only [bodyValues] at hb
    simp only [bodyValues, List.flatMap_cons, Statement.values, List.map_cons, List.map_append,
      he, hb, List.cons_append, List.append_assoc, List.nil_append]
    rfl

/-- A token value of a slice-0 program: neither a text, a byte nor a label literal. -/
private def Plain : TokenValue → Prop
  | .fixed kind _ => kind.HasPayload = false
  | .name _ | .integer .. => True
  | _ => False

mutual
  private theorem atom_plain : ∀ a : Atom, ∀ v ∈ a.values, Plain v
    | .leaf l => by cases l <;> simp [Atom.values, Leaf.value, Plain]
    | .group e => by
      have := expr_plain e
      simp only [Atom.values, List.mem_cons, List.mem_append, List.not_mem_nil, or_false]
      rintro v (rfl | h | rfl)
      · rfl
      · exact this v h
      · rfl
  private theorem expr_plain : ∀ e : Expr, ∀ v ∈ e.values, Plain v
    | .atom a => by simpa [Expr.values] using atom_plain a
    | .more a e => by
      have ha := atom_plain a
      have he := expr_plain e
      simp only [Expr.values, List.mem_cons, List.mem_append]
      rintro v (h | rfl | h)
      · exact ha v h
      · rfl
      · exact he v h
end

private theorem statement_plain (s : Statement) : ∀ v ∈ s.values, Plain v := by
  cases s with
  | ret e =>
    have := expr_plain e
    simp only [Statement.values, List.mem_cons, List.mem_append, List.not_mem_nil, or_false]
    rintro v (rfl | h | rfl) <;> first | rfl | exact this v h
  | bind x e =>
    have := expr_plain e
    simp only [Statement.values, List.mem_cons, List.mem_append, List.not_mem_nil, or_false]
    rintro v (rfl | rfl | rfl | rfl | rfl | h | rfl) <;> first | rfl | exact this v h | trivial

private theorem program_plain (p : Program) : ∀ v ∈ p.values, Plain v := by
  simp only [Program.values, bodyValues, List.mem_cons, List.mem_append, List.mem_flatMap,
    List.not_mem_nil, or_false]
  rintro v (rfl | rfl | rfl | rfl | rfl | rfl | rfl | ⟨s, -, h⟩ | rfl) <;>
    first | rfl | exact statement_plain s v h | trivial

private theorem plain_injective {a b : TokenValue} (plain : Plain b)
    (eq : toSurface0TokenValue a = toSurface0TokenValue b) : a = b := by
  cases a <;> cases b <;> simp_all [Plain, toSurface0TokenValue]
  all_goals (subst eq; contradiction)

private theorem vals0_injective : ∀ {xs ys : List TokenValue}, (∀ v ∈ ys, Plain v) →
    vals0 xs = vals0 ys → xs = ys
  | [], [], _, _ => rfl
  | x :: xs, y :: ys, plain, eq => by
    simp only [vals0, List.map_cons, List.cons.injEq] at eq
    rw [plain_injective (plain y (by simp)) eq.1,
      vals0_injective (fun v h => plain v (by simp [h])) eq.2]

/-- A token sequence whose lexical projection is a program's has the program's values. -/
theorem values_of_projection (p : Program) {values : List TokenValue}
    (eq : values.map toSurface0TokenValue = p.values.map toSurface0TokenValue) : values = p.values :=
  vals0_injective (program_plain p) eq

/-- Every program of the declarative grammar has the token values of a program tree. -/
theorem tree_of_surface {tokens : List SurfaceToken} {program : Surface0.Program}
    (h : Surface0.Derives (tokens.map toSurface0Token) program) :
    ∃ p : Program, tokens.map (·.value) = p.values := by
  generalize eq : tokens.map toSurface0Token = projected at h
  cases h with
  | @main body _ f _ _ _ _ _ _ _ _ statements =>
    obtain ⟨b, hb⟩ := body_of_derives statements
    refine ⟨⟨f, b⟩, vals0_injective (program_plain _) ?_⟩
    have := congrArg (List.map Surface0.Token.value) eq
    simp only [List.map_map, List.map_append, List.map_cons, ← hb] at this
    simp only [vals0, List.map_map, Program.values, List.map_cons, List.map_append]
    exact this

/-- Every slice-0 derivation's tree reads as a program with the derived token values. -/
theorem read_of_derives {tokens : List SurfaceToken} {tree : SyntaxTree} {steps : Nat}
    (h : Derives earlySharedGrammar slice0 earlySharedGrammar.start tokens (.inl tree) steps) :
    ∃ p : Program, readTree tree = some p ∧ tokens.map (·.value) = p.values := by
  obtain ⟨_, _, _, _, surface⟩ := earlyGrammar_slice0_decode_some h
  obtain ⟨p, eq⟩ := tree_of_surface surface
  obtain ⟨tree', _, derives, read⟩ := derives_of_values p eq
  cases (derives_unique (sliceParser slice0).table h derives).1
  exact ⟨p, read, eq⟩

/-- The grammar is unambiguous: a token sequence spells at most one tree. -/
theorem values_injective {p q : Program} (eq : p.values = q.values) : p = q := by
  let tokens : List SurfaceToken := p.values.map (⟨⟨⟨0⟩, 0, 0, 1, 1⟩, ·⟩)
  have values : tokens.map (·.value) = p.values := by
    simp [tokens, Function.comp_def]
  obtain ⟨_, _, dp, rp⟩ := derives_of_values p values
  obtain ⟨_, _, dq, rq⟩ := derives_of_values q (values.trans eq)
  cases (derives_unique (sliceParser slice0).table dp dq).1
  exact Option.some.inj (rp.symm.trans rq)

end Exhaustive.Grammar
