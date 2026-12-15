import ConcreteSpec.Proofs.Checker
import ConcreteSpec.Proofs.Basics
import ConcreteSpec.StageInterface

/-!
# Core-checking refusals of slice 0: an independent judgment

Surface preparation (`SurfacePreparation.prepareSurface0`, the specification's elaboration) turns
an accepted slice-0 surface program into a straight-line program `p : EarlyProgram` in A-normal
form. Core checking then runs `checkProgramWith policy` on `Slice0.toCore p.eraseLocations`: the
checked route with `ArithmeticPolicy.static`, the unchecked route with `.runtime`.

`CoreFirst policy Γ stmts ret rule` is the specification's verdict, stated without the checker:
the statements are visited in order, each accepted one through the declarative statement judgment
`StmtOkWith policy.permits` (which fixes the next context), and `rule` is the registered rule of
the first statement whose judgment fails, or of the return:

* `Core.Slice0Rules.LiteralTyped@1`: a literal the statement reads (`ExprLiteralTyped`) or the return
  reads (`AtomLiteralTyped`) does not fit `u8`;
* `Core.Slice0Rules.AdditionFits@1` (static policy only): the statement's literals fit, it adds the
  known values `a` and `b` of its operands (`knownAtom`, Q6.2), and `AdditionFits (a, b)` fails;
* `Core.Slice0Rules.LocalsUsed@1`: the return's literal fits and `LocalsUsed (Γ, ret)` fails at the
  return (the decisions' "statements left-to-right, then terminator discharge").

Theorems, for every program surface preparation produces (`Scoped`, from the scoping facts of
`SurfacePreparation.prepareSurface0_spec`; `scoped_of_prepared`):

* `check_first`: every refusal of `checkProgramWith policy` renders, at any location, under the
  rule `CoreFirst` selects; `rendered_first`: the registered renderer's cause cites that rule.
* `check_complete`: a program `CoreFirst` forbids under `rule` is refused by the checker under the
  same policy, with a refusal that renders under exactly `rule`.
* `CoreFirst.unique`: `CoreFirst` selects at most one rule.
* `CoreFirst.rule_cases`: it selects only the three rules above, so with `check_first` the
  checker's other rules (ownership rules, `ProgramPermitted@1`) are never reported on slice 0.
* `coreFirst_iff_not_admitted`: on the static policy, `CoreFirst` selects a rule exactly when
  `Core.Slice0Rules.Admitted` fails; `Admitted@1` is the conjunction the three rules refine.
-/

namespace Concrete.Frontend.CoreRefusals

open ConcreteSpec ConcreteSpec.StageInterface
open ConcreteSpec.Core (AList RuleId)
open ConcreteSpec.Admission (Reason Refusal Locus)
open ConcreteSpec.StageInterface.SurfacePreparation (atomBoundIn exprBoundIn)

/-! ## The judgment -/

/-- The literal an atom reads fits `u8` (`Core.Slice0Rules.LiteralTyped`); a local reads none. -/
def AtomLiteralTyped : Slice0.Atom → Prop
  | .lit n => Core.Slice0Rules.LiteralTyped n
  | .var _ => True

/-- Every literal an expression reads fits `u8`. -/
def ExprLiteralTyped : Slice0.Expr → Prop
  | .atom a => AtomLiteralTyped a
  | .add l r => AtomLiteralTyped l ∧ AtomLiteralTyped r

/-- The first operand of `e`, by read order, whose literal does not fit `u8`. -/
inductive FirstLiteral : Slice0.Expr → Nat → Prop
  | atom {a : Slice0.Atom} : ¬ AtomLiteralTyped a → FirstLiteral (.atom a) 0
  | left {l r : Slice0.Atom} : ¬ AtomLiteralTyped l → FirstLiteral (.add l r) 0
  | right {l r : Slice0.Atom} : AtomLiteralTyped l → ¬ AtomLiteralTyped r → FirstLiteral (.add l r) 1

/-- `rule` is the first Core rule the statements `stmts` and the return atom `ret` violate under
`policy`, entered with the context `Γ` at body position `position`: the statements before it are
accepted by the declarative judgment `StmtOkWith policy.permits`, in order. Within one statement
the literals come before the addition; at the return the literal comes before the unused locals.
The last index is the written occurrence that breaks the rule: the literal's operand (the first
one, `FirstLiteral`), the addition, or the return for an unused local. -/
inductive CoreFirst (policy : ArithmeticPolicy) :
    Nat → Ctx → List Slice0.Stmt → Slice0.Atom → RuleId → WrittenOccurrence → Prop
  | next {position : Nat} {Γ Γ₁ : Ctx} {s : Slice0.Stmt} {rest : List Slice0.Stmt} {ret : Slice0.Atom}
      {rule : RuleId} {occurrence : WrittenOccurrence} :
      StmtOkWith policy.permits [] Γ s.toCore Γ₁ →
      CoreFirst policy (position + 1) Γ₁ rest ret rule occurrence →
      CoreFirst policy position Γ (s :: rest) ret rule occurrence
  | literal {position slot : Nat} {Γ : Ctx} {s : Slice0.Stmt} {rest : List Slice0.Stmt}
      {ret : Slice0.Atom} :
      FirstLiteral s.e slot →
      CoreFirst policy position Γ (s :: rest) ret ⟨``Core.Slice0Rules.LiteralTyped, 1⟩
        (.operand position slot)
  | addition {position : Nat} {Γ : Ctx} {s : Slice0.Stmt} {rest : List Slice0.Stmt} {ret : Slice0.Atom}
      {l r : Slice0.Atom} {a b : Int} :
      policy = .static → s.e = .add l r → ExprLiteralTyped s.e →
      knownAtom Γ l.toCore = some (.int .u8 a) → knownAtom Γ r.toCore = some (.int .u8 b) →
      ¬ Core.Slice0Rules.AdditionFits (a, b) →
      CoreFirst policy position Γ (s :: rest) ret ⟨``Core.Slice0Rules.AdditionFits, 1⟩ (.operation position)
  | returnLiteral {position : Nat} {Γ : Ctx} {ret : Slice0.Atom} :
      ¬ AtomLiteralTyped ret →
      CoreFirst policy position Γ [] ret ⟨``Core.Slice0Rules.LiteralTyped, 1⟩ (.operand position 0)
  | unused {position : Nat} {Γ : Ctx} {ret : Slice0.Atom} :
      AtomLiteralTyped ret → ¬ Core.Slice0Rules.LocalsUsed (Γ, ret) →
      CoreFirst policy position Γ [] ret ⟨``Core.Slice0Rules.LocalsUsed, 1⟩ (.operation position)

theorem FirstLiteral.not_typed {e : Slice0.Expr} {slot : Nat} (first : FirstLiteral e slot) :
    ¬ ExprLiteralTyped e := by
  cases first with
  | atom bad => exact bad
  | left bad => exact fun typed => bad typed.1
  | right _ bad => exact fun typed => bad typed.2

theorem FirstLiteral.unique {e : Slice0.Expr} {slot slot' : Nat} (first : FirstLiteral e slot)
    (first' : FirstLiteral e slot') : slot = slot' := by
  cases first <;> cases first' <;> first | rfl | contradiction

/-- The rule the checker's refusal `refusal` of a slice-0 program renders under, at any location. -/
def RendersUnder (refusal : Refusal) (rule : RuleId) : Prop :=
  ∀ primary related, (RefusalCause.core .slice0 primary related refusal).rule = rule

/-- The statements bind fresh locals and read only bound ones; the return reads a bound local. -/
def Scoped : List Var → List Slice0.Stmt → Slice0.Atom → Prop
  | bound, [], ret => atomBoundIn bound ret
  | bound, s :: rest, ret => s.x ∉ bound ∧ exprBoundIn bound s.e ∧ Scoped (s.x :: bound) rest ret

/-- The contexts slice-0 statements build: every binding is a live `u8` local, and under the
static policy its value is known and fits `u8`. -/
def Slice0Ctx (policy : ArithmeticPolicy) (Γ : Ctx) : Prop :=
  ∀ b ∈ Γ, b.2.ty = .scalar (.int .u8) ∧ b.2.live = true ∧
    (policy = .static → ∃ v, b.2.known = some (.int .u8 v) ∧ IntTy.u8.inRange v = true)

/-! ## Context facts -/

private theorem lookup_none_of_not_mem {Γ : Ctx} {x : Var} (h : x ∉ List.map Prod.fst Γ) :
    AList.lookup Γ x = none := by
  cases look : AList.lookup Γ x with
  | none => rfl
  | some e => exact (h (List.mem_map.mpr ⟨(x, e), AList.lookup_mem look, rfl⟩)).elim

private theorem lookup_of_mem {Γ : Ctx} {x : Var} (h : x ∈ List.map Prod.fst Γ) :
    ∃ e, AList.lookup Γ x = some e := by
  obtain ⟨⟨k, v⟩, mem, same⟩ := List.mem_map.mp h
  cases same
  exact AList.lookup_isSome_of_mem mem

private theorem keys_update {Γ : Ctx} {x : Var} {f : Entry → Entry} :
    List.map Prod.fst (AList.update Γ x f) = List.map Prod.fst Γ := by
  have same := congrArg (List.map Prod.fst) (AList.map_update (fun _ => ()) f (fun _ => rfl) Γ x)
  simpa [AList.map, List.map_map, Function.comp_def] using same

private theorem mem_update {Γ : Ctx} {x : Var} {f : Entry → Entry} {b : Var × Entry}
    (mem : b ∈ AList.update Γ x f) : b ∈ Γ ∨ ∃ e, (b.1, e) ∈ Γ ∧ b.2 = f e := by
  induction Γ with
  | nil => exact (nomatch mem)
  | cons c rest ih =>
    obtain ⟨k, v⟩ := c
    rw [AList.update_cons] at mem
    by_cases same : k = x
    · rw [ite_eq_left same] at mem
      rcases List.mem_cons.mp mem with rfl | tail
      · exact .inr ⟨v, List.mem_cons_self, rfl⟩
      · exact .inl (List.mem_cons_of_mem _ tail)
    · rw [ite_eq_right same] at mem
      rcases List.mem_cons.mp mem with rfl | tail
      · exact .inl List.mem_cons_self
      · rcases ih tail with old | ⟨e, old, eq⟩
        · exact .inl (List.mem_cons_of_mem _ old)
        · exact .inr ⟨e, List.mem_cons_of_mem _ old, eq⟩

private theorem slice0Ctx_mark {policy : ArithmeticPolicy} {Γ : Ctx} (hΓ : Slice0Ctx policy Γ)
    (x : Var) : Slice0Ctx policy (ctxMark Γ x false) := by
  intro b mem
  rcases mem_update mem with old | ⟨e, old, eq⟩
  · exact hΓ b old
  · obtain ⟨ty, live, known⟩ := hΓ _ old
    rw [eq]
    refine ⟨ty, ?_, known⟩
    show e.live && !false = true
    rw [show e.live = true from live]
    rfl

private theorem useAtom_inv {policy : ArithmeticPolicy} {Γ Γ' : Ctx} {a : Atom}
    (h : UseAtom [] Γ a Γ') (hΓ : Slice0Ctx policy Γ) :
    Slice0Ctx policy Γ' ∧ List.map Prod.fst Γ' = List.map Prod.fst Γ := by
  cases h with
  | int | bool => exact ⟨hΓ, rfl⟩
  | copy => exact ⟨slice0Ctx_mark hΓ _, keys_update⟩
  | move found _ notCopy =>
    obtain ⟨ty, -, -⟩ := hΓ _ (AList.lookup_mem found)
    rw [ty] at notCopy
    cases notCopy

private theorem uses_inv {policy : ArithmeticPolicy} {Γ Γ' : Ctx} {e : Slice0.Expr}
    (h : Uses [] Γ e.toCore Γ') (hΓ : Slice0Ctx policy Γ) :
    Slice0Ctx policy Γ' ∧ List.map Prod.fst Γ' = List.map Prod.fst Γ := by
  cases e with
  | atom a =>
    cases h with
    | atom use => exact useAtom_inv use hΓ
  | add l r =>
    cases h with
    | add left right =>
      obtain ⟨h₁, k₁⟩ := useAtom_inv left hΓ
      obtain ⟨h₂, k₂⟩ := useAtom_inv right h₁
      exact ⟨h₂, k₂.trans k₁⟩

/-! ## The rule judgments on `u8` values -/

private theorem u8_inRange {n : Int} : IntTy.u8.inRange n = true ↔ 0 ≤ n ∧ n ≤ 255 := by
  have low : IntTy.u8.min = 0 := by decide
  have high : IntTy.u8.max = 255 := by decide
  simp [IntTy.inRange, low, high]

private theorem literalTyped_iff {n : Nat} : Core.Slice0Rules.LiteralTyped n ↔ IntTy.u8.inRange n = true := by
  constructor
  · intro h
    cases h with
    | int fits => exact fits
  · exact fun fits => .int fits

private theorem core_u8_inRange {n : Int} : Core.IntTy.u8.InRange n ↔ 0 ≤ n ∧ n ≤ 255 := by
  have low : Core.IntTy.u8.min = 0 := by decide
  have high : Core.IntTy.u8.max = 255 := by decide
  rw [Core.IntTy.InRange, low, high]

private theorem additionFits_iff {a b : Int} :
    Core.Slice0Rules.AdditionFits (a, b) ↔ (0 ≤ a ∧ a ≤ 255) ∧ (0 ≤ b ∧ b ≤ 255) ∧ a + b ≤ 255 := by
  show (Core.IntTy.u8.InRange a ∧ Core.IntTy.u8.InRange b ∧
    Core.checked .u8 .add a b = .ok (a + b)) ↔ _
  rw [core_u8_inRange, core_u8_inRange, Core.checked, Core.inRangeOr]
  by_cases fits : Core.IntTy.u8.InRange (a + b)
  · have sum := core_u8_inRange.mp fits
    simp only [fits, ↓reduceIte]
    exact ⟨fun ⟨ha, hb, _⟩ => ⟨ha, hb, sum.2⟩, fun ⟨ha, hb, _⟩ => ⟨ha, hb, by trivial⟩⟩
  · simp only [fits, ↓reduceIte, reduceCtorEq, and_false, false_iff, not_and]
    intro ha hb sum
    exact fits (core_u8_inRange.mpr ⟨by omega, sum⟩)

/-! ## The declarative statement judgment on slice-0 statements -/

private theorem stmtOk_cases {ev : Ctx → Expr → Bool} {Γ Γ₁ : Ctx} {s : Slice0.Stmt}
    (h : StmtOkWith ev [] Γ s.toCore Γ₁) :
    HasType [] (Ctx.tys Γ) s.e.toCore (.scalar (.int .u8)) ∧ ev Γ s.e.toCore = true ∧
      ∃ Γ', Uses [] Γ s.e.toCore Γ' ∧ Γ₁ = (s.x, ⟨.scalar (.int .u8), true, false,
        knownExpr Γ s.e.toCore, knownFields Γ s.e.toCore⟩) :: Γ' := by
  change StmtOkWith ev [] Γ (.let_ (.name s.x) (.scalar (.int .u8)) s.e.toCore) Γ₁ at h
  cases h with
  | let_ ty evidence uses _ => exact ⟨ty, evidence, _, uses, rfl⟩

private theorem atomTy_literal {Γ : TyCtx} {a : Slice0.Atom} {t : IntTy}
    (h : AtomTy Γ a.toCore (.int t)) : AtomLiteralTyped a := by
  cases a with
  | lit n =>
    change AtomTy Γ (.int .u8 n) (.int t) at h
    cases h with
    | int fits => exact .int fits
  | var _ => trivial

/-- A typed slice-0 expression reads only literals that fit. -/
private theorem hasType_literals {Γ : TyCtx} {e : Slice0.Expr}
    (h : HasType [] Γ e.toCore (.scalar (.int .u8))) : ExprLiteralTyped e := by
  cases e with
  | atom a =>
    cases a with
    | lit n =>
      change HasType [] Γ (.atom (.int .u8 n)) _ at h
      cases h with
      | int fits => exact .int fits
    | var _ => trivial
  | add l r =>
    change HasType [] Γ (.add l.toCore r.toCore) _ at h
    cases h with
    | add left right => exact ⟨atomTy_literal left, atomTy_literal right⟩

private theorem bound_of_lookup {Γ : Ctx} {x : Var} {e : Entry} (h : AList.lookup Γ x = some e) :
    x ∈ List.map Prod.fst Γ :=
  List.mem_map.mpr ⟨_, AList.lookup_mem h, rfl⟩

private theorem tys_lookup {Γ : Ctx} {x : Var} {t : Ty} (h : AList.lookup (Ctx.tys Γ) x = some t) :
    ∃ e, AList.lookup Γ x = some e ∧ e.ty = t := by
  rw [Ctx.tys, AList.lookup_map] at h
  cases found : AList.lookup Γ x with
  | none => rw [found] at h; cases h
  | some e => rw [found] at h; exact ⟨e, rfl, Option.some.inj h⟩

/-- An atom a typed expression reads is bound. -/
private theorem atomTy_bound {Γ : Ctx} {a : Slice0.Atom} {t : IntTy}
    (h : AtomTy (Ctx.tys Γ) a.toCore (.int t)) : atomBoundIn (List.map Prod.fst Γ) a := by
  cases a with
  | lit _ => trivial
  | var x =>
    change AtomTy (Ctx.tys Γ) (.copy x) (.int t) at h
    cases h with
    | copy found =>
      obtain ⟨e, look, -⟩ := tys_lookup found
      exact bound_of_lookup look

/-- In a static slice-0 context, a bound atom whose literal fits has a known `u8` value, which is
also its exact bound. -/
private theorem atom_value {Γ : Ctx} {a : Slice0.Atom} (hΓ : Slice0Ctx .static Γ)
    (bound : atomBoundIn (List.map Prod.fst Γ) a) (typed : AtomLiteralTyped a) :
    ∃ v, knownAtom Γ a.toCore = some (.int .u8 v) ∧ atomBounds Γ a.toCore = some (.u8, v, v) ∧
      IntTy.u8.inRange v = true := by
  cases a with
  | lit n => exact ⟨n, rfl, rfl, literalTyped_iff.mp typed⟩
  | var x =>
    obtain ⟨e, look⟩ := lookup_of_mem bound
    obtain ⟨ty, -, known⟩ := hΓ _ (AList.lookup_mem look)
    obtain ⟨v, kv, fits⟩ := known rfl
    change e.ty = _ at ty
    change e.known = _ at kv
    refine ⟨v, ?_, ?_, fits⟩
    · simp [Slice0.Atom.toCore, knownAtom, look, kv]
    · simp [Slice0.Atom.toCore, atomBounds, look, ty, kv]

/-- With exact `u8` bounds on its operands, an addition is admitted exactly when
`Core.Slice0Rules.AdditionFits` holds of their values. -/
private theorem admitted_iff {Γ : Ctx} {l r : Atom} {a b : Int}
    (hl : atomBounds Γ l = some (.u8, a, a)) (hr : atomBounds Γ r = some (.u8, b, b))
    (fa : IntTy.u8.inRange a = true) (fb : IntTy.u8.inRange b = true) :
    admitted Γ (.add l r) = true ↔ Core.Slice0Rules.AdditionFits (a, b) := by
  rw [additionFits_iff]
  have ha := u8_inRange.mp fa
  have hb := u8_inRange.mp fb
  have low : IntTy.u8.min = 0 := by decide
  have high : IntTy.u8.max = 255 := by decide
  simp only [admitted, hl, hr, decide_eq_true_eq, low, high, true_and]
  constructor
  · intro sum
    exact ⟨ha, hb, by omega⟩
  · rintro ⟨-, -, sum⟩
    exact ⟨by omega, sum⟩

/-- An accepted statement keeps the context a slice-0 context and binds its name. -/
private theorem stmtOk_slice0Ctx {policy : ArithmeticPolicy} {Γ Γ₁ : Ctx} {s : Slice0.Stmt}
    (h : StmtOkWith policy.permits [] Γ s.toCore Γ₁) (hΓ : Slice0Ctx policy Γ) :
    Slice0Ctx policy Γ₁ ∧ List.map Prod.fst Γ₁ = s.x :: List.map Prod.fst Γ := by
  obtain ⟨ty, evidence, Γ', uses, rfl⟩ := stmtOk_cases h
  obtain ⟨inv, keys⟩ := uses_inv uses hΓ
  refine ⟨?_, by rw [List.map_cons, keys]⟩
  intro b mem
  rcases List.mem_cons.mp mem with rfl | old
  · refine ⟨rfl, rfl, fun static => ?_⟩
    subst static
    have typed := hasType_literals ty
    cases e : s.e with
    | atom a =>
      rw [e] at ty typed
      have bound : atomBoundIn (List.map Prod.fst Γ) a := by
        cases a with
        | lit _ => trivial
        | var x =>
          change HasType [] (Ctx.tys Γ) (.atom (.copy x)) _ at ty
          cases ty with
          | copy found =>
            obtain ⟨e, look, -⟩ := tys_lookup found
            exact bound_of_lookup look
      obtain ⟨v, known, -, fits⟩ := atom_value hΓ bound typed
      exact ⟨v, by simp [Slice0.Expr.toCore, knownExpr, known], fits⟩
    | add l r =>
      rw [e] at ty typed evidence
      change HasType [] (Ctx.tys Γ) (.add l.toCore r.toCore) _ at ty
      cases ty with
      | add left right =>
        obtain ⟨a, ka, ba, fa⟩ := atom_value hΓ (atomTy_bound left) typed.1
        obtain ⟨b, kb, bb, fb⟩ := atom_value hΓ (atomTy_bound right) typed.2
        have fits := (additionFits_iff.mp ((admitted_iff ba bb fa fb).mp evidence))
        refine ⟨a + b, ?_, u8_inRange.mpr ⟨by omega, by omega⟩⟩
        simp [Slice0.Expr.toCore, knownExpr, ka, kb, u8_inRange]
        omega
  · exact inv b old

/-- The declarative statement judgment is deterministic: the checker computes its context. -/
private theorem stmtOk_unique {ev : Ctx → Expr → Bool} {Γ Γ₁ Γ₂ : Ctx} {s : Stmt}
    (h₁ : StmtOkWith ev [] Γ s Γ₁) (h₂ : StmtOkWith ev [] Γ s Γ₂) : Γ₁ = Γ₂ :=
  Except.ok.inj ((checkStmtWith_iff.mpr h₁).symm.trans (checkStmtWith_iff.mpr h₂))

/-! ## Exclusion and uniqueness -/

/-- A literal that does not fit excludes the statement judgment. -/
private theorem not_stmtOk_of_literal {ev : Ctx → Expr → Bool} {Γ Γ₁ : Ctx} {s : Slice0.Stmt}
    (h : StmtOkWith ev [] Γ s.toCore Γ₁) (bad : ¬ ExprLiteralTyped s.e) : False :=
  bad (hasType_literals (stmtOk_cases h).1)

/-- An addition whose known operand values fail `AdditionFits` excludes the static statement
judgment. -/
private theorem not_stmtOk_of_addition {Γ Γ₁ : Ctx} {s : Slice0.Stmt} {l r : Slice0.Atom} {a b : Int}
    (hΓ : Slice0Ctx .static Γ) (h : StmtOkWith ArithmeticPolicy.static.permits [] Γ s.toCore Γ₁)
    (shape : s.e = .add l r) (typed : ExprLiteralTyped s.e)
    (ka : knownAtom Γ l.toCore = some (.int .u8 a)) (kb : knownAtom Γ r.toCore = some (.int .u8 b))
    (bad : ¬ Core.Slice0Rules.AdditionFits (a, b)) : False := by
  obtain ⟨ty, evidence, -⟩ := stmtOk_cases h
  rw [shape] at ty typed evidence
  change HasType [] (Ctx.tys Γ) (.add l.toCore r.toCore) _ at ty
  cases ty with
  | add left right =>
    obtain ⟨a', ka', ba, fa⟩ := atom_value hΓ (atomTy_bound left) typed.1
    obtain ⟨b', kb', bb, fb⟩ := atom_value hΓ (atomTy_bound right) typed.2
    rw [ka] at ka'
    rw [kb] at kb'
    cases ka'
    cases kb'
    exact bad ((admitted_iff ba bb fa fb).mp evidence)

/-- The body judgment excludes every rule `CoreFirst` could select. -/
theorem not_coreFirst_of_bodyOk {policy : ArithmeticPolicy} {Γ : Ctx} {stmts : List Slice0.Stmt}
    {ret : Slice0.Atom} {rule : RuleId} {position : Nat} {occurrence : WrittenOccurrence}
    (hΓ : Slice0Ctx policy Γ)
    (body : BodyOkWith policy.permits [] Γ (stmts.map Slice0.Stmt.toCore) (.ret ret.toCore)) :
    ¬ CoreFirst policy position Γ stmts ret rule occurrence := fun first => by
  induction first with
  | next ok _ ih =>
    cases body with
    | cons ok' rest =>
      cases stmtOk_unique ok ok'
      exact ih (stmtOk_slice0Ctx ok hΓ).1 rest
  | literal bad =>
    cases body with
    | cons ok _ => exact not_stmtOk_of_literal ok bad.not_typed
  | addition static shape typed ka kb bad =>
    subst static
    cases body with
    | cons ok _ => exact not_stmtOk_of_addition hΓ ok shape typed ka kb bad
  | returnLiteral bad =>
    cases body with
    | ret ty _ _ => exact bad (hasType_literals (e := .atom _) ty)
  | unused _ bad =>
    cases body with
    | ret _ uses discharged => exact bad ⟨_, uses, discharged⟩

/-- **The judgment selects at most one rule, at one occurrence,** on a slice-0 context. -/
theorem CoreFirst.unique {policy : ArithmeticPolicy} {Γ : Ctx} {stmts : List Slice0.Stmt}
    {ret : Slice0.Atom} {rule rule' : RuleId} {position : Nat}
    {occurrence occurrence' : WrittenOccurrence} (hΓ : Slice0Ctx policy Γ)
    (first : CoreFirst policy position Γ stmts ret rule occurrence)
    (first' : CoreFirst policy position Γ stmts ret rule' occurrence') :
    rule = rule' ∧ occurrence = occurrence' := by
  induction first with
  | next ok _ ih =>
    cases first' with
    | next ok' rest' =>
      cases stmtOk_unique ok ok'
      exact ih (stmtOk_slice0Ctx ok hΓ).1 rest'
    | literal bad => exact (not_stmtOk_of_literal ok bad.not_typed).elim
    | addition static shape typed ka kb bad =>
      subst static
      exact (not_stmtOk_of_addition hΓ ok shape typed ka kb bad).elim
  | literal bad =>
    cases first' with
    | next ok' _ => exact (not_stmtOk_of_literal ok' bad.not_typed).elim
    | literal bad' => exact ⟨rfl, by rw [bad.unique bad']⟩
    | addition _ _ typed => exact (bad.not_typed typed).elim
  | addition static shape typed ka kb bad =>
    cases first' with
    | next ok' _ =>
      subst static
      exact (not_stmtOk_of_addition hΓ ok' shape typed ka kb bad).elim
    | literal bad' => exact (bad'.not_typed typed).elim
    | addition => exact ⟨rfl, rfl⟩
  | returnLiteral bad =>
    cases first' with
    | returnLiteral => exact ⟨rfl, rfl⟩
    | unused typed _ => exact (bad typed).elim
  | unused typed _ =>
    cases first' with
    | returnLiteral bad => exact (bad typed).elim
    | unused => exact ⟨rfl, rfl⟩

/-! ## The checker on slice-0 statements -/

/-- A bound atom of a slice-0 context is read without refusal. -/
private theorem useAtom_ok {policy : ArithmeticPolicy} {Γ : Ctx} {a : Slice0.Atom}
    (hΓ : Slice0Ctx policy Γ) (bound : atomBoundIn (List.map Prod.fst Γ) a) :
    ∃ Γ', useAtom [] Γ a.toCore = .ok Γ' ∧ UseAtom [] Γ a.toCore Γ' := by
  cases a with
  | lit n => exact ⟨Γ, rfl, .int⟩
  | var x =>
    obtain ⟨e, look⟩ := lookup_of_mem bound
    obtain ⟨ty, live, -⟩ := hΓ _ (AList.lookup_mem look)
    change e.ty = _ at ty
    change e.live = _ at live
    have copy : e.ty.isCopy [] = true := by rw [ty]; rfl
    refine ⟨ctxMark Γ x false, ?_, .copy look live copy⟩
    simp [Slice0.Atom.toCore, useAtom, look, live, copy]

/-- The checker types an operand of a sum in a slice-0 context: `u8`, or the literal's refusal. -/
private theorem inferAddOperand_slice0 {policy : ArithmeticPolicy} {Γ : Ctx} {a : Slice0.Atom}
    (hΓ : Slice0Ctx policy Γ) (bound : atomBoundIn (List.map Prod.fst Γ) a) :
    (AtomLiteralTyped a ∧ inferAddOperand (Ctx.tys Γ) a.toCore = .ok .u8) ∨
    (¬ AtomLiteralTyped a ∧ ∃ n : Nat, inferAddOperand (Ctx.tys Γ) a.toCore =
      .error (.additionOperandType (.int .u8 n) (.atomFailure (.outOfRange .u8 n)))) := by
  cases a with
  | lit n =>
    by_cases fits : IntTy.u8.inRange n = true
    · exact .inl ⟨literalTyped_iff.mpr fits, by simp [Slice0.Atom.toCore, inferAddOperand, inferAtomType, fits]⟩
    · refine .inr ⟨fun typed => fits (literalTyped_iff.mp typed), n, ?_⟩
      simp [Slice0.Atom.toCore, inferAddOperand, inferAtomType, fits]
  | var x =>
    obtain ⟨e, look⟩ := lookup_of_mem bound
    obtain ⟨ty, -, -⟩ := hΓ _ (AList.lookup_mem look)
    change e.ty = _ at ty
    refine .inl ⟨trivial, ?_⟩
    simp [Slice0.Atom.toCore, inferAddOperand, inferAtomType, Ctx.tys, AList.lookup_map, look, ty]

/-- **One statement.** On a slice-0 context, a scoped statement the checker refuses is refused under
the rule `CoreFirst` selects for it, at the occurrence it selects. -/
private theorem check_stmt {policy : ArithmeticPolicy} {Γ : Ctx} {s : Slice0.Stmt}
    {rest : List Slice0.Stmt} {ret : Slice0.Atom} {locus : Locus} {reason : Reason}
    (position : Nat) (hΓ : Slice0Ctx policy Γ)
    (fresh : s.x ∉ List.map Prod.fst Γ) (bound : exprBoundIn (List.map Prod.fst Γ) s.e)
    (refused : checkStmtWith policy.permits [] Γ s.toCore = .error (locus, reason)) :
    ∃ rule, CoreFirst policy position Γ (s :: rest) ret rule
        (primaryOccurrence (.atPosition position locus reason)) ∧
      RendersUnder (.atPosition position locus reason) rule := by
  have hf : Fresh Γ s.x := lookup_none_of_not_mem fresh
  obtain ⟨x, e⟩ := s
  cases e with
  | atom a =>
    cases a with
    | lit n =>
      by_cases fits : IntTy.u8.inRange n = true
      · cases policy <;>
          simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore, checkStmtWith, hf,
            checkStmtExprWith, requireExprType, inferExprType, inferAtomType, fits, Expr.atoms,
            readAtoms, useAtom, ArithmeticPolicy.permits, admitted, Except.mapError, bind,
            Except.bind] at refused
      · simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore, checkStmtWith, hf,
          checkStmtExprWith, requireExprType, inferExprType, inferAtomType, fits, Except.mapError,
          bind, Except.bind] at refused
        obtain ⟨rfl, rfl⟩ := refused
        exact ⟨_, .literal (.atom fun typed => fits (literalTyped_iff.mp typed)), fun _ _ => rfl⟩
    | var y =>
      obtain ⟨entry, look⟩ := lookup_of_mem (show y ∈ List.map Prod.fst Γ from bound)
      obtain ⟨ty, -, -⟩ := hΓ _ (AList.lookup_mem look)
      change entry.ty = _ at ty
      obtain ⟨Γ', used, -⟩ := useAtom_ok hΓ (a := .var y) bound
      change useAtom [] Γ (.copy y) = _ at used
      cases policy <;>
        simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore, checkStmtWith, hf,
          checkStmtExprWith, requireExprType, inferExprType, inferAtomType, Ctx.tys,
          AList.lookup_map, look, ty, Expr.atoms, readAtoms, used, ArithmeticPolicy.permits,
          admitted, Except.mapError, bind, Except.bind] at refused
  | add l r =>
    obtain ⟨boundL, boundR⟩ := bound
    rcases inferAddOperand_slice0 hΓ boundL with ⟨typedL, okL⟩ | ⟨badL, n, errL⟩
    · rcases inferAddOperand_slice0 hΓ boundR with ⟨typedR, okR⟩ | ⟨badR, n, errR⟩
      · obtain ⟨Γ₁, usedL, useL⟩ := useAtom_ok hΓ boundL
        have inv₁ := useAtom_inv useL hΓ
        obtain ⟨Γ₂, usedR, -⟩ := useAtom_ok inv₁.1 (by rw [inv₁.2]; exact boundR)
        cases policy with
        | runtime =>
          simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, checkStmtWith, hf, checkStmtExprWith,
            requireExprType, inferExprType, okL, okR, Expr.atoms, readAtoms, usedL, usedR,
            ArithmeticPolicy.permits, Except.mapError, bind, Except.bind] at refused
        | static =>
          cases evidence : admitted Γ (.add l.toCore r.toCore) with
          | true =>
            simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, checkStmtWith, hf, checkStmtExprWith,
              requireExprType, inferExprType, okL, okR, Expr.atoms, readAtoms, usedL, usedR,
              ArithmeticPolicy.permits, evidence, Except.mapError, bind, Except.bind] at refused
          | false =>
            simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, checkStmtWith, hf, checkStmtExprWith,
              requireExprType, inferExprType, okL, okR, Expr.atoms, readAtoms, usedL, usedR,
              ArithmeticPolicy.permits, evidence, Except.mapError, bind, Except.bind] at refused
            obtain ⟨rfl, rfl⟩ := refused
            obtain ⟨a, ka, ba, fa⟩ := atom_value hΓ boundL typedL
            obtain ⟨b, kb, bb, fb⟩ := atom_value hΓ boundR typedR
            refine ⟨_, .addition rfl rfl ⟨typedL, typedR⟩ ka kb fun fits => ?_, fun _ _ => rfl⟩
            rw [(admitted_iff ba bb fa fb).mpr fits] at evidence
            cases evidence
      · simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, checkStmtWith, hf, checkStmtExprWith,
          requireExprType, inferExprType, okL, errR, Except.mapError, bind, Except.bind] at refused
        obtain ⟨rfl, rfl⟩ := refused
        exact ⟨_, .literal (.right typedL badR), fun _ _ => rfl⟩
    · simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, checkStmtWith, hf, checkStmtExprWith,
        requireExprType, inferExprType, errL, Except.mapError, bind, Except.bind] at refused
      obtain ⟨rfl, rfl⟩ := refused
      exact ⟨_, .literal (.left badL), fun _ _ => rfl⟩

/-- At a return, the checker's discharge refuses a slice-0 context only for an unused local
(every slice-0 local is `u8`, so Copy). -/
private theorem finishChecks_unused {policy : ArithmeticPolicy} {Γ : Ctx} {reason : Reason}
    (hΓ : Slice0Ctx policy Γ) (refused : finishChecks [] true Γ = .error reason) :
    ∃ x, reason = .unusedBinding x := by
  induction Γ with
  | nil => cases refused
  | cons b rest ih =>
    obtain ⟨x, e⟩ := b
    obtain ⟨ty, -, -⟩ := hΓ _ List.mem_cons_self
    change e.ty = _ at ty
    have copy : e.ty.isCopy [] = true := by rw [ty]; rfl
    by_cases used : e.used = true
    · simp only [finishChecks, copy, used, Bool.not_true, Bool.and_false, Bool.false_and,
        Bool.false_eq_true, ↓reduceIte] at refused
      exact ih (fun b mem => hΓ b (List.mem_cons_of_mem _ mem)) refused
    · simp only [finishChecks, copy, used, Bool.not_true, Bool.and_false, Bool.false_and,
        Bool.false_eq_true, ↓reduceIte, Except.error.injEq] at refused
      exact ⟨x, refused.symm⟩

/-- **The return.** On a slice-0 context, a bound return atom the checker refuses is refused under
the rule `CoreFirst` selects at the return, at the occurrence it selects. -/
private theorem check_return {policy : ArithmeticPolicy} {Γ : Ctx} {ret : Slice0.Atom}
    {locus : Locus} {reason : Reason}
    (position : Nat) (hΓ : Slice0Ctx policy Γ) (bound : atomBoundIn (List.map Prod.fst Γ) ret)
    (refused : checkEnd [] Γ (.ret ret.toCore) = .error (locus, reason)) :
    ∃ rule, CoreFirst policy position Γ [] ret rule
        (primaryOccurrence (.atPosition position locus reason)) ∧
      RendersUnder (.atPosition position locus reason) rule := by
  have typedRet : AtomLiteralTyped ret →
      HasType [] (Ctx.tys Γ) (.atom ret.toCore) (.scalar (.int .u8)) ∧
      requireExprType [] (Ctx.tys Γ) (.scalar (.int .u8)) (.atom ret.toCore) = .ok () := by
    intro typed
    cases ret with
    | lit n =>
      have fits := literalTyped_iff.mp typed
      exact ⟨.int fits, by simp [Slice0.Atom.toCore, requireExprType, inferExprType, inferAtomType,
        fits, Except.mapError, bind, Except.bind]⟩
    | var y =>
      obtain ⟨e, look⟩ := lookup_of_mem (show y ∈ List.map Prod.fst Γ from bound)
      obtain ⟨ty, -, -⟩ := hΓ _ (AList.lookup_mem look)
      change e.ty = _ at ty
      have tys : AList.lookup (Ctx.tys Γ) y = some (.scalar (.int .u8)) := by
        rw [Ctx.tys, AList.lookup_map, look, Option.map_some, ty]
      exact ⟨.copy tys, by simp [Slice0.Atom.toCore, requireExprType, inferExprType, inferAtomType,
        tys, Except.mapError, bind, Except.bind]⟩
  by_cases typed : AtomLiteralTyped ret
  · obtain ⟨ty, required⟩ := typedRet typed
    obtain ⟨Γ', used, use⟩ := useAtom_ok hΓ bound
    have ending := refused
    cases discharge : finishChecks [] true Γ' with
    | ok _ =>
      simp [checkEnd, required, used, discharge, Except.mapError, bind, Except.bind] at refused
    | error r =>
      simp [checkEnd, required, used, discharge, Except.mapError, bind, Except.bind] at refused
      obtain ⟨rfl, rfl⟩ := refused
      obtain ⟨x, rfl⟩ := finishChecks_unused (useAtom_inv use hΓ).1 discharge
      refine ⟨_, .unused typed fun ⟨final, uses, discharged⟩ => ?_, fun _ _ => rfl⟩
      rw [checkEndWith_iff (evidence := policy.permits) |>.mpr (.ret ty uses discharged)] at ending
      cases ending
  · cases ret with
    | var _ => exact (typed trivial).elim
    | lit n =>
      have fits : ¬ IntTy.u8.inRange n = true := fun fits => typed (literalTyped_iff.mpr fits)
      simp [checkEnd, Slice0.Atom.toCore, requireExprType, inferExprType, inferAtomType, fits,
        Except.mapError, bind, Except.bind] at refused
      obtain ⟨rfl, rfl⟩ := refused
      exact ⟨_, .returnLiteral typed, fun _ _ => rfl⟩

private theorem check_body {policy : ArithmeticPolicy} {Γ : Ctx} {pos : Nat}
    {stmts : List Slice0.Stmt} {ret : Slice0.Atom} {refusal : Refusal}
    (hΓ : Slice0Ctx policy Γ) (scope : Scoped (List.map Prod.fst Γ) stmts ret)
    (refused : checkCoreBodyWith policy [] Γ pos (stmts.map Slice0.Stmt.toCore) (.ret ret.toCore) =
      .error refusal) :
    ∃ rule, CoreFirst policy pos Γ stmts ret rule (primaryOccurrence refusal) ∧
      RendersUnder refusal rule := by
  induction stmts generalizing Γ pos with
  | nil =>
    simp only [List.map_nil, checkCoreBodyWith] at refused
    split at refused
    · cases refused
    · rename_i locus reason ending
      cases refused
      exact check_return pos hΓ scope ending
  | cons s rest ih =>
    obtain ⟨fresh, bound, scopedRest⟩ := scope
    simp only [List.map_cons, checkCoreBodyWith] at refused
    split at refused
    · rename_i locus reason stmt
      cases refused
      exact check_stmt (rest := rest) (ret := ret) pos hΓ fresh bound stmt
    · rename_i Γ₁ stmt
      split at refused
      · rename_i refusal' tail
        cases refused
        have ok := checkStmtWith_iff.mp stmt
        obtain ⟨inv, keys⟩ := stmtOk_slice0Ctx ok hΓ
        obtain ⟨rule, first, renders⟩ := ih inv (by rw [keys]; exact scopedRest) tail
        exact ⟨rule, .next ok first, renders⟩
      · cases refused

/-! ## Programs surface preparation produces -/

private theorem atomBoundIn_mono {xs ys : List Var} {a : Slice0.Atom} (sub : ∀ v ∈ xs, v ∈ ys)
    (h : atomBoundIn xs a) : atomBoundIn ys a := by
  cases a with
  | lit _ => trivial
  | var v => exact sub v h

private theorem scoped_of_wellScoped {bound : List Var} {bs : List LocatedBinding} {ret : Slice0.Atom}
    (wf : SurfacePreparation.BindingsWellScoped bound bs)
    (reads : atomBoundIn (bs.map (·.statement.x) ++ bound) ret) :
    Scoped bound (bs.map (·.statement)) ret := by
  induction bs generalizing bound with
  | nil => exact reads
  | cons b rest ih =>
    obtain ⟨fresh, bodyBound, wfRest⟩ := wf
    refine ⟨fresh, bodyBound, ih wfRest (atomBoundIn_mono ?_ reads)⟩
    intro v member
    rcases List.mem_append.mp member with front | back
    · rcases List.mem_cons.mp front with rfl | later
      · exact List.mem_append_right _ List.mem_cons_self
      · exact List.mem_append_left _ later
    · exact List.mem_append_right _ (List.mem_cons_of_mem _ back)

/-- A program surface preparation produces is scoped (`SurfacePreparation.prepareSurface0_spec`). -/
theorem scoped_of_prepared {ast : Surface0.Program} {purpose : SurfacePreparation.Purpose}
    {p : EarlyProgram} (prepared : SurfacePreparation.prepareSurface0 ast purpose = .ok p) :
    Scoped [] (p.bindings.map (·.statement)) p.ret := by
  obtain ⟨wf, reads, -⟩ := SurfacePreparation.prepareSurface0_spec ast purpose prepared
  exact scoped_of_wellScoped wf (by rw [List.append_nil]; exact reads)

theorem slice0Ctx_nil (policy : ArithmeticPolicy) : Slice0Ctx policy [] := fun _ m => nomatch m

private theorem checkProgram_body (policy : ArithmeticPolicy) (p : EarlyProgram) :
    checkProgramWith policy (Slice0.toCore p.eraseLocations) =
      checkCoreBodyWith policy [] [] 0 ((p.bindings.map (·.statement)).map Slice0.Stmt.toCore)
        (.ret p.ret.toCore) := by
  change checkProgramWith policy ⟨[], (p.bindings.map (·.statement)).map Slice0.Stmt.toCore,
    .ret p.ret.toCore⟩ = _
  simp only [checkProgramWith, checkDecls_nil]

/-- **Core-checking soundness.** On a program surface preparation produced, every refusal of the
checker under either policy renders, at every location, under the rule `CoreFirst` selects, and its
primary occurrence is the one `CoreFirst` selects. -/
theorem check_first (policy : ArithmeticPolicy) {ast : Surface0.Program}
    {purpose : SurfacePreparation.Purpose} {p : EarlyProgram}
    (prepared : SurfacePreparation.prepareSurface0 ast purpose = .ok p) {refusal : Refusal}
    (refused : checkProgramWith policy (Slice0.toCore p.eraseLocations) = .error refusal) :
    ∃ rule, CoreFirst policy 0 [] (p.bindings.map (·.statement)) p.ret rule (primaryOccurrence refusal) ∧
      RendersUnder refusal rule := by
  rw [checkProgram_body] at refused
  exact check_body (slice0Ctx_nil policy) (scoped_of_prepared prepared) refused

/-- **Core-checking completeness.** A program `CoreFirst` forbids under `rule` is refused by the
checker under the same policy, with a refusal that renders under exactly `rule` and whose primary
occurrence is the selected one. -/
theorem check_complete (policy : ArithmeticPolicy) {ast : Surface0.Program}
    {purpose : SurfacePreparation.Purpose} {p : EarlyProgram}
    (prepared : SurfacePreparation.prepareSurface0 ast purpose = .ok p) {rule : RuleId}
    {occurrence : WrittenOccurrence}
    (first : CoreFirst policy 0 [] (p.bindings.map (·.statement)) p.ret rule occurrence) :
    ∃ refusal, checkProgramWith policy (Slice0.toCore p.eraseLocations) = .error refusal ∧
      RendersUnder refusal rule ∧ primaryOccurrence refusal = occurrence := by
  cases checked : checkProgramWith policy (Slice0.toCore p.eraseLocations) with
  | error refusal =>
    obtain ⟨rule', first', renders⟩ := check_first policy prepared checked
    obtain ⟨rfl, rfl⟩ := CoreFirst.unique (slice0Ctx_nil policy) first first'
    exact ⟨refusal, rfl, renders, rfl⟩
  | ok discharges =>
    have body := ((checkProgramWith_iff policy _).mp ⟨discharges, checked⟩).2
    exact (not_coreFirst_of_bodyOk (slice0Ctx_nil policy) body first).elim

/-- `CoreFirst` selects one of the three slice-0 Core rules; never an ownership rule or
`ProgramPermitted@1`. -/
theorem CoreFirst.rule_cases {policy : ArithmeticPolicy} {Γ : Ctx} {stmts : List Slice0.Stmt}
    {ret : Slice0.Atom} {rule : RuleId} {position : Nat} {occurrence : WrittenOccurrence}
    (first : CoreFirst policy position Γ stmts ret rule occurrence) :
    rule = ⟨``Core.Slice0Rules.LiteralTyped, 1⟩ ∨ rule = ⟨``Core.Slice0Rules.AdditionFits, 1⟩ ∨
      rule = ⟨``Core.Slice0Rules.LocalsUsed, 1⟩ := by
  induction first with
  | next _ _ ih => exact ih
  | literal | returnLiteral => exact .inl rfl
  | addition => exact .inr (.inl rfl)
  | unused => exact .inr (.inr rfl)

/-- On the static policy, `CoreFirst` selects a rule exactly when `Slice0Rules.Admitted@1` fails:
`Admitted` is the umbrella judgment the three rules refine. -/
theorem coreFirst_iff_not_admitted {ast : Surface0.Program} {purpose : SurfacePreparation.Purpose}
    {p : EarlyProgram} (prepared : SurfacePreparation.prepareSurface0 ast purpose = .ok p) :
    (∃ rule occurrence, CoreFirst .static 0 [] (p.bindings.map (·.statement)) p.ret rule occurrence) ↔
      ¬ Core.Slice0Rules.Admitted p.eraseLocations := by
  constructor
  · rintro ⟨rule, _, first⟩ admitted
    exact not_coreFirst_of_bodyOk (slice0Ctx_nil .static) admitted.2 first
  · intro refused
    cases checked : checkProgramWith .static (Slice0.toCore p.eraseLocations) with
    | error refusal =>
      obtain ⟨rule, first, -⟩ := check_first .static prepared checked
      exact ⟨rule, _, first⟩
    | ok discharges => exact (refused ((checkProgram_iff _).mp ⟨discharges, checked⟩)).elim

/-! ## The rendered refusal -/

/-- The source location of a written occurrence of a prepared slice-0 program: the operand's, the
addition's or the return's span, as preparation recorded it. -/
def occurrenceSpan (p : EarlyProgram) : WrittenOccurrence → Option Surface0.Span :=
  (AdmissionView.zero p).located.locate

/-- `CoreFirst` selects `LocalsUsed@1` only at the return, whose location is the return's span. -/
theorem CoreFirst.unused_span {policy : ArithmeticPolicy} {p : EarlyProgram}
    {occurrence : WrittenOccurrence}
    (first : CoreFirst policy 0 [] (p.bindings.map (·.statement)) p.ret
      ⟨``Core.Slice0Rules.LocalsUsed, 1⟩ occurrence) :
    occurrenceSpan p occurrence = some p.returnSpan := by
  have atReturn : ∀ {position Γ stmts ret rule occurrence},
      CoreFirst policy position Γ stmts ret rule occurrence →
      rule = ⟨``Core.Slice0Rules.LocalsUsed, 1⟩ →
      occurrence = .operation (position + stmts.length) := by
    intro position Γ stmts ret rule occurrence first same
    induction first with
    | next _ _ ih => rw [ih same, List.length_cons, Nat.add_assoc, Nat.add_comm 1]
    | unused => rfl
    | literal | addition | returnLiteral => exact absurd same (by decide)
  rw [atReturn first rfl, List.length_map, Nat.zero_add]
  simp [occurrenceSpan, StraightProgram.locate, AdmissionView.located]

/-- **The reported rule and primary span are the selected ones.** A checker refusal of a prepared
slice-0 program, rendered by the registered renderer, cites the rule `CoreFirst` selects, and its
primary span is the source location of the occurrence `CoreFirst` selects. -/
theorem rendered_first (policy : ArithmeticPolicy) {ast : Surface0.Program}
    {purpose : SurfacePreparation.Purpose} {p : EarlyProgram}
    (prepared : SurfacePreparation.prepareSurface0 ast purpose = .ok p) {reason : Refusal}
    {cause : RefusalCause}
    (refused : checkProgramWith policy (AdmissionView.zero p).program = .error reason)
    (rendered : (AdmissionView.zero p).render reason = some cause) :
    ∃ occurrence location,
      CoreFirst policy 0 [] (p.bindings.map (·.statement)) p.ret cause.rule occurrence ∧
      occurrenceSpan p occurrence = some location ∧ cause.primary = surfaceFileSpan location := by
  obtain ⟨rule, first, renders⟩ := check_first policy prepared refused
  obtain ⟨primary, related, located, -, rfl⟩ := (AdmissionView.render_eq_some_iff _ _ _).mp rendered
  refine ⟨_, primary, ?_, located, rfl⟩
  have same := renders (surfaceFileSpan primary) related
  change RefusalCause.rule (.core .slice0 _ _ reason) = rule at same
  change CoreFirst _ _ _ _ _ (RefusalCause.rule (.core .slice0 _ _ reason)) _
  rw [same]
  exact first

end Concrete.Frontend.CoreRefusals
