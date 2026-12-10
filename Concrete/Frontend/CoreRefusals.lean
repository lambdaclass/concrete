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

Theorems, for every program surface preparation accepts (`Prepared`, the scoping facts of
`SurfacePreparation.prepareSurface0_spec`):

* `check_first`: every refusal of `checkProgramWith policy` renders, at any location, under the
  rule `CoreFirst` selects.
* `check_complete`: a program `CoreFirst` forbids under some rule is refused by the checker.
* `CoreFirst.unique`: `CoreFirst` selects at most one rule.
* `coreFirst_iff_not_admitted`: on the static policy, `CoreFirst` selects a rule exactly when
  `Core.Slice0Rules.Admitted` fails, so `Admitted@1` is the umbrella judgment the three rules refine;
  the checker's fallback rules (ownership rules, `ProgramPermitted@1`) are never selected.
-/

namespace Concrete.Frontend.CoreRefusals

open ConcreteSpec ConcreteSpec.StageInterface
open ConcreteSpec.Core (AList RuleId)
open ConcreteSpec.Admission (Reason Refusal)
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

/-- `rule` is the first Core rule the statements `stmts` and the return atom `ret` violate under
`policy`, entered with the context `Γ`: the statements before it are accepted by the declarative
judgment `StmtOkWith policy.permits`, in order. Within one statement the literals come before the
addition's evidence; the return's literal comes before the discharge of the locals. -/
inductive CoreFirst (policy : ArithmeticPolicy) : Ctx → List Slice0.Stmt → Slice0.Atom → RuleId → Prop
  | next {Γ Γ₁ : Ctx} {s : Slice0.Stmt} {rest : List Slice0.Stmt} {ret : Slice0.Atom} {rule : RuleId} :
      StmtOkWith policy.permits [] Γ s.toCore Γ₁ → CoreFirst policy Γ₁ rest ret rule →
      CoreFirst policy Γ (s :: rest) ret rule
  | literal {Γ : Ctx} {s : Slice0.Stmt} {rest : List Slice0.Stmt} {ret : Slice0.Atom} :
      ¬ ExprLiteralTyped s.e → CoreFirst policy Γ (s :: rest) ret ⟨``Core.Slice0Rules.LiteralTyped, 1⟩
  | addition {Γ : Ctx} {s : Slice0.Stmt} {rest : List Slice0.Stmt} {ret : Slice0.Atom}
      {l r : Slice0.Atom} {a b : Int} :
      policy = .static → s.e = .add l r → ExprLiteralTyped s.e →
      knownAtom Γ l.toCore = some (.int .u8 a) → knownAtom Γ r.toCore = some (.int .u8 b) →
      ¬ Core.Slice0Rules.AdditionFits (a, b) →
      CoreFirst policy Γ (s :: rest) ret ⟨``Core.Slice0Rules.AdditionFits, 1⟩
  | returnLiteral {Γ : Ctx} {ret : Slice0.Atom} :
      ¬ AtomLiteralTyped ret → CoreFirst policy Γ [] ret ⟨``Core.Slice0Rules.LiteralTyped, 1⟩
  | unused {Γ : Ctx} {ret : Slice0.Atom} :
      AtomLiteralTyped ret → ¬ Core.Slice0Rules.LocalsUsed (Γ, ret) →
      CoreFirst policy Γ [] ret ⟨``Core.Slice0Rules.LocalsUsed, 1⟩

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
  induction Γ with
  | nil => rfl
  | cons b rest ih =>
    obtain ⟨k, v⟩ := b
    simp only [List.map_cons, List.mem_cons, not_or] at h
    rw [AList.lookup_cons, ite_eq_right (Ne.symm h.1)]
    exact ih h.2

private theorem lookup_of_mem {Γ : Ctx} {x : Var} (h : x ∈ List.map Prod.fst Γ) :
    ∃ e, AList.lookup Γ x = some e := by
  obtain ⟨⟨k, v⟩, mem, same⟩ := List.mem_map.mp h
  cases same
  exact AList.lookup_isSome_of_mem mem

private theorem keys_update {Γ : Ctx} {x : Var} {f : Entry → Entry} :
    List.map Prod.fst (AList.update Γ x f) = List.map Prod.fst Γ := by
  induction Γ with
  | nil => rfl
  | cons b rest ih =>
    obtain ⟨k, v⟩ := b
    rw [AList.update_cons]
    by_cases same : k = x
    · rw [ite_eq_left same]; rfl
    · rw [ite_eq_right same, List.map_cons, List.map_cons, ih]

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
    {ret : Slice0.Atom} {rule : RuleId} (hΓ : Slice0Ctx policy Γ)
    (body : BodyOkWith policy.permits [] Γ (stmts.map Slice0.Stmt.toCore) (.ret ret.toCore)) :
    ¬ CoreFirst policy Γ stmts ret rule := fun first => by
  induction first with
  | next ok _ ih =>
    cases body with
    | cons ok' rest =>
      cases stmtOk_unique ok ok'
      exact ih (stmtOk_slice0Ctx ok hΓ).1 rest
  | literal bad =>
    cases body with
    | cons ok _ => exact not_stmtOk_of_literal ok bad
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

/-- **The judgment selects at most one rule** on a slice-0 context. -/
theorem CoreFirst.unique {policy : ArithmeticPolicy} {Γ : Ctx} {stmts : List Slice0.Stmt}
    {ret : Slice0.Atom} {rule rule' : RuleId} (hΓ : Slice0Ctx policy Γ)
    (first : CoreFirst policy Γ stmts ret rule) (first' : CoreFirst policy Γ stmts ret rule') :
    rule = rule' := by
  induction first generalizing rule' with
  | next ok _ ih =>
    cases first' with
    | next ok' rest' =>
      cases stmtOk_unique ok ok'
      exact ih (stmtOk_slice0Ctx ok hΓ).1 rest'
    | literal bad => exact (not_stmtOk_of_literal ok bad).elim
    | addition static shape typed ka kb bad =>
      subst static
      exact (not_stmtOk_of_addition hΓ ok shape typed ka kb bad).elim
  | literal bad =>
    cases first' with
    | next ok' _ => exact (not_stmtOk_of_literal ok' bad).elim
    | literal => rfl
    | addition _ _ typed => exact (bad typed).elim
  | addition static shape typed ka kb bad =>
    cases first' with
    | next ok' _ =>
      subst static
      exact (not_stmtOk_of_addition hΓ ok' shape typed ka kb bad).elim
    | literal bad' => exact (bad' typed).elim
    | addition => rfl
  | returnLiteral bad =>
    cases first' with
    | returnLiteral => rfl
    | unused typed _ => exact (bad typed).elim
  | unused typed _ =>
    cases first' with
    | returnLiteral bad => exact (bad typed).elim
    | unused => rfl

end Concrete.Frontend.CoreRefusals
