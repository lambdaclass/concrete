import ConcreteSpec.Proofs.Basics
import ConcreteSpec.Proofs.Checker
import ConcreteSpec.Spec.Basics
import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.IndexedChecker
import ConcreteSpec.Spec.NameTrie
import ConcreteSpec.Spec.Slice1Checker
import ConcreteSpec.Spec.Slice1Context
import ConcreteSpec.Spec.Slice1Ownership
import ConcreteSpec.Spec.Slice1Refusal
import ConcreteSpec.Spec.Slice1Syntax
import ConcreteSpec.Spec.Statics
import ConcreteSpec.Admission.Types

namespace ConcreteSpec
open Core (AList)

namespace IndexedContext

/-- All indexed entries agree with the reference context, whose keys are in insertion order. -/
structure Represents (ctx : IndexedContext) (Γ : Ctx) : Prop where
  lookup : ∀ x, ctx.lookup x = AList.lookup Γ x
  order : ctx.order = List.map Prod.fst Γ
  unique : (List.map Prod.fst Γ).Nodup

theorem represents_empty : empty.Represents [] := by
  refine ⟨?_, rfl, List.nodup_nil⟩
  intro x
  cases h : key x <;> simp [lookup, empty, h, NameTrie.lookup, AList.lookup]

private theorem lookup_none_iff (Γ : Ctx) (x : Var) :
    AList.lookup Γ x = none ↔ x ∉ List.map Prod.fst Γ := by
  induction Γ with
  | nil => simp [AList.lookup]
  | cons pair rest ih =>
    rcases pair with ⟨y, entry⟩
    by_cases h : y = x <;> simp [AList.lookup, h, Ne.symm, ih]

theorem Represents.bind {ctx : IndexedContext} {Γ : Ctx} (h : ctx.Represents Γ)
    {x : Var} (fresh : Fresh Γ x) (entry : Entry) :
    (ctx.bind x entry).Represents ((x, entry) :: Γ) := by
  refine ⟨?_, by simp [IndexedContext.bind, h.order], ?_⟩
  · intro q
    simp only [IndexedContext.bind, IndexedContext.lookup, NameTrie.lookup_insert, key_inj, AList.lookup]
    rw [show (NameTrie.lookup (key q) ctx.entries).1 = AList.lookup Γ q from h.lookup q]
    by_cases same : q = x <;> simp [same, Ne.symm]
  · exact List.nodup_cons.mpr ⟨(lookup_none_iff Γ x).mp fresh, h.unique⟩

private theorem update_keys (Γ : Ctx) (x : Var) (f : Entry → Entry) :
    List.map Prod.fst (AList.update Γ x f) = List.map Prod.fst Γ := by
  induction Γ with
  | nil => rfl
  | cons pair rest ih =>
    rcases pair with ⟨y, entry⟩
    by_cases h : y = x <;> simp [AList.update, h, ih]

theorem Represents.mark {ctx : IndexedContext} {Γ : Ctx} (h : ctx.Represents Γ)
    {x : Var} {entry : Entry} (found : ctx.lookup x = some entry) (moved : Bool) :
    (ctx.mark x moved entry).Represents (ctxMark Γ x moved) := by
  refine ⟨?_, by rw [ctxMark, update_keys]; exact h.order, by rw [ctxMark, update_keys]; exact h.unique⟩
  intro q
  simp only [IndexedContext.mark, IndexedContext.lookup, NameTrie.lookup_insert, key_inj,
    ctxMark, AList.lookup_update]
  change (if q = x then _ else ctx.lookup q) = _
  rw [h.lookup q]
  split
  · subst q
    rw [← h.lookup x, found]
    rfl
  · rfl

private theorem list_snapshot (Γ : Ctx) (unique : (List.map Prod.fst Γ).Nodup)
    (rows : Ctx) (subset : ∀ row ∈ rows, row ∈ Γ) :
    (List.map Prod.fst rows).filterMap (fun x => (AList.lookup Γ x).map (x, ·)) = rows := by
  induction rows with
  | nil => rfl
  | cons pair rest ih =>
    rcases pair with ⟨x, entry⟩
    have head := AList.lookup_of_mem unique (subset (x, entry) (List.mem_cons_self))
    simp only [List.map_cons, List.filterMap_cons, head, Option.map_some]
    rw [ih (fun row mem => subset row (List.mem_cons_of_mem _ mem))]

theorem Represents.snapshot {ctx : IndexedContext} {Γ : Ctx} (h : ctx.Represents Γ) :
    ctx.snapshot = Γ := by
  simp only [IndexedContext.snapshot, h.order, h.lookup]
  exact list_snapshot Γ h.unique Γ (fun _ mem => mem)

variable {index : IndexedContext} {Γ : Ctx}

private theorem inferAtomType_eq (h : index.Represents Γ) (a : Atom) :
    inferAtomType index a = ConcreteSpec.inferAtomType Γ.tys a := by
  cases a <;> simp [inferAtomType, ConcreteSpec.inferAtomType, Ctx.tys, AList.lookup_map, h.lookup] <;> rfl

private theorem inferAddOperand_eq (h : index.Represents Γ) (a : Atom) :
    inferAddOperand index a = ConcreteSpec.inferAddOperand Γ.tys a := by
  simp [inferAddOperand, ConcreteSpec.inferAddOperand, inferAtomType_eq h] <;> rfl

private theorem checkFieldTypes_eq (h : index.Represents Γ)
    (d : StructDecl) (slot : Nat) (fields : List (Name × Atom)) :
    checkFieldTypes index d slot fields = ConcreteSpec.checkFieldTypes Γ.tys d slot fields := by
  induction fields generalizing slot with
  | nil => rfl
  | cons field rest ih =>
    cases field
    simp [checkFieldTypes, ConcreteSpec.checkFieldTypes, inferAtomType_eq h, ih] <;> rfl

private theorem requireExprType_eq (h : index.Represents Γ) (Δ : Decls) (t : Ty) (e : Expr) :
    requireExprType Δ index t e = ConcreteSpec.requireExprType Δ Γ.tys t e := by
  cases e <;> simp [requireExprType, ConcreteSpec.requireExprType, inferExprType,
    ConcreteSpec.inferExprType, inferAtomType_eq h, inferAddOperand_eq h, checkFields,
    ConcreteSpec.checkFields, checkFieldTypes_eq h] <;> rfl

private theorem knownAtom_eq (h : index.Represents Γ) (a : Atom) :
    knownAtom index a = ConcreteSpec.knownAtom Γ a := by
  cases a <;> simp [knownAtom, ConcreteSpec.knownAtom, h.lookup]

private theorem knownExpr_eq (h : index.Represents Γ) (e : Expr) :
    knownExpr index e = ConcreteSpec.knownExpr Γ e := by
  cases e <;> simp [knownExpr, ConcreteSpec.knownExpr, knownAtom_eq h] <;> rfl

private theorem knownFields_eq (h : index.Represents Γ) (e : Expr) :
    knownFields index e = ConcreteSpec.knownFields Γ e := by
  cases e with
  | atom a =>
    cases a <;> simp [knownFields, ConcreteSpec.knownFields, knownFieldsAtom,
      ConcreteSpec.knownFieldsAtom, h.lookup] <;> rfl
  | add => rfl
  | mk s fields =>
    simp [knownFields, ConcreteSpec.knownFields, show knownAtom index = ConcreteSpec.knownAtom Γ
      from funext (knownAtom_eq h)]

private theorem permits_eq (h : index.Represents Γ) (policy : ArithmeticPolicy) (e : Expr) :
    permits policy index e = policy.permits Γ e := by
  have bounds (a : Atom) : atomBounds index a = ConcreteSpec.atomBounds Γ a := by
    cases a <;> simp [atomBounds, ConcreteSpec.atomBounds, h.lookup] <;> rfl
  cases policy <;> cases e <;> simp [permits, ArithmeticPolicy.permits, admitted, ConcreteSpec.admitted, bounds] <;> rfl

private def ResultsAgree {ε : Type} :
    Except ε IndexedContext → Except ε Ctx → Prop
  | .ok index, .ok Γ => index.Represents Γ
  | .error a, .error b => a = b
  | _, _ => False

private theorem useAtom_agrees (h : index.Represents Γ) (Δ : Decls) (a : Atom) :
    ResultsAgree (useAtom Δ index a) (ConcreteSpec.useAtom Δ Γ a) := by
  cases a with
  | int | bool => exact h
  | copy x | move x =>
    cases found : index.lookup x with
    | none => simp [useAtom, ConcreteSpec.useAtom, ← h.lookup, found, ResultsAgree]
    | some entry =>
      by_cases live : entry.live = true <;> by_cases copy : entry.ty.isCopy Δ = true <;>
        simp [useAtom, ConcreteSpec.useAtom, ← h.lookup, found, live, copy, ResultsAgree] <;>
        exact h.mark found _

private theorem readAtoms_agrees (h : index.Represents Γ) (Δ : Decls) (slot : Nat) (atoms : List Atom) :
    ResultsAgree (readAtoms Δ index slot atoms) (ConcreteSpec.readAtoms Δ Γ slot atoms) := by
  induction atoms generalizing index Γ slot with
  | nil => exact h
  | cons atom rest ih =>
    have used := useAtom_agrees h Δ atom
    cases i : useAtom Δ index atom <;> cases j : ConcreteSpec.useAtom Δ Γ atom <;>
      simp only [i, j, ResultsAgree] at used <;> try contradiction
    · cases used
      simp [readAtoms, ConcreteSpec.readAtoms, i, j, ResultsAgree]
    · simpa [readAtoms, ConcreteSpec.readAtoms, i, j] using ih used (slot + 1)

private theorem checkStmtExpr_agrees (h : index.Represents Γ)
    (policy : ArithmeticPolicy) (Δ : Decls) (t : Ty) (e : Expr) :
    ResultsAgree (checkStmtExprWith policy Δ index t e)
      (ConcreteSpec.checkStmtExprWith policy.permits Δ Γ t e) := by
  unfold checkStmtExprWith ConcreteSpec.checkStmtExprWith
  rw [requireExprType_eq h, permits_eq h]
  cases ConcreteSpec.requireExprType Δ Γ.tys t e with
  | error => rfl
  | ok =>
    have used := readAtoms_agrees h Δ 0 e.atoms
    cases i : readAtoms Δ index 0 e.atoms <;> cases j : ConcreteSpec.readAtoms Δ Γ 0 e.atoms <;>
      simp only [i, j, ResultsAgree] at used <;> try contradiction
    · cases used
      simp [Bind.bind, Except.bind, ResultsAgree]
    · by_cases permits : policy.permits Γ e = true <;>
        simp [Bind.bind, Except.bind, permits, ResultsAgree, used]

private theorem checkPatternBinders_eq (h : index.Represents Γ) (pat : List (Name × Binder)) :
    checkPatternBinders index pat = ConcreteSpec.checkPatternBinders Γ pat := by
  simp [checkPatternBinders, ConcreteSpec.checkPatternBinders, h.lookup]

private theorem bindPat_represents (h : index.Represents Γ) (d : StructDecl)
    (facts : List (Name × Option Scalar)) (pat : List (Name × Binder)) (fresh : PatFresh Γ pat) :
    (bindPat d facts pat index).Represents (ConcreteSpec.bindPat d facts pat Γ) := by
  induction pat generalizing index Γ with
  | nil => exact h
  | cons pair rest ih =>
    rcases pair with ⟨field, binder⟩
    cases binder with
    | wild => exact ih h fresh
    | name x =>
      obtain ⟨unique, allFresh⟩ := fresh
      have keys := List.nodup_cons.mp unique
      have xFresh := allFresh x (List.mem_cons_self (a := x))
      cases fieldTy : AList.lookup d.fields field with
      | none =>
        simp only [bindPat, ConcreteSpec.bindPat, fieldTy]
        exact ih h ⟨keys.2, fun y mem => allFresh y (List.mem_cons_of_mem _ mem)⟩
      | some ty =>
        simp only [bindPat, ConcreteSpec.bindPat, fieldTy]
        apply ih (h.bind xFresh _)
        refine ⟨keys.2, fun y mem => ?_⟩
        have diff : x ≠ y := fun same => keys.1 (same ▸ mem)
        simpa [Fresh, AList.lookup, diff] using allFresh y (List.mem_cons_of_mem _ mem)

private theorem checkStmt_agrees (h : index.Represents Γ)
    (policy : ArithmeticPolicy) (Δ : Decls) (s : Stmt) :
    ResultsAgree (checkStmtWith policy Δ index s) (ConcreteSpec.checkStmtWith policy.permits Δ Γ s) := by
  cases s with
  | let_ binder ty e =>
    cases binder with
    | wild =>
      have expr := checkStmtExpr_agrees h policy Δ ty e
      cases i : checkStmtExprWith policy Δ index ty e <;>
        cases j : ConcreteSpec.checkStmtExprWith policy.permits Δ Γ ty e <;>
        simp only [i, j, ResultsAgree] at expr <;> try contradiction
      · cases expr
        simp [checkStmtWith, ConcreteSpec.checkStmtWith, i, j, Bind.bind, Except.bind, ResultsAgree]
      · by_cases copy : ty.isCopy Δ = true <;>
          simp [checkStmtWith, ConcreteSpec.checkStmtWith, i, j, Bind.bind, Except.bind,
            ResultsAgree, copy, expr]
    | name x =>
      by_cases fresh : AList.lookup Γ x = none
      · have expr := checkStmtExpr_agrees h policy Δ ty e
        cases i : checkStmtExprWith policy Δ index ty e <;>
          cases j : ConcreteSpec.checkStmtExprWith policy.permits Δ Γ ty e <;>
          simp only [i, j, ResultsAgree] at expr <;> try contradiction
        · cases expr
          simp [checkStmtWith, ConcreteSpec.checkStmtWith, i, j, h.lookup, Fresh,
            fresh, Bind.bind, Except.bind, ResultsAgree]
        · have nextFresh := (uses_fresh (x := x) (checkStmtExpr_iff.mp j).2.1).mpr fresh
          simpa [checkStmtWith, ConcreteSpec.checkStmtWith, i, j, h.lookup, Fresh,
            fresh, Bind.bind, Except.bind, ResultsAgree, knownExpr_eq h, knownFields_eq h]
            using expr.bind nextFresh { ty := ty, live := true, used := false,
                                        known := ConcreteSpec.knownExpr Γ e,
                                        kfields := ConcreteSpec.knownFields Γ e }
      · simp [checkStmtWith, ConcreteSpec.checkStmtWith, h.lookup, Fresh, fresh, ResultsAgree]
  | letStruct name pat e =>
    have expr := checkStmtExpr_agrees h policy Δ (.struct name) e
    cases i : checkStmtExprWith policy Δ index (.struct name) e <;>
      cases j : ConcreteSpec.checkStmtExprWith policy.permits Δ Γ (.struct name) e <;>
      simp only [i, j, ResultsAgree] at expr <;> try contradiction
    · cases expr
      simp [checkStmtWith, ConcreteSpec.checkStmtWith, i, j, Bind.bind, Except.bind, ResultsAgree]
    · rename_i nextIndex nextCtx
      simp only [checkStmtWith, ConcreteSpec.checkStmtWith, i, j, Bind.bind, Except.bind]
      cases declared : findDecl Δ name with
      | none => rfl
      | some d =>
        simp only [checkPatternBinders_eq expr, knownFields_eq h, Except.mapError]
        cases checked : checkPattern d pat with
        | error => rfl
        | ok success =>
          cases success
          cases bound : ConcreteSpec.checkPatternBinders nextCtx pat with
          | error => rfl
          | ok =>
            exact bindPat_represents expr d _ pat (checkPatternBinders_iff.mp bound)

private theorem checkEnd_eq (h : index.Represents Γ) (Δ : Decls) (ending : Terminator) :
    checkEnd Δ index ending = ConcreteSpec.checkEnd Δ Γ ending := by
  cases ending with
  | abort => simp [checkEnd, ConcreteSpec.checkEnd, h.snapshot]
  | ret atom =>
    simp only [checkEnd, ConcreteSpec.checkEnd, requireExprType_eq h]
    cases ConcreteSpec.requireExprType Δ Γ.tys (.scalar (.int .u8)) (.atom atom)
    · rfl
    · have used := useAtom_agrees h Δ atom
      cases i : useAtom Δ index atom <;> cases j : ConcreteSpec.useAtom Δ Γ atom <;>
        simp only [i, j, ResultsAgree] at used <;> try contradiction
      · cases used
        rfl
      · simp [Bind.bind, Except.bind, Except.mapError, used.snapshot]

theorem checkCoreBodyWith_eq (h : index.Represents Γ) (policy : ArithmeticPolicy) (Δ : Decls)
    (position : Nat) (ss : List Stmt) (ending : Terminator) :
    checkCoreBodyWith policy Δ index position ss ending =
      ConcreteSpec.checkCoreBodyWith policy Δ Γ position ss ending := by
  induction ss generalizing Γ index position with
  | nil =>
    simp [checkCoreBodyWith, ConcreteSpec.checkCoreBodyWith, checkEnd_eq h] <;> rfl
  | cons stmt rest ih =>
    have stmtAgree := checkStmt_agrees h policy Δ stmt
    cases i : checkStmtWith policy Δ index stmt <;>
      cases j : ConcreteSpec.checkStmtWith policy.permits Δ Γ stmt <;>
      simp only [i, j, ResultsAgree] at stmtAgree <;> try contradiction
    · cases stmtAgree
      simp [checkCoreBodyWith, ConcreteSpec.checkCoreBodyWith, i, j]
    · simp only [checkCoreBodyWith, ConcreteSpec.checkCoreBodyWith, i, j, ih stmtAgree]
      rename_i nextIndex nextCtx
      cases ConcreteSpec.checkCoreBodyWith policy Δ nextCtx (position + 1) rest ending
      · rfl
      · rw [← h.snapshot]
        cases policy with
        | runtime => rfl
        | static =>
          cases stmt with
          | letStruct => rfl
          | let_ binder ty expr =>
            cases ty with
            | struct => rfl
            | scalar st => cases st <;> cases expr <;> rfl

end IndexedContext

@[simp] theorem checkProgramIndexed_eq (policy : ArithmeticPolicy) (p : Program) :
    checkProgramIndexed policy p = checkProgramWith policy p := by
  unfold checkProgramIndexed checkProgramWith
  rw [IndexedContext.checkCoreBodyWith_eq IndexedContext.represents_empty]
  rfl

end ConcreteSpec
