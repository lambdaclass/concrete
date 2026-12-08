import ConcreteSpec.Proofs.Slice1
import ConcreteSpec.Admission.Types
import ConcreteSpec.Spec.Ident
import ConcreteSpec.Proofs.Basics
import ConcreteSpec.Spec.Basics
import ConcreteSpec.Spec.Slice1Checker
import ConcreteSpec.Spec.Slice1Ownership
import ConcreteSpec.Spec.Slice1Refusal
import ConcreteSpec.Spec.Slice1Syntax
import ConcreteSpec.Spec.Statics

/-!
# The checker agrees with the judgments (`check_iff`), so every `check p = true` example in the specification is a statement about the judgment `Checked p`.

PROPOSED: not normative until the owner freezes Core (ROADMAP A2c). See `ConcreteSpec/README.md`.
-/

namespace ConcreteSpec
open Core (AList)

private theorem bind_ok_iff {ε α β : Type} {r : Except ε α} {f : α → Except ε β} {b : β} :
    (r >>= f) = .ok b ↔ ∃ a, r = .ok a ∧ f a = .ok b := by
  cases r <;> simp [Bind.bind, Except.bind]

private theorem bind_unit_ok_iff {ε α : Type} {r : Except ε Unit} {s : Except ε α} {a : α} :
    (r >>= fun _ => s) = .ok a ↔ r = .ok () ∧ s = .ok a := by
  cases r with
  | error e => simp [Bind.bind, Except.bind]
  | ok u => cases u; simp [Bind.bind, Except.bind]

@[simp] theorem mapError_ok_iff {ε ε' α : Type} {f : ε → ε'} {x : Except ε α} {a : α} :
    x.mapError f = .ok a ↔ x = .ok a := by
  cases x <;> simp [Except.mapError]

theorem firstRepeated_eq_none {α : Type} [DecidableEq α] (xs : List α) :
    firstRepeated? xs = none ↔ xs.Nodup := by
  suffices h : ∀ seen, firstRepeated? xs seen = none ↔ xs.Nodup ∧ ∀ x ∈ xs, x ∉ seen by
    simpa using h []
  induction xs with
  | nil => simp [firstRepeated?]
  | cons x rest ih =>
    intro seen
    by_cases h : x ∈ seen
    · simp only [firstRepeated?, h, ↓reduceIte, List.mem_cons]
      exact ⟨(fun hnone => nomatch hnone), fun ⟨_, hseen⟩ => False.elim (hseen x (Or.inl rfl) h)⟩
    · simp only [firstRepeated?, h, ↓reduceIte, ih, List.nodup_cons, List.mem_cons]
      constructor
      · rintro ⟨hnodup, hseen⟩
        refine ⟨⟨fun hx => hseen x hx (Or.inl rfl), hnodup⟩, ?_⟩
        rintro y (rfl | hy)
        · exact h
        · exact fun hys => hseen y hy (Or.inr hys)
      · rintro ⟨⟨hx, hnodup⟩, hseen⟩
        refine ⟨hnodup, fun y hy => ?_⟩
        rintro (rfl | hys)
        · exact hx hy
        · exact hseen y (Or.inr hy) hys

private theorem rejectFound_ok_iff {α ε : Type} (found : Option α) (reason : α → ε) :
    rejectFound found reason = .ok () ↔ found = none := by
  cases found <;> simp [rejectFound]

theorem inferAtomType_iff {Δ : Decls} {Γ : TyCtx} {a : Atom} {ty : Ty} :
    inferAtomType Γ a = .ok ty ↔ HasType Δ Γ (.atom a) ty := by
  constructor
  · intro h
    cases a with
    | int t n =>
      simp only [inferAtomType] at h
      split at h
      · cases h; exact .int (by assumption)
      · cases h
    | bool b => cases h; exact .bool
    | copy x =>
      simp only [inferAtomType] at h
      split at h
      · cases h; exact .copy (by assumption)
      · cases h
    | move x =>
      simp only [inferAtomType] at h
      split at h
      · cases h; exact .move (by assumption)
      · cases h
  · intro h
    cases h <;> simp_all [inferAtomType]

theorem atomTy_iff {Γ : TyCtx} {a : Atom} {st : STy} :
    inferAtomType Γ a = .ok (.scalar st) ↔ AtomTy Γ a st := by
  rw [inferAtomType_iff (Δ := [])]
  exact ⟨fun h => by cases h <;> constructor <;> assumption,
    fun h => by cases h <;> constructor <;> assumption⟩

theorem inferAddOperand_iff {Γ : TyCtx} {a : Atom} {t : IntTy} :
    inferAddOperand Γ a = .ok t ↔ AtomTy Γ a (.int t) := by
  rw [← atomTy_iff]
  constructor
  · intro h
    unfold inferAddOperand at h
    split at h
    · cases h; assumption
    · cases h
    · cases h
  · intro h
    simp [inferAddOperand, h]

theorem covers_iff {α β : Type} {l : List (Name × α)} {m : List (Name × β)} :
    (∀ f a, AList.lookup l f = some a → ∃ b, AList.lookup m f = some b) ↔
      l.all (fun q => (AList.lookup m q.1).isSome) = true := by
  rw [List.all_eq_true]
  constructor
  · intro h q hq
    obtain ⟨a, ha⟩ := AList.lookup_isSome_of_mem hq
    obtain ⟨b, hb⟩ := h q.1 a ha
    simp [hb]
  · intro h f a ha
    have := h (f, a) (AList.lookup_mem ha)
    simp only [Option.isSome_iff_exists] at this
    exact this

theorem checkFieldTypes_iff {Γ : TyCtx} {d : StructDecl} {fs : List (Name × Atom)} {slot : Nat} :
    checkFieldTypes Γ d slot fs = .ok () ↔
      ∀ p ∈ fs, ∃ st, AList.lookup d.fields p.1 = some st ∧ AtomTy Γ p.2 st := by
  induction fs generalizing slot with
  | nil => simp [checkFieldTypes]
  | cons p rest ih =>
    obtain ⟨field, atom⟩ := p
    cases hf : AList.lookup d.fields field with
    | none => simp [checkFieldTypes, hf]
    | some st =>
      cases ha : inferAtomType Γ atom with
      | error cause =>
        simp [checkFieldTypes, hf, ha, Except.mapError, Bind.bind, Except.bind,
          ← atomTy_iff]
      | ok ty =>
        by_cases ht : ty = .scalar st <;>
          simp [checkFieldTypes, hf, ha, ht, Except.mapError, Bind.bind, Except.bind,
            ← atomTy_iff, ih]

theorem findMissing_eq_none {α β : Type} {l : List (Name × α)} {m : List (Name × β)} :
    l.find? (fun q => (AList.lookup m q.1).isNone) = none ↔
      (∀ f a, AList.lookup l f = some a → ∃ b, AList.lookup m f = some b) := by
  rw [covers_iff, List.all_eq_true, List.find?_eq_none]
  simp [Option.isSome_iff_ne_none]

theorem checkFields_iff {Γ : TyCtx} {d : StructDecl} {fs : List (Name × Atom)} :
    checkFields Γ d fs = .ok () ↔ FieldsTy Γ d fs := by
  simp only [checkFields, bind_unit_ok_iff, rejectFound_ok_iff,
    firstRepeated_eq_none, checkFieldTypes_iff, findMissing_eq_none]
  exact ⟨fun ⟨hn, ht, hc⟩ => ⟨hn, ht, hc⟩, fun h => ⟨h.nodup, h.typed, h.covers⟩⟩

theorem inferExprType_iff {Δ : Decls} {Γ : TyCtx} {e : Expr} {ty : Ty} :
    inferExprType Δ Γ e = .ok ty ↔ HasType Δ Γ e ty := by
  constructor
  · intro h
    cases e with
    | atom a =>
      apply inferAtomType_iff.mp
      cases ha : inferAtomType Γ a with
      | ok actual => simpa [inferExprType, ha, Except.mapError] using h
      | error cause => simp [inferExprType, ha, Except.mapError] at h
    | add l r =>
      obtain ⟨lt, hl, hr⟩ := bind_ok_iff.mp h
      obtain ⟨rt, hr, heq⟩ := bind_ok_iff.mp hr
      split at heq
      · cases heq
        subst rt
        exact .add (inferAddOperand_iff.mp (mapError_ok_iff.mp hl))
          (inferAddOperand_iff.mp (mapError_ok_iff.mp hr))
      · cases heq
    | mk s fs =>
      cases hd : findDecl Δ s with
      | none => simp [inferExprType, hd] at h
      | some d =>
        simp only [inferExprType, hd] at h
        obtain ⟨⟨⟩, hf, heq⟩ := bind_ok_iff.mp h
        change Except.ok (.struct s) = .ok ty at heq
        cases heq
        exact .mk hd (checkFields_iff.mp hf)
  · intro h
    cases h with
    | int h => simp [inferExprType, inferAtomType, h, Except.mapError]
    | bool => rfl
    | copy h => simp [inferExprType, inferAtomType, h, Except.mapError]
    | move h => simp [inferExprType, inferAtomType, h, Except.mapError]
    | add hl hr =>
      simp [inferExprType, inferAddOperand_iff.mpr hl, inferAddOperand_iff.mpr hr, Bind.bind, Except.bind,
        Except.mapError]
    | mk hd hf =>
      simp [inferExprType, hd, checkFields_iff.mpr hf, Bind.bind, Except.bind]

theorem requireExprType_iff {Δ : Decls} {Γ : TyCtx} {e : Expr} {ty : Ty} :
    requireExprType Δ Γ ty e = .ok () ↔ HasType Δ Γ e ty := by
  rw [← inferExprType_iff]
  constructor
  · intro h
    obtain ⟨actual, ha, heq⟩ := bind_ok_iff.mp h
    by_cases ht : actual = ty
    · simpa [ht] using ha
    · simp [ht] at heq
  · intro h
    simp [requireExprType, h, Bind.bind, Except.bind]

theorem useAtom_iff {Δ : Decls} {Γ Γ' : Ctx} {a : Atom} :
    useAtom Δ Γ a = .ok Γ' ↔ UseAtom Δ Γ a Γ' := by
  constructor
  · intro h
    cases a with
    | int => cases h; exact .int
    | bool => cases h; exact .bool
    | copy x =>
      simp only [useAtom] at h
      split at h
      · rename_i e he
        split at h
        · rename_i live
          split at h
          · cases h; exact .copy he live (by assumption)
          · cases h
        · cases h
      · cases h
    | move x =>
      simp only [useAtom] at h
      split at h
      · rename_i e he
        split at h
        · rename_i live
          split at h
          · cases h
          · cases h
            exact .move he live (Bool.eq_false_iff.mpr (by assumption))
        · cases h
      · cases h
  · intro h
    cases h with
    | int => rfl
    | bool => rfl
    | copy hf hl hcp => simp [useAtom, hf, hl, hcp]
    | move hf hl hcp => simp [useAtom, hf, hl, hcp]

theorem readAtoms_iff {Δ : Decls} :
    ∀ {Γ Γ' : Ctx} {as : List Atom} {slot : Nat}, readAtoms Δ Γ slot as = .ok Γ' ↔ UseAtoms Δ Γ as Γ'
  | Γ, Γ', [], _ => by
    simp only [readAtoms, Except.ok.injEq]
    constructor
    · rintro rfl; exact .nil
    · intro h; cases h; rfl
  | Γ, Γ', a :: as, _ => by
    constructor
    · intro h
      simp only [readAtoms] at h
      split at h
      · exact .cons (useAtom_iff.mp (by assumption)) (readAtoms_iff.mp h)
      · cases h
    · intro h
      cases h with
      | cons h₁ h₂ => simpa [readAtoms, useAtom_iff.mpr h₁] using readAtoms_iff.mpr h₂

theorem reads_iff {Δ : Decls} {Γ Γ' : Ctx} {e : Expr} {slot : Nat} :
    readAtoms Δ Γ slot e.atoms = .ok Γ' ↔ Uses Δ Γ e Γ' := by
  rw [readAtoms_iff]
  constructor
  · intro h
    cases e with
    | atom a => cases h with | cons ha hs => cases hs; exact .atom ha
    | add l r =>
      cases h with
      | cons hl hs => cases hs with | cons hr ht => cases ht; exact .add hl hr
    | mk s fs => exact .mk h
  · intro h
    cases h with
    | atom ha => exact .cons ha .nil
    | add hl hr => exact .cons hl (.cons hr .nil)
    | mk hf => exact hf

theorem checkPattern_iff {d : StructDecl} {pat : List (Name × Binder)} :
    checkPattern d pat = .ok () ↔ PatOk d pat := by
  have declared : pat.find? (fun p => (AList.lookup d.fields p.1).isNone) = none ↔
      (∀ p ∈ pat, ∃ st, AList.lookup d.fields p.1 = some st) := by
    rw [List.find?_eq_none]
    simp only [Option.isNone_iff_eq_none, Option.ne_none_iff_exists]
    constructor <;> intro h p hp <;> obtain ⟨v, hv⟩ := h p hp <;> exact ⟨v, hv.symm⟩
  simp only [checkPattern, bind_unit_ok_iff, rejectFound_ok_iff,
    firstRepeated_eq_none, declared, findMissing_eq_none]
  exact ⟨fun ⟨hn, hd, hc⟩ => ⟨hn, hd, hc⟩, fun h => ⟨h.nodup, h.declared, h.covers⟩⟩

theorem checkPatternBinders_iff {Γ : Ctx} {pat : List (Name × Binder)} :
    checkPatternBinders Γ pat = .ok () ↔ PatFresh Γ pat := by
  simp [checkPatternBinders, bind_unit_ok_iff, rejectFound_ok_iff, firstRepeated_eq_none,
    List.find?_eq_none, PatFresh, Fresh]

theorem checkStmtExpr_iff {evidence : Ctx → Expr → Bool} {Δ : Decls} {Γ Γ' : Ctx} {t : Ty} {e : Expr} :
    checkStmtExprWith evidence Δ Γ t e = .ok Γ' ↔
      HasType Δ Γ.tys e t ∧ Uses Δ Γ e Γ' ∧ evidence Γ e = true := by
  constructor
  · intro h
    obtain ⟨⟨⟩, ht, h⟩ := bind_ok_iff.mp h
    obtain ⟨next, hu, h⟩ := bind_ok_iff.mp h
    split at h
    · cases h
      exact ⟨requireExprType_iff.mp ht, reads_iff.mp hu, by assumption⟩
    · cases h
  · rintro ⟨ht, hu, ha⟩
    simp [checkStmtExprWith, requireExprType_iff.mpr ht, reads_iff.mpr hu, ha, Bind.bind, Except.bind]

theorem uses_fresh {Δ Γ e Γ' x} (h : Uses Δ Γ e Γ') : Fresh Γ' x ↔ Fresh Γ x := by
  have same := congrArg (fun ctx => AList.lookup ctx x) (uses_tys h)
  simp only [Ctx.tys, AList.lookup_map] at same
  unfold Fresh
  simpa only [Option.map_eq_none_iff] using congrArg (· = none) same |> Iff.of_eq

theorem checkStmtWith_iff {evidence : Ctx → Expr → Bool} {Δ : Decls} {Γ Γ' : Ctx} {s : Stmt} :
    checkStmtWith evidence Δ Γ s = .ok Γ' ↔ StmtOkWith evidence Δ Γ s Γ' := by
  constructor
  · intro h
    cases s with
    | let_ b t e =>
      cases b with
      | wild =>
        obtain ⟨next, he, h⟩ := bind_ok_iff.mp h
        obtain ⟨ht, hu, ha⟩ := checkStmtExpr_iff.mp he
        split at h
        · cases h
          exact .letWild ht ha (by assumption) hu
        · cases h
      | name x =>
        simp only [checkStmtWith] at h
        split at h
        · obtain ⟨next, he, h⟩ := bind_ok_iff.mp h
          obtain ⟨ht, hu, ha⟩ := checkStmtExpr_iff.mp he
          cases h
          exact .let_ ht ha hu ((uses_fresh hu).2 (by assumption))
        · cases h
    | letStruct s pat e =>
      obtain ⟨next, he, h⟩ := bind_ok_iff.mp h
      obtain ⟨ht, hu, ha⟩ := checkStmtExpr_iff.mp he
      split at h
      · rename_i d hd
        obtain ⟨⟨⟩, hp, h⟩ := bind_ok_iff.mp h
        obtain ⟨⟨⟩, hf, h⟩ := bind_ok_iff.mp h
        cases h
        exact .letStruct ht ha hd (checkPattern_iff.mp (mapError_ok_iff.mp hp)) hu
          (checkPatternBinders_iff.mp (mapError_ok_iff.mp hf))
      · cases h
  · intro h
    cases h with
    | let_ ht hk hu hf =>
      simp [checkStmtWith, checkStmtExpr_iff.mpr ⟨ht, hu, hk⟩, (uses_fresh hu).1 hf, Bind.bind, Except.bind]
    | letWild ht hk hcopy hu =>
      unfold WildcardPermitted at hcopy
      simp [checkStmtWith, checkStmtExpr_iff.mpr ⟨ht, hu, hk⟩, hcopy, Bind.bind, Except.bind]
    | letStruct ht hk hd hp hu hf =>
      simp [checkStmtWith, checkStmtExpr_iff.mpr ⟨ht, hu, hk⟩, hd, checkPattern_iff.mpr hp,
        checkPatternBinders_iff.mpr hf, Except.mapError,
        Bind.bind, Except.bind]

theorem checkStmt_iff {Δ : Decls} {Γ Γ' : Ctx} {s : Stmt} :
    checkStmt Δ Γ s = .ok Γ' ↔ StmtOk Δ Γ s Γ' := checkStmtWith_iff

theorem finishChecks_iff (Δ : Decls) (atReturn : Bool) (Γ : Ctx) :
    finishChecks Δ atReturn Γ = .ok () ↔
      (if atReturn then Discharged Δ Γ else AbortReady Γ) := by
  induction Γ with
  | nil => cases atReturn <;> simp [finishChecks, Discharged, AbortReady]
  | cons entry rest ih =>
    obtain ⟨x, e⟩ := entry
    cases atReturn <;> cases hu : e.used <;> cases hl : e.live <;> cases h : e.ty.isCopy Δ <;>
      simp_all [finishChecks, Discharged, AbortReady]

theorem checkEndWith_iff {evidence : Ctx → Expr → Bool} {Δ : Decls} {Γ : Ctx} {r : Terminator} :
    checkEnd Δ Γ r = .ok () ↔ BodyOkWith evidence Δ Γ [] r := by
  cases r with
  | abort site =>
    rw [checkEnd, mapError_ok_iff, finishChecks_iff]
    exact ⟨BodyOkWith.abort, fun h => by cases h; assumption⟩
  | ret r =>
    constructor
    · intro h
      obtain ⟨⟨⟩, ht, h⟩ := bind_ok_iff.mp h
      obtain ⟨next, hu, h⟩ := bind_ok_iff.mp h
      exact .ret (requireExprType_iff.mp ht) (.atom (useAtom_iff.mp (mapError_ok_iff.mp hu)))
        (by rwa [mapError_ok_iff, finishChecks_iff] at h)
    · intro h
      cases h with
      | ret ht hu hd =>
        cases hu with
        | atom hu =>
          have hf : finishChecks Δ true _ = .ok () := (finishChecks_iff Δ true _).mpr (by simpa using hd)
          simp [checkEnd, requireExprType_iff.mpr ht, useAtom_iff.mpr hu, hf,
            Bind.bind, Except.bind, Except.mapError]

theorem checkEnd_iff {Δ : Decls} {Γ : Ctx} {r : Terminator} :
    checkEnd Δ Γ r = .ok () ↔ BodyOk Δ Γ [] r := checkEndWith_iff

theorem checkBodyWith_iff {policy : ArithmeticPolicy} {Δ : Decls} {Γ : Ctx} {ss : List Stmt} {r : Terminator} (position : Nat) :
    (∃ ds, checkCoreBodyWith policy Δ Γ position ss r = .ok ds) ↔ BodyOkWith policy.permits Δ Γ ss r := by
  induction ss generalizing Γ position with
  | nil =>
    constructor
    · rintro ⟨ds, h⟩
      simp only [checkCoreBodyWith] at h
      split at h
      · exact checkEndWith_iff.mp (by assumption)
      · cases h
    · intro h
      exact ⟨[], by simp [checkCoreBodyWith, checkEndWith_iff.mpr h]⟩
  | cons s ss ih =>
    constructor
    · rintro ⟨ds, h⟩
      simp only [checkCoreBodyWith] at h
      split at h
      · cases h
      · rename_i Γ₁ hs
        split at h
        · cases h
        · exact .cons (checkStmtWith_iff.mp hs) ((ih _).mp ⟨_, by assumption⟩)
    · intro h
      cases h with
      | cons hs hb =>
        obtain ⟨ds, hds⟩ := (ih (position + 1)).mpr hb
        exact ⟨(policy.discharge position Γ s).toList ++ ds, by simp [checkCoreBodyWith, checkStmtWith_iff.mpr hs, hds]⟩

theorem checkBody_iff {Δ : Decls} {Γ : Ctx} {ss : List Stmt} {r : Terminator} (position : Nat) :
    (∃ ds, checkCoreBody Δ Γ position ss r = .ok ds) ↔ BodyOk Δ Γ ss r := checkBodyWith_iff (policy := .static) position

theorem checkDeclsFrom_iff (Δ : Decls) (seen : List Name) (index : Nat) :
    checkDeclsFrom seen index Δ = .ok () ↔ DeclsOk Δ ∧ ∀ d ∈ Δ, d.name ∉ seen := by
  induction Δ generalizing seen index with
  | nil => simp [checkDeclsFrom, DeclsOk]
  | cons d rest ih =>
    by_cases dup : d.name ∈ seen
    · simp only [checkDeclsFrom, dup, ↓reduceIte, List.mem_cons]
      exact ⟨(fun h => nomatch h), fun ⟨_, hseen⟩ => False.elim (hseen d (Or.inl rfl) dup)⟩
    · by_cases reserved : d.name = ⟨"main"⟩
      · simp only [checkDeclsFrom, dup, ↓reduceIte]
        simp only [reserved, ↓reduceIte]
        exact ⟨(fun h => nomatch h), fun ⟨⟨_, hok⟩, _⟩ => False.elim ((hok d List.mem_cons_self).1 reserved)⟩
      · simp only [checkDeclsFrom, dup, reserved, ↓reduceIte, bind_unit_ok_iff,
          rejectFound_ok_iff, firstRepeated_eq_none, ih, DeclsOk, List.map_cons,
          List.nodup_cons, List.mem_map, List.mem_cons]
        constructor
        · rintro ⟨hfields, ⟨hrest_nodup, hrest_ok⟩, hrest_seen⟩
          refine ⟨⟨⟨?_, hrest_nodup⟩, ?_⟩, ?_⟩
          · rintro ⟨d', hd', heq⟩
            exact hrest_seen d' hd' (Or.inl heq)
          · rintro d' (rfl | hd')
            · exact ⟨reserved, hfields⟩
            · exact hrest_ok d' hd'
          · rintro d' (rfl | hd')
            · exact dup
            · exact fun hmem => hrest_seen d' hd' (Or.inr hmem)
        · rintro ⟨⟨⟨hfresh, hrest_nodup⟩, hok⟩, hseen⟩
          refine ⟨(hok d (Or.inl rfl)).2, ⟨hrest_nodup, fun d' hd' => hok d' (Or.inr hd')⟩,
            fun d' hd' => ?_⟩
          rintro (heq | hmem)
          · exact hfresh ⟨d', hd', heq⟩
          · exact hseen d' (Or.inr hd') hmem

theorem checkDecls_iff (Δ : Decls) : checkDecls Δ = .ok () ↔ DeclsOk Δ := by
  simp [checkDecls_eq_reference, checkDeclsFrom_iff]

theorem checkProgramWith_iff (policy : ArithmeticPolicy) (p : Program) :
    (∃ ds, checkProgramWith policy p = .ok ds) ↔
    DeclsOk p.decls ∧ BodyOkWith policy.permits p.decls [] p.body p.ending := by
  unfold checkProgramWith
  split
  · rename_i hd
    simp [(checkDecls_iff p.decls).mp hd, checkBodyWith_iff]
  · rename_i failure hd
    have h : ¬ DeclsOk p.decls := by
      intro h
      rw [(checkDecls_iff p.decls).mpr h] at hd
      cases hd
    simp [h]

theorem checkProgram_iff (p : Program) :
    (∃ ds, checkProgram p = .ok ds) ↔ Checked p := checkProgramWith_iff .static p

theorem except_isOk_iff {ε α : Type} (r : Except ε α) :
    r.isOk = true ↔ ∃ a, r = .ok a := by
  cases r <;> simp [Except.isOk, Except.toBool]

theorem bodyOkB_iff {Δ : Decls} {Γ : Ctx} {ss : List Stmt} {r : Terminator} :
    bodyOkB Δ Γ ss r = true ↔ BodyOk Δ Γ ss r := by
  rw [bodyOkB, except_isOk_iff, checkBody_iff]

/-- **Checker correspondence.** The checker accepts a program exactly when the judgments do. -/
theorem check_iff (p : Program) : check p = true ↔ Checked p := by
  rw [check, except_isOk_iff, checkProgram_iff]

/-! ### Checked and unchecked admission: the arithmetic policy split

The static (checked) and runtime (unchecked) policies run the same checker. They differ only in the
arithmetic evidence premise, which the runtime policy grants. So they agree on every statement
before the first addition the static policy cannot discharge: a non-arithmetic refusal is the same
refusal under both policies, static success implies runtime success with no discharges, and after
a static evidence refusal at position `k` the runtime policy either admits or refuses at a position
`> k`. Conversely, a runtime refusal is the static refusal, or comes strictly after a static
evidence refusal. -/

private theorem checkStmtExprWith_runtime_ok {ev : Ctx → Expr → Bool} {Δ : Decls} {Γ : Ctx}
    {t : Ty} {e : Expr} {next : Ctx} (h : checkStmtExprWith ev Δ Γ t e = .ok next) :
    checkStmtExprWith (fun _ _ => true) Δ Γ t e = .ok next := by
  unfold checkStmtExprWith at h ⊢
  cases hr : requireExprType Δ Γ.tys t e with
  | error => simp [hr, bind, Except.bind] at h
  | ok u =>
    cases ha : readAtoms Δ Γ 0 e.atoms with
    | error => simp [hr, ha, bind, Except.bind] at h
    | ok n =>
      simp only [hr, ha, bind, Except.bind] at h ⊢
      split at h
      · exact h
      · cases h

private theorem checkStmtExprWith_runtime_error {ev : Ctx → Expr → Bool} {Δ : Decls} {Γ : Ctx}
    {t : Ty} {e : Expr} {r : Admission.Fault} (h : checkStmtExprWith ev Δ Γ t e = .error r)
    (hr : r.2 ≠ .additionOverflowUnproven) :
    checkStmtExprWith (fun _ _ => true) Δ Γ t e = .error r := by
  unfold checkStmtExprWith at h ⊢
  cases hreq : requireExprType Δ Γ.tys t e with
  | error => simpa [hreq, bind, Except.bind] using h
  | ok u =>
    cases ha : readAtoms Δ Γ 0 e.atoms with
    | error => simpa [hreq, ha, bind, Except.bind] using h
    | ok n =>
      simp only [hreq, ha, bind, Except.bind] at h
      split at h
      · cases h
      · cases h; exact absurd rfl hr

private theorem checkStmtWith_runtime_ok {ev : Ctx → Expr → Bool} {Δ : Decls} {Γ Γ' : Ctx}
    {s : Stmt} (h : checkStmtWith ev Δ Γ s = .ok Γ') :
    checkStmtWith (fun _ _ => true) Δ Γ s = .ok Γ' := by
  cases s with
  | let_ b t e =>
    cases b with
    | name x =>
      simp only [checkStmtWith, bind, Except.bind] at h ⊢
      by_cases hf : Fresh Γ x
      · simp only [hf, ↓reduceIte] at h ⊢
        cases he : checkStmtExprWith ev Δ Γ t e with
        | error => simp [he] at h
        | ok n => simp only [he] at h; simp only [checkStmtExprWith_runtime_ok he]; exact h
      · simp [hf] at h
    | wild =>
      simp only [checkStmtWith, bind, Except.bind] at h ⊢
      cases he : checkStmtExprWith ev Δ Γ t e with
      | error => simp [he] at h
      | ok n => simp only [he] at h; simp only [checkStmtExprWith_runtime_ok he]; exact h
  | letStruct name pat e =>
    simp only [checkStmtWith, bind, Except.bind] at h ⊢
    cases he : checkStmtExprWith ev Δ Γ (.struct name) e with
    | error => simp [he] at h
    | ok n => simp only [he] at h; simp only [checkStmtExprWith_runtime_ok he]; exact h

private theorem checkStmtWith_runtime_error {ev : Ctx → Expr → Bool} {Δ : Decls} {Γ : Ctx}
    {s : Stmt} {r : Admission.Fault} (h : checkStmtWith ev Δ Γ s = .error r)
    (hr : r.2 ≠ .additionOverflowUnproven) :
    checkStmtWith (fun _ _ => true) Δ Γ s = .error r := by
  cases s with
  | let_ b t e =>
    cases b with
    | name x =>
      simp only [checkStmtWith, bind, Except.bind] at h ⊢
      by_cases hf : Fresh Γ x
      · simp only [hf, ↓reduceIte] at h ⊢
        cases he : checkStmtExprWith ev Δ Γ t e with
        | error r' =>
          simp only [he, Except.error.injEq] at h
          subst h
          simp only [checkStmtExprWith_runtime_error he hr]
        | ok n => simp only [he] at h; simp only [checkStmtExprWith_runtime_ok he]; exact h
      · simp only [hf, ↓reduceIte] at h ⊢; exact h
    | wild =>
      simp only [checkStmtWith, bind, Except.bind] at h ⊢
      cases he : checkStmtExprWith ev Δ Γ t e with
      | error r' =>
        simp only [he, Except.error.injEq] at h
        subst h
        simp only [checkStmtExprWith_runtime_error he hr]
      | ok n => simp only [he] at h; simp only [checkStmtExprWith_runtime_ok he]; exact h
  | letStruct name pat e =>
    simp only [checkStmtWith, bind, Except.bind] at h ⊢
    cases he : checkStmtExprWith ev Δ Γ (.struct name) e with
    | error r' =>
      simp only [he, Except.error.injEq] at h
      subst h
      simp only [checkStmtExprWith_runtime_error he hr]
    | ok n => simp only [he] at h; simp only [checkStmtExprWith_runtime_ok he]; exact h

/-! ### An addition without evidence passes every later check in its own statement

The evidence test is the only source of `additionOverflowUnproven`: no typing, read or pattern check
produces it. So a statement the static policy refuses for missing evidence is an addition whose
typing and reads succeeded, and the runtime policy, which has no evidence test, admits it. -/

private abbrev NotEvidenceR (r : Admission.Reason) : Prop := r ≠ .additionOverflowUnproven

private abbrev NotEvidence (f : Admission.Fault) : Prop := NotEvidenceR f.2

private theorem bind_error {ε α β : Type} {x : Except ε α} {f : α → Except ε β} {e : ε}
    (h : (x >>= f) = .error e) : x = .error e ∨ ∃ a, x = .ok a ∧ f a = .error e := by
  cases x with
  | error a => exact .inl (by simpa [bind, Except.bind] using h)
  | ok a => exact .inr ⟨a, rfl, h⟩

private theorem mapError_error {ε ε' α : Type} {g : ε → ε'} {x : Except ε α} {e : ε'}
    (h : x.mapError g = .error e) : ∃ e₀, x = .error e₀ ∧ e = g e₀ := by
  cases x with
  | error e₀ => cases h; exact ⟨e₀, rfl, rfl⟩
  | ok => cases h

private theorem rejectFound_not_evidence {α ε : Type} {P : ε → Prop} {found : Option α}
    {reason : α → ε} {r : ε}
    (h : rejectFound found reason = .error r) (hr : ∀ a, P (reason a)) : P r := by
  cases found with
  | none => cases h
  | some a => cases h; exact hr a

private theorem inferAddOperand_not_evidence {Γ : TyCtx} {a : Atom} {r : Admission.Reason}
    (h : inferAddOperand Γ a = .error r) : NotEvidenceR r := by
  unfold inferAddOperand at h
  split at h <;> cases h <;> nofun

private theorem checkFieldTypes_not_evidence {Γ : TyCtx} {d : StructDecl} :
    ∀ {fs : List (Name × Atom)} {slot : Nat} {r : Admission.Fault},
      checkFieldTypes Γ d slot fs = .error r → NotEvidence r
  | [], _, _, h => by cases h
  | (field, atom) :: rest, slot, r, h => by
    simp only [checkFieldTypes] at h
    split at h
    · rcases bind_error h with h | ⟨actual, _, h⟩
      · obtain ⟨_, _, rfl⟩ := mapError_error h; nofun
      · split at h
        · exact checkFieldTypes_not_evidence h
        · cases h; nofun
    · cases h; nofun

private theorem checkFields_not_evidence {Γ : TyCtx} {d : StructDecl} {fs : List (Name × Atom)}
    {r : Admission.Fault} (h : checkFields Γ d fs = .error r) : NotEvidence r := by
  simp only [checkFields] at h
  rcases bind_error h with h | ⟨_, _, h⟩
  · exact rejectFound_not_evidence (P := NotEvidence) h (fun _ => nofun)
  rcases bind_error h with h | ⟨_, _, h⟩
  · exact checkFieldTypes_not_evidence h
  · exact rejectFound_not_evidence (P := NotEvidence) h (fun _ => nofun)

private theorem inferExprType_not_evidence {Δ : Decls} {Γ : TyCtx} {e : Expr}
    {r : Admission.Fault} (h : inferExprType Δ Γ e = .error r) : NotEvidence r := by
  cases e with
  | atom a =>
    obtain ⟨cause, _, rfl⟩ := mapError_error h
    cases cause <;> simp [NotEvidence, NotEvidenceR]
  | add l r =>
    simp only [inferExprType] at h
    rcases bind_error h with h | ⟨_, _, h⟩
    · obtain ⟨r₀, h₀, rfl⟩ := mapError_error h
      exact inferAddOperand_not_evidence h₀
    rcases bind_error h with h | ⟨_, _, h⟩
    · obtain ⟨r₀, h₀, rfl⟩ := mapError_error h
      exact inferAddOperand_not_evidence h₀
    · split at h
      · cases h
      · cases h; nofun
  | mk s fs =>
    simp only [inferExprType] at h
    split at h
    · rcases bind_error h with h | ⟨_, _, h⟩
      · exact checkFields_not_evidence h
      · cases h
    · cases h; nofun

private theorem requireExprType_not_evidence {Δ : Decls} {Γ : TyCtx} {t : Ty} {e : Expr}
    {r : Admission.Fault} (h : requireExprType Δ Γ t e = .error r) : NotEvidence r := by
  simp only [requireExprType] at h
  rcases bind_error h with h | ⟨_, _, h⟩
  · exact inferExprType_not_evidence h
  · split at h
    · cases h
    · cases h; nofun

private theorem useAtom_not_evidence {Δ : Decls} {Γ : Ctx} {a : Atom} {r : Admission.Reason}
    (h : useAtom Δ Γ a = .error r) : NotEvidenceR r := by
  cases a <;> simp only [useAtom] at h <;> (repeat' split at h) <;> cases h <;> simp [NotEvidenceR]

private theorem readAtoms_not_evidence {Δ : Decls} :
    ∀ {Γ : Ctx} {slot : Nat} {as : List Atom} {r : Admission.Fault},
      readAtoms Δ Γ slot as = .error r → NotEvidence r
  | _, _, [], _, h => by cases h
  | Γ, slot, a :: as, r, h => by
    simp only [readAtoms] at h
    split at h
    · exact readAtoms_not_evidence h
    · rename_i hu; cases h; exact useAtom_not_evidence hu

private theorem checkPattern_not_evidence {d : StructDecl} {pat : List (Name × Binder)}
    {r : Admission.Reason} (h : checkPattern d pat = .error r) : NotEvidenceR r := by
  simp only [checkPattern] at h
  rcases bind_error h with h | ⟨_, _, h⟩
  · exact rejectFound_not_evidence (P := NotEvidenceR) h (fun _ => nofun)
  rcases bind_error h with h | ⟨_, _, h⟩
  · exact rejectFound_not_evidence (P := NotEvidenceR) h (fun _ => nofun)
  · exact rejectFound_not_evidence (P := NotEvidenceR) h (fun _ => nofun)

private theorem checkPatternBinders_not_evidence {Γ : Ctx} {pat : List (Name × Binder)}
    {r : Admission.Reason} (h : checkPatternBinders Γ pat = .error r) : NotEvidenceR r := by
  simp only [checkPatternBinders] at h
  rcases bind_error h with h | ⟨_, _, h⟩
  · exact rejectFound_not_evidence (P := NotEvidenceR) h (fun _ => nofun)
  · exact rejectFound_not_evidence (P := NotEvidenceR) h (fun _ => nofun)

private theorem finishChecks_not_evidence {Δ : Decls} {atReturn : Bool} :
    ∀ {Γ : Ctx} {r : Admission.Reason}, finishChecks Δ atReturn Γ = .error r → NotEvidenceR r
  | [], _, h => by cases h
  | (x, entry) :: rest, r, h => by
    simp only [finishChecks] at h
    split at h
    · cases h; nofun
    · split at h
      · exact finishChecks_not_evidence h
      · cases h; nofun

/-- The terminator's checks never refuse for missing arithmetic evidence. -/
private theorem checkEnd_not_evidence {Δ : Decls} {Γ : Ctx} {ending : Terminator}
    {r : Admission.Fault} (h : checkEnd Δ Γ ending = .error r) : NotEvidence r := by
  cases ending with
  | abort =>
    obtain ⟨r₀, h₀, rfl⟩ := mapError_error h
    exact finishChecks_not_evidence h₀
  | ret a =>
    simp only [checkEnd] at h
    rcases bind_error h with h | ⟨_, _, h⟩
    · exact requireExprType_not_evidence h
    rcases bind_error h with h | ⟨_, _, h⟩
    · obtain ⟨r₀, h₀, rfl⟩ := mapError_error h
      exact useAtom_not_evidence h₀
    · obtain ⟨r₀, h₀, rfl⟩ := mapError_error h
      exact finishChecks_not_evidence h₀

/-- Declaration checks refuse at a declaration, never at a body position. -/
private theorem checkDecls_not_atPosition (k : Nat) (locus : Admission.Locus) (reason : Admission.Reason) :
    ∀ {seen : List Name} {index : Nat} {Δ : Decls},
      checkDeclsFrom seen index Δ ≠ .error (.atPosition k locus reason)
  | _, _, [], h => by cases h
  | seen, index, d :: rest, h => by
    simp only [checkDeclsFrom] at h
    split at h
    · cases h
    · split at h
      · cases h
      · rcases bind_error h with h | ⟨_, _, h⟩
        · cases hf : firstRepeated? (d.fields.map Prod.fst) <;> simp [hf, rejectFound] at h
        · exact checkDecls_not_atPosition k locus reason h

/-- **The missing lemma.** A statement the static policy refuses for missing arithmetic evidence
passes every check the runtime policy makes in that statement. -/
theorem checkStmtWith_evidence_refusal {Δ : Decls} {Γ : Ctx} {s : Stmt} {locus : Admission.Locus}
    (h : checkStmtWith ArithmeticPolicy.static.permits Δ Γ s = .error (locus, .additionOverflowUnproven)) :
    ∃ Γ₁, checkStmtWith ArithmeticPolicy.runtime.permits Δ Γ s = .ok Γ₁ := by
  -- The statement's expression check: typing and reads succeed, and only the evidence fails, so
  -- the expression is an addition at an integer type.
  have expr : ∀ {t e l}, checkStmtExprWith admitted Δ Γ t e = .error (l, .additionOverflowUnproven) →
      (∃ lt, t = .scalar (.int lt)) ∧
        ∃ next, checkStmtExprWith (fun _ _ => true) Δ Γ t e = .ok next := by
    intro t e l he
    unfold checkStmtExprWith at he ⊢
    cases hreq : requireExprType Δ Γ.tys t e with
    | error r' =>
      simp only [hreq, bind, Except.bind, Except.error.injEq] at he
      exact absurd (congrArg Prod.snd he) (requireExprType_not_evidence hreq)
    | ok u =>
      cases ha : readAtoms Δ Γ 0 e.atoms with
      | error r' =>
        simp only [hreq, ha, bind, Except.bind, Except.error.injEq] at he
        exact absurd (congrArg Prod.snd he) (readAtoms_not_evidence ha)
      | ok n =>
        simp only [hreq, ha, bind, Except.bind] at he
        split at he
        · cases he
        · rename_i hev
          refine ⟨?_, n, rfl⟩
          cases e with
          | add l r =>
            obtain ⟨ty, hty, he⟩ := bind_ok_iff.mp hreq
            have : ty = t := by split at he <;> first | exact (by assumption) | cases he
            subst this
            simp only [inferExprType] at hty
            obtain ⟨lt, -, hty⟩ := bind_ok_iff.mp hty
            obtain ⟨rt, -, hty⟩ := bind_ok_iff.mp hty
            split at hty
            · cases hty; exact ⟨lt, rfl⟩
            · cases hty
          | atom => simp [admitted] at hev
          | mk => simp [admitted] at hev
  cases s with
  | let_ b t e =>
    cases b with
    | name x =>
      simp only [checkStmtWith, bind, Except.bind] at h ⊢
      by_cases hf : Fresh Γ x
      · simp only [hf, ↓reduceIte] at h ⊢
        split at h
        · rename_i he
          cases h
          obtain ⟨_, next, hn⟩ := expr he
          simp only [ArithmeticPolicy.permits, hn]
          exact ⟨_, rfl⟩
        · cases h
      · simp [hf] at h
    | wild =>
      simp only [checkStmtWith, bind, Except.bind] at h ⊢
      split at h
      · rename_i he
        cases h
        obtain ⟨⟨lt, rfl⟩, next, hn⟩ := expr he
        simp only [ArithmeticPolicy.permits, hn, Ty.isCopy, ↓reduceIte]
        exact ⟨_, rfl⟩
      · split at h <;> cases h
  | letStruct name pat e =>
    simp only [checkStmtWith, ArithmeticPolicy.permits] at h
    rcases bind_error h with he | ⟨next, he, h⟩
    · obtain ⟨⟨lt, hty⟩, _⟩ := expr he
      cases hty
    · exfalso
      split at h
      · rcases bind_error h with hp | ⟨_, _, h⟩
        · obtain ⟨r₀, h₀, heq⟩ := mapError_error hp
          exact checkPattern_not_evidence h₀ (congrArg Prod.snd heq).symm
        · rcases bind_error h with hb | ⟨_, _, h⟩
          · obtain ⟨r₀, h₀, heq⟩ := mapError_error hb
            exact checkPatternBinders_not_evidence h₀ (congrArg Prod.snd heq).symm
          · cases h
      · cases h

/-- Body refusals are located at or after the starting position. -/
theorem checkCoreBodyWith_error_position {policy : ArithmeticPolicy} {Δ : Decls} {Γ : Ctx}
    {position : Nat} {ss : List Stmt} {ending : Terminator} {r : Admission.Refusal}
    (h : checkCoreBodyWith policy Δ Γ position ss ending = .error r) :
    ∃ k locus reason, r = .atPosition k locus reason ∧ position ≤ k := by
  induction ss generalizing Γ position with
  | nil =>
    unfold checkCoreBodyWith at h
    split at h
    · cases h
    · cases h; exact ⟨_, _, _, rfl, Nat.le_refl _⟩
  | cons s ss ih =>
    unfold checkCoreBodyWith at h
    split at h
    · cases h; exact ⟨_, _, _, rfl, Nat.le_refl _⟩
    · split at h
      · cases h
        obtain ⟨k, locus, reason, rfl, hk⟩ := ih (by assumption)
        exact ⟨k, locus, reason, rfl, Nat.le_of_succ_le hk⟩
      · cases h

private theorem permits_runtime : ArithmeticPolicy.runtime.permits = fun _ _ => true := rfl

/-- The runtime policy issues no discharges. -/
theorem checkCoreBodyWith_runtime_ok {Δ : Decls} {Γ : Ctx} {position : Nat} {ss : List Stmt}
    {ending : Terminator} {ds : List Admission.Discharge}
    (h : checkCoreBodyWith .runtime Δ Γ position ss ending = .ok ds) : ds = [] := by
  induction ss generalizing Γ position ds with
  | nil =>
    simp only [checkCoreBodyWith] at h
    cases hc : checkEnd Δ Γ ending with
    | ok => simp only [hc, Except.ok.injEq] at h; exact h.symm
    | error => simp [hc] at h
  | cons s ss ih =>
    unfold checkCoreBodyWith at h
    split at h
    · cases h
    · split at h
      · cases h
      · rename_i tail htail
        cases h
        simp [ArithmeticPolicy.discharge, ih htail]

/-- **Policy split, body.** -/
theorem checkCoreBodyWith_policy_split (Δ : Decls) (ss : List Stmt) (ending : Terminator) :
    ∀ (Γ : Ctx) (position : Nat),
      match checkCoreBodyWith .static Δ Γ position ss ending with
      | .ok _ => checkCoreBodyWith .runtime Δ Γ position ss ending = .ok []
      | .error (.atPosition k _ .additionOverflowUnproven) =>
        ∀ r, checkCoreBodyWith .runtime Δ Γ position ss ending = .error r →
          ∃ k' locus reason, r = .atPosition k' locus reason ∧ k < k'
      | .error r => checkCoreBodyWith .runtime Δ Γ position ss ending = .error r := by
  induction ss with
  | nil =>
    intro Γ position
    simp only [checkCoreBodyWith]
    cases hend : checkEnd Δ Γ ending with
    | ok => rfl
    | error fault =>
      obtain ⟨locus, reason⟩ := fault
      simp only
      split
      · rename_i heq; cases heq
      · rename_i heq; cases heq; exact absurd rfl (checkEnd_not_evidence hend)
      · rename_i heq; exact heq
  | cons s ss ih =>
    intro Γ position
    cases hs : checkStmtWith ArithmeticPolicy.static.permits Δ Γ s with
    | error fault =>
      obtain ⟨locus, reason⟩ := fault
      have hstatic : checkCoreBodyWith .static Δ Γ position (s :: ss) ending =
          .error (.atPosition position locus reason) := by
        simp [checkCoreBodyWith, hs]
      rw [hstatic]
      by_cases hr : reason = .additionOverflowUnproven
      · subst hr
        intro r hrun
        obtain ⟨Γ₁, hpass⟩ := checkStmtWith_evidence_refusal hs
        have htail : checkCoreBodyWith .runtime Δ Γ₁ (position + 1) ss ending = .error r := by
          rw [checkCoreBodyWith, hpass] at hrun
          simp only at hrun
          cases hc : checkCoreBodyWith .runtime Δ Γ₁ (position + 1) ss ending with
          | error e => rw [hc] at hrun; exact hrun
          | ok => rw [hc] at hrun; cases hrun
        obtain ⟨k', locus', reason', rfl, hk⟩ := checkCoreBodyWith_error_position htail
        exact ⟨k', locus', reason', rfl, hk⟩
      · have hrun : checkStmtWith ArithmeticPolicy.runtime.permits Δ Γ s = .error (locus, reason) :=
          checkStmtWith_runtime_error hs hr
        have : checkCoreBodyWith .runtime Δ Γ position (s :: ss) ending =
            .error (.atPosition position locus reason) := by
          simp [checkCoreBodyWith, hrun]
        split
        · rename_i heq; cases heq
        · rename_i k heq; cases heq; exact absurd rfl hr
        · rename_i heq; rw [this]; exact heq
    | ok Γ₁ =>
      have hrun : checkStmtWith ArithmeticPolicy.runtime.permits Δ Γ s = .ok Γ₁ :=
        checkStmtWith_runtime_ok hs
      have hstatic : checkCoreBodyWith .static Δ Γ position (s :: ss) ending =
          match checkCoreBodyWith .static Δ Γ₁ (position + 1) ss ending with
          | .error refusal => .error refusal
          | .ok tail => .ok ((ArithmeticPolicy.static.discharge position Γ s).toList ++ tail) := by
        rw [checkCoreBodyWith, hs]; rfl
      have hruntime : checkCoreBodyWith .runtime Δ Γ position (s :: ss) ending =
          match checkCoreBodyWith .runtime Δ Γ₁ (position + 1) ss ending with
          | .error refusal => .error refusal
          | .ok tail => .ok ((ArithmeticPolicy.runtime.discharge position Γ s).toList ++ tail) := by
        rw [checkCoreBodyWith, hrun]; rfl
      have ih' := ih Γ₁ (position + 1)
      rw [hstatic, hruntime]
      cases htail : checkCoreBodyWith .static Δ Γ₁ (position + 1) ss ending with
      | ok tail =>
        rw [htail] at ih'
        simp [ih', ArithmeticPolicy.discharge]
      | error refusal =>
        rw [htail] at ih'
        simp only
        split at ih'
        · rename_i heq; cases heq
        · rename_i k heq
          cases heq
          intro r hr
          cases hrt' : checkCoreBodyWith .runtime Δ Γ₁ (position + 1) ss ending with
          | ok => rw [hrt'] at hr; cases hr
          | error r' =>
            rw [hrt'] at hr
            cases hr
            exact ih' _ hrt'
        · rw [ih']

/-- **Checked/unchecked agreement through the shared prefix, with the arithmetic policy split.**
Static (checked) admission and runtime (unchecked) admission of the same Core program agree except
where the static policy cannot discharge an addition: static success is runtime success with no
discharges; a static refusal other than missing arithmetic evidence is the runtime refusal,
verbatim; and after a static evidence refusal at position `k`, any runtime refusal is located
strictly after `k`: the runtime policy admits the same prefix before `k` and the statement at `k`
itself (`checkStmtWith_evidence_refusal`). -/
theorem checkProgramWith_policy_split (p : Program) :
    match checkProgram p with
    | .ok _ => checkProgramWith .runtime p = .ok []
    | .error (.atPosition k _ .additionOverflowUnproven) =>
      ∀ r, checkProgramWith .runtime p = .error r →
        ∃ k' locus reason, r = .atPosition k' locus reason ∧ k < k'
    | .error r => checkProgramWith .runtime p = .error r := by
  unfold checkProgram checkProgramWith
  cases hd : checkDecls p.decls with
  | error reason =>
    simp only
    split
    · rename_i heq; cases heq
    · rename_i heq; cases heq; exact absurd (checkDecls_eq_reference _ ▸ hd) (checkDecls_not_atPosition _ _ _)
    · rename_i heq; exact heq
  | ok u => exact checkCoreBodyWith_policy_split p.decls p.body p.ending [] 0

/-- A runtime (unchecked) refusal is the static (checked) refusal, or comes strictly after a static
refusal for missing arithmetic evidence. -/
theorem checkProgramWith_runtime_error {p : Program} {r : Admission.Refusal}
    (h : checkProgramWith .runtime p = .error r) :
    checkProgram p = .error r ∨
      ∃ k locus k' locus' reason, checkProgram p = .error (.atPosition k locus .additionOverflowUnproven) ∧
        r = .atPosition k' locus' reason ∧ k < k' := by
  have split := checkProgramWith_policy_split p
  cases hs : checkProgram p with
  | ok ds => rw [hs] at split; try simp only at split
             rw [split] at h; cases h
  | error r₀ =>
    rw [hs] at split
    try simp only at split
    split at split
    · rename_i heq; cases heq
    · rename_i k locus heq
      cases heq
      obtain ⟨k', locus', reason, rfl, hk⟩ := split r h
      exact .inr ⟨k, locus, k', locus', reason, rfl, rfl, hk⟩
    · rename_i heq
      rw [split] at h
      cases h
      exact .inl heq

/-- A body is refused exactly at its earliest refused position: the statements before it are
admitted in turn, and the statement there, or the terminator, is refused. -/
theorem checkCoreBodyWith_error_iff (policy : ArithmeticPolicy) (Δ : Decls) (ending : Terminator) :
    ∀ (ss : List Stmt) (Γ : Ctx) (pos : Nat) (r : Admission.Refusal),
      checkCoreBodyWith policy Δ Γ pos ss ending = .error r ↔
        ∃ k Γ' locus reason, k ≤ ss.length ∧ AdmitsPrefix policy.permits Δ Γ (ss.take k) Γ' ∧
          RefusedAt policy.permits Δ Γ' ending ss[k]? (locus, reason) ∧
          r = .atPosition (pos + k) locus reason
  | [], Γ, pos, r => by
    constructor
    · intro h
      simp only [checkCoreBodyWith] at h
      split at h
      · cases h
      · rename_i locus reason hend
        cases h
        exact ⟨0, Γ, locus, reason, Nat.le_refl _, rfl, by simpa [RefusedAt] using hend, rfl⟩
    · rintro ⟨k, Γ', locus, reason, hk, hpre, hend, rfl⟩
      have hk0 : k = 0 := Nat.le_zero.mp hk
      subst hk0
      cases hpre
      simp only [List.getElem?_nil, RefusedAt] at hend
      simp [checkCoreBodyWith, hend]
  | s :: ss, Γ, pos, r => by
    cases hs : checkStmtWith policy.permits Δ Γ s with
    | error e =>
      obtain ⟨el, er⟩ := e
      constructor
      · intro h
        simp only [checkCoreBodyWith, hs, Except.error.injEq] at h
        subst h
        exact ⟨0, Γ, el, er, Nat.zero_le _, rfl, by simpa [RefusedAt] using hs, rfl⟩
      · rintro ⟨k, Γ', locus, reason, hk, hpre, hat, rfl⟩
        cases k with
        | zero =>
          cases hpre
          simp only [List.getElem?_cons_zero, RefusedAt] at hat
          rw [hs] at hat
          cases hat
          simp [checkCoreBodyWith, hs]
        | succ j =>
          obtain ⟨Γ₁, hok, -⟩ := hpre
          rw [hs] at hok
          cases hok
    | ok Γ₁ =>
      have ih := checkCoreBodyWith_error_iff policy Δ ending ss Γ₁ (pos + 1) r
      have hbody : checkCoreBodyWith policy Δ Γ pos (s :: ss) ending = .error r ↔
          checkCoreBodyWith policy Δ Γ₁ (pos + 1) ss ending = .error r := by
        simp only [checkCoreBodyWith, hs]
        split <;> simp_all
      rw [hbody, ih]
      constructor
      · rintro ⟨k, Γ', locus, reason, hk, hpre, hat, rfl⟩
        refine ⟨k + 1, Γ', locus, reason, Nat.succ_le_succ hk, ⟨Γ₁, hs, hpre⟩, by simpa using hat, ?_⟩
        rw [Nat.add_assoc, Nat.add_comm 1 k]
      · rintro ⟨k, Γ', locus, reason, hk, hpre, hat, rfl⟩
        cases k with
        | zero =>
          cases hpre
          simp only [List.getElem?_cons_zero, RefusedAt] at hat
          rw [hs] at hat
          cases hat
        | succ j =>
          obtain ⟨Γ₂, hok, hpre⟩ := hpre
          rw [hs] at hok
          cases hok
          refine ⟨j, Γ', locus, reason, Nat.le_of_succ_le_succ hk, hpre, by simpa using hat, ?_⟩
          rw [Nat.add_assoc, Nat.add_comm 1 j]

/-- **Earliest Core refusal.** Core admission refuses a program exactly with the refusal
`CoreFirstRefusal` owes it: the first refused declaration, else the earliest refused position. -/
theorem checkProgramWith_error_iff (policy : ArithmeticPolicy) (p : Program) (r : Admission.Refusal) :
    checkProgramWith policy p = .error r ↔ CoreFirstRefusal policy p r := by
  unfold checkProgramWith CoreFirstRefusal
  cases hd : checkDecls p.decls with
  | error e => simp
  | ok u =>
    cases u
    simp only [reduceCtorEq, false_or, true_and]
    rw [checkCoreBodyWith_error_iff policy p.decls p.ending p.body [] 0 r]
    simp only [Nat.zero_add]

end ConcreteSpec
