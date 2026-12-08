import ConcreteSpec.Admission.Types
import ConcreteSpec.Proofs.Checker
import ConcreteSpec.Spec.Basics
import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.Slice1Checker
import ConcreteSpec.Spec.Slice1Ownership
import ConcreteSpec.Spec.Slice1Refusal
import ConcreteSpec.Spec.Slice1Syntax
import ConcreteSpec.Spec.Statics

/-!
# The checker refuses with the refusal the specification owes

PROPOSED: not normative until the owner freezes Core (ROADMAP A2c). Part of `ConcreteSpec.Proofs`.

Each layer of the executable checker (`Spec/Slice1Checker.lean`) fails exactly when the declarative
refusal relation of the same construct (`Spec/Slice1Refusal.lean`) holds, with the same fault:
atoms, addition operands, field initializers, expressions, reads, statements, terminators and
declarations. `checkProgramWith_error_iff_refused` assembles them: Core admission refuses a
program exactly with the refusal `CoreRefused` owes it.
-/

namespace ConcreteSpec
open Core (AList)
open Admission (AtomTypeFailure OperandTypeFailure Reason Refusal Locus Fault)


private theorem bindE {ε α β : Type} {x : Except ε α} {f : α → Except ε β} {e : ε} :
    (x >>= f) = .error e ↔ x = .error e ∨ ∃ a, x = .ok a ∧ f a = .error e := by
  cases x <;> simp [Bind.bind, Except.bind]

private theorem mapE {ε ε' α : Type} {g : ε → ε'} {x : Except ε α} {e : ε'} :
    x.mapError g = .error e ↔ ∃ e₀, x = .error e₀ ∧ g e₀ = e := by
  cases x <;> simp [Except.mapError]

private theorem rejectE {α ε : Type} {found : Option α} {mk : α → ε} {r : ε} :
    rejectFound found mk = .error r ↔ ∃ a, found = some a ∧ r = mk a := by
  cases found <;> simp [rejectFound, eq_comm]

private theorem firstRepeated_seen {α : Type} [DecidableEq α] : ∀ (xs seen : List α) (x : α),
    firstRepeated? xs seen = some x ↔
      ∃ pre post, xs = pre ++ x :: post ∧ (x ∈ seen ∨ x ∈ pre) ∧ pre.Nodup ∧ ∀ y ∈ pre, y ∉ seen
  | [], seen, x => by simp [firstRepeated?]
  | y :: rest, seen, x => by
    by_cases hy : y ∈ seen
    · simp only [firstRepeated?, hy, ↓reduceIte, Option.some.injEq]
      constructor
      · rintro rfl; exact ⟨[], rest, rfl, .inl hy, .nil, by simp⟩
      · rintro ⟨pre, post, heq, -, -, hpre⟩
        cases pre with
        | nil => simp only [List.nil_append, List.cons.injEq] at heq; exact heq.1
        | cons z pre' =>
          simp only [List.cons_append, List.cons.injEq] at heq
          exact absurd (heq.1 ▸ hy) (hpre z List.mem_cons_self)
    · simp only [firstRepeated?, hy, ↓reduceIte, firstRepeated_seen rest (y :: seen) x]
      constructor
      · rintro ⟨pre, post, rfl, hx, hnd, hpre⟩
        refine ⟨y :: pre, post, rfl, ?_, ?_, ?_⟩
        · rcases hx with hx | hx
          · rcases List.mem_cons.mp hx with rfl | hx
            · exact .inr List.mem_cons_self
            · exact .inl hx
          · exact .inr (List.mem_cons_of_mem _ hx)
        · exact List.nodup_cons.mpr ⟨fun h => hpre y h List.mem_cons_self, hnd⟩
        · intro z hz
          rcases List.mem_cons.mp hz with rfl | hz
          · exact hy
          · exact fun h => hpre z hz (List.mem_cons_of_mem _ h)
      · rintro ⟨pre, post, heq, hx, hnd, hpre⟩
        cases pre with
        | nil =>
          simp only [List.nil_append, List.cons.injEq] at heq
          obtain ⟨rfl, -⟩ := heq
          simp at hx; exact absurd hx hy
        | cons z pre' =>
          simp only [List.cons_append, List.cons.injEq] at heq
          obtain ⟨rfl, rfl⟩ := heq
          obtain ⟨hz, hnd'⟩ := List.nodup_cons.mp hnd
          refine ⟨pre', post, rfl, ?_, hnd', ?_⟩
          · rcases hx with hx | hx
            · exact .inl (List.mem_cons_of_mem _ hx)
            · rcases List.mem_cons.mp hx with rfl | hx
              · exact .inl List.mem_cons_self
              · exact .inr hx
          · intro w hw hmem
            rcases List.mem_cons.mp hmem with rfl | hmem
            · exact hz hw
            · exact hpre w (List.mem_cons_of_mem _ hw) hmem

theorem firstRepeated_eq_some {α : Type} [DecidableEq α] (xs : List α) (x : α) :
    firstRepeated? xs = some x ↔ FirstRepeat xs x := by
  rw [firstRepeated_seen]
  simp [FirstRepeat]

theorem find?_eq_some_iff_first {α : Type} (p : α → Bool) (xs : List α) (a : α) :
    xs.find? p = some a ↔ FirstWhere (fun a => p a = true) xs a := by
  rw [List.find?_eq_some_iff_append]
  simp only [FirstWhere, Bool.not_eq_true']
  constructor
  · rintro ⟨hp, pre, post, rfl, hpre⟩
    exact ⟨pre, post, rfl, hp, fun b hb => by simp [hpre b hb]⟩
  · rintro ⟨pre, post, rfl, hp, hpre⟩
    exact ⟨hp, pre, post, rfl, fun b hb => by simpa using hpre b hb⟩

/-- `FirstRefused` on a cons: the head is refused, or it is not and the first refusal is later. -/
theorem firstRefused_cons {α β : Type} {R : α → β → Prop} {x : α} {xs : List α} {i : Nat} {b : β} :
    FirstRefused R (x :: xs) i b ↔
      (i = 0 ∧ R x b) ∨ ∃ j, i = j + 1 ∧ (∀ b', ¬ R x b') ∧ FirstRefused R xs j b := by
  constructor
  · rintro ⟨h, hr, hfirst⟩
    cases i with
    | zero => exact .inl ⟨rfl, hr⟩
    | succ j =>
      refine .inr ⟨j, rfl, fun b' => hfirst 0 (Nat.zero_lt_succ _) b', ?_⟩
      exact ⟨Nat.lt_of_succ_lt_succ h, hr, fun k hk b' => hfirst (k + 1) (Nat.succ_lt_succ hk) b'⟩
  · rintro (⟨rfl, hr⟩ | ⟨j, rfl, hx, h, hr, hfirst⟩)
    · exact ⟨Nat.zero_lt_succ _, hr, fun _ hj => absurd hj (Nat.not_lt_zero _)⟩
    · refine ⟨Nat.succ_lt_succ h, hr, fun k hk b' => ?_⟩
      cases k with
      | zero => exact hx b'
      | succ k => exact hfirst k (Nat.lt_of_succ_lt_succ hk) b'

theorem not_firstRefused_nil {α β : Type} {R : α → β → Prop} {i : Nat} {b : β} :
    ¬ FirstRefused R [] i b := fun ⟨h, _⟩ => absurd h (Nat.not_lt_zero _)

/-! ### Typing -/

theorem inferAtomType_error_iff {Γ : TyCtx} {a : Atom} {c : AtomTypeFailure} :
    inferAtomType Γ a = .error c ↔ AtomUntyped Γ a c := by
  constructor
  · intro h
    cases a with
    | int t n =>
      simp only [inferAtomType] at h
      split at h
      · cases h
      · cases h; exact .range (Bool.eq_false_iff.mpr ‹_›)
    | bool => cases h
    | copy x =>
      simp only [inferAtomType] at h
      split at h
      · cases h
      · cases h; exact .copy ‹_›
    | move x =>
      simp only [inferAtomType] at h
      split at h
      · cases h
      · cases h; exact .move ‹_›
  · intro h
    cases h <;> simp_all [inferAtomType]

theorem inferAddOperand_error_iff {Δ : Decls} {Γ : TyCtx} {a : Atom} {r : Reason} :
    inferAddOperand Γ a = .error r ↔ ∃ c, r = .additionOperandType a c ∧ OperandRefused Δ Γ a c := by
  unfold inferAddOperand
  cases hi : inferAtomType Γ a with
  | error c =>
    simp only [Except.error.injEq]
    constructor
    · rintro rfl; exact ⟨_, rfl, .untyped (inferAtomType_error_iff.mp hi)⟩
    · rintro ⟨c', rfl, hc⟩
      cases hc with
      | untyped hu => rw [inferAtomType_error_iff.mpr hu] at hi; cases hi; rfl
      | notInteger ht => rw [(inferAtomType_iff (Δ := Δ)).mpr ht] at hi; cases hi
  | ok ty =>
    have hty : HasType Δ Γ (.atom a) ty := (inferAtomType_iff (Δ := Δ)).mp hi
    have notUntyped : ∀ c, ¬ AtomUntyped Γ a c := fun c hu => by
      rw [inferAtomType_error_iff.mpr hu] at hi; cases hi
    have refused : ∀ c, OperandRefused Δ Γ a c → c = .wrongType ty := by
      intro c hc
      cases hc with
      | untyped hu => exact absurd hu (notUntyped _)
      | notInteger ht _ =>
        rw [(inferAtomType_iff (Δ := Δ)).mpr ht] at hi; cases hi; rfl
    rcases ty with (⟨t⟩ | _) | s
    · simp only [reduceCtorEq, false_iff]
      rintro ⟨c, rfl, hc⟩
      cases refused c hc
      cases hc with
      | notInteger _ hn => exact hn t rfl
    all_goals
      simp only [Except.error.injEq]
      constructor
      · rintro rfl; exact ⟨_, rfl, .notInteger hty (by intro t h; cases h)⟩
      · rintro ⟨c, rfl, hc⟩; rw [refused c hc]

/-- A head refused with exactly one refusal fixes `FirstRefused` at index 0. -/
theorem firstRefused_cons_refused {α β : Type} {R : α → β → Prop} {x : α} {xs : List α} {b : β}
    (hb : R x b) (huniq : ∀ b', R x b' → b' = b) {i : Nat} {b' : β} :
    FirstRefused R (x :: xs) i b' ↔ i = 0 ∧ b' = b := by
  rw [firstRefused_cons]
  constructor
  · rintro (⟨rfl, h⟩ | ⟨_, _, hx, _⟩)
    · exact ⟨rfl, huniq _ h⟩
    · exact absurd hb (hx b)
  · rintro ⟨rfl, rfl⟩; exact .inl ⟨rfl, hb⟩

/-- A head with no refusal shifts `FirstRefused` by one. -/
theorem firstRefused_cons_ok {α β : Type} {R : α → β → Prop} {x : α} {xs : List α}
    (hx : ∀ b, ¬ R x b) {i : Nat} {b : β} :
    FirstRefused R (x :: xs) i b ↔ ∃ j, i = j + 1 ∧ FirstRefused R xs j b := by
  rw [firstRefused_cons]
  constructor
  · rintro (⟨_, h⟩ | ⟨j, rfl, _, h⟩)
    · exact absurd h (hx b)
    · exact ⟨j, rfl, h⟩
  · rintro ⟨j, rfl, h⟩; exact .inr ⟨j, rfl, hx, h⟩

private theorem fieldRefused_of_typed {Δ : Decls} {Γ : TyCtx} {d : StructDecl} {f : Name} {a : Atom}
    {st : STy} (hl : AList.lookup d.fields f = some st) (ht : AtomTy Γ a st) :
    ∀ r, ¬ FieldRefused Δ Γ d (f, a) r := by
  intro r h
  have hok := atomTy_iff.mpr ht
  cases h with
  | undeclared h' => rw [hl] at h'; cases h'
  | untyped _ hu => rw [inferAtomType_error_iff.mpr hu] at hok; cases hok
  | mistyped h' hty hne =>
    rw [hl] at h'; cases h'
    have h1 := (inferAtomType_iff (Δ := Δ)).mpr hty
    rw [hok] at h1; cases h1; exact hne rfl

theorem checkFieldTypes_error_iff {Δ : Decls} {Γ : TyCtx} {d : StructDecl} :
    ∀ {slot : Nat} {fs : List (Name × Atom)} {f : Fault},
      checkFieldTypes Γ d slot fs = .error f ↔
        ∃ i r, FirstRefused (FieldRefused Δ Γ d) fs i r ∧ f = (.operand (slot + i), r)
  | _, [], _ => by simp [checkFieldTypes, not_firstRefused_nil]
  | slot, (field, atom) :: rest, f => by
    simp only [checkFieldTypes]
    cases hl : AList.lookup d.fields field with
    | none =>
      have hb : FieldRefused Δ Γ d (field, atom) (.unknownStructField d.name field) := .undeclared hl
      have hu : ∀ b, FieldRefused Δ Γ d (field, atom) b → b = .unknownStructField d.name field := by
        intro b h; cases h <;> simp_all
      simp only [firstRefused_cons_refused hb hu, Except.error.injEq]
      constructor
      · rintro rfl; exact ⟨0, _, ⟨rfl, rfl⟩, rfl⟩
      · rintro ⟨i, r, ⟨rfl, rfl⟩, rfl⟩; rfl
    | some st =>
      simp only
      cases hi : inferAtomType Γ atom with
      | error c =>
        have hb : FieldRefused Δ Γ d (field, atom) (.structFieldType d.name field atom st (.atomFailure c)) :=
          .untyped hl (inferAtomType_error_iff.mp hi)
        have hu : ∀ b, FieldRefused Δ Γ d (field, atom) b →
            b = .structFieldType d.name field atom st (.atomFailure c) := by
          intro b h
          cases h with
          | undeclared h' => rw [hl] at h'; cases h'
          | untyped h' hu' =>
            rw [hl] at h'; cases h'; rw [inferAtomType_error_iff.mpr hu'] at hi; cases hi; rfl
          | mistyped h' hty _ => rw [(inferAtomType_iff (Δ := Δ)).mpr hty] at hi; cases hi
        simp only [firstRefused_cons_refused hb hu, Except.mapError, Bind.bind, Except.bind, Except.error.injEq]
        constructor
        · rintro rfl; exact ⟨0, _, ⟨rfl, rfl⟩, rfl⟩
        · rintro ⟨i, r, ⟨rfl, rfl⟩, rfl⟩; rfl
      | ok actual =>
        simp only [Except.mapError, Bind.bind, Except.bind]
        by_cases heq : actual = .scalar st
        · subst heq
          have hx := fieldRefused_of_typed (Δ := Δ) hl (atomTy_iff.mp hi)
          simp only [↓reduceIte, firstRefused_cons_ok hx]
          rw [checkFieldTypes_error_iff]
          constructor
          · rintro ⟨j, r, h, rfl⟩
            exact ⟨j + 1, r, ⟨j, rfl, h⟩, by simp [Nat.add_assoc, Nat.add_comm 1 j]⟩
          · rintro ⟨i, r, ⟨j, rfl, h⟩, rfl⟩
            exact ⟨j, r, h, by simp [Nat.add_assoc, Nat.add_comm 1 j]⟩
        · have hty := (inferAtomType_iff (Δ := Δ)).mp hi
          have hb : FieldRefused Δ Γ d (field, atom) (.structFieldType d.name field atom st (.wrongType actual)) :=
            .mistyped hl hty heq
          have hu : ∀ b, FieldRefused Δ Γ d (field, atom) b →
              b = .structFieldType d.name field atom st (.wrongType actual) := by
            intro b h
            cases h with
            | undeclared h' => rw [hl] at h'; cases h'
            | untyped _ hu' => rw [inferAtomType_error_iff.mpr hu'] at hi; cases hi
            | mistyped h' hty' _ =>
              rw [hl] at h'; cases h'
              rw [(inferAtomType_iff (Δ := Δ)).mpr hty'] at hi; cases hi; rfl
          simp only [heq, ↓reduceIte, firstRefused_cons_refused hb hu, Except.error.injEq]
          constructor
          · rintro rfl; exact ⟨0, _, ⟨rfl, rfl⟩, rfl⟩
          · rintro ⟨i, r, ⟨rfl, rfl⟩, rfl⟩; rfl

/-! ### Reads -/

theorem useAtom_error_iff {Δ : Decls} {Γ : Ctx} {a : Atom} {r : Reason} :
    useAtom Δ Γ a = .error r ↔ ReadRefused Δ Γ a r := by
  constructor
  · intro h
    cases a with
    | int | bool => cases h
    | copy x =>
      simp only [useAtom] at h
      cases hl : AList.lookup Γ x with
      | none => rw [hl] at h; cases h; exact .copyUnbound hl
      | some e =>
        rw [hl] at h
        cases hlive : e.live <;> cases hc : e.ty.isCopy Δ <;> simp [hlive, hc] at h <;> subst h
        · exact .copyMoved hl hlive
        · exact .copyMoved hl hlive
        · exact .copyLinear hl hlive hc
    | move x =>
      simp only [useAtom] at h
      cases hl : AList.lookup Γ x with
      | none => rw [hl] at h; cases h; exact .moveUnbound hl
      | some e =>
        rw [hl] at h
        cases hlive : e.live <;> cases hc : e.ty.isCopy Δ <;> simp [hlive, hc] at h <;> subst h
        · exact .moveMoved hl hlive
        · exact .moveMoved hl hlive
        · exact .moveCopy hl hlive hc
  · intro h
    cases h <;> simp_all [useAtom]

theorem readAtoms_error_iff {Δ : Decls} :
    ∀ {Γ : Ctx} {slot : Nat} {as : List Atom} {f : Fault},
      readAtoms Δ Γ slot as = .error f ↔ ∃ i r, ReadsRefused Δ Γ as i r ∧ f = (.operand (slot + i), r)
  | _, _, [], _ => by
    simp only [readAtoms, reduceCtorEq, false_iff]
    rintro ⟨i, r, ⟨_, h, _⟩, _⟩; exact absurd h (Nat.not_lt_zero _)
  | Γ, slot, a :: rest, f => by
    simp only [readAtoms]
    cases hu : useAtom Δ Γ a with
    | error r =>
      simp only [Except.error.injEq]
      have hr := useAtom_error_iff.mp hu
      constructor
      · rintro rfl; exact ⟨0, r, ⟨Γ, Nat.zero_lt_succ _, .nil, hr⟩, rfl⟩
      · rintro ⟨i, r', ⟨Γ', hi, hpre, hread⟩, rfl⟩
        cases i with
        | zero =>
          cases hpre
          simp only [List.getElem_cons_zero] at hread
          have := useAtom_error_iff.mpr hread
          rw [hu] at this; cases this; rfl
        | succ j =>
          cases hpre with
          | cons h1 _ => rw [useAtom_iff.mpr h1] at hu; cases hu
    | ok Γ₁ =>
      simp only
      rw [readAtoms_error_iff]
      have h1 := useAtom_iff.mp hu
      constructor
      · rintro ⟨j, r, ⟨Γ', hj, hpre, hread⟩, rfl⟩
        exact ⟨j + 1, r, ⟨Γ', Nat.succ_lt_succ hj, .cons h1 hpre, hread⟩, by simp [Nat.add_assoc, Nat.add_comm 1 j]⟩
      · rintro ⟨i, r, ⟨Γ', hi, hpre, hread⟩, rfl⟩
        cases i with
        | zero =>
          cases hpre
          simp only [List.getElem_cons_zero] at hread
          have := useAtom_error_iff.mpr hread
          rw [hu] at this; cases this
        | succ j =>
          cases hpre with
          | cons h1' hrest =>
            have := useAtom_iff.mpr h1'
            rw [hu] at this; cases this
            exact ⟨j, r, ⟨Γ', Nat.lt_of_succ_lt_succ hi, hrest, hread⟩, by simp [Nat.add_assoc, Nat.add_comm 1 j]⟩

/-! ### Terminators -/

theorem finishChecks_error_iff {Δ : Decls} {atReturn : Bool} :
    ∀ {Γ : Ctx} {r : Reason}, finishChecks Δ atReturn Γ = .error r ↔ FinishRefused Δ atReturn Γ r
  | [], r => by simp [finishChecks, FinishRefused, not_firstRefused_nil]
  | (x, e) :: rest, r => by
    simp only [finishChecks, FinishRefused]
    by_cases hlin : (atReturn && !e.ty.isCopy Δ && e.live) = true
    · simp only [Bool.and_eq_true, Bool.not_eq_true'] at hlin
      obtain ⟨⟨ha, hc⟩, hl⟩ := hlin
      subst ha
      have hb : EntryRefused Δ true (x, e) (.liveLinearBinding x) := .inl ⟨rfl, hc, hl, rfl⟩
      have hu : ∀ b, EntryRefused Δ true (x, e) b → b = .liveLinearBinding x := by
        rintro b (⟨-, -, -, rfl⟩ | ⟨hn, -, -⟩)
        · rfl
        · exact absurd ⟨rfl, hc, hl⟩ hn
      simp only [hc, hl, Bool.not_false, Bool.and_self, ↓reduceIte, Except.error.injEq]
      constructor
      · rintro rfl; exact ⟨0, (firstRefused_cons_refused hb hu).mpr ⟨rfl, rfl⟩⟩
      · rintro ⟨_, h⟩; exact ((firstRefused_cons_refused hb hu).mp h).2.symm
    · have hn : ¬ (atReturn = true ∧ e.ty.isCopy Δ = false ∧ e.live = true) := by
        rintro ⟨ha, hc, hl⟩; simp [ha, hc, hl] at hlin
      simp only [Bool.not_eq_true] at hlin
      simp only [hlin, Bool.false_eq_true, ↓reduceIte]
      cases hused : e.used with
      | false =>
        have hb : EntryRefused Δ atReturn (x, e) (.unusedBinding x) := .inr ⟨hn, hused, rfl⟩
        have hu : ∀ b, EntryRefused Δ atReturn (x, e) b → b = .unusedBinding x := by
          rintro b (⟨ha, hc, hl, -⟩ | ⟨-, -, rfl⟩)
          · exact absurd ⟨ha, hc, hl⟩ hn
          · rfl
        simp only [Bool.false_eq_true, ↓reduceIte, Except.error.injEq]
        constructor
        · rintro rfl; exact ⟨0, (firstRefused_cons_refused hb hu).mpr ⟨rfl, rfl⟩⟩
        · rintro ⟨_, h⟩; exact ((firstRefused_cons_refused hb hu).mp h).2.symm
      | true =>
        have hx : ∀ b, ¬ EntryRefused Δ atReturn (x, e) b := by
          rintro b (⟨ha, hc, hl, -⟩ | ⟨-, hu, -⟩)
          · exact hn ⟨ha, hc, hl⟩
          · rw [hused] at hu; cases hu
        simp only [↓reduceIte]
        rw [finishChecks_error_iff]
        simp only [FinishRefused]
        constructor
        · rintro ⟨j, h⟩; exact ⟨j + 1, (firstRefused_cons_ok hx).mpr ⟨j, rfl, h⟩⟩
        · rintro ⟨_, h⟩
          obtain ⟨j, rfl, hj⟩ := (firstRefused_cons_ok hx).mp h
          exact ⟨j, hj⟩

/-! ### Expressions -/

theorem firstRepeat_unique {α : Type} [DecidableEq α] {xs : List α} {x y : α}
    (hx : FirstRepeat xs x) (hy : FirstRepeat xs y) : x = y := by
  have := ((firstRepeated_eq_some xs x).mpr hx).symm.trans ((firstRepeated_eq_some xs y).mpr hy)
  exact Option.some.inj this

theorem not_firstRepeat_of_nodup {α : Type} [DecidableEq α] {xs : List α} {x : α}
    (hn : xs.Nodup) : ¬ FirstRepeat xs x := fun h => by
  have := ((firstRepeated_eq_some xs x).mpr h).symm.trans ((firstRepeated_eq_none xs).mpr hn)
  cases this

theorem find?_lookup_eq_some {α β : Type} {l : List (Name × α)} {m : List (Name × β)} {q : Name × α} :
    l.find? (fun q => (AList.lookup m q.1).isNone) = some q ↔
      FirstWhere (fun q : Name × α => AList.lookup m q.1 = none) l q := by
  rw [find?_eq_some_iff_first]
  simp only [Option.isNone_iff_eq_none]

theorem checkFields_error_iff {Δ : Decls} {Γ : TyCtx} {d : StructDecl} {fs : List (Name × Atom)}
    {f : Fault} :
    checkFields Γ d fs = .error f ↔
      (∃ q, FirstRepeat (fs.map Prod.fst) q ∧ f = (.operation, .duplicateStructInitializer d.name q)) ∨
      ((fs.map Prod.fst).Nodup ∧
        ∃ i r, FirstRefused (FieldRefused Δ Γ d) fs i r ∧ f = (.operand i, r)) ∨
      ((fs.map Prod.fst).Nodup ∧ (∀ p ∈ fs, ∃ st, AList.lookup d.fields p.1 = some st ∧ AtomTy Γ p.2 st) ∧
        ∃ q, FirstWhere (fun q : Name × STy => AList.lookup fs q.1 = none) d.fields q ∧
          f = (.operation, .missingStructField d.name q.1)) := by
  unfold checkFields
  cases h1 : firstRepeated? (fs.map Prod.fst) with
  | some q =>
    have hq := (firstRepeated_eq_some _ _).mp h1
    have hnd : ¬ (fs.map Prod.fst).Nodup := fun hn => by
      rw [(firstRepeated_eq_none _).mpr hn] at h1; cases h1
    simp only [rejectFound, Bind.bind, Except.bind, Except.error.injEq, hnd, false_and, or_false]
    constructor
    · rintro rfl; exact ⟨q, hq, rfl⟩
    · rintro ⟨q', hq', rfl⟩; rw [firstRepeat_unique hq hq']
  | none =>
    have hnd := (firstRepeated_eq_none _).mp h1
    have hnr : ∀ q, ¬ FirstRepeat (fs.map Prod.fst) q := fun _ => not_firstRepeat_of_nodup hnd
    simp only [rejectFound, Bind.bind, Except.bind, hnd, true_and]
    cases h2 : checkFieldTypes Γ d 0 fs with
    | error f' =>
      have h2' := (checkFieldTypes_error_iff (Δ := Δ)).mp h2
      simp only [Except.error.injEq]
      constructor
      · rintro rfl
        obtain ⟨i, r, hr, rfl⟩ := h2'
        exact .inr (.inl ⟨i, r, hr, by simp⟩)
      · rintro (⟨q, hq, -⟩ | ⟨i, r, hr, rfl⟩ | ⟨htyped, -⟩)
        · exact absurd hq (hnr q)
        · have := (checkFieldTypes_error_iff (Δ := Δ) (slot := 0)).mpr ⟨i, r, hr, rfl⟩
          rw [h2] at this; cases this; simp
        · rw [checkFieldTypes_iff.mpr htyped] at h2; cases h2
    | ok u =>
      cases u
      have htyped := checkFieldTypes_iff.mp h2
      have hnf : ∀ i r, ¬ FirstRefused (FieldRefused Δ Γ d) fs i r := fun i r hr => by
        have := (checkFieldTypes_error_iff (Δ := Δ) (slot := 0)).mpr ⟨i, r, hr, rfl⟩
        rw [h2] at this; cases this
      cases h3 : d.fields.find? (fun q => (AList.lookup fs q.1).isNone) with
      | none =>
        simp only [reduceCtorEq, false_iff]
        rintro (⟨q, hq, -⟩ | ⟨i, r, hr, -⟩ | ⟨-, q, hq, -⟩)
        · exact hnr q hq
        · exact hnf i r hr
        · rw [find?_lookup_eq_some.mpr hq] at h3; cases h3
      | some q =>
        have hq := find?_lookup_eq_some.mp h3
        simp only [Except.error.injEq]
        constructor
        · rintro rfl; exact .inr (.inr ⟨htyped, q, hq, rfl⟩)
        · rintro (⟨q', hq', -⟩ | ⟨i, r, hr, -⟩ | ⟨-, q', hq', rfl⟩)
          · exact absurd hq' (hnr q')
          · exact absurd hr (hnf i r)
          · rw [find?_lookup_eq_some.mpr hq'] at h3; cases h3; rfl

theorem inferExprType_error_refused {Δ : Decls} {Γ : TyCtx} {e : Expr} {f : Fault} (t : Ty)
    (h : inferExprType Δ Γ e = .error f) : ExprRefused Δ Γ e t f := by
  cases e with
  | atom a =>
    cases hi : inferAtomType Γ a with
    | ok ty => simp [inferExprType, hi, Except.mapError] at h
    | error c =>
      have hu := inferAtomType_error_iff.mp hi
      simp only [inferExprType, hi, Except.mapError, Except.error.injEq] at h
      cases c with
      | unbound x => subst h; exact .atomUnbound hu
      | outOfRange ty n => subst h; exact .atomRange hu
  | add l r =>
    cases hl : inferAddOperand Γ l with
    | error r0 =>
      obtain ⟨c, rfl, hc⟩ := (inferAddOperand_error_iff (Δ := Δ)).mp hl
      simp only [inferExprType, hl, Except.mapError, Bind.bind, Except.bind, Except.error.injEq] at h
      subst h; exact .addLeft hc
    | ok lt =>
      cases hr : inferAddOperand Γ r with
      | error r0 =>
        obtain ⟨c, rfl, hc⟩ := (inferAddOperand_error_iff (Δ := Δ)).mp hr
        simp only [inferExprType, hl, hr, Except.mapError, Bind.bind, Except.bind,
          Except.error.injEq] at h
        subst h; exact .addRight (inferAddOperand_iff.mp hl) hc
      | ok rt =>
        by_cases heq : lt = rt
        · simp [inferExprType, hl, hr, heq, Except.mapError, Bind.bind, Except.bind] at h
        · simp only [inferExprType, hl, hr, heq, Except.mapError, Bind.bind, Except.bind,
            ↓reduceIte, Except.error.injEq] at h
          subst h
          exact .addMismatch (inferAddOperand_iff.mp hl) (inferAddOperand_iff.mp hr) heq
  | mk s fs =>
    cases hd : findDecl Δ s with
    | none =>
      simp only [inferExprType, hd, Except.error.injEq] at h
      subst h; exact .mkUnknown hd
    | some d =>
      cases hc : checkFields Γ d fs with
      | ok u => simp [inferExprType, hd, hc, Bind.bind, Except.bind] at h
      | error f' =>
        simp only [inferExprType, hd, hc, Bind.bind, Except.bind, Except.error.injEq] at h
        subst h
        rcases (checkFields_error_iff (Δ := Δ)).mp hc with
          ⟨q, hq, rfl⟩ | ⟨hnd, i, r, hr, rfl⟩ | ⟨hnd, htyped, q, hq, rfl⟩
        · exact .mkRepeat hd hq
        · exact .mkField hd hnd hr
        · exact .mkMissing hd hnd htyped hq

theorem exprRefused_cases {Δ : Decls} {Γ : TyCtx} {e : Expr} {t : Ty} {f : Fault}
    (h : ExprRefused Δ Γ e t f) :
    inferExprType Δ Γ e = .error f ∨
      ∃ ty, HasType Δ Γ e ty ∧ ty ≠ t ∧ f = (e.resultLocus, .expressionType t ty) := by
  cases h with
  | atomUnbound hu =>
    left; simp [inferExprType, inferAtomType_error_iff.mpr hu, Except.mapError]
  | atomRange hu =>
    left; simp [inferExprType, inferAtomType_error_iff.mpr hu, Except.mapError]
  | atomType hty hne => exact .inr ⟨_, hty, hne, rfl⟩
  | addLeft hc =>
    left
    simp [inferExprType, (inferAddOperand_error_iff (Δ := Δ)).mpr ⟨_, rfl, hc⟩, Except.mapError,
      Bind.bind, Except.bind]
  | addRight hl hc =>
    left
    simp [inferExprType, inferAddOperand_iff.mpr hl, (inferAddOperand_error_iff (Δ := Δ)).mpr ⟨_, rfl, hc⟩,
      Except.mapError, Bind.bind, Except.bind]
  | addMismatch hl hr hne =>
    left
    simp [inferExprType, inferAddOperand_iff.mpr hl, inferAddOperand_iff.mpr hr, hne, Except.mapError,
      Bind.bind, Except.bind]
  | addType hty hne => exact .inr ⟨_, hty, hne, rfl⟩
  | mkUnknown hd => left; simp [inferExprType, hd]
  | mkRepeat hd hq =>
    left
    simp [inferExprType, hd, (checkFields_error_iff (Δ := Δ)).mpr (.inl ⟨_, hq, rfl⟩), Bind.bind,
      Except.bind]
  | mkField hd hnd hr =>
    left
    simp [inferExprType, hd, (checkFields_error_iff (Δ := Δ)).mpr (.inr (.inl ⟨hnd, _, _, hr, rfl⟩)),
      Bind.bind, Except.bind]
  | mkMissing hd hnd htyped hq =>
    left
    simp [inferExprType, hd, (checkFields_error_iff (Δ := Δ)).mpr (.inr (.inr ⟨hnd, htyped, _, hq, rfl⟩)),
      Bind.bind, Except.bind]
  | mkType hty hne => exact .inr ⟨_, hty, hne, rfl⟩

/-- **Expressions.** `requireExprType` refuses `e` at `t` exactly with the fault `ExprRefused`
owes. -/
theorem requireExprType_error_iff {Δ : Decls} {Γ : TyCtx} {t : Ty} {e : Expr} {f : Fault} :
    requireExprType Δ Γ t e = .error f ↔ ExprRefused Δ Γ e t f := by
  constructor
  · intro h
    cases hi : inferExprType Δ Γ e with
    | error f' =>
      simp only [requireExprType, hi, Bind.bind, Except.bind, Except.error.injEq] at h
      subst h; exact inferExprType_error_refused t hi
    | ok ty =>
      have hty := inferExprType_iff.mp hi
      by_cases heq : ty = t
      · simp [requireExprType, hi, heq, Bind.bind, Except.bind] at h
      · simp only [requireExprType, hi, heq, Bind.bind, Except.bind, ↓reduceIte,
          Except.error.injEq] at h
        subst h
        cases e with
        | atom a => exact .atomType hty heq
        | add l r =>
          cases hty with
          | add hl hr => exact .addType (.add hl hr) heq
        | mk s fs =>
          cases hty with
          | mk hd hf => exact .mkType (.mk hd hf) heq
  · intro h
    rcases exprRefused_cases h with hi | ⟨ty, hty, hne, rfl⟩
    · simp [requireExprType, hi, Bind.bind, Except.bind]
    · simp [requireExprType, inferExprType_iff.mpr hty, hne, Bind.bind, Except.bind]

/-! ### Statements -/

/-- **A binding's expression.** Typing, then reads in operand order, then evidence. -/
theorem checkStmtExprWith_error_iff {evidence : Ctx → Expr → Bool} {Δ : Decls} {Γ : Ctx} {t : Ty}
    {e : Expr} {f : Fault} :
    checkStmtExprWith evidence Δ Γ t e = .error f ↔ StmtExprRefused evidence Δ Γ t e f := by
  unfold StmtExprRefused
  cases ht : requireExprType Δ Γ.tys t e with
  | error f' =>
    have hnt : ¬ HasType Δ Γ.tys e t := fun h => by
      rw [requireExprType_iff.mpr h] at ht; cases ht
    simp only [checkStmtExprWith, ht, Bind.bind, Except.bind, Except.error.injEq, hnt, false_and,
      or_false, ← requireExprType_error_iff]
  | ok u =>
    cases u
    have hty := requireExprType_iff.mp ht
    have hne : ∀ f, ¬ ExprRefused Δ Γ.tys e t f := fun f h => by
      rw [requireExprType_error_iff.mpr h] at ht; cases ht
    simp only [checkStmtExprWith, ht, Bind.bind, Except.bind, hne, hty, true_and, false_or]
    cases hr : readAtoms Δ Γ 0 e.atoms with
    | error f' =>
      have hnu : ¬ ∃ Γ₁, Uses Δ Γ e Γ₁ := fun ⟨Γ₁, hu⟩ => by
        rw [reads_iff.mpr hu] at hr; cases hr
      simp only [Except.error.injEq, hnu, false_and, or_false]
      obtain ⟨i, r, hrr, rfl⟩ := readAtoms_error_iff.mp hr
      constructor
      · rintro rfl; exact ⟨i, r, hrr, by simp⟩
      · rintro ⟨i', r', hrr', rfl⟩
        have := (readAtoms_error_iff (slot := 0)).mpr ⟨i', r', hrr', rfl⟩
        rw [hr] at this
        simp only [Except.error.injEq, Prod.mk.injEq, Locus.operand.injEq, Nat.zero_add] at this
        obtain ⟨rfl, rfl⟩ := this; simp
    | ok Γ₁ =>
      have hnr : ∀ i r, ¬ ReadsRefused Δ Γ e.atoms i r := fun i r h => by
        have := (readAtoms_error_iff (slot := 0)).mpr ⟨i, r, h, rfl⟩
        rw [hr] at this; cases this
      have hu := reads_iff.mp hr
      simp only [hnr, false_and, exists_false, false_or]
      cases hev : evidence Γ e
      · simp only [Bool.false_eq_true, ↓reduceIte, Except.error.injEq, true_and]
        exact ⟨fun h => ⟨⟨Γ₁, hu⟩, h.symm⟩, fun h => h.2.symm⟩
      · simp

theorem firstWhere_congr {α : Type} {P Q : α → Prop} (h : ∀ a, P a ↔ Q a) {xs : List α} {a : α} :
    FirstWhere P xs a ↔ FirstWhere Q xs a := by
  have : P = Q := funext fun a => propext (h a)
  subst this; rfl

theorem firstWhere_unique {α : Type} {P : α → Prop} {xs : List α} {a b : α}
    (ha : FirstWhere P xs a) (hb : FirstWhere P xs b) : a = b := by
  classical
  have h1 := (find?_eq_some_iff_first (fun x => decide (P x)) xs a).mpr
    ((firstWhere_congr (fun x => (decide_eq_true_iff (p := P x)).symm)).mp ha)
  have h2 := (find?_eq_some_iff_first (fun x => decide (P x)) xs b).mpr
    ((firstWhere_congr (fun x => (decide_eq_true_iff (p := P x)).symm)).mp hb)
  exact Option.some.inj (h1.symm.trans h2)

theorem find?_lookup_eq_none {α β : Type} {l : List (Name × α)} {m : List (Name × β)} :
    l.find? (fun q => (AList.lookup m q.1).isNone) = none ↔ ∀ q ∈ l, ∃ b, AList.lookup m q.1 = some b := by
  rw [List.find?_eq_none]
  simp only [Option.isNone_iff_eq_none, Option.ne_none_iff_exists]
  constructor <;> intro h q hq <;> obtain ⟨v, hv⟩ := h q hq <;> exact ⟨v, hv.symm⟩

/-- **Patterns.** A repeated field, then an undeclared field, then a declared field omitted. -/
theorem checkPattern_error_iff {d : StructDecl} {pat : List (Name × Binder)} {r : Reason} :
    checkPattern d pat = .error r ↔ PatRefused d pat r := by
  unfold checkPattern
  cases h1 : firstRepeated? (pat.map Prod.fst) with
  | some f =>
    have hf := (firstRepeated_eq_some _ _).mp h1
    simp only [rejectFound, Bind.bind, Except.bind, Except.error.injEq]
    constructor
    · rintro rfl; exact .repeated hf
    · intro h
      cases h with
      | repeated hf' => rw [firstRepeat_unique hf hf']
      | undeclared hn _ => exact absurd hf (not_firstRepeat_of_nodup hn)
      | missing hn _ _ => exact absurd hf (not_firstRepeat_of_nodup hn)
  | none =>
    have hnd := (firstRepeated_eq_none _).mp h1
    simp only [rejectFound, Bind.bind, Except.bind]
    cases h2 : pat.find? (fun p => (AList.lookup d.fields p.1).isNone) with
    | some p =>
      have hp := find?_lookup_eq_some.mp h2
      simp only [Except.error.injEq]
      constructor
      · rintro rfl; exact .undeclared hnd hp
      · intro h
        cases h with
        | repeated hf => exact absurd hf (not_firstRepeat_of_nodup hnd)
        | undeclared _ hp' => rw [firstWhere_unique hp hp']
        | missing _ hdecl _ =>
          obtain ⟨pre, post, heq, hnone, -⟩ := hp
          obtain ⟨st, hst⟩ := hdecl p (by rw [heq]; simp)
          rw [hst] at hnone; cases hnone
    | none =>
      have hdecl := find?_lookup_eq_none.mp h2
      simp only
      cases h3 : d.fields.find? (fun q => (AList.lookup pat q.1).isNone) with
      | none =>
        simp only [reduceCtorEq, false_iff]
        intro h
        cases h with
        | repeated hf => exact not_firstRepeat_of_nodup hnd hf
        | undeclared _ hp => rw [find?_lookup_eq_some.mpr hp] at h2; cases h2
        | missing _ _ hq => rw [find?_lookup_eq_some.mpr hq] at h3; cases h3
      | some q =>
        have hq := find?_lookup_eq_some.mp h3
        simp only [Except.error.injEq]
        constructor
        · rintro rfl; exact .missing hnd hdecl hq
        · intro h
          cases h with
          | repeated hf => exact absurd hf (not_firstRepeat_of_nodup hnd)
          | undeclared _ hp => rw [find?_lookup_eq_some.mpr hp] at h2; cases h2
          | missing _ _ hq' => rw [firstWhere_unique hq hq']

/-- **Pattern binders.** A repeated binder, then one already bound. -/
theorem checkPatternBinders_error_iff {Γ : Ctx} {pat : List (Name × Binder)} {r : Reason} :
    checkPatternBinders Γ pat = .error r ↔ BindersRefused Γ pat r := by
  have hbound : ∀ x, ((fun x => (AList.lookup Γ x).isSome) x = true) ↔ ¬ Fresh Γ x := by
    intro x; simp [Fresh, Option.isSome_iff_ne_none]
  unfold checkPatternBinders
  cases h1 : firstRepeated? (patNames pat) with
  | some x =>
    have hx := (firstRepeated_eq_some _ _).mp h1
    simp only [h1, rejectFound, Bind.bind, Except.bind, Except.error.injEq]
    constructor
    · rintro rfl; exact .repeated hx
    · intro h
      cases h with
      | repeated hx' => rw [firstRepeat_unique hx hx']
      | bound hn _ => exact absurd hx (not_firstRepeat_of_nodup hn)
  | none =>
    have hnd := (firstRepeated_eq_none _).mp h1
    simp only [h1, rejectFound, Bind.bind, Except.bind]
    cases h2 : (patNames pat).find? (fun x => (AList.lookup Γ x).isSome) with
    | none =>
      simp only [reduceCtorEq, false_iff]
      intro h
      cases h with
      | repeated hx => exact not_firstRepeat_of_nodup hnd hx
      | bound _ hx =>
        rw [(find?_eq_some_iff_first _ _ _).mpr ((firstWhere_congr hbound).mpr hx)] at h2; cases h2
    | some x =>
      have hx := (firstWhere_congr hbound).mp ((find?_eq_some_iff_first _ _ _).mp h2)
      simp only [Except.error.injEq]
      constructor
      · rintro rfl; exact .bound hnd hx
      · intro h
        cases h with
        | repeated hx' => exact absurd hx' (not_firstRepeat_of_nodup hnd)
        | bound _ hx' => rw [firstWhere_unique hx hx']

/-- **Statements.** `checkStmtWith` refuses a statement exactly with the fault `StmtRefused` owes. -/
theorem checkStmtWith_error_iff {evidence : Ctx → Expr → Bool} {Δ : Decls} {Γ : Ctx} {s : Stmt}
    {f : Fault} :
    checkStmtWith evidence Δ Γ s = .error f ↔ StmtRefused evidence Δ Γ s f := by
  constructor
  · intro h
    cases s with
    | let_ b t e =>
      cases b with
      | name x =>
        by_cases hf : Fresh Γ x
        · cases he : checkStmtExprWith evidence Δ Γ t e with
          | error f' =>
            simp only [checkStmtWith, hf, ↓reduceIte, he, Bind.bind, Except.bind,
              Except.error.injEq] at h
            subst h; exact .named hf (checkStmtExprWith_error_iff.mp he)
          | ok next => simp [checkStmtWith, hf, he, Bind.bind, Except.bind] at h
        · simp only [checkStmtWith, hf, ↓reduceIte, Except.error.injEq] at h
          subst h; exact .duplicate hf
      | wild =>
        cases he : checkStmtExprWith evidence Δ Γ t e with
        | error f' =>
          simp only [checkStmtWith, he, Bind.bind, Except.bind, Except.error.injEq] at h
          subst h; exact .wild (checkStmtExprWith_error_iff.mp he)
        | ok next =>
          obtain ⟨ht, hu, ha⟩ := checkStmtExpr_iff.mp he
          cases hc : t.isCopy Δ
          · simp only [checkStmtWith, he, hc, Bind.bind, Except.bind, Bool.false_eq_true, ↓reduceIte,
              Except.error.injEq] at h
            subst h; exact .discard ht ha hu hc
          · simp [checkStmtWith, he, hc, Bind.bind, Except.bind] at h
    | letStruct s pat e =>
      cases he : checkStmtExprWith evidence Δ Γ (.struct s) e with
      | error f' =>
        simp only [checkStmtWith, he, Bind.bind, Except.bind, Except.error.injEq] at h
        subst h; exact .scrutinee (checkStmtExprWith_error_iff.mp he)
      | ok next =>
        obtain ⟨ht, hu, ha⟩ := checkStmtExpr_iff.mp he
        cases hd : findDecl Δ s with
        | none =>
          simp only [checkStmtWith, he, hd, Bind.bind, Except.bind, Except.error.injEq] at h
          subst h; exact .unknown ht ha hu hd
        | some d =>
          cases hp : checkPattern d pat with
          | error r =>
            simp only [checkStmtWith, he, hd, hp, Except.mapError, Bind.bind, Except.bind,
              Except.error.injEq] at h
            subst h; exact .pattern ht ha hu hd (checkPattern_error_iff.mp hp)
          | ok u =>
            cases hb : checkPatternBinders next pat with
            | error r =>
              simp only [checkStmtWith, he, hd, hp, hb, Except.mapError, Bind.bind, Except.bind,
                Except.error.injEq] at h
              subst h
              exact .binders ht ha hu hd (checkPattern_iff.mp hp) (checkPatternBinders_error_iff.mp hb)
            | ok u' =>
              simp [checkStmtWith, he, hd, hp, hb, Except.mapError, Bind.bind, Except.bind] at h
  · intro h
    cases h with
    | duplicate hf => simp [checkStmtWith, hf]
    | named hf hr =>
      simp [checkStmtWith, hf, checkStmtExprWith_error_iff.mpr hr, Bind.bind, Except.bind]
    | wild hr => simp [checkStmtWith, checkStmtExprWith_error_iff.mpr hr, Bind.bind, Except.bind]
    | discard ht ha hu hc =>
      simp [checkStmtWith, checkStmtExpr_iff.mpr ⟨ht, hu, ha⟩, hc, Bind.bind, Except.bind]
    | scrutinee hr => simp [checkStmtWith, checkStmtExprWith_error_iff.mpr hr, Bind.bind, Except.bind]
    | unknown ht ha hu hd =>
      simp [checkStmtWith, checkStmtExpr_iff.mpr ⟨ht, hu, ha⟩, hd, Bind.bind, Except.bind]
    | pattern ht ha hu hd hr =>
      simp [checkStmtWith, checkStmtExpr_iff.mpr ⟨ht, hu, ha⟩, hd, checkPattern_error_iff.mpr hr,
        Except.mapError, Bind.bind, Except.bind]
    | binders ht ha hu hd hp hr =>
      simp [checkStmtWith, checkStmtExpr_iff.mpr ⟨ht, hu, ha⟩, hd, checkPattern_iff.mpr hp,
        checkPatternBinders_error_iff.mpr hr, Except.mapError, Bind.bind, Except.bind]

/-! ### Terminators -/

/-- **Terminators.** `checkEnd` refuses exactly with the fault `EndRefused` owes. -/
theorem checkEnd_error_iff {Δ : Decls} {Γ : Ctx} {ending : Terminator} {f : Fault} :
    checkEnd Δ Γ ending = .error f ↔ EndRefused Δ Γ ending f := by
  cases ending with
  | abort site =>
    simp only [checkEnd]
    constructor
    · intro h
      cases hf : finishChecks Δ false Γ with
      | ok u => simp [hf, Except.mapError] at h
      | error r =>
        simp only [hf, Except.mapError, Except.error.injEq] at h
        subst h; exact .abort (finishChecks_error_iff.mp hf)
    · intro h
      cases h with
      | abort hr => simp [finishChecks_error_iff.mpr hr, Except.mapError]
  | ret a =>
    constructor
    · intro h
      cases ht : requireExprType Δ Γ.tys (.scalar (.int .u8)) (.atom a) with
      | error f' =>
        simp only [checkEnd, ht, Bind.bind, Except.bind, Except.error.injEq] at h
        subst h; exact .retType (requireExprType_error_iff.mp ht)
      | ok u =>
        have hty := requireExprType_iff.mp ht
        cases hu : useAtom Δ Γ a with
        | error r =>
          simp only [checkEnd, ht, hu, Except.mapError, Bind.bind, Except.bind,
            Except.error.injEq] at h
          subst h; exact .retRead hty (useAtom_error_iff.mp hu)
        | ok next =>
          cases hf : finishChecks Δ true next with
          | error r =>
            simp only [checkEnd, ht, hu, hf, Except.mapError, Bind.bind, Except.bind,
              Except.error.injEq] at h
            subst h; exact .retFinish hty (useAtom_iff.mp hu) (finishChecks_error_iff.mp hf)
          | ok u' => simp [checkEnd, ht, hu, hf, Except.mapError, Bind.bind, Except.bind] at h
    · intro h
      cases h with
      | retType hr => simp [checkEnd, requireExprType_error_iff.mpr hr, Bind.bind, Except.bind]
      | retRead hty hr =>
        simp [checkEnd, requireExprType_iff.mpr hty, useAtom_error_iff.mpr hr, Except.mapError,
          Bind.bind, Except.bind]
      | retFinish hty hu hr =>
        simp [checkEnd, requireExprType_iff.mpr hty, useAtom_iff.mpr hu, finishChecks_error_iff.mpr hr,
          Except.mapError, Bind.bind, Except.bind]

/-! ### Declarations -/

theorem declsOk_append_cons {l rest : Decls} {d : StructDecl} (h : DeclsOk (l ++ d :: rest)) :
    d.name ∉ l.map StructDecl.name ∧ d.name ≠ ⟨"main"⟩ ∧ (d.fields.map Prod.fst).Nodup := by
  obtain ⟨hn, ha⟩ := h
  refine ⟨fun hmem => ?_, (ha d (by simp)).1, (ha d (by simp)).2⟩
  rw [List.map_append, List.map_cons] at hn
  exact (List.nodup_append.mp hn).2.2 _ hmem _ List.mem_cons_self rfl

theorem declsOk_snoc {l : Decls} {d : StructDecl} :
    DeclsOk (l ++ [d]) ↔ DeclsOk l ∧ d.name ∉ l.map StructDecl.name ∧ d.name ≠ ⟨"main"⟩ ∧
      (d.fields.map Prod.fst).Nodup := by
  constructor
  · intro h
    obtain ⟨hn, ha⟩ := h
    refine ⟨⟨?_, fun d' hd' => ha d' (by simp [hd'])⟩, declsOk_append_cons ⟨hn, ha⟩⟩
    rw [List.map_append] at hn
    exact (List.nodup_append.mp hn).1
  · rintro ⟨⟨hn, ha⟩, hd, hm, hf⟩
    refine ⟨?_, ?_⟩
    · rw [List.map_append, List.nodup_append]
      refine ⟨hn, by simp, ?_⟩
      intro a ha' b hb heq
      simp only [List.map_cons, List.map_nil, List.mem_singleton] at hb
      subst hb; subst heq; exact hd ha'
    · intro d' hd'
      rcases List.mem_append.mp hd' with hd' | hd'
      · exact ha d' hd'
      · simp only [List.mem_singleton] at hd'; subst hd'; exact ⟨hm, hf⟩

theorem checkDeclsFrom_error_iff :
    ∀ (Δ : Decls) (index : Nat) (earlier : Decls) {r : Refusal}, DeclsOk earlier →
      (checkDeclsFrom (earlier.map StructDecl.name).reverse index Δ = .error r ↔
        ∃ (i : Nat) (h : i < Δ.length), DeclsOk (earlier ++ Δ.take i) ∧
          DeclRefused (earlier ++ Δ.take i) (index + i) Δ[i] r)
  | [], _, _, _, _ => by simp [checkDeclsFrom]
  | d :: rest, index, earlier, r, hok => by
    have later : ∀ j (hj : j < rest.length), ¬ (DeclsOk (earlier ++ (d :: rest).take (j + 1)) ∧
        (d.name ∈ earlier.map StructDecl.name ∨ d.name = ⟨"main"⟩ ∨ ¬ (d.fields.map Prod.fst).Nodup)) := by
      rintro j hj ⟨h, hbad⟩
      obtain ⟨h1, h2, h3⟩ := declsOk_append_cons (rest := rest.take j) (by simpa using h)
      rcases hbad with hbad | hbad | hbad
      · exact h1 hbad
      · exact h2 hbad
      · exact hbad h3
    by_cases hdup : d.name ∈ earlier.map StructDecl.name
    · have hseen : d.name ∈ (earlier.map StructDecl.name).reverse := List.mem_reverse.mpr hdup
      simp only [checkDeclsFrom, hseen, ↓reduceIte, Except.error.injEq]
      constructor
      · rintro rfl; exact ⟨0, by simp, by simpa using hok, .inl ⟨by simpa using hdup, rfl⟩⟩
      · rintro ⟨i, hi, hpre, hr⟩
        cases i with
        | zero =>
          simp only [List.take_zero, List.append_nil, Nat.add_zero, List.getElem_cons_zero] at hr
          rcases hr with ⟨-, rfl⟩ | ⟨hn, -⟩ | ⟨hn, -⟩
          · rfl
          · exact absurd hdup hn
          · exact absurd hdup hn
        | succ j => exact absurd ⟨hpre, .inl hdup⟩ (later j (by simpa using hi))
    · have hseen : d.name ∉ (earlier.map StructDecl.name).reverse := fun h => hdup (List.mem_reverse.mp h)
      by_cases hmain : d.name = ⟨"main"⟩
      · simp only [checkDeclsFrom, hseen, ↓reduceIte]
        simp only [hmain, ↓reduceIte, Except.error.injEq]
        constructor
        · rintro rfl
          exact ⟨0, by simp, by simpa using hok, .inr (.inl ⟨by simpa using hdup, hmain, by simp [hmain]⟩)⟩
        · rintro ⟨i, hi, hpre, hr⟩
          cases i with
          | zero =>
            simp only [List.take_zero, List.append_nil, Nat.add_zero, List.getElem_cons_zero] at hr
            rcases hr with ⟨h, -⟩ | ⟨-, -, rfl⟩ | ⟨-, hn, -⟩
            · exact absurd h hdup
            · rw [hmain]
            · exact absurd hmain hn
          | succ j => exact absurd ⟨hpre, .inr (.inl hmain)⟩ (later j (by simpa using hi))
      · simp only [checkDeclsFrom, hseen, hmain, ↓reduceIte]
        cases hf : firstRepeated? (d.fields.map Prod.fst) with
        | some f =>
          have hfr := (firstRepeated_eq_some _ _).mp hf
          have hnd : ¬ (d.fields.map Prod.fst).Nodup := fun hn => not_firstRepeat_of_nodup hn hfr
          simp only [rejectFound, Bind.bind, Except.bind, Except.error.injEq]
          constructor
          · rintro rfl
            exact ⟨0, by simp, by simpa using hok, .inr (.inr ⟨by simpa using hdup, hmain, f, hfr, rfl⟩)⟩
          · rintro ⟨i, hi, hpre, hr⟩
            cases i with
            | zero =>
              simp only [List.take_zero, List.append_nil, Nat.add_zero, List.getElem_cons_zero] at hr
              rcases hr with ⟨h, -⟩ | ⟨-, h, -⟩ | ⟨-, -, f', hf', rfl⟩
              · exact absurd h hdup
              · exact absurd h hmain
              · rw [firstRepeat_unique hfr hf']
            | succ j => exact absurd ⟨hpre, .inr (.inr hnd)⟩ (later j (by simpa using hi))
        | none =>
          have hnd := (firstRepeated_eq_none _).mp hf
          have hok' : DeclsOk (earlier ++ [d]) := declsOk_snoc.mpr ⟨hok, hdup, hmain, hnd⟩
          have hseen' : d.name :: (earlier.map StructDecl.name).reverse =
              ((earlier ++ [d]).map StructDecl.name).reverse := by simp
          simp only [rejectFound, Bind.bind, Except.bind, hseen']
          rw [checkDeclsFrom_error_iff rest (index + 1) (earlier ++ [d]) hok']
          constructor
          · rintro ⟨j, hj, hpre, hr⟩
            refine ⟨j + 1, by simpa using hj, by simpa using hpre, ?_⟩
            simpa [Nat.add_assoc, Nat.add_comm 1 j] using hr
          · rintro ⟨i, hi, hpre, hr⟩
            cases i with
            | zero =>
              simp only [List.take_zero, List.append_nil, Nat.add_zero, List.getElem_cons_zero] at hr
              rcases hr with ⟨h, -⟩ | ⟨-, h, -⟩ | ⟨-, -, f', hf', -⟩
              · exact absurd h hdup
              · exact absurd h hmain
              · exact absurd hf' (not_firstRepeat_of_nodup hnd)
            | succ j =>
              refine ⟨j, by simpa using hi, by simpa using hpre, ?_⟩
              simpa [Nat.add_assoc, Nat.add_comm 1 j] using hr

/-- **Declarations.** `checkDecls` refuses exactly with the refusal `DeclsRefused` owes. -/
theorem checkDecls_error_iff (Δ : Decls) (r : Refusal) : checkDecls Δ = .error r ↔ DeclsRefused Δ r := by
  have := checkDeclsFrom_error_iff Δ 0 [] (r := r) ⟨.nil, by simp⟩
  simpa [checkDecls_eq_reference, DeclsRefused] using this

/-! ### Programs -/

theorem admitsPrefix_iff {evidence : Ctx → Expr → Bool} {Δ : Decls} :
    ∀ {Γ Γ' : Ctx} {ss : List Stmt}, AdmitsPrefix evidence Δ Γ ss Γ' ↔ PrefixOk evidence Δ Γ ss Γ'
  | Γ, Γ', [] => by
    simp only [AdmitsPrefix]
    exact ⟨fun h => h ▸ .nil, fun h => by cases h; rfl⟩
  | Γ, Γ', s :: ss => by
    simp only [AdmitsPrefix]
    constructor
    · rintro ⟨Γ₁, hs, hrest⟩
      exact .cons (checkStmtWith_iff.mp hs) (admitsPrefix_iff.mp hrest)
    · intro h
      cases h with
      | cons hs hrest => exact ⟨_, checkStmtWith_iff.mpr hs, admitsPrefix_iff.mpr hrest⟩

theorem refusedAt_iff {evidence : Ctx → Expr → Bool} {Δ : Decls} {Γ : Ctx} {ending : Terminator}
    {s : Option Stmt} {f : Fault} :
    RefusedAt evidence Δ Γ ending s f ↔
      (match s with
        | some s => StmtRefused evidence Δ Γ s f
        | none => EndRefused Δ Γ ending f) := by
  cases s with
  | some s => exact checkStmtWith_error_iff
  | none => exact checkEnd_error_iff

/-- **Core refusal equivalence.** Core admission refuses a program exactly with the refusal the
declarative specification `CoreRefused` owes it, under either arithmetic policy. -/
theorem checkProgramWith_error_iff_refused (policy : ArithmeticPolicy) (p : Program) (r : Refusal) :
    checkProgramWith policy p = .error r ↔ CoreRefused policy p r := by
  rw [checkProgramWith_error_iff]
  unfold CoreFirstRefusal CoreRefused
  rw [checkDecls_error_iff, checkDecls_iff]
  simp only [admitsPrefix_iff, refusedAt_iff]
  exact Iff.rfl

end ConcreteSpec
