import ConcreteSpec.Spec.Basics
import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.Slice0Rules
import ConcreteSpec.Spec.Slice0Syntax
import ConcreteSpec.Spec.Slice1Syntax
import ConcreteSpec.Spec.Surface0
import ConcreteSpec.StageInterface
import ConcreteSpec.Surface1
import ConcreteSpec.Surface1Elaboration

/-! # Exact successful Slice 1 preparation

A successful `prepareSurface1` places every trap site at the slot the written syntax assigns it:
`StraightProgram.trapSites` of the prepared program equals `Surface1.SourceProgram.writtenSites`,
positions and operation locations both (`prepareSurface1_trapSites`). The slot convention is
`Surface1.operandSlots`; this proves that the preparation traversal follows it. -/

namespace ConcreteSpec.Proofs.Surface1Preparation

open ConcreteSpec.StageInterface
open ConcreteSpec.StageInterface.SurfacePreparation
open ConcreteSpec.Surface1 (operandSlots leftSlots bindingSlots exprSites bodySites)

theorem bindingSites_append (n : Nat) (xs ys : List LocatedStraightBinding) :
    StraightProgram.bindingSites n (xs ++ ys) =
      StraightProgram.bindingSites n xs ++ StraightProgram.bindingSites (n + xs.length) ys := by
  induction xs generalizing n with
  | nil => rfl
  | cons x xs ih =>
    simp only [List.cons_append, StraightProgram.bindingSites, ih, List.append_assoc,
      List.length_cons]
    rw [Nat.add_assoc, Nat.add_comm 1]

/-- Whether a lowered operand is an atom read in place. -/
private def isAtom : Rhs1 → Bool
  | .scalar (.atom _) => true
  | _ => false

/-- Whether a lowered operand is an addition. -/
private def isAdd : Rhs1 → Bool
  | .scalar (.add ..) => true
  | _ => false

private theorem Rhs1.traps_expr (rhs : Rhs1) :
    ∀ binder ty, (StraightBinding.bind binder ty rhs.expr).traps = (isAdd rhs) := by
  intro _ _
  rcases rhs with (⟨_⟩ | ⟨_, _, _⟩) | _ | _ <;> rfl

private theorem Rhs1.traps_destructure (rhs : Rhs1) (name) :
    (StraightBinding.destructure name rhs.expr).traps = (isAdd rhs) := by
  rcases rhs with (⟨_⟩ | ⟨_, _, _⟩) | _ | _ <;> rfl

private theorem emit_bindings (s : State1) (statement operation declaration operands name) :
    (s.emit statement operation declaration operands name).bindings.reverse =
      s.bindings.reverse ++ [⟨statement, operation, declaration, operands, name⟩] := by
  simp [State1.emit]

/-- Materializing an operand emits one binding at its operation location, a trap iff the operand is
an addition. -/
private theorem bindTemp_spec (rhs : Rhs1) (s : State1) :
    ∃ b : LocatedStraightBinding, (rhs.bindTemp s).2.bindings.reverse = s.bindings.reverse ++ [b] ∧
      b.statement.traps = (isAdd rhs) ∧ b.operationSpan = rhs.span := by
  refine ⟨_, emit_bindings _ _ _ _ _ _, Rhs1.traps_expr rhs _ _, rfl⟩

/-- The bindings an operand's consumer emits: none for an atom, otherwise its materialization. -/
private theorem asAtom_spec (rhs : Rhs1) (s : State1) :
    ∃ new : List LocatedStraightBinding,
      (rhs.asAtom s).2.bindings.reverse = s.bindings.reverse ++ new ∧
      new.length = (if (isAtom rhs) then 0 else 1) ∧
      ∀ n, StraightProgram.bindingSites n new = if (isAdd rhs) then [(n, rhs.span)] else [] := by
  rcases rhs with (⟨a⟩ | ⟨l, r, site⟩) | ⟨x, span⟩ | ⟨name, span⟩
  · exact ⟨[], by simp [Rhs1.asAtom], rfl, fun _ => rfl⟩
  all_goals
    obtain ⟨b, hb, ht, hs⟩ := bindTemp_spec _ s
    refine ⟨[b], hb, rfl, fun n => ?_⟩
    simp [StraightProgram.bindingSites, ht, hs, isAdd]

/-- The left operand of an addition: materialized when the right operand is, otherwise consumed
as an atom. -/
private theorem left_spec (rhs : Rhs1) (s : State1) (materialize : Bool) :
    ∃ new : List LocatedStraightBinding,
      (if materialize then rhs.bindTemp s else rhs.asAtom s).2.bindings.reverse =
        s.bindings.reverse ++ new ∧
      new.length = (if (isAtom rhs) && !materialize then 0 else 1) ∧
      ∀ n, StraightProgram.bindingSites n new = if (isAdd rhs) then [(n, rhs.span)] else [] := by
  cases materialize
  · obtain ⟨new, h, hl, hs⟩ := asAtom_spec rhs s
    exact ⟨new, h, by simpa using hl, hs⟩
  · obtain ⟨b, hb, ht, hs⟩ := bindTemp_spec rhs s
    refine ⟨[b], hb, by simp, fun n => ?_⟩
    simp only [StraightProgram.bindingSites, ht, hs, List.append_nil]

/-- Lowering an expression emits the bindings of its operands' slots, with their trap sites, and
returns its own operation unemitted: an addition at the next slot, or an atom read in place. -/
private theorem expr1_spec (scope : Scope) (e : Surface1.Expr) :
    ∀ (s : State1) (rhs : Rhs1) (s' : State1), expr1 scope s e = .ok (rhs, s') →
      ∃ new : List LocatedStraightBinding, s'.bindings.reverse = s.bindings.reverse ++ new ∧
        new.length + (if e.materialized then 1 else 0) = operandSlots e ∧
        (isAtom rhs) = !e.materialized ∧ (isAdd rhs) = e.compound ∧
        ∀ n, StraightProgram.bindingSites n new ++
            (if e.compound then [(n + new.length, rhs.span)] else []) = exprSites n e := by
  induction e with
  | integer value suffix span =>
    intro s rhs s' h
    simp only [expr1] at h
    split at h
    · cases h
    · cases h; exact ⟨[], by simp, rfl, rfl, rfl, fun _ => rfl⟩
  | «local» name span =>
    intro s rhs s' h
    simp only [expr1] at h
    split at h
    · cases h; exact ⟨[], by simp, rfl, rfl, rfl, fun _ => rfl⟩
    · cases h
  | move name keyword nameSpan =>
    intro s rhs s' h
    simp only [expr1] at h
    split at h
    · cases h; exact ⟨[], by simp, rfl, rfl, rfl, fun _ => rfl⟩
    · cases h
  | construct name nameSpan extent =>
    intro s rhs s' h
    simp only [expr1] at h
    cases h; exact ⟨[], by simp, rfl, rfl, rfl, fun _ => rfl⟩
  | add left right site ihl ihr =>
    intro s rhs s' h
    simp only [expr1] at h
    cases hl : expr1 scope s left with
    | error => simp [hl, bind, Except.bind] at h
    | ok pl =>
      obtain ⟨lhs, s₁⟩ := pl
      obtain ⟨nl, hnl, hlen_l, hatom_l, hadd_l, hsites_l⟩ := ihl s lhs s₁ hl
      obtain ⟨nL, hnL, hlen_L, hsites_L⟩ := left_spec lhs s₁ right.materialized
      rcases hm : (if right.materialized then lhs.bindTemp s₁ else lhs.asAtom s₁) with ⟨a, s₂⟩
      rw [hm] at hnL
      simp only [hl, hm, bind, Except.bind] at h
      cases hr : expr1 scope s₂ right with
      | error => simp [hr] at h
      | ok pr =>
        obtain ⟨rhs', s₃⟩ := pr
        obtain ⟨nr, hnr, hlen_r, hatom_r, hadd_r, hsites_r⟩ := ihr s₂ rhs' s₃ hr
        obtain ⟨nR, hnR, hlen_R, hsites_R⟩ := asAtom_spec rhs' s₃
        rcases hm' : rhs'.asAtom s₃ with ⟨b, s₄⟩
        rw [hm'] at hnR
        simp only [hr, hm', pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
        obtain ⟨rfl, rfl⟩ := h
        have hleft : nl.length + nL.length = leftSlots left right := by
          unfold leftSlots
          rw [hlen_L, hatom_l]
          cases hlm : left.materialized <;> cases right.materialized <;>
            simp [hlm] at hlen_l ⊢ <;> omega
        have hright : nr.length + nR.length = operandSlots right := by
          rw [hlen_R, hatom_r]
          cases hrm : right.materialized <;> simp [hrm] at hlen_r ⊢ <;> omega
        refine ⟨nl ++ nL ++ nr ++ nR, ?_, ?_, rfl, rfl, fun n => ?_⟩
        · simp only [hnR, hnr, hnL, hnl, List.append_assoc]
        · simp only [List.length_append, Surface1.Expr.materialized, Surface1.operandSlots_add]
          simp only [ite_true]
          omega
        · have hL : StraightProgram.bindingSites n nl ++
              StraightProgram.bindingSites (n + nl.length) nL = exprSites n left := by
            rw [hsites_L, hadd_l, ← hsites_l n]
          have hR : StraightProgram.bindingSites (n + leftSlots left right) nr ++
              StraightProgram.bindingSites (n + leftSlots left right + nr.length) nR =
                exprSites (n + leftSlots left right) right := by
            rw [hsites_R, hadd_r, ← hsites_r]
          simp only [Surface1.Expr.compound, ite_true, exprSites, bindingSites_append,
            List.length_append, List.append_assoc]
          rw [← hL, ← hR, ← hleft, ← hright]
          simp only [List.append_assoc, Nat.add_assoc]
          rfl

private theorem bindingSlots_succ (e : Surface1.Expr) (k : Nat)
    (h : k + (if e.materialized then 1 else 0) = operandSlots e) : k + 1 = bindingSlots e := by
  cases e <;> simp_all [Surface1.Expr.materialized, Surface1.Expr.compound, bindingSlots,
    operandSlots] <;> omega

/-- A binding emitted after its right-hand side's operands: its trap sites are exactly the written
sites of the right-hand side, and it advances the position by `bindingSlots`. -/
private theorem binding_step {e : Surface1.Expr} {r : Rhs1} {s s₁ s₂ : State1}
    {new : List LocatedStraightBinding}
    (hnew : s₁.bindings.reverse = s.bindings.reverse ++ new)
    (hlen : new.length + (if e.materialized then 1 else 0) = operandSlots e)
    (hadd : isAdd r = e.compound)
    (hsites : ∀ n, StraightProgram.bindingSites n new ++
      (if e.compound then [(n + new.length, r.span)] else []) = exprSites n e)
    (b : LocatedStraightBinding) (hb : s₂.bindings.reverse = s₁.bindings.reverse ++ [b])
    (ht : b.statement.traps = isAdd r) (hs : b.operationSpan = r.span) :
    s₂.bindings.reverse = s.bindings.reverse ++ (new ++ [b]) ∧
      s₂.bindings.length = s.bindings.length + bindingSlots e ∧
      ∀ n, StraightProgram.bindingSites n (new ++ [b]) = exprSites n e := by
  refine ⟨by rw [hb, hnew, List.append_assoc], ?_, fun n => ?_⟩
  · have := congrArg List.length hb
    rw [hnew] at this
    simp only [List.length_reverse, List.length_append, List.length_singleton] at this
    rw [this, ← bindingSlots_succ e _ hlen, Nat.add_assoc]
  · rw [bindingSites_append, ← hsites n]
    simp only [StraightProgram.bindingSites, ht, hs, hadd, List.append_nil]

/-- The trap sites of a prepared program's ending. -/
private def endSites (p : StraightProgram) : List (Nat × Surface0.Span) :=
  match p.ending with
  | .abort => [(p.bindings.length, p.endSpan)]
  | .ret .. => []

/-- Preparing a body emits bindings whose trap sites, followed by the ending's, are the written
sites of the body from the current position. -/
private theorem body1_spec (decls : List String) (declarations : List (Name × Surface0.Span))
    (context : CoreContext) (closeBrace : Surface0.Span) (body : List Surface1.Statement) :
    ∀ (scope : Scope) (s : State1) (p : StraightProgram),
      body1 decls declarations context closeBrace scope s body = .ok p →
      ∃ new, p.bindings = s.bindings.reverse ++ new ∧
        StraightProgram.bindingSites s.bindings.length new ++ endSites p =
          bodySites s.bindings.length body := by
  induction body with
  | nil => intro scope s p h; simp [body1] at h
  | cons stmt rest ih =>
    intro scope s p h
    cases stmt with
    | bind name tail rhs nameSpan rhsSpan span =>
      cases tail with
      | typed ty tySpan =>
        simp only [body1, bind, Except.bind] at h
        cases hb : binder decls scope name nameSpan with
        | error => simp [hb] at h
        | ok bound =>
          cases ha : annotation decls context s.bindings.length tySpan ty with
          | error => simp [hb, ha] at h
          | ok sty =>
            cases he : expr1 scope s rhs with
            | error => simp [hb, ha, he] at h
            | ok pe =>
              obtain ⟨r, s₁⟩ := pe
              obtain ⟨new, hnew, hlen, -, hadd, hsites⟩ := expr1_spec scope rhs s r s₁ he
              simp only [hb, ha, he] at h
              cases bound with
              | none =>
                simp only at h
                obtain ⟨hrev, hl, hs⟩ := binding_step hnew hlen hadd hsites _
                  (emit_bindings s₁ (.bind .wild sty r.expr) r.span nameSpan r.operands (.unnamed none))
                  (Rhs1.traps_expr r _ _) rfl
                obtain ⟨new', hp, hsites'⟩ := ih _ _ p h
                refine ⟨new ++ [_] ++ new', by rw [hp, hrev, List.append_assoc], ?_⟩
                rw [bindingSites_append, hs, List.append_assoc]
                simp only [bodySites, List.length_append, List.length_singleton]
                have : s.bindings.length + (new.length + 1) =
                    (s₁.emit (.bind .wild sty r.expr) r.span nameSpan r.operands (.unnamed none)).bindings.length := by
                  rw [hl, ← bindingSlots_succ rhs _ hlen]
                rw [this, hsites', hl]
              | some written =>
                simp only at h
                obtain ⟨hrev, hl, hs⟩ := binding_step hnew hlen hadd hsites _
                  (emit_bindings s₁.fresh.2 (.bind (.name s₁.fresh.1) sty r.expr) r.span nameSpan
                    r.operands (.named ⟨written⟩))
                  (Rhs1.traps_expr r _ _) rfl
                obtain ⟨new', hp, hsites'⟩ := ih _ _ p h
                refine ⟨new ++ [_] ++ new', by rw [hp, hrev, List.append_assoc], ?_⟩
                rw [bindingSites_append, hs, List.append_assoc]
                simp only [bodySites, List.length_append, List.length_singleton]
                have : s.bindings.length + (new.length + 1) =
                    (s₁.fresh.2.emit (.bind (.name s₁.fresh.1) sty r.expr) r.span nameSpan
                      r.operands (.named ⟨written⟩)).bindings.length := by
                  rw [hl, ← bindingSlots_succ rhs _ hlen]
                rw [this, hsites', hl]
      | destructure close =>
        simp only [body1, bind, Except.bind] at h
        by_cases hd : name ∈ decls
        · simp only [hd, ↓reduceIte] at h
          cases he : expr1 scope s rhs with
          | error => simp [he] at h
          | ok pe =>
            obtain ⟨r, s₁⟩ := pe
            obtain ⟨new, hnew, hlen, -, hadd, hsites⟩ := expr1_spec scope rhs s r s₁ he
            simp only [he] at h
            obtain ⟨hrev, hl, hs⟩ := binding_step hnew hlen hadd hsites _
              (emit_bindings s₁ (.destructure ⟨name⟩ r.expr) r.span nameSpan r.operands (.unnamed none))
              (Rhs1.traps_destructure r _) rfl
            obtain ⟨new', hp, hsites'⟩ := ih _ _ p h
            refine ⟨new ++ [_] ++ new', by rw [hp, hrev, List.append_assoc], ?_⟩
            rw [bindingSites_append, hs, List.append_assoc]
            simp only [bodySites, List.length_append, List.length_singleton]
            have : s.bindings.length + (new.length + 1) =
                (s₁.emit (.destructure ⟨name⟩ r.expr) r.span nameSpan
                  r.operands (.unnamed none)).bindings.length := by
              rw [hl, ← bindingSlots_succ rhs _ hlen]
            rw [this, hsites', hl]
        · simp [hd] at h
    | ret value operand span =>
      simp only [body1, bind, Except.bind] at h
      cases he : expr1 scope s value with
      | error => simp [he] at h
      | ok pe =>
        obtain ⟨r, s₁⟩ := pe
        obtain ⟨new, hnew, hlen, hatom, hadd, hsites⟩ := expr1_spec scope value s r s₁ he
        obtain ⟨nR, hnR, hlen_R, hsites_R⟩ := asAtom_spec r s₁
        rcases hm : r.asAtom s₁ with ⟨a, s₂⟩
        rw [hm] at hnR
        simp only [he, hm] at h
        cases rest with
        | cons next more => simp at h
        | nil =>
          simp only [pure, Except.pure, Except.ok.injEq] at h
          subst h
          refine ⟨new ++ nR, by simp [hnR, hnew], ?_⟩
          simp only [endSites, List.append_nil, bodySites, bindingSites_append, hsites_R, hadd]
          rw [← hsites]
    | call name site span =>
      simp only [body1, bind, Except.bind] at h
      by_cases hn : name = "abort"
      · subst hn
        cases rest with
        | cons next more => simp at h
        | nil =>
          simp only [pure, Except.pure, Except.ok.injEq, ↓reduceIte] at h
          subst h
          exact ⟨[], by simp, by simp [StraightProgram.bindingSites, endSites, bodySites]⟩
      · simp [hn] at h

/-- **Exact successful preparation.** A Slice 1 program that prepares has its trap sites, each
checked addition at its Core position and operator token and an abort at its call, exactly at the
slots its written syntax assigns (`Surface1.SourceProgram.writtenSites`). -/
theorem prepareSurface1_trapSites {src : Surface1.SourceProgram} {purpose : Purpose}
    {p : StraightProgram} (h : prepareSurface1 src purpose = .ok p) :
    p.trapSites = src.writtenSites := by
  simp only [prepareSurface1, bind, Except.bind] at h
  cases hd : declsReserved (bodyContext src.body) 0 src.decls with
  | error => simp [hd] at h
  | ok u =>
    simp only [hd] at h
    split at h
    · cases h
    · obtain ⟨new, hp, hsites⟩ := body1_spec _ _ _ _ _ _ _ _ h
      simp only [List.reverse_nil, List.nil_append] at hp
      unfold StraightProgram.trapSites Surface1.SourceProgram.writtenSites
      simp only [endSites, hp] at hsites
      rw [hp]
      exact hsites

private theorem getLast?_cons_of {α} {head : α} {rest : List α} {x : α}
    (h : rest.getLast? = some x) : (head :: rest).getLast? = some x := by
  cases rest with
  | nil => cases h
  | cons => exact h

/-- A prepared body ends in `abort` only at a final written `abort()` call, whose callee token is
the ending's location. -/
private theorem body1_abort (decls : List String) (declarations : List (Name × Surface0.Span))
    (context : CoreContext) (closeBrace : Surface0.Span) (body : List Surface1.Statement) :
    ∀ (scope : Scope) (s : State1) (p : StraightProgram),
      body1 decls declarations context closeBrace scope s body = .ok p → p.ending = .abort →
      ∃ statement, body.getLast? = some (.call "abort" p.endSpan statement) := by
  induction body with
  | nil => intro scope s p h; simp [body1] at h
  | cons stmt rest ih =>
    intro scope s p h hend
    cases stmt with
    | bind name tail rhs nameSpan rhsSpan span =>
      cases tail with
      | typed ty tySpan =>
        simp only [body1, bind, Except.bind] at h
        cases hb : binder decls scope name nameSpan with
        | error => simp [hb] at h
        | ok bound =>
          cases ha : annotation decls context s.bindings.length tySpan ty with
          | error => simp [hb, ha] at h
          | ok sty =>
            cases he : expr1 scope s rhs with
            | error => simp [hb, ha, he] at h
            | ok pe =>
              simp only [hb, ha, he] at h
              cases bound with
              | none =>
                obtain ⟨st, hl⟩ := ih _ _ p h hend
                exact ⟨st, getLast?_cons_of hl⟩
              | some written =>
                obtain ⟨st, hl⟩ := ih _ _ p h hend
                exact ⟨st, getLast?_cons_of hl⟩
      | destructure close =>
        simp only [body1, bind, Except.bind] at h
        by_cases hd : name ∈ decls
        · simp only [hd, ↓reduceIte] at h
          cases he : expr1 scope s rhs with
          | error => simp [he] at h
          | ok pe =>
            simp only [he] at h
            obtain ⟨st, hl⟩ := ih _ _ p h hend
            exact ⟨st, getLast?_cons_of hl⟩
        · simp [hd] at h
    | ret value operand span =>
      simp only [body1, bind, Except.bind] at h
      cases he : expr1 scope s value with
      | error => simp [he] at h
      | ok pe =>
        simp only [he] at h
        cases rest with
        | cons next more => simp at h
        | nil =>
          simp only [pure, Except.pure, Except.ok.injEq] at h
          subst h
          cases hend
    | call name site span =>
      simp only [body1, bind, Except.bind] at h
      by_cases hn : name = "abort"
      · subst hn
        cases rest with
        | cons next more => simp at h
        | nil =>
          simp only [pure, Except.pure, Except.ok.injEq, ↓reduceIte] at h
          subst h
          exact ⟨span, rfl⟩
      · simp [hn] at h

/-- Elaboration binds an abort site to the final written `abort()` call's callee token. -/
theorem elaborate_abort {src : Surface1.SourceProgram} {out : Surface1.Elaborated} {site : Core.SiteId}
    (h : Surface1.elaborate src = some out) (he : out.core.ending = .abort site) :
    ∃ span statement, src.body.getLast? = some (.call "abort" span statement) ∧
      out.sites.getLast? = some (site, span) := by
  unfold Surface1.elaborate Surface1.elaborateChecked at h
  cases hp : prepareSurface1 src .admission with
  | error => simp [hp, Except.map, Except.toOption] at h
  | ok p =>
    simp only [hp, Except.map, Except.toOption, Option.some.injEq] at h
    subst h
    cases hend : p.ending with
    | ret a =>
      simp [Surface1.Elaborated.ofPrepared, AdmissionView.program, hend] at he
    | abort =>
      simp only [Surface1.Elaborated.ofPrepared, AdmissionView.program, hend,
        Terminator.abort.injEq] at he
      subst he
      have hprep := hp
      simp only [prepareSurface1, bind, Except.bind] at hprep
      cases hd : declsReserved (bodyContext src.body) 0 src.decls with
      | error => simp [hd] at hprep
      | ok u =>
        simp only [hd] at hprep
        split at hprep
        · cases hprep
        · obtain ⟨statement, hl⟩ := body1_abort _ _ _ _ _ _ _ _ hprep hend
          refine ⟨p.endSpan, statement, hl, ?_⟩
          simp [Surface1.Elaborated.ofPrepared, StraightProgram.trapSites, hend]

end ConcreteSpec.Proofs.Surface1Preparation
