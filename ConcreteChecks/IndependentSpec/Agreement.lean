import ConcreteChecks.IndependentSpec.Compare
import ConcreteSpec.Spec.Slice0SourceSemantics
import Concrete.Lex

/-!
# Proved agreement between the two slice-0 semantics

`Compare.lean` tests the two semantics on corpora. This module proves what can be proved:

1. **Encoding, for every byte list.** `decode_agrees`: the independent decoder accepts exactly the
   files the existing source check (`Concrete.Lex.checkSource`, whose `checkSource_ok_iff` is
   `Surface0.SourceOk`'s decoding) accepts, with the same scalars. Refusal offsets are not
   claimed: they differ (finding F3).
2. **Evaluation, for every program that satisfies two stated premises.** `evalExpr_rel`,
   `evalBody_rel`, `run_agree`: for every existing source program `p` and route `route` such that
   the independent surface preparation accepts the independent translation `ofProgram p`
   (`Slice0.prepare (ofProgram p) = none`) and the independent Core checking on `route` accepts it
   (`Slice0.core route (ofProgram p) = none`), the independent run (`Slice0.evalBody`) and the
   existing source semantics (`ConcreteSpec.Slice0Source.run p`) have the same raw outcome
   (`Raw`): the same exit value as an integer (no truncation to `u8`), or a trap of the same kind
   at the same `+`; the existing run is never `stuck` (a `Raw` case of its own, distinct from a
   trap). The premises are what `Slice0.run` establishes before it runs a program. They are not
   derived from the registered front end's admission of a file that decodes to `p`; that bridge
   is the front-end equivalence below, which is tested, not proved. Without the Core premise the
   statement is false: `return 256;` passes the independent preparation, the existing source
   semantics returns 256 and the independent run exits 0 (`UInt8.ofNat 256`); both Core checks
   refuse that file.
3. **Whole files, on a bounded fragment.** `fragment_agrees`: on every file of `fragment` (139
   distinct files) and both routes, `Compare.verdict (Slice0.run route bytes) (Compare.existing
   route bytes) = .same`, checked by the kernel. The existing side is evaluated through its
   certified sparse parser (`Concrete.Driver.KernelEval.front_of_sparse`,
   `uncheckedCore_of_sparse`, `Concrete.Parse.KernelEval.parserEntry_run_of_sparse`).

What remains tested and not proved: agreement of the two front ends (lexer, parser, surface
preparation and Core checking) on all files. The existing parser is a generic table-driven
engine whose registered run the kernel reduces only through the sparse certificate, file by
file; a symbolic proof would have to relate that engine's run on an arbitrary token stream to
the independent recursive-descent parser, which is a parser-equivalence proof this round does
not attempt.
-/

namespace ConcreteChecks.IndependentSpec.Agreement

open ConcreteChecks.IndependentSpec
open ConcreteSpec ConcreteSpec.Surface0

/-! ## 1. Encoding -/

private theorem ok_map {α β ε : Type} {f : α → β} {r : Except ε α} {y : β}
    (h : r.map f = .ok y) : ∃ x, r = .ok x ∧ y = f x := by
  cases r with
  | error e => simp [Except.map] at h
  | ok x => simp [Except.map] at h; exact ⟨x, rfl, h.symm⟩

theorem decode_sound (off : Nat) (bs : List UInt8) : ∀ (ss : List Slice0.Scalar),
    Slice0.decode off bs = .ok ss →
      Utf8.Decodes bs (ss.map (·.code)) ∧ ∀ c ∈ ss.map (·.code), c ≠ 0 ∧ c ≠ 0xFEFF := by
  induction off, bs using Slice0.decode.induct
  case case1 off => intro ss h; simp [Slice0.decode] at h; subst h; exact ⟨.nil, by simp⟩
  case case2 off b0 rest x hx ha ih =>
    intro ss h
    have hx' : b0.toNat < 128 := hx
    have ha' : Slice0.scalarAllowed b0.toNat = true := ha
    rw [Slice0.decode.eq_def] at h
    simp only [hx', ha', ite_true] at h
    obtain ⟨ss', h', rfl⟩ := ok_map h
    obtain ⟨d, g⟩ := ih ss' h'
    refine ⟨Utf8.Decodes.cons (chunk := [b0]) ⟨?_, rfl⟩ d, ?_⟩
    · simp [Utf8.One, Borrow.isScalar]; omega
    · simp only [List.map_cons, List.mem_cons]
      rintro c (rfl | hc)
      · simp [Slice0.scalarAllowed] at ha'; exact ha'
      · exact g c hc
  case case4 off b0 x hx h2 b1 rest' hc ih =>
    intro ss h
    have hx' : ¬ b0.toNat < 128 := hx
    have h2' : (decide (194 ≤ b0.toNat) && decide (b0.toNat ≤ 223)) = true := h2
    rw [Slice0.decode.eq_def] at h
    simp only [hx', h2', hc, ite_true, ite_false] at h
    obtain ⟨ss', h', rfl⟩ := ok_map h
    obtain ⟨d, g⟩ := ih ss' h'
    simp only [Slice0.contIn, Bool.and_eq_true, decide_eq_true_eq] at h2' hc
    refine ⟨Utf8.Decodes.cons (chunk := [b0, b1]) ⟨?_, rfl⟩ d, ?_⟩
    · simp [Utf8.Two, Borrow.isScalar, Borrow.cont]; omega
    · intro c hc
      simp only [List.map_cons, List.mem_cons] at hc
      rcases hc with hc | hc
      · rw [hc]; constructor <;> omega
      · exact g c hc
  case case7 off b0 x hx h2 h3 lo hi b1 b2 rest' hc c ha ih =>
    intro ss h
    have hx' : ¬ b0.toNat < 128 := hx
    have h2' : ¬ (decide (194 ≤ b0.toNat) && decide (b0.toNat ≤ 223)) = true := h2
    have h3' : (decide (224 ≤ b0.toNat) && decide (b0.toNat ≤ 239)) = true := h3
    have hc' : (Slice0.contIn b1 (if (b0.toNat == 224) = true then 160 else 128)
        (if (b0.toNat == 237) = true then 159 else 191) && Slice0.contIn b2 128 191) = true := hc
    have ha' : Slice0.scalarAllowed ((b0.toNat - 224) * 4096 + (b1.toNat - 128) * 64 + (b2.toNat - 128))
        = true := ha
    rw [Slice0.decode.eq_def] at h
    simp only [hx', h2', h3', hc', ha', ite_true, ite_false] at h
    obtain ⟨ss', h', rfl⟩ := ok_map h
    obtain ⟨d, g⟩ := ih ss' h'
    simp only [Slice0.scalarAllowed, Bool.and_eq_true, bne_iff_ne, ne_eq] at ha'
    simp only [Bool.and_eq_true, decide_eq_true_eq] at h3'
    refine ⟨Utf8.Decodes.cons (chunk := [b0, b1, b2]) ⟨?_, rfl⟩ d, ?_⟩
    · simp only [Slice0.contIn, Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq] at hc'
      simp only [Utf8.Three, Borrow.isScalar, Borrow.cont, Bool.and_eq_true, Bool.or_eq_true,
        decide_eq_true_eq, beq_iff_eq]
      by_cases e0 : b0.toNat = 224
      · simp [e0] at hc'; omega
      · by_cases ed : b0.toNat = 237
        · simp [ed] at hc'; omega
        · simp only [e0, ed, ite_false] at hc'; omega
    · intro c hc
      simp only [List.map_cons, List.mem_cons] at hc
      rcases hc with hc | hc
      · rw [hc]; exact ha'
      · exact g c hc
  case case11 off b0 x hx h2 h3 h4 lo hi b1 b2 b3 rest' hc ih =>
    intro ss h
    have hx' : ¬ b0.toNat < 128 := hx
    have h2' : ¬ (decide (194 ≤ b0.toNat) && decide (b0.toNat ≤ 223)) = true := h2
    have h3' : ¬ (decide (224 ≤ b0.toNat) && decide (b0.toNat ≤ 239)) = true := h3
    have h4' : (decide (240 ≤ b0.toNat) && decide (b0.toNat ≤ 244)) = true := h4
    have hc' : (Slice0.contIn b1 (if (b0.toNat == 240) = true then 144 else 128)
        (if (b0.toNat == 244) = true then 143 else 191) && Slice0.contIn b2 128 191
        && Slice0.contIn b3 128 191) = true := hc
    rw [Slice0.decode.eq_def] at h
    simp only [hx', h2', h3', h4', hc', ite_true, ite_false] at h
    obtain ⟨ss', h', rfl⟩ := ok_map h
    obtain ⟨d, g⟩ := ih ss' h'
    simp only [Bool.and_eq_true, decide_eq_true_eq] at h4'
    simp only [Slice0.contIn, Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq] at hc'
    refine ⟨Utf8.Decodes.cons (chunk := [b0, b1, b2, b3]) ⟨?_, rfl⟩ d, ?_⟩
    · simp only [Utf8.Four, Borrow.isScalar, Borrow.cont, Bool.and_eq_true, Bool.or_eq_true,
        decide_eq_true_eq, beq_iff_eq]
      by_cases e0 : b0.toNat = 240
      · simp [e0] at hc'; omega
      · by_cases e4 : b0.toNat = 244
        · simp [e4] at hc'; omega
        · simp [e0, e4] at hc'; omega
    · intro c hc
      simp only [List.map_cons, List.mem_cons] at hc
      rcases hc with hc | hc
      · rw [hc]
        by_cases e0 : b0.toNat = 240
        · simp [e0] at hc'; constructor <;> omega
        · by_cases e4 : b0.toNat = 244
          · simp [e4] at hc'; constructor <;> omega
          · simp [e0, e4] at hc'; constructor <;> omega
      · exact g c hc
  all_goals
    intro ss h
    rw [Slice0.decode.eq_def] at h
    try simp +zetaDelta only [*, ite_true, ite_false, Bool.false_eq_true, reduceCtorEq] at h

set_option maxRecDepth 8000 in
theorem decode_complete {bs : List UInt8} {cs : List Nat} (hd : Utf8.Decodes bs cs) :
    (∀ c ∈ cs, c ≠ 0 ∧ c ≠ 0xFEFF) →
      ∀ off, ∃ ss, Slice0.decode off bs = .ok ss ∧ ss.map (·.code) = cs := by
  induction hd with
  | nil => intro _ off; exact ⟨[], by simp [Slice0.decode], rfl⟩
  | @cons s chunk bs cs enc _ ih =>
    intro good off
    have gs := good s (by simp)
    have rest := fun off => ih (fun c hc => good c (List.mem_cons_of_mem _ hc)) off
    match chunk, enc with
    | [a], ⟨h1, hs⟩ =>
      obtain ⟨ss, h, hm⟩ := rest (off + 1)
      refine ⟨⟨s, off⟩ :: ss, ?_, by simp [hm]⟩
      simp only [Utf8.One, Borrow.isScalar, decide_eq_true_eq] at h1
      subst hs
      rw [List.singleton_append, Slice0.decode.eq_def]
      simp [h1, Slice0.scalarAllowed, gs.1, gs.2, h, Except.map]
    | [a, b], ⟨h2, hs⟩ =>
      obtain ⟨ss, h, hm⟩ := rest (off + 2)
      refine ⟨⟨s, off⟩ :: ss, ?_, by simp [hm]⟩
      simp only [Utf8.Two, Borrow.isScalar, Borrow.cont, Bool.and_eq_true, decide_eq_true_eq] at h2
      subst hs
      rw [show [a, b] ++ bs = a :: b :: bs from rfl, Slice0.decode.eq_def]
      have : ¬ a.toNat < 128 := by omega
      simp [this, h2.1.1, h2.1.2, Slice0.contIn, h2.2.1, h2.2.2, h, Except.map]
    | [a, b, c], ⟨h3, hs⟩ =>
      obtain ⟨ss, h, hm⟩ := rest (off + 3)
      refine ⟨⟨s, off⟩ :: ss, ?_, by simp [hm]⟩
      simp only [Utf8.Three, Borrow.isScalar, Borrow.cont, Bool.and_eq_true, Bool.or_eq_true,
        decide_eq_true_eq, beq_iff_eq] at h3
      subst hs
      rw [show [a, b, c] ++ bs = a :: b :: c :: bs from rfl, Slice0.decode.eq_def]
      have n1 : ¬ a.toNat < 128 := by omega
      have n2 : (decide (194 ≤ a.toNat) && decide (a.toNat ≤ 223)) = false := by simp; omega
      have n3 : (decide (224 ≤ a.toNat) && decide (a.toNat ≤ 239)) = true := by simp; omega
      have hc : (Slice0.contIn b (if (a.toNat == 224) = true then 160 else 128)
          (if (a.toNat == 237) = true then 159 else 191) && Slice0.contIn c 128 191) = true := by
        simp only [Slice0.contIn, Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq]
        by_cases e0 : a.toNat = 224
        · simp [e0]; omega
        · by_cases ed : a.toNat = 237
          · simp [ed]; omega
          · simp [e0, ed]; omega
      have hadm : Slice0.scalarAllowed ((a.toNat - 224) * 4096 + (b.toNat - 128) * 64 + (c.toNat - 128))
          = true := by simp only [Slice0.scalarAllowed, Bool.and_eq_true, bne_iff_ne]; exact gs
      simp only [n1, n2, n3, hc, hadm, ite_true, ite_false, Bool.false_eq_true, h, Except.map]
    | [a, b, c, d], ⟨h4, hs⟩ =>
      obtain ⟨ss, h, hm⟩ := rest (off + 4)
      refine ⟨⟨s, off⟩ :: ss, ?_, by simp [hm]⟩
      simp only [Utf8.Four, Borrow.isScalar, Borrow.cont, Bool.and_eq_true, Bool.or_eq_true,
        decide_eq_true_eq, beq_iff_eq] at h4
      subst hs
      rw [show [a, b, c, d] ++ bs = a :: b :: c :: d :: bs from rfl, Slice0.decode.eq_def]
      have n1 : ¬ a.toNat < 128 := by omega
      have n2 : (decide (194 ≤ a.toNat) && decide (a.toNat ≤ 223)) = false := by simp; omega
      have n3 : (decide (224 ≤ a.toNat) && decide (a.toNat ≤ 239)) = false := by simp; omega
      have n4 : (decide (240 ≤ a.toNat) && decide (a.toNat ≤ 244)) = true := by simp; omega
      have hc : (Slice0.contIn b (if (a.toNat == 240) = true then 144 else 128)
          (if (a.toNat == 244) = true then 143 else 191) && Slice0.contIn c 128 191
          && Slice0.contIn d 128 191) = true := by
        simp only [Slice0.contIn, Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq]
        by_cases e0 : a.toNat = 240
        · simp [e0]; omega
        · by_cases e4 : a.toNat = 244
          · simp [e4]; omega
          · simp [e0, e4]; omega
      simp only [n1, n2, n3, n4, hc, ite_true, ite_false, Bool.false_eq_true, h, Except.map]

/-- The independent decoder and the existing source check accept the same files, with the same
scalars, for every byte list. -/
theorem decode_agrees (bs : List UInt8) :
    ((Slice0.decode 0 bs).map fun ss => ss.map (·.code)).toOption =
      (Concrete.Lex.checkSource bs).toOption := by
  cases h : Slice0.decode 0 bs with
  | ok ss =>
    obtain ⟨d, g⟩ := decode_sound 0 bs ss h
    simp [Concrete.Lex.checkSource_complete d g, Except.map, Except.toOption]
  | error p =>
    cases hc : Concrete.Lex.checkSource bs with
    | error e => rfl
    | ok cs =>
      obtain ⟨d, g, _⟩ := Concrete.Lex.checkSource_sound hc
      obtain ⟨ss, h', _⟩ := decode_complete d g 0
      rw [h] at h'
      cases h'

/-! ## 2. Evaluation -/
/-- The independent name of an existing one. -/
abbrev nameOf (s : String) : Slice0.Name := Slice0.cs s

theorem nameOf_inj {s t : String} (h : nameOf s = nameOf t) : s = t := by
  have m : ∀ l1 l2 : List Char, l1.map Char.toNat = l2.map Char.toNat → l1 = l2 := by
    intro l1; induction l1 with
    | nil => intro l2 h; cases l2 with | nil => rfl | cons _ _ => simp at h
    | cons a l1 ih =>
      intro l2 h
      cases l2 with
      | nil => simp at h
      | cons b l2 =>
        simp only [List.map_cons, List.cons.injEq] at h
        rw [Char.ext (UInt32.toNat_inj.mp h.1), ih l2 h.2]
  exact String.toList_inj.mp (m _ _ h)

def ofExpr : Surface0.Expr → Slice0.Expr
  | .integer value _ span => .lit value span.start
  | .local name span => .read (nameOf name) span.start
  | .add l r op => .add (ofExpr l) (ofExpr r) op.start

def envOf (env : Slice0Source.Env) : List (Slice0.Name × Nat) :=
  env.map fun p => (nameOf p.1, p.2.toNat)

/-- Every read of the expression names a binding of `names`. -/
def Bound (names : List String) : Surface0.Expr → Prop
  | .integer .. => True
  | .local name _ => name ∈ names
  | .add l r _ => Bound names l ∧ Bound names r

theorem lookup_agree {env : Slice0Source.Env} {name : String} (h : name ∈ env.map (·.1)) :
    ∃ v, env.lookup name = some v ∧ Slice0.lookup (envOf env) (nameOf name) = v.toNat := by
  induction env with
  | nil => simp at h
  | cons p env ih =>
    obtain ⟨s, w⟩ := p
    by_cases e : name = s
    · subst e; exact ⟨w, by simp [List.lookup], by simp [Slice0.lookup, envOf]⟩
    · have h' : name ∈ env.map (·.1) := by
        simp only [List.map_cons, List.mem_cons] at h
        rcases h with h | h
        · exact absurd h e
        · exact h
      obtain ⟨v, h1, h2⟩ := ih h'
      refine ⟨v, ?_, ?_⟩
      · have ne : (name == s) = false := by simpa using e
        simp [List.lookup, ne, h1]
      · have ne : (nameOf s == nameOf name) = false := by
          simp only [beq_eq_false_iff_ne, ne_eq]; intro hh; exact e (nameOf_inj hh).symm
        simp only [Slice0.lookup, envOf, List.map_cons, List.find?_cons, ne] at h2 ⊢
        exact h2

/-- Every value of the environment is a `u8` value. -/
def InRange (env : Slice0Source.Env) : Prop := ∀ p ∈ env, 0 ≤ p.2 ∧ p.2 ≤ 255

theorem lookup_inRange {env : Slice0Source.Env} {name : String} {v : Int} (hn : InRange env)
    (h : env.lookup name = some v) : 0 ≤ v ∧ v ≤ 255 := by
  induction env with
  | nil => simp at h
  | cons p env ih =>
    obtain ⟨s, w⟩ := p
    by_cases e : name = s
    · subst e; simp [List.lookup] at h; subst h; exact hn (name, w) (by simp)
    · have ne : (name == s) = false := by simpa using e
      simp [List.lookup, ne] at h
      exact ih (fun q hq => hn q (by simp [hq])) h

/-- Checked `u8` addition of two naturals. -/
theorem add_u8 (op : Span) {a b : Int} (ha : 0 ≤ a) (hb : 0 ≤ b) :
    Slice0Source.add op a b =
      if a + b ≤ 255 then .ok (a + b) else .error (.trap .arithmeticOverflow op) := by
  unfold Slice0Source.add checkedAdd
  by_cases h : a + b ≤ 255
  · have : IntTy.u8.inRange (a + b) = true := by
      simp [IntTy.inRange, IntTy.min, IntTy.max, IntTy.signed, IntTy.bits]; omega
    simp [this, h]
  · have : IntTy.u8.inRange (a + b) = false := by
      simp [IntTy.inRange, IntTy.min, IntTy.max, IntTy.signed, IntTy.bits]; omega
    simp [this, h]

/-- Every literal of the expression is at most 255. -/
def LitsOk : Surface0.Expr → Prop
  | .integer value _ _ => value ≤ 255
  | .local .. => True
  | .add l r _ => LitsOk l ∧ LitsOk r

/-- How the two evaluators' results on one expression correspond, exactly: the same value (an
integer, at most 255), or a trap `arithmeticOverflow` at the same `+`. A `stuck` existing result
corresponds to nothing. -/
def ExprRel : Except Nat Nat → Except Slice0Source.Fault Int → Prop
  | .ok a, .ok v => (a : Int) = v ∧ v ≤ 255
  | .error p, .error (.trap k span) => k = .arithmeticOverflow ∧ p = span.start
  | _, _ => False

theorem evalExpr_rel {env : Slice0Source.Env} (hn : InRange env) : ∀ (e : Surface0.Expr),
    Bound (env.map (·.1)) e → LitsOk e →
      ExprRel (Slice0.evalExpr (envOf env) (ofExpr e)) (Slice0Source.evalExpr env e)
  | .integer value _ span, _, hl => by
    simp only [ofExpr, Slice0.evalExpr, Slice0Source.evalExpr, ExprRel]
    simp only [LitsOk] at hl
    exact ⟨trivial, by omega⟩
  | .local name span, hb, _ => by
    obtain ⟨v, h1, h2⟩ := lookup_agree (env := env) hb
    have hv := lookup_inRange hn h1
    simp only [ofExpr, Slice0.evalExpr, Slice0Source.evalExpr, h1, h2, ExprRel]
    omega
  | .add l r op, hb, hl => by
    have rl := evalExpr_rel hn l hb.1 hl.1
    have rr := evalExpr_rel hn r hb.2 hl.2
    simp only [ofExpr, Slice0.evalExpr, Slice0Source.evalExpr]
    cases il : Slice0.evalExpr (envOf env) (ofExpr l) <;>
      cases xl : Slice0Source.evalExpr env l <;> rw [il, xl] at rl
    case error.error p f =>
      cases f with
      | stuck => exact rl.elim
      | trap k span => simpa [bind, Except.bind, ExprRel] using rl
    case ok.ok a v =>
      cases ir : Slice0.evalExpr (envOf env) (ofExpr r) <;>
        cases xr : Slice0Source.evalExpr env r <;> rw [ir, xr] at rr
      case error.error q f =>
        cases f with
        | stuck => exact rr.elim
        | trap k span => simpa [bind, Except.bind, ExprRel] using rr
      case ok.ok b w =>
        obtain ⟨ea, _⟩ := rl
        obtain ⟨eb, _⟩ := rr
        simp only [bind, Except.bind, add_u8 op (by omega : (0 : Int) ≤ v) (by omega : (0 : Int) ≤ w)]
        by_cases h : v + w ≤ 255
        · have : ¬ a + b > 255 := by omega
          simp only [this, h, ite_true, ite_false, pure, Except.pure, ExprRel]
          exact ⟨by omega, trivial⟩
        · have : a + b > 255 := by omega
          simp [this, h, ExprRel]
      all_goals exact rr.elim
    all_goals exact rl.elim

def ofStmt : Statement → Slice0.Stmt
  | .bind b span => .bind (nameOf b.name) b.span.start (ofExpr b.rhs) span.start
  | .ret e span => .ret (ofExpr e) span.start

/-- Every read is bound by an earlier binding, and the body reaches a `return`. -/
def Scoped (names : List String) : List Statement → Prop
  | [] => False
  | .bind b _ :: rest => Bound names b.rhs ∧ Scoped (b.name :: names) rest
  | .ret e _ :: _ => Bound names e

/-- Every statement's literals are at most 255. -/
def AllLits : List Statement → Prop
  | [] => True
  | .bind b _ :: rest => LitsOk b.rhs ∧ AllLits rest
  | .ret e _ :: rest => LitsOk e ∧ AllLits rest

/-- A run's outcome, as raw as either side gives it: the exit value as an integer (no
truncation to `u8`), the trap's kind and the start of its `+`, `stuck` (the existing semantics'
undefined case) and `refused` (the independent outcome `evalBody` never returns). -/
inductive Raw where
  | exit (value : Int)
  | trap (kind : Trap) (pos : Nat)
  | stuck
  | refused
  deriving DecidableEq

def Raw.ofIndependent : Slice0.Outcome → Raw
  | .exit code => .exit code.toNat
  | .trap pos => .trap .arithmeticOverflow pos
  | .refused _ _ => .refused

def Raw.ofExisting : Except Slice0Source.Fault Int → Raw
  | .ok value => .exit value
  | .error (.trap kind span) => .trap kind span.start
  | .error (.stuck _) => .stuck

theorem evalBody_rel : ∀ (body : List Statement) (env : Slice0Source.Env), InRange env →
    Scoped (env.map (·.1)) body → AllLits body →
      Raw.ofIndependent (Slice0.evalBody (envOf env) (body.map ofStmt)) =
        Raw.ofExisting (Slice0Source.evalBody env body)
  | [], _, _, h, _ => h.elim
  | .bind b span :: rest, env, hn, ⟨hb, hs⟩, ⟨hl, hls⟩ => by
    have re := evalExpr_rel hn b.rhs hb hl
    simp only [List.map_cons, ofStmt, Slice0.evalBody, Slice0Source.evalBody]
    cases ie : Slice0.evalExpr (envOf env) (ofExpr b.rhs) <;>
      cases xe : Slice0Source.evalExpr env b.rhs <;> rw [ie, xe] at re
    case error.error p f =>
      cases f with
      | stuck => exact re.elim
      | trap k sp =>
        obtain ⟨rfl, rfl⟩ := re
        simp [bind, Except.bind, Raw.ofIndependent, Raw.ofExisting]
    case ok.ok a v =>
      obtain ⟨ea, hv⟩ := re
      have hn' : InRange ((b.name, v) :: env) := by
        intro p hp
        simp only [List.mem_cons] at hp
        rcases hp with rfl | hp
        · exact ⟨by omega, hv⟩
        · exact hn p hp
      have ih := evalBody_rel rest ((b.name, v) :: env) hn' (by simpa using hs) hls
      have hav : v.toNat = a := by omega
      simp only [bind, Except.bind]
      simpa [envOf, hav] using ih
    all_goals exact re.elim
  | .ret e span :: rest, env, hn, hb, ⟨hl, _⟩ => by
    have re := evalExpr_rel hn e hb hl
    simp only [List.map_cons, ofStmt, Slice0.evalBody, Slice0Source.evalBody]
    cases ie : Slice0.evalExpr (envOf env) (ofExpr e) <;>
      cases xe : Slice0Source.evalExpr env e <;> rw [ie, xe] at re
    case error.error p f =>
      cases f with
      | stuck => exact re.elim
      | trap k sp =>
        obtain ⟨rfl, rfl⟩ := re
        simp [Raw.ofIndependent, Raw.ofExisting]
    case ok.ok a v =>
      obtain ⟨ea, hv⟩ := re
      simp only [Raw.ofIndependent, Raw.ofExisting, Raw.exit.injEq]
      rw [UInt8.toNat_ofNat_of_lt' (by simp [UInt8.size]; omega)]
      exact ea
    all_goals exact re.elim

def ofProgram (p : Surface0.Program) : Slice0.Program :=
  ⟨nameOf p.name, p.nameSpan.start, p.body.map ofStmt, p.closeBrace.start⟩

theorem bound_of_firstUnbound {bound : List Slice0.Name} {names : List String}
    (hb : ∀ s, nameOf s ∈ bound → s ∈ names) :
    ∀ e, Slice0.firstUnbound bound (ofExpr e) = none → Bound names e
  | .integer .., _ => trivial
  | .local name _, h => by
    simp only [ofExpr, Slice0.firstUnbound] at h
    split at h
    · rename_i hc; exact hb name (by simpa using hc)
    · cases h
  | .add l r _, h => by
    simp only [ofExpr, Slice0.firstUnbound, Option.or_eq_none_iff] at h
    exact ⟨bound_of_firstUnbound hb l h.1, bound_of_firstUnbound hb r h.2⟩

theorem scoped_of_prepareBody (close : Nat) : ∀ (body : List Statement) (bound : List Slice0.Name)
    (names : List String), (∀ s, nameOf s ∈ bound → s ∈ names) →
    Slice0.prepareBody close bound false (body.map ofStmt) = none → Scoped names body
  | [], _, _, _, h => by simp [Slice0.prepareBody] at h
  | .bind b _ :: rest, bound, names, hb, h => by
    simp only [List.map_cons, ofStmt, Slice0.prepareBody, Bool.false_eq_true, ite_false] at h
    split at h
    · cases h
    split at h
    · cases h
    split at h
    · cases h
    rename_i hu
    refine ⟨bound_of_firstUnbound hb _ hu, scoped_of_prepareBody close rest _ _ ?_ h⟩
    intro s hs
    simp only [List.mem_append, List.mem_singleton] at hs
    rcases hs with hs | hs
    · exact List.mem_cons_of_mem _ (hb s hs)
    · rw [nameOf_inj hs]; exact List.mem_cons_self
  | .ret e _ :: rest, bound, names, hb, h => by
    simp only [List.map_cons, ofStmt, Slice0.prepareBody, Bool.false_eq_true, ite_false] at h
    split at h
    · cases h
    rename_i hu
    exact bound_of_firstUnbound hb _ hu

theorem litsOk_of_check {route : Slice0.Route} {env : List (Slice0.Name × Nat)} :
    ∀ (e : Surface0.Expr) {v : Nat}, Slice0.checkExpr route env (ofExpr e) = .ok v → LitsOk e
  | .integer value _ span, v, h => by
    simp only [ofExpr, Slice0.checkExpr] at h
    split at h
    · simpa [LitsOk]
    · cases h
  | .local .., _, _ => trivial
  | .add l r op, v, h => by
    simp only [ofExpr, Slice0.checkExpr, bind, Except.bind] at h
    cases hl : Slice0.checkExpr route env (ofExpr l) with
    | error _ => simp [hl] at h
    | ok a =>
      cases hr : Slice0.checkExpr route env (ofExpr r) with
      | error _ => simp [hl, hr] at h
      | ok b => exact ⟨litsOk_of_check l hl, litsOk_of_check r hr⟩

theorem allLits_of_coreBody {route : Slice0.Route} :
    ∀ (body : List Statement) (env : List (Slice0.Name × Nat)),
      Slice0.coreBody route env (body.map ofStmt) = none → AllLits body
  | [], _, _ => trivial
  | .bind b span :: rest, env, h => by
    simp only [List.map_cons, ofStmt, Slice0.coreBody] at h
    rw [show (Slice0.Stmt.bind (nameOf b.name) b.span.start (ofExpr b.rhs) span.start).rhs =
      ofExpr b.rhs from rfl] at h
    cases hc : Slice0.checkExpr route env (ofExpr b.rhs) with
    | error _ => simp [hc] at h
    | ok v =>
      rw [hc] at h
      dsimp only at h
      split at h
      · exact ⟨litsOk_of_check _ hc, allLits_of_coreBody rest _ h⟩
      · cases h
  | .ret e span :: rest, env, h => by
    simp only [List.map_cons, ofStmt, Slice0.coreBody, Slice0.Stmt.rhs] at h
    cases hc : Slice0.checkExpr route env (ofExpr e) with
    | error _ => simp [hc] at h
    | ok v =>
      simp only [hc] at h
      exact ⟨litsOk_of_check _ hc, allLits_of_coreBody rest _ h⟩

/-- **Evaluation agreement.** On every existing source program `p` whose independent translation
`ofProgram p` the independent surface preparation and the independent Core checking (on either
route) accept, the independent run and the existing source semantics have the same raw outcome:
the same exit value as an integer, or a trap of the same kind at the same `+`. Since
`Raw.ofIndependent` is never `stuck`, the existing run of such a program is never stuck.

The premises are exactly what `Slice0.run` establishes before `evalBody`. They are not derived
from the registered front end's admission of a file that decodes to `p`: that bridge needs the
front-end equivalence this module does not prove (module docs). -/
theorem run_agree (p : Surface0.Program) (route : Slice0.Route)
    (hp : Slice0.prepare (ofProgram p) = none) (hc : Slice0.core route (ofProgram p) = none) :
    Raw.ofIndependent (Slice0.evalBody [] (ofProgram p).body) =
      Raw.ofExisting (Slice0Source.run p) := by
  have hs : Scoped [] p.body := by
    unfold Slice0.prepare at hp
    split at hp
    · cases hp
    exact scoped_of_prepareBody _ p.body [] [] (by simp) hp
  exact evalBody_rel p.body [] (by simp [InRange]) (by simpa using hs)
    (allLits_of_coreBody p.body [] hc)

/-! ## 3. Whole files on a bounded fragment, through the existing sparse parser -/

open Concrete.Driver Concrete.Interfaces ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-- `Compare.evaluate` with the registered parser replaced by its sparse run; `none` if the sparse
engine stops. -/
def evaluateSparse (input : Source) : Option Compare.Existing :=
  match (registry Compare.passes).lexer.run input with
  | .error _ => some (.other "lexer refused an accepted file")
  | .ok stream => (Concrete.Parse.KernelEval.runEarlySparse stream.parserView).2.map fun
    | .error _ => .other "parser refused an accepted file"
    | .ok ast => Compare.ofParsed ast

theorem evaluate_of_sparse {input : Source} {x : Compare.Existing}
    (h : evaluateSparse input = some x) : Compare.evaluate input = x := by
  unfold evaluateSparse at h
  unfold Compare.evaluate
  cases lexed : (registry Compare.passes).lexer.run input with
  | error _ => rw [lexed] at h; cases h; rfl
  | ok stream =>
    rw [lexed] at h
    dsimp only at h
    cases parsed : (Concrete.Parse.KernelEval.runEarlySparse stream.parserView).2 with
    | none => rw [parsed] at h; cases h
    | some res =>
      rw [parsed] at h
      have entry := Concrete.Parse.KernelEval.parserEntry_run_of_sparse (slice := slice0) parsed
      change (match (parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream
        with
        | .error _ => _ | .ok ast => _) = _
      rw [entry]
      cases res <;> cases h <;> rfl

/-- `Compare.existing` through the sparse front end and sparse evaluation. -/
def existingSparse (route : Slice0.Route) (bytes : List UInt8) : Option Compare.Existing :=
  match Concrete.Stages.Input.load "main.con" ⟨bytes.toArray⟩ with
  | .error refusal => some (.other refusal.render)
  | .ok input =>
    let src := input.stageSource
    match route with
    | .checked =>
      (KernelEval.frontSparse Compare.passes src).bind fun
        | .error failure => some (Compare.ofFailure failure)
        | .ok _ => evaluateSparse src
    | .unchecked =>
      (KernelEval.uncheckedCoreSparse Compare.passes src).bind fun
        | .error failure => some (Compare.ofFailure failure)
        | .ok _ => evaluateSparse src

theorem existing_of_sparse {route : Slice0.Route} {bytes : List UInt8} {x : Compare.Existing}
    (h : existingSparse route bytes = some x) : Compare.existing route bytes = x := by
  unfold existingSparse at h
  unfold Compare.existing
  split
  · rename_i hl; rw [hl] at h; cases h; rfl
  · rename_i input hl
    rw [hl] at h
    dsimp only at h ⊢
    cases route with
    | checked =>
      cases sparse : KernelEval.frontSparse Compare.passes input.stageSource with
      | none => rw [sparse] at h; cases h
      | some r =>
        rw [sparse] at h
        rw [KernelEval.front_of_sparse sparse]
        cases r with
        | error _ => cases h; rfl
        | ok _ => exact evaluate_of_sparse h
    | unchecked =>
      cases sparse : KernelEval.uncheckedCoreSparse Compare.passes input.stageSource with
      | none => rw [sparse] at h; cases h
      | some r =>
        rw [sparse] at h
        rw [KernelEval.uncheckedCore_of_sparse sparse]
        cases r with
        | error _ => cases h; rfl
        | ok _ => exact evaluate_of_sparse h

/-- The UTF-8 bytes of a string. -/
def bytes (s : String) : List UInt8 := s.toUTF8.toList

/-- `+`-chains of exactly `n` operands from `atoms`. -/
def sums (atoms : List (List UInt8)) : Nat → List (List UInt8)
  | 0 => []
  | 1 => atoms
  | n + 1 => (sums atoms n).flatMap fun e => atoms.map fun a => e ++ bytes " + " ++ a

/-- Literal operands: the `u8` bounds, their neighbours, and one out-of-range literal. -/
def literals : List (List UInt8) := [bytes "0", bytes "1", bytes "254", bytes "255", bytes "256"]

/-- The bounded fragment (139 distinct files): `return` of a `+`-chain of one or two operands (the
literals or the unbound name `y`) or of three operands from `1`, `254` and `255`; and `let x: u8`
bound to a literal, then `return` of `x`, of `x + x`, or of a two-operand chain with `x` as one
operand and a literal or `y` as the other, in either order. It covers exits, unchecked traps at the first and at the second
`+`, literal range, checked addition and unbound names. Programs with an unused binding are
outside it: they are finding F1 (`Compare.lean`), on which the two semantics disagree in location.
-/
def fragment : List (List UInt8) :=
  let ret (e : List UInt8) := bytes r"fn main() -> u8 { return " ++ e ++ bytes "; }\n"
  let operands := literals ++ [bytes "y"]
  let usesX := [bytes "x", bytes "x + x"] ++ (literals ++ [bytes "y"]).flatMap fun a =>
    [bytes "x + " ++ a, a ++ bytes " + x"]
  (sums operands 1 ++ sums operands 2 ++ sums [bytes "1", bytes "254", bytes "255"] 3).map ret ++
    literals.flatMap fun l => usesX.map fun e =>
      bytes r"fn main() -> u8 { let x: u8 = " ++ l ++ bytes "; return " ++ e ++ bytes "; }\n"

#guard fragment.length == 139
-- No file is listed twice.
#guard fragment.eraseDups.length == 139

/-- Kernel-checkable agreement on one file and route. -/
def agreesOn (route : Slice0.Route) (b : List UInt8) : Bool :=
  match existingSparse route b with
  | some x => Compare.verdict (Slice0.run route b) x == .same
  | none => false

theorem agreesOn_sound {route : Slice0.Route} {b : List UInt8} (h : agreesOn route b = true) :
    Compare.verdict (Slice0.run route b) (Compare.existing route b) = .same := by
  unfold agreesOn at h
  cases hs : existingSparse route b with
  | none => rw [hs] at h; cases h
  | some x => rw [hs] at h; rw [existing_of_sparse hs]; simpa using h

/-- The kernel evaluation behind `fragment_agrees`: every file of `fragment` agrees on both routes. -/
theorem fragment_checked :
    fragment.all (fun b => agreesOn .checked b && agreesOn .unchecked b) = true := by
  decide +kernel

/-- **Whole-file agreement on the fragment**, checked by the kernel: on every file of the fixed
file list `fragment` (no other file) and on both routes, `Compare.verdict` is `.same`: both sides
exit with the same status, both trap at the same site, or both refuse under the same rule at the
same primary offset with the same optional `required` slice. -/
theorem fragment_agrees : ∀ b ∈ fragment, ∀ route,
    Compare.verdict (Slice0.run route b) (Compare.existing route b) = .same := by
  intro b hb route
  have hb' := List.all_eq_true.mp fragment_checked b hb
  simp only [Bool.and_eq_true] at hb'
  cases route
  · exact agreesOn_sound hb'.1
  · exact agreesOn_sound hb'.2

end ConcreteChecks.IndependentSpec.Agreement
