import ConcreteChecks.IndependentSpec.Slice0

/-!
# Properties of the independent slice-0 semantics

Conformance examples taken from the decision records, and three theorems relating the two
routes. Like `Slice0.lean`, this file imports nothing from the existing specification or
compiler.

Examples are of two kinds. `example … := by decide +kernel` is checked by the kernel. `#guard`
is evaluated by Lean's interpreter on every build and is a test, not a proof: it is used exactly
for the files the slice-0 grammar refuses, whose classification runs the general recognizer over
the twelve grammars of the table (`anySlice`); the kernel would have to reduce the table text
`Grammar.text` (line splitting, compilation, nullable fixed points) and then the Earley sets, which
is impractical.
-/

namespace ConcreteChecks.IndependentSpec.Slice0

/-! ## The grammar table -/

-- The table parses completely into its twelve sections. The section sizes are pinned, so a
-- change to the table changes this file in the same commit.
#guard (parseTable grammarText).isSome
#guard table.length == 12
#guard (table.map List.length) == [10, 25, 53, 140, 51, 10, 130, 79, 74, 108, 29, 28]
-- Every terminal of the table is a token this lexer produces (`terminal`).
#guard (table.flatten.flatMap (·.rhs)).all fun
  | .t s => ["IDENT", "INTEGER", "BYTE", "STRING", "LABEL", "WILDCARD"].contains s
      || reservedWords.any (nameString · == s) || punctuation.any (nameString · == s)
  | .n _ => true

/-! ## Conformance examples

The rows of the refusal-precedence table ([RP], "Expected freeze outputs") use the 18-byte prefix
`fn main() -> u8 { `. Each example states the record's rule and offset. -/

/-- The table's one-line prefix. -/
def pre : String := r"fn main() -> u8 { "

/-- `return ; @ }`: `Slice0Rules.Lexed@2` at `@` `[27, 28)`. -/
example : run .checked (ascii (pre ++ "return ; @ }")) = .refused .lexed 27 := by decide +kernel
/- `return ; }`: `Slice0Rules.Parsed@1` at `;` `[25, 26)` ("Lex-passing neighbor"; no slice
admits it, so the table drops the slice-6 draft's empty `ReturnValue`, `Grammar.lean` edit 2). -/
#guard run .checked (ascii (pre ++ "return ; }")) == .refused .malformed 25
/- `return missing }`: `Slice0Rules.Parsed@1` at `}` `[33, 34)`. -/
#guard run .checked (ascii (pre ++ "return missing }")) == .refused .malformed 33
/-- `return missing; }`: `Slice0Rules.LocalBound@1` at `missing` `[25, 32)`. -/
example : run .checked (ascii (pre ++ "return missing; }")) = .refused .unbound 25 := by decide +kernel
/-- `return 255 + 1 @ }`: `Slice0Rules.Lexed@2` at `@` `[33, 34)`, on both routes. -/
example : run .unchecked (ascii (pre ++ "return 255 + 1 @ }")) = .refused .lexed 33 := by decide +kernel
/- `return 255 + 1 }`: `Slice0Rules.Parsed@1` at `}` `[33, 34)`. -/
#guard run .checked (ascii (pre ++ "return 255 + 1 }")) == .refused .malformed 33
/-- `return 255 + 1; }`, checked: `Slice0Rules.AdditionFits@1` at `+` `[29, 30)`. -/
example : run .checked (ascii (pre ++ "return 255 + 1; }")) = .refused .additionFits 29 := by
  decide +kernel
/-- `return 255 + 1; }`, unchecked: "compiles and traps at runtime at `+`", exit 134. -/
example : run .unchecked (ascii (pre ++ "return 255 + 1; }")) = .trap 29 := by decide +kernel
/- `let Option {} = 1; return 0; }`, slice 0: `Slice0Rules.AdmittedProduction@3` at `{`
`[29, 30)`; "least grammar slice 1". -/
#guard run .checked (ascii (pre ++ r"let Option {} = 1; return 0; }")) == .refused (.unsupported 1) 29
/- Its malformed neighbors: ending after `1` → `Slice0Rules.Parsed@1` at EOF `[35, 35)`; ending
with `1 }` → at `}` `[36, 37)`; bare `let Option {} = 1` → at `let` `[0, 3)`. -/
#guard run .checked (ascii (pre ++ r"let Option {} = 1")) == .refused .malformed 35
#guard run .checked (ascii (pre ++ r"let Option {} = 1 }")) == .refused .malformed 36
#guard run .checked (ascii r"let Option {} = 1") == .refused .malformed 0
/-- `let Option: u8 = 1; return Option; }`: `Slice0Rules.UnreservedLocal@2` at `Option`
`[22, 28)`. -/
example : run .checked (ascii (pre ++ "let Option: u8 = 1; return Option; }"))
    = .refused .reservedBinder 22 := by decide +kernel
/-- `return (42); }`: accepted on both routes, exit 42. -/
example : run .checked (ascii (pre ++ "return (42); }")) = .exit 42 := by decide +kernel
example : run .unchecked (ascii (pre ++ "return (42); }")) = .exit 42 := by decide +kernel

/-! Examples from [CS0], [SURF], [A23], [G0] and the 2026-11-25 grammar note. -/

/-- Exit 42 from `20 + 22`. -/
example : run .checked (ascii r"fn main() -> u8 { return 20 + 22; }") = .exit 42 := by decide +kernel
/-- Exit 255 at the representable boundary. -/
example : run .checked (ascii r"fn main() -> u8 { let x: u8 = 200; return x + 55; }")
    = .exit 255 := by decide +kernel
/-- Out-of-range literal refusal. -/
example : run .checked (ascii r"fn main() -> u8 { return 256; }") = .refused .literalRange 25 := by
  decide +kernel
/-- Unused-binding refusal. -/
example : run .checked (ascii r"fn main() -> u8 { let x: u8 = 1; return 1; }")
    = .refused .unusedBinding 22 := by decide +kernel
/-- A leading zero is refused, so no literal reads as octal; `0` itself is a literal. -/
example : run .checked (ascii r"fn main() -> u8 { return 007; }") = .refused .lexed 25 := by decide +kernel
example : run .checked (ascii r"fn main() -> u8 { return 0; }") = .exit 0 := by decide +kernel
/-- A statement after `return` is refused as unreachable code. -/
example : run .checked (ascii r"fn main() -> u8 { return 1; return 2; }")
    = .refused .unreachable 28 := by decide +kernel
/-- The function must be `main`. -/
example : run .checked (ascii r"fn f() -> u8 { return 0; }") = .refused .entryName 3 := by decide +kernel
/-- Falling through to `}` is refused. -/
example : run .checked (ascii r"fn main() -> u8 { }") = .refused .noReturn 18 := by decide +kernel
/-- `0x2A` is a lexical error (uppercase hexadecimal digits are refused [BAL item 11], which
postdates the 2026-11-25 note's `0x2A` example); `0x2a` is a form of slice 2, refused with
`Slice0Rules.DecimalLiteral@1` [RP item 3], and so is the suffixed `1u8`. -/
example : run .checked (ascii r"fn main() -> u8 { return 0x2A; }") = .refused .lexed 25 := by decide +kernel
example : run .checked (ascii r"fn main() -> u8 { return 0x2a; }")
    = .refused (.unsupportedLiteral 2) 25 := by decide +kernel
example : run .checked (ascii r"fn main() -> u8 { return 1u8; }")
    = .refused (.unsupportedLiteral 2) 25 := by decide +kernel
/- Decided forms of later slices are "not supported in this slice" [UNS], located at the first
token slice 0 cannot consume, with the least slice of [GR] that derives the file: parameters
(slice 5), a trailing expression (slice 3), unary minus (slice 2). -/
#guard run .checked (ascii r"fn main(x: u8) -> u8 { return 1; }") == .refused (.unsupported 5) 8
#guard run .checked (ascii r"fn main() -> u8 { x }") == .refused (.unsupported 3) 18
#guard run .checked (ascii r"fn main() -> u8 { return -1; }") == .refused (.unsupported 2) 25
/- Each primitive type keyword enters at its first local annotation (decisions.md:1268-1274,
`Grammar.lean` edit 1): the integer widths at slice 2, `bool` and `Unit` at slice 3, `char` at
slice 11. The witness is the type keyword, the first token slice 0 cannot consume. -/
#guard run .checked (ascii (pre ++ "let x: i8 = 1; return 0; }")) == .refused (.unsupported 2) 25
#guard run .checked (ascii (pre ++ "let x: bool = 1; return 0; }")) == .refused (.unsupported 3) 25
#guard run .checked (ascii (pre ++ "let x: Unit = 1; return 0; }")) == .refused (.unsupported 3) 25
#guard run .checked (ascii (pre ++ "let x: char = 1; return 0; }")) == .refused (.unsupported 11) 25
/- An invalid program is never classified as unsupported [UNS]: `return 1 1;` has no derivation
in any slice. -/
#guard run .checked (ascii r"fn main() -> u8 { return 1 1; }") == .refused .malformed 27
/-- No shadowing of a visible local. -/
example : run .checked (ascii r"fn main() -> u8 { let x: u8 = 1; let x: u8 = x; return x; }")
    = .refused .shadowedBinder 37 := by decide +kernel
/-- A raw U+FEFF (EF BB BF) is refused anywhere, including at the start of the file. -/
example : run .checked ([0xEF, 0xBB, 0xBF] ++ ascii r"fn main() -> u8 { return 0; }")
    = .refused .lexed 0 := by decide +kernel
/-- CRLF line endings and `//` comments are accepted. -/
example : run .checked (ascii s!"// c\r\nfn main() -> u8 \{\r\n  return 1; // one\r\n}\r\n")
    = .exit 1 := by decide +kernel

/-! ## The two routes -/

/-- On the checked route, an initializer that is judged has the value the run computes. -/
theorem checkExpr_checked_eval {env : List (Name × Nat)} {e : Expr} {v : Nat}
    (h : checkExpr .checked env e = .ok v) : evalExpr env e = .ok v := by
  induction e generalizing v with
  | lit n pos =>
    simp only [checkExpr] at h
    split at h <;> simp_all [evalExpr]
  | read n pos => simp_all [checkExpr, evalExpr]
  | add l r pos ihl ihr =>
    simp only [checkExpr, bind, Except.bind] at h
    cases hl : checkExpr .checked env l with
    | error e => simp [hl] at h
    | ok a =>
      cases hr : checkExpr .checked env r with
      | error e => simp [hl, hr] at h
      | ok b =>
        simp only [hl, hr] at h
        split at h
        · simp at h
        · simp only [pure, Except.pure, Except.ok.injEq] at h
          simp only [evalExpr, ihl hl, ihr hr, bind, Except.bind]
          split
          · rename_i h1 h2; simp at h1; omega
          · simp [pure, Except.pure, h]

/-- What the checked route judges, the unchecked route judges with the same value. -/
theorem checkExpr_checked_unchecked {env : List (Name × Nat)} {e : Expr} {v : Nat}
    (h : checkExpr .checked env e = .ok v) : checkExpr .unchecked env e = .ok v := by
  induction e generalizing v with
  | lit n pos => simpa [checkExpr] using h
  | read n pos => simpa [checkExpr] using h
  | add l r pos ihl ihr =>
    simp only [checkExpr, bind, Except.bind] at h ⊢
    cases hl : checkExpr .checked env l with
    | error e => simp [hl] at h
    | ok a =>
      cases hr : checkExpr .checked env r with
      | error e => simp [hl, hr] at h
      | ok b =>
        simp only [hl, hr] at h
        simp only [ihl hl, ihr hr]
        split at h
        · simp at h
        · simpa using h

/-- A body that passes checked Core checking runs without a trap. -/
theorem evalBody_no_trap_of_core {env : List (Name × Nat)} {body : List Stmt}
    (h : coreBody .checked env body = none) : ∀ pos, evalBody env body ≠ .trap pos := by
  induction body generalizing env with
  | nil => intro pos; simp [evalBody]
  | cons s rest ih =>
    intro pos
    simp only [coreBody] at h
    cases hc : checkExpr .checked env s.rhs with
    | error r => simp [hc] at h
    | ok v =>
      have he := checkExpr_checked_eval hc
      simp only [hc] at h
      cases s with
      | bind n nAt rhs start =>
        simp only [Stmt.rhs] at he
        simp only at h
        split at h
        · simp only [evalBody, he]
          exact ih h pos
        · simp at h
      | ret rhs start =>
        simp only [Stmt.rhs] at he
        simp [evalBody, he]

/-- No hidden traps [NHT, `checked_no_implicit_traps`]: a program the checked route accepts
never ends its run in a trap. -/
theorem checked_never_traps (src : List UInt8) (pos : Nat) : run .checked src ≠ .trap pos := by
  unfold run
  cases hf : front src with
  | error r => obtain ⟨_, _⟩ := r; simp
  | ok prog =>
    simp only
    cases hc : core .checked prog with
    | some r => obtain ⟨_, _⟩ := r; simp
    | none => exact evalBody_no_trap_of_core hc pos

/-- Core checking that passes on the checked route passes on the unchecked route. -/
theorem coreBody_checked_unchecked {env : List (Name × Nat)} {body : List Stmt}
    (h : coreBody .checked env body = none) : coreBody .unchecked env body = none := by
  induction body generalizing env with
  | nil => simp [coreBody]
  | cons s rest ih =>
    simp only [coreBody] at h ⊢
    cases hc : checkExpr .checked env s.rhs with
    | error r => simp [hc] at h
    | ok v =>
      simp only [hc] at h
      simp only [checkExpr_checked_unchecked hc]
      cases s with
      | bind n nAt rhs start =>
        simp only at h ⊢
        split at h
        · rename_i hused
          simp only [hused, ite_true]
          exact ih h
        · simp at h
      | ret rhs start => exact ih h

/-- The routes agree on every program the checked route accepts: the same exit status. -/
theorem checked_exit_unchecked (src : List UInt8) (v : UInt8)
    (h : run .checked src = .exit v) : run .unchecked src = .exit v := by
  unfold run at h ⊢
  cases hf : front src with
  | error r => obtain ⟨_, _⟩ := r; simp [hf] at h
  | ok prog =>
    simp only [hf] at h ⊢
    cases hc : core .checked prog with
    | some r => obtain ⟨_, _⟩ := r; simp [hc] at h
    | none =>
      simp only [hc] at h
      have hu : core .unchecked prog = none := coreBody_checked_unchecked hc
      simp only [hu]
      exact h

/-- An initializer the unchecked route judges either runs to the value the checked route
computes, or traps at the `+` where the checked route refuses. -/
theorem checkExpr_unchecked_cases {env : List (Name × Nat)} {e : Expr} {v : Nat}
    (h : checkExpr .unchecked env e = .ok v) :
    (evalExpr env e = .ok v ∧ checkExpr .checked env e = .ok v) ∨
    (∃ pos, evalExpr env e = .error pos ∧ checkExpr .checked env e = .error (.additionFits, pos)) := by
  induction e generalizing v with
  | lit n pos =>
    simp only [checkExpr] at h ⊢
    split at h
    · left; simp_all [evalExpr]
    · simp at h
  | read n pos => left; simp_all [checkExpr, evalExpr]
  | add l r pos ihl ihr =>
    simp only [checkExpr, bind, Except.bind] at h
    cases hl : checkExpr .unchecked env l with
    | error e => simp [hl] at h
    | ok a =>
      cases hr : checkExpr .unchecked env r with
      | error e => simp [hl, hr] at h
      | ok b =>
        simp [hl, hr, pure, Except.pure] at h
        rcases ihl hl with ⟨el, cl⟩ | ⟨p, el, cl⟩
        · rcases ihr hr with ⟨er, cr⟩ | ⟨q, er, cr⟩
          · by_cases hov : a + b > 255
            · right
              refine ⟨pos, ?_, ?_⟩
              · simp [evalExpr, el, er, bind, Except.bind, hov]
              · simp [checkExpr, cl, cr, bind, Except.bind, hov]
            · left
              constructor
              · simp [evalExpr, el, er, bind, Except.bind, pure, Except.pure, h]; omega
              · simp [checkExpr, cl, cr, bind, Except.bind, pure, Except.pure, h]; omega
          · right
            exact ⟨q, by simp [evalExpr, el, er, bind, Except.bind],
              by simp [checkExpr, cl, cr, bind, Except.bind]⟩
        · right
          exact ⟨p, by simp [evalExpr, el, bind, Except.bind],
            by simp [checkExpr, cl, bind, Except.bind]⟩

/-- A body that passes unchecked Core checking and traps at a `+` is refused by checked Core
checking at that `+`. -/
theorem coreBody_trap_checked {env : List (Name × Nat)} {body : List Stmt} {pos : Nat}
    (h : coreBody .unchecked env body = none) (ht : evalBody env body = .trap pos) :
    coreBody .checked env body = some (.additionFits, pos) := by
  induction body generalizing env with
  | nil => simp [evalBody] at ht
  | cons s rest ih =>
    simp only [coreBody] at h ⊢
    cases hc : checkExpr .unchecked env s.rhs with
    | error r => simp [hc] at h
    | ok v =>
      simp only [hc] at h
      rcases checkExpr_unchecked_cases hc with ⟨ev, cv⟩ | ⟨p, ev, cv⟩
      · simp only [cv]
        cases s with
        | bind n nAt rhs start =>
          simp only [Stmt.rhs] at ev
          simp only at h ⊢
          split at h
          · rename_i hused
            simp only [hused, ite_true]
            simp only [evalBody, ev] at ht
            exact ih h ht
          · simp at h
        | ret rhs start =>
          simp only [Stmt.rhs] at ev
          simp [evalBody, ev] at ht
      · simp only [cv]
        cases s with
        | bind n nAt rhs start =>
          simp only [Stmt.rhs] at ev
          simp [evalBody, ev] at ht
          simp [ht]
        | ret rhs start =>
          simp only [Stmt.rhs] at ev
          simp [evalBody, ev] at ht
          simp [ht]

/-- The checked route refuses with `AdditionFits` exactly at the `+` where the unchecked run of
the same file traps [RP table, `return 255 + 1; }`]. -/
theorem unchecked_trap_checked_refuses (src : List UInt8) (pos : Nat)
    (h : run .unchecked src = .trap pos) : run .checked src = .refused .additionFits pos := by
  unfold run at h ⊢
  cases hf : front src with
  | error r => obtain ⟨_, _⟩ := r; simp [hf] at h
  | ok prog =>
    simp only [hf] at h ⊢
    cases hc : core .unchecked prog with
    | some r => obtain ⟨_, _⟩ := r; simp [hc] at h
    | none =>
      simp only [hc] at h
      have hk : core .checked prog = some (.additionFits, pos) := coreBody_trap_checked hc h
      simp [hk]

end ConcreteChecks.IndependentSpec.Slice0
