import ConcreteChecks.IndependentSpec.Slice0
import Concrete.Driver.Registry
import ConcreteSpec.Spec.Slice0SourceSemantics
import ConcreteSpec.Spec.GrammarData
/-!
# Comparing the independent slice-0 semantics with the existing specification

Written after `Slice0.lean` and `Slice0Properties.lean`, as the one module that reads both
sides. The existing side of each comparison is the registered front end of `concrete build`
(`Concrete.Driver.front` on the checked route, `Concrete.Driver.uncheckedCore` on the unchecked
route) for refusals, and the specification's source semantics (`ConcreteSpec.Slice0Source.run`
on the program `Concrete.Elab.surfaceProgram` decodes) for accepted files. Rule IDs are compared
as `RuleId` values (declaration name and revision), not as rendered text.

## Status

* Proved (`Agreement.lean`): the decoders accept the same files with the same scalars
  (`decode_agrees`, all byte lists); the evaluators agree on every existing source program the
  independent surface preparation accepts (`run_agree`); whole files agree on both routes on a
  bounded fragment of 144 files (`fragment_agrees`, by kernel evaluation of the existing sparse
  parser).
* `Equivalent` (same outcome, same rule, same offset, on every file and route) is false. Every
  disagreement in the corpora is explained by the smallest set of findings whose counterfactual
  reading (`Reading`) reproduces the existing outcome exactly; a disagreement no set reproduces
  is unexplained and fails the build (`#guard` below). There is no catch-all class.
* `AcceptedEquivalent` (same accepted files, same exit status, same trap site) beyond the proved
  parts is tested, not proved: `acceptedAgree` holds on the build corpus (3,730 files, both
  routes, `#guard` on every build; 156 checked exits, 156 unchecked exits, 14 unchecked traps)
  and on the full corpus (`fullCorpus`: 85,652 files, both routes; 324 checked exits, 324
  unchecked exits, 526 unchecked traps; `#eval` run at commit f9b902e7a, 14 minutes, not on
  every build). `sliceZeroAgrees` holds on both corpora.
* Counts (file × route), build corpus: F1 84, F2 1,804, F3 264, F4 46, F5 10, F6 16, unexplained
  0. Full corpus: F1 4,084, F2 21,662, F3 264, F4 46, F5 10, F6 16, unexplained 0; no
  disagreement needed more than one finding.

## Findings

Each finding states both sides, the records with full quotes, and the ruling.

F1 `unusedAtDischarge`. Independent: an unused `let` is refused at its binder, before later
statements are judged (INTERPRETATION 2). Existing: `Slice0Rules.LocalsUsed@1` at the `return`,
after every initializer is judged. decisions.md:1106: "**Decided rule:** **stage order, first
violation in source order within a stage.** Each file reports the refusal of the first stage
that fails, in the order lexer, then parser, then checker. Within that stage, the earliest
primary occurrence wins." decisions.md:1118: "Core checking inspects declarations in source
order, statements left-to-right, then terminator discharge." decisions.md:6000 (OD62) gives the
rule, "Every bound name used or `_`", but no rule ID or primary location. Ruling (review round
1): UNDECIDED. :1106 favours the binder (the earliest primary occurrence); :1118 places the use
check at terminator discharge, which favours the `return`. The records should name the rule and
its primary location.

F2 `earlyGrammar`. Independent: "any slice" is the decided grammar of slices 0-11
(`docs/grammar/slices-0-11.grammar`, [GR]); a file no section derives is malformed, at the
furthest token any section reaches. Existing: one shared 78-production early grammar
(`ConcreteSpec.GrammarData`), which derives fewer files and stops elsewhere
(`fn main() -> u8 { x }`: independent unsupported, required 3, at `x`; existing `Parsed@1` at
`}`). decisions.md:1115: "**Malformed** (no complete derivation in any slice): refuses with
`Slice0Rules.Parsed@1` at the first unexpected token, trailing token, or zero-width physical EOF
(computed from the entry file after trailing trivia). Never classified as unsupported". The
records do not say whether "any slice" means the decided grammar drafts or the grammar the
compiler implements. The table row decisions.md:1127 favours the existing side on one file:
"*(Lex-passing neighbor `return ; }` → `Slice0Rules.Parsed@1` at `;` `[25, 26)` 1:26.)*",
while the slice-6 section of [GR] derives `return ;` (optional `ReturnValue`). Ruling:
UNDECIDED; the drafts and the :1127 row conflict and the records should say which grammar
decides derivability.

F3 `lexicalLocation`. Independent: a lexical refusal starts at the token (or UTF-8 sequence)
start. Existing: at the first offending byte (`007` at the second `0`, `0x2A` at `A`, an invalid
sequence at its bad continuation byte). [LIT]: "malformed adjacent text refused as one token";
[RP item 2]: "stops at the first invalid UTF-8 byte sequence". Ruling: UNDECIDED. The records fix
neither offset; the table's lexical rows are single-byte characters.

F4 `laterPunctuation`. Independent: every punctuation spelling in the ballot lexes, so a
spelling of a later slice (`&`, `,`, `<`, `>>`, `#[`, ...) is refused as unsupported at the
parser stage. Existing: those are unrecognized characters (`Slice0Rules.Lexed@2`), unless they
split into slice-0 spellings (`==` as `=` `=`). decisions.md:2812-2814 (owner, 2026-11-06): "A
form the language decides but the current slice does not yet support gets its own refusal, \"not
supported in this slice\", distinct from a refusal of an invalid program, so the two are never
confused." decisions.md:1180: "After the lock, later slices add productions and never token
classes." Ruling: INDEPENDENT. A decided later form is refused as unsupported, not as invalid.

F5 `laterLiteral`. Independent: `1_0`, `0x2a`, `'\x41'`, `'\xff'` and `"\u{41}"` are decided
forms of later slices, refused as unsupported (`DecimalLiteral@1` for integers). Existing:
`Slice0Rules.Lexed@2`. decisions.md:2812-2814 as in F4. decisions.md:1179: "Allow `_` between
digits. Refuse it immediately after a radix prefix. All hexadecimal digits are lowercase. Refuse
redundant type suffixes, including `255u8` where `u8` is expected. UTF-8 strings admit `\u{...}`
for Unicode scalar values and refuse surrogate code points and `\xHH`. Byte escapes `'\x00'`
through `'\xff'` take exactly two lowercase hexadecimal digits." decisions.md:1220: "Forms decided
for later slices, like `0x2A`, `let mut` and `if`, get \"not supported in slice 0\" instead of a
syntax error." (`0x2A` there predates the lowercase rule of :1179; this semantics reads the
decided spelling `0x2a`.) TOKEN-BALLOT records the production gap for all four forms (R-0722).
Ruling: INDEPENDENT.

F6 `suffixTyping`. Independent: a suffixed literal (`1u8`) is a slice-2 token form, so a file
using one is unsupported (`DecimalLiteral@1`, required 2) at the parser stage. Existing: the
parser admits it with `required` 1, and surface preparation refuses it with
`Slice0Rules.ExpectedTypeLiteral@1`, a checker rule. decisions.md:1116: "**Unsupported at
`source.slice`** (complete derivation exists with least admitting grammar slice `required >
source.slice`, computed as the maximum across all selected rows and token forms including integer
radix): refuses as unsupported carrying whole-stream `required` and the earliest out-of-slice
witness in source order (tracked separately so a later increase in `required` preserves the
first witness: `Slice0Rules.AdmittedProduction@3` or `Slice0Rules.DecimalLiteral@1`)."
decisions.md:3168-3170: "Complementary suffix typing revises [OD31](#od31), [OD138](#od138) and
[Q6.2](#decided-2026-11-05-q6-2-fields): a suffix is required without an expected-type position
and refused with one; the struct example becomes `S { a: 200 }`." decisions.md:5083: "**My
pick:** a suffix only where nothing else gives the type, as Codex and agy say. Under this rule
`let x: u8 = 200u8;` is refused as redundant, and so is `x + 1u8`." decisions.md:1179: "Refuse
redundant type suffixes, including `255u8` where `u8` is expected." ROADMAP.md:432: "In the Lean
spec, refuse a suffix when the literal's position already has a resolved integer type." README
(docs/grammar/README.md:52): "Literal checks exercise both sides of the Slice 2 radix boundary,
including suffixed decimals."; :54: "The slice-2 type checker refuses a literal suffix whenever
the literal's position already has a resolved integer type." Ruling (review round 1):
UNDECIDED, the recorded stage text leaning existing: the suffix rule is stated as a type-checker
rule (:1179, ROADMAP:432, README:54), while :1116 counts token forms in `required`. The
consequence differs beyond the rule: on `abort(); return 1u8;` both refuse as unsupported but
the existing `required` is 1 and the independent one 2.

## Disagreements new in round 2

The malformed/unsupported split produced these rows (independent / existing, both routes):

| File body | Independent | Existing | Finding |
|---|---|---|---|
| `fn main(x: u8) -> u8 { return 1; }` | unsupported, required 5, @8 | `Parsed@1` @8 | F2 |
| `{ x }` | unsupported, required 3, @18 | `Parsed@1` @20 | F2 |
| `return -1;` | unsupported, required 2, @25 | `Parsed@1` @25 | F2 |
| `return 1 == 1;` | unsupported, required 3, @27 | `Parsed@1` @27 | F2 |
| `return a::b;` | unsupported, required 6, @26 | `Parsed@1` | F2 |
| `return ;` | unsupported, required 6, @25 | `Parsed@1` @25 | F2 (:1127 row) |
| `{ u8 }` | malformed @21 | `Parsed@1` @18 | F2 |
| a second `fn` | unsupported, required 5 | `Parsed@1` | F2 |
| `abort(); return 1u8;` | `AdmittedProduction@3`, required 2 | same rule, required 1 | F6 |
| `#[inline]` | unsupported, required 5, @0 | `Lexed@2` @0 | F4 |

No disagreement involves an exit status or a trap.
-/

namespace ConcreteChecks.IndependentSpec.Compare

open Concrete.Driver Concrete.Interfaces ConcreteSpec.StageInterface
open ConcreteSpec.Core (RuleId)
open ConcreteChecks.IndependentSpec (Slice0.Route Slice0.Outcome Slice0.Refusal)

/-- What the existing specification does with one file: the registered front end's refusal (rule
ID and primary start offset), or the source semantics' result on the decoded program. -/
inductive Existing where
  | exit (code : UInt8)
  | trap (pos : Nat)
  /-- A refusal: its rule ID, its primary start offset, and for an unsupported parse its
  `required` slice. -/
  | refused (rule : RuleId) (pos : Nat) (required : Option Nat)
  | other (message : String)
  deriving DecidableEq, Repr

def ofFailure (failure : Failure) : Existing :=
  let required := match failure with
    | .parse (.unsupported _ _ _ slice) => some slice.val
    | _ => none
  match failure.toRefusal .lcb with
  | .source cause =>
    .refused cause.rule cause.primary.startOffset required
  | refusal => .other refusal.render

/-- An exit value of the source semantics: a process exit status only if it is in `0..255`. -/
def ofValue (n : Int) : Existing :=
  if 0 ≤ n ∧ n < 256 then .exit (UInt8.ofNat n.toNat) else .other s!"exit value {n} out of range"

def passes := production (sourceProfile .lcb).val

/-- The source semantics on a decoded parse tree. -/
def ofParsed (ast : Parsed ((ConcreteSpec.StageGrammar.sliceGrammar slice0).value
    (ConcreteSpec.StageGrammar.sliceGrammar slice0).start)) : Existing :=
  match ast.tree with
  | .inl tree =>
    match Concrete.Elab.surfaceProgram tree with
    | none => .other "decoder refused an accepted tree"
    | some program =>
      match ConcreteSpec.Slice0Source.run program with
      | .ok n => ofValue n
      | .error (.trap _ span) => .trap span.start
      | .error (.stuck _) => .other "the source semantics is stuck"
  | .inr _ => .other "not a slice-0 tree"

/-- The source semantics on the decoded program (for files the front end accepts). -/
def evaluate (input : Source) : Existing :=
  match (registry passes).lexer.run input with
  | .error _ => .other "lexer refused an accepted file"
  | .ok stream =>
    match (registry passes).parser.run stream with
    | .error _ => .other "parser refused an accepted file"
    | .ok ast => ofParsed ast

def existing (route : Slice0.Route) (bytes : List UInt8) : Existing :=
  match Concrete.Stages.Input.load "main.con" ⟨bytes.toArray⟩ with
  | .error refusal => .other refusal.render
  | .ok input =>
    let src := input.stageSource
    match route with
    | .checked =>
      match front passes src with
      | .error failure => ofFailure failure
      | .ok _ => evaluate src
    | .unchecked =>
      match uncheckedCore passes src with
      | .error failure => ofFailure failure
      | .ok _ => evaluate src


/-! ## Agreement -/

/-- The decided rule ID each independent reason stands for (`Slice0.Refusal` docs). The
records give no rule ID for shadowing, unused bindings and literal range; the IDs used here are
the existing specification's, so those three rows compare locations and stages only. -/
def ruleId : Slice0.Refusal → RuleId
  | .lexed => ⟨``ConcreteSpec.Core.Slice0Rules.Lexed, 2⟩
  | .malformed => ⟨``ConcreteSpec.Core.Slice0Rules.Parsed, 1⟩
  | .unsupported _ => ⟨``ConcreteSpec.Core.Slice0Rules.AdmittedProduction, 3⟩
  | .unsupportedLiteral _ => ⟨``ConcreteSpec.Core.Slice0Rules.DecimalLiteral, 1⟩
  | .entryName => ⟨``ConcreteSpec.Core.Slice0Rules.EntryName, 1⟩
  | .reservedBinder => ⟨``ConcreteSpec.Core.Slice0Rules.UnreservedLocal, 2⟩
  | .shadowedBinder => ⟨``ConcreteSpec.Core.Slice0Rules.FreshLocal, 1⟩
  | .unbound => ⟨``ConcreteSpec.Core.Slice0Rules.LocalBound, 1⟩
  | .unreachable => ⟨``ConcreteSpec.Core.Slice0Rules.ReachableBody, 1⟩
  | .noReturn => ⟨``ConcreteSpec.Core.Slice0Rules.Returns, 1⟩
  | .unusedBinding => ⟨``ConcreteSpec.Core.Slice0Rules.LocalsUsed, 1⟩
  | .literalRange => ⟨``ConcreteSpec.Core.Slice0Rules.LiteralTyped, 1⟩
  | .additionFits => ⟨``ConcreteSpec.Core.Slice0Rules.AdditionFits, 1⟩

/-- The `required` slice an unsupported refusal carries [RP item 3]. -/
def required? : Slice0.Refusal → Option Nat
  | .unsupported k | .unsupportedLiteral k => some k
  | _ => none

/-- How the two sides relate on one file and route. -/
inductive Verdict where
  | same
  /-- Same rule, different primary offset (or trap site). -/
  | location
  /-- Same rule and offset, different `required` slice. -/
  | required
  /-- Different outcome or rule. -/
  | differ
  deriving DecidableEq, Repr

def verdict : Slice0.Outcome → Existing → Verdict
  | .exit a, .exit b => if a = b then .same else .differ
  | .trap a, .trap b => if a = b then .same else .location
  | .refused why a, .refused rule b req =>
    if ruleId why != rule then .differ
    else if a != b then .location
    else if required? why != req then .required
    else .same
  | _, _ => .differ

/-! ## Enumerators -/

/-- Every sequence of exactly `n` items from `alphabet`. -/
def sequences {α : Type} (alphabet : List α) : Nat → List (List α)
  | 0 => [[]]
  | n + 1 => (sequences alphabet n).flatMap fun s => alphabet.map (· :: s)

/-- Body token sequences of length at most `n` over a slice-0 alphabet, inside the entry
function's braces. -/
def tokenAlphabet : List String :=
  ["let", "return", "x", ":", "u8", "=", "1", "255", "+", ";", "(", ")", "}"]

def tokenPrograms (n : Nat) : List String :=
  (List.range (n + 1)).flatMap fun k => (sequences tokenAlphabet k).map fun toks =>
    "fn main() -> u8 { " ++ " ".intercalate toks ++ " }"

/-- Structured programs: well-formed bodies of up to `stmts` statements over a small set of
names and literals, so that the checker and the run are reached. -/
def atoms : List String := ["0", "1", "254", "255", "256", "x", "y"]

def exprs (compound : Bool) : List String :=
  atoms ++ (if compound then
    (atoms.flatMap fun a => atoms.map fun b => a ++ " + " ++ b) ++
    (atoms.flatMap fun a => ["(" ++ a ++ " + 1) + 255", a ++ " + (1 + 255)"])
    else [])

def statements (compound : Bool) : List String :=
  let es := exprs compound
  (es.map (s!"let x: u8 = {·};")) ++ (es.map (s!"let y: u8 = {·};")) ++
    (es.map (s!"return {·};"))

def structuredPrograms (stmts : Nat) (compound : Bool) : List String :=
  (List.range (stmts + 1)).flatMap fun k => (sequences (statements compound) k).map fun ss =>
    "fn main() -> u8 { " ++ " ".intercalate ss ++ " }"

/-- Header variants: entry names, reserved and released binders, layout and comments. -/
def headerPrograms : List String :=
  (["main", "f", "Main", "_", "u8", "abort", "byte_at", "vec_pop"].map fun n =>
      s!"fn {n}() -> u8 \{ return 1; }") ++
  (["Option", "abort", "main", "widen", "vec_pop", "alloc_array", "Vec", "math", "self", "as", "_",
    "_x", "x1", "if", "i8", "Copy", "Fs", "move", "struct", "type", "f64", "byte_at"].map fun n =>
      s!"fn main() -> u8 \{ let {n}: u8 = 1; return {n}; }") ++
  ["fn main() -> u8 {\n  return 1;\n}\n", "fn main() -> u8 {\r\n  return 1;\r\n}\r\n",
   "fn main() -> u8 { return 1; } // end", "// c\nfn main() -> u8 { return 1; }",
   "fn main() -> u8 { return 1; }//", "fn main() -> u8 { return 1; } /* c */",
   "fn main() -> u8 { return 1; }\r", "fn main() -> u8 {\treturn 1; }",
   "fn main() -> u8 { return 1 // c\n; }", "fn main() -> u8 { return 1; } // \t tab",
   "fn main() -> u8 { return 1; } // \u202e bidi", "fn main() -> u8 { return 1; } // é",
   "fn main() -> u8 { return 1; } // \u2028", "fn main() -> u8 { return 1; } // \x7f",
   "fn main() -> u8 { return 1; } // \x01", "fn main() -> u8 { return 1; } // \r x",
   "fn main() -> u8 { return 1; } é", "fn main () -> u8 { return 1; }",
   "fn main() -> u8 { return 1; } fn main() -> u8 { return 1; }", "", " ", "fn",
   "struct S {} fn main() -> u8 { return 1; }"]

/-- Integer and literal spellings in return position. -/
def literalPrograms : List String :=
  ["0", "00", "01", "007", "10", "255", "256", "1000", "99999999999999999999999", "0x2a", "0x2A",
   "0xff", "0x", "0x_1", "0b1", "0b2", "0o7", "0o8", "1_0", "1__0", "1_", "0_1", "1u8", "0u8",
   "1u9", "1U8", "200u8foo", "1i8", "0xffu8", "1abc", "1.5", "1e3", "'a'", "'\\n'", "'\\x41'",
   "'\\xff'", "'\\q'", "'ab'", "'", "\"s\"", "\"\\u{41}\"", "\"\\u{d800}\"", "\"\\x41\"", "\"a",
   "\"\t\"", "true", "x", "-1", "~1", "1 - 1", "1 * 1", "1 >> 1", "1 == 1", "#", "@", "$", "?",
   "`", "\\", "'outer", "1 .. 2", "a::b", "_"].map fun l => s!"fn main() -> u8 \{ return {l}; }"

/-- Every byte, alone, in a comment and in a token position. -/
def bytePrograms : List (List UInt8) :=
  (List.range 256).flatMap fun b =>
    let b := UInt8.ofNat b
    [Slice0.ascii "fn main() -> u8 { return 1; " ++ [b] ++ Slice0.ascii " }",
     Slice0.ascii "fn main() -> u8 { return 1; } //" ++ [b]]

/-- UTF-8 edge sequences inside a comment. -/
def utf8Programs : List (List UInt8) :=
  [[0xC2, 0x80], [0xC1, 0xBF], [0xE0, 0x9F, 0x80], [0xE0, 0xA0, 0x80], [0xED, 0xA0, 0x80],
   [0xED, 0x9F, 0xBF], [0xEF, 0xBB, 0xBF], [0xF0, 0x8F, 0x80, 0x80], [0xF0, 0x90, 0x80, 0x80],
   [0xF4, 0x8F, 0xBF, 0xBF], [0xF4, 0x90, 0x80, 0x80], [0xF5, 0x80, 0x80, 0x80], [0xE2, 0x82],
   [0x80], [0xFF], [0xE2, 0x80, 0xAE], [0xE2, 0x80, 0xA8], [0xC2, 0x85], [0xD8, 0x9C]].map
    fun seq => Slice0.ascii "fn main() -> u8 { return 1; } //" ++ seq


/-- Cross-stage and multi-cause cases, and the neighbors of the decided table rows. -/
def crossStagePrograms : List String :=
  ["fn f() -> u8 { return 1u8; }", "fn main() -> u8 { return missing + 1u8; }",
   "fn main() -> u8 { let x: u8 = 1u8; return 0; }", "fn main() -> u8 { let x: u8 == 1; return x; }",
   "fn main() -> u8 { let x::u8 = 1; return x; }", "fn main() -> u8 { return 1_0 + @; }",
   "fn main() -> u8 { return 1 & @; }", "fn main() -> u8 { return 1 => 1; }",
   "fn main(x: u8) -> u8 { return 1; }", "fn main() -> u8 { return ; }",
   "fn main() -> u8 { let Option {} = 1; return 0; }", "fn main() -> u8 { let Option {} = 1",
   "fn main() -> u8 { let Option {} = 1 }", "let Option {} = 1",
   "fn main() -> u8 { let x: u8 = 1; let y: u8 = 2; return 0; }",
   "fn main() -> u8 { let x: u8 = 1; return 1 + 255; }", "fn main() -> u8 { return 0x2a + 1u8; }",
   "fn main() -> u8 { let _: u8 = 0x2a; return 0; }", "fn main() -> u8 { return 0x2a; let x {} = 1; }",
   "fn main() -> u8 { let x: Vec<Vec<u8>> = 1; return 0; }", "fn main() -> u8 { return 1 >> 1; }",
   "#[inline] fn main() -> u8 { return 1; }", "fn main() -> u8 { return u8; }",
   "fn main() -> u8 { let x: u8 = 300; let y: u8 = x; return 1; }",
   "fn main() -> u8 { return 1; } fn g() -> u8 { return 1; }",
   "fn main() -> u8 { abort(); return 1u8; }", "fn main() -> u8 { let x: u8 = 1; return 0; return 1u8; }",
   "fn main() -> u8 { let x: u8 = 1; return x == 1 }", "fn main() -> u8 { let a::b: u8 = 1; return 0; }"]

/-! ## The equivalence statement -/

/-- The equivalence the two semantics should satisfy: on every file and route, both accept
with the same exit status, both trap at the same `+`, or both refuse with the same decided rule
at the same primary offset (and, for an unsupported file, the same `required` slice). It is not
proved; it is false, and `explain` below names every disagreement the corpora produce. -/
def Equivalent : Prop :=
  ∀ (route : Slice0.Route) (bytes : List UInt8),
    verdict (Slice0.run route bytes) (existing route bytes) = .same

/-- The weaker statement the enumeration supports with no exception: the two sides agree on
which files are accepted and on the outcome of every accepted file (exit status or trap site). -/
def AcceptedEquivalent : Prop :=
  ∀ (route : Slice0.Route) (bytes : List UInt8),
    (∀ v, Slice0.run route bytes = .exit v ↔ existing route bytes = .exit v) ∧
    (∀ p, Slice0.run route bytes = .trap p ↔ existing route bytes = .trap p)

/-! ## Explaining a disagreement

Each finding is an alternative reading of the records: the existing specification's choice
where the independent semantics chose otherwise. A disagreement is explained by a set of
findings when the independent semantics, re-run under exactly those readings, reproduces the
existing outcome: the same rule at the same offset. The smallest such set is reported, so a
file that needs two readings reports both (multi-cause), and one no set explains is
`unexplained`. Lexical location and lexical forms are not re-run; they are recognized
positively from the independent tokens (`lexicalCause`). -/

/-- The findings (module docs, Findings). -/
inductive FindingClass where
  /-- F1: unused binding at `return` after every statement is judged. -/
  | unusedAtDischarge
  /-- F2: "any slice" is the existing 78-production early grammar, not the table. -/
  | earlyGrammar
  /-- F3: a lexical refusal at the offending byte, not at the token or sequence start. -/
  | lexicalLocation
  /-- F4: later-slice punctuation is lexed only where it splits into slice-0 spellings. -/
  | laterPunctuation
  /-- F5: decided later literal forms are lexical errors. -/
  | laterLiteral
  /-- F6: a suffix is a typing matter (`ExpectedTypeLiteral@1`), not a later token form. -/
  | suffixTyping
  deriving DecidableEq, Repr

/-- The existing specification's 78-production early recognition grammar, as one grammar. -/
def earlyGrammar : Slice0.Grammar :=
  Slice0.compile (ConcreteSpec.GrammarData.productionIds.map fun id =>
    let (lhs, rhs) := id.render
    ⟨"@" ++ lhs, rhs.map fun w => if w.startsWith "@" then .n w else .t w⟩)

/-- Its terminals: every keyword is its own spelling. -/
def earlyTerminal : Slice0.Tok → String
  | .word w => Slice0.nameString w
  | t => Slice0.terminal t

/-- The punctuation spellings the existing lexer recognizes. -/
def existingPunctuation : List String := ConcreteSpec.Surface0.punctuation.map (·.1)

/-- F4's reading: a punctuation token the existing lexer does not recognize splits into its
characters when each is a spelling it recognizes (`==` into `=` `=`), else `none`. -/
def splitPunctuation (toks : List Slice0.Token) : Option (List Slice0.Token) :=
  toks.foldr (fun t acc => acc.bind fun rest =>
    match t.tok with
    | .punct q =>
      if existingPunctuation.contains (Slice0.nameString q) then some (t :: rest)
      else if q.all fun c => existingPunctuation.contains (Slice0.nameString [c]) then
        some ((q.zipIdx.map fun (c, i) => ⟨.punct [c], t.pos + i⟩) ++ rest)
      else none
    | _ => some (t :: rest)) (some [])

/-- The byte run of identifier characters at `pos` (an integer token's lexeme). -/
def lexemeAt (bytes : List UInt8) (pos : Nat) : List Nat :=
  ((bytes.drop pos).map UInt8.toNat).takeWhile Slice0.identCont

/-- A decimal integer whose only later feature is a suffix (`1u8`). -/
def suffixOnly (bytes : List UInt8) (pos : Nat) : Bool :=
  let (ds, suffix) := (lexemeAt bytes pos).span Slice0.isDigit
  !ds.isEmpty && !suffix.isEmpty && Slice0.suffixes.contains suffix
    && !(ds.length > 1 && ds.head? == some 0x30)

/-- F6's reading, at the syntax stage: a suffix-only integer is a plain token. -/
def plainSuffixes (bytes : List UInt8) (toks : List Slice0.Token) : List Slice0.Token :=
  toks.map fun t => match t.tok with
    | .integer v false => if suffixOnly bytes t.pos then ⟨.integer v true, t.pos⟩ else t
    | _ => t

/-- The literals of an expression, in source order. -/
def literalsOf : Slice0.Expr → List Nat
  | .lit _ pos => [pos]
  | .read _ _ => []
  | .add l r _ => literalsOf l ++ literalsOf r

/-- F6's reading, at surface preparation: after the entry name, the earliest of the independent
preparation refusal and a suffixed literal (every slice-0 literal has an expected type, so a
suffix is redundant: `ExpectedTypeLiteral@1`) [RP item 4: earliest primary occurrence]. -/
def prepareSuffixed (bytes : List UInt8) (prog : Slice0.Program) : Option (RuleId × Nat) :=
  let suffixed := (prog.body.flatMap fun s => literalsOf s.rhs).find? (suffixOnly bytes)
  let typed : RuleId := ⟨``ConcreteSpec.Core.Slice0Rules.ExpectedTypeLiteral, 1⟩
  match Slice0.prepare prog, suffixed with
  | some (.entryName, pos), _ => some (ruleId .entryName, pos)
  | some (why, a), some b => if b < a then some (typed, b) else some (ruleId why, a)
  | none, some b => some (typed, b)
  | m, none => m.map fun (why, pos) => (ruleId why, pos)

/-- Core checking without the unused-binding rule: literal range and (checked) addition,
statements left to right. -/
def judgeBody (route : Slice0.Route) : List (Slice0.Name × Nat) → List Slice0.Stmt →
    Option (Slice0.Refusal × Nat)
  | _, [] => none
  | env, s :: rest =>
    match Slice0.checkExpr route env s.rhs with
    | .error r => some r
    | .ok v =>
      match s with
      | .bind n _ _ _ => judgeBody route ((n, v) :: env) rest
      | .ret _ _ => judgeBody route env rest

/-- F1's reading: every statement is judged first; then a binding no later statement reads is
refused at the `return` (terminator discharge, [RP item 4]). -/
def coreDischarge (route : Slice0.Route) (prog : Slice0.Program) : Option (Slice0.Refusal × Nat) :=
  match judgeBody route [] prog.body with
  | some r => some r
  | none =>
    let rec unused : List Slice0.Stmt → Bool
      | [] => false
      | .bind n _ _ _ :: rest => !(rest.any fun t => t.rhs.reads n) || unused rest
      | .ret _ _ :: rest => unused rest
    if unused prog.body then
      (prog.body.find? fun | .ret _ _ => true | _ => false).map fun s => (.unusedBinding, s.start)
    else none

/-- A set of readings. -/
structure Reading where
  discharge : Bool
  early : Bool
  split : Bool
  suffix : Bool
  deriving DecidableEq, Repr

def Reading.classes (rd : Reading) : List FindingClass :=
  (if rd.discharge then [.unusedAtDischarge] else []) ++ (if rd.early then [.earlyGrammar] else []) ++
    (if rd.split then [.laterPunctuation] else []) ++ (if rd.suffix then [.suffixTyping] else [])

/-- Every nonempty set of readings, smallest first. -/
def readings : List Reading :=
  let all := (List.range 16).map fun i =>
    (⟨i % 2 == 1, i / 2 % 2 == 1, i / 4 % 2 == 1, i / 8 % 2 == 1⟩ : Reading)
  (all.filter (·.classes.length > 0)).mergeSort fun a b => a.classes.length ≤ b.classes.length

/-- The independent semantics under readings `rd`, in the existing specification's terms, or
`none` if the readings do not apply (a lexical refusal, an unsplittable punctuation token). -/
def reread (rd : Reading) (route : Slice0.Route) (bytes : List UInt8) : Option Existing := do
  let scalars ← (Slice0.decode 0 bytes).toOption
  let toks ← (Slice0.lex scalars).toOption
  let toks ← if rd.split then splitPunctuation toks else some toks
  let toks := if rd.suffix then plainSuffixes bytes toks else toks
  let stage := if rd.early then Slice0.syntaxStageWith #[earlyGrammar] earlyTerminal
    else Slice0.syntaxStage
  -- F2's reading changes which files derive and where a malformed one stops, not the least
  -- admitting slice: one shared grammar has none, so an unsupported file keeps the `required`
  -- the table gives (not compared if the table finds the file malformed).
  let own := match Slice0.syntaxStage bytes.length toks with
    | .error (why, _) => required? why
    | .ok _ => none
  let refusal (why : Slice0.Refusal) (pos : Nat) : Existing :=
    .refused (ruleId why) pos
      (if rd.early then (required? why).bind fun _ => own else required? why)
  match stage bytes.length toks with
  | .error (why, pos) => some (refusal why pos)
  | .ok prog =>
    let prepared := if rd.suffix then prepareSuffixed bytes prog
      else (Slice0.prepare prog).map fun (why, pos) => (ruleId why, pos)
    match prepared with
    | some (rule, pos) => some (.refused rule pos none)
    | none =>
      match (if rd.discharge then coreDischarge route prog else Slice0.core route prog) with
      | some (why, pos) => some (refusal why pos)
      | none =>
        match Slice0.evalBody [] prog.body with
        | .exit v => some (.exit v)
        | .trap pos => some (.trap pos)
        | .refused why pos => some (refusal why pos)

/-- Whether a reread outcome reproduces the existing one (`required` compared when both have
one). -/
def reproduces : Existing → Existing → Bool
  | .refused r a req, .refused r' b req' => r == r' && a == b && (req.isNone || req == req')
  | x, y => x == y

/-- The tokens the independent lexer produces before its first refusal (all of them if none). -/
def tokensBefore (bytes : List UInt8) : List Slice0.Token :=
  let upTo (n : Nat) : List Slice0.Token :=
    match Slice0.decode 0 (bytes.take n) with
    | .ok s => (Slice0.lex s).toOption.getD []
    | .error _ => []
  match Slice0.decode 0 bytes with
  | .error p => upTo p
  | .ok s =>
    match Slice0.lex s with
    | .ok toks => toks
    | .error p => upTo p

/-- The end of the run of non-space bytes at `pos`, excluding `;`, `(`, `)`, `{`, `}`. -/
def runEnd (bytes : List UInt8) (pos : Nat) : Nat :=
  pos + ((bytes.drop pos).takeWhile fun b =>
    !(b == 0x20 || b == 0x09 || b == 0x0A || b == 0x0D || b == 0x3B || b == 0x28 || b == 0x29
      || b == 0x7B || b == 0x7D)).length

/-- The furthest offset a refused token starting at `pos` can reach: a string runs to the end of
the file, a byte literal or label to its longest form (`'\xhh'`, six bytes) or its run, a UTF-8
sequence to four bytes, anything else to its run (`runEnd`). -/
def tokenExtent (bytes : List UInt8) (pos : Nat) : Nat :=
  match bytes[pos]? with
  | some 0x22 => bytes.length
  | some 0x27 => max (runEnd bytes (pos + 1)) (pos + 6)
  | some b => if b ≥ 0x80 then min bytes.length (pos + 4) else runEnd bytes pos
  | none => pos

/-- A lexical refusal of the existing side at `q`, explained positively: the first independent
token the existing lexer cannot read (a later punctuation spelling, F4; a later literal form,
F5) contains `q`; or, both sides refusing lexically, `q` lies after the independent offset `p`
within the extent of the refused token that starts there (F3). -/
def lexicalCause (bytes : List UInt8) (mine : Slice0.Outcome) (q : Nat) : List FindingClass :=
  let toks := tokensBefore bytes
  let ends := (toks.drop 1).map (·.pos) ++ [match mine with
    | .refused .lexed p => p
    | _ => bytes.length]
  let unreadable (t : Slice0.Token) : Option FindingClass :=
    match t.tok with
    | .punct q =>
      if existingPunctuation.contains (Slice0.nameString q) then none else some .laterPunctuation
    | .integer _ false => if suffixOnly bytes t.pos then none else some .laterLiteral
    | .byte | .string => some .laterLiteral
    | _ => none
  match (toks.zip ends).find? (fun (t, _) => (unreadable t).isSome) with
  | some (t, stop) =>
    if t.pos ≤ q && q < max stop (t.pos + 1) then (unreadable t).toList else []
  | none =>
    match mine with
    | .refused .lexed p => if p < q && q ≤ tokenExtent bytes p then [.lexicalLocation] else []
    | _ => []

/-- The smallest set of findings explaining one disagreement; `[]` if none does. -/
def explain (bytes : List UInt8) (route : Slice0.Route) (mine : Slice0.Outcome) (theirs : Existing) :
    List FindingClass :=
  match theirs with
  | .refused r q _ =>
    if r == ruleId .lexed then lexicalCause bytes mine q
    else ((readings.find? fun rd => (reread rd route bytes).any (reproduces · theirs)).map
      Reading.classes).getD []
  | _ => ((readings.find? fun rd => (reread rd route bytes).any (reproduces · theirs)).map
      Reading.classes).getD []

/-- Each disagreement of one file, on both routes, with its explanation. -/
def explained (bytes : List UInt8) : List (List FindingClass) :=
  [Slice0.Route.checked, .unchecked].filterMap fun route =>
    let mine := Slice0.run route bytes
    let theirs := existing route bytes
    match verdict mine theirs with
    | .same => none
    | _ => some (explain bytes route mine theirs)

/-- The corpus run on every build (`#guard` below); `fullCorpus` is the larger bound reported
in the module docs. -/
def buildCorpus : List (List UInt8) :=
  (tokenPrograms 3 ++ structuredPrograms 2 false ++ structuredPrograms 1 true ++ headerPrograms ++
    literalPrograms ++ crossStagePrograms).map (·.toUTF8.data.toList) ++ bytePrograms ++
    utf8Programs

def fullCorpus : List (List UInt8) :=
  (tokenPrograms 4 ++ structuredPrograms 2 true ++ structuredPrograms 3 false ++ headerPrograms ++
    literalPrograms ++ crossStagePrograms).map (·.toUTF8.data.toList) ++ bytePrograms ++
    utf8Programs

/-- Count each explanation (`[]`: unexplained), in order of first occurrence. -/
def tally (corpus : List (List UInt8)) : List (List FindingClass × Nat) :=
  (corpus.flatMap explained).foldl (fun acc e =>
    if acc.any (·.1 == e) then acc.map fun (k, n) => (k, if k == e then n + 1 else n)
    else acc ++ [(e, 1)]) []

/-- Accepted files: exit and trap agreement over a corpus (the `AcceptedEquivalent` instances). -/
def acceptedAgree (corpus : List (List UInt8)) : Bool :=
  corpus.all fun bytes => [Slice0.Route.checked, .unchecked].all fun route =>
    match Slice0.run route bytes, existing route bytes with
    | .exit a, .exit b => a == b
    | .trap a, .trap b => a == b
    | .exit _, _ | .trap _, _ => false
    | _, .exit _ | _, .trap _ => false
    | _, _ => true

/-- The slice-0 section of the table and the hand-written slice-0 parser `Slice0.parse` agree
on a corpus: the same files derive, and a refused one stops at the same offset. -/
def sliceZeroAgrees (corpus : List (List UInt8)) : Bool :=
  corpus.all fun bytes =>
    match Slice0.decode 0 bytes with
    | .error _ => true
    | .ok s =>
      match Slice0.lex s with
      | .error _ => true
      | .ok toks =>
        let subs := Slice0.subsWith Slice0.terminal toks
        match Slice0.parse bytes.length toks, Slice0.recognize Slice0.grammars[0]! subs with
        | .ok _, .derives => true
        | .error p, .stops j => p == (subs[j]?.map (·.pos)).getD bytes.length
        | _, _ => false

/-! ## Checks on every build -/

#guard buildCorpus.length == 3730
#guard acceptedAgree buildCorpus
#guard sliceZeroAgrees buildCorpus
/- Every disagreement explained, by class (file × route); an unexplained one would appear as
`([], n)` and fail the check. -/
#guard tally buildCorpus == [([.earlyGrammar], 1804), ([.unusedAtDischarge], 84),
  ([.lexicalLocation], 264), ([.laterLiteral], 10), ([.suffixTyping], 16),
  ([.laterPunctuation], 46)]

end ConcreteChecks.IndependentSpec.Compare
