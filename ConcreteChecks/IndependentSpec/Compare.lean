import ConcreteChecks.IndependentSpec.Slice0
import Concrete.Driver.Registry
import ConcreteSpec.Spec.Slice0SourceSemantics
import ConcreteSpec.Spec.GrammarData
import Std.Data.HashSet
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
  (`decode_agrees`, all byte lists); the evaluators have the same raw outcome on every existing
  source program whose independent translation the independent surface preparation and Core
  checking accept (`run_agree`; those two premises are not derived from the registered front
  end's admission); whole files agree on both routes on a bounded fragment of 139 distinct files
  (`fragment_agrees`, by kernel evaluation of the existing sparse parser).
* `Equivalent` (same outcome, same rule, same offset, on every file and route) is false. Every
  disagreement in the corpora is explained in stage order, checked once for every finding
  (`explain`): the lexical findings' reading (`lexicalReading`) first predicts how the existing
  lexer ends the file, from the independent tokens and refusal under the existing lexical rules.
  An existing lexical refusal is explained only by the finding that predicts it at its exact
  offset, and only when it carries no `required`. Any other existing outcome is explained only
  when the existing lexer reads the whole file, by the smallest sets of findings whose
  counterfactual reading (`Reading`) reproduces the outcome exactly (rule, offset and `required`
  all equal). When two smallest sets both reproduce it, both are reported. A disagreement no set
  reproduces is unexplained and fails the build (`#guard` below).
  There is no catch-all class. Outside the corpora, a file whose first existing lexical stop is
  an integer of more than 1,024 digits is a disagreement no finding explains: the existing side
  refuses it with `WithinLimit@1`, and the independent semantics has no resource limit
  (Slice0.lean interpretation 4; controls `overLimit`, `overLimitSuffix`, `overLimitEqual`). A
  file with an earlier lexical stop (`zeroOverLimit`: a leading zero) is refused there.
* `AcceptedEquivalent` (same accepted files, same exit status, same trap site) beyond the proved
  parts is tested, not proved: `acceptedAgree` holds on the build corpus (`buildCorpus`: 3,731
  entries, 3,699 distinct byte strings, both routes, `#guard` on every build; 156 checked exits,
  156 unchecked exits, 14 unchecked traps) and on the full corpus (`fullCorpus`: 85,653
  entries, 85,179 distinct byte strings, both routes; 324 checked exits,
  324 unchecked exits, 526 unchecked traps; run with `#eval` on the round-4
  sources, 24 minutes, not on every build). `sliceZeroAgrees` holds on both corpora.
* Counts (entry × route), build corpus: F2 1,768, F1 84, F3 264, F5 10, F6 16, F4 48, F2 or F4
  (both reproduce) 6, unexplained 0. Full corpus: F2 21,288, F1 4,084, F3 264, F5 10, F6 16, F4
  48, F2 or F4 6, unexplained 0. No disagreement needs more than one finding.

## Findings

Each finding states both sides, the records with full quotes, and the ruling. Line numbers are
those of `docs/decisions.md` at this revision.

F1 `unusedAtDischarge`. Independent: an unused `let` is refused at its binder, before later
statements are judged (INTERPRETATION 2). Existing: `Slice0Rules.LocalsUsed@1` at the `return`,
after every initializer is judged. decisions.md:1228: "**Decided rule:** **stage order, first
violation in source order within a stage.** Each file reports the refusal of the first stage
that fails, in the order lexer, then parser, then checker. Within that stage, the earliest
primary occurrence wins." decisions.md:1240: "Core checking inspects declarations in source
order, statements left-to-right, then terminator discharge." decisions.md:6123 (OD62) gives the
rule, "Every bound name used or `_`", but no rule ID or primary location. Ruling: UNDECIDED,
awaiting the owner. :1228 favours the binder (the earliest primary occurrence); :1240 places the
use check at terminator discharge, which favours the `return`. The records should name the rule
and its primary location.

F2 `earlyGrammar`. Independent: "any slice" is the grammar of slices 0-11 (`Grammar.text`:
sections 0 and 1 from the approved grammars, sections 2-11 from the decided-form draft); a file
no section derives is malformed, at the furthest token any section reaches. Existing: the
early recognition catalog (`ConcreteSpec.GrammarData.productionIds`, 78 productions dated by
first slice), which derives fewer files and stops elsewhere (`fn main() -> u8 { x }`:
independent unsupported, required 3, at `x`; existing `Parsed@1` at `}`). decisions.md:1237:
"**Malformed** (no complete derivation in any slice): refuses with `Slice0Rules.Parsed@1` at the
first unexpected token, trailing token, or zero-width physical EOF (computed from the entry file
after trailing trivia). Never classified as unsupported". The records do not say whether "any
slice" means the decided grammar drafts or the grammar the compiler implements. Ruling: UNDECIDED.
Since round 3 the table follows the decided freeze row decisions.md:1249 (`return ; }` →
`Parsed@1` at `;`), so that file is no longer a disagreement.

F3 `lexicalLocation`. Independent: a lexical refusal starts at the refused unit (the UTF-8 sequence
or the lexeme). Existing: at the first offending byte inside it, or at the position of a missing
part (`007` at the second `0`, `0x;` at `;` where a digit is missing, an invalid sequence at its
bad continuation byte, a cut sequence at the end of the file; the rules, per unit, are
`utf8Stop`, `integerStop`, `stringStop` and `quoteStop`). decisions.md:1235 (lexer): "Token
recognition then stops at the first unrecognized character, forbidden raw scalar in a literal or
comment, invalid escape, malformed integer, or unterminated literal"; the lexer approval at
decisions.md:3286-3287: "malformed adjacent text refused as one token". Ruling: UNDECIDED, awaiting
the owner. The records fix neither offset; the table's lexical rows are single-byte characters.

F4 `laterPunctuation`. Independent: every punctuation spelling in the ballot lexes, so a
spelling of a later slice (`&`, `,`, `<`, `>>`, `#[`, ...) is refused as unsupported at the
parser stage. Existing: those are unrecognized characters (`Slice0Rules.Lexed@2`), unless they
split into slice-0 spellings (`==` as `=` `=`), refused at the first character the longest match
over the slice-0 spellings cannot read (`existingSplit`: `=>` at `>`). decisions.md:2935-2937
(owner, 2026-11-06): "A form the language decides but the current slice does not yet support
gets its own refusal, \"not supported in this slice\", distinct from a refusal of an invalid
program, so the two are never confused." decisions.md:1302: "After the lock, later slices add
productions and never token classes." Ruling: INDEPENDENT. A decided later form is refused as
unsupported, not as invalid.

F5 `laterLiteral`. Independent: `1_0`, `'\x41'`, `'\xff'` and `"\u{41}"` are decided forms of
later slices, refused as unsupported (`DecimalLiteral@1` for the integer, `AdmittedProduction@3`
for the others). Existing: `Slice0Rules.Lexed@2`, at the `_` (`1_0` at 26, read as a suffix that
is not an integer suffix) or at the escape letter (`'\x41'` and `"\u{41}"` at 27). (`0x2a` is
not in this finding: both sides refuse it with `DecimalLiteral@1` at the literal, `required` 2.)
decisions.md:2935-2937 as in F4. decisions.md:1301: "Allow `_` between digits. Refuse it
immediately after a radix prefix. All hexadecimal digits are lowercase. Refuse redundant type
suffixes, including `255u8` where `u8` is expected. UTF-8 strings admit `\u{...}` for Unicode
scalar values and refuse surrogate code points and `\xHH`. Byte escapes `'\x00'` through
`'\xff'` take exactly two lowercase hexadecimal digits." decisions.md:1342: "Forms decided for
later slices, like `0x2A`, `let mut` and `if`, get \"not supported in slice 0\" instead of a
syntax error." (`0x2A` there predates the lowercase rule
of :1301; this semantics reads the decided spelling `0x2a`.) TOKEN-BALLOT records the production
gap for these forms (R-0722). Ruling: INDEPENDENT.

F6 `suffixTyping`. Independent: a suffixed literal (`1u8`) is a slice-2 token form, so a file
using one is unsupported (`DecimalLiteral@1`, required 2) at the parser stage. Existing: a
suffixed decimal is a token form the parser admits without raising `required` (its token
requirement is 0), and surface preparation refuses it with `Slice0Rules.ExpectedTypeLiteral@1`,
a checker rule (`return 1u8;`: `ExpectedTypeLiteral@1` at 25). decisions.md:1238:
"**Unsupported at `source.slice`** (complete derivation exists with least admitting grammar slice
`required > source.slice`, computed as the maximum across all selected rows and token forms
including integer radix): refuses as unsupported carrying whole-stream `required` and the
earliest out-of-slice witness in source order (tracked separately so a later increase in
`required` preserves the first witness: `Slice0Rules.AdmittedProduction@3` or
`Slice0Rules.DecimalLiteral@1`)." decisions.md:3291-3293: "Complementary suffix typing revises
[OD31](#od31), [OD138](#od138) and [Q6.2](#decided-2026-11-05-q6-2-fields): a suffix is
required without an expected-type position and refused with one; the struct example becomes
`S { a: 200 }`." decisions.md:5206: "**My pick:** a suffix only where nothing else gives the
type, as Codex and agy say. Under this rule `let x: u8 = 200u8;` is refused as redundant, and so
is `x + 1u8`." decisions.md:1301: "Refuse redundant type suffixes, including `255u8` where `u8`
is expected." ROADMAP.md:434: "In the Lean spec, refuse a suffix when the literal's position
already has a resolved integer type." `docs/grammar/README.md:52`: "Literal checks exercise both
sides of the Slice 2 radix boundary, including suffixed decimals."; :54: "The slice-2 type
checker refuses a literal suffix whenever the literal's position already has a resolved integer
type." Ruling: UNDECIDED, awaiting the owner; the recorded stage text leans existing: the
suffix rule is stated as a type-checker rule (:1301, ROADMAP:434, README:54), while :1238 counts
token forms in `required`. The consequence differs beyond the rule: on `abort(); return 1u8;`
both refuse with `AdmittedProduction@3` at `abort`, the existing `required` 1 (from the slice-1
`abort();` statement; the suffix adds nothing) and the independent one 2 (the suffix).

## Disagreements by example (checked route; the unchecked route gives the same)

| File body | Independent | Existing | Finding |
|---|---|---|---|
| `fn main(x: u8) -> u8 { return 1; }` | unsupported, required 5, @8 | `Parsed@1` @8 | F2 |
| `{ x }` | unsupported, required 3, @18 | `Parsed@1` @20 | F2 |
| `return -1;` | unsupported, required 2, @25 | `Parsed@1` @25 | F2 |
| `return 1 == 1;` | unsupported, required 3, @27 | `Parsed@1` @27 | F2 or F4 |
| `return a::b;` | unsupported, required 6, @26 | `Parsed@1` @26 | F2 or F4 |
| `{ u8 }` | malformed @21 | `Parsed@1` @18 | F2 |
| a second `fn` | unsupported, required 5, @30 | `Parsed@1` @30 | F2 |
| `abort(); return 1u8;` | `AdmittedProduction@3`, required 2, @18 | same rule and offset, required 1 | F6 |
| `return 1u8;` | `DecimalLiteral@1`, required 2, @25 | `ExpectedTypeLiteral@1` @25 | F6 |
| `#[inline]` | unsupported, required 5, @0 | `Lexed@2` @0 | F4 |
| `return 1_0;` | `DecimalLiteral@1`, required 2, @25 | `Lexed@2` @26 | F5 |
| `return "\u{41}";` | unsupported, required 11, @25 | `Lexed@2` @27 | F5 |

Round 3 brought `return ; }`, `let x: bool = 1;` (required 3) and `let x: char = 1;` (required 11)
into agreement with the existing side.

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
    r"fn main() -> u8 { " ++ " ".intercalate toks ++ " }"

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
    r"fn main() -> u8 { " ++ " ".intercalate ss ++ " }"

/-- Header variants: entry names, reserved and released binders, layout and comments. -/
def headerPrograms : List String :=
  (["main", "f", "Main", "_", "u8", "abort", "byte_at", "vec_pop"].map fun n =>
      s!"fn {n}() -> u8 \{ return 1; }") ++
  (["Option", "abort", "main", "widen", "vec_pop", "alloc_array", "Vec", "math", "self", "as", "_",
    "_x", "x1", "if", "i8", "Copy", "Fs", "move", "struct", "type", "f64", "byte_at"].map fun n =>
      s!"fn main() -> u8 \{ let {n}: u8 = 1; return {n}; }") ++
  [s!"fn main() -> u8 \{\n  return 1;\n}\n", s!"fn main() -> u8 \{\r\n  return 1;\r\n}\r\n",
   r"fn main() -> u8 { return 1; } // end", s!"// c\nfn main() -> u8 \{ return 1; }",
   r"fn main() -> u8 { return 1; }//", r"fn main() -> u8 { return 1; } /* c */",
   s!"fn main() -> u8 \{ return 1; }\r", s!"fn main() -> u8 \{\treturn 1; }",
   s!"fn main() -> u8 \{ return 1 // c\n; }", s!"fn main() -> u8 \{ return 1; } // \t tab",
   s!"fn main() -> u8 \{ return 1; } // \u202e bidi", r"fn main() -> u8 { return 1; } // é",
   s!"fn main() -> u8 \{ return 1; } // \u2028", s!"fn main() -> u8 \{ return 1; } // \x7f",
   s!"fn main() -> u8 \{ return 1; } // \x01", s!"fn main() -> u8 \{ return 1; } // \r x",
   r"fn main() -> u8 { return 1; } é", r"fn main () -> u8 { return 1; }",
   r"fn main() -> u8 { return 1; } fn main() -> u8 { return 1; }", "", " ", "fn",
   r"struct S {} fn main() -> u8 { return 1; }"]

/-- Integer and literal spellings in return position. -/
def literalPrograms : List String :=
  ["0", "00", "01", "007", "10", "255", "256", "1000", "99999999999999999999999", "0x2a", "0x2A",
   "0xff", "0x", "0x_1", "0b1", "0b2", "0o7", "0o8", "1_0", "1__0", "1_", "0_1", "1u8", "0u8",
   "1u9", "1U8", "200u8foo", "1i8", "0xffu8", "1abc", "1.5", "1e3", "'a'", "'\\n'", "'\\x41'",
   "'\\xff'", "'\\q'", "'ab'", "'", "\"s\"", s!"\"\\u\{41}\"", s!"\"\\u\{d800}\"", "\"\\x41\"", "\"a",
   "\"\t\"", "true", "x", "-1", "~1", "1 - 1", "1 * 1", "1 >> 1", "1 == 1", "#", "@", "$", "?",
   "`", "\\", "'outer", "1 .. 2", "a::b", "_"].map fun l => s!"fn main() -> u8 \{ return {l}; }"

/-- Every byte, alone, in a comment and in a token position. -/
def bytePrograms : List (List UInt8) :=
  (List.range 256).flatMap fun b =>
    let b := UInt8.ofNat b
    [Slice0.ascii r"fn main() -> u8 { return 1; " ++ [b] ++ Slice0.ascii " }",
     Slice0.ascii r"fn main() -> u8 { return 1; } //" ++ [b]]

/-- UTF-8 edge sequences inside a comment. -/
def utf8Programs : List (List UInt8) :=
  [[0xC2, 0x80], [0xC1, 0xBF], [0xE0, 0x9F, 0x80], [0xE0, 0xA0, 0x80], [0xED, 0xA0, 0x80],
   [0xED, 0x9F, 0xBF], [0xEF, 0xBB, 0xBF], [0xF0, 0x8F, 0x80, 0x80], [0xF0, 0x90, 0x80, 0x80],
   [0xF4, 0x8F, 0xBF, 0xBF], [0xF4, 0x90, 0x80, 0x80], [0xF5, 0x80, 0x80, 0x80], [0xE2, 0x82],
   [0x80], [0xFF], [0xE2, 0x80, 0xAE], [0xE2, 0x80, 0xA8], [0xC2, 0x85], [0xD8, 0x9C]].map
    fun seq => Slice0.ascii r"fn main() -> u8 { return 1; } //" ++ seq


/-- Cross-stage and multi-cause cases, and the neighbors of the decided table rows. -/
def crossStagePrograms : List String :=
  [r"fn f() -> u8 { return 1u8; }", r"fn main() -> u8 { return missing + 1u8; }",
   r"fn main() -> u8 { let x: u8 = 1u8; return 0; }", r"fn main() -> u8 { let x: u8 == 1; return x; }",
   r"fn main() -> u8 { let x::u8 = 1; return x; }", r"fn main() -> u8 { return 1_0 + @; }",
   r"fn main() -> u8 { return 1 & @; }", r"fn main() -> u8 { return 1 => 1; }",
   r"fn main(x: u8) -> u8 { return 1; }", r"fn main() -> u8 { return ; }",
   r"fn main() -> u8 { let Option {} = 1; return 0; }", r"fn main() -> u8 { let Option {} = 1",
   r"fn main() -> u8 { let Option {} = 1 }", r"let Option {} = 1",
   r"fn main() -> u8 { let x: u8 = 1; let y: u8 = 2; return 0; }",
   r"fn main() -> u8 { let x: u8 = 1; return 1 + 255; }", r"fn main() -> u8 { return 0x2a + 1u8; }",
   r"fn main() -> u8 { let _: u8 = 0x2a; return 0; }", r"fn main() -> u8 { return 0x2a; let x {} = 1; }",
   r"fn main() -> u8 { let x: Vec<Vec<u8>> = 1; return 0; }", r"fn main() -> u8 { return 1 >> 1; }",
   r"#[inline] fn main() -> u8 { return 1; }", r"fn main() -> u8 { return u8; }",
   r"fn main() -> u8 { let x: u8 = 300; let y: u8 = x; return 1; }",
   r"fn main() -> u8 { return 1; } fn g() -> u8 { return 1; }",
   r"fn main() -> u8 { abort(); return 1u8; }", r"fn main() -> u8 { let x: u8 = 1; return 0; return 1u8; }",
   r"fn main() -> u8 { let x: u8 = 1; return x == 1 }",
   r"fn main() -> u8 { let a::b: u8 = 1; return 0; }", r"fn main() -> u8 { return 1 == & 1; }"]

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
existing outcome exactly: the same rule, the same offset and the same `required` (a missing one
matches only a missing one). Every smallest such set is reported: one set is a single
explanation (a set of two findings is multi-cause); two sets of the same size mean the
disagreement is ambiguous; none means it is unexplained. Lexical location and lexical forms are
not re-run; `lexicalReading` predicts the exact offset of the existing lexical refusal from the
independent tokens and refusal. The readings compute `required` themselves (F2's reading from the
early catalog dated per slice), so no reading leaves it open. -/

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

/-- F2's reading: the existing specification's early recognition catalog
(`ConcreteSpec.GrammarData.productionIds`, 78 productions, each dated by its first slice) as
twelve cumulative grammars, slice `k` holding the productions dated `k` or earlier. Its terminals
are `Slice0.terminal`'s: every keyword is its own spelling. -/
def earlyGrammars : Array Slice0.Grammar :=
  ((List.range 12).map fun k =>
    Slice0.compile ((ConcreteSpec.GrammarData.productionIds.filter (·.row.firstSlice ≤ k)).map
      fun id =>
        let (lhs, rhs) := id.render
        ⟨"@" ++ lhs, rhs.map fun w => if w.startsWith "@" then .n w else .t w⟩)).toArray

/-- The punctuation spellings the existing lexer recognizes. -/
def existingPunctuation : List String := ConcreteSpec.Surface0.punctuation.map (·.1)

/-- The existing lexer's longest-match reading of a punctuation spelling `q` (F4): the
existing spellings it reads, in order, and the index in `q` where it stops (`q.length` when it
reads all of `q`). -/
def existingSplit (q : Slice0.Name) : List Slice0.Name × Nat :=
  let spellings := existingPunctuation.map Slice0.cs
  let rec go : Nat → Nat → Slice0.Name → List Slice0.Name × Nat
    | 0, i, _ => ([], i)
    | _, i, [] => ([], i)
    | fuel + 1, i, rest =>
      match (spellings.filter (·.isPrefixOf rest)).foldl
          (fun best s => if s.length > best.length then s else best) [] with
      | [] => ([], i)
      | s => let (more, stop) := go fuel (i + s.length) (rest.drop s.length); (s :: more, stop)
  go q.length 0 q

/-- F4's reading: a punctuation token splits into the spellings the existing lexer reads in it
(`existingSplit`: `==` into `=` `=`), or `none` if it stops inside one. -/
def splitPunctuation (toks : List Slice0.Token) : Option (List Slice0.Token) :=
  toks.foldr (fun t acc => acc.bind fun rest =>
    match t.tok with
    | .punct q =>
      let (pieces, stop) := existingSplit q
      if stop < q.length then none
      else some ((pieces.foldl (fun (out, at_) piece =>
        (out ++ [⟨.punct piece, at_, at_ + piece.length⟩], at_ + piece.length)) ([], t.pos)).1
        ++ rest)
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
    | .integer v false => if suffixOnly bytes t.pos then { t with tok := .integer v true } else t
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
  let toks ← (Slice0.lex bytes.length scalars).toOption
  let toks ← if rd.split then splitPunctuation toks else some toks
  let toks := if rd.suffix then plainSuffixes bytes toks else toks
  let stage := if rd.early then Slice0.syntaxStageWith earlyGrammars Slice0.terminal
    else Slice0.syntaxStage
  let refusal (why : Slice0.Refusal) (pos : Nat) : Existing :=
    .refused (ruleId why) pos (required? why)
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

/-! ### The existing lexical reading (F3, F4, F5)

The existing side refuses a file lexically at one offset; the rules below state where, for each
unit the independent side reads or refuses, so that a lexical disagreement is explained only when
the predicted offset is exactly the existing one and the existing refusal carries no `required`.
The rules restate the existing choices the findings describe; they do not call the existing
lexer. The order is the existing pass order: the whole file is decoded first, then tokens are read
left to right. -/

/-- F3's reading of a UTF-8 sequence the independent decoder refuses at `p`: the existing side
refuses at the first byte that cannot continue the sequence its lead byte announces (the second
byte within `A0`–`BF` after `E0`, `80`–`9F` after `ED`, `90`–`BF` after `F0`, `80`–`8F` after
`F4`, `80`–`BF` otherwise; later bytes within `80`–`BF`), at the end of the file where the
sequence is cut, and at `p` itself for a lead byte that announces no sequence or a well-formed
sequence whose scalar is refused (NUL, U+FEFF). -/
def utf8Stop (bytes : List UInt8) (p : Nat) : Nat :=
  match bytes[p]? with
  | none => p
  | some b =>
    let x := b.toNat
    let ranges : List (Nat × Nat) :=
      if 0xC2 ≤ x && x ≤ 0xDF then [(0x80, 0xBF)]
      else if 0xE0 ≤ x && x ≤ 0xEF then
        [(if x == 0xE0 then 0xA0 else 0x80, if x == 0xED then 0x9F else 0xBF), (0x80, 0xBF)]
      else if 0xF0 ≤ x && x ≤ 0xF4 then
        [(if x == 0xF0 then 0x90 else 0x80, if x == 0xF4 then 0x8F else 0xBF), (0x80, 0xBF),
         (0x80, 0xBF)]
      else []
    let bad := (ranges.zipIdx.find? fun ((lo, hi), i) =>
      !((bytes[p + 1 + i]?).any fun c => Slice0.contIn c lo hi)).map fun (_, i) => p + 1 + i
    bad.getD p

/-- How the existing lexer ends a literal: it reads it, refuses it lexically (`Lexed@2`) at an
offset, or refuses it at its digit limit (`WithinLimit@1`, a resource refusal, not a lexical
one) at an offset: the first digit past the limit. -/
inductive LiteralEnd where
  | read
  | refused (offset : Nat)
  | limit (offset : Nat)
  deriving DecidableEq, Repr

/-- F3 and F5's reading of an integer at the scalars `s` (the existing rule): an optional
lowercase radix prefix `0b`, `0o` or `0x`; the maximal run of the radix's digits (`0-9`, `0-1`,
`0-7`, `0-9a-f`; no `_`); then the identifier characters after it as a suffix. The existing side
refuses after the prefix when the run is empty, at the second digit of a decimal run of two or
more starting with `0`, at the first digit past its digit limit when the run is longer than
`Concrete.Lex.integerDigitLimit` (1,024; the existing constant, used as is: the records decide no
limit, Slice0.lean interpretation 4), and at the suffix when it is not empty and not one of the
eight integer suffixes, in that order; else it reads the token. The offset is relative to `s`. -/
def integerStop (s : List Nat) : LiteralEnd :=
  let (prefixLen, digit) : Nat × (Nat → Bool) := match s with
    | 0x30 :: 0x62 :: _ => (2, fun c => c == 0x30 || c == 0x31)
    | 0x30 :: 0x6F :: _ => (2, fun c => 0x30 ≤ c && c ≤ 0x37)
    | 0x30 :: 0x78 :: _ => (2, fun c => Slice0.isDigit c || (0x61 ≤ c && c ≤ 0x66))
    | _ => (0, Slice0.isDigit)
  let digits := (s.drop prefixLen).takeWhile digit
  let suffix := (s.drop (prefixLen + digits.length)).takeWhile Slice0.identCont
  if digits.isEmpty then (if prefixLen == 0 then .read else .refused prefixLen)
  else if prefixLen == 0 && digits.length > 1 && digits.head? == some 0x30 then .refused 1
  else if digits.length > Concrete.Lex.integerDigitLimit then
    .limit (prefixLen + Concrete.Lex.integerDigitLimit)
  else if suffix.isEmpty || Slice0.suffixes.contains suffix then .read
  else .refused (prefixLen + digits.length)

/-- F3 and F5's reading of a string body (the scalars after the opening quote; the existing
rule): the escapes `\n \t \r \0 \\ \"` only (no `\u{…}`, no `\x`); refused at the scalar after
a `\` that starts no such escape, at a raw scalar the independent side also forbids, and at the
end of the file (`eof`) when the string is unterminated or ends in `\`; `none` when it closes. -/
def stringStop (eof : Nat) : List Slice0.Scalar → Option Nat
  | [] => some eof
  | c :: rest =>
    if c.code == 0x22 then none
    else if c.code == 0x5C then
      match rest with
      | [] => some eof
      | e :: rest' => if [0x6E, 0x74, 0x72, 0x30, 0x5C, 0x22].contains e.code
          then stringStop eof rest' else some e.pos
    else if Slice0.forbiddenInString c.code then some c.pos
    else stringStop eof rest

/-- F3 and F5's reading of a `'` (the existing rule), on the scalars `s` from the quote: a byte
literal `'c'` (printable ASCII other than `'` and `\`) or `'\e'` with `e` one of `n t r 0 \ '`
(no `\x`), else a label `'name`, is read (`none`); `'\e` with a valid `e` not followed by `'` is
refused at the scalar after `e` (or the end of the file), any other `'\` at the scalar after the
`\` (or the end of the file); `'c` not followed by `'` at the scalar after `c` when `c` is
printable, else at `c` (or the end of the file). -/
def quoteStop (eof : Nat) (s : List Slice0.Scalar) : Option Nat :=
  let at_ (k : Nat) : Nat := Slice0.startOf eof (s.drop k)
  let raw (c : Nat) : Bool := 0x20 ≤ c && c ≤ 0x7E && c != 0x27 && c != 0x5C
  let valid (e : Nat) : Bool := [0x6E, 0x74, 0x72, 0x30, 0x5C, 0x27].contains e
  match s.map (·.code) with
  | 0x27 :: 0x5C :: e :: rest =>
    if !valid e then some (at_ 2) else if rest.head? == some 0x27 then none else some (at_ 3)
  | [0x27, 0x5C] => some (at_ 3)
  | 0x27 :: c :: rest =>
    if rest.head? == some 0x27 then (if raw c then none else some (at_ 1))
    else if Slice0.identStart c then none
    else if raw c then some (at_ 2) else some (at_ 1)
  | [0x27] => some (at_ 1)
  | _ => none

/-- How the existing side ends a literal starting at the scalars `s` (`integerStop`,
`stringStop`, `quoteStop`), with a file offset; `.read` also when `s` starts no literal. -/
def literalStop (eof : Nat) (s : List Slice0.Scalar) : LiteralEnd :=
  let ofStop : Option Nat → LiteralEnd := fun | some q => .refused q | none => .read
  match s with
  | [] => .read
  | c :: rest =>
    if Slice0.isDigit c.code then
      match integerStop (s.map (·.code)) with
      | .refused k => .refused (Slice0.startOf eof (s.drop k))
      | .limit k => .limit (Slice0.startOf eof (s.drop k))
      | .read => .read
    else if c.code == 0x22 then ofStop (stringStop eof rest)
    else if c.code == 0x27 then ofStop (quoteStop eof s)
    else .read

/-- How the existing lexer ends a file, as the lexical findings read it (`lexicalReading`). -/
inductive LexicalEnd where
  /-- It reads every independent token: the file reaches the parser, and later stages decide. -/
  | reads
  /-- It refuses lexically (`Lexed@2`) at the offset; the finding that moves the refusal off the
  independent one, `none` when no finding does (the refusal is the independent one's). -/
  | refused (offset : Nat) (finding : Option FindingClass)
  /-- It stops at its digit limit (`WithinLimit@1`) at the offset, the first digit past the limit
  (`integerStop`): no finding explains a resource stop. -/
  | limit (offset : Nat)
  /-- The independent lexer refuses a unit the existing rules read: no finding states what the
  existing side does next. -/
  | unstated
  deriving DecidableEq, Repr

/-- How the existing lexer ends a file, as the findings predict it. The file is decoded first: a
sequence the independent decoder refuses at `p` is refused by the existing side at `utf8Stop`
(F3 when that is not `p`). Otherwise the first independent token the existing side cannot read
ends the reading: a punctuation token at the index where `existingSplit` stops (F4), a literal at
`literalStop` (F5: the independent side reads it), or at the digit limit. With no such token, the
unit the independent lexer refuses at `p` ends it: at `literalStop` for a literal (F3 when that is
not `p`; or the digit limit), at `p` otherwise; and a file the independent lexer reads whole is
read whole.

The file is decoded and lexed once. When the lexer refuses at `p`, the tokens before `p` are
those of the decoded scalars before `p`, lexed again: `Slice0.lex` returns none with a refusal. -/
def lexicalReading (bytes : List UInt8) : LexicalEnd :=
  let eof := bytes.length
  let located (p q : Nat) : LexicalEnd :=
    .refused q (if q == p then none else some .lexicalLocation)
  match Slice0.decode 0 bytes with
  | .error p => located p (utf8Stop bytes p)
  | .ok scalars =>
    let from_ (pos : Nat) := scalars.dropWhile (·.pos < pos)
    let lexed := Slice0.lex eof scalars
    let tokens := match lexed with
      | .ok toks => toks
      | .error (p, _) => (Slice0.lex p (scalars.takeWhile (·.pos < p))).toOption.getD []
    let tokenStop (t : Slice0.Token) : Option LexicalEnd :=
      match t.tok with
      | .punct q =>
        let stop := (existingSplit q).2
        if stop < q.length then some (.refused (t.pos + stop) (some .laterPunctuation)) else none
      | _ =>
        match literalStop eof (from_ t.pos) with
        | .read => none
        | .refused q => some (.refused q (some .laterLiteral))
        | .limit q => some (.limit q)
    match tokens.findSome? tokenStop, lexed with
    | some e, _ => e
    | none, .ok _ => .reads
    | none, .error (p, _) =>
      match literalStop eof (from_ p) with
      | .refused q => located p q
      | .limit q => .limit q
      | .read => .unstated

/-- The explanations of one disagreement: every smallest set of findings whose readings reproduce
the existing outcome exactly (rule, offset and `required` all equal; a missing `required` on
either side matches only a missing one). One set: a single explanation; several: the
disagreement is ambiguous and all are reported; none: unexplained (`[]`).

The stage order (decisions.md:1228: lexer, then parser, then checker) is checked here, once, for
every finding: `lexicalReading` decides how the existing lexer ends the file. A lexical refusal is
explained only by the lexical finding that predicts it, at the same offset and with no
`required`; any other outcome (a parser or checker refusal, an exit, a trap) only when the
existing lexer reads the whole file, and then only by the later-stage readings (`byReading`).
A file the existing lexer stops at its digit limit, or whose end no finding states, is explained
by nothing. -/
def explain (bytes : List UInt8) (route : Slice0.Route) (theirs : Existing) :
    List (List FindingClass) :=
  match lexicalReading bytes, theirs with
  | .refused q (some finding), .refused r q' none =>
    if r == ruleId .lexed && q == q' then [[finding]] else []
  | .reads, .refused r _ _ => if r == ruleId .lexed then [] else byReading
  | .reads, _ => byReading
  | _, _ => []
where
  byReading : List (List FindingClass) :=
    match readings.filter (fun rd => reread rd route bytes == some theirs) with
    | [] => []
    | rd :: rest =>
      (rd :: rest.filter (·.classes.length == rd.classes.length)).map Reading.classes

/-- Each disagreement of one file, on both routes, with its explanations. -/
def explained (bytes : List UInt8) : List (List (List FindingClass)) :=
  [Slice0.Route.checked, .unchecked].filterMap fun route =>
    let mine := Slice0.run route bytes
    let theirs := existing route bytes
    match verdict mine theirs with
    | .same => none
    | _ => some (explain bytes route theirs)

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
def tally (corpus : List (List UInt8)) : List (List (List FindingClass) × Nat) :=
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
      match Slice0.lex bytes.length s with
      | .error _ => true
      | .ok toks =>
        let subs := Slice0.subsWith Slice0.terminal toks
        match Slice0.parse bytes.length toks, Slice0.recognize Slice0.grammars[0]! subs with
        | .ok _, .derives => true
        | .error p, .stops j => p == (subs[j]?.map (·.pos)).getD bytes.length
        | _, _ => false

/-! ## Checks on every build -/

/-- The number of distinct byte strings of a corpus (the corpora list some files twice). -/
def distinct (corpus : List (List UInt8)) : Nat :=
  (corpus.foldl (fun set b => set.insert b) (∅ : Std.HashSet (List UInt8))).size

#guard buildCorpus.length == 3731
#guard distinct buildCorpus == 3699
#guard acceptedAgree buildCorpus
#guard sliceZeroAgrees buildCorpus
/- Every disagreement explained, by class (file × route); an unexplained one would appear as
`([], n)` and fail the check. -/
#guard tally buildCorpus == [([[.earlyGrammar]], 1768), ([[.unusedAtDischarge]], 84),
  ([[.lexicalLocation]], 264), ([[.laterLiteral]], 10), ([[.suffixTyping]], 16),
  ([[.laterPunctuation]], 48), ([[.earlyGrammar], [.laterPunctuation]], 6)]

/-! ## Controls of the classifier

Each control takes an existing outcome from `existing` (the registered front end): the file's
own with exactly one field changed, or, for the stage-order controls, another file's, chosen so
that a reading would reproduce it if the stage order were not checked first; the classifier must
then refuse to explain it. -/

/-- The existing outcome with its primary offset moved by `d`. -/
def shift (d : Int) : Existing → Existing
  | .refused r q req => .refused r (q + d).toNat req
  | x => x

/-- The existing outcome with its `required` slice replaced. -/
def withRequired (req : Option Nat) : Existing → Existing
  | .refused r q _ => .refused r q req
  | x => x

/-- Each lexical finding's offset is exact: one byte either way is not explained. -/
def offByOne (bytes : List UInt8) : Bool :=
  explain bytes .checked (shift 1 (existing .checked bytes)) == [] &&
    explain bytes .checked (shift (-1) (existing .checked bytes)) == []

/-- `&` (F4) at byte 27. A lexical refusal carries no `required`: the same refusal with
`required` 3 is not explained. -/
def ampersand : List UInt8 := Slice0.ascii r"fn main() -> u8 { return 1 & @; }"
#guard existing .checked ampersand == .refused (ruleId .lexed) 27 none
#guard explain ampersand .checked (existing .checked ampersand) == [[.laterPunctuation]]
#guard offByOne ampersand
#guard explain ampersand .checked (withRequired (some 3) (existing .checked ampersand)) == []

/-- `==` then `&` (F4): the existing lexer reads `==` as `=` `=` and refuses the `&` at 30. -/
def splitThenAmpersand : List UInt8 := Slice0.ascii r"fn main() -> u8 { return 1 == & 1; }"
#guard existing .checked splitThenAmpersand == .refused (ruleId .lexed) 30 none
#guard explain splitThenAmpersand .checked (existing .checked splitThenAmpersand) ==
  [[.laterPunctuation]]
#guard offByOne splitThenAmpersand

/-- `007` (F3): the independent lexer refuses the lexeme at 25; the existing lexer refuses at the
second digit of a decimal run starting with `0`, 26. -/
def leadingZero : List UInt8 := Slice0.ascii r"fn main() -> u8 { return 007; }"
#guard existing .checked leadingZero == .refused (ruleId .lexed) 26 none
#guard explain leadingZero .checked (existing .checked leadingZero) == [[.lexicalLocation]]
#guard offByOne leadingZero

/-- `0x` (F3): the existing lexer refuses after the prefix, at the missing digit, 27. -/
def bareHex : List UInt8 := Slice0.ascii r"fn main() -> u8 { return 0x; }"
#guard existing .checked bareHex == .refused (ruleId .lexed) 27 none
#guard explain bareHex .checked (existing .checked bareHex) == [[.lexicalLocation]]
#guard offByOne bareHex

/-- `1_0` (F5): the independent side reads it (unsupported, `DecimalLiteral@1`); the existing
lexer refuses at the `_`, 26, as a suffix that is not an integer suffix. -/
def separated : List UInt8 := Slice0.ascii r"fn main() -> u8 { return 1_0; }"
#guard existing .checked separated == .refused (ruleId .lexed) 26 none
#guard explain separated .checked (existing .checked separated) == [[.laterLiteral]]
#guard offByOne separated

/-- A cut UTF-8 sequence in a comment (F3): `E2 82` at the end of the file is refused by the
independent decoder at its lead byte, 32, and by the existing one at the end of the file, 34. -/
def cutSequence : List UInt8 := Slice0.ascii r"fn main() -> u8 { return 1; } //" ++ [0xE2, 0x82]
#guard existing .checked cutSequence == .refused (ruleId .lexed) 34 none
#guard explain cutSequence .checked (existing .checked cutSequence) == [[.lexicalLocation]]
#guard offByOne cutSequence

/-- `=>` (F4): the existing lexer reads `=` and refuses the `>` at 28, the second byte of the
independent token; 27, the token's start, is not explained. -/
def fatArrow : List UInt8 := Slice0.ascii r"fn main() -> u8 { return 1 => 1; }"
#guard existing .checked fatArrow == .refused (ruleId .lexed) 28 none
#guard explain fatArrow .checked (existing .checked fatArrow) == [[.laterPunctuation]]
#guard offByOne fatArrow

/-- The digit limit. `return` then 1,025 `9`s then `_0`: the existing lexer refuses the
1,025th digit, at 1049, with `WithinLimit@1`, before the suffix. With the first `9` a space, the
existing lexer reads the 1,024 digits and refuses the suffix `_0` at 1050 (`Lexed@2`), explained
as F5 (the limit is inclusive: a run of exactly 1,024 digits is read); that refusal, given for
the original file, is not explained: no lexical refusal follows a digit limit.
The disagreement on the original file itself (the independent semantics has no limit,
Slice0.lean interpretation 4) is not explained either; it is outside the corpora. -/
def nines (n : Nat) : String := String.ofList (List.replicate n '9')
def overLimit : List UInt8 :=
  Slice0.ascii (r"fn main() -> u8 { return " ++ nines 1025 ++ r"_0; }")
def underLimit : List UInt8 :=
  Slice0.ascii (r"fn main() -> u8 { return  " ++ nines 1024 ++ r"_0; }")
#guard existing .checked overLimit ==
  .refused ⟨``ConcreteSpec.Core.Slice0Rules.WithinLimit, 1⟩ 1049 none
#guard existing .checked underLimit == .refused (ruleId .lexed) 1050 none
#guard explain underLimit .checked (existing .checked underLimit) == [[.laterLiteral]]
#guard explain overLimit .checked (existing .checked underLimit) == []
#guard explain overLimit .checked (existing .checked overLimit) == []

/-- A leading zero precedes the digit limit: `0` then 1,025 `9`s is refused by the existing lexer
at the second digit, 26 (F3), and that offset is predicted exactly. -/
def zeroOverLimit : List UInt8 :=
  Slice0.ascii (r"fn main() -> u8 { return 0" ++ nines 1025 ++ r"; }")
#guard existing .checked zeroOverLimit == .refused (ruleId .lexed) 26 none
#guard explain zeroOverLimit .checked (existing .checked zeroOverLimit) == [[.lexicalLocation]]
#guard offByOne zeroOverLimit

/-- `abort(); return 1u8;` (F6): the existing `required` is 1; the same refusal with any other
`required`, or none, is not explained. -/
def abortSuffix : List UInt8 := Slice0.ascii r"fn main() -> u8 { abort(); return 1u8; }"
#guard (existing .checked abortSuffix matches .refused _ _ (some 1))
#guard explain abortSuffix .checked (existing .checked abortSuffix) == [[.suffixTyping]]
#guard explain abortSuffix .checked (withRequired none (existing .checked abortSuffix)) == []
#guard explain abortSuffix .checked (withRequired (some 3) (existing .checked abortSuffix)) == []

/-- `return 1u8;` (F6): the existing refusal (`ExpectedTypeLiteral@1`) carries no `required`, and
F6's reading predicts none; the same refusal with `required` 2 is not explained. -/
def suffixed : List UInt8 := Slice0.ascii r"fn main() -> u8 { return 1u8; }"
#guard existing .checked suffixed ==
  .refused ⟨``ConcreteSpec.Core.Slice0Rules.ExpectedTypeLiteral, 1⟩ 25 none
#guard explain suffixed .checked (existing .checked suffixed) == [[.suffixTyping]]
#guard explain suffixed .checked (withRequired (some 2) (existing .checked suffixed)) == []

/-- `{ x }` (F2): the existing `Parsed@1` at 20 carries no `required`, and F2's reading predicts
none; the same refusal with `required` 3 (the independent side's) is not explained. -/
def bareRead : List UInt8 := Slice0.ascii r"fn main() -> u8 { x }"
#guard existing .checked bareRead == .refused (ruleId .malformed) 20 none
#guard explain bareRead .checked (existing .checked bareRead) == [[.earlyGrammar]]
#guard explain bareRead .checked (withRequired (some 3) (existing .checked bareRead)) == []

/-- `1 == 1`: both F2's reading (the early catalog has no `==`) and F4's (`==` splits into
`=` `=`, which no slice derives) reproduce the existing `Parsed@1` at 27; both are reported. -/
def doubleEqual : List UInt8 := Slice0.ascii r"fn main() -> u8 { return 1 == 1; }"
#guard existing .checked doubleEqual == .refused (ruleId .malformed) 27 none
#guard explain doubleEqual .checked (existing .checked doubleEqual) ==
  [[.earlyGrammar], [.laterPunctuation]]

/-! The digit limit precedes every later stage: a file the existing lexer stops at its limit is
explained by no parser or checker reading. Each control gives an over-limit file the refusal a
later finding would explain for it if the limit were not checked first (checked against the
round-5 classifier). -/

/-- `return` then 1,025 `9`s then `u8` (F6's case): the existing lexer refuses the 1,025th digit
at 1049 with `WithinLimit@1`; the refusal of `return 1u8;` (`ExpectedTypeLiteral@1` at 25, the
literal's start in both files) is not explained for it. -/
def overLimitSuffix : List UInt8 :=
  Slice0.ascii (r"fn main() -> u8 { return " ++ nines 1025 ++ r"u8; }")
#guard existing .checked overLimitSuffix ==
  .refused ⟨``ConcreteSpec.Core.Slice0Rules.WithinLimit, 1⟩ 1049 none
#guard explain overLimitSuffix .checked (existing .checked suffixed) == []

/-- `return` then 1,025 `9`s then `== 1` (F2 and F4's case): the existing lexer stops at the
limit; the `Parsed@1` at the `==` (1051) of the same file with its first `9` a space is not
explained for it. -/
def overLimitEqual : List UInt8 :=
  Slice0.ascii (r"fn main() -> u8 { return " ++ nines 1025 ++ r" == 1; }")
def underLimitEqual : List UInt8 :=
  Slice0.ascii (r"fn main() -> u8 { return  " ++ nines 1024 ++ r" == 1; }")
#guard existing .checked overLimitEqual ==
  .refused ⟨``ConcreteSpec.Core.Slice0Rules.WithinLimit, 1⟩ 1049 none
#guard existing .checked underLimitEqual == .refused (ruleId .malformed) 1051 none
#guard explain underLimitEqual .checked (existing .checked underLimitEqual) ==
  [[.earlyGrammar], [.laterPunctuation]]
#guard explain overLimitEqual .checked (existing .checked underLimitEqual) == []

/- A lexical refusal precedes the parser in the same way: `=>` (F4) is refused by the existing
lexer at 28, so the `Parsed@1` at 27 of `1 == 1`, which the F1, F2 and F6 readings each reproduce for
this file (the independent parser refuses `=>` there), is not explained for it. -/
#guard explain fatArrow .checked (existing .checked doubleEqual) == []

end ConcreteChecks.IndependentSpec.Compare
