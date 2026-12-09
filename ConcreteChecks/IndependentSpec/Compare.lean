import ConcreteChecks.IndependentSpec.Slice0
import Concrete.Driver.Registry
import ConcreteSpec.Spec.Slice0SourceSemantics

/-!
# Comparing the independent slice-0 semantics with the existing specification

Written after `Slice0.lean` and `Slice0Properties.lean` were committed (`fb31b15e1`). The
existing side of each comparison is the registered front end of `concrete build`
(`Concrete.Driver.front` on the checked route, `Concrete.Driver.uncheckedCore` on the unchecked
route) for refusals, and the specification's source semantics
(`ConcreteSpec.Slice0Source.run` on the program `Concrete.Elab.surfaceProgram` decodes) for
accepted files.

## Status

* `Equivalent` (same outcome, same rule class, same offset, on every file and route) is false;
  `classify` names every disagreement the corpora produce.
* `AcceptedEquivalent` (same accepted files, same exit status, same trap site) is not proved. It
  is tested: `acceptedAgree` holds on the build corpus (3,701 files, both routes, checked by
  `#guard` on every build) and on the full corpus (`fullCorpus`: 85,623 files, both routes, run
  on 2026-12-09 with `#eval acceptedAgree fullCorpus` and `#eval tally fullCorpus`: 324 checked
  exits and 526 unchecked traps among them, every one agreeing). The existing parser is impractical to evaluate in the kernel
  (`Concrete.Driver.KernelEval`), so these are interpreter evaluations, not kernel proofs.
* Every refusal disagreement in both corpora falls in one of six findings; `#guard` fails the
  build on an unexplained one or on a changed count. Counts (file × route), build corpus / full
  corpus: F1 80 / 4,080; F2 472 / 4,872; F3 264 / 264; F4 34 / 34; F5 8 / 8; F6 6 / 6;
  unexplained 0 / 0.

## Findings

F1 `unusedAtDischarge`. Independent: an unused `let` is refused at its binder, before later
statements are judged (INTERPRETATION 2). Existing: `Slice0Rules.LocalsUsed@1` at the `return`,
after every initializer is judged. [RP item 4]: "Core checking inspects declarations in source
order, statements left-to-right, then terminator discharge." OD62 gives the rule ("Every bound
name used or `_`") but no rule ID or location. The existing side matches the stage text; the
independent side guessed. The records should name the rule and its primary location.

F2 `malformedWitness`. Independent: a malformed file is refused at the first token the slice-0
grammar cannot consume. Existing: at the first token no slice's grammar can continue
(`fn main() -> u8 { x }` at `}`, since slice 1 admits `x ( ) ;`). [RP item 3]: "Malformed (no
complete derivation in any slice): refuses with `Slice0Rules.Parsed@1` at the first unexpected
token", and the table row `let Option {} = 1` → "`Slice0Rules.Parsed@1` at EOF `[35, 35)`". The
existing side matches; the independent side simplified on purpose (INTERPRETATION 1).

F3 `lexicalLocation`. Independent: a lexical refusal starts at the token (or UTF-8 sequence)
start. Existing: at the first offending byte (`007` at the second `0`, `0x2A` at `A`, an invalid
sequence at its bad continuation byte). [LIT]: "malformed adjacent text refused as one token";
[RP item 2]: "stops at the first invalid UTF-8 byte sequence". The records fix neither offset; the
table's lexical rows are single-byte characters. Undecided: the records should state the primary
offset of a malformed token and of an ill-formed sequence.

F4 `laterPunctuation`. Independent: every punctuation spelling in the ballot lexes, so `!`, `#`,
`&`, `,`, `.`, `<`, `>`, `[`, `]`, `^`, `|`, `~`, `>>` and `..` give a parser-stage refusal.
Existing: those are unrecognized characters (`Slice0Rules.Lexed@2`), while the same ballot row's
`-`, `*`, `/` and `%` lex. TOKEN-BALLOT "Other punctuation" puts `,`, `-`, `*`, `/`, `%`, `&`,
`|`, `^`, `<<`, `>>` in one row (first consumer 2), and [BAL item 12] says "After the lock, later
slices add productions and never token classes". The records do not say whether slice 0's lexer
already carries the lock, but the existing split inside one ballot row matches no record: with
it, `return 1 & 1;` is a lexical refusal and `return 1 - 1;` a syntax refusal.

F5 `laterLiteral`. Independent: `1_0`, `'\x41'`, `'\xff'` and `"\u{41}"` are decided forms of
later slices, refused at the parser stage. Existing: `Slice0Rules.Lexed@2`. [BAL item 11]:
"Allow `_` between digits", "UTF-8 strings admit `\u{...}`", "Byte escapes `'\x00'` through
`'\xff'` take exactly two lowercase hexadecimal digits". TOKEN-BALLOT records the gap for two of
them ("The production lexer currently refuses `1_000` and `'\xff'`. R-0722 owns their
implementation."). The decision text matches the independent side; `"\u{41}"` is not named in
that note.

F6 `redundantSuffix`. Independent: a suffixed literal (`1u8`, `1i8`) is a slice-2 token form, an
out-of-slice witness at the parser stage. Existing: `Slice0Rules.ExpectedTypeLiteral@1`, a
typing rule. [LIT]: "a suffix is required without an expected-type position and refused with
one"; [RP item 3]: unsupported is "computed as the maximum across all selected rows and token
forms"; `docs/grammar/README.md`: "Literal checks exercise both sides of the Slice 2 radix
boundary, including suffixed decimals". Both rules refuse the file; the stage order of [RP]
favours the parser-stage refusal (independent). The records should say which applies first in
slices 0 and 1.

No disagreement involves an exit status or a trap.
-/

namespace ConcreteChecks.IndependentSpec.Compare

open Concrete.Driver Concrete.Interfaces ConcreteSpec.StageInterface
open ConcreteChecks.IndependentSpec (Slice0.Route Slice0.Outcome Slice0.Refusal)

/-- What the existing specification does with one file: the registered front end's refusal (rule
ID and primary start offset), or the source semantics' result on the decoded program. -/
inductive Existing where
  | exit (code : UInt8)
  | trap (pos : Nat)
  | refused (rule : String) (pos : Nat)
  | other (message : String)
  deriving DecidableEq, Repr

def ofFailure (failure : Failure) : Existing :=
  match failure.toRefusal .lcb with
  | .source cause => .refused s!"{cause.rule.name}@{cause.rule.rev}" cause.primary.startOffset
  | refusal => .other refusal.render

def passes := production (sourceProfile .lcb).val

/-- The source semantics on the decoded program (for files the front end accepts). -/
def evaluate (input : Source) : Existing :=
  match (registry passes).lexer.run input with
  | .error _ => .other "lexer refused an accepted file"
  | .ok stream =>
    match (registry passes).parser.run stream with
    | .error _ => .other "parser refused an accepted file"
    | .ok ast =>
      match ast.tree with
      | .inl tree =>
        match Concrete.Elab.surfaceProgram tree with
        | none => .other "decoder refused an accepted tree"
        | some program =>
          match ConcreteSpec.Slice0Source.run program with
          | .ok n => .exit (UInt8.ofNat n.toNat)
          | .error (.trap _ span) => .trap span.start
          | .error (.stuck _) => .other "the source semantics is stuck"
      | .inr _ => .other "not a slice-0 tree"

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

/-- The decided rule IDs each independent reason stands for (`Slice0.Refusal` docs). -/
def ruleIds : Slice0.Refusal → List String
  | .lexed => ["Lexed@2"]
  | .syntax => ["Parsed@1", "AdmittedProduction@3", "DecimalLiteral@1"]
  | .entryName => ["EntryName@1"]
  | .reservedBinder => ["UnreservedLocal@2"]
  | .shadowedBinder => ["FreshLocal@1"]
  | .unbound => ["LocalBound@1"]
  | .unreachable => ["ReachableBody@1"]
  | .noReturn => ["Returns@1"]
  | .unusedBinding => ["LocalsUsed@1"]
  | .literalRange => ["LiteralTyped@1"]
  | .additionFits => ["AdditionFits@1"]

def prefix_ : String := "ConcreteSpec.Core.Slice0Rules."

/-- How the two sides relate on one file and route. -/
inductive Verdict where
  | same
  /-- Same rule class, different primary offset. -/
  | location
  /-- Different outcome or rule class. -/
  | differ
  deriving DecidableEq, Repr

def verdict : Slice0.Outcome → Existing → Verdict
  | .exit a, .exit b => if a = b then .same else .differ
  | .trap a, .trap b => if a = b then .same else .location
  | .refused why a, .refused rule b =>
    if (ruleIds why).any (fun r => prefix_ ++ r == rule) then (if a = b then .same else .location)
    else .differ
  | _, _ => .differ

/-- One recorded disagreement. -/
structure Finding where
  route : Slice0.Route
  source : String
  independent : Slice0.Outcome
  existing : Existing
  verdict : Verdict
  deriving Repr

def compareOne (route : Slice0.Route) (src : String) : Option Finding :=
  let bytes := src.toUTF8.data.toList
  let mine := Slice0.run route bytes
  let theirs := existing route bytes
  match verdict mine theirs with
  | .same => none
  | v => some ⟨route, src, mine, theirs, v⟩

def compareAll (srcs : List String) : List Finding :=
  srcs.foldr (fun src acc =>
    (compareOne .checked src).toList ++ (compareOne .unchecked src).toList ++ acc) []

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

def compareBytes (bytes : List UInt8) : List Finding :=
  [Slice0.Route.checked, .unchecked].filterMap fun route =>
    let mine := Slice0.run route bytes
    let theirs := existing route bytes
    match verdict mine theirs with
    | .same => none
    | v => some ⟨route, s!"bytes {bytes.drop 28}", mine, theirs, v⟩

/-- UTF-8 edge sequences inside a comment. -/
def utf8Programs : List (List UInt8) :=
  [[0xC2, 0x80], [0xC1, 0xBF], [0xE0, 0x9F, 0x80], [0xE0, 0xA0, 0x80], [0xED, 0xA0, 0x80],
   [0xED, 0x9F, 0xBF], [0xEF, 0xBB, 0xBF], [0xF0, 0x8F, 0x80, 0x80], [0xF0, 0x90, 0x80, 0x80],
   [0xF4, 0x8F, 0xBF, 0xBF], [0xF4, 0x90, 0x80, 0x80], [0xF5, 0x80, 0x80, 0x80], [0xE2, 0x82],
   [0x80], [0xFF], [0xE2, 0x80, 0xAE], [0xE2, 0x80, 0xA8], [0xC2, 0x85], [0xD8, 0x9C]].map
    fun seq => Slice0.ascii "fn main() -> u8 { return 1; } //" ++ seq


/-! ## The equivalence statement and the findings -/

/-- The equivalence the two semantics should satisfy: on every file and route, both accept
with the same exit status, both trap at the same `+`, or both refuse with the same decided rule
class (`ruleIds`) at the same primary offset. It is not proved; it is false, and the
enumeration below shows exactly how (`Finding`, `classify`). -/
def Equivalent : Prop :=
  ∀ (route : Slice0.Route) (bytes : List UInt8),
    verdict (Slice0.run route bytes) (existing route bytes) = .same

/-- The weaker statement the enumeration supports with no exception: the two sides agree on
which files are accepted and on the outcome of every accepted file (exit status or trap site). -/
def AcceptedEquivalent : Prop :=
  ∀ (route : Slice0.Route) (bytes : List UInt8),
    (∀ v, Slice0.run route bytes = .exit v ↔ existing route bytes = .exit v) ∧
    (∀ p, Slice0.run route bytes = .trap p ↔ existing route bytes = .trap p)

/-- The recorded findings (see the module docs for each one's decision text). -/
inductive FindingClass where
  /-- F1: unused binding judged at the binder, before later statements (independent) versus at
  `return` as terminator discharge (existing). -/
  | unusedAtDischarge
  /-- F2: malformed-syntax location: first token slice 0 cannot consume (independent) versus
  first token no slice can continue (existing). -/
  | malformedWitness
  /-- F3: lexical refusal located at the token or sequence start (independent) versus at the
  offending byte (existing). -/
  | lexicalLocation
  /-- F4: punctuation decided for later slices lexes (independent) versus is an unrecognized
  character (existing). -/
  | laterPunctuation
  /-- F5: decided later-slice literal forms (`1_0`, `'\x41'`, `"\u{41}"`) lex (independent)
  versus are lexical errors (existing). -/
  | laterLiteral
  /-- F6: a suffixed integer is a later-slice form (independent) versus a redundant suffix,
  `ExpectedTypeLiteral@1` (existing). -/
  | redundantSuffix
  /-- Not explained by a recorded finding. -/
  | unexplained
  deriving DecidableEq, Repr

def laterPunctuationBytes : List Nat := "!#&,.<>[]^|~".toList.map Char.toNat

def classify (bytes : List UInt8) (f : Finding) : FindingClass :=
  let rule (r : String) := prefix_ ++ r
  match f.independent, f.existing, f.verdict with
  | .refused .unusedBinding _, .refused r _, _ =>
    if r == rule "LocalsUsed@1" || r == rule "LiteralTyped@1" || r == rule "AdditionFits@1" then
      .unusedAtDischarge else .unexplained
  | .refused .syntax _, .refused r _, .location =>
    if r == rule "Parsed@1" then .malformedWitness else .unexplained
  | .refused .lexed _, .refused r _, .location =>
    if r == rule "Lexed@2" then .lexicalLocation else .unexplained
  | .refused .syntax _, .refused r pos, .differ =>
    if r == rule "ExpectedTypeLiteral@1" then .redundantSuffix
    else if r == rule "Lexed@2" then
      if laterPunctuationBytes.contains ((bytes.getD pos 0).toNat) then .laterPunctuation
      else .laterLiteral
    else .unexplained
  | _, _, _ => .unexplained

/-- Compare one file on both routes and classify each disagreement. -/
def classified (bytes : List UInt8) : List FindingClass :=
  [Slice0.Route.checked, .unchecked].filterMap fun route =>
    let mine := Slice0.run route bytes
    let theirs := existing route bytes
    match verdict mine theirs with
    | .same => none
    | v => some (classify bytes ⟨route, "", mine, theirs, v⟩)

/-- The corpus run on every build (`#guard` below); `fullCorpus` is the larger bound reported
in the module docs. -/
def buildCorpus : List (List UInt8) :=
  (tokenPrograms 3 ++ structuredPrograms 2 false ++ structuredPrograms 1 true ++ headerPrograms ++
    literalPrograms).map (·.toUTF8.data.toList) ++ bytePrograms ++ utf8Programs

def fullCorpus : List (List UInt8) :=
  (tokenPrograms 4 ++ structuredPrograms 2 true ++ structuredPrograms 3 false ++ headerPrograms ++
    literalPrograms).map (·.toUTF8.data.toList) ++ bytePrograms ++ utf8Programs

/-- Count each class. -/
def tally (corpus : List (List UInt8)) : List (FindingClass × Nat) :=
  let all := corpus.flatMap classified
  [FindingClass.unusedAtDischarge, .malformedWitness, .lexicalLocation, .laterPunctuation,
   .laterLiteral, .redundantSuffix, .unexplained].map fun c => (c, all.count c)

/-- Accepted files: exit and trap agreement over a corpus (the `AcceptedEquivalent` instances). -/
def acceptedAgree (corpus : List (List UInt8)) : Bool :=
  corpus.all fun bytes => [Slice0.Route.checked, .unchecked].all fun route =>
    match Slice0.run route bytes, existing route bytes with
    | .exit a, .exit b => a == b
    | .trap a, .trap b => a == b
    | .exit _, _ | .trap _, _ => false
    | _, .exit _ | _, .trap _ => false
    | _, _ => true

-- The build corpus: accepted outcomes agree, and the disagreements are exactly the six findings.
#guard buildCorpus.length == 3701
#guard acceptedAgree buildCorpus
#guard tally buildCorpus ==
  [(.unusedAtDischarge, 80), (.malformedWitness, 472), (.lexicalLocation, 264),
   (.laterPunctuation, 34), (.laterLiteral, 8), (.redundantSuffix, 6), (.unexplained, 0)]

end ConcreteChecks.IndependentSpec.Compare
