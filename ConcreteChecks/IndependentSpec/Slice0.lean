import ConcreteChecks.IndependentSpec.Grammar

/-!
# An independent semantics of slice 0

This module is a second semantics of slice 0. It was written from the decision records
alone, without reading the existing specification's semantics or the compiler. Its purpose
is to catch a specification that misreads the language decisions (owner, 2026-12-09). It
imports only Lean core and its own grammar table (`Grammar.lean`).

Its single entry point is `run`. It maps the bytes of one source file, and a route (checked
or unchecked), to an `Outcome`:

* `exit v`: the program is accepted and its run ends with process exit status `v`;
* `trap pos`: the program is accepted on the unchecked route, and its run ends in the
  `overflow` trap at the `+` that starts at byte `pos` (process exit 134);
* `refused why pos`: the compiler refuses the file (compiler exit 1) with reason `why` whose
  primary location starts at byte offset `pos`.

## Sources

Every rule below cites the record it implements. Abbreviations:

* [ROW0] ROADMAP.md, vertical-slices table, slice 0 row: "`main -> u8`, immutable typed `u8`
  lets, decimal literals (leading zero refused), reads, parentheses, checked `+`, return with an
  unreachable-code checker refusal for following statements".
* [CS0] docs/decisions.md, "Compiler slices", item *Slice 0*: "one source unit, no imports or
  grants, parameterless `main` returning `u8`, explicitly typed immutable `u8` bindings,
  representable decimal literals, local reads, grouping, checked addition and final return;
  other forms are refused as unsupported. ... Its examples include exit 42 from `20 + 22`, exit
  255 at the representable boundary, static overflow refusal, out-of-range literal refusal,
  unused-binding refusal and malformed-input rejection".
* [G0] docs/decisions.md, "Decided 2026-11-25: Phase T freeze, grammar approval": the approved
  slice-0 grammar and "Rules the checker enforces on top of the grammar: the function must be
  `main`; a statement after `return` is refused; overflow that is known before the program runs
  is refused." Also `docs/grammar/slices-0-11.grammar` section `[0]`.
* [RP] docs/decisions.md, "Decided 2026-11-28 — Refusal precedence (stage order)": stage order
  lexer, parser, checker; first violation in source order within a stage; the rule IDs
  `Slice0Rules.*`; the expected-freeze-outputs table.
* [A23] docs/decisions.md, "Decided 2026-11-23: Slice 0 and roadmap answers", answer 1: "Slice 0
  refuses statements after an unconditional return. The checker reports unreachable code."
* [SURF] docs/decisions.md, "The slice-0 surface" (2026-11-06): "An integer literal with a leading
  zero (such as `007`) is refused, so no literal reads as octal."
* [LIT] docs/decisions.md, "Later literal answers" (2026-11-08) and the lexer approval context
  (lowercase base prefixes and hex digits, the eight suffixes on every base, malformed adjacent
  text refused as one token, byte escapes, raw-scalar restrictions, TAB permitted in comments).
* [BAL] docs/decisions.md, "Decided 2026-11-27 — Token ballot closed", and
  docs/grammar/TOKEN-BALLOT.md (reserved words, intrinsic names, builtin type names, punctuation,
  slice-2 literal forms).
* [R30] docs/decisions.md, 59-list item 30: "Source is UTF-8, comments are `//` only, and there
  are no block comments, byte-order mark, shebang or NUL bytes."
* [R31] docs/decisions.md, 59-list item 31: "Identifiers are ASCII and case-sensitive."
* [VETO] docs/decisions.md, "Mechanical defaults and owner veto list": LF or CRLF line endings;
  raw U+FEFF refused everywhere.
* [OD62] docs/decisions.md, OD62: "Every bound name used or `_`".
* [OD67] docs/decisions.md, OD67, and docs/PHILOSOPHY.md "Lexical shadowing of a visible local,
  parameter or top-level name. Permanent".
* [OD153] docs/decisions.md, OD153 and the November 24 builtin-names clarification: builtin
  names are reserved.
* [NHT] docs/decisions.md, "No hidden traps and bounded execution" (2026-11-06).
* [MAIN] docs/decisions.md, "`main`'s result" (revises OD24): "`main` returns `u8`, and only `u8`."
* [TRAP] docs/decisions.md, 59-list item 4 (trap names, `overflow`), runtime row (trap line),
  Q7.10 ("a trap exits 134"), and 29-list item 13 (compiler exit codes: 1 refused).
* [UNS] docs/decisions.md, "The slice-0 surface" (owner, 2026-11-06), lines 2935-2937: "A form the
  language decides but the current slice does not yet support gets its own refusal, "not
  supported in this slice", distinct from a refusal of an invalid program, so the two are never
  confused." The 2026-11-25 grammar note (decisions.md:1342): "Forms decided for later slices,
  like `0x2A`, `let mut` and `if`, get "not supported in slice 0" instead of a syntax error."
* [GR] `Grammar.text`, this semantics' cumulative production table of slices 0–11 ("Each section
  replaces all preceding rules with the same left-hand side and otherwise adds rules",
  `docs/grammar/README.md`): sections 0 and 1 written from the approved grammars in
  decisions.md, sections 2–11 transcribed from the hand-written draft of
  `docs/grammar/slices-0-11.grammar` with two edits (`Grammar.lean` docs); `docs/grammar/README.md`
  and TOKEN-BALLOT "Maximal munch preserves `x>>y`, and the parser splits nested generic closers".

## Files opened while writing this module

Decision sources: `docs/decisions.md` (the sections cited above, found by heading and keyword
search), `ROADMAP.md` (introduction, phase B rows, slice 0 row), `docs/PHILOSOPHY.md` (headings and
the refusal list), `docs/grammar/README.md`, `docs/grammar/TOKEN-BALLOT.md`, and
`docs/grammar/slices-0-11.grammar` (sections `[0]` and `[1]`). Build plumbing only, to place and
build the module: `lakefile.toml`, `lean-toolchain`, `scripts/checks/root_inventory.txt`,
`scripts/checks/lib/stage_interfaces.sha256`, `scripts/checks/compiler/stage_controls.py`, parts
of `scripts/proofs/axioms.sh`, `scripts/proofs/lib.sh` and `scripts/proofs/trust_ban.sh`, the
import lines of `ConcreteSpecEvidence.lean`, the `kernel_rfl` tactic in
`ConcreteChecks/KernelRefl.lean`, and the file names under `ConcreteChecks/`. No file of
`ConcreteSpec/`, `Concrete/` or `ConcreteSpecEvidence/`, and no fixture file
(`docs/grammar/slice0-fixtures.json`, `docs/grammar/slice0-spec-review.md`), was opened.

Round 2 (review fixes) changed the syntax stage of this module: the malformed/unsupported split,
the token kinds the grammar table needs, `#[`, and integer values. Its writer had by then also
read, for the comparison module only, `ConcreteSpec/Spec/Slice0SourceSemantics.lean`, the UTF-8
judgments and AST of `ConcreteSpec/Spec/Surface0.lean`, `Borrow.isScalar`, the parser refusal
types of `ConcreteSpec/StageInterface.lean` and the kernel-evaluation section of
`Concrete/Driver/Registry.lean`. None of them describes the slice-0 syntax stage, and nothing
here is taken from them. For this module it additionally opened `docs/grammar/slices-0-11.grammar`
(all of it) and, of the draft grammar checker `docs/grammar/Check.lean`, its section reader and its
generic-closer rule (which nonterminals close generics); `generic closers` below cites that.

Round 3 (review fixes) moved the grammar table into `Grammar.lean` (sections 0 and 1 written from
decisions.md, no input generated from the existing specification, no embedded file), gave each
primitive type keyword its own terminal, and made tokens and lexical refusals carry their exact
end offsets. Its writer opened, for this module, decisions.md:1228-1274 and :1305-1550 (the
freeze table, the result-position table and the slice-0 and slice-1 grammar records) and
TOKEN-BALLOT's reservation table; for `Compare.lean` only, the slice-dating API of
`ConcreteSpec/Spec/GrammarData.lean` (`productionIds`, `ProductionRow.firstSlice`,
`ProductionId.render`). Nothing here is taken from `GrammarData`: `Grammar.lean`'s section 1
was written from the record and coincides with the generated section 1 as a set of rules, which
was compared afterwards.

The module lives under `ConcreteChecks/` instead of a new top-level `IndependentSpec/`:
`scripts/proofs/trust_ban.sh` fixes the lakefile's library set, and the `ConcreteChecks` library's
glob builds every file under that directory. It imports nothing from the existing specification
or compiler.

## Where the records leave a choice open

Each choice is marked `INTERPRETATION` at its definition. The comparison with the existing
specification reports every disagreement they cause.

1. Malformed versus unsupported [RP item 3, UNS] needs "a complete derivation in any slice".
   Only the slice 0 and 1 grammars are approved; sections 2–11 of [GR] are the compatibility
   draft of decided forms, edited where a decided record contradicts it (`Grammar.lean`). This
   semantics counts every section of [GR]: a token stream is derivable in slice `k` when the
   cumulative slice-`k` grammar derives it (a general context-free recognizer, `recognize`, with
   integer tokens of every form as `INTEGER`, and every keyword, the primitive type keywords
   included, as its own terminal). Then:
   * no slice derives it: `malformed` (`Parsed@1`) at the first token where no slice's grammar
     can continue, or the file's end;
   * the slice-0 grammar derives it and every integer is a plain decimal: eligible;
   * otherwise `required` is the least deriving slice, raised to 2 if an integer has a later form
     ([BAL item 11]); the witness is the earlier of the first token the slice-0 grammar cannot
     consume (`unsupported`, `AdmittedProduction@3`) and the first integer of a later form
     (`unsupportedLiteral`, `DecimalLiteral@1`). The table row `let Option {} = 1; return 0; }`
     fixes the first witness at `{` [RP table].
2. The records give no rule ID for shadowing, unused bindings or out-of-range literals, and do
   not place the unused-binding and literal-range checks in the stage order. This semantics puts
   all binder, read, reachability and return checks in surface preparation [RP item 4] and puts
   the literal-range, unused-binding and addition checks in Core checking, statement by
   statement; within a `let` the initializer's violations precede the binder's unused check.
3. Lexical details that [LIT] delegates to `Surface0.lean` instead of stating: the identifier
   shape, the comment's forbidden scalars, the string escape table. The choices are stated at
   `identStart`, `forbiddenInComment` and `stringEscape`.
4. Resource limits (`Slice0Rules.WithinLimit@1`) have no decided values here; this semantics
   has none.
5. Token spellings the table needs: `#[` is one token ([GR] terminal `#[`, [BAL item 5]
   "All attributes use `#[...]`"), and a lone `#` is unrecognized; `>>` stays one token and
   the recognizer splits it only where a generic-closing nonterminal (`TypeArgs`, `Generics`,
   `ImplTypeClose`, `ImplCapClose`, generic closers in `docs/grammar/Check.lean`) expects `>`.
-/

namespace ConcreteChecks.IndependentSpec.Slice0

/-! ## 1. Results -/

/-- Why a file is refused. Each reason names the decided rule ID it stands for, where the records
give one. -/
inductive Refusal where
  /-- `Slice0Rules.Lexed@2` [RP item 2]: invalid UTF-8, NUL, U+FEFF, an unrecognized character, a
  forbidden raw scalar in a literal or comment, an invalid escape, a malformed integer or an
  unterminated literal. -/
  | lexed
  /-- `Slice0Rules.Parsed@1` [RP item 3]: no complete derivation in any slice
  (INTERPRETATION 1). -/
  | malformed
  /-- `Slice0Rules.AdmittedProduction@3` [RP item 3, UNS]: a later slice derives the file (least
  admitting slice `required`); the witness is a production slice 0 does not have. -/
  | unsupported (required : Nat)
  /-- `Slice0Rules.DecimalLiteral@1` [RP item 3, CS0 "representable decimal literals"]: as
  `unsupported`, the witness an integer of a later form (prefix, separator or suffix). -/
  | unsupportedLiteral (required : Nat)
  /-- `Slice0Rules.EntryName@1` [RP item 4, G0]: the function must be `main`. -/
  | entryName
  /-- `Slice0Rules.UnreservedLocal@2` [BAL Q1, OD153]: a binder named `main`, a builtin type or
  an intrinsic. -/
  | reservedBinder
  /-- No rule ID recorded [OD67]: a binder reusing a visible local. -/
  | shadowedBinder
  /-- `Slice0Rules.LocalBound@1` [RP table]: a read of a name with no earlier binding. -/
  | unbound
  /-- `Slice0Rules.ReachableBody@1` [A23, RP item 4]: a statement after `return`. -/
  | unreachable
  /-- `Slice0Rules.Returns@1` [RP item 4]: the body can reach its closing brace. -/
  | noReturn
  /-- No rule ID recorded [CS0, OD62]: a binding that no later statement reads. -/
  | unusedBinding
  /-- No rule ID recorded [CS0 "representable decimal literals", "out-of-range literal refusal"]:
  a literal above 255. -/
  | literalRange
  /-- `Slice0Rules.AdditionFits@1` [G0, NHT, RP table]: on the checked route, an addition whose
  result, known before the run, exceeds 255. -/
  | additionFits
  deriving DecidableEq, Repr

/-- The two routes of [RP]. Both share the front end; only Core checking differs. -/
inductive Route where
  | checked
  | unchecked
  deriving DecidableEq, Repr

/-- What happens to one source file. -/
inductive Outcome where
  /-- Accepted; the run returns `code` from `main`, the process exit status [MAIN, CS0]. -/
  | exit (code : UInt8)
  /-- Accepted (unchecked route only); the run ends in trap `overflow` at the `+` starting at
  byte `pos` [TRAP, RP table "traps at runtime at `+` ... exit 134"]. -/
  | trap (pos : Nat)
  /-- Refused by the compiler [TRAP: exit 1], at the primary location starting at byte `pos`. -/
  | refused (why : Refusal) (pos : Nat)
  deriving DecidableEq, Repr

/-- A name or word as its list of Unicode code points. -/
abbrev Name := List Nat

/-- The code points of a string literal (for the word tables below). -/
def cs (s : String) : Name := s.toList.map Char.toNat

/-! ## 2. Encoding [RP item 2, R30, VETO]

The file is UTF-8. Decoding stops at the first ill-formed sequence (truncated, bad or unexpected
continuation, overlong, surrogate, above U+10FFFF), at a NUL or at a U+FEFF, anywhere in the
file. -/

/-- One decoded scalar and the byte offset where it starts. -/
structure Scalar where
  code : Nat
  pos : Nat
  deriving DecidableEq, Repr

/-- A continuation byte `10xxxxxx` within `[lo, hi]` (the Unicode well-formed byte table). -/
def contIn (b : UInt8) (lo hi : Nat) : Bool := lo ≤ b.toNat && b.toNat ≤ hi

/-- Accept a decoded scalar unless it is NUL or U+FEFF. -/
def scalarAllowed (c : Nat) : Bool := c != 0 && c != 0xFEFF

/-- Decode the bytes starting at offset `off`; the error is the offset of the first refused
sequence. -/
def decode (off : Nat) : List UInt8 → Except Nat (List Scalar)
  | [] => .ok []
  | b0 :: rest =>
    let x := b0.toNat
    if x < 0x80 then
      if scalarAllowed x then (decode (off + 1) rest).map (⟨x, off⟩ :: ·) else .error off
    else if 0xC2 ≤ x && x ≤ 0xDF then
      match rest with
      | b1 :: rest' =>
        if contIn b1 0x80 0xBF then
          let c := (x - 0xC0) * 64 + (b1.toNat - 0x80)
          (decode (off + 2) rest').map (⟨c, off⟩ :: ·)
        else .error off
      | [] => .error off
    else if 0xE0 ≤ x && x ≤ 0xEF then
      -- E0 excludes overlongs, ED excludes surrogates.
      let lo := if x == 0xE0 then 0xA0 else 0x80
      let hi := if x == 0xED then 0x9F else 0xBF
      match rest with
      | b1 :: b2 :: rest' =>
        if contIn b1 lo hi && contIn b2 0x80 0xBF then
          let c := (x - 0xE0) * 4096 + (b1.toNat - 0x80) * 64 + (b2.toNat - 0x80)
          if scalarAllowed c then (decode (off + 3) rest').map (⟨c, off⟩ :: ·) else .error off
        else .error off
      | _ => .error off
    else if 0xF0 ≤ x && x ≤ 0xF4 then
      -- F0 excludes overlongs, F4 excludes code points above U+10FFFF.
      let lo := if x == 0xF0 then 0x90 else 0x80
      let hi := if x == 0xF4 then 0x8F else 0xBF
      match rest with
      | b1 :: b2 :: b3 :: rest' =>
        if contIn b1 lo hi && contIn b2 0x80 0xBF && contIn b3 0x80 0xBF then
          let c := (x - 0xF0) * 262144 + (b1.toNat - 0x80) * 4096 + (b2.toNat - 0x80) * 64
            + (b3.toNat - 0x80)
          (decode (off + 4) rest').map (⟨c, off⟩ :: ·)
        else .error off
      | _ => .error off
    else .error off

/-! ## 3. Tokens [RP item 2, BAL, LIT, R30, R31] -/

/-- A token kind. Forms of later slices are tokens too: the lexer reserves every decided word
and spelling before its construct is admitted [BAL item 12, TOKEN-BALLOT "Reservation"]. -/
inductive Tok where
  /-- A reserved word [TOKEN-BALLOT reservation table]. -/
  | word (w : Name)
  /-- `_`, its own reserved token [BAL item 7]. -/
  | wildcard
  /-- An identifier [R31]. -/
  | ident (n : Name)
  /-- An integer literal and its value. `plain`: a decimal without prefix, separator or suffix,
  the only slice-0 form [CS0, ROW0]; the others are slice-2 forms [BAL item 11, LIT]. -/
  | integer (value : Nat) (plain : Bool)
  /-- A punctuation token [TOKEN-BALLOT "Other punctuation"]. -/
  | punct (p : Name)
  /-- A byte literal (slice 2) [LIT (a), BAL item 11]. -/
  | byte
  /-- A string literal [BAL item 11]. -/
  | string
  /-- A loop label `'name` (slice 4) [TOKEN-BALLOT]. -/
  | label
  deriving DecidableEq, Repr

/-- A token, its first byte `pos` and the offset `stop` just past its last byte. -/
structure Token where
  tok : Tok
  pos : Nat
  stop : Nat
  deriving DecidableEq, Repr

/-- Every reserved word at the pre-slice-2 lock [TOKEN-BALLOT reservation table]. `_` is
handled separately as `Tok.wildcard`. -/
def reservedWords : List Name :=
  ["fn", "let", "return", "u8",
   "struct", "move",
   "i8", "i16", "i32", "i64", "u16", "u32", "u64", "type",
   "if", "else", "mut", "true", "false", "bool", "Unit",
   "exact", "while", "from", "until", "for", "break", "continue",
   "Copy", "enum", "match",
   "borrow",
   "pub", "const", "mod", "import",
   "trait", "impl", "defer", "Self", "cap",
   "Fs", "Network", "Env", "Time", "Alloc", "Device", "Console", "Process", "Unsafe", "Entropy",
   "spec", "ghost", "assert", "assume", "by",
   "with", "char",
   "trusted",
   "extern", "kept"].map cs

/-- Punctuation of all decided slices, longest first so the scan is maximal munch
[TOKEN-BALLOT "Other punctuation", README "maximal munch for `>>`"]; the attribute opener is
the one token `#[` (INTERPRETATION 5). -/
def punctuation : List Name :=
  ["->", "::", "==", "=>", "&&", "||", "<<", ">>", "<=", ">=", "!=", "..", "#[",
   "(", ")", r"{", "}", "[", "]", ":", "=", ";", "+", ",", "-", "*", "/", "%",
   "&", "|", "^", "<", ">", "!", "~", "."].map cs

def isDigit (c : Nat) : Bool := 0x30 ≤ c && c ≤ 0x39
def isLower (c : Nat) : Bool := 0x61 ≤ c && c ≤ 0x7A
def isUpper (c : Nat) : Bool := 0x41 ≤ c && c ≤ 0x5A
def underscore : Nat := 0x5F

/-- INTERPRETATION 3. Identifiers are ASCII [R31]; this semantics takes the conventional shape
`[A-Za-z_][A-Za-z0-9_]*`. -/
def identStart (c : Nat) : Bool := isLower c || isUpper c || c == underscore
def identCont (c : Nat) : Bool := identStart c || isDigit c

/-- Whitespace: space, tab, LF, CR [RP item 2, VETO]. -/
def isSpace (c : Nat) : Bool := c == 0x20 || c == 0x09 || c == 0x0A || c == 0x0D

/-- Raw scalars refused inside a string [LIT, lexer approval (b)]: every control character
(tab and newline included), U+2028, U+2029 and the bidi controls. -/
def forbiddenInString (c : Nat) : Bool :=
  c < 0x20 || (0x7F ≤ c && c ≤ 0x9F) || c == 0x2028 || c == 0x2029
    || (0x202A ≤ c && c ≤ 0x202E) || (0x2066 ≤ c && c ≤ 0x2069)
    || c == 0x200E || c == 0x200F || c == 0x061C

/-- INTERPRETATION 3. Raw scalars refused inside a `//` comment: [RP item 2] says a comment can
hold a forbidden raw scalar and [LIT] permits TAB; this semantics refuses the string set less
TAB. LF and CR end the comment. -/
def forbiddenInComment (c : Nat) : Bool := c != 0x09 && forbiddenInString c

/-- The eight integer suffixes, allowed on every base [LIT (d)]. -/
def suffixes : List Name := ["i8", "i16", "i32", "i64", "u8", "u16", "u32", "u64"].map cs

/-- Digits with separators: nonempty, `_` only between digits [BAL item 11]. -/
def separatedOk (ds : List Nat) : Bool :=
  match ds with
  | [] => false
  | d :: _ =>
    d != underscore && ds.getLast? != some underscore
      && !((ds.zip ds.tail).any fun p => p.1 == underscore && p.2 == underscore)

/-- The value of digits (`0-9`, lowercase `a-f`) in base `base`. -/
def digitsValue (base : Nat) (ds : List Nat) : Nat :=
  ds.foldl (fun v d => base * v + (if isDigit d then d - 0x30 else d - 0x57)) 0

/-- Classify one numeric lexeme (a maximal run of identifier characters starting with a digit;
malformed adjacent text is one refused token [LIT]). -/
def classifyInteger (lexeme : List Nat) : Option Tok :=
  let base : Option (Nat × (Nat → Bool)) :=
    match lexeme with
    | 0x30 :: 0x78 :: _ => some (16, fun c => isDigit c || (0x61 ≤ c && c ≤ 0x66))  -- 0x
    | 0x30 :: 0x62 :: _ => some (2, fun c => c == 0x30 || c == 0x31)                -- 0b
    | 0x30 :: 0x6F :: _ => some (8, fun c => 0x30 ≤ c && c ≤ 0x37)                 -- 0o
    | _ => none
  match base with
  | some (radix, digit) =>
    let (ds, suffix) := (lexeme.drop 2).span fun c => digit c || c == underscore
    if separatedOk ds && (suffix.isEmpty || suffixes.contains suffix) then
      some (.integer (digitsValue radix (ds.filter (· != underscore))) false)
    else none
  | none =>
    let (ds, suffix) := lexeme.span fun c => isDigit c || c == underscore
    let digits := ds.filter (· != underscore)
    if !separatedOk ds || !(suffix.isEmpty || suffixes.contains suffix) then none
    -- A leading zero is refused, so no literal reads as octal [SURF, ROW0].
    else if digits.length > 1 && digits.head? == some 0x30 then none
    else some (.integer (digitsValue 10 digits) (!ds.contains underscore && suffix.isEmpty))

/-- INTERPRETATION 3. String escapes: `\n \t \r \0 \\ \"` and `\u{h…}` with one to six lowercase
hex digits naming a scalar value [BAL item 11, LIT]. Returns whether the body (between the
quotes) is valid. `state`: 0 normal, 1 after `\`, 2 after `\u`, 3 inside `\u{` with digits so far
`acc` (count `n`). -/
def stringBody : Nat → Nat → Nat → List Nat → Bool
  | 0, _, _, [] => true
  | _, _, _, [] => false
  | 0, _, _, c :: rest => !forbiddenInString c && (if c == 0x5C then stringBody 1 0 0 rest
                                                    else stringBody 0 0 0 rest)
  | 1, _, _, c :: rest =>
    if c == 0x6E || c == 0x74 || c == 0x72 || c == 0x30 || c == 0x5C || c == 0x22 then
      stringBody 0 0 0 rest
    else if c == 0x75 then stringBody 2 0 0 rest
    else false
  | 2, _, _, c :: rest => c == 0x7B && stringBody 3 0 0 rest
  | _, acc, n, c :: rest =>
    if c == 0x7D then
      n ≥ 1 && acc ≤ 0x10FFFF && !(0xD800 ≤ acc && acc ≤ 0xDFFF) && stringBody 0 0 0 rest
    else if isDigit c then n < 6 && stringBody 3 (16 * acc + (c - 0x30)) (n + 1) rest
    else if 0x61 ≤ c && c ≤ 0x66 then n < 6 && stringBody 3 (16 * acc + (c - 0x57)) (n + 1) rest
    else false

/-- Split a string after its opening quote into its body and the rest after the closing quote,
honouring `\"`. `none` if unterminated. -/
def splitString : Bool → List Scalar → Option (List Nat × List Scalar)
  | _, [] => none
  | escaped, s :: rest =>
    if !escaped && s.code == 0x22 then some ([], rest)
    else (splitString (!escaped && s.code == 0x5C) rest).map fun (b, r) => (s.code :: b, r)

/-- After a `'`: a byte literal `'c'` (printable ASCII other than `'` and `\`), `'\e'` with one
of the six escapes `\n \t \r \0 \\ \'` [LIT (a)], or `'\xhh'` (slice 2, lowercase) [BAL item 11];
or a label `'name` [TOKEN-BALLOT slice 4]. Returns the token and the rest, or `none` if
malformed. -/
def afterQuote (s : List Scalar) : Option (Tok × List Scalar) :=
  let lowerHex (c : Nat) := isDigit c || (0x61 ≤ c && c ≤ 0x66)
  match s.map (·.code), s with
  | 0x5C :: e :: 0x27 :: _, _ :: _ :: _ :: rest =>
    if e == 0x6E || e == 0x74 || e == 0x72 || e == 0x30 || e == 0x5C || e == 0x27 then
      some (.byte, rest)
    else none
  | 0x5C :: 0x78 :: h1 :: h2 :: 0x27 :: _, _ :: _ :: _ :: _ :: _ :: rest =>
    if lowerHex h1 && lowerHex h2 then some (.byte, rest) else none
  | c :: 0x27 :: _, _ :: _ :: rest =>
    if 0x20 ≤ c && c ≤ 0x7E && c != 0x27 && c != 0x5C then some (.byte, rest) else none
  | c :: _, _ =>
    if identStart c then some (.label, s.dropWhile fun x => identCont x.code) else none
  | _, _ => none

/-- The number of UTF-8 bytes of a scalar. -/
def byteLength (c : Nat) : Nat :=
  if c < 0x80 then 1 else if c < 0x800 then 2 else if c < 0x10000 then 3 else 4

/-- The offset where the scalars `rest` start: the first one's offset, or `eof` (the file's
length) if none is left. -/
def startOf (eof : Nat) (rest : List Scalar) : Nat := (rest.head?.map (·.pos)).getD eof

/-- After a `'` that starts no byte literal or label (`afterQuote` is `none`): the offset of the
scalar where the byte-literal forms `'c'`, `'\e'` and `'\xhh'` stop matching, or `eof` where the
input ends first. -/
def quoteFailure (eof : Nat) (s : List Scalar) : Nat :=
  let offset (k : Nat) : Nat := startOf eof (s.drop k)
  let lowerHex (c : Nat) := isDigit c || (0x61 ≤ c && c ≤ 0x66)
  match s.map (·.code) with
  | 0x5C :: 0x78 :: rest =>
    if !(rest.head?.any lowerHex) then offset 2
    else if !((rest.drop 1).head?.any lowerHex) then offset 3
    else offset 4
  | 0x5C :: e :: _ =>
    if e == 0x6E || e == 0x74 || e == 0x72 || e == 0x30 || e == 0x5C || e == 0x27 then offset 2
    else offset 1
  | [0x5C] => offset 1
  | c :: _ => if 0x20 ≤ c && c ≤ 0x7E && c != 0x27 && c != 0x5C then offset 1 else offset 0
  | [] => eof

/-- Tokenize decoded scalars of a file of `eof` bytes. A refusal is the extent `[start, stop)` of
the bytes this lexer examined to refuse, the deciding one included, with offset `eof` standing
for the end of the file: a forbidden comment scalar; a numeric lexeme (the maximal run of
identifier characters) and the byte that ends it; a string literal through its closing quote, or
through the end of the file if unterminated; a `'` through the scalar where the byte-literal
forms stop matching (`quoteFailure`); an unrecognized character. Every round consumes at least one
scalar, so `lex` gives `s.length + 1` rounds and never reaches the `0` case. That argument is
informal: it is not a Lean theorem here. -/
def lexLoop (eof : Nat) : Nat → List Scalar → List Token → Except (Nat × Nat) (List Token)
  | _, [], acc => .ok acc.reverse
  | 0, s :: _, _ => .error (s.pos, s.pos + byteLength s.code)
  | fuel + 1, s :: rest, acc =>
    let c := s.code
    if isSpace c then lexLoop eof fuel rest acc
    -- `//` comments, ended by LF or CR [R30, VETO].
    else if c == 0x2F && (rest.head?.map (·.code)) == some 0x2F then
      let (body, after) := rest.tail.span fun x => x.code != 0x0A && x.code != 0x0D
      match body.find? (fun x => forbiddenInComment x.code) with
      | some bad => .error (bad.pos, bad.pos + byteLength bad.code)
      | none => lexLoop eof fuel after acc
    else if identStart c then
      let (lexeme, after) := (s :: rest).span fun x => identCont x.code
      let w := lexeme.map (·.code)
      let tok := if w == [underscore] then Tok.wildcard
        else if reservedWords.contains w then Tok.word w else Tok.ident w
      lexLoop eof fuel after (⟨tok, s.pos, startOf eof after⟩ :: acc)
    else if isDigit c then
      let (lexeme, after) := (s :: rest).span fun x => identCont x.code
      match classifyInteger (lexeme.map (·.code)) with
      | some tok => lexLoop eof fuel after (⟨tok, s.pos, startOf eof after⟩ :: acc)
      | none => .error (s.pos, startOf eof after + 1)
    else if c == 0x22 then
      match splitString false rest with
      | some (body, after) =>
        if stringBody 0 0 0 body then
          lexLoop eof fuel after (⟨.string, s.pos, startOf eof after⟩ :: acc)
        else .error (s.pos, startOf eof after)
      | none => .error (s.pos, eof + 1)
    else if c == 0x27 then
      match afterQuote rest with
      | some (tok, after) => lexLoop eof fuel after (⟨tok, s.pos, startOf eof after⟩ :: acc)
      | none => .error (s.pos, quoteFailure eof rest + 1)
    else
      let codes := (s :: rest).map (·.code)
      match punctuation.find? (fun p => p.isPrefixOf codes) with
      | some p =>
        -- Punctuation is ASCII: one byte per scalar.
        lexLoop eof fuel ((s :: rest).drop p.length) (⟨.punct p, s.pos, s.pos + p.length⟩ :: acc)
      | none => .error (s.pos, s.pos + byteLength c)

def lex (eof : Nat) (s : List Scalar) : Except (Nat × Nat) (List Token) :=
  lexLoop eof (s.length + 1) s []

/-! ## 4. Syntax [G0, grammar section `[0]`]

```
Program := fn IDENT ( ) -> u8 { Body }
Body    := let IDENT : u8 = Expr ; Body | return Expr ; Body | (nothing)
Expr    := Atom (+ Atom)*
Atom    := INTEGER | IDENT | ( Expr )
```

`+` associates to the left (INTERPRETATION: the grammar is a recognizer; for unsigned addition
the outcome does not depend on association, only the trap location does). `INTEGER` is an integer
token of any form; slice eligibility judges the form afterwards (`syntaxStage`). -/

inductive Expr where
  | lit (value : Nat) (pos : Nat)
  | read (n : Name) (pos : Nat)
  | add (l r : Expr) (pos : Nat)
  deriving DecidableEq, Repr

inductive Stmt where
  /-- `let name: u8 = rhs;` starting at `start`, binder at `nameAt`. -/
  | bind (name : Name) (nameAt : Nat) (rhs : Expr) (start : Nat)
  /-- `return rhs;` starting at `start`. -/
  | ret (rhs : Expr) (start : Nat)
  deriving DecidableEq, Repr

structure Program where
  name : Name
  nameAt : Nat
  body : List Stmt
  /-- The offset of the body's closing brace. -/
  close : Nat
  deriving DecidableEq, Repr

def Stmt.start : Stmt → Nat
  | .bind _ _ _ s => s
  | .ret _ s => s

/-- A parse error is the offset of the first token the grammar cannot consume, or the file's
length for a premature end [RP item 3: "zero-width physical EOF"]. -/
abbrev Parse (α : Type) := List Token → Except Nat (α × List Token)

def here (eof : Nat) : List Token → Nat
  | [] => eof
  | t :: _ => t.pos

def expect (eof : Nat) (tok : Tok) : Parse Nat
  | t :: ts => if t.tok == tok then .ok (t.pos, ts) else .error t.pos
  | [] => .error eof

def p (s : String) : Tok := .punct (cs s)
def kw (s : String) : Tok := .word (cs s)

mutual
/-- `Atom`. Each call is given fuel; every nesting level consumes a token. -/
def parseAtom (eof : Nat) : Nat → Parse Expr
  | 0, ts => .error (here eof ts)
  | _, [] => .error eof
  | fuel + 1, t :: ts =>
    match t.tok with
    | .integer v _ => .ok (.lit v t.pos, ts)
    | .ident n => .ok (.read n t.pos, ts)
    | .punct q =>
      if q == cs "(" then
        match parseExpr eof fuel ts with
        | .ok (e, ts') => (expect eof (p ")") ts').map fun (_, r) => (e, r)
        | .error e => .error e
      else .error t.pos
    | _ => .error t.pos

/-- `Expr`: an atom then `(+ Atom)*`. -/
def parseExpr (eof : Nat) : Nat → Parse Expr
  | 0, ts => .error (here eof ts)
  | fuel + 1, ts =>
    match parseAtom eof fuel ts with
    | .ok (a, ts') => parseMore eof fuel a ts'
    | .error e => .error e

/-- `(+ Atom)*` after `lhs`, folding to the left. -/
def parseMore (eof : Nat) : Nat → Expr → Parse Expr
  | 0, _, ts => .error (here eof ts)
  | fuel + 1, lhs, ts =>
    match ts with
    | t :: rest =>
      if t.tok == p "+" then
        match parseAtom eof fuel rest with
        | .ok (b, ts') => parseMore eof fuel (.add lhs b t.pos) ts'
        | .error e => .error e
      else .ok (lhs, ts)
    | [] => .ok (lhs, [])
end

/-- `Body`, up to and including its closing brace; returns the statements and the brace's
offset. -/
def parseBody (eof : Nat) : Nat → List Token → Except Nat (List Stmt × Nat × List Token)
  | 0, ts => .error (here eof ts)
  | fuel + 1, ts =>
    match ts with
    | t :: rest =>
      if t.tok == kw "let" then
        match rest with
        | ⟨.ident n, nAt, _⟩ :: rest1 => do
          let (_, r) ← expect eof (p ":") rest1
          let (_, r) ← expect eof (kw "u8") r
          let (_, r) ← expect eof (p "=") r
          let (e, r) ← parseExpr eof fuel r
          let (_, r) ← expect eof (p ";") r
          let (body, close, r) ← parseBody eof fuel r
          pure (.bind n nAt e t.pos :: body, close, r)
        | _ => .error (here eof rest)
      else if t.tok == kw "return" then do
        let (e, r) ← parseExpr eof fuel rest
        let (_, r) ← expect eof (p ";") r
        let (body, close, r) ← parseBody eof fuel r
        pure (.ret e t.pos :: body, close, r)
      else if t.tok == p "}" then .ok ([], t.pos, rest)
      else .error t.pos
    | [] => .error eof

/-- `Program`, which must consume every token (a trailing token is malformed [RP item 3]).
Every level of `parseBody`, `parseExpr`, `parseAtom` and `parseMore` either consumes a token or
is a `parseExpr` → `parseAtom` step directly after one, so `2 · tokens + 2` fuel suffices. That
argument is informal: it is not a Lean theorem here. -/
def parse (eof : Nat) (ts : List Token) : Except Nat Program := do
  let (_, r) ← expect eof (kw "fn") ts
  match r with
  | ⟨.ident n, nAt, _⟩ :: r => do
    let (_, r) ← expect eof (p "(") r
    let (_, r) ← expect eof (p ")") r
    let (_, r) ← expect eof (p "->") r
    let (_, r) ← expect eof (kw "u8") r
    let (_, r) ← expect eof (p r"{") r
    let (body, close, r) ← parseBody eof (2 * r.length + 2) r
    match r with
    | [] => pure ⟨n, nAt, body, close⟩
    | t :: _ => .error t.pos
  | _ => .error (here eof r)

/-! ## 5. Derivability in any slice [RP item 3, UNS, GR]

A file the slice-0 grammar refuses is malformed only if no slice derives it. The grammar of
every slice is the cumulative table [GR] (`Grammar.text`); `recognize` is a general
context-free recognizer (Earley's, with nullable completion at prediction), so the answer does
not depend on a property of the table such as LL(1). -/

/-- The production table [GR]. -/
def grammarText : String := Grammar.text

/-- A symbol of the table: `@Name` is a nonterminal, any other word a terminal. -/
inductive Sym where
  | t (spelling : String)
  | n (name : String)
  deriving DecidableEq, Repr

structure Rule where
  lhs : String
  rhs : List Sym
  deriving DecidableEq, Repr

def words (line : String) : List String := (line.splitOn " ").filter (· != "")

/-- `[k]` with `k` decimal. -/
def sectionHeader? (w : String) : Option Nat :=
  match w.toList with
  | '[' :: rest =>
    match rest.reverse with
    | ']' :: ds =>
      if !ds.isEmpty && ds.all Char.isDigit then
        some (ds.reverse.foldl (fun v c => 10 * v + (c.toNat - 0x30)) 0)
      else none
    | _ => none
  | _ => none

/-- The table's sections in order, or `none` if a line is neither blank, a `#` comment, the next
section header nor a production `Lhs = symbols`. -/
def parseTable (text : String) : Option (List (List Rule)) :=
  let step (acc : Option (List (List Rule))) (line : String) : Option (List (List Rule)) :=
    acc.bind fun secs =>
      match words line with
      | [] => some secs
      | "#" :: _ => some secs
      | [w] =>
        if sectionHeader? w == some secs.length then some (secs ++ [[]]) else none
      | lhs :: "=" :: rhs =>
        match secs.reverse with
        | last :: earlier =>
          let sym (w : String) : Sym := if w.startsWith "@" then .n w else .t w
          some ((last ++ [⟨"@" ++ lhs, rhs.map sym⟩]) :: earlier).reverse
        | [] => none
      | _ => none
  (text.splitOn "\n").foldl step (some [])

def table : List (List Rule) := (parseTable grammarText).getD []

/-- The cumulative grammar of slice `k`: each section replaces the earlier rules of every
left-hand side it mentions and adds the rest [GR, README]. -/
def sliceRules (k : Nat) : List Rule :=
  (table.take (k + 1)).foldl (fun acc sec =>
    let lhss := sec.map (·.lhs)
    acc.filter (fun r => !lhss.contains r.lhs) ++ sec) []

/-- A compiled symbol: a terminal, or a nonterminal by index. -/
inductive CSym where
  | t (spelling : String)
  | n (index : Nat)
  deriving Inhabited

/-- A grammar ready for recognition. Rule `i` has left side `lhs[i]` and right side `rhs[i]`;
`dotBase[i] + d` numbers the dotted rule `(i, d)`. -/
structure Grammar where
  lhs : Array Nat
  rhs : Array (Array CSym)
  byLhs : Array (List Nat)
  nullable : Array Bool
  closer : Array Bool
  start : Nat
  dotBase : Array Nat
  dots : Nat
  deriving Inhabited

/-- Generic-closing nonterminals (INTERPRETATION 5). -/
def closers : List String := ["@TypeArgs", "@Generics", "@ImplTypeClose", "@ImplCapClose"]

def compile (rules : List Rule) : Grammar :=
  let names := ("@Program" :: rules.map (·.lhs) ++
    rules.flatMap fun r => r.rhs.filterMap fun | .n s => some s | .t _ => none).eraseDups
  let idx (s : String) : Nat := (names.findIdx? (· == s)).getD 0
  let lhs := (rules.map fun r => idx r.lhs).toArray
  let rhs := (rules.map fun r =>
    (r.rhs.map fun | .t s => CSym.t s | .n s => CSym.n (idx s)).toArray).toArray
  let byLhs := ((List.range names.length).map fun a =>
    (List.range rules.length).filter fun i => lhs[i]! == a).toArray
  -- Nullable nonterminals: the least fixed point, reached within one round per nonterminal.
  let round (nul : Array Bool) : Array Bool :=
    (List.range rules.length).foldl (fun acc i =>
      if rhs[i]!.all (fun | .n a => acc[a]! | .t _ => false) then acc.set! lhs[i]! true
      else acc) nul
  let nullable := Nat.repeat round (names.length + 1) (Array.replicate names.length false)
  let dotBase := (rules.foldl (fun (acc : List Nat × Nat) r => (acc.2 :: acc.1, acc.2 + r.rhs.length + 1))
    ([], 0)).1.reverse.toArray
  { lhs, rhs, byLhs, nullable,
    closer := (names.map closers.contains).toArray,
    start := 0, dotBase,
    dots := rules.foldl (fun n r => n + r.rhs.length + 1) 0 }

/-- The twelve cumulative grammars, slices 0 to 11. -/
def grammars : Array Grammar := ((List.range 12).map fun k => compile (sliceRules k)).toArray

/-- The recognizer's input: a token's terminal, or one half of a `>>` (INTERPRETATION 5). -/
inductive Part where
  | whole
  | first
  | second
  deriving DecidableEq, Inhabited

structure Sub where
  terminal : String
  pos : Nat
  part : Part
  deriving Inhabited

def nameString (n : Name) : String := n.foldl (fun s c => s.push (Char.ofNat c)) ""

/-- The table's terminal for a token: every reserved word, each primitive type keyword included,
is its own terminal (`Grammar.lean`, edit 1). -/
def terminal : Tok → String
  | .word w => nameString w
  | .wildcard => "WILDCARD"
  | .ident _ => "IDENT"
  | .integer _ _ => "INTEGER"
  | .punct q => nameString q
  | .byte => "BYTE"
  | .string => "STRING"
  | .label => "LABEL"

/-- The recognizer's input for a terminal map `term` (`>>` as two halves). -/
def subsWith (term : Tok → String) (toks : List Token) : Array Sub :=
  (toks.flatMap fun t =>
    if t.tok == .punct (cs ">>") then [⟨">>", t.pos, .first⟩, ⟨">>", t.pos + 1, .second⟩]
    else [⟨term t.tok, t.pos, .whole⟩]).toArray

/-- An Earley item: rule, dot, origin. -/
structure Item where
  rule : Nat
  dot : Nat
  origin : Nat
  deriving Inhabited

/-- One Earley set: its items in order of addition, the origins seen per dotted rule, the items
waiting per nonterminal and the nonterminals predicted. -/
structure Chart where
  items : Array Item
  seen : Array (List Nat)
  waiting : Array (List Item)
  predicted : Array Bool
  deriving Inhabited

def Chart.empty (g : Grammar) : Chart :=
  ⟨#[], Array.replicate g.dots [], Array.replicate g.nullable.size [],
    Array.replicate g.nullable.size false⟩

def Chart.add (g : Grammar) (c : Chart) (it : Item) : Chart :=
  let key := g.dotBase[it.rule]! + it.dot
  if c.seen[key]!.contains it.origin then c
  else
    let c := { c with items := c.items.push it, seen := c.seen.modify key (it.origin :: ·) }
    match g.rhs[it.rule]![it.dot]? with
    | some (.n a) => { c with waiting := c.waiting.modify a (it :: ·) }
    | _ => c

/-- Close set `i` under prediction and completion, and scan its terminals into later sets. A set
holds at most `g.dots * (i + 1)` items, which bounds the loop. -/
def closeSet (g : Grammar) (subs : Array Sub) (sets : Array Chart) (i : Nat) : Array Chart :=
  Id.run do
    let mut sets := sets
    let mut k := 0
    for _ in [0:g.dots * (i + 1) + 1] do
      if k ≥ sets[i]!.items.size then break
      let it := sets[i]!.items[k]!
      k := k + 1
      match g.rhs[it.rule]![it.dot]? with
      | none =>
        -- Completion. An origin `i` completes a nullable nonterminal, already advanced over at
        -- prediction.
        if it.origin < i then
          for w in sets[it.origin]!.waiting[g.lhs[it.rule]!]! do
            sets := sets.modify i (·.add g { w with dot := w.dot + 1 })
      | some (.n a) =>
        if !sets[i]!.predicted[a]! then
          sets := sets.modify i fun c => { c with predicted := c.predicted.set! a true }
          for r in g.byLhs[a]! do
            sets := sets.modify i (·.add g ⟨r, 0, i⟩)
        if g.nullable[a]! then
          sets := sets.modify i (·.add g { it with dot := it.dot + 1 })
      | some (.t s) =>
        match subs[i]? with
        | none => pure ()
        | some sub =>
          let next := { it with dot := it.dot + 1 }
          let closes := g.closer[g.lhs[it.rule]!]!
          match sub.part with
          | .whole => if s == sub.terminal then sets := sets.modify (i + 1) (·.add g next)
          | .first =>
            if s == ">>" then sets := sets.modify (i + 2) (·.add g next)
            if s == ">" && closes then sets := sets.modify (i + 1) (·.add g next)
          | .second => if s == ">" && closes then sets := sets.modify (i + 1) (·.add g next)
    return sets

/-- What one grammar does with the input. -/
inductive Recognition where
  /-- The grammar derives the whole input. -/
  | derives
  /-- It does not; `reach` is the longest prefix (in input positions) the grammar can extend to a
  sentence: the position of the first unexpected token, or the input's length for its end. -/
  | stops (reach : Nat)
  deriving DecidableEq, Repr

def recognize (g : Grammar) (subs : Array Sub) : Recognition := Id.run do
  let n := subs.size
  let mut sets := Array.replicate (n + 1) (Chart.empty g)
  sets := sets.modify 0 fun c =>
    g.byLhs[g.start]!.foldl (fun c r => c.add g ⟨r, 0, 0⟩)
      { c with predicted := c.predicted.set! g.start true }
  for i in [0:n + 1] do
    sets := closeSet g subs sets i
  let done := sets[n]!.items.any fun it =>
    g.lhs[it.rule]! == g.start && it.dot == g.rhs[it.rule]!.size && it.origin == 0
  if done then return .derives
  return .stops ((List.range (n + 1)).foldl (fun m i => if sets[i]!.items.size > 0 then i else m) 0)
/-- Over the grammars `gs` in order (slices 0, 1, …): the least slice deriving the input, or the
furthest position any slice reaches. -/
inductive AnySlice where
  | least (slice : Nat)
  | stops (reach : Nat)
  deriving DecidableEq, Repr

def anySlice (gs : Array Grammar) (subs : Array Sub) : AnySlice :=
  (List.range gs.size).foldl (fun acc k =>
    match acc with
    | .least _ => acc
    | .stops m =>
      match recognize gs[k]! subs with
      | .derives => .least k
      | .stops j => .stops (max m j)) (.stops 0)

/-- The first integer token of a later form. -/
def firstLaterInteger (toks : List Token) : Option Nat :=
  (toks.find? fun t => match t.tok with | .integer _ false => true | _ => false).map (·.pos)

/-- The parser stage and slice eligibility [RP item 3, UNS] (INTERPRETATION 1), for grammars
`gs` read through the terminal map `term`. The slice-0 grammar is `parse`; the other slices are
consulted only when it refuses. -/
def syntaxStageWith (gs : Array Grammar) (term : Tok → String) (eof : Nat) (toks : List Token) :
    Except (Refusal × Nat) Program :=
  match parse eof toks with
  | .ok prog =>
    match firstLaterInteger toks with
    | some q => .error (.unsupportedLiteral 2, q)
    | none => .ok prog
  | .error p0 =>
    let subs := subsWith term toks
    match anySlice gs subs with
    | .stops j => .error (.malformed, (subs[j]?.map (·.pos)).getD eof)
    | .least k =>
      match firstLaterInteger toks with
      | some q => if q < p0 then .error (.unsupportedLiteral (max k 2), q)
        else .error (.unsupported (max k 2), p0)
      | none => .error (.unsupported k, p0)

/-- The syntax stage of this semantics: the twelve grammars of [GR]. -/
def syntaxStage : Nat → List Token → Except (Refusal × Nat) Program :=
  syntaxStageWith grammars terminal

/-! ## 6. Surface preparation [RP item 4, G0, A23, OD67, OD153, BAL Q1] -/

/-- Builtin type names other than the primitive keywords (which lex as reserved words)
[TOKEN-BALLOT "Builtin names by first consumer", last paragraph]. -/
def builtinTypeNames : List Name :=
  ["Option", "Result", "ArithmeticError", "OutOfRange", "Destroy", "StaticStr", "StdIn",
   "StdOut", "StdErr", "Heap", "HeapArray", "Vec", "String", "f32", "f64"].map cs

/-- Intrinsic names [TOKEN-BALLOT intrinsic table]; `alloc_array`, `free_array`, `vec_pop` and
`string_length` are released [A23 answer 2, November 24 clarification]. -/
def intrinsicNames : List Name :=
  ["abort", "widen", "wrapping_add", "wrapping_sub", "wrapping_mul", "saturating_add",
   "saturating_sub", "saturating_mul", "truncate", "reinterpret", "discard", "checked_add",
   "checked_sub", "checked_mul", "checked_div", "checked_rem", "checked_shl", "checked_shr",
   "checked_neg", "try_convert", "destroy", "byte_at", "alloc", "read_owned", "sizeof",
   "alignof", "get_args", "trunc", "round", "floor", "ceil", "string_concat", "string_slice",
   "string_substr", "string_trim", "int_to_string", "bool_to_string", "float_to_string",
   "string_push_char", "string_append", "string_append_int", "string_append_bool",
   "string_reserve"].map cs

/-- A local binder may name neither `main`, a builtin type nor an intrinsic [BAL Q1]. -/
def reservedBinder (n : Name) : Bool :=
  n == cs "main" || builtinTypeNames.contains n || intrinsicNames.contains n

/-- The first read (in source order) of a name not in `bound`. -/
def firstUnbound (bound : List Name) : Expr → Option Nat
  | .lit _ _ => none
  | .read n pos => if bound.contains n then none else some pos
  | .add l r _ => (firstUnbound bound l).or (firstUnbound bound r)

/-- The single left-to-right pass over the body. -/
def prepareBody (close : Nat) : List Name → Bool → List Stmt → Option (Refusal × Nat)
  | _, returned, [] => if returned then none else some (.noReturn, close)
  | bound, returned, s :: rest =>
    if returned then some (.unreachable, s.start)
    else match s with
      | .bind n nAt rhs _ =>
        if reservedBinder n then some (.reservedBinder, nAt)
        else if bound.contains n then some (.shadowedBinder, nAt)
        else match firstUnbound bound rhs with
          | some pos => some (.unbound, pos)
          | none => prepareBody close (bound ++ [n]) false rest
      | .ret rhs _ =>
        match firstUnbound bound rhs with
        | some pos => some (.unbound, pos)
        | none => prepareBody close bound true rest

def prepare (prog : Program) : Option (Refusal × Nat) :=
  if prog.name != cs "main" then some (.entryName, prog.nameAt)
  else prepareBody prog.close [] false prog.body

/-! ## 7. Core checking [RP item 4, CS0, G0, NHT, OD62]

Statements left to right. In each statement, the initializer's literals and (checked route)
additions are judged in evaluation order; then a binder that no later statement reads is
refused (INTERPRETATION 2). Values are exact naturals: every slice-0 value is known before the
run, so "overflow that is known before the program runs" is every overflow [G0]. -/

/-- Read a bound value. -/
def lookup (env : List (Name × Nat)) (n : Name) : Nat := ((env.find? (·.1 == n)).map (·.2)).getD 0

/-- Judge an initializer: its exact value, or the first violation. -/
def checkExpr (route : Route) (env : List (Name × Nat)) : Expr → Except (Refusal × Nat) Nat
  | .lit v pos => if v ≤ 255 then .ok v else .error (.literalRange, pos)
  | .read n _ => .ok (lookup env n)
  | .add l r pos => do
    let a ← checkExpr route env l
    let b ← checkExpr route env r
    if route == .checked && a + b > 255 then .error (.additionFits, pos) else pure (a + b)

/-- Whether `n` is read anywhere in `stmts`. -/
def Expr.reads (n : Name) : Expr → Bool
  | .lit _ _ => false
  | .read m _ => m == n
  | .add l r _ => l.reads n || r.reads n

def Stmt.rhs : Stmt → Expr
  | .bind _ _ e _ => e
  | .ret e _ => e

def coreBody (route : Route) : List (Name × Nat) → List Stmt → Option (Refusal × Nat)
  | _, [] => none
  | env, s :: rest =>
    match checkExpr route env s.rhs with
    | .error r => some r
    | .ok v =>
      match s with
      | .bind n nAt _ _ =>
        if rest.any (fun t => t.rhs.reads n) then coreBody route ((n, v) :: env) rest
        else some (.unusedBinding, nAt)
      | .ret _ _ => coreBody route env rest

def core (route : Route) (prog : Program) : Option (Refusal × Nat) := coreBody route [] prog.body

/-! ## 8. Running an accepted program [CS0, TRAP, NHT]

`+` is checked: a sum above 255 ends the run in trap `overflow` at that `+`. -/

def evalExpr (env : List (Name × Nat)) : Expr → Except Nat Nat
  | .lit v _ => .ok v
  | .read n _ => .ok (lookup env n)
  | .add l r pos => do
    let a ← evalExpr env l
    let b ← evalExpr env r
    if a + b > 255 then .error pos else pure (a + b)

/-- Run the statements; the first `return` ends the run. -/
def evalBody : List (Name × Nat) → List Stmt → Outcome
  | _, [] => .exit 0  -- unreachable for prepared programs (`Returns@1`)
  | env, .bind n _ rhs _ :: rest =>
    match evalExpr env rhs with
    | .ok v => evalBody ((n, v) :: env) rest
    | .error pos => .trap pos
  | env, .ret rhs _ :: _ =>
    match evalExpr env rhs with
    | .ok v => .exit (UInt8.ofNat v)
    | .error pos => .trap pos

/-! ## 9. The whole semantics -/

/-- The front end both routes share [RP item 1], in stage order: encoding and tokens, syntax and
slice eligibility, surface preparation. -/
def front (src : List UInt8) : Except (Refusal × Nat) Program :=
  match decode 0 src with
  | .error pos => .error (.lexed, pos)
  | .ok scalars =>
    match lex src.length scalars with
    | .error (pos, _) => .error (.lexed, pos)
    | .ok toks =>
      match syntaxStage src.length toks with
      | .error r => .error r
      | .ok prog =>
        match prepare prog with
        | some r => .error r
        | none => .ok prog

/-- Source bytes to outcome: the front end, Core checking on the route, then the run. -/
def run (route : Route) (src : List UInt8) : Outcome :=
  match front src with
  | .error (why, pos) => .refused why pos
  | .ok prog =>
    match core route prog with
    | some (why, pos) => .refused why pos
    | none => evalBody [] prog.body

/-- ASCII source text as bytes (the examples below are ASCII). -/
def ascii (s : String) : List UInt8 := s.toList.map fun c => UInt8.ofNat c.toNat

end ConcreteChecks.IndependentSpec.Slice0

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas `Slice0Properties` and `Agreement` use, once. `eq_1`
-- realizes every `eq_<n>` and `eq_def`.
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.Stmt.rhs.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.checkExpr.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.coreBody.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.evalBody.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.evalExpr.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.decode.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.decode.induct
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.decode._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.contIn.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.scalarAllowed.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.lookup.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.firstUnbound.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.prepareBody.eq_1
