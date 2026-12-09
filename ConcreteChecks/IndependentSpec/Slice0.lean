/-!
# An independent semantics of slice 0

This module is a second semantics of slice 0. It was written from the decision records
alone, without reading the existing specification's semantics or the compiler. Its purpose
is to catch a specification that misreads the language decisions (owner, 2026-12-09). It
imports only Lean core.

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

The module lives under `ConcreteChecks/` instead of a new top-level `IndependentSpec/`:
`scripts/proofs/trust_ban.sh` fixes the lakefile's library set, and the `ConcreteChecks` library's
glob builds every file under that directory. It still imports only Lean core.

## Where the records leave a choice open

Each choice is marked `INTERPRETATION` at its definition. The comparison with the existing
specification reports every disagreement they cause.

1. Malformed versus unsupported [RP item 3] needs "a complete derivation in any slice". Only the
   slice 0 and 1 grammars are approved; slices 2–11 are drafts. This semantics therefore merges
   `Slice0Rules.Parsed@1`, `Slice0Rules.AdmittedProduction@3` and `Slice0Rules.DecimalLiteral@1`
   into one parser-stage reason, `syntax`, located at the first token the slice-0 grammar cannot
   consume.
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
  /-- `Slice0Rules.Parsed@1`, `Slice0Rules.AdmittedProduction@3` or `Slice0Rules.DecimalLiteral@1`
  [RP item 3], merged (INTERPRETATION 1). -/
  | syntax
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
def admit (c : Nat) : Bool := c != 0 && c != 0xFEFF

/-- Decode the bytes starting at offset `off`; the error is the offset of the first refused
sequence. -/
def decode (off : Nat) : List UInt8 → Except Nat (List Scalar)
  | [] => .ok []
  | b0 :: rest =>
    let x := b0.toNat
    if x < 0x80 then
      if admit x then (decode (off + 1) rest).map (⟨x, off⟩ :: ·) else .error off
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
          if admit c then (decode (off + 3) rest').map (⟨c, off⟩ :: ·) else .error off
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
  /-- A plain decimal literal: no prefix, separator or suffix [CS0, ROW0]. -/
  | decimal (value : Nat)
  /-- A well-formed integer of a later slice: prefixed, separated or suffixed [BAL item 11, LIT]. -/
  | laterInteger
  /-- A punctuation token [TOKEN-BALLOT "Other punctuation"]. -/
  | punct (p : Name)
  /-- A byte literal, string literal or loop label (slices 2, 11, 4). -/
  | laterLiteral
  deriving DecidableEq, Repr

structure Token where
  tok : Tok
  pos : Nat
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
[TOKEN-BALLOT "Other punctuation", README "maximal munch for `>>`"]. -/
def punctuation : List Name :=
  ["->", "::", "==", "=>", "&&", "||", "<<", ">>", "<=", ">=", "!=", "..",
   "(", ")", "{", "}", "[", "]", ":", "=", ";", "+", ",", "-", "*", "/", "%",
   "&", "|", "^", "<", ">", "!", "~", ".", "#"].map cs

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

/-- The value of decimal digits. -/
def decimalValue (ds : List Nat) : Nat := ds.foldl (fun v d => 10 * v + (d - 0x30)) 0

/-- Classify one numeric lexeme (a maximal run of identifier characters starting with a digit;
malformed adjacent text is one refused token [LIT]). -/
def classifyInteger (lexeme : List Nat) : Option Tok :=
  let base : Option (Nat → Bool) :=
    match lexeme with
    | 0x30 :: 0x78 :: _ => some fun c => isDigit c || (0x61 ≤ c && c ≤ 0x66)  -- 0x, lowercase hex
    | 0x30 :: 0x62 :: _ => some fun c => c == 0x30 || c == 0x31                -- 0b
    | 0x30 :: 0x6F :: _ => some fun c => 0x30 ≤ c && c ≤ 0x37                 -- 0o
    | _ => none
  match base with
  | some digit =>
    let (ds, suffix) := (lexeme.drop 2).span fun c => digit c || c == underscore
    if separatedOk ds && (suffix.isEmpty || suffixes.contains suffix) then some .laterInteger
    else none
  | none =>
    let (ds, suffix) := lexeme.span fun c => isDigit c || c == underscore
    let digits := ds.filter (· != underscore)
    if !separatedOk ds || !(suffix.isEmpty || suffixes.contains suffix) then none
    -- A leading zero is refused, so no literal reads as octal [SURF, ROW0].
    else if digits.length > 1 && digits.head? == some 0x30 then none
    else if ds.contains underscore || !suffix.isEmpty then some .laterInteger
    else some (.decimal (decimalValue digits))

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
or a label `'name` [TOKEN-BALLOT slice 4]. Returns the rest, or `none` if malformed. -/
def afterQuote (s : List Scalar) : Option (List Scalar) :=
  let lowerHex (c : Nat) := isDigit c || (0x61 ≤ c && c ≤ 0x66)
  match s.map (·.code), s with
  | 0x5C :: e :: 0x27 :: _, _ :: _ :: _ :: rest =>
    if e == 0x6E || e == 0x74 || e == 0x72 || e == 0x30 || e == 0x5C || e == 0x27 then some rest
    else none
  | 0x5C :: 0x78 :: h1 :: h2 :: 0x27 :: _, _ :: _ :: _ :: _ :: _ :: rest =>
    if lowerHex h1 && lowerHex h2 then some rest else none
  | c :: 0x27 :: _, _ :: _ :: rest =>
    if 0x20 ≤ c && c ≤ 0x7E && c != 0x27 && c != 0x5C then some rest else none
  | c :: _, _ =>
    if identStart c then some (s.dropWhile fun x => identCont x.code) else none
  | _, _ => none

/-- Tokenize decoded scalars; the error is the offset of the refusal. Every round consumes at
least one scalar, so `lex` gives `s.length + 1` rounds and never reaches the `0` case. That
argument is informal: it is not a Lean theorem here. -/
def lexLoop : Nat → List Scalar → List Token → Except Nat (List Token)
  | _, [], acc => .ok acc.reverse
  | 0, s :: _, _ => .error s.pos
  | fuel + 1, s :: rest, acc =>
    let c := s.code
    if isSpace c then lexLoop fuel rest acc
    -- `//` comments, ended by LF or CR [R30, VETO].
    else if c == 0x2F && (rest.head?.map (·.code)) == some 0x2F then
      let (body, after) := rest.tail.span fun x => x.code != 0x0A && x.code != 0x0D
      match body.find? (fun x => forbiddenInComment x.code) with
      | some bad => .error bad.pos
      | none => lexLoop fuel after acc
    else if identStart c then
      let (lexeme, after) := (s :: rest).span fun x => identCont x.code
      let w := lexeme.map (·.code)
      let tok := if w == [underscore] then Tok.wildcard
        else if reservedWords.contains w then Tok.word w else Tok.ident w
      lexLoop fuel after (⟨tok, s.pos⟩ :: acc)
    else if isDigit c then
      let (lexeme, after) := (s :: rest).span fun x => identCont x.code
      match classifyInteger (lexeme.map (·.code)) with
      | some tok => lexLoop fuel after (⟨tok, s.pos⟩ :: acc)
      | none => .error s.pos
    else if c == 0x22 then
      match splitString false rest with
      | some (body, after) =>
        if stringBody 0 0 0 body then lexLoop fuel after (⟨.laterLiteral, s.pos⟩ :: acc)
        else .error s.pos
      | none => .error s.pos
    else if c == 0x27 then
      match afterQuote rest with
      | some after => lexLoop fuel after (⟨.laterLiteral, s.pos⟩ :: acc)
      | none => .error s.pos
    else
      let codes := (s :: rest).map (·.code)
      match punctuation.find? (fun p => p.isPrefixOf codes) with
      | some p => lexLoop fuel ((s :: rest).drop p.length) (⟨.punct p, s.pos⟩ :: acc)
      | none => .error s.pos

def lex (s : List Scalar) : Except Nat (List Token) := lexLoop (s.length + 1) s []

/-! ## 4. Syntax [G0, grammar section `[0]`]

```
Program := fn IDENT ( ) -> u8 { Body }
Body    := let IDENT : u8 = Expr ; Body | return Expr ; Body | (nothing)
Expr    := Atom (+ Atom)*
Atom    := INTEGER | IDENT | ( Expr )
```

`+` associates to the left (INTERPRETATION: the grammar is a recognizer; for unsigned addition
the outcome does not depend on association, only the trap location does). -/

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
    | .decimal v => .ok (.lit v t.pos, ts)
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
        | ⟨.ident n, nAt⟩ :: rest1 => do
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
  | ⟨.ident n, nAt⟩ :: r => do
    let (_, r) ← expect eof (p "(") r
    let (_, r) ← expect eof (p ")") r
    let (_, r) ← expect eof (p "->") r
    let (_, r) ← expect eof (kw "u8") r
    let (_, r) ← expect eof (p "{") r
    let (body, close, r) ← parseBody eof (2 * r.length + 2) r
    match r with
    | [] => pure ⟨n, nAt, body, close⟩
    | t :: _ => .error t.pos
  | _ => .error (here eof r)

/-! ## 5. Surface preparation [RP item 4, G0, A23, OD67, OD153, BAL Q1] -/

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

/-! ## 6. Core checking [RP item 4, CS0, G0, NHT, OD62]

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

/-! ## 7. Running an accepted program [CS0, TRAP, NHT]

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

/-! ## 8. The whole semantics -/

/-- Source bytes to outcome, in stage order [RP]: encoding and tokens, syntax, surface
preparation, Core checking, then the run. -/
def run (route : Route) (src : List UInt8) : Outcome :=
  match decode 0 src with
  | .error pos => .refused .lexed pos
  | .ok scalars =>
    match lex scalars with
    | .error pos => .refused .lexed pos
    | .ok toks =>
      match parse src.length toks with
      | .error pos => .refused .syntax pos
      | .ok prog =>
        match prepare prog with
        | some (why, pos) => .refused why pos
        | none =>
          match core route prog with
          | some (why, pos) => .refused why pos
          | none => evalBody [] prog.body

/-- ASCII source text as bytes (the examples below are ASCII). -/
def ascii (s : String) : List UInt8 := s.toList.map fun c => UInt8.ofNat c.toNat

end ConcreteChecks.IndependentSpec.Slice0

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas `Slice0Properties` uses, once. `eq_1` realizes every
-- `eq_<n>` and `eq_def`.
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.Stmt.rhs.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.checkExpr.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.coreBody.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.evalBody.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.IndependentSpec.Slice0.evalExpr.eq_1
