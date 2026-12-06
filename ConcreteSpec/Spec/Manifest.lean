import ConcreteSpec.Spec.ProjectPolicy

namespace ConcreteSpec.Project.Manifest

/-! A bounded syntax recognizer for the project configuration boundary. Admission and
wire-schema interpretation are separate. Container recursion spends the same budget as
table and dotted-key paths. Quoted keys are single path segments. -/

/-- Zero-based, half-open byte offsets in Concrete.toml. -/
structure ByteSpan where
  start : Nat
  stop : Nat
  deriving DecidableEq, Repr

inductive Error where
  | malformed (span : ByteSpan)
  | depth (span : ByteSpan)
  /-- A table header or key whose full path an earlier header or assignment already defines. -/
  | redefined (path : List String) (span : ByteSpan)
  deriving DecidableEq, Repr

private inductive Kind where
  | invalid
  | mark (c : Char)
  | bare (text : String)
  | quoted (multi : Bool) (contents : Except ByteSpan String)

private structure Token where
  kind : Kind
  span : ByteSpan

private def look (eof : ByteSpan) (tokens : List Token) : ByteSpan :=
  (tokens.head?.map Token.span).getD eof

private def punctuation (c : Char) : Bool :=
  r"[]{}.,=".contains c

private def hex (c : Char) : Option Nat :=
  if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat)
  else if 'a' ≤ c.toLower && c.toLower ≤ 'f' then some (c.toLower.toNat - 'a'.toNat + 10)
  else none

private def charSpan (offset : Nat) (input : List Char) : ByteSpan :=
  ⟨offset, offset + (input.head?.map Char.utf8Size).getD 0⟩

private def escape (offset : Nat) (cs : List Char) : Except ByteSpan (Char × Nat × List Char) := do
  let c :: tail := cs | throw (charSpan offset cs)
  let next := offset + c.utf8Size
  match c with
  | '"' | '\\' => return (c, next, tail)
  | 'b' => return (Char.ofNat 8, next, tail)
  | 't' => return ('\t', next, tail)
  | 'n' => return ('\n', next, tail)
  | 'f' => return (Char.ofNat 12, next, tail)
  | 'r' => return ('\r', next, tail)
  | 'u' | 'U' =>
    let n := if c == 'u' then 4 else 8
    let (digits, rest) := tail.splitAt n
    let mut code := 0
    let mut pos := next
    for d in digits do
      let some v := hex d | throw ⟨pos, pos + d.utf8Size⟩
      code := 16 * code + v
      pos := pos + 1
    if digits.length < n then throw ⟨pos, pos⟩
    if code > 0x10ffff || (0xd800 ≤ code && code ≤ 0xdfff) then throw ⟨next, pos⟩
    return (Char.ofNat code, pos, rest)
  | _ => throw (charSpan offset cs)

private def continuationPadding (pos : Nat) : List Char → Nat × List Char
  | ' ' :: rest | '\t' :: rest | '\n' :: rest => continuationPadding (pos + 1) rest
  | '\r' :: '\n' :: rest => continuationPadding (pos + 2) rest
  | rest => (pos, rest)

private def quoted (delim : Char) (multi : Bool) :
    Nat → Nat → List Char → List Char → Except ByteSpan (String × Nat × List Char)
  | 0, pos, cs, _ => .error (charSpan pos cs)
  | _, pos, [], _ => .error ⟨pos, pos⟩
  | fuel + 1, pos, c :: cs, acc => do
    let next := pos + c.utf8Size
    if c == delim then
      if !multi then return (String.ofList acc.reverse, next, cs)
      else if cs.take 2 == [delim, delim] then
        let rest := cs.drop 2
        let extra := (rest.take 2).takeWhile (· == delim)
        return (String.ofList (extra ++ acc).reverse, next + 2 + extra.length, rest.drop extra.length)
      else quoted delim multi fuel next cs (c :: acc)
    else if c == '\\' && delim == '"' then
      let padding := cs.dropWhile (fun d => d == ' ' || d == '\t')
      if multi && (padding.head? == some '\n' || padding.take 2 == ['\r', '\n']) then
        let (pos, rest) := continuationPadding next cs
        quoted delim multi fuel pos rest acc
      else
        let (decoded, pos, rest) ← escape next cs
        quoted delim multi fuel pos rest (decoded :: acc)
    else if c == '\r' && multi && cs.head? == some '\n' then
      quoted delim multi fuel (next + 1) (cs.drop 1) ('\n' :: acc)
    else if (c < ' ' && c != '\t' && !(multi && c == '\n')) || c.toNat == 127 then
      throw ⟨pos, next⟩
    else quoted delim multi fuel next cs (c :: acc)

-- A quoted token spans its delimiters and contents. One whose contents fail spans only its
-- opening delimiter, and carries the contents' own failure span, which matters only where the
-- grammar accepts a quoted key or value.
private def lex : Nat → Nat → List Char → List Token → List Token
  | _, _, [], acc => acc.reverse
  | 0, pos, cs, acc => (⟨.invalid, charSpan pos cs⟩ :: acc).reverse
  | fuel + 1, pos, c :: cs, acc =>
    let next := pos + c.utf8Size
    if c == ' ' || c == '\t' then lex fuel next cs acc
    else if c == '\n' then lex fuel next cs (⟨.mark '\n', ⟨pos, next⟩⟩ :: acc)
    else if c == '\r' && cs.head? == some '\n' then
      lex fuel (next + 1) (cs.drop 1) (⟨.mark '\n', ⟨pos, next + 1⟩⟩ :: acc)
    else if c == '#' then
      match comment next cs with
      | .error span => (⟨.invalid, span⟩ :: acc).reverse
      | .ok (stop, rest) => lex fuel stop rest acc
    else if c == '"' || c == '\'' then
      let multi := cs.take 2 == [c, c]
      let (start, body) := if multi then (next + 2, cs.drop 2) else (next, cs)
      let (start, body) := if multi && body.head? == some '\n' then (start + 1, body.drop 1)
        else if multi && body.take 2 == ['\r', '\n'] then (start + 2, body.drop 2) else (start, body)
      match quoted c multi (fuel + 1) start body [] with
      | .error span => (⟨.quoted multi (.error span), ⟨pos, next⟩⟩ :: acc).reverse
      | .ok (str, stop, rest) => lex fuel stop rest (⟨.quoted multi (.ok str), ⟨pos, stop⟩⟩ :: acc)
    else if punctuation c then lex fuel next cs (⟨.mark c, ⟨pos, next⟩⟩ :: acc)
    else if c.isWhitespace then (⟨.invalid, ⟨pos, next⟩⟩ :: acc).reverse
    else
      let tail := cs.takeWhile fun d =>
        !d.isWhitespace && !punctuation d && d != '#' && d != '"' && d != '\''
      let atom := String.ofList (c :: tail)
      let stop := pos + atom.utf8ByteSize
      lex fuel stop (cs.drop tail.length) (⟨.bare atom, ⟨pos, stop⟩⟩ :: acc)
where
  comment (pos : Nat) : List Char → Except ByteSpan (Nat × List Char)
    | [] => .ok (pos, [])
    | c :: cs =>
      if c == '\n' || c == '\r' then .ok (pos, c :: cs)
      else if (c < ' ' && c != '\t') || c.toNat == 127 then .error ⟨pos, pos + c.utf8Size⟩
      else comment (pos + c.utf8Size) cs

private def bareKeyChar (c : Char) : Bool :=
  c.toNat < 128 && (c.isAlphanum || c == '_' || c == '-')

-- Charge path depth only when a key segment actually starts. In particular,
-- an invalid scalar in skipped comment text cannot open another segment.
private def pathLimitError (tok : Token) : Error :=
  match tok.kind with
  | .quoted .. => .depth ⟨tok.span.start, tok.span.start + 1⟩
  | .bare text =>
    let first := text.front
    let span := ⟨tok.span.start, tok.span.start + first.utf8Size⟩
    if bareKeyChar first then .depth span else .malformed span
  | _ => .malformed tok.span

private def key (tok : Token) : Except Error String :=
  match tok.kind with
  | .quoted false contents => contents.mapError Error.malformed
  -- The first two ASCII delimiters form a valid empty key. The third is unexpected.
  | .quoted true _ => .error (.malformed ⟨tok.span.start + 2, tok.span.start + 3⟩)
  | .bare value =>
    match invalid tok.span.start value.toList with
    | none => .ok value
    | some span => .error (.malformed span)
  | _ => .error (.malformed tok.span)
where
  invalid (offset : Nat) : List Char → Option ByteSpan
    | [] => none
    | c :: cs =>
      if bareKeyChar c then invalid (offset + 1) cs
      else some ⟨offset, offset + c.utf8Size⟩

-- Successful parses return a remainder bounded by the number of input tokens.
-- The proof is erased. A caller consuming a delimiter can recurse on a shorter list.
private abbrev Remainder (n : Nat) := { rest : List Token // rest.length ≤ n }

private def Remainder.weaken {m n : Nat} (rest : Remainder m) (h : m ≤ n) : Remainder n :=
  ⟨rest.val, Nat.le_trans rest.property h⟩

private def path (eof : ByteSpan) : Nat → (ts : List Token) →
    Except Error (List String × Remainder ts.length)
  | _, [] => .error (.malformed eof)
  | 0, tok :: _ => .error (pathLimitError tok)
  | budget + 1, tok :: ⟨.mark '.', _⟩ :: rest => do
    let segment ← key tok
    let (suffix, tail) ← path eof budget rest
    return (segment :: suffix, tail.weaken (by simp +arith))
  | _ + 1, tok :: rest => do return ([← key tok], ⟨rest, by simp⟩)

private def skipLines (tokens : List Token) : Remainder tokens.length :=
  ⟨tokens.dropWhile (fun tok => tok.kind matches .mark '\n'), (List.dropWhile_suffix _).length_le⟩

private def consumeMark (eof : ByteSpan) (mark : Char) (tokens : List Token) :
    Except Error { rest : List Token // rest.length < tokens.length } :=
  match tokens with
  | ⟨.mark c, _⟩ :: rest =>
    if c == mark then .ok ⟨rest, by simp⟩ else .error (.malformed (look eof tokens))
  | _ => .error (.malformed (look eof tokens))

/-- The value of a TOML 1.0.0 integer (https://toml.io/en/v1.0.0#integer), or none if `text` is
not one. This is the manifest's only integer parser: the recognizer accepts a bare value as an
integer exactly when it returns a value, and the schema sees only that value (`Value.integer`).
Decimal: an optional `+` or `-`, then `0` alone or a nonzero digit followed by digits, with each
underscore between two digits (`64_000_000`); `+0` and `-0` are zero. Hexadecimal `0x`, octal `0o`
and binary `0b`: the lowercase prefix, then at least one digit of the radix (hexadecimal digits in
either case), with each underscore between two digits, and no sign. Leading zeros, doubled,
leading or trailing underscores, an uppercase prefix and any other character are not integers.
The value is not bounded here: TOML 1.0.0 requires refusing an integer that cannot be
represented losslessly, and an `Int` represents every one, so the bound is each key's range
(`ssaWorkTicks?`). -/
def integer? (text : String) : Option Int :=
  match text.toList with
  | '0' :: 'x' :: digits => (grouped 16 digits).map Int.ofNat
  | '0' :: 'o' :: digits => (grouped 8 digits).map Int.ofNat
  | '0' :: 'b' :: digits => (grouped 2 digits).map Int.ofNat
  | '+' :: digits => (decimal digits).map Int.ofNat
  | '-' :: digits => (decimal digits).map fun n => -(n : Int)
  | digits => (decimal digits).map Int.ofNat
where
  digit (radix : Nat) (c : Char) : Option Nat :=
    (hex c).filter (· < radix)
  /-- One digit, then digits each optionally preceded by one underscore. -/
  grouped (radix : Nat) : List Char → Option Nat
    | [] => none
    | c :: cs => (digit radix c).bind fun v => more radix v cs
  more (radix acc : Nat) : List Char → Option Nat
    | [] => some acc
    | '_' :: c :: cs | c :: cs => (digit radix c).bind fun v => more radix (radix * acc + v) cs
  decimal : List Char → Option Nat
    | ['0'] => some 0
    | '0' :: _ => none
    | digits => grouped 10 digits

/-- The classified value of an assignment, as far as the typed schema inspects it: an integer's
value (`integer?`), a string's decoded contents (escapes applied, delimiters removed) whatever its
TOML quoting, and otherwise only the value's type. -/
inductive Value where
  | integer (value : Int)
  | boolean
  | string (contents : String)
  | array
  | inlineTable
  deriving DecidableEq, Repr

-- A container has consumed its opener before it asks for a child. At the
-- same token count a container may enter value, which has the lower phase.
-- It returns the value's classification, so each scalar is validated once, here.
private def value (eof : ByteSpan) (budget : Nat) (tokens : List Token) :
    Except Error (Value × Remainder tokens.length) := do
  match ht : tokens with
  | ⟨.quoted _ contents, _⟩ :: rest =>
    let contents ← contents.mapError Error.malformed
    return (.string contents, ⟨rest, by simp [ht]⟩)
  | ⟨.bare atom, span⟩ :: rest =>
    if atom == "true" || atom == "false" then return (.boolean, ⟨rest, by simp [ht]⟩)
    match integer? atom with
    | some n => return (.integer n, ⟨rest, by simp [ht]⟩)
    | none => throw (.malformed span)
  | ⟨.mark '[', span⟩ :: rest =>
    let ⟨items, shorter⟩ := skipLines rest
    return (.array, ← array span budget items (by simp_all <;> omega))
  | ⟨.mark '{', span⟩ :: rest =>
    return (.inlineTable, ← inlineTable span budget [] rest (by simp [ht]))
  | _ => throw (.malformed (look eof tokens))
termination_by (tokens.length, 0)
decreasing_by all_goals (try simp_all +arith) <;> omega
where
  -- Keep the enclosing bound across siblings so the comma branches are tail calls.
  array {bound : Nat} (opener : ByteSpan) (budget : Nat) (tokens : List Token)
      (within : tokens.length ≤ bound) : Except Error (Remainder bound) := do
    match budget, ht : tokens with
    | 0, _ => throw (.depth opener)
    | _ + 1, ⟨.mark ']', _⟩ :: rest => return ⟨rest, by simp_all <;> omega⟩
    | remaining + 1, ts =>
      let (_, ⟨tail, parsed⟩) ← value eof remaining ts
      let ⟨afterLines, skipped⟩ := skipLines tail
      match h : afterLines with
      | ⟨.mark ']', _⟩ :: rest => return ⟨rest, by simp_all <;> omega⟩
      | ⟨.mark ',', _⟩ :: rest =>
        let ⟨next, skippedRest⟩ := skipLines rest
        array opener (remaining + 1) next (by simp_all <;> omega)
      | rest => throw (.malformed (look eof rest))
  termination_by (tokens.length, 1)
  decreasing_by all_goals (try simp_all +arith) <;> omega
  inlineTable {bound : Nat} (opener : ByteSpan) (budget : Nat) (seen : List (List String))
      (tokens : List Token) (within : tokens.length ≤ bound) : Except Error (Remainder bound) := do
    match budget, seen, ht : tokens with
    | 0, _, _ => throw (.depth opener)
    | _ + 1, [], ⟨.mark '}', _⟩ :: rest => return ⟨rest, by simp_all <;> omega⟩
    | remaining + 1, keys, ts =>
      let (segments, ⟨tail, keyed⟩) ← path eof remaining ts
      let ⟨rest, consumed⟩ ← consumeMark eof '=' tail
      if keys.any (fun p => p.isPrefixOf segments || segments.isPrefixOf p) then
        throw (.malformed (look eof ts))
      let (_, ⟨afterValue, parsed⟩) ← value eof (remaining - segments.length) rest
      match h : afterValue with
      | ⟨.mark '}', _⟩ :: rest => return ⟨rest, by simp_all <;> omega⟩
      | ⟨.mark ',', _⟩ :: rest =>
        inlineTable opener (remaining + 1) (segments :: keys) rest (by simp_all <;> omega)
      | rest => throw (.malformed (look eof rest))
  termination_by (tokens.length, 1)
  decreasing_by all_goals (try simp_all +arith) <;> omega

private structure Definitions where
  explicitTables : List (List String) := []
  dottedTables : List (List String) := []
  keys : List (List String) := []

-- Only proper prefixes inside the active table are defined by a dotted assignment.
private def dottedPrefixes (header : List String) : List String → List (List String)
  | [] | [_] => []
  | segment :: next :: rest =>
    let tablePath := header ++ [segment]
    tablePath :: dottedPrefixes tablePath (next :: rest)

/-- One assignment: its full key path (the active table header, then the dotted key), the span
of its first key segment, its classified value and the span of the whole value, from its first
token through its last (a string with its delimiters, an array or inline table through its
closing bracket). -/
structure Entry where
  path : List String
  key : ByteSpan
  value : Value
  span : ByteSpan
  deriving DecidableEq, Repr

/-- The recognized document in source order: explicit table headers with the span of their first
path segment, and every assignment. -/
structure Document where
  tables : List (List String × ByteSpan)
  entries : List Entry
  deriving DecidableEq, Repr

-- The span of a value from its first token through its last: `rest` is what remains of `tokens`
-- after the value, which consumes at least one token.
private def valueSpan (eof : ByteSpan) (tokens rest : List Token) : ByteSpan :=
  let first := look eof tokens
  ⟨first.start, (((tokens.take (tokens.length - rest.length)).getLast?).map (·.span.stop)).getD first.stop⟩

private def document (eof : ByteSpan) (limit : Nat) (header : List String) (defs : Definitions)
    (doc : Document) (tokens : List Token) : Except Error Document :=
  match _h : tokens with
  | [] => .ok ⟨doc.tables.reverse, doc.entries.reverse⟩
  | ⟨.mark '\n', _⟩ :: rest => document eof limit header defs doc rest
  | ⟨.mark '[', _⟩ :: rest => do
    let (segments, ⟨afterPath, _keyed⟩) ← path eof limit rest
    let ⟨tail, _consumed⟩ ← consumeMark eof ']' afterPath
    if defs.explicitTables.contains segments || defs.dottedTables.contains segments ||
        defs.keys.any (·.isPrefixOf segments) then throw (.redefined segments (look eof rest))
    unless tail.isEmpty || (tail.head?.map Token.kind matches some (.mark '\n')) do
      throw (.malformed (look eof tail))
    document eof limit segments { defs with explicitTables := segments :: defs.explicitTables }
      { doc with tables := (segments, look eof rest) :: doc.tables } tail
  | _ => do
    let (segments, ⟨afterPath, _keyed⟩) ← path eof (limit - header.length) tokens
    let ⟨rest, _consumed⟩ ← consumeMark eof '=' afterPath
    let full := header ++ segments
    if defs.keys.any (fun p => p.isPrefixOf full || full.isPrefixOf p) ||
        defs.explicitTables.any (fun table =>
          full.isPrefixOf table ||
            (header != table && header.isPrefixOf table && table.isPrefixOf full)) then
      throw (.redefined full (look eof tokens))
    let (classified, ⟨tail, _parsed⟩) ← value eof (limit - full.length) rest
    unless tail.isEmpty || (tail.head?.map Token.kind matches some (.mark '\n')) do
      throw (.malformed (look eof tail))
    document eof limit header
      { defs with keys := full :: defs.keys
                  dottedTables := dottedPrefixes header segments ++ defs.dottedTables }
      { doc with entries := ⟨full, look eof tokens, classified, valueSpan eof rest tail⟩ :: doc.entries } tail

termination_by tokens.length
decreasing_by all_goals (try simp_all +arith) <;> omega

/-- Recognize `text` and return its table headers and assignments. -/
def parse (limit : Nat) (text : String) : Except Error Document :=
  let fuel := text.utf8ByteSize + 1
  document ⟨text.utf8ByteSize, text.utf8ByteSize⟩ limit [] {} ⟨[], []⟩ (lex fuel 0 text.toList [])

def validate (limit : Nat) (text : String) : Except Error Unit :=
  (parse limit text).map fun _ => ()

def byteLimit : Nat := 64 * 1024

def depthLimit : Nat := 16

/-- The provisional reader accepts at most 64 KiB of manifest bytes.
R-0589 and docs/decisions.md#decided-project-concrete-toml own the manifest boundary. -/
def SizeAccepted (bytes : Nat) : Prop := bytes ≤ byteLimit

instance (bytes : Nat) : Decidable (SizeAccepted bytes) :=
  inferInstanceAs (Decidable (bytes ≤ byteLimit))

/-- The manifest bytes must decode as UTF-8.
R-0589 and docs/decisions.md#decided-project-concrete-toml own the manifest boundary. -/
def EncodingAccepted (bytes : ByteArray) : Prop := (String.fromUTF8? bytes).isSome = true

instance (bytes : ByteArray) : Decidable (EncodingAccepted bytes) :=
  inferInstanceAs (Decidable ((String.fromUTF8? bytes).isSome = true))

/-- The bounded syntax recognizer must not exhaust its nesting budget of 16.
Malformed input has its own judgment. This check classifies the first refusal from the
recognizer, so it does not assign a depth to text that fails syntax before a depth check.
R-0589 and docs/decisions.md#decided-project-concrete-toml own the manifest boundary. -/
def DepthAccepted (text : String) : Prop :=
  (match validate depthLimit text with | .error (.depth _) => false | _ => true) = true

instance (text : String) : Decidable (DepthAccepted text) :=
  inferInstanceAs (Decidable (_ = true))

/-- The bounded recognizer must accept the supported manifest syntax.
R-0589 and docs/decisions.md#decided-project-concrete-toml track full TOML and schema decoding.
Revision 2 accepts every TOML 1.0.0 integer form (`integer?`): revision 1 accepted only signed
decimal digits without underscores. A bare value that is neither a boolean nor such an integer,
for instance `1__0`, `_1`, `1_`, `01` or `1x`, is not a TOML value, so this rule refuses it
(`MANIFEST-SYNTAX`) before the schema reads any key; the schema's value rules
(`MANIFEST-VALUE`) judge only well-formed values. -/
def SyntaxAccepted (text : String) : Prop :=
  (match validate depthLimit text with | .ok () => true | .error _ => false) = true

instance (text : String) : Decidable (SyntaxAccepted text) :=
  inferInstanceAs (Decidable (_ = true))

def sizeRule : Core.RuleId := ⟨``SizeAccepted, 1⟩
def encodingRule : Core.RuleId := ⟨``EncodingAccepted, 1⟩
def depthRule : Core.RuleId := ⟨``DepthAccepted, 2⟩
def syntaxRule : Core.RuleId := ⟨``SyntaxAccepted, 2⟩

/-! ## The slice 0 schema

The typed content a slice 0 manifest may carry, decided 2026-12-06
(docs/decisions.md#decided-2026-12-06-language-rules-pin): the required root key
`language-rules-version`, a string holding the canonical `MAJOR.MINOR` text of a version
(`LanguageRulesVersion.ofCanonical?`), and the optional table `[budgets]` with its optional key
`ssa-work-ticks`, the SSA checker's work limit in ticks
(docs/decisions.md#decided-2026-12-06-ssa-work-ticks).

* **The pin selects one exact rule set.** The compiler declares the language-rules versions it
  supports (`supportedLanguage`) and the pin names exactly one of them; it is not a minimum, and no
  other version is substituted (`selectLanguage`). The selected version also decides which keys a
  manifest may carry, so there is no global or per-table schema version: this schema is the one of
  version 0.1, and a later version that adds keys changes the schema with the version.
* **The file.** The manifest is TOML 1.0.0 within the bounded recognizer above (`SyntaxAccepted`),
  and integers take every TOML 1.0.0 form (`integer?`). Only the project root's `Concrete.toml`
  is read (`Concrete.Driver.Project.checkInvocation`): no parent directory's manifest is merged, and
  no environment variable or command-line option changes what it means.
* **Unknown items.** Every other table or key is unknown and refused, including empty headers,
  `[policy]`, `[assumptions]` and `[package]`, whose keys a later language-rules version adds,
  and `[tool]`: tool data is refused like any unlisted table until a slice defines it,
  and when one does it may never change the program's meaning or its evidence.
* **Spelling.** Keys are kebab-case, and each item has exactly one spelling: there are no aliases.
  The Lean names map each key to camel case: `language-rules-version` is `languageRulesVersionPath`,
  `languageRulesVersion?` and `Settings.pin`, and `budgets.ssa-work-ticks` is `ssaWorkTicksPath`,
  `ssaWorkTicks?` and `Settings.ssaWorkTicks`.

The pin's presence and support are the language selection's (`LanguagePinAccepted`), not the
schema's. -/

/-- The full key path of the language-rules pin. -/
def languageRulesVersionPath : List String := ["language-rules-version"]

/-- The full key path of the SSA work limit. -/
def ssaWorkTicksPath : List String := ["budgets", "ssa-work-ticks"]

/-- The largest accepted SSA work limit, the portable signed 64-bit TOML integer ceiling. -/
def ssaWorkTicksMax : Nat := 9223372036854775807

/-- A table header or an assignment, by its full path. -/
inductive Item where
  | table (path : List String)
  | key (path : List String)
  deriving DecidableEq, Repr

/-- The slice 0 schema has exactly the root key `language-rules-version`, the table `[budgets]` and
the key `budgets.ssa-work-ticks`. An inline table or a value assigned to `budgets` is not the table.
Revision 2: revision 1 also set `[policy]` and `[assumptions]` apart as pending and had no pin key. -/
def SchemaItemKnown : Item → Prop
  | .table path => path = ["budgets"]
  | .key path => path = languageRulesVersionPath ∨ path = ssaWorkTicksPath

instance (item : Item) : Decidable (SchemaItemKnown item) :=
  match item with
  | .table path => inferInstanceAs (Decidable (path = ["budgets"]))
  | .key path => inferInstanceAs (Decidable (path = languageRulesVersionPath ∨ path = ssaWorkTicksPath))

/-- The decoded language-rules pin: a TOML string whose contents are a canonical version. Every
other value type and every other text has none. Whether the version is supported is the language
selection's judgment (`selectLanguage`), so `"0.2"` decodes here. -/
def languageRulesVersion? : Value → Option LanguageRulesVersion
  | .string contents => LanguageRulesVersion.ofCanonical? contents
  | _ => none

def LanguageRulesVersionValueAccepted (value : Value) : Prop :=
  (languageRulesVersion? value).isSome = true

instance (value : Value) : Decidable (LanguageRulesVersionValueAccepted value) :=
  inferInstanceAs (Decidable (_ = true))

/-- The decoded SSA work limit: a TOML integer from 1 through `ssaWorkTicksMax`, in any of its
TOML forms (`integer?`). A negative integer, zero, a larger integer and every other value type
have none. -/
def ssaWorkTicks? : Value → Option Nat
  | .integer n => if 1 ≤ n ∧ n ≤ ssaWorkTicksMax then some n.toNat else none
  | _ => none

def SSAWorkTicksAccepted (value : Value) : Prop := (ssaWorkTicks? value).isSome = true

instance (value : Value) : Decidable (SSAWorkTicksAccepted value) :=
  inferInstanceAs (Decidable (_ = true))

def schemaItemRule : Core.RuleId := ⟨``SchemaItemKnown, 2⟩
def languageRulesVersionValueRule : Core.RuleId := ⟨``LanguageRulesVersionValueAccepted, 1⟩
def ssaWorkTicksRule : Core.RuleId := ⟨``SSAWorkTicksAccepted, 1⟩

/-- The first schema refusal of a recognized document. -/
inductive SchemaError where
  | unknown (item : Item) (span : ByteSpan)
  /-- `language-rules-version` with a value that is not a string holding a canonical version. -/
  | languageRulesVersion (value : Value) (span : ByteSpan)
  /-- `budgets.ssa-work-ticks` with a value of the wrong type or outside its range. -/
  | ssaWorkTicks (value : Value) (span : ByteSpan)
  deriving DecidableEq, Repr

/-- A decoded pin: the version it requests and the span of its value. -/
structure Pin where
  version : LanguageRulesVersion
  span : ByteSpan
  deriving DecidableEq, Repr

/-- What a slice 0 manifest determines, before the language selection and the compiler's
defaults: its pin, if present, and its SSA work limit, if present. -/
structure Settings where
  pin : Option Pin
  ssaWorkTicks : Option Nat
  deriving DecidableEq, Repr

/-- The language selection of a manifest with these settings (`LanguagePinAccepted`). -/
def Settings.selection (settings : Settings) : LanguageSelection :=
  .project (settings.pin.map Pin.version)

/-- Decode a recognized document against the slice 0 schema: table headers in order, then
assignments in order. The recognizer has already refused duplicate definitions. -/
def decode (doc : Document) : Except SchemaError Settings := do
  for (path, span) in doc.tables do
    unless decide (SchemaItemKnown (.table path)) do throw (.unknown (.table path) span)
  let mut pin := none
  let mut ticks := none
  for entry in doc.entries do
    unless decide (SchemaItemKnown (.key entry.path)) do throw (.unknown (.key entry.path) entry.key)
    if entry.path = languageRulesVersionPath then
      match languageRulesVersion? entry.value with
      | some version => pin := some ⟨version, entry.span⟩
      | none => throw (.languageRulesVersion entry.value entry.span)
    else
      match ssaWorkTicks? entry.value with
      | some n => ticks := some n
      | none => throw (.ssaWorkTicks entry.value entry.span)
  return ⟨pin, ticks⟩

end ConcreteSpec.Project.Manifest

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.ByteSpan.start.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.ByteSpan.stop.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Definitions.dottedTables.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Definitions.explicitTables.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Definitions.keys.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.DepthAccepted._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.DepthAccepted._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.DepthAccepted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Document.entries.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Document.tables.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Entry.path.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Entry.span.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Entry.value.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Pin.span.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Pin.version.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Remainder.weaken.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.SchemaItemKnown.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Settings.pin.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Settings.selection.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Settings.ssaWorkTicks.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.SizeAccepted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.SyntaxAccepted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Token.kind.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Token.span.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.bareKeyChar.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.consumeMark.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.decode.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.document.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.dottedPrefixes.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.escape._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.instDecidableSchemaItemKnown._aux_1.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.instDecidableSchemaItemKnown.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.key.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.hex.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.integer?.decimal.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.integer?.decimal.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.integer?.digit.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.integer?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.integer?.grouped.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.integer?.more.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.integer?.more.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.key.invalid.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.languageRulesVersion?._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.languageRulesVersion?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.languageRulesVersion?.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.lex.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.look.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.parse.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.path.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.pathLimitError._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.pathLimitError.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.punctuation.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.quoted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.ssaWorkTicks?._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.ssaWorkTicks?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.validate.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.valueSpan.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.value.eq_1
