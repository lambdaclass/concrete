import ConcreteSpec.Spec.ProjectPolicy

namespace ConcreteSpec.Project.Manifest

/-! A bounded syntax recognizer for the project configuration boundary. Admission and
wire-schema interpretation are separate. Container recursion spends the same budget as
table and dotted-key paths. Quoted keys are single path segments.

The recognizer accepts the whole TOML 1.0.0 grammar (https://toml.io/en/v1.0.0) within its byte
and depth bounds: every string form, integers (`integer?`), floats (`float?`), offset and local
date-times, local dates and local times (`dateTime?`), booleans, arrays (nested, mixed and
multi-line, with comments and a trailing comma), inline tables, standard tables and arrays of
tables. It classifies each value by type (`Value`), so a value of a type no key accepts is a
schema refusal, not a syntax one. -/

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

-- A list, not `String.contains`, which the kernel does not evaluate.
private def punctuation (c : Char) : Bool :=
  ['[', ']', '{', '}', '.', ',', '='].contains c

/-- A character that continues a bare token: a bare key segment or the text of a bare value up to
its next `.` (a float's fraction or a time's seconds fraction is joined by `value`). -/
private def atomChar (d : Char) : Bool :=
  !d.isWhitespace && !punctuation d && d != '#' && d != '"' && d != '\''

/-- The shape of a TOML full date, `YYYY-MM-DD` (its ranges are `dateTime?`'s). -/
private def dateShape : List Char → Bool
  | [y1, y2, y3, y4, '-', m1, m2, '-', d1, d2] => [y1, y2, y3, y4, m1, m2, d1, d2].all Char.isDigit
  | _ => false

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
      let tail := cs.takeWhile atomChar
      let rest := cs.drop tail.length
      -- TOML 1.0.0 lets one space separate a date-time's date from its time, so a full date, one
      -- space and the start of a time (`HH:`) are one bare token. A key never has that form.
      let (tail, rest) := match rest with
        | ' ' :: time@(h1 :: h2 :: ':' :: _) =>
          if dateShape (c :: tail) && h1.isDigit && h2.isDigit then
            let more := time.takeWhile atomChar
            (tail ++ ' ' :: more, time.drop more.length)
          else (tail, rest)
        | _ => (tail, rest)
      let atom := String.ofList (c :: tail)
      let stop := pos + atom.utf8ByteSize
      lex fuel stop rest (⟨.bare atom, ⟨pos, stop⟩⟩ :: acc)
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

/-- Whether `text` is a TOML 1.0.0 float (https://toml.io/en/v1.0.0#float): a decimal integer part
(an optional sign, then `0` alone or a nonzero digit followed by digits, each underscore between
two digits), then a fraction (`.` and digits, leading zeros allowed), an exponent (`e` or `E`, an
optional sign and digits, leading zeros allowed) or both, in that order; or `inf` or `nan` with an
optional sign. Digits in the fraction and the exponent group with underscores as in the integer
part. `1.`, `.5`, `1.e5`, `00.5`, `1e`, `Inf` and `1_.0` are not floats, and an integer is not
one. -/
def float? (text : String) : Bool :=
  let body := match text.toList with
    | '+' :: rest | '-' :: rest => rest
    | rest => rest
  if body == "inf".toList || body == "nan".toList then true
  else
    let notMark (c : Char) := c != '.' && c != 'e' && c != 'E'
    let intPart := body.takeWhile notMark
    let rest := body.drop intPart.length
    (integer?.decimal intPart).isSome &&
      match rest with
      | '.' :: fracRest =>
        let frac := fracRest.takeWhile (fun c => c != 'e' && c != 'E')
        let tail := fracRest.drop frac.length
        (integer?.grouped 10 frac).isSome && (tail.isEmpty || exponent tail)
      | [] => false
      | tail => exponent tail
where
  exponent : List Char → Bool
    | 'e' :: rest | 'E' :: rest =>
      let digits := match rest with
        | '+' :: d | '-' :: d => d
        | d => d
      (integer?.grouped 10 digits).isSome
    | _ => false

/-- The value of exactly `n` ASCII digits at the front of `cs`, and what follows them. -/
private def digits (n : Nat) (cs : List Char) : Option (Nat × List Char) :=
  let front := cs.take n
  if front.length == n && front.all Char.isDigit then
    some (front.foldl (fun acc c => 10 * acc + (c.toNat - '0'.toNat)) 0, cs.drop n)
  else none

/-- The number of days in `month` of `year` in the proleptic Gregorian calendar (RFC 3339 §5.7). -/
def daysInMonth (year month : Nat) : Nat :=
  if month == 2 then
    if year % 4 == 0 && (year % 100 != 0 || year % 400 == 0) then 29 else 28
  else if month == 4 || month == 6 || month == 9 || month == 11 then 30
  else 31

/-- A full date `YYYY-MM-DD` with a month from 01 through 12 and a day that month has: its year,
month and day, and the rest. -/
private def fullDate? (cs : List Char) : Option (Nat × Nat × Nat × List Char) := do
  let (year, cs) ← digits 4 cs
  let '-' :: cs := cs | none
  let (month, cs) ← digits 2 cs
  let '-' :: cs := cs | none
  let (day, cs) ← digits 2 cs
  if 1 ≤ month && month ≤ 12 && 1 ≤ day && day ≤ daysInMonth year month then
    some (year, month, day, cs)
  else none

/-- A partial time `HH:MM:SS` with an optional fraction (`.` and at least one digit), the hour at
most 23, the minute at most 59 and the second at most 60: its minute of the day (below 1440), its
second, and the rest. Whether a second 60 is a leap second depends on the date and the offset
(`dateTime?`). -/
private def partialTime? (cs : List Char) : Option (Nat × Nat × List Char) := do
  let (hour, cs) ← digits 2 cs
  let ':' :: cs := cs | none
  let (minute, cs) ← digits 2 cs
  let ':' :: cs := cs | none
  let (second, cs) ← digits 2 cs
  unless hour ≤ 23 && minute ≤ 59 && second ≤ 60 do none
  let rest ← match cs with
    | '.' :: rest =>
      let frac := rest.takeWhile Char.isDigit
      if frac.isEmpty then none else some (rest.drop frac.length)
    | rest => some rest
  some (60 * hour + minute, second, rest)

/-- A time offset filling the rest, as signed minutes east of UTC: `Z` or `z` (zero), or a sign, an
hour at most 23, `:` and a minute at most 59, so its magnitude is at most 1439. `-00:00` is the
UTC instant with an unknown local offset (RFC 3339 §4.3), zero here too. -/
private def offset? (cs : List Char) : Option Int :=
  match cs with
  | ['Z'] | ['z'] => some 0
  | sign :: rest =>
    if sign != '+' && sign != '-' then none
    else match digits 2 rest with
      | some (hour, ':' :: rest) =>
        match digits 2 rest with
        | some (minute, []) =>
          if hour ≤ 23 && minute ≤ 59 then
            let magnitude : Int := 60 * hour + minute
            some (if sign == '-' then -magnitude else magnitude)
          else none
        | _ => none
      | _ => none
  | _ => none

/-- Whether a leap second can occur in the minute of the day `minute` of the valid date
`year`-`month`-`day` read at `offset` minutes east of UTC: the minute is 23:59 UTC on the last day
of a month. RFC 3339 §5.7 allows second 60 only "at the end of months in which a leap second
occurs", at 23:59:60 UTC; ITU-R TF.460-6 lets the IERS schedule one at the end of any month, and
which months receive one is announced only months ahead, so without a leap-second table, which
changes over time, every month's last UTC minute admits it. The UTC minute is `minute - offset`:
1439 is 23:59 on the same day; -1 is 23:59 on the day before, the last day of the previous month
exactly when `day` is 1. A UTC minute of 23:59 on the day after would be 2879, beyond the at most
1439 + 1439 that a minute below 1440 and an offset of at least -23:59 reach. -/
def leapSecondAt (year month day minute : Nat) (offset : Int) : Bool :=
  let utc : Int := minute - offset
  (utc == 1439 && day == daysInMonth year month) || (utc == -1 && day == 1)

/-- Whether a leap second can occur in the minute `minute` of a local date-time on the valid date
`year`-`month`-`day`. A local date-time has no offset (TOML 1.0.0: it "cannot be converted to an
instant in time without additional information"), so its second 60 is accepted exactly when some
offset TOML admits, from -23:59 through +23:59, puts the minute at 23:59 UTC on the last day of a
month (`leapSecondLocal_iff`): on a month's last day any minute, at offset `minute - 1439`; on a
month's first day any minute before 23:59, at offset `minute + 1`, giving 23:59 UTC on the
previous day. A value no offset can make a valid RFC 3339 date-time is refused, and one that some
offset makes valid is not refused, since the offset is the implementation's to supply. -/
def leapSecondLocal (year month day minute : Nat) : Bool :=
  day == daysInMonth year month || (day == 1 && minute ≤ 1438)

theorem leapSecondLocal_iff (year month day minute : Nat) (h : minute < 1440) :
    leapSecondLocal year month day minute = true ↔
      ∃ offset : Int, -1439 ≤ offset ∧ offset ≤ 1439 ∧ leapSecondAt year month day minute offset = true := by
  unfold leapSecondLocal leapSecondAt
  constructor
  · intro hl
    simp only [Bool.or_eq_true, beq_iff_eq, Bool.and_eq_true, decide_eq_true_eq] at hl
    rcases hl with hd | ⟨hd, hm⟩
    · exact ⟨(minute : Int) - 1439, by omega, by omega, by simp [hd]; omega⟩
    · exact ⟨(minute : Int) + 1, by omega, by omega, by simp [hd]; omega⟩
  · rintro ⟨offset, hlo, hhi, hl⟩
    simp only [Bool.or_eq_true, beq_iff_eq, Bool.and_eq_true] at hl
    simp only [Bool.or_eq_true, beq_iff_eq, Bool.and_eq_true, decide_eq_true_eq]
    rcases hl with ⟨_, hd⟩ | ⟨hu, hd⟩
    · exact Or.inl hd
    · exact Or.inr ⟨hd, by omega⟩

/-- A local time names no day and no offset (TOML 1.0.0: "without any relation to a specific day or
any offset or timezone"), so its second 60 is accepted in every minute: each minute of the day is
23:59 UTC on a month's last day for some date and some offset TOML admits. -/
theorem leapSecondLocalTime (minute : Nat) (h : minute < 1440) :
    ∃ offset : Int, -1439 ≤ offset ∧ offset ≤ 1439 ∧ leapSecondAt 2016 12 31 minute offset = true :=
  ⟨(minute : Int) - 1439, by omega, by omega, by simp [leapSecondAt, daysInMonth]; omega⟩

/-- The classified value of an assignment, as far as the typed schema inspects it: an integer's
value (`integer?`), a boolean's value, a string's decoded contents (escapes applied, delimiters
removed) whatever its TOML quoting, and otherwise only the value's type: a float (`float?`), one of
the four TOML date-time types (`dateTime?`), an array or an inline table. An inline table's
assignments are entries of their own (`Entry`). -/
inductive Value where
  | integer (value : Int)
  | float
  | boolean (value : Bool)
  | string (contents : String)
  | offsetDateTime
  | localDateTime
  | localDate
  | localTime
  | array
  | inlineTable
  deriving DecidableEq, Repr

/-- The TOML 1.0.0 date-time type of `text` (https://toml.io/en/v1.0.0#offset-date-time, RFC 3339):
a full date, then `T`, `t` or one space and a partial time, then an offset (an offset date-time)
or nothing (a local date-time); a full date alone (a local date); or a partial time alone (a local
time). Every field is range-checked, the day against its month and year. A second 60 is a leap
second, accepted only where one can occur: in an offset date-time, at 23:59 UTC on the last day of
a month once the offset is applied (`leapSecondAt`); in a local date-time, where some offset would
put it there (`leapSecondLocal`); in a local time, in every minute (`leapSecondLocalTime`). A
second 59 is always accepted: RFC 3339 caps it at 58 only where a negative leap second occurs,
which only a leap-second table could say, and none has occurred. -/
def dateTime? (text : String) : Option Value :=
  let cs := text.toList
  match fullDate? cs with
  | some (_, _, _, []) => some .localDate
  | some (year, month, day, delim :: rest) =>
    if delim == 'T' || delim == 't' || delim == ' ' then
      match partialTime? rest with
      | some (minute, second, []) =>
        if second < 60 || leapSecondLocal year month day minute then some .localDateTime else none
      | some (minute, second, tail) =>
        match offset? tail with
        | some offset =>
          if second < 60 || leapSecondAt year month day minute offset then some .offsetDateTime
          else none
        | none => none
      | none => none
    else none
  | none =>
    match partialTime? cs with
    | some (_, _, []) => some .localTime
    | _ => none

/-- The classification of a bare value's text (every TOML value but a string, an array and an inline
table): `true` or `false`, an integer (`integer?`), a float (`float?`) or a date-time
(`dateTime?`), or none if `text` is no TOML value. The four grammars are disjoint. -/
def scalar? (text : String) : Option Value :=
  if text == "true" then some (.boolean true)
  else if text == "false" then some (.boolean false)
  else match integer? text with
    | some n => some (.integer n)
    | none => if float? text then some .float else dateTime? text

/-- One assignment: its full key path (the active table header, then the dotted key, and for an
assignment inside an inline table the inline table's own path first), the span of its first key
segment, its classified value and the span of the whole value, from its first token through its
last (a string with its delimiters, an array or inline table through its closing bracket). -/
structure Entry where
  path : List String
  key : ByteSpan
  value : Value
  span : ByteSpan
  deriving DecidableEq, Repr

-- A bare value's text: the bare token, then each token directly adjacent to the last (no whitespace
-- between) that is a bare token or a `.`, so `1.5`, `6.626e-34` and `07:32:00.999` are one value.
-- A value is never followed directly by either, so the join never takes the next item's text.
private def joined (stop : Nat) (text : String) : (ts : List Token) → String × Nat × Remainder ts.length
  | [] => (text, stop, ⟨[], Nat.le_refl _⟩)
  | tok :: rest =>
    let next : Option String :=
      if tok.span.start != stop then none
      else match tok.kind with
        | .mark '.' => some "."
        | .bare more => some more
        | _ => none
    match next with
    | some more =>
      let (text, stop, tail) := joined tok.span.stop (text ++ more) rest
      (text, stop, tail.weaken (by simp))
    | none => (text, stop, ⟨tok :: rest, Nat.le_refl _⟩)

-- The span of a value from its first token through its last: `rest` is what remains of `tokens`
-- after the value, which consumes at least one token.
private def valueSpan (eof : ByteSpan) (tokens rest : List Token) : ByteSpan :=
  let first := look eof tokens
  ⟨first.start, (((tokens.take (tokens.length - rest.length)).getLast?).map (·.span.stop)).getD first.stop⟩

/-- The entries of an inline table assigned at `path`, in source order, each under `path`. -/
private def Entry.under (path : List String) (entry : Entry) : Entry :=
  { entry with path := path ++ entry.path }

-- Each function takes fuel above its measure (twice the remaining token count, plus one in a
-- container's own loop, so a container may enter value at the same token count), and recurses
-- structurally on the fuel, which the kernel evaluates; the measure is that of the well-founded
-- order (token count, phase), so no call runs out.
-- It returns the value's classification, so each scalar is validated once, here, and for an inline
-- table its assignments, with paths relative to the table; an array's elements are not entries.
private def value (eof : ByteSpan) (fuel budget : Nat) (tokens : List Token)
    (fueled : 2 * tokens.length < fuel) : Except Error (Value × List Entry × Remainder tokens.length) :=
  match fuel, fueled with
  | 0, fueled => absurd fueled (Nat.not_lt_zero _)
  | fuel + 1, fueled =>
    match ht : tokens with
    | ⟨.quoted _ contents, _⟩ :: rest => do
      let contents ← contents.mapError Error.malformed
      return (.string contents, [], ⟨rest, by simp⟩)
    | ⟨.bare atom, span⟩ :: rest =>
      let (text, stop, ⟨tail, joinedRest⟩) := joined span.stop atom rest
      match scalar? text with
      | some classified => .ok (classified, [], ⟨tail, by simp; omega⟩)
      | none => .error (.malformed ⟨span.start, stop⟩)
    | ⟨.mark '[', span⟩ :: rest => do
      let ⟨items, shorter⟩ := skipLines rest
      return (.array, [], ← array fuel span budget items (by simp_all <;> omega) (by simp_all <;> omega))
    | ⟨.mark '{', span⟩ :: rest => do
      let (entries, rest) ← inlineTable fuel span budget [] [] rest (by simp) (by simp_all <;> omega)
      return (.inlineTable, entries, rest)
    | _ => .error (.malformed (look eof tokens))
termination_by structural fuel
where
  -- Keep the enclosing bound across siblings so the comma branches are tail calls.
  array (fuel : Nat) {bound : Nat} (opener : ByteSpan) (budget : Nat) (tokens : List Token)
      (within : tokens.length ≤ bound) (fueled : 2 * tokens.length + 1 < fuel) :
      Except Error (Remainder bound) :=
    match fuel, fueled with
    | 0, fueled => absurd fueled (Nat.not_lt_zero _)
    | fuel + 1, fueled =>
      match budget, ht : tokens with
      | 0, _ => .error (.depth opener)
      | _ + 1, ⟨.mark ']', _⟩ :: rest => .ok ⟨rest, by simp_all <;> omega⟩
      | remaining + 1, ts => do
        let (_, _, ⟨tail, parsed⟩) ← value eof fuel remaining ts (by subst ht; omega)
        let ⟨afterLines, skipped⟩ := skipLines tail
        match h : afterLines with
        | ⟨.mark ']', _⟩ :: rest => return ⟨rest, by simp_all <;> omega⟩
        | ⟨.mark ',', _⟩ :: rest =>
          let ⟨next, skippedRest⟩ := skipLines rest
          array fuel opener (remaining + 1) next (by simp_all <;> omega) (by simp_all <;> omega)
        | rest => .error (.malformed (look eof rest))
  termination_by structural fuel
  -- `entries` holds the table's assignments so far, latest first.
  inlineTable (fuel : Nat) {bound : Nat} (opener : ByteSpan) (budget : Nat) (seen : List (List String))
      (entries : List Entry) (tokens : List Token) (within : tokens.length ≤ bound)
      (fueled : 2 * tokens.length + 1 < fuel) : Except Error (List Entry × Remainder bound) :=
    match fuel, fueled with
    | 0, fueled => absurd fueled (Nat.not_lt_zero _)
    | fuel + 1, fueled =>
      match budget, seen, ht : tokens with
      | 0, _, _ => .error (.depth opener)
      | _ + 1, [], ⟨.mark '}', _⟩ :: rest => .ok ([], ⟨rest, by simp_all <;> omega⟩)
      | remaining + 1, keys, ts => do
        let (segments, ⟨tail, keyed⟩) ← path eof remaining ts
        let ⟨rest, consumed⟩ ← consumeMark eof '=' tail
        if keys.any (fun p => p.isPrefixOf segments || segments.isPrefixOf p) then
          throw (.malformed (look eof ts))
        let (classified, children, ⟨afterValue, parsed⟩) ←
          value eof fuel (remaining - segments.length) rest (by subst ht; omega)
        let entries := (children.map (Entry.under segments)).reverse ++
          ⟨segments, look eof ts, classified, valueSpan eof rest afterValue⟩ :: entries
        match h : afterValue with
        | ⟨.mark '}', _⟩ :: rest => return (entries.reverse, ⟨rest, by simp_all <;> omega⟩)
        | ⟨.mark ',', _⟩ :: rest =>
          inlineTable fuel opener (remaining + 1) (segments :: keys) entries rest (by simp_all <;> omega)
            (by simp_all <;> omega)
        | rest => .error (.malformed (look eof rest))
  termination_by structural fuel

private structure Definitions where
  explicitTables : List (List String) := []
  dottedTables : List (List String) := []
  keys : List (List String) := []
  /-- Paths declared as arrays of tables (`[[path]]`). -/
  arrayTables : List (List String) := []

-- Only proper prefixes inside the active table are defined by a dotted assignment.
private def dottedPrefixes (header : List String) : List String → List (List String)
  | [] | [_] => []
  | segment :: next :: rest =>
    let tablePath := header ++ [segment]
    tablePath :: dottedPrefixes tablePath (next :: rest)

/-- A table header: its full path, the span of its first path segment, whether it is `[[path]]`, one
element of an array of tables, rather than `[path]`, and the number of entries before it, so its
own assignments are the entries from `firstEntry` up to the next header's. -/
structure Header where
  path : List String
  span : ByteSpan
  array : Bool
  firstEntry : Nat
  deriving DecidableEq, Repr

/-- The recognized document in source order: explicit table headers, and every assignment, each
followed by the assignments of the inline table it assigns, if any, under its path. -/
structure Document where
  tables : List Header
  entries : List Entry
  deriving DecidableEq, Repr

-- Structural on fuel above the token count, as `value`, so the kernel evaluates it.
private def document (eof : ByteSpan) (limit fuel : Nat) (header : List String) (defs : Definitions)
    (doc : Document) (tokens : List Token) (fueled : tokens.length < fuel) : Except Error Document :=
  match fuel, fueled with
  | 0, fueled => absurd fueled (Nat.not_lt_zero _)
  | fuel + 1, fueled =>
    match _h : tokens with
    | [] => .ok ⟨doc.tables.reverse, doc.entries.reverse⟩
    | ⟨.mark '\n', _⟩ :: rest => document eof limit fuel header defs doc rest (by simp_all <;> omega)
    -- An array-of-tables header `[[path]]`, its brackets doubled without space. Each header opens a
    -- new element, so what an earlier element defined below the path may be defined again. The path
    -- may not be a key's or lie below one, and its first header may not follow any table or key at
    -- or below it.
    | ⟨.mark '[', opener⟩ :: ⟨.mark '[', inner⟩ :: rest => do
      unless inner.start == opener.stop do throw (.malformed inner)
      let (segments, ⟨afterPath, keyed⟩) ← path eof limit rest
      let close := look eof afterPath
      let ⟨afterClose, closed⟩ ← consumeMark eof ']' afterPath
      unless (look eof afterClose).start == close.stop do throw (.malformed (look eof afterClose))
      let ⟨tail, consumed⟩ ← consumeMark eof ']' afterClose
      let fresh := !defs.arrayTables.contains segments
      if defs.keys.any (·.isPrefixOf segments) ||
          fresh && (defs.explicitTables ++ defs.dottedTables ++ defs.keys ++ defs.arrayTables).any
            (segments.isPrefixOf ·) then
        throw (.redefined segments (look eof rest))
      unless tail.isEmpty || (tail.head?.map Token.kind matches some (.mark '\n')) do
        throw (.malformed (look eof tail))
      let earlier (p : List String) : Bool := !(segments.isPrefixOf p && p != segments)
      document eof limit fuel segments
        { explicitTables := defs.explicitTables.filter earlier
          dottedTables := defs.dottedTables.filter earlier
          keys := defs.keys.filter earlier
          arrayTables := segments :: defs.arrayTables.filter (fun p => earlier p && p != segments) }
        { doc with tables := ⟨segments, look eof rest, true, doc.entries.length⟩ :: doc.tables } tail
        (by simp_all <;> omega)
    | ⟨.mark '[', _⟩ :: rest => do
      let (segments, ⟨afterPath, keyed⟩) ← path eof limit rest
      let ⟨tail, consumed⟩ ← consumeMark eof ']' afterPath
      if defs.explicitTables.contains segments || defs.dottedTables.contains segments ||
          defs.arrayTables.contains segments ||
          defs.keys.any (·.isPrefixOf segments) then throw (.redefined segments (look eof rest))
      unless tail.isEmpty || (tail.head?.map Token.kind matches some (.mark '\n')) do
        throw (.malformed (look eof tail))
      document eof limit fuel segments { defs with explicitTables := segments :: defs.explicitTables }
        { doc with tables := ⟨segments, look eof rest, false, doc.entries.length⟩ :: doc.tables } tail
        (by simp_all <;> omega)
    | _ => do
      let (segments, ⟨afterPath, keyed⟩) ← path eof (limit - header.length) tokens
      let ⟨rest, consumed⟩ ← consumeMark eof '=' afterPath
      let full := header ++ segments
      if defs.keys.any (fun p => p.isPrefixOf full || full.isPrefixOf p) ||
          defs.explicitTables.any (fun table =>
            full.isPrefixOf table ||
              (header != table && header.isPrefixOf table && table.isPrefixOf full)) ||
          -- A key may not be or contain an array of tables, nor extend one through a dotted key.
          defs.arrayTables.any (fun table =>
            full.isPrefixOf table || (table.isPrefixOf full && !table.isPrefixOf header)) then
        throw (.redefined full (look eof tokens))
      let (classified, children, ⟨tail, parsed⟩) ←
        value eof (2 * rest.length + 1) (limit - full.length) rest (by omega)
      unless tail.isEmpty || (tail.head?.map Token.kind matches some (.mark '\n')) do
        throw (.malformed (look eof tail))
      let entry : Entry := ⟨full, look eof tokens, classified, valueSpan eof rest tail⟩
      document eof limit fuel header
        { defs with keys := full :: defs.keys
                    dottedTables := dottedPrefixes header segments ++ defs.dottedTables }
        { doc with entries := (children.map (Entry.under full)).reverse ++ entry :: doc.entries } tail
        (by simp_all <;> omega)
termination_by structural fuel


/-- Recognize `text` and return its table headers and assignments. -/
def parse (limit : Nat) (text : String) : Except Error Document :=
  let fuel := text.utf8ByteSize + 1
  let tokens := lex fuel 0 text.toList []
  document ⟨text.utf8ByteSize, text.utf8ByteSize⟩ limit (tokens.length + 1) [] {} ⟨[], []⟩ tokens
    (Nat.lt_succ_self _)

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
Revision 3: the recognizer reads floats, date-times and array-of-tables headers, so text that
revision 2 refused as malformed at one of them (an array-of-tables header whose path exceeds the
budget, or a container nested beyond it after a float) now reaches the depth check.
R-0589 and docs/decisions.md#decided-project-concrete-toml own the manifest boundary. -/
def DepthAccepted (text : String) : Prop :=
  (match validate depthLimit text with | .error (.depth _) => false | _ => true) = true

instance (text : String) : Decidable (DepthAccepted text) :=
  inferInstanceAs (Decidable (_ = true))

/-- The bounded recognizer must accept the manifest as TOML 1.0.0 syntax.
R-0589 and docs/decisions.md#decided-project-concrete-toml track full TOML and schema decoding.
Revision 3 accepts the whole TOML 1.0.0 grammar within the size and depth bounds: floats
(`float?`), offset and local date-times, local dates and local times (`dateTime?`), and arrays of
tables (`[[path]]`), which revision 2 refused. Revision 2 accepted every TOML 1.0.0 integer form
(`integer?`), where revision 1 accepted only signed decimal digits without underscores. A bare
value that is no TOML value (`scalar?`), for instance `1__0`, `_1`, `1_`, `01`, `1x`, `1.`,
`1979-02-30`, `24:00:00` or a second 60 where no leap second can occur (`dateTime?`), such as
`1979-05-27T07:32:60Z`, is refused here (`MANIFEST-SYNTAX`) at the whole bare value, before
the pin gate or the schema reads any key; the value rules (`MANIFEST-VALUE`) judge every
well-formed value, whatever its type. -/
def SyntaxAccepted (text : String) : Prop :=
  (match validate depthLimit text with | .ok () => true | .error _ => false) = true

instance (text : String) : Decidable (SyntaxAccepted text) :=
  inferInstanceAs (Decidable (_ = true))

def sizeRule : Core.RuleId := ⟨``SizeAccepted, 1⟩
def encodingRule : Core.RuleId := ⟨``EncodingAccepted, 1⟩
def depthRule : Core.RuleId := ⟨``DepthAccepted, 3⟩
def syntaxRule : Core.RuleId := ⟨``SyntaxAccepted, 3⟩

/-! ## Decoding: the pin gate, then the selected version's schema

What a manifest means, decided 2026-12-06 (docs/decisions.md#decided-2026-12-06-language-rules-pin).
A recognized document (`parse`, version-independent bounded TOML 1.0.0, which has already refused
duplicate definitions, redefinitions and additions to a closed inline table) is decoded in two
steps:

1. **The pin gate** (`pin?`, then `ConcreteSpec.Project.selectLanguage`). The root key
   `language-rules-version` must be a string holding the canonical `MAJOR.MINOR` text of a version
   (`LanguageRulesVersion.ofCanonical?`). The gate reads that key alone, before any other key or
   table, so a manifest pinning a version this compiler does not declare is refused for its pin
   whatever else it holds: `"0.2"` with a `[policy]` table is `MANIFEST-PIN`, not `MANIFEST-KEY`.
   A missing pin is `MANIFEST-PIN` at the document, an unsupported one `MANIFEST-PIN` at its value,
   and a value of another type or a noncanonical text `MANIFEST-VALUE` at its value.
2. **The selected version's schema** (`schemaOf?`). The pin selects one exact rule set from the
   versions the compiler declares (`supportedLanguage`); it is not a minimum, and no other version
   is substituted. That one version also selects the manifest's whole schema and its defaults:
   there is no second file-level version and no per-table schema version. The 0.1 schema
   (`schemaV0_1At`) has the root pin, the optional table `budgets` with its optional key
   `ssa-work-ticks`, the SSA checker's work limit in ticks
   (docs/decisions.md#decided-2026-12-06-ssa-work-ticks), and the optional table `policy` with the
   keys its stage admits (below). Each table may be written as a header (`[budgets]`), through
   dotted keys (`budgets.ssa-work-ticks = …`) or as an inline table
   (`budgets = { ssa-work-ticks = … }`), which TOML 1.0.0 defines as the same table.

**The 0.1 schema is unfrozen.** Before the Core freeze (ROADMAP A2c) the language-rules 0.1 schema
grows with each slice; every change bumps the revisions of the rules it changes and
`Core.specVersion`. After A2c it is immutable, and a later change needs a new language-rules
version (docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite, Q3).

* **The file.** The manifest is TOML 1.0.0 within the bounded recognizer above (`SyntaxAccepted`),
  which accepts the whole grammar: integers take every TOML 1.0.0 form (`integer?`), and floats,
  date-times and arrays of tables are values and headers the schema judges, so a float assigned
  to `budgets.ssa-work-ticks` is `MANIFEST-VALUE` and an array of tables `MANIFEST-KEY`. Only the
  project root's `Concrete.toml` is read (`Concrete.Driver.Project.checkInvocation`): no parent
  directory's manifest is merged, and no environment variable or command-line option changes what
  it means.
* **The policy table and its stages.** `policy` holds program and artifact requirements checked
  against `concrete facts` (docs/decisions.md#amendment-2026-12-06-stack-budget, item 1). Its keys
  are admitted in stages, each when its slice lands: a stage is the list of admitted `PolicyKey`s,
  and `SchemaItemKnown` takes it with the item. Slice 0's closure (`schemaV0_1`, which the
  compiler selects through `schemaOf?`) admits `max-stack-bytes` alone; slice 1
  (`schemaV0_1Slice1`) admits every key of `PolicyKey.all`. A key the stage does not admit, such
  as `policy.no-alloc` or the alias `policy.max_stack_bytes` under `schemaV0_1`, is `MANIFEST-KEY`,
  like any unknown key.
* **Unknown and reserved items.** Every other table or key is unknown and refused
  (`MANIFEST-KEY`), including empty tables. The root names in `reservedTables` (`assumptions`,
  `package`, `dependencies`, `workspace` and `tool`) are reserved: refused like any unknown name.
  Tool data, when a version defines it, may never change the program's meaning or its evidence.
* **Spelling.** Keys are kebab-case, and each item has exactly one spelling: there are no aliases.
  The Lean names map each key to camel case: `language-rules-version` is `languageRulesVersionPath`,
  `languageRulesVersion?` and `Settings.pin`, `budgets.ssa-work-ticks` is `ssaWorkTicksPath`,
  `ssaWorkTicks?` and `Settings.ssaWorkTicks`, and `policy.max-stack-bytes` is
  `maxStackBytesPath`, `maxStackBytes?` and `Settings.maxStackBytes`. -/

/-- The full key path of the language-rules pin. -/
def languageRulesVersionPath : List String := ["language-rules-version"]

/-- The full path of the budgets table. -/
def budgetsPath : List String := ["budgets"]

/-- The full key path of the SSA work limit. -/
def ssaWorkTicksPath : List String := budgetsPath ++ ["ssa-work-ticks"]

/-- The largest accepted SSA work limit, the portable signed 64-bit TOML integer ceiling. -/
def ssaWorkTicksMax : Nat := 9223372036854775807

/-- The full path of the policy table. -/
def policyPath : List String := ["policy"]

/-! ### The policy table's keys

Slice 1's keys (docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite, Q1) are the
explicit clauses of the predictable policy (R-0576, docs/decisions.md#decided-project-predictable-policy)
and the stack budget of the stack-budget amendment:

| key | value | meaning |
|---|---|---|
| `no-alloc` | boolean | `true` requires `Clause.noAlloc` of every function |
| `no-blocking` | boolean | `true` requires `Clause.noBlocking` |
| `no-foreign-calls` | boolean | `true` requires `Clause.noForeignCalls` |
| `terminates` | boolean | `true` requires `Clause.terminates` |
| `stack-bound` | boolean | `true` requires `Clause.stackBound` |
| `max-stack-bytes` | integer from 1 through 9223372036854775807 | the whole program's stack budget in bytes |

A clause key holds a TOML boolean; `false` requires nothing, like an absent key. There is no
`predictable` mode word: the clauses are written out
(docs/decisions.md#decided-2026-11-22-explicit-policy-clauses). Each required clause accepts no
named assumption: slice 1's policy is the explicit statement under Q13 that no trusted assumption
is acceptable, so whoever checks a decoded clause (R-0575's facts, plan obligation W2) checks it
as a `Requirement` with an empty allowance. `[assumptions]` stays reserved (Q2). -/

/-- The keys of the policy table. -/
inductive PolicyKey where
  | noAlloc | noBlocking | noForeignCalls | terminates | stackBound | maxStackBytes
  deriving DecidableEq, Repr

namespace PolicyKey

/-- Every key, in the order the decoded policy lists its clauses. -/
def all : List PolicyKey := [noAlloc, noBlocking, noForeignCalls, terminates, stackBound, maxStackBytes]

/-- The one written spelling of a key. -/
def spelling : PolicyKey → String
  | noAlloc => "no-alloc"
  | noBlocking => "no-blocking"
  | noForeignCalls => "no-foreign-calls"
  | terminates => "terminates"
  | stackBound => "stack-bound"
  | maxStackBytes => "max-stack-bytes"

/-- The key a written segment spells, if any. -/
def ofSpelling? (text : String) : Option PolicyKey := all.find? (·.spelling == text)

/-- A key's full path. -/
def path (key : PolicyKey) : List String := policyPath ++ [key.spelling]

/-- The predictable-policy clause a boolean key requires when `true`; none for the stack budget,
which bounds the final artifact (docs/decisions.md#amendment-2026-12-06-stack-budget, item 3). -/
def clause? : PolicyKey → Option Clause
  | noAlloc => some .noAlloc
  | noBlocking => some .noBlocking
  | noForeignCalls => some .noForeignCalls
  | terminates => some .terminates
  | stackBound => some .stackBound
  | maxStackBytes => none

theorem ofSpelling?_spelling (key : PolicyKey) : ofSpelling? key.spelling = some key := by
  cases key <;> decide

/-- Exactly one spelling per key: decoding a spelling gives back the key it spells. -/
theorem spelling_ofSpelling? {text : String} {key : PolicyKey} (h : ofSpelling? text = some key) :
    key.spelling = text := by
  unfold ofSpelling? at h
  have := List.find?_some h
  simpa using this

end PolicyKey

/-- Distinct keys have distinct spellings, and every key is listed. -/
example : (PolicyKey.all.map PolicyKey.spelling).Nodup ∧
    ∀ key : PolicyKey, key ∈ PolicyKey.all := ⟨by decide, by intro key; cases key <;> decide⟩

/-- No alias: other casings, separators, the snake_case examples of the explicit-clauses decision
and the mode word `predictable` spell no key. -/
example : ["no_alloc", "noAlloc", "No-Alloc", "no-ffi", "no_foreign_calls", "max_stack_bytes",
    "maxStackBytes", "stack_bound", "terminate", "predictable", "no-alloc ", ""].all
    (PolicyKey.ofSpelling? · = none) := by decide

/-- The full key path of the stack budget. -/
def maxStackBytesPath : List String := PolicyKey.maxStackBytes.path

/-- The admitted policy key a full path names: a key of the policy table that the stage
`admitted` admits. -/
def admittedKey? (admitted : List PolicyKey) : List String → Option PolicyKey
  | ["policy", segment] => (PolicyKey.ofSpelling? segment).filter (· ∈ admitted)
  | _ => none

theorem admittedKey?_path {admitted : List PolicyKey} {key : PolicyKey} (h : key ∈ admitted) :
    admittedKey? admitted key.path = some key := by
  simp [admittedKey?, PolicyKey.path, policyPath, PolicyKey.ofSpelling?_spelling, h]

/-- Root tables refused as unknown at every stage of the 0.1 schema, in every TOML form (a header,
a dotted key or an inline table). -/
def reservedTables : List String :=
  ["assumptions", "package", "dependencies", "workspace", "tool"]

/-- A table, by its full path (a header, or a key whose value is an inline table), an array of
tables, by its full path (a `[[path]]` header), or a key assignment, by its full path. -/
inductive Item where
  | table (path : List String)
  | arrayTable (path : List String)
  | key (path : List String)
  deriving DecidableEq, Repr

/-- The items the 0.1 schema knows at the stage that admits the policy keys `admitted`: the root
key `language-rules-version`, the table `budgets` and its key `budgets.ssa-work-ticks`, and, once
the stage admits a policy key, the table `policy` and each admitted key `policy.<key>`. No array
of tables is known: `[[budgets]]` and `[[policy]]` are not the tables. A value other than an inline
table assigned to `budgets` or `policy` is not the table either, and neither is a subtable such as
`[policy.x]`.
Revision 4 adds the policy table and its staged keys
(docs/decisions.md#amendment-2026-12-06-stack-budget, item 1, and
docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite); at the stage that admits no
key it knows exactly revision 3's items. Revision 3 judges arrays of tables, which revision 2's
recognizer refused as malformed. Revision 2: revision 1 also set `[policy]` and `[assumptions]`
apart as pending and had no pin key.
R-0603, R-0589 and docs/decisions.md#decided-2026-12-06-language-rules-pin own the manifest
schema. -/
def SchemaItemKnown (input : List PolicyKey × Item) : Prop :=
  match input with
  | (admitted, .table path) => path = budgetsPath ∨ (path = policyPath ∧ admitted ≠ [])
  | (_, .arrayTable _) => False
  | (admitted, .key path) => path = languageRulesVersionPath ∨ path = ssaWorkTicksPath ∨
      (admittedKey? admitted path).isSome = true

instance (input : List PolicyKey × Item) : Decidable (SchemaItemKnown input) :=
  match input with
  | (admitted, .table path) =>
    inferInstanceAs (Decidable (path = budgetsPath ∨ (path = policyPath ∧ admitted ≠ [])))
  | (_, .arrayTable _) => inferInstanceAs (Decidable False)
  | (admitted, .key path) => inferInstanceAs (Decidable (path = languageRulesVersionPath ∨
      path = ssaWorkTicksPath ∨ (admittedKey? admitted path).isSome = true))

/-- No reserved table is known at any stage up to slice 1's, whether written as a table or a key. -/
example : [[], [PolicyKey.maxStackBytes], PolicyKey.all].all (fun admitted =>
    reservedTables.all (fun name => !decide (SchemaItemKnown (admitted, .table [name])) &&
      !decide (SchemaItemKnown (admitted, .arrayTable [name])) &&
      !decide (SchemaItemKnown (admitted, .key [name])))) = true := by
  decide

/-- At the stage that admits no policy key, the policy table and every key under it are unknown,
as in revision 3. -/
example : PolicyKey.all.all (fun key => !decide (SchemaItemKnown ([], .key key.path))) &&
    !decide (SchemaItemKnown ([], .table policyPath)) = true := by
  decide

/-- The decoded language-rules pin: a TOML string whose contents are a canonical version. Every
other value type and every other text has none. Whether the version is supported is the language
selection's judgment (`selectLanguage`), so `"0.2"` decodes here. -/
def languageRulesVersion? : Value → Option LanguageRulesVersion
  | .string contents => LanguageRulesVersion.ofCanonical? contents
  | _ => none

/-- The pin gate's value rule: the root `language-rules-version` holds a string whose contents are
the canonical text of a version (`languageRulesVersion?`). A refused value is `MANIFEST-VALUE` at
the value's span, before the language selection judges the version.
R-0603 and docs/decisions.md#decided-2026-12-06-language-rules-pin own the manifest schema. -/
def LanguageRulesVersionValueAccepted (value : Value) : Prop :=
  (languageRulesVersion? value).isSome = true

instance (value : Value) : Decidable (LanguageRulesVersionValueAccepted value) :=
  inferInstanceAs (Decidable (_ = true))

/-- The decoded SSA work limit: a TOML integer from 1 through `ssaWorkTicksMax`, in any of its
TOML forms (`integer?`). A negative integer, zero, a larger integer and every other value type,
a float such as `1.5` or `6.4e7` and a date-time included, have none. -/
def ssaWorkTicks? : Value → Option Nat
  | .integer n => if 1 ≤ n ∧ n ≤ ssaWorkTicksMax then some n.toNat else none
  | _ => none

/-- The default of `budgets.ssa-work-ticks`: the SSA work limit of a manifest without the key, and of
single-file mode (docs/decisions.md#decided-2026-12-06-ssa-work-ticks). It is written from the
decision; the compiler's constant is compared with it by
`Concrete.Driver.defaultBudgetIsDecided`. -/
def ssaWorkTicksDefault : Nat := 64000000

/-- Version 0.1's value rule for `budgets.ssa-work-ticks`: an integer from 1 through
`ssaWorkTicksMax` (`ssaWorkTicks?`). A refused value is `MANIFEST-VALUE` at the value's span.
R-0603 and docs/decisions.md#decided-2026-12-06-language-rules-pin own the manifest schema. -/
def SSAWorkTicksAccepted (value : Value) : Prop := (ssaWorkTicks? value).isSome = true

instance (value : Value) : Decidable (SSAWorkTicksAccepted value) :=
  inferInstanceAs (Decidable (_ = true))

/-- The decoded value of a clause key: a TOML boolean. Every other value type, a string `"true"`
and an integer `1` included, has none. -/
def clauseValue? : Value → Option Bool
  | .boolean b => some b
  | _ => none

/-- The value rule of the five clause keys: a TOML boolean (`clauseValue?`). A refused value is
`MANIFEST-VALUE` at its span. R-0576 and
docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite own the policy table. -/
def PolicyClauseValueAccepted (value : Value) : Prop := (clauseValue? value).isSome = true

instance (value : Value) : Decidable (PolicyClauseValueAccepted value) :=
  inferInstanceAs (Decidable (_ = true))

/-- The largest accepted stack budget (docs/decisions.md#amendment-2026-12-06-stack-budget,
item 2). -/
def maxStackBytesMax : Nat := 9223372036854775807

/-- The decoded stack budget: a TOML integer from 1 through `maxStackBytesMax`, in any of its TOML
forms (`integer?`). Zero, a negative or larger integer and every other value type have none. -/
def maxStackBytes? : Value → Option Nat
  | .integer n => if 1 ≤ n ∧ n ≤ maxStackBytesMax then some n.toNat else none
  | _ => none

/-- The value rule of `policy.max-stack-bytes`: an integer from 1 through `maxStackBytesMax`
(`maxStackBytes?`), `MANIFEST-VALUE` at the value's span otherwise. The amendment names this rule
(docs/decisions.md#amendment-2026-12-06-stack-budget, item 1; R-0589). -/
def MaxStackBytesAccepted (value : Value) : Prop := (maxStackBytes? value).isSome = true

instance (value : Value) : Decidable (MaxStackBytesAccepted value) :=
  inferInstanceAs (Decidable (_ = true))

def schemaItemRule : Core.RuleId := ⟨``SchemaItemKnown, 4⟩
def languageRulesVersionValueRule : Core.RuleId := ⟨``LanguageRulesVersionValueAccepted, 1⟩
def ssaWorkTicksRule : Core.RuleId := ⟨``SSAWorkTicksAccepted, 1⟩
def policyClauseValueRule : Core.RuleId := ⟨``PolicyClauseValueAccepted, 1⟩
def maxStackBytesRule : Core.RuleId := ⟨``MaxStackBytesAccepted, 1⟩

/-- The first refusal of a recognized document's content: the pin gate's value refusal, or the
selected schema's. -/
inductive SchemaError where
  | unknown (item : Item) (span : ByteSpan)
  /-- `language-rules-version` with a value that is not a string holding a canonical version. -/
  | languageRulesVersion (value : Value) (span : ByteSpan)
  /-- `budgets.ssa-work-ticks` with a value of the wrong type or outside its range. -/
  | ssaWorkTicks (value : Value) (span : ByteSpan)
  /-- An admitted clause key with a value that is not a boolean. -/
  | clauseValue (key : PolicyKey) (value : Value) (span : ByteSpan)
  /-- An admitted `policy.max-stack-bytes` with a value of the wrong type or outside its range. -/
  | maxStackBytes (value : Value) (span : ByteSpan)
  deriving DecidableEq, Repr

/-- The rule a schema refusal cites. -/
def SchemaError.rule : SchemaError → Core.RuleId
  | .unknown .. => schemaItemRule
  | .languageRulesVersion .. => languageRulesVersionValueRule
  | .ssaWorkTicks .. => ssaWorkTicksRule
  | .clauseValue .. => policyClauseValueRule
  | .maxStackBytes .. => maxStackBytesRule

/-- The span a schema refusal cites: an unknown item's first path segment, or a refused value. -/
def SchemaError.span : SchemaError → ByteSpan
  | .unknown _ span | .languageRulesVersion _ span | .ssaWorkTicks _ span
  | .clauseValue _ _ span | .maxStackBytes _ span => span

/-- A decoded pin: the version it requests and the span of its value. -/
structure Pin where
  version : LanguageRulesVersion
  span : ByteSpan
  deriving DecidableEq, Repr

/-- The pin gate's reading of a recognized document: its root `language-rules-version` decoded to a
version, none if the document has no such key, or the value refusal of a pin that is not a string
holding a canonical version. It reads no other key or table. The recognizer has refused a second
definition, and an inline table's entries are never at the root, so the root key is unique. -/
def pin? (doc : Document) : Except SchemaError (Option Pin) :=
  match doc.entries.find? (·.path == languageRulesVersionPath) with
  | none => .ok none
  | some entry =>
    match languageRulesVersion? entry.value with
    | some version => .ok (some ⟨version, entry.span⟩)
    | none => .error (.languageRulesVersion entry.value entry.span)

/-- What a manifest determines, before the compiler's defaults: its pin (none in single-file mode),
its SSA work limit, its stack budget, if present, and the clauses its policy requires, in
`PolicyKey.all` order. -/
structure Settings where
  pin : Option Pin
  ssaWorkTicks : Option Nat
  maxStackBytes : Option Nat
  clauses : List Clause
  deriving DecidableEq, Repr

/-- The settings of single-file mode, which has no manifest. -/
def Settings.standalone : Settings := ⟨none, none, none, []⟩

/-- A version's whole manifest schema: given the document's accepted pin, the settings the document
determines, or the first refusal. -/
abbrev Schema := Pin → Document → Except SchemaError Settings

/-- The 0.1 schema at the stage that admits the policy keys `admitted`, after the pin gate: table
headers in order (an array-of-tables header as an array of tables), then assignments in order. An
assignment of an inline table is the table at its path, and the table's own assignments follow it
as entries under that path; a known key's value is decoded before its form is considered, so an
inline table, a float or a date-time assigned to `budgets.ssa-work-ticks` or to an admitted policy
key is a wrong value. -/
def schemaV0_1At (admitted : List PolicyKey) : Schema := fun pin doc => do
  for header in doc.tables do
    let item := if header.array then Item.arrayTable header.path else .table header.path
    unless decide (SchemaItemKnown (admitted, item)) do throw (.unknown item header.span)
  let mut ticks := none
  let mut stack := none
  let mut required : List PolicyKey := []
  for entry in doc.entries do
    if entry.path = languageRulesVersionPath then continue
    else if entry.path = ssaWorkTicksPath then
      match ssaWorkTicks? entry.value with
      | some n => ticks := some n
      | none => throw (.ssaWorkTicks entry.value entry.span)
    else
      match admittedKey? admitted entry.path with
      | some .maxStackBytes =>
        match maxStackBytes? entry.value with
        | some n => stack := some n
        | none => throw (.maxStackBytes entry.value entry.span)
      | some key =>
        match clauseValue? entry.value with
        | some true => required := key :: required
        | some false => pure ()
        | none => throw (.clauseValue key entry.value entry.span)
      | none =>
        let item := if entry.value = .inlineTable then Item.table entry.path else .key entry.path
        unless decide (SchemaItemKnown (admitted, item)) do throw (.unknown item entry.key)
  return ⟨some pin, ticks, stack,
    PolicyKey.all.filterMap fun key => if key ∈ required then key.clause? else none⟩

/-- The 0.1 schema at slice 0's closure: `policy.max-stack-bytes` is the only admitted policy key
(docs/decisions.md#amendment-2026-12-06-stack-budget). The compiler selects this stage
(`schemaOf?`) until it enforces the clauses (plan obligations W1–W3 in
docs/proposals/slice1-spec-plan.md): admitting a clause it does not check would turn a refusal
into an unchecked acceptance. -/
def schemaV0_1 : Schema := schemaV0_1At [.maxStackBytes]

/-- The 0.1 schema at slice 1: every key of `PolicyKey.all` is admitted. -/
def schemaV0_1Slice1 : Schema := schemaV0_1At PolicyKey.all

/-- The manifest schema of each language-rules version the compiler declares. A version selects
its whole schema and defaults. -/
def schemaOf? (version : LanguageRulesVersion) : Option Schema :=
  if version = ⟨0, 1⟩ then some schemaV0_1 else none

/-- The supported version has its schema. -/
theorem schemaOf?_supported : schemaOf? supportedLanguage = some schemaV0_1 := rfl

/-- A refusal of a whole manifest's text, in the order `Concrete.Driver.Project.decodeManifest`
checks: the size, the bounded syntax, the pin gate, then the schema. The text is already UTF-8. -/
inductive Refusal where
  | size
  | invalid (error : Error)
  | pin (refusal : PinRefusal) (span : ByteSpan)
  | schema (error : SchemaError)
  deriving DecidableEq, Repr

def Refusal.rule : Refusal → Core.RuleId
  | .size => sizeRule
  | .invalid (.depth _) => depthRule
  | .invalid _ => syntaxRule
  | .pin .. => languagePinRule
  | .schema error => error.rule

def Refusal.span : Refusal → ByteSpan
  | .size => ⟨byteLimit, byteLimit + 1⟩
  | .invalid (.depth span) | .invalid (.malformed span) | .invalid (.redefined _ span) => span
  | .pin _ span => span
  | .schema error => error.span

/-- Decode a manifest's text with `schema` in place of the selected version's: the composition
`Concrete.Driver.Project.decodeManifest` performs. A missing pin is cited at the document
(`⟨0, 0⟩`), an unsupported one at its value. -/
def decodeWith (schema : Schema) (text : String) : Except Refusal Settings := do
  unless decide (SizeAccepted text.utf8ByteSize) do throw .size
  let doc ← (parse depthLimit text).mapError .invalid
  let pin ← (pin? doc).mapError .schema
  let span := (pin.map Pin.span).getD ⟨0, 0⟩
  let _ ← (selectLanguage supportedLanguage (.project (pin.map Pin.version))).mapError (.pin · span)
  let some accepted := pin | throw (.pin .missing span)
  (schema accepted doc).mapError .schema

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
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Settings.ssaWorkTicks.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Settings.maxStackBytes.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.SizeAccepted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.LanguageRulesVersionValueAccepted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.SSAWorkTicksAccepted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.MaxStackBytesAccepted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.SyntaxAccepted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Token.kind.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Token.span.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.admittedKey?.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.bareKeyChar.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.consumeMark.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.pin?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.schemaOf?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.schemaV0_1.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.schemaV0_1At.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Entry.under.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.document.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.dottedPrefixes.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.escape._sparseCasesOn_1.else_eq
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
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Definitions.arrayTables.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Header.array.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Header.path.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.atomChar.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.dateShape.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.dateTime?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.daysInMonth.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.digits.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.float?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.float?.exponent.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.float?.exponent.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.fullDate?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.joined.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.offset?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.offset?.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.leapSecondAt.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.leapSecondLocal.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.partialTime?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.scalar?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.joined.eq_def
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
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.maxStackBytes?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.validate.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.valueSpan.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.value.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Entry.key.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Header.span.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.PolicyKey.ctorIdx.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.PolicyKey.ofSpelling?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.PolicyKey.spelling.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.Value.ctorIdx.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.clauseValue?._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.clauseValue?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.clauseValue?.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.decodeWith.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.instDecidableEqItem.decEq.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.instDecidableEqItem.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.instDecidableEqPolicyKey.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.instDecidableEqRefusal.decEq.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.instDecidableEqRefusal.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.instDecidableEqSchemaError.decEq.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.instDecidableEqSchemaError.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.instDecidableEqValue.decEq.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.instDecidableEqValue.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Project.Manifest.schemaV0_1At._sparseCasesOn_5.else_eq
