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
  /-- The text is no TOML at `span`, other than at a bare value. -/
  | malformed (span : ByteSpan)
  /-- The bare value at `span` is no TOML value. `parse_badValue`: `span` is the whole bare value. -/
  | badValue (span : ByteSpan)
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
def punctuation (c : Char) : Bool :=
  ['[', ']', '{', '}', '.', ',', '='].contains c

/-- A character that continues a bare token: a bare key segment or the text of a bare value up to
its next `.` (a float's fraction or a time's seconds fraction is joined by `value`). -/
def atomChar (d : Char) : Bool :=
  !d.isWhitespace && !punctuation d && d != '#' && d != '"' && d != '\''

/-- The shape of a TOML full date, `YYYY-MM-DD` (its ranges are `dateTime?`'s). -/
def dateShape : List Char → Bool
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
      | none => .error (.badValue ⟨span.start, stop⟩)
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


/-! ### The whole bare value

Where a bare value ends is stated over the text alone, without the recognizer's tokens. -/

/-- The atom characters at the end of `value`, after its last `.` or space. -/
def lastAtom (value : List Char) : List Char := (value.reverse.takeWhile atomChar).reverse

/-- Two digits and a colon: the start of a time of day. -/
def timeStart : List Char → Bool
  | h1 :: h2 :: ':' :: _ => h1.isDigit && h2.isDigit
  | _ => false

/-- A bare value that reads `value` so far continues into `rest`: with an atom character, a `.`, or
the one space TOML 1.0.0 allows between a full date and a time of day. -/
def continues (value : List Char) : List Char → Bool
  | [] => false
  | c :: rest => atomChar c || c == '.' || (c == ' ' && dateShape (lastAtom value) && timeStart rest)

/-- `span` is one whole bare value of `text`: it starts with an atom character that does not continue
(`continues`) what precedes it, continues at every later character, and ends where it no longer
continues. -/
def WholeBareValue (text : List Char) (span : ByteSpan) : Prop :=
  ∃ before value after, text = before ++ value ++ after ∧
    span = ⟨(String.ofList before).utf8ByteSize, (String.ofList (before ++ value)).utf8ByteSize⟩ ∧
    (∀ read c, before = read ++ [c] → continues read (c :: value ++ after) = false) ∧
    (∃ c ∈ value.head?, atomChar c = true) ∧
    (∀ read rest, value = read ++ rest → read ≠ [] → rest ≠ [] → continues read (rest ++ after) = true) ∧
    continues value after = false ∧ scalar? (String.ofList value) = none

private abbrev bytes (cs : List Char) : Nat := (String.ofList cs).utf8ByteSize

@[simp] private theorem bytes_nil : bytes [] = 0 := rfl

@[simp] private theorem bytes_cons (c : Char) (cs : List Char) : bytes (c :: cs) = c.utf8Size + bytes cs := by
  simp [bytes, String.ofList_cons, String.utf8ByteSize_append]

@[simp] private theorem bytes_append (a b : List Char) : bytes (a ++ b) = bytes a + bytes b := by
  simp [bytes, String.ofList_append, String.utf8ByteSize_append]

/-- Reading `rest` after `cs` moves from `pos` to `stop` by the bytes of what was read. -/
private def Advances (pos : Nat) (cs : List Char) (stop : Nat) (rest : List Char) : Prop :=
  ∃ read, cs = read ++ rest ∧ stop = pos + bytes read

private theorem Advances.refl (pos : Nat) (cs : List Char) : Advances pos cs pos cs := ⟨[], rfl, rfl⟩

private theorem Advances.trans {a b c : Nat} {x y z : List Char} (left : Advances a x b y)
    (right : Advances b y c z) : Advances a x c z := by
  obtain ⟨p, rfl, rfl⟩ := left
  obtain ⟨q, rfl, rfl⟩ := right
  exact ⟨p ++ q, by simp, by simp [Nat.add_assoc]⟩

private theorem Advances.char (pos : Nat) (c : Char) (cs : List Char) :
    Advances pos (c :: cs) (pos + c.utf8Size) cs := ⟨[c], rfl, by simp⟩

/-- A character that ends a bare value wherever it stands: no atom character, `.` or space. -/
private def Cut (c : Char) : Prop := atomChar c = false ∧ c ≠ '.' ∧ c ≠ ' '

private instance (c : Char) : Decidable (Cut c) := inferInstanceAs (Decidable (_ ∧ _))

/-- As `Advances`, over at least one character, with a character that ends bare values on one side of
where it stops. -/
private def Moves (pos : Nat) (cs : List Char) (stop : Nat) (rest : List Char) : Prop :=
  ∃ read, cs = read ++ rest ∧ stop = pos + bytes read ∧ read ≠ [] ∧
    ((∀ c ∈ read.getLast?, Cut c) ∨ ∀ c ∈ rest.head?, Cut c)

private theorem Moves.one {c : Char} (atom : Cut c) (pos : Nat) (cs : List Char) :
    Moves pos (c :: cs) (pos + c.utf8Size) cs := ⟨[c], rfl, by simp, by simp, .inl (by simpa using atom)⟩

/-- As `Advances`, and the last character read is `last`. -/
private def Ends (last : Char) (pos : Nat) (cs : List Char) (stop : Nat) (rest : List Char) : Prop :=
  ∃ read, cs = read ++ rest ∧ stop = pos + bytes read ∧ read.getLast? = some last

private theorem Advances.ends {last : Char} {a b c : Nat} {x y z : List Char} (left : Advances a x b y)
    (right : Ends last b y c z) : Ends last a x c z := by
  obtain ⟨p, rfl, rfl⟩ := left
  obtain ⟨q, rfl, rfl, ends⟩ := right
  exact ⟨p ++ q, by simp, by simp [Nat.add_assoc], by simp [ends]⟩

private theorem Ends.moves {last : Char} {a b : Nat} {x y : List Char} (h : Ends last a x b y)
    (atom : Cut last) : Moves a x b y := by
  obtain ⟨p, rfl, rfl, ends⟩ := h
  exact ⟨p, rfl, rfl, fun none => by simp [none] at ends, .inl (by rw [ends]; simpa using atom)⟩

private theorem Moves.length {a b : Nat} {x y : List Char} (h : Moves a x b y) : y.length < x.length := by
  obtain ⟨p, rfl, -, nonempty, -⟩ := h
  simpa using List.length_pos_iff.mpr nonempty

private theorem Advances.cons {pos stop : Nat} {c : Char} {cs rest : List Char}
    (h : Advances (pos + c.utf8Size) cs stop rest) : Advances pos (c :: cs) stop rest :=
  (Advances.char pos c cs).trans h

private theorem hex_size {d : Char} {v : Nat} (h : hex d = some v) : d.utf8Size = 1 := by
  have order : ∀ {a b : Char}, a ≤ b → a.val.toNat ≤ b.val.toNat := fun h => h
  have small : d.val.toNat ≤ 127 := by
    unfold hex at h
    split at h
    · rename_i digit
      simp only [Bool.and_eq_true, decide_eq_true_eq] at digit
      exact Nat.le_trans (order digit.2) (by decide)
    · split at h
      · rename_i letter
        simp only [Bool.and_eq_true, decide_eq_true_eq] at letter
        by_cases upper : d.val ≥ 'A'.val ∧ d.val ≤ 'Z'.val
        · exact Nat.le_trans upper.2 (by decide)
        · have lower : d.toLower = d := by exact dite_eq_right upper
          rw [lower] at letter
          exact Nat.le_trans (order letter.2) (by decide)
      · cases h
  exact ite_eq_left (show d.val ≤ 0x7f from small)

/-- A loop whose every step moves the position by its character's bytes moves it by all of them. -/
private theorem forIn_position {f : Char → Nat × Nat → Except ByteSpan (ForInStep (Nat × Nat))}
    (step : ∀ {d s r}, f d s = .ok r → ∃ s', r = .yield s' ∧ s'.2 = s.2 + d.utf8Size) :
    ∀ {cs : List Char} {s s' : Nat × Nat}, forIn cs s f = .ok s' → s'.2 = s.2 + bytes cs
  | [], _, _, h => by cases h; rfl
  | d :: cs, s, s', h => by
    rw [List.forIn_cons] at h
    cases first : f d s with
    | error e => rw [first] at h; cases h
    | ok r =>
      obtain ⟨t, rfl, moved⟩ := step first
      rw [first] at h
      rw [forIn_position step (s := t) h, moved, bytes_cons, Nat.add_assoc]

private theorem escape_advances {pos stop : Nat} {cs rest : List Char} {c : Char}
    (h : escape pos cs = .ok (c, stop, rest)) : Advances pos cs stop rest := by
  cases cs with
  | nil => simp [escape, throw, throwThe, MonadExceptOf.throw] at h
  | cons d tail =>
    have plain : ∀ {x : Char}, (pure (x, pos + d.utf8Size, tail) : Except ByteSpan _) = .ok (c, stop, rest) →
        Advances pos (d :: tail) stop rest := by
      intro x same
      cases same
      exact .char _ _ _
    unfold escape at h
    simp only at h
    split at h
    all_goals first
      | exact plain h
      | (cases h; done)
      | skip
    all_goals
      generalize (ite (_ = true) 4 8 : Nat) = n at h
      rw [List.splitAt_eq] at h
      simp only [bind, Except.bind] at h
      split at h
      · cases h
      rename_i loop
      have moved := forIn_position (by
        intro d s r same
        split at same
        · rename_i v read
          cases same
          exact ⟨_, rfl, by simp [hex_size read]⟩
        · cases same) loop
      split at h
      · cases h
      split at h
      · cases h
      cases h
      exact .cons ⟨_, (List.take_append_drop _ _).symm, by simpa using moved⟩

private theorem continuationPadding_advances (pos : Nat) (cs : List Char) :
    Advances pos cs (continuationPadding pos cs).1 (continuationPadding pos cs).2 := by
  fun_induction continuationPadding pos cs with
  | case1 pos rest ih => exact .cons ih
  | case2 pos rest ih => exact .cons ih
  | case3 pos rest ih => exact .cons ih
  | case4 pos rest ih => exact .cons (.cons ih)
  | case5 => exact .refl _ _

private theorem comment_advances {pos stop : Nat} {cs rest : List Char}
    (h : lex.comment pos cs = .ok (stop, rest)) : Advances pos cs stop rest := by
  induction cs generalizing pos with
  | nil => cases h; exact .refl _ _
  | cons c cs ih =>
    unfold lex.comment at h
    split at h
    · cases h; exact .refl _ _
    · split at h
      · cases h
      · exact .cons (ih h)

private theorem comment_head {pos stop : Nat} {cs rest : List Char}
    (h : lex.comment pos cs = .ok (stop, rest)) : ∀ c ∈ rest.head?, Cut c := by
  induction cs generalizing pos with
  | nil => cases h; simp
  | cons c cs ih =>
    unfold lex.comment at h
    split at h
    · rename_i line
      cases h
      simp only [Bool.or_eq_true, beq_iff_eq] at line
      rcases line with rfl | rfl <;> simp <;> decide
    · split at h
      · cases h
      · exact ih h

private theorem quoted_ends {delim : Char} {multi : Bool} {fuel pos stop : Nat}
    {cs acc rest : List Char} {text : String} (narrow : delim.utf8Size = 1)
    (h : quoted delim multi fuel pos cs acc = .ok (text, stop, rest)) : Ends delim pos cs stop rest := by
  induction fuel generalizing pos cs acc with
  | zero => cases h
  | succ fuel ih =>
    cases cs with
    | nil => cases h
    | cons c cs =>
      unfold quoted at h
      dsimp only at h
      split at h
      · split at h
        · rename_i same _
          obtain rfl := eq_of_beq same
          cases h; exact ⟨[c], rfl, by simp, rfl⟩
        · split at h
          · cases h
            rename_i pair
            obtain ⟨more, rfl⟩ : ∃ more, cs = delim :: delim :: more := by
              match cs, pair with
              | [], pair | [_], pair => simp at pair
              | a :: b :: more, pair => exact ⟨more, by simp_all⟩
            have same : ∀ {n : Nat} {l : List Char},
                bytes ((l.take n).takeWhile (· == delim)) = ((l.take n).takeWhile (· == delim)).length := by
              intro n l
              generalize l.take n = l
              induction l with
              | nil => rfl
              | cons a l ih =>
                by_cases equal : (a == delim) = true
                · have := eq_of_beq equal
                  subst this
                  simp [ih, narrow, Nat.add_comm]
                · simp [equal]
            have within : (more.take 2).takeWhile (· == delim) <+: more :=
              (List.takeWhile_prefix _).trans (List.take_prefix _ _)
            have last : (delim :: (more.take 2).takeWhile (· == delim)).getLast? = some delim := by
              have all : ∀ d ∈ delim :: (more.take 2).takeWhile (· == delim), d = delim := by
                intro d member
                rcases List.mem_cons.mp member with rfl | member
                · rfl
                · exact eq_of_beq (List.all_eq_true.mp List.all_takeWhile d member)
              rw [List.getLast?_eq_some_getLast (by simp)]
              exact congrArg some (all _ (List.getLast_mem _))
            refine (Advances.char _ _ _).ends
              ⟨delim :: delim :: (more.take 2).takeWhile (· == delim), ?_, ?_, by simpa using last⟩
            · simpa using (List.prefix_iff_eq_append.mp within).symm
            · simp [same, narrow]
              omega
          · exact (Advances.char _ _ _).ends (ih h)
      · split at h
        · split at h
          · exact ((Advances.char _ _ _).trans (continuationPadding_advances _ _)).ends (ih h)
          · simp only [bind, Except.bind] at h
            split at h
            · cases h
            · rename_i read
              exact ((Advances.char _ _ _).trans (escape_advances read)).ends (ih h)
        · split at h
          · rename_i ending
            obtain ⟨more, rfl⟩ : ∃ more, cs = '\n' :: more := by
              cases cs with
              | nil => simp at ending
              | cons a more => exact ⟨more, by simp_all⟩
            exact ((Advances.char _ _ _).trans (.char _ '\n' _)).ends (ih h)
          · split at h
            · cases h
            · exact (Advances.char _ _ _).ends (ih h)

/-- A bare token: one run of atom characters, or a date, a space and a time, that no atom character
follows. -/
private def Atom (atom rest : List Char) : Prop :=
  (∃ c ∈ atom.head?, atomChar c = true) ∧
  (∀ read more, atom = read ++ more → read ≠ [] → more ≠ [] → continues read (more ++ rest) = true) ∧
  (continues atom rest = true → rest.head? = some '.')

/-- The tokens the lexer reads from `cs` at `pos`, as far as a bare value needs them: which are bare
tokens and dots, and that each token starts where its characters do. -/
private inductive Lexed : Nat → List Char → List Token → Prop
  | done (pos : Nat) : Lexed pos [] []
  | stuck {pos : Nat} {c : Char} {cs : List Char} {tok : Token} : atomChar c = false → c ≠ '.' →
      (∀ text, tok.kind ≠ .bare text) → tok.kind ≠ .mark '.' → Lexed pos (c :: cs) [tok]
  | blank {pos : Nat} {cs : List Char} {tokens : List Token} : Lexed (pos + 1) cs tokens →
      Lexed pos (' ' :: cs) tokens
  | skip {pos stop : Nat} {c : Char} {cs rest : List Char} {tokens : List Token} : atomChar c = false →
      c ≠ '.' → Moves pos (c :: cs) stop rest → Lexed stop rest tokens →
      Lexed pos (c :: cs) tokens
  | other {pos stop : Nat} {c : Char} {cs rest : List Char} {tok : Token} {tokens : List Token} :
      atomChar c = false → c ≠ '.' → (∀ text, tok.kind ≠ .bare text) → tok.kind ≠ .mark '.' →
      Moves pos (c :: cs) stop rest → Lexed stop rest tokens →
      Lexed pos (c :: cs) (tok :: tokens)
  | dot {pos : Nat} {cs : List Char} {tokens : List Token} : Lexed (pos + 1) cs tokens →
      Lexed pos ('.' :: cs) (⟨.mark '.', ⟨pos, pos + 1⟩⟩ :: tokens)
  | bare {pos : Nat} {atom rest : List Char} {tokens : List Token} : Atom atom rest →
      Lexed (pos + bytes atom) rest tokens →
      Lexed pos (atom ++ rest) (⟨.bare (String.ofList atom), ⟨pos, pos + bytes atom⟩⟩ :: tokens)

private theorem dropWhile_head {p : Char → Bool} {cs : List Char} :
    ∀ c ∈ (cs.dropWhile p).head?, p c = false := by
  intro c member
  simpa using List.head?_dropWhile_not p cs |> fun h => by rw [Option.mem_def.mp member] at h; exact h

private theorem drop_run (cs : List Char) : cs.drop (cs.takeWhile atomChar).length = cs.dropWhile atomChar := by
  induction cs with
  | nil => rfl
  | cons c cs ih => by_cases h : atomChar c = true <;> simp [h, ih]

private theorem mem_run {c : Char} {cs : List Char} (h : c ∈ cs.takeWhile atomChar) : atomChar c = true :=
  List.all_eq_true.mp List.all_takeWhile c h

private theorem lastAtom_run {value : List Char} (run : ∀ c ∈ value, atomChar c = true) :
    lastAtom value = value := by
  unfold lastAtom
  rw [← List.append_nil value.reverse, List.takeWhile_append_of_pos (by simpa using run)]
  simp

/-- The last atom of a run after a character that ends atoms is the run. -/
private theorem lastAtom_append {value run : List Char} (ended : lastAtom value = []) :
    lastAtom (value ++ run) = lastAtom run := by
  have ended : value.reverse.takeWhile atomChar = [] := by simpa [lastAtom] using ended
  unfold lastAtom
  rw [List.reverse_append, List.takeWhile_append]
  split
  · rename_i whole
    rw [ended, List.append_nil, (List.takeWhile_prefix _).eq_of_length whole]
  · rfl

private theorem nil_or_snoc (cs : List Char) : cs = [] ∨ ∃ read c, cs = read ++ [c] := by
  simpa using List.eq_nil_or_concat cs

/-- A whole bare value has at least one byte. -/
theorem WholeBareValue.nonempty {text : List Char} {span : ByteSpan} (whole : WholeBareValue text span) :
    span.start < span.stop := by
  obtain ⟨before, value, after, -, rfl, -, ⟨c, first, -⟩, -⟩ := whole
  cases value with
  | nil => cases first
  | cons d rest =>
    have size := d.utf8Size_pos
    have split := bytes_append before (d :: rest)
    rw [bytes_cons] at split
    change bytes before < bytes (before ++ d :: rest)
    omega

/-- **Two whole bare values of one text that overlap are the same**, so `WholeBareValue` fixes both
ends: no proper part of a whole bare value is one. A text can hold several, apart from each other. -/
theorem WholeBareValue.unique {text : List Char} {a b : ByteSpan} (left : WholeBareValue text a)
    (right : WholeBareValue text b) (before : a.start < b.stop) (after : b.start < a.stop) : a = b := by
  have sizes : ∀ {p q : List Char}, (String.ofList (p ++ q)).utf8ByteSize =
      (String.ofList p).utf8ByteSize + (String.ofList q).utf8ByteSize := fun {p q} => bytes_append p q
  -- A whole bare value starts at no later character of another.
  have inside : ∀ {p v s q w t : List Char}, p ++ v ++ s = q ++ w ++ t →
      (∀ read c, p = read ++ [c] → continues read (c :: v ++ s) = false) →
      (∃ c ∈ v.head?, atomChar c = true) →
      (∀ read rest, v = read ++ rest → read ≠ [] → rest ≠ [] → continues read (rest ++ s) = true) →
      (∀ read c, q = read ++ [c] → continues read (c :: w ++ t) = false) →
      ∀ {more rest : List Char}, q = p ++ more → v = more ++ rest → rest ≠ [] → more = [] := by
    intro p v s q w t same edge first inner edge' more rest starts split nonempty
    subst starts split
    have follows : rest ++ s = w ++ t := by simpa [List.append_assoc] using same
    rcases nil_or_snoc more with rfl | ⟨read, c, rfl⟩
    · rfl
    have stop := edge' (p ++ read) c (by simp)
    rw [List.cons_append, ← follows] at stop
    cases read with
    | nil =>
      obtain ⟨d, member, atom⟩ := first
      cases member
      simp [continues, atom] at stop
    | cons d read =>
      have go := inner (d :: read) (c :: rest) (by simp) (by simp) (by simp)
      -- What precedes the first value ends no atom that its own characters continue.
      have ended : lastAtom p = [] := by
        rcases nil_or_snoc p with rfl | ⟨earlier, e, rfl⟩
        · rfl
        have := edge earlier e (by simp)
        simp only [List.cons_append, continues, Bool.or_eq_false_iff] at this
        simp [lastAtom, this.1.1]
      simp only [List.cons_append, continues, lastAtom_append ended] at go stop
      rw [stop] at go
      cases go
  obtain ⟨p, v, s, rfl, rfl, edge, first, inner, stop, -⟩ := left
  obtain ⟨q, w, t, same, rfl, edge', first', inner', stop', -⟩ := right
  simp only [sizes] at before after
  have starts : p = q := by
    have same' : p ++ (v ++ s) = q ++ (w ++ t) := by simpa [List.append_assoc] using same
    rcases List.append_eq_append_iff.mp same' with ⟨more, rfl, split⟩ | ⟨more, rfl, split⟩
    · rcases List.append_eq_append_iff.mp split with ⟨rest, rfl, -⟩ | ⟨rest, rfl, -⟩
      · simp only [sizes] at after
        omega
      · cases rest with
        | nil => simp at after
        | cons c rest => simp [inside same edge first inner edge' rfl rfl (by simp)]
    · rcases List.append_eq_append_iff.mp split with ⟨rest, rfl, -⟩ | ⟨rest, rfl, -⟩
      · simp only [sizes] at before
        omega
      · cases rest with
        | nil => simp at before
        | cons c rest => simp [inside same.symm edge' first' inner' edge rfl rfl (by simp)]
  subst starts
  have same : v ++ s = w ++ t := by simpa [List.append_assoc] using same
  have nonempty : ∀ {v : List Char}, (∃ c ∈ v.head?, atomChar c = true) → v ≠ [] := by
    rintro _ ⟨_, member, _⟩ rfl
    cases member
  rcases List.append_eq_append_iff.mp same with ⟨more, rfl, rfl⟩ | ⟨more, rfl, rfl⟩
  · cases more with
    | nil => simp
    | cons c more => rw [inner' v (c :: more) rfl (nonempty first) (by simp)] at stop; cases stop
  · cases more with
    | nil => simp
    | cons c more => rw [inner w (c :: more) rfl (nonempty first') (by simp)] at stop'; cases stop'

private theorem continues_atom {value rest : List Char} {c : Char} (h : atomChar c = true) :
    continues value (c :: rest) = true := by simp [continues, h]

/-- A run of atom characters up to where they end is a bare token, unless it is a date that a space
and a time follow. -/
private theorem atom_run {c : Char} {cs : List Char} (first : atomChar c = true)
    (alone : ∀ time, cs.dropWhile atomChar = ' ' :: time →
      (dateShape (c :: cs.takeWhile atomChar) && timeStart time) = false) :
    Atom (c :: cs.takeWhile atomChar) (cs.dropWhile atomChar) := by
  have run : ∀ d ∈ c :: cs.takeWhile atomChar, atomChar d = true := by
    intro d member
    rcases List.mem_cons.mp member with rfl | member
    · exact first
    · exact mem_run member
  refine ⟨⟨c, rfl, first⟩, ?_, ?_⟩
  · intro read more split _ nonempty
    cases more with
    | nil => cases nonempty rfl
    | cons d more => exact continues_atom (run d (by rw [split]; simp))
  · intro more
    have head := dropWhile_head (p := atomChar) (cs := cs)
    cases rest : cs.dropWhile atomChar with
    | nil => rw [rest] at more; cases more
    | cons d time =>
      rw [rest] at more head
      have head := head d rfl
      simp only [continues, head, Bool.false_or, Bool.or_eq_true, beq_iff_eq, Bool.and_eq_true] at more
      rcases more with rfl | ⟨⟨rfl, date⟩, time'⟩
      · rfl
      · rw [lastAtom_run run] at date
        simpa [date, time'] using alone time rest

/-- A date, a space and the atom characters of a time are one bare token. -/
private theorem atom_dateTime {date time : List Char} (shape : dateShape date = true)
    (run : ∀ d ∈ date, atomChar d = true) (nonempty : date ≠ []) (start : timeStart time = true) :
    Atom (date ++ ' ' :: time.takeWhile atomChar) (time.dropWhile atomChar) := by
  obtain ⟨h1, h2, more, rfl⟩ : ∃ h1 h2 more, time = h1 :: h2 :: ':' :: more := by
    unfold timeStart at start
    split at start
    · exact ⟨_, _, _, rfl⟩
    · cases start
  have digit : ∀ {d : Char}, d.isDigit = true → atomChar d = true := by
    intro d h
    have small : d.val.toNat ≤ 57 ∧ 48 ≤ d.val.toNat := by
      simp only [Char.isDigit, Bool.and_eq_true, decide_eq_true_eq] at h
      exact ⟨h.2, h.1⟩
    have far : ∀ {e : Char}, e.val.toNat < 48 ∨ 57 < e.val.toNat → d ≠ e := by rintro e h rfl; omega
    simp [atomChar, punctuation, Char.isWhitespace, far (e := ' ') (by decide), far (e := '\t') (by decide),
      far (e := '\r') (by decide), far (e := '\n') (by decide), far (e := '[') (by decide),
      far (e := ']') (by decide), far (e := '{') (by decide), far (e := '}') (by decide),
      far (e := '.') (by decide), far (e := ',') (by decide), far (e := '=') (by decide),
      far (e := '#') (by decide), far (e := '"') (by decide), far (e := '\'') (by decide)]
  simp only [timeStart, Bool.and_eq_true] at start
  have one := digit start.1
  have two := digit start.2
  have within : ∀ {d : Char}, d ∈ (h1 :: h2 :: ':' :: more).takeWhile atomChar → atomChar d = true := mem_run
  have whole := List.takeWhile_append_dropWhile (p := atomChar) (l := h1 :: h2 :: ':' :: more)
  have head := dropWhile_head (p := atomChar) (cs := h1 :: h2 :: ':' :: more)
  have undated : dateShape ((h1 :: h2 :: ':' :: more).takeWhile atomChar) = false := by
    simp only [List.takeWhile_cons, one, two, show atomChar ':' = true by decide, ite_true]
    unfold dateShape
    split
    · rename_i same
      simp only [List.cons.injEq] at same
      obtain ⟨-, -, rfl, -⟩ := same
      simp [show (':' : Char).isDigit = false by decide]
    · rfl
  generalize (h1 :: h2 :: ':' :: more).takeWhile atomChar = clock at *
  generalize (h1 :: h2 :: ':' :: more).dropWhile atomChar = rest at *
  have space : continues date (' ' :: clock ++ rest) = true := by
    rw [List.cons_append, whole]
    simp [continues, lastAtom_run run, shape, timeStart, start.1, start.2]
  refine ⟨?_, ?_, ?_⟩
  · cases date with
    | nil => cases nonempty rfl
    | cons d date => exact ⟨d, rfl, run d (by simp)⟩
  · intro read tail split _ left
    rcases List.append_eq_append_iff.mp split with ⟨middle, rfl, same⟩ | ⟨middle, rfl, rfl⟩
    · cases middle with
      | nil =>
        simp only [List.nil_append] at same
        subst same
        simpa using space
      | cons d middle =>
        simp only [List.cons_append, List.cons.injEq] at same
        obtain ⟨rfl, rfl⟩ := same
        cases tail with
        | nil => cases left rfl
        | cons d tail => exact continues_atom (within (by simp))
    · cases middle with
      | nil => simpa using space
      | cons d middle => exact continues_atom (run d (by simp))
  · intro continued
    cases rest with
    | nil => cases continued
    | cons d rest =>
      have head := head d rfl
      have last : lastAtom (date ++ ' ' :: clock) = clock := by
        rw [show date ++ ' ' :: clock = (date ++ [' ']) ++ clock by simp, lastAtom_append]
        · exact lastAtom_run fun _ => within
        · simp [lastAtom, show atomChar ' ' = false by decide]
      simp only [continues, head, last, undated, Bool.false_or, Bool.and_false, Bool.false_and, Bool.or_false,
        beq_iff_eq] at continued
      rw [continued]
      rfl

private theorem Advances.pair {a b : Char} {cs : List Char} (h : (cs.take 2 == [a, b]) = true)
    (one : a.utf8Size = 1) (two : b.utf8Size = 1) (pos : Nat) : Advances pos cs (pos + 2) (cs.drop 2) := by
  match cs, h with
  | [], h | [_], h => simp at h
  | x :: y :: more, h =>
    simp only [List.take_succ_cons, List.take_zero, beq_iff_eq, List.cons.injEq, and_true] at h
    obtain ⟨rfl, rfl⟩ := h
    exact ⟨[x, y], rfl, by simp [one, two]⟩

private theorem lex_lexed : ∀ {fuel pos : Nat} {cs : List Char} {acc : List Token}, cs.length < fuel →
    ∃ tokens, lex fuel pos cs acc = acc.reverse ++ tokens ∧ Lexed pos cs tokens
  | 0, _, _, _, h => by cases h
  | fuel + 1, pos, [], acc, _ => ⟨[], by simp [lex], .done pos⟩
  | fuel + 1, pos, c :: cs, acc, h => by
    have short : cs.length < fuel := by simpa using h
    have skip : ∀ {stop rest}, atomChar c = false → c ≠ '.' → Moves pos (c :: cs) stop rest →
        ∃ tokens, lex fuel stop rest acc = acc.reverse ++ tokens ∧ Lexed pos (c :: cs) tokens := by
      intro stop rest atom dot moved
      obtain ⟨tokens, same, lexed⟩ := lex_lexed (pos := stop) (acc := acc) (Nat.lt_of_lt_of_le moved.length (Nat.le_of_lt_succ h))
      exact ⟨tokens, same, .skip atom dot moved lexed⟩
    have other : ∀ {stop rest} {tok : Token}, atomChar c = false → c ≠ '.' →
        (∀ text, tok.kind ≠ .bare text) → tok.kind ≠ .mark '.' → Moves pos (c :: cs) stop rest →
        ∃ tokens, lex fuel stop rest (tok :: acc) = acc.reverse ++ tokens ∧ Lexed pos (c :: cs) tokens := by
      intro stop rest tok atom dot bare mark moved
      obtain ⟨tokens, same, lexed⟩ :=
        lex_lexed (pos := stop) (acc := tok :: acc) (Nat.lt_of_lt_of_le moved.length (Nat.le_of_lt_succ h))
      exact ⟨tok :: tokens, by simpa using same, .other atom dot bare mark moved lexed⟩
    have stuck : ∀ {tok : Token}, atomChar c = false → c ≠ '.' → (∀ text, tok.kind ≠ .bare text) →
        tok.kind ≠ .mark '.' →
        ∃ tokens, (tok :: acc).reverse = acc.reverse ++ tokens ∧ Lexed pos (c :: cs) tokens :=
      fun atom dot bare mark => ⟨[_], by simp, .stuck atom dot bare mark⟩
    unfold lex
    dsimp only
    split
    · rename_i blank
      simp only [Bool.or_eq_true, beq_iff_eq] at blank
      rcases blank with rfl | rfl
      · obtain ⟨tokens, same, lexed⟩ := lex_lexed (pos := pos + 1) (acc := acc) short
        exact ⟨tokens, same, .blank lexed⟩
      · exact skip (by decide) (by decide) (.one (by decide) _ _)
    split
    · rename_i line
      obtain rfl := eq_of_beq line
      exact other (by decide) (by decide) (by simp) (by simp) (.one (by decide) _ _)
    split
    · rename_i line
      simp only [Bool.and_eq_true, beq_iff_eq] at line
      obtain ⟨rfl, line⟩ := line
      obtain ⟨more, rfl⟩ : ∃ more, cs = '\n' :: more := by
        cases cs with
        | nil => cases line
        | cons a more => exact ⟨more, by simpa using line⟩
      exact other (by decide) (by decide) (by simp) (by simp)
        ⟨['\r', '\n'], rfl, rfl, by simp, .inl (by simp; decide)⟩
    split
    · rename_i line
      obtain rfl := eq_of_beq line
      split
      · exact stuck (by decide) (by decide) (by simp) (by simp)
      · rename_i read
        obtain ⟨body, rfl, rfl⟩ := comment_advances read
        exact skip (by decide) (by decide)
          ⟨'#' :: body, rfl, by simp [Nat.add_assoc], by simp, .inr (comment_head read)⟩
    split
    · rename_i quote
      have narrow : c.utf8Size = 1 ∧ Cut c := by
        simp only [Bool.or_eq_true, beq_iff_eq] at quote
        rcases quote with rfl | rfl <;> decide
      split
      · exact stuck narrow.2.1 narrow.2.2.1 (by simp) (by simp)
      · rename_i read
        refine other narrow.2.1 narrow.2.2.1 (by simp) (by simp) ?_
        refine Ends.moves (Advances.ends (.cons ?_) (quoted_ends narrow.1 read)) narrow.2
        have opened : Advances (pos + c.utf8Size) cs
            (if (cs.take 2 == [c, c]) = true then (pos + c.utf8Size + 2, cs.drop 2) else (pos + c.utf8Size, cs)).1
            (if (cs.take 2 == [c, c]) = true then (pos + c.utf8Size + 2, cs.drop 2) else (pos + c.utf8Size, cs)).2 := by
          split
          · exact .pair ‹_› narrow.1 narrow.1 _
          · exact .refl _ _
        refine opened.trans ?_
        generalize (if (cs.take 2 == [c, c]) = true then (pos + c.utf8Size + 2, cs.drop 2)
          else (pos + c.utf8Size, cs)) = body
        split
        · rename_i line
          obtain ⟨start, body⟩ := body
          obtain ⟨more, rfl⟩ : ∃ more, body = '\n' :: more := by
            cases body with
            | nil => simp at line
            | cons a more => exact ⟨more, by simp_all⟩
          exact .char _ '\n' more
        · split
          · rename_i line
            exact .pair (Bool.and_eq_true_iff.mp line).2 rfl rfl _
          · exact .refl _ _
    split
    · rename_i blank _ _ _ _ mark
      by_cases dot : c = '.'
      · subst dot
        obtain ⟨tokens, same, lexed⟩ := lex_lexed (pos := pos + 1)
          (acc := ⟨.mark '.', ⟨pos, pos + 1⟩⟩ :: acc) short
        exact ⟨_ :: tokens, by simpa [show ('.' : Char).utf8Size = 1 from rfl] using same, .dot lexed⟩
      · exact other (by simp [atomChar, mark]) dot (by simp) (by simpa using dot)
          (.one ⟨by simp [atomChar, mark], dot, by simp_all⟩ _ _)
    have solid : ∀ {d : Char}, punctuation d = false → d ≠ '.' := by rintro _ h rfl; cases h
    split
    · rename_i mark white
      exact stuck (by simp [atomChar, white]) (solid (by simpa using mark)) (by simp) (by simp)
    rename_i blank _ _ hash quote mark white
    have first : atomChar c = true := by
      simp only [Bool.or_eq_true, beq_iff_eq, not_or] at quote
      simp only [beq_iff_eq] at hash
      simp [atomChar, mark, white, hash, quote]
    have bare : ∀ {atom rest : List Char}, c :: cs = atom ++ rest → atom ≠ [] → Atom atom rest →
        ∃ tokens, lex fuel (pos + bytes atom) rest
            (⟨.bare (String.ofList atom), ⟨pos, pos + bytes atom⟩⟩ :: acc) = acc.reverse ++ tokens ∧
          Lexed pos (c :: cs) tokens := by
      intro atom rest split nonempty single
      have shorter : rest.length < fuel := by
        have := congrArg List.length split
        have := List.length_pos_iff.mpr nonempty
        simp at *
        omega
      obtain ⟨tokens, same, lexed⟩ := lex_lexed (pos := pos + bytes atom)
        (acc := ⟨.bare (String.ofList atom), ⟨pos, pos + bytes atom⟩⟩ :: acc) shorter
      rw [split]
      exact ⟨_ :: tokens, by simpa using same, .bare single lexed⟩
    have split' := List.takeWhile_append_dropWhile (p := atomChar) (l := cs)
    simp only [drop_run]
    have alone : (∀ time, cs.dropWhile atomChar = ' ' :: time →
        (dateShape (c :: cs.takeWhile atomChar) && timeStart time) = false) → _ := fun date =>
      bare (atom := c :: cs.takeWhile atomChar) (rest := cs.dropWhile atomChar) (by rw [List.cons_append, split'])
        (by simp) (atom_run first date)
    split
    · rename_i h1 h2 time space
      split
      · rename_i date
        simp only [Bool.and_eq_true] at date
        have single := atom_dateTime (date := c :: cs.takeWhile atomChar) (time := h1 :: h2 :: ':' :: time)
          date.1.1 (by
            intro d member
            rcases List.mem_cons.mp member with rfl | member
            · exact first
            · exact mem_run member) (by simp) (by simp [timeStart, date.1.2, date.2])
        exact bare (by
          dsimp only
          rw [← List.cons_append, List.append_assoc, List.cons_append, List.cons_append, List.takeWhile_append_dropWhile, ← space,
            split']) (by simp) single
      · rename_i date
        refine alone fun time' same => ?_
        rw [space] at same
        obtain rfl := (List.cons.inj same).2
        simpa [timeStart, and_assoc] using date
    · rename_i other'
      refine alone fun time same => ?_
      rw [Bool.and_eq_false_iff]
      refine .inr (Bool.eq_false_iff.mpr fun start => ?_)
      unfold timeStart at start
      split at start
      · exact other' _ _ _ same
      · cases start

/-- A token after which a value can start: no bare token and no `.`. -/
private def Opens (tok : Token) : Prop := (∀ text, tok.kind ≠ .bare text) ∧ tok.kind ≠ .mark '.'

private theorem Opens.mark {tok : Token} {c : Char} (kind : tok.kind = .mark c) (dot : c ≠ '.') : Opens tok :=
  ⟨fun _ h => (by rw [kind] at h; cases h), fun h => (by rw [kind] at h; cases h; exact dot rfl)⟩

/-- Every token list the parser reaches is the end of the lexer's: a step that succeeds leaves such an
end, and one that refuses a bare value refuses a bare token of one, which follows a token that opens a
value, joined with what adjoins it. -/
private def BadAt (tokens : List Token) (span : ByteSpan) : Prop :=
  ∃ opener atom sp rest, (opener :: ⟨.bare atom, sp⟩ :: rest) <:+ tokens ∧ Opens opener ∧ scalar? (joined sp.stop atom rest).1 = none ∧
    span = ⟨sp.start, (joined sp.stop atom rest).2.1⟩

private theorem tail_suffix {tok : Token} {rest tokens : List Token} (h : tokens = tok :: rest) : rest <:+ tokens :=
  h ▸ List.suffix_cons _ _

private theorem BadAt.of_suffix {small large : List Token} {span : ByteSpan} (h : BadAt small span)
    (suffix : small <:+ large) : BadAt large span := by
  obtain ⟨opener, atom, sp, rest, within, bad⟩ := h
  exact ⟨opener, atom, sp, rest, within.trans suffix, bad⟩

private theorem joined_suffix : ∀ (ts : List Token) (stop : Nat) (text : String),
    (joined stop text ts).2.2.val <:+ ts
  | [], _, _ => List.suffix_rfl
  | tok :: rest, stop, text => by
    unfold joined
    dsimp only
    split
    · exact (joined_suffix rest _ _).trans (List.suffix_cons _ _)
    · exact List.suffix_rfl

private theorem skipLines_suffix (ts : List Token) : (skipLines ts).val <:+ ts := List.dropWhile_suffix _

/-- Skipping newlines after a token that opens a value leaves one before what follows. -/
private theorem skipLines_opens {opener : Token} (opens : Opens opener) (ts : List Token) :
    ∃ last, Opens last ∧ (last :: (skipLines ts).val) <:+ opener :: ts := by
  induction ts generalizing opener with
  | nil => exact ⟨opener, opens, List.suffix_rfl⟩
  | cons tok ts ih =>
    by_cases line : tok.kind = .mark '\n'
    · obtain ⟨last, opens, within⟩ := ih (.mark line (by decide))
      refine ⟨last, opens, ?_⟩
      have same : (skipLines (tok :: ts)).val = (skipLines ts).val := by simp [skipLines, line]
      rw [same]
      exact within.trans (List.suffix_cons _ _)
    · have same : (skipLines (tok :: ts)).val = tok :: ts := by simp [skipLines]
      exact ⟨opener, opens, by rw [same]; exact List.suffix_rfl⟩

private theorem key_refusal {tok : Token} {span : ByteSpan} (h : key tok = .error (.badValue span)) : False := by
  unfold key at h
  split at h
  · rename_i contents _
    cases contents <;> cases h
  · cases h
  · split at h <;> cases h
  · cases h

/-- What a step over `tokens` leaves ends them, and the bare value it refuses is in them. -/
private def Located {α : Type} (tokens : List Token) (rest : α → List Token) (x : Except Error α) : Prop :=
  (∀ {a}, x = .ok a → rest a <:+ tokens) ∧ (∀ {span}, x = .error (.badValue span) → BadAt tokens span)

private theorem Located.bind {α β : Type} {tokens : List Token} {rest : α → List Token}
    {rest' : β → List Token} {x : Except Error α} {f : α → Except Error β} (first : Located tokens rest x)
    (next : ∀ a, rest a <:+ tokens → Located (rest a) rest' (f a)) : Located tokens rest' (x >>= f) := by
  cases x with
  | error e => exact ⟨fun h => by (cases h), fun h => first.2 (by cases h; rfl)⟩
  | ok a =>
    have within := first.1 rfl
    exact ⟨fun h => ((next a within).1 h).trans within, fun h => ((next a within).2 h).of_suffix within⟩

private theorem Located.mono {α : Type} {small large : List Token} {rest : α → List Token}
    {x : Except Error α} (h : Located small rest x) (within : small <:+ large) : Located large rest x :=
  ⟨fun same => (h.1 same).trans within, fun same => (h.2 same).of_suffix within⟩

private theorem Located.ok {α : Type} {tokens : List Token} {rest : α → List Token} {a : α}
    (within : rest a <:+ tokens) : Located tokens rest (.ok a) :=
  ⟨fun h => by cases h; exact within, fun h => by cases h⟩

private theorem Located.error {α : Type} {tokens : List Token} {rest : α → List Token} {e : Error}
    (other : ∀ span, e ≠ .badValue span) : Located tokens rest (.error e) :=
  ⟨fun h => by (cases h), fun h => by cases h; exact absurd rfl (other _)⟩

/-- A refusing guard, then the rest. -/
private theorem Located.guard {α : Type} {tokens : List Token} {rest : α → List Token} {c : Prop} [Decidable c]
    {e : Error} {x : Except Error α} (other : ∀ span, e ≠ .badValue span) (h : Located tokens rest x) :
    Located tokens rest (if c then (do throw e; x) else x) := by
  split
  · exact .error other
  · exact h

private theorem Located.unless {α : Type} {tokens : List Token} {rest : α → List Token} {c : Prop} [Decidable c]
    {e : Error} {x : Except Error α} (other : ∀ span, e ≠ .badValue span) (h : Located tokens rest x) :
    Located tokens rest (if c then x else (do throw e; x)) := by
  split
  · exact h
  · exact .error other

private theorem path_located (eof : ByteSpan) (budget : Nat) (ts : List Token) :
    Located ts (·.2.val) (path eof budget ts) := by
  have segment : ∀ {tok : Token} {ts : List Token} {f : String → Except Error (List String × Remainder ts.length)},
      (∀ name, Located ts (·.2.val) (f name)) → Located ts (·.2.val) (key tok >>= f) := by
    intro tok ts f next
    cases found : key tok with
    | error e => exact .error fun span same => key_refusal (same ▸ found)
    | ok name => exact next name
  fun_induction path eof budget ts with
  | case1 => exact .error (by simp)
  | case2 tok _ =>
    refine .error fun span same => ?_
    unfold pathLimitError at same
    split at same
    · cases same
    · dsimp only at same
      split at same <;> cases same
    · cases same
  | case3 budget tok _ rest ih =>
    refine segment fun name => ?_
    refine Located.mono (Located.bind ih fun r _ => ?_)
      ((List.suffix_cons _ _).trans (List.suffix_cons _ _))
    exact .ok List.suffix_rfl
  | case4 budget tok rest => exact segment fun name => .ok (List.suffix_cons _ _)

private theorem consumeMark_located (eof : ByteSpan) (mark : Char) (ts : List Token) :
    Located ts (·.val) (consumeMark eof mark ts) := by
  unfold consumeMark
  split
  · split
    · exact .ok (List.suffix_cons _ _)
    · exact .error (by simp)
  · exact .error (by simp)

/-- A consumed `mark` precedes what the next step reads. -/
private theorem Located.after_mark {β : Type} {eof : ByteSpan} {mark : Char} {ts : List Token}
    {rest' : β → List Token} {f : { rest : List Token // rest.length < ts.length } → Except Error β} (dot : mark ≠ '.')
    (next : ∀ opener r, Opens opener → Located (opener :: r.val) rest' (f r)) :
    Located ts rest' (consumeMark eof mark ts >>= f) := by
  cases found : consumeMark eof mark ts with
  | error e =>
    exact ⟨fun h => by (cases h), fun h => (consumeMark_located eof mark ts).2 (by cases h; exact found)⟩
  | ok r =>
    unfold consumeMark at found
    split at found
    · split at found
      · rename_i same
        cases found
        exact next _ _ (.mark (congrArg _ (eq_of_beq same)) dot)
      · cases found
    · cases found

private theorem value_located (eof : ByteSpan) : ∀ fuel : Nat,
    (∀ {before} budget tokens fueled, Opens before → Located (before :: tokens) (·.2.2.val) (value eof fuel budget tokens fueled)) ∧
    (∀ {outer around bound before} opener budget tokens within fueled, Opens before →
      Located (before :: tokens) (fun r : Remainder bound => r.val)
        (value.array eof outer around fuel opener budget tokens within fueled)) ∧
    (∀ {outer around bound} opener budget seen entries tokens within fueled,
      Located tokens (fun r : List Entry × Remainder bound => r.2.val)
        (value.inlineTable eof outer around fuel opener budget seen entries tokens within fueled)) := by
  intro fuel
  induction fuel with
  | zero => exact ⟨fun _ _ h => absurd h (Nat.not_lt_zero _),
      fun _ _ _ _ h => absurd h (Nat.not_lt_zero _), fun _ _ _ _ _ _ h => absurd h (Nat.not_lt_zero _)⟩
  | succ fuel ih =>
    obtain ⟨value_ih, array_ih, table_ih⟩ := ih
    refine ⟨?_, ?_, ?_⟩
    · intro before budget tokens fueled opens
      unfold value
      dsimp only
      split
      · rename_i contents _ _ _ _ _
        cases contents with
        | error e => exact .error (by simp)
        | ok text => exact .ok ((List.suffix_cons _ _).trans (List.suffix_cons _ _))
      · rename_i atom sp rest _ _ _
        split
        · exact .ok ((joined_suffix _ _ _).trans ((List.suffix_cons _ _).trans (List.suffix_cons _ _)))
        · rename_i bad
          exact ⟨fun h => by (cases h), fun h => by
            cases h; exact ⟨before, atom, sp, rest, List.suffix_rfl, opens, bad, rfl⟩⟩
      · rename_i sp rest _ _ _
        obtain ⟨last, opens, within⟩ := skipLines_opens (opener := ⟨.mark '[', sp⟩) (.mark rfl (by decide)) rest
        refine Located.mono (Located.bind (array_ih _ _ _ _ _ opens) fun _ _ => ?_)
          (within.trans (List.suffix_cons _ _))
        exact .ok List.suffix_rfl
      · refine Located.mono (Located.bind (table_ih _ _ _ _ _ _ _) fun _ _ => ?_)
          ((List.suffix_cons _ _).trans (List.suffix_cons _ _))
        exact .ok List.suffix_rfl
      · exact .error (by simp)
    · intro outer around bound before opener budget tokens within fueled opens
      unfold value.array
      dsimp only
      split
      · exact .error (by simp)
      · exact .ok ((List.suffix_cons _ _).trans (List.suffix_cons _ _))
      · refine Located.bind (value_ih _ _ _ opens) fun r _ => ?_
        refine Located.mono ?_ (skipLines_suffix _)
        split
        · rename_i same
          exact Located.mono (.ok List.suffix_rfl) (tail_suffix same)
        · rename_i sp rest same
          obtain ⟨last, opens, within⟩ := skipLines_opens (opener := ⟨.mark ',', sp⟩) (.mark rfl (by decide)) rest
          exact (array_ih _ _ _ _ _ opens).mono (same ▸ within)
        · exact .error (by simp)
    · intro outer around bound opener budget seen entries tokens within fueled
      unfold value.inlineTable
      dsimp only
      split
      · exact .error (by simp)
      · exact .ok (List.suffix_cons _ _)
      · refine Located.bind (path_located _ _ _) fun r _ => ?_
        refine Located.after_mark (by decide) fun opener r opens => ?_
        refine .guard (by simp) ?_
        refine Located.bind (value_ih _ _ _ opens) fun r _ => ?_
        split
        · rename_i same
          exact Located.mono (.ok List.suffix_rfl) (tail_suffix same)
        · rename_i same
          exact (table_ih _ _ _ _ _ _ _).mono (tail_suffix same)
        · exact .error (by simp)

private theorem document_bad {eof : ByteSpan} {limit fuel : Nat} {header : List String} {defs : Definitions}
    {doc : Document} {tokens : List Token} {fueled : tokens.length < fuel} :
    Located tokens (fun _ => []) (document eof limit fuel header defs doc tokens fueled) := by
  induction fuel generalizing header defs doc tokens with
  | zero => exact absurd fueled (Nat.not_lt_zero _)
  | succ fuel ih =>
    unfold document
    dsimp only
    split
    · exact .ok (List.nil_suffix)
    · exact ih.mono (List.suffix_cons _ _)
    · refine Located.mono ?_ ((List.suffix_cons _ _).trans (List.suffix_cons _ _))
      refine .unless (by simp) ?_
      refine Located.bind (path_located _ _ _) fun r _ => ?_
      refine Located.bind (consumeMark_located _ _ _) fun r _ => ?_
      refine .unless (by simp) ?_
      refine Located.bind (consumeMark_located _ _ _) fun r _ => ?_
      refine .guard (by simp) ?_
      exact .unless (by simp) ih
    · refine Located.mono ?_ (List.suffix_cons _ _)
      refine Located.bind (path_located _ _ _) fun r _ => ?_
      refine Located.bind (consumeMark_located _ _ _) fun r _ => ?_
      refine .guard (by simp) ?_
      exact .unless (by simp) ih
    · refine Located.bind (path_located _ _ _) fun r _ => ?_
      refine Located.after_mark (by decide) fun opener r opens => ?_
      refine .guard (by simp) ?_
      refine Located.bind ((value_located _ _).1 _ _ _ opens) fun r _ => ?_
      exact .unless (by simp) ih

/-- A value read from `value` as far as `rest`: it starts with an atom character, continues at every
later one, and where it ends in an atom, only a `.` may continue it. -/
private def Partial (value rest : List Char) : Prop :=
  (∃ c ∈ value.head?, atomChar c = true) ∧
  (∀ read more, value = read ++ more → read ≠ [] → more ≠ [] → continues read (more ++ rest) = true) ∧
  (lastAtom value = [] ∨ (continues value rest = true → rest.head? = some '.'))

private theorem Partial.dot {value rest : List Char} (h : Partial value ('.' :: rest)) :
    Partial (value ++ ['.']) rest := by
  obtain ⟨⟨c, first, atom⟩, inner, -⟩ := h
  refine ⟨⟨c, by cases value <;> simp_all, atom⟩, ?_, .inl (by simp [lastAtom, show atomChar '.' = false by decide])⟩
  intro read more split nonempty left
  rcases List.append_eq_append_iff.mp split with ⟨middle, rfl, same⟩ | ⟨middle, rfl, rfl⟩
  · cases middle with
    | nil => simp only [List.nil_append] at same; subst same; simp [continues]
    | cons d middle =>
      simp only [List.cons_append, List.cons.injEq, List.nil_eq, List.append_eq_nil_iff] at same
      exact absurd same.2.2 left
  · cases middle with
    | nil => simp [continues]
    | cons d middle => simpa using inner read (d :: middle) rfl nonempty (by simp)

private theorem Partial.atom {value atom rest : List Char} (h : Partial value (atom ++ rest))
    (single : Atom atom rest) : Partial (value ++ atom) rest := by
  obtain ⟨⟨c, first, start⟩, inner, last⟩ := h
  obtain ⟨⟨d, first', start'⟩, inner', last'⟩ := single
  obtain ⟨more, rfl⟩ : ∃ more, atom = d :: more := by
    cases atom with
    | nil => cases first'
    | cons e more => cases first'; exact ⟨more, rfl⟩
  have ended : lastAtom value = [] := last.resolve_right fun dot => by
    have := dot (continues_atom start')
    cases this
    cases start'
  have same : ∀ {run rest}, continues (value ++ run) rest = continues run rest := by
    intro run rest
    cases rest with
    | nil => rfl
    | cons => simp only [continues, lastAtom_append ended]
  refine ⟨⟨c, by cases value <;> simp_all, start⟩, ?_, .inr (by rw [same]; exact last')⟩
  intro read tail split nonempty left
  rcases List.append_eq_append_iff.mp split with ⟨middle, rfl, rest⟩ | ⟨middle, rfl, rfl⟩
  · rw [same]
    cases middle with
    | nil => simp only [List.nil_append] at rest; subst rest; exact continues_atom start'
    | cons e middle => exact inner' _ tail rest (by simp) left
  · cases middle with
    | nil => exact continues_atom start'
    | cons e middle => simpa using inner read (e :: middle) rfl nonempty (by simp)

/-- A bare token or a `.` that does not start where its characters do starts later. -/
private theorem Lexed.start {pos : Nat} {cs : List Char} {tok : Token} {tokens : List Token}
    (h : Lexed pos cs (tok :: tokens)) (joins : (∃ text, tok.kind = .bare text) ∨ tok.kind = .mark '.') :
    pos ≤ tok.span.start := by
  generalize same : tok :: tokens = all at h
  induction h with
  | done => cases same
  | stuck _ _ bare mark =>
    cases same
    rcases joins with ⟨text, kind⟩ | kind
    · exact absurd kind (bare text)
    · exact absurd kind mark
  | blank _ ih =>
    have := ih same
    omega
  | skip _ _ moved _ ih =>
    obtain ⟨_, _, rfl, -, -⟩ := moved
    have := ih same
    omega
  | other _ _ bare mark =>
    cases same
    rcases joins with ⟨text, kind⟩ | kind
    · exact absurd kind (bare text)
    · exact absurd kind mark
  | dot => cases same; exact Nat.le_refl _
  | bare => cases same; exact Nat.le_refl _

private theorem Partial.stop {value rest : List Char} {c : Char} (h : Partial value (c :: rest))
    (atom : atomChar c = false) (dot : c ≠ '.') : continues value (c :: rest) = false := by
  rcases h.2.2 with ended | last
  · simp [continues, atom, dot, ended, dateShape]
  · exact Bool.eq_false_iff.mpr fun more => dot (Option.some.inj (last more))

private theorem joined_stop {tok : Token} {tokens : List Token} {stop : Nat} {text : String}
    (apart : (∃ text, tok.kind = .bare text) ∨ tok.kind = .mark '.' → tok.span.start ≠ stop) :
    (joined stop text (tok :: tokens)).1 = text ∧ (joined stop text (tok :: tokens)).2.1 = stop := by
  have none : (if tok.span.start != stop then none else match tok.kind with
      | .mark '.' => some "."
      | .bare more => some more
      | _ => none : Option String) = none := by
    split
    · rfl
    · rename_i same
      split
      · exact absurd (by simpa using same) (apart (.inr ‹_›))
      · exact absurd (by simpa using same) (apart (.inl ⟨_, ‹_›⟩))
      · rfl
  unfold joined
  dsimp only
  split
  · rename_i next
    exact absurd (none.symm.trans next) (by simp)
  · exact ⟨rfl, rfl⟩

/-- Joining what adjoins a bare token reads the value to where nothing continues it. -/
private theorem joined_whole {pos : Nat} {rest : List Char} {tokens : List Token}
    (lexed : Lexed pos rest tokens) : ∀ {value : List Char}, Partial value rest →
    ∃ more after, rest = more ++ after ∧ (joined pos (String.ofList value) tokens).1 = String.ofList (value ++ more) ∧
      (joined pos (String.ofList value) tokens).2.1 = pos + bytes more ∧ Partial (value ++ more) after ∧
      continues (value ++ more) after = false := by
  have halt : ∀ {pos : Nat} {c : Char} {cs : List Char} {tokens : List Token} {value : List Char},
      atomChar c = false → c ≠ '.' → Partial value (c :: cs) →
      (∀ tok ∈ tokens.head?, (∃ text, tok.kind = .bare text) ∨ tok.kind = .mark '.' → tok.span.start ≠ pos) →
      ∃ more after, c :: cs = more ++ after ∧
        (joined pos (String.ofList value) tokens).1 = String.ofList (value ++ more) ∧
        (joined pos (String.ofList value) tokens).2.1 = pos + bytes more ∧ Partial (value ++ more) after ∧
        continues (value ++ more) after = false := by
    intro pos c cs tokens value atom dot read apart
    refine ⟨[], c :: cs, rfl, ?_, ?_, by simpa using read, by simpa using read.stop atom dot⟩
    · cases tokens with
      | nil => simp [joined]
      | cons tok tokens => simpa using (joined_stop (apart tok rfl)).1
    · cases tokens with
      | nil => rfl
      | cons tok tokens => exact (joined_stop (apart tok rfl)).2
  induction lexed with
  | done pos => exact fun read => ⟨[], [], rfl, by simp [joined], rfl, by simpa using read, rfl⟩
  | stuck atom dot bare mark =>
    intro value read
    refine halt atom dot read ?_
    intro tok first
    cases first
    rintro (⟨text, kind⟩ | kind)
    · exact absurd kind (bare text)
    · exact absurd kind mark
  | other atom dot bare mark =>
    intro value read
    refine halt atom dot read ?_
    intro tok first
    cases first
    rintro (⟨text, kind⟩ | kind)
    · exact absurd kind (bare text)
    · exact absurd kind mark
  | @blank _ _ tokens later =>
    intro value read
    refine halt (by decide) (by decide) read ?_
    intro tok first joins
    cases tokens with
    | nil => cases first
    | cons _ tokens =>
      cases first
      have := later.start joins
      omega
  | @skip _ _ c _ _ tokens atom dot moved later =>
    intro value read
    refine halt atom dot read ?_
    intro tok first joins
    cases tokens with
    | nil => cases first
    | cons _ tokens =>
      cases first
      obtain ⟨read', _, rfl, nonempty, -⟩ := moved
      have := later.start joins
      have : 0 < bytes read' := by
        cases read' with
        | nil => cases nonempty rfl
        | cons d _ => have := d.utf8Size_pos; simp; omega
      omega
  | @dot pos cs tokens later ih =>
    intro value read
    obtain ⟨more, after, rfl, text, stop, whole⟩ := ih read.dot
    refine ⟨'.' :: more, after, rfl, ?_, ?_, by simpa using whole⟩
    · simpa [joined, String.ofList_append] using text
    · simpa [joined, String.ofList_append, show ('.' : Char).utf8Size = 1 from rfl, Nat.add_assoc] using stop
  | @bare pos atom rest tokens single later ih =>
    intro value read
    obtain ⟨more, after, rfl, text, stop, whole⟩ := ih (read.atom single)
    refine ⟨atom ++ more, after, by simp, ?_, ?_, by simpa using whole⟩
    · simpa [joined, String.ofList_append] using text
    · simpa [joined, String.ofList_append, Nat.add_assoc] using stop

/-- A bare value that started before the end of `before` does not continue past it. -/
private def Apart (before : List Char) : Prop :=
  ∀ read c, before = read ++ [c] → atomChar c = false ∧ c ≠ '.' ∧ (c = ' ' → lastAtom read = [])

private theorem Apart.cut {before read : List Char} (nonempty : read ≠ [])
    (last : ∀ c ∈ read.getLast?, Cut c) : Apart (before ++ read) := by
  intro earlier c same
  obtain ⟨read, d, rfl⟩ := (nil_or_snoc read).resolve_left nonempty
  rw [← List.append_assoc] at same
  cases (List.append_inj' same rfl).2
  have cut := last c (by simp)
  exact ⟨cut.1, cut.2.1, fun space => absurd space cut.2.2⟩

private theorem Apart.blank {before : List Char} (h : Apart before) : Apart (before ++ [' ']) := by
  intro read c same
  obtain ⟨rfl, last⟩ := List.append_inj' same rfl
  cases last
  refine ⟨by decide, by decide, fun _ => ?_⟩
  rcases nil_or_snoc before with rfl | ⟨read, c, rfl⟩
  · rfl
  · simp [lastAtom, (h read c (by simp)).1]

private theorem Apart.stops {before rest : List Char} (h : Apart before) :
    ∀ read c, before = read ++ [c] → continues read (c :: rest) = false := by
  intro read c same
  obtain ⟨atom, dot, space⟩ := h read c same
  by_cases blank : c = ' '
  · simp [continues, atom, dot, space blank, dateShape]
  · simp [continues, atom, dot, blank]

/-- The first token, if bare, starts a bare value when only blanks and comments precede it after a
character that ends one. -/
private theorem Lexed.first_bare {pos : Nat} {cs : List Char} {tokens : List Token} (lexed : Lexed pos cs tokens) :
    ∀ {before : List Char} {name : String} {span : ByteSpan} {rest : List Token}, pos = bytes before →
      (Apart before ∨ ∀ c ∈ cs.head?, Cut c) → tokens = ⟨.bare name, span⟩ :: rest →
      ∃ before' atom after, before ++ cs = before' ++ atom ++ after ∧ name = String.ofList atom ∧
        span = ⟨bytes before', bytes before' + bytes atom⟩ ∧ Apart before' ∧ Atom atom after ∧
        Lexed (bytes before' + bytes atom) after rest := by
  induction lexed with
  | done => intro _ _ _ _ _ _ same; cases same
  | stuck _ _ bare _ => intro _ name _ _ _ _ same; cases same; exact absurd rfl (bare name)
  | other _ _ bare _ _ _ _ => intro _ name _ _ _ _ same; cases same; exact absurd rfl (bare name)
  | dot => intro _ _ _ _ _ _ same; cases same
  | blank later ih =>
    intro before name span rest at_ edge same
    have apart := edge.resolve_right fun cut => (cut ' ' rfl).2.2 rfl
    simpa using ih (before := before ++ [' ']) (by rw [at_]; simp; rfl) (.inl apart.blank) same
  | skip _ _ moved later ih =>
    intro before name span rest at_ _ same
    obtain ⟨read, split, rfl, nonempty, cut⟩ := moved
    rw [split]
    simpa using ih (before := before ++ read) (by rw [at_]; simp) (cut.imp_left (Apart.cut nonempty)) same
  | @bare pos atom after tokens single later ih =>
    intro before name span rest at_ edge same
    cases same
    subst at_
    refine ⟨before, atom, after, by simp, rfl, rfl, edge.resolve_right fun cut => ?_, single, later⟩
    obtain ⟨c, first, start⟩ := single.1
    have := (cut c (by cases atom <;> simp_all)).1
    rw [start] at this
    cases this

/-- A bare token after a token that opens a value starts a bare value of `text`, and what follows is
read from where it stops. -/
private theorem Lexed.at_bare {pos : Nat} {cs : List Char} {tokens : List Token} (lexed : Lexed pos cs tokens) :
    ∀ {before : List Char} {opener : Token} {name : String} {span : ByteSpan} {rest : List Token},
      pos = bytes before → Opens opener → (opener :: ⟨.bare name, span⟩ :: rest) <:+ tokens →
      ∃ before' atom after, before ++ cs = before' ++ atom ++ after ∧ name = String.ofList atom ∧
        span = ⟨bytes before', bytes before' + bytes atom⟩ ∧ Apart before' ∧ Atom atom after ∧
        Lexed (bytes before' + bytes atom) after rest := by
  induction lexed with
  | done => intro _ _ _ _ _ _ _ member; cases List.suffix_nil.mp member
  | stuck => intro _ _ _ _ _ _ _ member; have := member.length_le; simp at this
  | blank later ih =>
    intro before opener name span rest at_ opens member
    simpa using ih (before := before ++ [' ']) (by rw [at_]; simp; rfl) opens member
  | skip _ _ moved later ih =>
    intro before opener name span rest at_ opens member
    obtain ⟨read, split, rfl, -⟩ := moved
    rw [split]
    simpa using ih (before := before ++ read) (by rw [at_]; simp) opens member
  | other _ _ _ _ moved later ih =>
    intro before opener name span rest at_ opens member
    obtain ⟨read, split, rfl, nonempty, cut⟩ := moved
    rw [split]
    rcases List.suffix_cons_iff.mp member with same | member
    · cases same
      simpa using later.first_bare (before := before ++ read) (by rw [at_]; simp)
        (cut.imp_left (Apart.cut nonempty)) rfl
    · simpa using ih (before := before ++ read) (by rw [at_]; simp) opens member
  | dot later ih =>
    intro before opener name span rest at_ opens member
    rcases List.suffix_cons_iff.mp member with same | member
    · cases same; exact absurd rfl opens.2
    · simpa using ih (before := before ++ ['.']) (by rw [at_]; simp; rfl) opens member
  | @bare pos atom after tokens single later ih =>
    intro before opener name span rest at_ opens member
    rcases List.suffix_cons_iff.mp member with same | member
    · cases same; exact absurd rfl (opens.1 _)
    · simpa using ih (before := before ++ atom) (by rw [at_]; simp) opens member

/-- Recognize `text` and return its table headers and assignments. -/
def parse (limit : Nat) (text : String) : Except Error Document :=
  let fuel := text.utf8ByteSize + 1
  let tokens := lex fuel 0 text.toList []
  document ⟨text.utf8ByteSize, text.utf8ByteSize⟩ limit (tokens.length + 1) [] {} ⟨[], []⟩ tokens
    (Nat.lt_succ_self _)

/-- **A refused bare value is cited whole.** -/
theorem parse_badValue {limit : Nat} {text : String} {span : ByteSpan}
    (refused : parse limit text = .error (.badValue span)) : WholeBareValue text.toList span := by
  have room : text.toList.length < text.utf8ByteSize + 1 := by
    have count : ∀ cs : List Char, cs.length ≤ bytes cs := by
      intro cs
      induction cs with
      | nil => exact Nat.le_refl _
      | cons c cs ih => have := c.utf8Size_pos; simp; omega
    have := count text.toList
    simp only [bytes, String.ofList_toList] at this
    omega
  obtain ⟨tokens, same, lexed⟩ := lex_lexed (pos := 0) (acc := []) room
  unfold parse at refused
  dsimp only at refused
  obtain ⟨opener, atom, sp, rest, member, opens, none, rfl⟩ := document_bad.2 refused
  rw [same] at member
  obtain ⟨before, value, after, split, rfl, rfl, edge, single, follows⟩ :=
    lexed.at_bare (before := []) rfl opens (by simpa using member)
  obtain ⟨more, after, rfl, read, stop, whole, ends⟩ :=
    joined_whole follows (value := value) ⟨single.1, single.2.1, .inr single.2.2⟩
  refine ⟨before, value ++ more, after, by simpa using split, ?_, edge.stops, whole.1, whole.2.1, ends, by rw [← read]; exact none⟩
  rw [stop]
  simp [bytes, String.ofList_append, String.utf8ByteSize_append, Nat.add_assoc]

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
  | .invalid (.depth span) | .invalid (.malformed span) | .invalid (.badValue span)
  | .invalid (.redefined _ span) => span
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
