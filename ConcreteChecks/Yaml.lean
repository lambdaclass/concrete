/-!
# A YAML subset reader (ROADMAP R-0763)

The trust report binds each independent proof checker to its CI job and step as structured data:
`ConcreteChecks.TrustReport.checkerCheck` reads the workflow with `parse` and compares the job's
fields and the step's mapping with the ones the report states, so a property added to a step or a
job after a blank line or a comment is part of what is compared.

`parse` reads the block subset a GitHub workflow uses and refuses everything else with a message,
so a construct it does not read can never be silently read as something else:

* block mappings with plain keys (letters, digits, `_`, `-`, `.`, `/`), each key at most once per
  mapping (a duplicate is refused, not overwritten); block sequences, including a mapping started
  on an item's line and a sequence at its parent key's indentation;
* plain scalars on one line (one containing `: ` or ending in `:` is refused), single-quoted and
  double-quoted scalars on one line (escapes `\\`, `\"`, `\/`, `\n`, `\t`; any other is refused),
  literal block scalars `|`, `|-` and `|+`, and flow sequences of plain scalars (`[a, b]`);
* anchors (`&a`, each defined once) and aliases (`*a`, after their anchor), resolved: the result
  has no aliases; comments and blank lines.

Refused: tabs or carriage returns in indentation or line ends, a document marker or directive
(`---`, `...`, `%`), tags (`!`), flow mappings (`{`), folded scalars (`>`), explicit keys (`?`),
merge keys and quoted keys (neither is a plain key), multi-line plain or quoted scalars, an anchor redefined, an alias
before its anchor, and indentation that no construct accounts for. Scalars are not typed: `true`,
`'true'` and `"true"` are all the text `true`.
-/

namespace ConcreteChecks.Yaml

/-- A node of the subset. A scalar is its decoded text; a mapping keeps its keys in order, each
once; `null` is an absent value (`key:` with nothing under it). -/
inductive Node where
  | null
  | scalar (text : String)
  | seq (items : List Node)
  | map (entries : List (String × Node))
  deriving BEq, Inhabited, Repr

/-- The value of `key` in a mapping. -/
def Node.get? : Node → String → Option Node
  | .map entries, key => entries.lookup key
  | _, _ => none

/-- A canonical text of a node (string literals quoted), the input of a CI job's fingerprint
(`ConcreteChecks.TrustReport.jobFingerprint`). -/
partial def Node.render : Node → String
  | .null => "null"
  | .scalar t => t.quote
  | .seq items => "[" ++ ",".intercalate (items.map render) ++ "]"
  | .map entries =>
    String.singleton '{' ++ ",".intercalate (entries.map fun (k, v) => k.quote ++ ":" ++ render v) ++
      String.singleton '}'

/-- A line of the input: its 1-based number, its indentation and its text after it. -/
structure Line where
  number : Nat
  indent : Nat
  text : List Char
  deriving Inhabited

private structure State where
  lines : Array Line
  pos : Nat
  anchors : List (String × Node)

private abbrev M := StateT State (Except String)

private def fail {α : Type} (n : Nat) (msg : String) : M α := throw s!"line {n}: {msg}"

private def blank (l : Line) : Bool := l.text.isEmpty || l.text.head? == some '#'

/-- The next line that is neither blank nor a comment, without consuming it. -/
private def peek : M (Option Line) := do
  let s ← get
  let mut i := s.pos
  while h : i < s.lines.size do
    if blank s.lines[i] then i := i + 1 else
      set { s with pos := i }
      return some s.lines[i]
  set { s with pos := i }
  return none

private def advance : M Unit := modify fun s => { s with pos := s.pos + 1 }

private def keyChar (c : Char) : Bool := c.isAlphanum || c == '_' || c == '-' || c == '.' || c == '/'

/-- `text` as a mapping entry: its key and the text after `key:`. -/
private def entry? (text : List Char) : Option (String × List Char) :=
  let key := text.takeWhile keyChar
  match text.drop key.length with
  | ':' :: rest => if !key.isEmpty && (rest.isEmpty || rest.head? == some ' ') then some (String.ofList key, rest) else none
  | _ => none

/-- `text` as a sequence item: the text after `-` and the spaces after it. -/
private def item? (text : List Char) : Option (List Char × Nat) :=
  match text with
  | ['-'] => some ([], 1)
  | '-' :: ' ' :: rest => let r := rest.dropWhile (· == ' '); some (r, text.length - r.length)
  | _ => none

/-- Whether what follows a value on its line is nothing or a comment. -/
private def endsLine (rest : List Char) : Bool :=
  match rest.dropWhile (· == ' ') with
  | [] => true
  | '#' :: _ => rest.head? == some ' '
  | _ => false

/-- A plain scalar on one line: up to a comment (` #`), trailing spaces dropped. -/
private def plain (n : Nat) (text : List Char) : M Node := do
  let rec upTo : List Char → List Char
    | [] => []
    | ' ' :: '#' :: _ => []
    | c :: cs => c :: upTo cs
  let s := String.ofList ((upTo text).reverse.dropWhile (· == ' ')).reverse
  if (s.splitOn ": ").length > 1 || s.endsWith ":" then fail n s!"a plain scalar containing `: ` is refused: {s}"
  return .scalar s

private def singleQuoted (n : Nat) : List Char → List Char → M (String × List Char)
  | '\'' :: '\'' :: rest, acc => singleQuoted n rest ('\'' :: acc)
  | '\'' :: rest, acc => return (String.ofList acc.reverse, rest)
  | c :: rest, acc => singleQuoted n rest (c :: acc)
  | [], _ => fail n "a single-quoted scalar must close on its line"

private def doubleQuoted (n : Nat) : List Char → List Char → M (String × List Char)
  | '\\' :: e :: rest, acc => do
    let d ← match e with
      | '\\' => pure '\\' | '"' => pure '"' | '/' => pure '/' | 'n' => pure '\n' | 't' => pure '\t'
      | _ => fail n s!"the escape \\{e} is refused"
    doubleQuoted n rest (d :: acc)
  | '"' :: rest, acc => return (String.ofList acc.reverse, rest)
  | c :: rest, acc => doubleQuoted n rest (c :: acc)
  | [], _ => fail n "a double-quoted scalar must close on its line"

/-- A flow sequence of plain scalars, after its `[`. -/
private def flowSeq (n : Nat) (text : List Char) : M Node := do
  let inner := text.takeWhile (· != ']')
  unless endsLine (text.drop (inner.length + 1)) && text.length > inner.length do
    fail n "a flow sequence must close on its line, followed by nothing or a comment"
  let items := (String.ofList inner).splitOn "," |>.map (·.trimAscii.toString)
  if items.any fun i => i.isEmpty || i.toList.any fun c => ['[', ']', '{', '}', '#', '&', '*', '!', '|', '>', '\'', '"', '%', '@', '`'].contains c then
    fail n "a flow sequence holds only plain scalars"
  return .seq (items.map .scalar)

private def register (n : Nat) (name : String) (v : Node) : M Node := do
  if (← get).anchors.any (·.1 == name) then fail n s!"the anchor &{name} is defined twice"
  modify fun s => { s with anchors := (name, v) :: s.anchors }
  return v

private def name (text : List Char) : String × List Char :=
  let nm := text.takeWhile (fun c => c != ' ')
  (String.ofList nm, text.drop nm.length)

mutual
/-- The block node starting at the next line, indented exactly `indent`. -/
private partial def block (indent : Nat) : M Node := do
  let some l ← peek | return .null
  if (item? l.text).isSome then sequence indent
  else if (entry? l.text).isSome then mapping indent
  else fail l.number "a block node must be a mapping entry or a sequence item"

/-- The value of an entry or item whose own line holds nothing more: the block node on deeper
lines, a sequence at `indent` when `sameSeq` (a mapping's value), or `null`. -/
private partial def nested (indent : Nat) (sameSeq : Bool) : M Node := do
  let some l ← peek | return .null
  if l.indent > indent then block l.indent
  else if sameSeq && l.indent == indent && (item? l.text).isSome then sequence indent
  else return .null

/-- A value written after `key:` or `- ` on line `n` (already consumed), its parent at `indent`. -/
private partial def inline (n indent : Nat) (sameSeq : Bool) (text : List Char) : M Node := do
  let text := text.dropWhile (· == ' ')
  match text with
  | [] | '#' :: _ => nested indent sameSeq
  | '&' :: rest =>
    let (nm, after) := name rest
    if nm.isEmpty then fail n "an anchor needs a name"
    if (entry? (after.dropWhile (· == ' '))).isSome then fail n "an anchored mapping must start on the next line"
    register n nm (← inline n indent sameSeq after)
  | '*' :: rest =>
    let (nm, after) := name rest
    unless endsLine after do fail n "an alias must end its line"
    match (← get).anchors.lookup nm with
    | some v => return v
    | none => fail n s!"the alias *{nm} has no anchor before it"
  | '|' :: rest => literal n indent rest
  | '\'' :: rest =>
    let (s, after) ← singleQuoted n rest []
    unless endsLine after do fail n "a quoted scalar must end its line"
    return .scalar s
  | '"' :: rest =>
    let (s, after) ← doubleQuoted n rest []
    unless endsLine after do fail n "a quoted scalar must end its line"
    return .scalar s
  | '[' :: rest => flowSeq n rest
  | c :: rest =>
    if ['!', '{', '>', '%', '@', '`', '?'].contains c then fail n s!"`{c}` (a tag, flow mapping, folded scalar, directive or reserved indicator) is refused"
    if c == '-' && (rest.isEmpty || rest.head? == some ' ') then fail n "a sequence cannot start after a key"
    plain n text

/-- A literal block scalar after `|` on line `n`, its parent at `indent`. -/
private partial def literal (n indent : Nat) (header : List Char) : M Node := do
  let (chomp, after) := match header with
    | '-' :: r => ('-', r)
    | '+' :: r => ('+', r)
    | r => (' ', r)
  unless endsLine after do fail n "a block scalar header is `|`, `|-` or `|+`, then nothing or a comment"
  let s ← get
  let isBlank (l : Line) := l.text.isEmpty
  let content := s.lines.toList.drop s.pos |>.takeWhile fun l => isBlank l || l.indent > indent
  let some first := content.find? (!isBlank ·) | do
    set { s with pos := s.pos + content.length }
    return .scalar ""
  if let some bad := content.find? fun l => !isBlank l && l.indent < first.indent then
    fail bad.number "a block scalar line is indented less than its first line"
  set { s with pos := s.pos + content.length }
  let body := content.map fun l => if isBlank l then "" else String.ofList (List.replicate (l.indent - first.indent) ' ' ++ l.text)
  let kept := (body.reverse.dropWhile (· == "")).reverse
  let trailing := body.length - kept.length
  return .scalar <| match chomp with
    | '-' => "\n".intercalate kept
    | '+' => "\n".intercalate kept ++ String.ofList (List.replicate (trailing + 1) '\n')
    | _ => "\n".intercalate kept ++ "\n"

/-- A block mapping whose keys are indented exactly `indent`. -/
private partial def mapping (indent : Nat) : M Node := do
  let mut entries : List (String × Node) := []
  repeat
    let some l ← peek | break
    if l.indent < indent then break
    if l.indent > indent then fail l.number "unexpected indentation"
    let some (key, rest) := entry? l.text | do
      if (item? l.text).isSome then fail l.number "a sequence item where a mapping entry belongs"
      fail l.number "a mapping entry must be `key:` with a plain key"
    if entries.any (·.1 == key) then fail l.number s!"the key {key} occurs twice in one mapping"
    advance
    entries := entries ++ [(key, ← inline l.number indent true rest)]
  return .map entries

/-- A block sequence whose items' `-` are indented exactly `indent`. -/
private partial def sequence (indent : Nat) : M Node := do
  let mut items : List Node := []
  repeat
    let some l ← peek | break
    if l.indent < indent then break
    if l.indent > indent then fail l.number "unexpected indentation"
    let some (rest, offset) := item? l.text | break
    items := items ++ [← itemValue l (indent + offset) rest]
  return .seq items

/-- An item's value: `rest` is the text after `- `, starting at column `column` of line `l`. -/
private partial def itemValue (l : Line) (column : Nat) (rest : List Char) : M Node := do
  match rest with
  | '&' :: r =>
    let (nm, after) := name r
    if nm.isEmpty then fail l.number "an anchor needs a name"
    let content := after.dropWhile (· == ' ')
    if (entry? content).isSome then
      register l.number nm (← itemValue l (column + (rest.length - content.length)) content)
    else
      advance
      register l.number nm (← inline l.number l.indent false after)
  | _ =>
    if (entry? rest).isSome then
      -- A mapping started on the item's line: its first entry is read at the item's column.
      modify fun s => { s with lines := s.lines.set! s.pos { l with indent := column, text := rest } }
      mapping column
    else
      advance
      inline l.number l.indent false rest
end

/-- The lines of `text`; tabs in indentation and carriage returns are refused. -/
def lines (text : String) : Except String (Array Line) := do
  let mut out : Array Line := #[]
  for (raw, i) in (text.splitOn "\n").zipIdx do
    let cs := raw.toList
    if cs.contains '\r' then throw s!"line {i + 1}: a carriage return is refused"
    let ws := cs.takeWhile fun c => c == ' ' || c == '\t'
    if ws.contains '\t' then throw s!"line {i + 1}: a tab in indentation is refused"
    let body := cs.drop ws.length
    out := out.push ⟨i + 1, if body.isEmpty then 0 else ws.length, body⟩
  return out

/-- The document `text`: one block node, every line accounted for. A fragment indented as a
whole (a step copied from a job) reads as a document. -/
def parse (text : String) : Except String Node := do
  let ls ← lines text
  if let some l := ls.find? fun l => l.indent == 0 &&
      (l.text.take 3 == "---".toList || l.text.take 3 == "...".toList || l.text.head? == some '%') then
    throw s!"line {l.number}: document markers and directives are refused"
  let go : M Node := do
    let some first ← peek | return .null
    let node ← block first.indent
    if let some l ← peek then fail l.number "unexpected line after the document"
    return node
  return (← go.run ⟨ls, 0, []⟩).1

/-! ## Controls, checked on every build

Each refused input fails to parse; each read input reads as stated. -/

private def refused (text : String) : Bool := match parse text with
  | .error _ => true
  | .ok _ => false

#guard refused "a: 1\na: 2\n"
#guard refused "a:\n\tb: 1\n"
#guard refused "a: 1\r\n"
#guard refused "---\na: 1\n"
#guard refused "a: !tag x\n"
#guard refused "a: {b: 1}\n"
#guard refused "a: >\n  folded\n"
#guard refused "? a\n: b\n"
#guard refused "b: &x\n  c: 1\na:\n  <<: *x\n"
#guard refused "a: *x\nb: &x 1\n"
#guard refused "a: &x 1\nb: &x 2\n"
#guard refused "a: one\n  two\n"
#guard refused "a: 'open\n"
#guard refused "a: \"\\x41\"\n"
#guard refused "\"a\": 1\n"
#guard refused "a: b: c\n"
#guard refused "a:\n  - 1\n   - 2\n"
-- A property after a blank line and a comment belongs to the same mapping.
#guard (parse "s:\n  - run: x\n\n    # c\n    if: y\n").toOption ==
  some (.map [("s", .seq [.map [("run", .scalar "x"), ("if", .scalar "y")]])])
-- Anchors resolve; quoting does not change a scalar's text; `key:` alone is null.
#guard (parse "a: &x\n  b: '1'\nc: *x\nd:\ne: [p, q]\n").toOption ==
  some (.map [("a", .map [("b", .scalar "1")]), ("c", .map [("b", .scalar "1")]), ("d", .null),
    ("e", .seq [.scalar "p", .scalar "q"])])
-- A literal block keeps `#` lines and inner blank lines, clipped to one final newline.
#guard (parse "r: |\n  x\n\n  # y\n\nz: 1\n").toOption ==
  some (.map [("r", .scalar "x\n\n# y\n"), ("z", .scalar "1")])

end ConcreteChecks.Yaml
