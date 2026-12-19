import Lean

/-! Standalone Slice 0 corpus generator. The indexed tree is generated input data,
never a witness for a compiler or specification judgment. -/
namespace Slice0Fuzz

set_option autoImplicit false

/-- A replay key is independent of campaign length and traversal order. -/
structure Seed where
  campaign : UInt64
  index : Nat
  deriving BEq, Repr

def Seed.text (s : Seed) : String := s!"slice0-v2:{s.campaign}:{s.index}"

def Seed.parse (text : String) : Option Seed := do
  let ["slice0-v2", campaign, index] := text.splitOn ":" | none
  let c ← campaign.toNat?
  let i ← index.toNat?
  if c >= 2^64 || i >= 2^64 then none else pure ()
  let seed : Seed := ⟨c.toUInt64, i⟩
  if seed.text == text then some seed else none

private def mix (word : UInt64) : UInt64 :=
  let a := (word ^^^ (word >>> 30)) * 0xbf58476d1ce4e5b9
  let b := (a ^^^ (a >>> 27)) * 0x94d049bb133111eb
  b ^^^ (b >>> 31)

/-- SplitMix64 with explicit wrapping arithmetic. Modulo biases choices slightly. -/
abbrev Gen := StateM UInt64

private def pick (bound : Nat) : Gen Nat := do
  let word ← modifyGet fun word =>
    let next := word + 0x9e3779b97f4a7c15
    (mix next, next)
  return word.toNat % bound

inductive Expr (scope : Nat) where
  | lit (value : UInt8)
  | var (index : Fin scope)
  | add (lhs rhs : Expr scope)
  deriving Inhabited

inductive Program : Nat → Type where
  | ret {scope : Nat} (value : Expr scope) : Program scope
  | bind {scope : Nat} (rhs : Expr scope) (rest : Program (scope + 1)) : Program scope

/-- Oldest local first. Adding a binding leaves the existing indices unchanged. -/
private def liftSubst {n m : Nat} (subst : Fin n → Expr m) (weaken : Expr m → Expr (m+1))
    (localIndex : Fin (n+1)) : Expr (m+1) :=
  if h : localIndex.val < n then weaken (subst ⟨localIndex.val, h⟩)
  else .var ⟨m, Nat.lt_succ_self m⟩

def Expr.subst {n m : Nat} (replace : Fin n → Expr m) : Expr n → Expr m
  | .lit value => .lit value
  | .var index => replace index
  | .add lhs rhs => .add (lhs.subst replace) (rhs.subst replace)

def Program.subst {n m : Nat} (replace : Fin n → Expr m) : Program n → Program m
  | .ret value => .ret (value.subst replace)
  | .bind rhs rest =>
    .bind (rhs.subst replace) (rest.subst (liftSubst replace (Expr.subst fun i => .var i.castSucc)))

def Expr.reads {n : Nat} : Expr n → List Nat
  | .lit _ => []
  | .var index => [index.val]
  | .add lhs rhs => lhs.reads ++ rhs.reads

def Program.reads {n : Nat} : Program n → List Nat
  | .ret value => value.reads
  | .bind rhs rest => rhs.reads ++ rest.reads

/-- Slice 0 also checks that each binding is used. A variable can first be read in
a later RHS or in the return expression. The Fin indices already enforce scope. -/
def Program.allUsed {n : Nat} : Program n → Bool
  | .ret _ => true
  | .bind _ rest => rest.reads.contains n && rest.allUsed

structure Layout where
  crlf : Bool := false
  comment : Bool := false
  groupLeft : Bool := false
  contextualName : Bool := false
  deriving Inhabited, BEq

private def Layout.name (layout : Layout) (index : Nat) : String :=
  if index == 0 && layout.contextualName then "vec_pop" else s!"v{index}"

/-- Addition chains associate left. A right child addition always needs parentheses. -/
def Expr.render {n : Nat} (layout : Layout) (group : Bool) : Expr n → String
  | .lit value => toString value
  | .var index => layout.name index.val
  | .add lhs rhs =>
    let text := s!"{lhs.render layout layout.groupLeft} + {rhs.render layout true}"
    if group then s!"({text})" else text

private def Program.lines {n : Nat} (layout : Layout) (returnTail : String → String) :
    Program n → List String
  | .ret value => [s!"    return {returnTail (value.render layout false)}"]
  | .bind rhs rest =>
    s!"    let {layout.name n}: u8 = {rhs.render layout false};" :: rest.lines layout returnTail

private def Layout.source (layout : Layout) (body : List String) : String :=
  let eol := if layout.crlf then "\r\n" else "\n"
  let header := if layout.comment then ["// generated Slice 0 case"] else []
  String.intercalate eol (header ++ ["fn main() -> u8 {"] ++ body ++ ["}", ""])

def Program.source (program : Program 0) (layout : Layout) : String :=
  layout.source (program.lines layout (· ++ ";"))

/-- Caps for generated bindings and the optional expression around required reads. -/
def maxBindings : Nat := 8
def maxExprDepth : Nat := 3

private def literal (ceiling : Nat) : Gen UInt8 := do
  let boundaries := #[0, 1, 127, 128, 134, 254, 255].filter (· <= ceiling)
  if (← pick 3) == 0 then
    return (boundaries[(← pick boundaries.size)]?.getD 0).toUInt8
  return (← pick (ceiling + 1)).toUInt8

private def randomExpr (scope ceiling : Nat) : Nat → Gen (Expr scope)
  | 0 => do
    let index ← pick (max 1 scope)
    if h : index < scope then
      if (← pick 3) == 0 then return .var ⟨index, h⟩
    return .lit (← literal ceiling)
  | depth + 1 => do
    if (← pick 3) == 0 then randomExpr scope ceiling 0
    else return .add (← randomExpr scope ceiling depth) (← randomExpr scope ceiling depth)

/-- Required reads can stand alone, combine with each other, or combine with a
random expression. A binding may be read in any later statement. -/
private def withReads {scope : Nat} (ceiling : Nat) (required : List (Fin scope)) :
    Gen (Expr scope) := do
  match required with
  | [] => randomExpr scope ceiling maxExprDepth
  | head :: tail =>
    let reads := tail.foldl (fun expr index => .add expr (.var index)) (.var head)
    if (← pick 2) == 0 then return reads
    let extra ← randomExpr scope ceiling maxExprDepth
    if (← pick 2) == 0 then return .add reads extra
    return .add extra reads

private def randomBody (scope ceiling : Nat) (pending : List (Fin scope)) :
    Nat → Gen (Program scope)
  | 0 => return .ret (← withReads ceiling pending)
  | count + 1 => do
    let mut now := []
    let mut later := []
    for index in pending do
      if (← pick 2) == 0 then now := index :: now
      else later := index.castSucc :: later
    let rhs ← withReads ceiling now
    let rest ← randomBody (scope + 1) ceiling (⟨scope, Nat.lt_succ_self scope⟩ :: later) count
    return .bind rhs rest

def randomProgram : Gen (Program 0) := do
  let ceiling := if (← pick 2) == 0 then 3 else 255
  randomBody 0 ceiling [] (← pick (maxBindings + 1))

def randomLayout : Gen Layout := do
  return ⟨(← pick 2) == 0, (← pick 2) == 0, (← pick 2) == 0, (← pick 2) == 0⟩


inductive Refusal where
  | utf8 | bom | nul | leadingZero | missingSemicolon | suffix | radix
  | multiply | conditional | mutableBinding | outOfRange | duplicate | reserved
  | wildcard | unbound | unused | fallthrough | unreachable
  deriving BEq, Repr

def Refusal.label : Refusal → String
  | .utf8 => "invalid-utf8"
  | .bom => "bom"
  | .nul => "nul"
  | .leadingZero => "leading-zero"
  | .missingSemicolon => "missing-semicolon"
  | .suffix => "integer-suffix"
  | .radix => "non-decimal-literal"
  | .multiply => "unsupported-multiply"
  | .conditional => "unsupported-conditional"
  | .mutableBinding => "unsupported-mutable-binding"
  | .outOfRange => "literal-out-of-range"
  | .duplicate => "duplicate-binder"
  | .reserved => "reserved-binder"
  | .wildcard => "wildcard-binder"
  | .unbound => "unbound-local"
  | .unused => "unused-binding"
  | .fallthrough => "fallthrough"
  | .unreachable => "unreachable-statement"

def refusals : Array Refusal :=
  #[.utf8, .bom, .nul, .leadingZero, .missingSemicolon, .suffix, .radix,
    .multiply, .conditional, .mutableBinding, .outOfRange, .duplicate, .reserved,
    .wildcard, .unbound, .unused, .fallthrough, .unreachable]

/-- Each template keeps its targeted defect when the payload shrinks. A suffix,
radix digit, or out-of-range literal is varied within the corresponding class. -/
def Refusal.source (kind : Refusal) (value : UInt8) : ByteArray :=
  let n := value.toNat
  let wrap := fun (body : String) => s!"fn main() -> u8 \{ {body} }\n".toUTF8
  let good := wrap s!"return {n};"
  match kind with
  | .utf8 => ByteArray.mk #[0xff] ++ good
  | .bom => ByteArray.mk #[0xef, 0xbb, 0xbf] ++ good
  | .nul => ByteArray.mk #[0] ++ good
  | .leadingZero => wrap s!"return 0{n};"
  | .missingSemicolon => wrap s!"return {n}"
  | .suffix => wrap s!"return {n}u8;"
  | .radix => wrap s!"return 0x{n % 10};"
  | .multiply => wrap s!"return {n} * 1;"
  | .conditional => wrap s!"if true \{ return {n}; } else \{ return 0; }"
  | .mutableBinding => wrap s!"let mut x: u8 = {n}; return x;"
  | .outOfRange => wrap s!"return {256+n};"
  | .duplicate => wrap s!"let x: u8 = {n}; let x: u8 = x; return x;"
  | .reserved => wrap s!"let main: u8 = {n}; return main;"
  | .wildcard => wrap s!"let _: u8 = {n}; return 0;"
  | .unbound => wrap s!"return {n} + x;"
  | .unused => wrap s!"let x: u8 = {n}; return 0;"
  | .fallthrough => wrap s!"let x: u8 = {n};"
  | .unreachable => wrap s!"return {n}; return 0;"

/-- Each mutation changes one part of a generated program. The rest of the
program and its layout are retained. -/
inductive Mutation where
  | utf8 | bom | nul | missingSemicolon | multiply
  deriving BEq

private def Mutation.refusal : Mutation → Refusal
  | .utf8 => .utf8
  | .bom => .bom
  | .nul => .nul
  | .missingSemicolon => .missingSemicolon
  | .multiply => .multiply

private def Mutation.source (kind : Mutation) (program : Program 0) (layout : Layout) :
    ByteArray :=
  let returnTail := match kind with
    | .missingSemicolon => id
    | .multiply => fun value => s!"({value}) * 1;"
    | _ => (· ++ ";")
  let text := (layout.source (program.lines layout returnTail)).toUTF8
  match kind with
  | .utf8 => ByteArray.mk #[0xff] ++ text
  | .bom => ByteArray.mk #[0xef, 0xbb, 0xbf] ++ text
  | .nul => ByteArray.mk #[0] ++ text
  | _ => text

private def mutations : Array Mutation :=
  #[.utf8, .bom, .nul, .missingSemicolon, .multiply]

inductive Input where
  | typed (program : Program 0) (layout : Layout)
  | badSource (kind : Refusal) (payload : UInt8)
  | longDecimal (overLimit : Bool) (lastDigit : UInt8)
  | mutated (kind : Mutation) (program : Program 0) (layout : Layout)

def Input.source : Input → ByteArray
  | .typed p layout => (p.source layout).toUTF8
  | .badSource kind payload => kind.source payload
  | .mutated kind p layout => kind.source p layout
  | .longDecimal overLimit lastDigit =>
    let zeros := String.ofList (List.replicate (if overLimit then 1023 else 1022) '0')
    s!"fn main() -> u8 \{ return 1{zeros}{lastDigit % 10}; }\n".toUTF8

inductive Expected where
  | exit (value : UInt8)
  | overflow (slot : Nat)
  | refusal (kind : Refusal)
  | scannerExhaustion
  deriving BEq, Repr

def Expected.sameClass : Expected → Expected → Bool
  | .exit _, .exit _ | .overflow _, .overflow _ => true
  | .refusal a, .refusal b => a == b
  | .scannerExhaustion, .scannerExhaustion => true
  | _, _ => false

/-- Predict the class and count addition slots on the generated tree. This is
generator metadata used for coverage and shrink filtering. The corpus gate
(`Corpus.lean`) judges the compiler against the specification's evaluator on
the rendered bytes, not against this prediction. -/
private abbrev Prediction := StateT Nat (Except Nat)

private def Expr.predict {n : Nat} (env : Fin n → UInt8) : Expr n → Prediction UInt8
  | .lit value => pure value
  | .var index => pure (env index)
  | .add lhs rhs => do
    let l ← lhs.predict env
    let r ← rhs.predict env
    let slot ← get
    if l.toNat + r.toNat > 255 then throw slot
    modify (· + 1)
    return l + r

private def Program.predict {n : Nat} (env : Fin n → UInt8) : Program n → Prediction UInt8
  | .ret expr => expr.predict env
  | .bind rhs rest => do
    let value ← rhs.predict env
    rest.predict fun index => if h : index.val < n then env ⟨index.val, h⟩ else value

def Input.expected : Input → Expected
  | .badSource kind _ => .refusal kind
  | .mutated kind _ _ => .refusal kind.refusal
  | .longDecimal false _ => .refusal .outOfRange
  | .longDecimal true _ => .scannerExhaustion
  | .typed p _ =>
    match (p.predict Fin.elim0).run 0 with
    | .ok (value, _) => .exit value
    | .error slot => .overflow slot

private def firstLocal : Expr 1 := .var 0

/-- A mandatory prefix gives coverage without a probabilistic acceptance gate.
The prefix includes competing faults in either operand and across statements. -/
private def longChain (adds : Nat) : Expr 0 :=
  (List.range adds).foldl (fun acc _ => .add acc (.lit 0)) (.lit 42)

def witnesses : Array Input := #[
  .typed (.ret (.lit 0)) {},
  .typed (.ret (.lit 134)) {},
  .typed (.ret (.add (.lit 254) (.lit 1))) {},
  .typed (.ret (.add (.lit 127) (.lit 128))) {},
  .typed (.ret (.add (.add (.lit 0) (.lit 1)) (.lit 1))) {},
  .typed (.bind (.lit 42) (.ret (.add firstLocal firstLocal)))
    {crlf := true, comment := true, contextualName := true},
  .typed (.ret (.add (.add (.lit 255) (.lit 1)) (.add (.lit 255) (.lit 2)))) {},
  .typed (.ret (.add (.add (.lit 254) (.lit 1)) (.add (.lit 255) (.lit 2))))
    {groupLeft := true},
  .typed (.bind (.add (.lit 255) (.lit 1)) (.ret (.add firstLocal (.lit 2)))) {},
  .typed (.bind (.add (.lit 254) (.lit 1)) (.ret (.add firstLocal (.lit 1)))) {},
  -- Checked nonoverflowing additions each contribute four LCB values and
  -- definitions. Values are checked before definitions in canonical admission.
  .typed (.ret (longChain 120)) {},
  .typed (.ret (longChain 121)) {},
  .typed (.ret (longChain 122)) {},
  .typed (.ret (longChain 123)) {},
  .longDecimal false 7,
  .longDecimal true 7
]

def prefixLength : Nat := witnesses.size + refusals.size

def generate (seed : Seed) : Input :=
  if let some witness := witnesses[seed.index]? then witness
  else
    let initial := mix (seed.campaign ^^^ mix (seed.index.toUInt64 + 0x9e3779b97f4a7c15))
    if let some kind := refusals[seed.index - witnesses.size]? then
      .badSource kind ((pick 256).run initial).1.toUInt8
    else
      let gen := do
        let program ← randomProgram
        let layout ← randomLayout
        if (← pick 4) == 0 then
          let kind := mutations[(← pick mutations.size)]?.getD .multiply
          return Input.mutated kind program layout
        return Input.typed program layout
      (gen.run initial).1

/-- The program of a mutated case without its mutation, which the corpus gate also judges. -/
def Input.repaired : Input → Option Input
  | .mutated _ program layout => some (.typed program layout)
  | _ => none

/-- A replay key: a case's seed, and whether it selects the case's repaired program
(`Input.repaired`). Its text is the seed's, with `:repaired` appended for a repaired program. -/
structure Key where
  seed : Seed
  repaired : Bool := false
  deriving BEq, Repr

def Key.text (k : Key) : String := if k.repaired then s!"{k.seed.text}:repaired" else k.seed.text

def Key.parse (text : String) : Option Key := do
  let suffix := ":repaired"
  let repaired := text.endsWith suffix
  let seed ← Seed.parse (if repaired then String.ofList (text.toList.take (text.length - suffix.length)) else text)
  let key : Key := ⟨seed, repaired⟩
  if key.text == text then some key else none

/-- The input a key selects; `none` for the repaired key of a case that is not mutated. -/
def Key.input (k : Key) : Option Input :=
  if k.repaired then (generate k.seed).repaired else some (generate k.seed)

private def Expr.addCount {n : Nat} : Expr n → Nat
  | .add lhs rhs => lhs.addCount + rhs.addCount + 1
  | _ => 0

private def Program.returnSize {n : Nat} : Program n → Nat
  | .ret expr => expr.addCount
  | .bind _ rest => rest.returnSize

private def Program.orderCoverage : Program 0 → List String
  | .ret (.add lhs rhs) =>
    let predict := fun (e : Expr 0) => (e.predict Fin.elim0).run 0
    match predict lhs, predict rhs with
    | .error _, .error _ => ["competing-operand-traps"]
    | .ok _, .error _ => ["right-operand-trap"]
    | _, _ => []
  | .bind rhs _ =>
    match (rhs.predict Fin.elim0).run 0 with
    | .error _ => ["first-binding-trap"]
    | .ok _ => []
  | _ => []

private def Expr.coverage {n : Nat} (layout : Layout) : Expr n → List String
  | .lit value =>
    if value.toNat ∈ [0, 1, 127, 128, 134, 254, 255] then [s!"literal/{value}"] else []
  | .var _ => ["local-read"]
  | .add lhs rhs =>
    let left := match lhs with
      | .add .. => [if layout.groupLeft then "left-group" else "left-chain"]
      | _ => []
    let right := match rhs with
      | .add .. => ["right-group"]
      | _ => []
    ["addition"] ++ left ++ right ++ lhs.coverage layout ++ rhs.coverage layout

private def Program.coverage {n : Nat} (layout : Layout) : Program n → List String
  | .ret value => "return" :: value.coverage layout
  | .bind rhs rest =>
    let copies := if (rest.reads.filter (· == n)).length > 1 then ["copy-reuse"] else []
    ["binding"] ++ copies ++ rhs.coverage layout ++ rest.coverage layout

def Input.coverage (input : Input) : List String :=
  match input with
  | .badSource kind _ => [s!"refusal/{kind.label}"]
  | .mutated kind _ _ => [s!"refusal/{kind.refusal.label}", s!"mutation/{kind.refusal.label}"]
  | .longDecimal false _ => ["refusal/literal-out-of-range", "scanner/digits-at-limit"]
  | .longDecimal true _ => ["scanner/digit-limit"]
  | .typed p layout =>
    let layoutTags :=
      [if layout.crlf then "crlf" else "lf"] ++
      (if layout.comment then ["comment"] else []) ++
      (if layout.contextualName && !p.reads.isEmpty then ["contextual-local"] else [])
    let outcomeTags := match input.expected with
      | .exit value =>
        if value.toNat ∈ [0, 134, 255] then ["exit", s!"exit/{value}"] else ["exit"]
      | .overflow slot => ["overflow", s!"overflow-slot/{slot}"]
      | .refusal _ | .scannerExhaustion => []
    let longTags := if p.returnSize >= 120 then [s!"long-chain/{p.returnSize}"] else []
    (p.coverage layout ++ p.orderCoverage ++ layoutTags ++ outcomeTags ++ longTags).eraseDups

/-- Counts cases containing each feature. All counts describe generated inputs. -/
def countCoverage (counts : Lean.NameMap Nat) (input : Input) : Lean.NameMap Nat :=
  input.coverage.foldl (fun acc tag =>
    let key := Lean.Name.mkSimple tag
    acc.insert key ((acc.find? key).getD 0 + 1)) counts


private def Expr.weight {n : Nat} : Expr n → Nat
  | .lit value => 1 + value.toNat
  | .var _ => 2
  | .add lhs rhs => 1 + lhs.weight + rhs.weight

private def Program.weight {n : Nat} : Program n → Nat
  | .ret expr => expr.weight
  | .bind rhs rest => 1 + rhs.weight + rest.weight

def Input.weight : Input → Nat
  | .badSource _ payload | .longDecimal _ payload => payload.toNat
  | .typed p layout | .mutated _ p layout =>
    p.weight + ([layout.crlf, layout.comment, layout.groupLeft, layout.contextualName].count true)

private def smallerLiteral (value : UInt8) : List UInt8 :=
  ([0, 1, value / 2, value - 1].filter (· < value)).eraseDups

private def Expr.reductions {n : Nat} : Expr n → List (Expr n)
  | .lit value => (smallerLiteral value).map .lit
  | .var _ => [.lit 0]
  | .add lhs rhs =>
    [.lit 0, lhs, rhs] ++
    (lhs.reductions.map fun child => .add child rhs) ++
    (rhs.reductions.map fun child => .add lhs child)

/-- Delete one binding, shifting every later local down. Replace reads of the
deleted local with a smaller expression in the preceding scope. -/
private def deleteBinding {n : Nat} (replacement : Expr n) (rest : Program (n+1)) :
    Program n :=
  rest.subst fun index =>
    if h : index.val < n then .var ⟨index.val, h⟩ else replacement

private def Program.reductions {n : Nat} : Program n → List (Program n)
  | .ret expr => expr.reductions.map .ret
  | .bind rhs rest =>
    [deleteBinding (.lit 0) rest, deleteBinding rhs rest] ++
    (rhs.reductions.map fun child => .bind child rest) ++
    (rest.reductions.map fun child => .bind rhs child)

private def Layout.reductions (layout : Layout) : List Layout :=
  ([{layout with crlf := false}, {layout with comment := false},
    {layout with groupLeft := false}, {layout with contextualName := false}]).filter (· != layout)

private def Input.reductions : Input → List Input
  | .badSource kind payload => (smallerLiteral payload).map (.badSource kind)
  | .longDecimal overLimit digit => (smallerLiteral digit).map (.longDecimal overLimit)
  | .typed p layout => reduceProgram .typed p layout
  | .mutated kind p layout => reduceProgram (.mutated kind) p layout
where
  reduceProgram (make : Program 0 → Layout → Input) (p : Program 0) (layout : Layout) :=
    (layout.reductions.map (make p)) ++
    ((p.reductions.filter Program.allUsed).map fun next => make next layout)

/-- Require a strict decrease and a byte-level change on every accepted edge.
The caller must check the *same* discrepancy on each candidate using the
production routes once wired. An exception propagates and cannot count as failure. -/
def shrink (initial : Input) (stillFails : Input → IO Bool) : IO Input := do
  unless ← stillFails initial do
    throw (IO.userError "the original input does not reproduce the discrepancy")
  let expected := initial.expected
  let rec loop : Nat → Input → IO Input
    | 0, current => pure current
    | fuel + 1, current => do
      let currentBytes := current.source.data
      for next in current.reductions do
        unless next.weight < current.weight && next.source.data != currentBytes &&
            next.expected.sameClass expected do continue
        if ← stillFails next then return ← loop fuel next
      return current
  loop initial.weight initial


open Lean (Json toJson)

private def Expected.json : Expected → Json
  | .exit value => Json.mkObj [("class", toJson "exit"), ("value", toJson value.toNat)]
  | .overflow slot => Json.mkObj [("class", toJson "overflow"),
      ("additionSlot", toJson slot), ("checked", toJson "refusal"), ("unchecked", toJson "trap")]
  | .refusal kind => Json.mkObj [("class", toJson "refusal"), ("case", toJson kind.label)]
  | .scannerExhaustion => Json.mkObj [("class", toJson "scanner-exhaustion"),
      ("case", toJson "digit-limit"), ("limit", toJson (1024 : Nat)),
      ("sourceRefusal", toJson Refusal.outOfRange.label)]

private def sourceJson (input : Input) : Json :=
  let bytes := input.source
  match String.fromUTF8? bytes with
  | some text => Json.mkObj [("encoding", toJson "utf8"), ("text", toJson text)]
  | none => Json.mkObj [("encoding", toJson "bytes"), ("bytes", toJson (bytes.data.map UInt8.toNat))]

def caseRecord (key : Key) (original : Input) (minimized : Option Input) : Json :=
  Json.mkObj [
    ("seed", toJson key.text),
    ("expected", original.expected.json),
    ("source", sourceJson original),
    ("minimizedSource", (minimized.map sourceJson).getD Json.null),
    ("minimizedExpected", (minimized.map fun input => input.expected.json).getD Json.null),
    ("coverage", toJson original.coverage)
  ]

/-- When an oracle finds a discrepancy, pass `some` of the output of `shrink`.
The original bytes and replay key are retained alongside the minimized input. -/
def writeCase (dir : System.FilePath) (key : Key) (original : Input)
    (minimized : Option Input := none) : IO Unit := do
  IO.FS.createDir dir
  IO.FS.writeBinFile (dir / "source.con") original.source
  if let some input := minimized then
    IO.FS.writeBinFile (dir / "minimized.con") input.source
  IO.FS.writeFile (dir / "record.json") ((caseRecord key original minimized).compress ++ "\n")

def coverageJson (counts : Lean.NameMap Nat) : Json :=
  let entries := counts.toList.map fun (tag, n) => (tag.toString (escape := false), toJson n)
  Json.mkObj (entries.mergeSort fun a b => a.1 <= b.1)

private def writeCampaign (dir : System.FilePath) (campaign : UInt64) (count : Nat) : IO Unit := do
  IO.FS.createDir dir
  let mut coverage : Lean.NameMap Nat := {}
  for index in [:count] do
    let seed : Seed := ⟨campaign, index⟩
    let input := generate seed
    writeCase (dir / toString index) { seed } input
    coverage := countCoverage coverage input
  let summary := Json.mkObj [
    ("seed", toJson (Seed.text ⟨campaign, 0⟩)),
    ("cases", toJson count),
    ("coverage", coverageJson coverage)
  ]
  IO.FS.writeFile (dir / "coverage.json") (summary.compress ++ "\n")

private def require (ok : Bool) (message : String) : IO Unit :=
  unless ok do throw (IO.userError message)

def requiredCoverage : List String :=
  ["return", "binding", "local-read", "copy-reuse", "addition", "left-chain", "left-group",
    "right-group", "contextual-local", "comment", "lf", "crlf", "literal/0", "literal/1",
    "literal/127", "literal/128", "literal/134", "literal/254", "literal/255",
    "exit/0", "exit/134", "exit/255", "overflow-slot/0", "overflow-slot/1",
    "competing-operand-traps", "right-operand-trap", "first-binding-trap",
    "long-chain/120", "long-chain/121", "long-chain/122", "long-chain/123",
    "scanner/digits-at-limit", "scanner/digit-limit"] ++ refusals.toList.map fun kind => s!"refusal/{kind.label}"

private def selfTest : IO Unit := do
  let (_, word) := (pick 256).run 0
  require (mix word == 0xe220a8397b1dcdaf) "SplitMix64 reference vector changed"
  for bad in ["slice0-v1:0:0", "slice0-v2:00:0", "slice0-v2:0:-1",
              "slice0-v2:18446744073709551616:0", "slice0-v2:0:18446744073709551616"] do
    require (Seed.parse bad |>.isNone) s!"accepted invalid seed {bad}"
  for bad in ["slice0-v2:0:0:repaired:repaired", "slice0-v2:0:0:", "slice0-v2:0:0:Repaired",
              "slice0-v2:00:0:repaired", "slice0-v1:0:0:repaired"] do
    require (Key.parse bad |>.isNone) s!"accepted invalid key {bad}"
  for campaign in [0, 1, 0xffffffffffffffff] do
    let mut counts : Lean.NameMap Nat := {}
    for index in [:prefixLength + 64] do
      let seed : Seed := ⟨campaign, index⟩
      let some replay := Seed.parse seed.text
        | throw (IO.userError s!"seed did not round-trip: {seed.text}")
      let input := generate seed
      require (seed == replay && input.source.data == (generate replay).source.data)
        s!"source is not reproducible: {seed.text}"
      match input with
      | .typed p _ | .mutated _ p _ =>
        require p.allUsed s!"unused generated binding: {seed.text}"
      | _ => pure ()
      counts := countCoverage counts input
    for tag in requiredCoverage do
      require ((counts.find? (Lean.Name.mkSimple tag)).isSome) s!"missing coverage {tag}"

  let golden := generate ⟨20261207, 45⟩
  let goldenText := "// generated Slice 0 case\r\nfn main() -> u8 {\r\n" ++
    "    let vec_pop: u8 = 0;\r\n    return vec_pop;\r\n}\r\n"
  require (golden.source.data == goldenText.toUTF8.data) "slice0-v2 atomic return golden changed"

  let independent := generate ⟨20261207, 102⟩
  let .mutated .missingSemicolon program layout := independent
    | throw (IO.userError "seeded missing-semicolon case disappeared")
  let good := "// generated Slice 0 case\nfn main() -> u8 {\n" ++
    "    let v0: u8 = 0;\n    let v1: u8 = 3;\n    return v1 + v0;\n}\n"
  require ((program.source layout) == good &&
      independent.source.data == (good.replace "+ v0;" "+ v0").toUTF8.data)
    "seeded mutation did not preserve the independent atomic bindings"
  -- A repaired program has its own key, which replays its bytes; a case that is not mutated has none.
  let repairedKey := "slice0-v2:20261207:102:repaired"
  require (match Key.parse repairedKey with
      | some key => key == ⟨⟨20261207, 102⟩, true⟩ && key.text == repairedKey &&
        (key.input.map (·.source.data)) == some good.toUTF8.data
      | none => false)
    "the repaired key does not replay the repaired program"
  require (Key.parse "slice0-v2:20261207:102" == some ⟨⟨20261207, 102⟩, false⟩ &&
      ((Key.input ⟨⟨20261207, 102⟩, false⟩).map (·.source.data)) == some independent.source.data &&
      (Key.input ⟨⟨20261207, 45⟩, true⟩).isNone)
    "a case key or a repaired key of a case that is not mutated replays wrongly"
  let multiplication := generate ⟨20261207, 37⟩
  require (multiplication.expected == .refusal .multiply &&
      multiplication.coverage.contains "mutation/unsupported-multiply")
    "seeded unsupported mutation disappeared"
  require ((generate ⟨20261207, 42⟩).expected == multiplication.expected &&
      (generate ⟨20261207, 42⟩).source.data != multiplication.source.data)
    "unsupported mutation stopped varying its source"

  let multi := generate ⟨20261207, 39⟩
  let rewritten := "fn main() -> u8 {\n    let v0: u8 = 3 + 0;\n    return v0;\n}\n"
  let mismatch := fun (candidate : Input) => pure
    (candidate.source.data == multi.source.data || candidate.source.data == rewritten.toUTF8.data)
  let removed ← shrink multi mismatch
  require (multi.expected == .exit 4 && removed.expected == .exit 3 &&
      removed.source.data == rewritten.toUTF8.data)
    "deleting the outer binding did not rewrite the RHS and shift the surviving local"

  let overflow := generate ⟨0, 6⟩
  -- Smaller successful exits exist and the predicate accepts them. The class
  -- guard must discard them before consulting the discrepancy predicate.
  require (overflow.reductions.any (fun candidate =>
      candidate.expected == .exit 0 && candidate.weight < overflow.weight))
    "overflow control lacks a smaller successful candidate"
  let observedExit ← IO.mkRef false
  let minimizedOverflow ← shrink overflow fun candidate => do
    if !candidate.expected.sameClass (.overflow 0) then observedExit.set true
    return true
  require (!(← observedExit.get) && minimizedOverflow.expected == .overflow 0 &&
      minimizedOverflow.weight < overflow.weight)
    s!"overflow shrink: saw exit {(← observedExit.get)}, result {repr minimizedOverflow.expected}, weight {minimizedOverflow.weight} from {overflow.weight}"

  let minimizedRefusal ← shrink independent fun _ => pure true
  require (minimizedRefusal.expected == .refusal .missingSemicolon &&
      minimizedRefusal.source.data == "fn main() -> u8 {\n    return 0\n}\n".toUTF8.data)
    "shrinking did not preserve the seeded refusal"
  let digitLimit := generate ⟨0, 15⟩
  let atLimit := generate ⟨0, 14⟩
  let minimizedDigits ← shrink digitLimit fun _ => pure true
  require (minimizedDigits.expected == .scannerExhaustion &&
      minimizedDigits.source.data.size == digitLimit.source.data.size &&
      minimizedDigits.source.data != digitLimit.source.data &&
      !minimizedDigits.expected.sameClass atLimit.expected)
    "shrinking conflated scanner exhaustion with source refusal"

  let initiallyRejected ← try
    let _ ← shrink (generate ⟨0, 0⟩) fun _ => pure false
    pure false
  catch
    | .userError message => pure (message == "the original input does not reproduce the discrepancy")
    | error => throw error
  require initiallyRejected "shrinker accepted an initially non-failing input"

  -- Model an off-by-one result bug that affects successful nonzero returns.
  -- Only the shrinker is under test here; the corpus gate (`Corpus.lean`) plants
  -- its discrepancy on the registered compiler and shrinks it the same way.
  let plantedMismatch := fun (input : Input) => do
    match input.expected with
    | .exit value => return value != 0 && value != value + 1
    | _ => return false
  let seed : Seed := ⟨0, 5⟩
  let original := generate seed
  let minimized ← shrink original plantedMismatch
  require (← plantedMismatch minimized) "shrinking lost the planted mismatch"
  require (minimized.weight < original.weight && minimized.expected == .exit 1)
    "shrinker failed to reduce the planted mismatch to the smallest positive return"
  let .typed program _ := minimized
    | throw (IO.userError "shrinker changed the input kind")
  require program.allUsed "shrinking introduced an unused binding"
  let needsLiveBinding := fun (input : Input) => do
    match input with
    | .typed (.bind _ rest) _ => return rest.reads.contains 0 && (← plantedMismatch input)
    | _ => return false
  let withBinding ← shrink original needsLiveBinding
  require (withBinding.weight < original.weight && (← needsLiveBinding withBinding))
    "shrinking did not preserve the planted failure that reads a binding"
  require (!(← plantedMismatch (generate ⟨0, 0⟩))) "zero return triggered the planted mismatch"
  require (!(← plantedMismatch (generate ⟨0, 6⟩))) "overflow triggered the planted mismatch"
  IO.FS.withTempDir fun dir => do
    let path := dir / "failure"
    writeCase path { seed } original (some minimized)
    let originalBytes ← IO.FS.readBinFile (path / "source.con")
    let minimizedBytes ← IO.FS.readBinFile (path / "minimized.con")
    let record ← IO.FS.readFile (path / "record.json")
    require (originalBytes.data == original.source.data && minimizedBytes.data == minimized.source.data)
      "failure files do not match the replay and shrink inputs"
    require (record == (caseRecord { seed } original (some minimized)).compress ++ "\n")
      "failure record did not round-trip"
  IO.println "Slice 0 generator self-test passed"

private def parseSeed (text : String) : IO Seed :=
  match Seed.parse text with
  | some seed => pure seed
  | none => throw (IO.userError "expected canonical seed slice0-v2:<uint64>:<uint64>")

def run : List String → IO Unit
  | ["self-test"] => selfTest
  | ["replay", text, dir] => do
    let some key := Key.parse text
      | throw (IO.userError "expected canonical key slice0-v2:<uint64>:<uint64>[:repaired]")
    let some input := key.input
      | throw (IO.userError s!"{key.seed.text} is not a mutated case, and has no repaired program")
    writeCase dir key input
  | ["generate", text, countText, dir] => do
    let seed ← parseSeed text
    let some count := countText.toNat?
      | throw (IO.userError "expected a decimal case count")
    require (seed.index == 0) "campaign seeds must end in :0"
    require (prefixLength <= count && count <= 100000)
      s!"expected a case count between {prefixLength} and 100000"
    writeCampaign dir seed.campaign count
  | _ => throw (IO.userError
      "usage: self-test | replay KEY OUT | generate CAMPAIGN_SEED COUNT OUT")

end Slice0Fuzz

def main (args : List String) : IO Unit := Slice0Fuzz.run args
