import Concrete.Stages
import Concrete.Driver.Registry

/-!
# How much of slice 0's accepted language the source rows cover (owner, 2026-12-09)

The headline theorems (`Slice0EndToEnd.registered_refines`, `Driver.run_refines`) are stated for
runs that succeed: they say nothing about which programs the compiler accepts. A mutant that makes
the compiler refuse a valid program, or that miscompiles only a shape no row has, is stopped only
by rows and fixtures. This measure lists the shapes of the accepted slice-0 language and, for each,
the source rows of `tests/manifest.tsv` that exercise it.

Every accepted `con:` row (expectation `exit`, `trap` or `llvm exit`) goes through the registered
chain at the LCB production profile: lexer, parser and elaborator, then the unchecked route's
eligibility and typing (which accept the checked route's programs and the residual ones), and the
result is decoded to the slice-0 program (`CoreInput.decode`, `AdmissionView.zero`). Spelling
(comments, whitespace, grouping, radix and suffix refusals) is not measured here: the lexer's
`Lex.lex_correct` and the parser's `Parse.parseStream_parity`/`parseStream_exhaustive` decide it
for every input. What is measured is the shape after the front end, which the later stages see.
The observation classes (exit value, trap slot) come from the row's expectation.

Usage, from the repository root inside `nix develop`, after `lake build`:

    lake env lean --run scripts/checks/compiler/row_coverage.lean [MANIFEST]

It prints one line per shape (`hit` with the rows, or `MISS`) and the count. It exits 1 if a row
the manifest marks accepted is refused by the front end, 0 otherwise; a missed shape is a
measurement, not a failure.
-/

open ConcreteSpec ConcreteSpec.StageInterface Concrete

namespace RowCoverage

/-- One accepted row, after the front end: its program and its expected observation. -/
structure Row where
  id : String
  program : EarlyProgram
  /-- `some n` for an expected normal exit with status `n`; `none` for a trap. -/
  exit : Option Nat
  /-- The trap's slot index, for a trap expectation. -/
  trapSlot : Option Nat

def atoms (p : EarlyProgram) : List Slice0.Atom :=
  p.ret :: p.bindings.flatMap fun b => match b.statement.e with
    | .atom a => [a]
    | .add l r => [l, r]

def literals (p : EarlyProgram) : List Nat :=
  (atoms p).filterMap fun | .lit n => some n | .var _ => none

def reads (p : EarlyProgram) (x : Var) : Nat :=
  ((atoms p).filter fun | .var y => y == x | .lit _ => false).length

def adds (p : EarlyProgram) : List (Slice0.Atom × Slice0.Atom) :=
  p.bindings.filterMap fun b => match b.statement.e with
    | .add l r => some (l, r)
    | .atom _ => none

def isLit : Slice0.Atom → Bool | .lit _ => true | .var _ => false

def named (b : LocatedBinding) : Option String :=
  match b.name with
  | .named n => some n.text
  | .unnamed _ => none

def namedBindings (p : EarlyProgram) : List LocatedBinding := p.bindings.filter (named · |>.isSome)

/-- Whether `x` is bound by an unnamed binding: the front end's temporary for an addition that is
an operand of another addition or the returned expression. -/
def temporary (p : EarlyProgram) (x : Var) : Bool :=
  p.bindings.any fun b => b.statement.x == x && (named b).isNone

def shape (name : String) (holds : Row → Bool) : String × (Row → Bool) := (name, holds)

/-- The shapes of the accepted slice-0 language, after the front end. -/
def shapes : List (String × (Row → Bool)) := [
  (shape "return a literal" fun r => isLit r.program.ret),
  (shape "return a named local" fun r => match r.program.ret with | .var x => !temporary r.program x | .lit _ => false),
  (shape "return an addition" fun r => match r.program.ret with | .var x => temporary r.program x | .lit _ => false),
  (shape "literal 0" fun r => (literals r.program).contains 0),
  (shape "literal 1..127" fun r => (literals r.program).any fun n => 1 ≤ n ∧ n ≤ 127),
  (shape "literal 128..254" fun r => (literals r.program).any fun n => 128 ≤ n ∧ n ≤ 254),
  (shape "literal 255" fun r => (literals r.program).contains 255),
  (shape "no addition" fun r => (adds r.program).isEmpty),
  (shape "one addition" fun r => (adds r.program).length == 1),
  (shape "2..9 additions" fun r => 2 ≤ (adds r.program).length ∧ (adds r.program).length ≤ 9),
  (shape "10 or more additions" fun r => 10 ≤ (adds r.program).length),
  (shape "literal + literal" fun r => (adds r.program).any fun ((l, r) : Slice0.Atom × Slice0.Atom) => isLit l && isLit r),
  (shape "literal + local" fun r => (adds r.program).any fun ((l, r) : Slice0.Atom × Slice0.Atom) => isLit l && !isLit r),
  (shape "local + literal" fun r => (adds r.program).any fun ((l, r) : Slice0.Atom × Slice0.Atom) => !isLit l && isLit r),
  (shape "local + other local" fun r => (adds r.program).any fun
    | (.var x, .var y) => x != y
    | _ => false),
  (shape "local + itself" fun r => (adds r.program).any fun
    | (.var x, .var y) => x == y
    | _ => false),
  (shape "no named binding" fun r => (namedBindings r.program).isEmpty),
  (shape "one named binding" fun r => (namedBindings r.program).length == 1),
  (shape "2..4 named bindings" fun r => 2 ≤ (namedBindings r.program).length ∧ (namedBindings r.program).length ≤ 4),
  (shape "5 or more named bindings" fun r => 5 ≤ (namedBindings r.program).length),
  (shape "named binding of a literal" fun r => (namedBindings r.program).any fun (b : LocatedBinding) =>
    match b.statement.e with | .atom (.lit _) => true | _ => false),
  (shape "named binding copying a local" fun r => (namedBindings r.program).any fun (b : LocatedBinding) =>
    match b.statement.e with | .atom (.var _) => true | _ => false),
  (shape "named binding of an addition" fun r => (namedBindings r.program).any fun (b : LocatedBinding) =>
    match b.statement.e with | .add .. => true | _ => false),
  (shape "an addition as an operand (nested)" fun r => (adds r.program).any fun ((l, r') : Slice0.Atom × Slice0.Atom) =>
    [l, r'].any fun | .var x => temporary r.program x | .lit _ => false),
  (shape "a named binding never read" fun r => (namedBindings r.program).any fun (b : LocatedBinding) => reads r.program b.statement.x == 0),
  (shape "a binding read twice or more" fun r => r.program.bindings.any fun (b : LocatedBinding) => reads r.program b.statement.x ≥ 2),
  (shape "binder name with a digit" fun r => (namedBindings r.program).any fun (b : LocatedBinding) =>
    ((named b).getD "").any Char.isDigit),
  (shape "binder name with an underscore" fun r => (namedBindings r.program).any fun (b : LocatedBinding) =>
    ((named b).getD "").any (· == '_')),
  (shape "binder name of one character" fun r => (namedBindings r.program).any fun (b : LocatedBinding) =>
    ((named b).getD "").length == 1),
  (shape "exit 0" fun r => r.exit == some 0),
  (shape "exit 1..127" fun r => r.exit.any fun n => 1 ≤ n ∧ n ≤ 127),
  (shape "exit 128..254" fun r => r.exit.any fun n => 128 ≤ n ∧ n ≤ 254),
  (shape "exit 255" fun r => r.exit == some 255),
  (shape "trap at slot 0" fun r => r.trapSlot == some 0),
  (shape "trap at slot 1" fun r => r.trapSlot == some 1),
  (shape "trap at slot 2 or later" fun r => r.trapSlot.any (2 ≤ ·))
]

/-- The production LCB passes at a fixed target; the front end does not depend on the profile. -/
def passes := Concrete.Driver.production
  (Concrete.Driver.productionProfile .lcb Backend.LCB.Target.x86_64Linux Concrete.Driver.productionSSAWork)

/-- The slice-0 program of `src` through the registered unchecked route's front end
(`Driver.uncheckedCore`: lexer, parser, elaborator, eligibility and typing). -/
def frontEnd (src : Source) : Except String EarlyProgram := do
  let core ← (Concrete.Driver.uncheckedCore passes src).mapError fun
    | .lex _ => "lexer refusal"
    | .parse _ => "parser refusal"
    | .elaborate _ => "elaborator refusal"
    | .admission _ => "admission refusal"
    | .stage _ => "eligibility or typing refusal"
    | .pass _ => "pass failure"
  match core.decode with
  | .ok (.zero program) => pure program
  | .ok (.one _) => throw "a slice-1 program"
  | .error _ => throw "outside the slice-0 fragment"

/-- Whether `text` is a manifest stderr field: `-` (empty) or a non-empty run of lowercase hex
byte pairs (the manifest header's rule; `slice0_bir.lean`'s `decodeStderr`). -/
def stderrField (text : String) : Bool :=
  text == "-" || (!text.isEmpty && text.length % 2 == 0 &&
    text.all fun c => ('0' ≤ c && c ≤ '9') || ('a' ≤ c && c ≤ 'f'))

/-- An exit status field: a decimal number at most 255. -/
def status? (text : String) : Option Nat := text.toNat?.filter (· ≤ 255)

/-- The observation of an accepted row's expectation, `(exit status, trap slot)`, in the exact
forms of the manifest header: `exit STATUS STDERR`, `trap KIND INDEX STDERR` (non-empty stderr),
`llvm exit STATUS lcb resource RESOURCE BOUND MEASURED`. `none`: an expectation of another form
(a refusal, which this measure does not count) or a malformed accepted one (`malformed`). -/
def observation : List String → Option (Option Nat × Option Nat)
  | ["exit", status, stderr] =>
    if stderrField stderr then (status? status).map fun n => (some n, none) else none
  | ["trap", kind, slot, stderr] =>
    if !kind.isEmpty && stderr != "-" && stderrField stderr then slot.toNat?.map fun k => (none, some k) else none
  | ["llvm", "exit", status, "lcb", "resource", resource, bound, measured] =>
    if !resource.isEmpty && bound.toNat?.isSome && measured.toNat?.isSome then
      (status? status).map fun n => (some n, none)
    else none
  | _ => none

/-- Whether an expectation claims an accepted run (its first word), so a malformed one is refused
rather than skipped. -/
def claimsAcceptance (expect : String) : Bool :=
  ["exit ", "trap ", "llvm "].any fun (w : String) => expect.startsWith w

def main (args : List String) : IO UInt32 := do
  let manifest := args.headD "tests/manifest.tsv"
  let mut rows : Array Row := #[]
  let mut seen : List String := []
  let mut bad := 0
  let mut header := false
  for line in (← IO.FS.readFile manifest).splitOn "\n" do
    if line.isEmpty || line.startsWith "#" then continue
    if !header then
      if line == "id\tprogram\texpect\tslice" then header := true; continue
      IO.eprintln s!"{manifest}: a row before the header line: {line}"; bad := bad + 1; continue
    let [id, program, expect, _slice] := line.splitOn "\t"
      | IO.eprintln s!"{manifest}: not four tab-separated fields: {line}"; bad := bad + 1; continue
    if id.isEmpty || seen.contains id then
      IO.eprintln s!"{manifest}: empty or duplicate row id `{id}`"; bad := bad + 1; continue
    seen := id :: seen
    unless program.startsWith "con:" && claimsAcceptance expect do continue
    let some (exit, trapSlot) := observation (expect.splitOn " ")
      | IO.eprintln s!"{id}: malformed expectation `{expect}`"; bad := bad + 1; continue
    let path := (program.drop 4).toString
    let .ok input := Concrete.Stages.Input.load path (← IO.FS.readBinFile path)
      | IO.eprintln s!"{id}: invalid project path {path}"; bad := bad + 1; continue
    match frontEnd input.stageSource with
    | .ok program => rows := rows.push ⟨id, program, exit, trapSlot⟩
    | .error why => IO.eprintln s!"{id}: accepted by the manifest, refused here: {why}"; bad := bad + 1
  unless header do
    IO.eprintln s!"{manifest}: no header line"; bad := bad + 1
  let mut hit := 0
  for (name, holds) in shapes do
    let ids := (rows.filter holds).toList.map (·.id)
    if ids.isEmpty then IO.println s!"MISS  {name}"
    else
      hit := hit + 1
      IO.println s!"hit   {name}: {", ".intercalate ids}"
  IO.println s!"{hit} of {shapes.length} shapes hit by {rows.size} accepted source rows"
  return if bad == 0 then 0 else 1

end RowCoverage

def main (args : List String) : IO UInt32 := RowCoverage.main args
