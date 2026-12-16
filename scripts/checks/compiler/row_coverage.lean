import Concrete.Stages
import Concrete.Driver.Registry
import Concrete.Backend.LCBWordLemmas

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

It prints one line per shape (`hit` with the rows, or `MISS`) and the count; a missed shape is a
measurement, not a failure. It exits 1 and credits nothing when the registered manifest validator
(`scripts/checks/lib/test_manifest.py validate`, the one every gate reads the manifest through)
refuses the manifest: an unknown trap, refusal or pending-refusal kind, a malformed status, rule,
origin, stderr or resource field, a resource measurement not above its bound, a duplicate id or
source, and the rest of its rules. It also exits 1, and a row is not counted, when a line is not
four tab-separated fields, when a `con:` row is not a slice-0 row or its expectation is none of
the manifest header's forms, when a refusal row cites a rule the rule registry does not register
(`registeredRules`), or when an accepted row's expectation is not what the registered compiler
gives: the front end refuses it, the Core evaluator does not exit with its status, or, for a trap
row, the registered unchecked LCB run does not trap at its slot, or the registered trap table's
entry at that slot has another kind (so a trap kind is checked against `TrapKind`) or another
trap line. An expectation is never credited on its own word.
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

/-- The bytes of a stderr field (`stderrField`): `-` is empty. -/
def stderrBytes (text : String) : List UInt8 :=
  if text == "-" then [] else
    let digit (c : Char) : Nat := if c.isDigit then c.toNat - '0'.toNat else c.toNat - 'a'.toNat + 10
    let rec pairs : List Char → List UInt8
      | a :: b :: rest => UInt8.ofNat (16 * digit a + digit b) :: pairs rest
      | _ => []
    pairs text.toList

/-- What a `con:` row's expectation claims, in the exact forms of the manifest header. -/
inductive Claim where
  /-- `exit STATUS STDERR` (stderr empty: an accepted run prints nothing). -/
  | exit (status : Nat)
  /-- `llvm exit STATUS lcb resource RESOURCE BOUND MEASURED`: the LLVM route exits with STATUS and
  the LCB route refuses at the resource bound. -/
  | resource (status : Nat) (resource : String) (bound measured : Nat)
  /-- `trap KIND INDEX STDERR`, with non-empty stderr. -/
  | trap (kind : String) (slot : Nat) (stderr : List UInt8)
  /-- `refuse STATUS KIND RULE PRIMARY RELATED` or `pending-refusal STATUS KIND`: not counted. -/
  | refusal

/-- The registered rule a refusal row cites as `NAME@REV`, as `slice0_bir.lean`'s
`checkSourceRefusal` reads it (`STMT-14` names `Slice0Rules.ReachableBody`; a script cannot import
another script, so it is repeated here), or `none` when the rule registry does not register it. -/
def citedRule (text : String) : Option ConcreteSpec.Core.RuleId :=
  match text.splitOn "@" with
  | [rule, rev] => do
    let rev ← rev.toNat?
    let name := if rule == "STMT-14" then ``ConcreteSpec.Core.Slice0Rules.ReachableBody
      else Lean.Name.str `ConcreteSpec.Core.Slice0Rules rule
    let cited : ConcreteSpec.Core.RuleId := ⟨name, rev⟩
    if ConcreteSpec.Core.registeredRules.contains cited then some cited else none
  | _ => none

/-- The claim of an expectation, or why it is malformed. -/
def claim : List String → Except String Claim
  | ["exit", status, stderr] =>
    match status? status with
    | some n => if stderr == "-" then .ok (.exit n) else .error "an exit row with stderr bytes"
    | none => .error "an exit status that is not a number at most 255"
  | ["trap", kind, slot, stderr] =>
    match slot.toNat? with
    | some k => if !kind.isEmpty && stderr != "-" && stderrField stderr then .ok (.trap kind k (stderrBytes stderr))
      else .error "a trap row without a kind or with empty or malformed stderr"
    | none => .error "a trap slot that is not a number"
  | ["llvm", "exit", status, "lcb", "resource", resource, bound, measured] =>
    match status? status with
    | some n => match bound.toNat?, measured.toNat? with
      | some b, some m => if resource.isEmpty then .error "a resource row without a resource" else .ok (.resource n resource b m)
      | _, _ => .error "a resource row with a malformed bound or measurement"
    | none => .error "an exit status that is not a number at most 255"
  | ["refuse", status, kind, rule, primary, related] =>
    if status.toNat?.isNone || [kind, primary, related].any (·.isEmpty) then
      .error "a refusal row with a malformed field"
    else if (citedRule rule).isNone then .error s!"a refusal row citing the unregistered rule `{rule}`"
    else .ok .refusal
  | ["pending-refusal", status, kind] =>
    if status.toNat?.isSome && !kind.isEmpty then .ok .refusal else .error "a refusal row with a malformed field"
  | _ => .error "none of the manifest header's forms"

/-- The registered production profile at a fixed target. The front end, the Core evaluator, the
LCB body and its trap table do not depend on the target; LCB's assembly, which this measure does
not use, does (a resource row's refusal comes from LCB's job admission, before assembly). -/
def profile := Concrete.Driver.productionProfile .lcb Backend.LCB.Target.x86_64Linux
  Concrete.Driver.productionSSAWork

/-- The name a manifest row gives a trap kind: `arithmeticOverflow` for overflow, the trap line's
name otherwise. The same mapping as `registeredTrapKind` in `slice0_bir.lean`, which tests.sh
checks every trap row with; a script cannot import another script, so it is repeated here. -/
def trapKindName : ConcreteSpec.Core.TrapKind → String
  | .overflow => "arithmeticOverflow"
  | k => k.name

/-- Whether a finished run returned the exit code `n` (`slice0_bir.lean`'s `returnsCode`; a script
cannot import another script, so it is repeated here). -/
def returnsCode (o : ConcreteSpec.Outcome) (n : Nat) : Bool :=
  match o with
  | .done (.returned code) => code.val == n
  | _ => false

/-- An exit status against the Core evaluator on the admitted program (as `slice0_bir.lean`
checks it). -/
def verifyExit (src : Source) (status : Nat) : Except String Unit := do
  let .ok ast := Concrete.Parse.parseForDriver src | throw "the parser refuses it"
  let .ok core := Concrete.Admission.prepareParsed .admission ast | throw "admission refuses it"
  let p := Concrete.Core.toCore core.program
  unless returnsCode (Concrete.Core.run p (p.body.length + 1)) status do
    throw s!"the Core evaluator does not exit with {status}"

/-- Check an accepted row's claim against the registered compiler: an exit status against the
Core evaluator (`verifyExit`); a resource row's exit status the same way, and its refusal as the
registered checked LCB route's at the profile (`Driver.run`, its failure rendered by
`Failure.toRefusal`): exactly `backendResource "LCB" RESOURCE MEASURED BOUND`, with the
measurement above the bound, as `slice0_bir.lean` checks it, so a label, a bound or a measurement
the compiler does not report is refused; a trap against the registered unchecked LCB run: LCB's
evaluator on its body must trap at the claimed slot (the registered return-word ABI), and the
registered trap table's entry at that slot must have the claimed kind and render the claimed trap
line. -/
def verify (src : Source) : Claim → Except String Unit
  | .refusal => .ok ()
  | .exit status => verifyExit src status
  | .resource status resource bound measured => do
    verifyExit src status
    match Concrete.Driver.run (Concrete.Driver.production profile) .checked src with
    | .error failure =>
      let refusal := failure.toRefusal .lcb
      unless refusal == .backendResource "LCB" resource measured bound && measured > bound do
        throw s!"the registered LCB route refuses with `{refusal.render}`, not LCB {resource}: {measured} exceeds {bound}"
    | .ok _ => throw "the registered LCB route accepts it"
  | .trap kind slot stderr => do
    let .ok carriers := Concrete.Driver.carriers (Concrete.Driver.production profile) .unchecked src
      | throw "the registered unchecked route refuses it"
    let lcb := carriers.output
    let .returned (.word word) := LeanCompilerBackend.Verified.Source.evaluateFunction lcb.body #[] 100000
      | throw "LCB's evaluator does not return a word on the registered body"
    unless Concrete.Backend.LCBWordLemmas.decodeReturnWord word == .trap slot do
      throw s!"the registered run does not trap at slot {slot}"
    let some entry := lcb.sites[slot]? | throw s!"the registered trap table has no slot {slot}"
    unless trapKindName entry.kind == kind do
      throw s!"the registered trap table's slot {slot} has kind {trapKindName entry.kind}, not {kind}"
    unless (entry.diagnosticLine src.project).map (·.toUTF8.toList) == some stderr do
      throw s!"the registered trap line of slot {slot} differs from the row's stderr"

/-- The controls of a resource row's claim (run when this file elaborates, from the repository
root): the registered row's claim holds; the same row with an invented resource label, another
bound or another measurement, and an invented label on a program the compiler accepts, are each
refused by `verify`. -/
def resourceControls : IO Unit := do
  let check (path expect : String) (holds : Bool) : IO Unit := do
    let .ok input := Concrete.Stages.Input.load path (← IO.FS.readBinFile path)
      | throw (IO.userError s!"resource control: invalid project path {path}")
    let .ok claimed := claim (expect.splitOn " ")
      | throw (IO.userError s!"resource control: `{expect}` does not parse")
    unless (verify input.stageSource claimed).toOption.isSome == holds do
      throw (IO.userError s!"resource control: `{expect}` on {path} is {if holds then "refused" else "accepted"}")
  let limit := "tests/slice0/lcb_value_limit.con"
  check limit "llvm exit 42 lcb resource values 488 1924" true
  check limit "llvm exit 42 lcb resource bogus 488 1924" false
  check limit "llvm exit 42 lcb resource values 489 1924" false
  check limit "llvm exit 42 lcb resource values 488 1925" false
  check "tests/slice0/answer.con" "llvm exit 42 lcb resource bogus 10 11" false

#eval resourceControls

def main (args : List String) : IO UInt32 := do
  let manifest := args.headD "tests/manifest.tsv"
  let validated ← IO.Process.output
    { cmd := "python3", args := #["-I", "scripts/checks/lib/test_manifest.py", "validate", manifest] }
  if validated.exitCode != 0 then
    IO.eprint (validated.stdout ++ validated.stderr)
    IO.eprintln s!"{manifest}: refused by the manifest validator; nothing is credited"
    return 1
  let mut rows : Array Row := #[]
  let mut seen : List String := []
  let mut bad := 0
  let mut header := false
  for line in (← IO.FS.readFile manifest).splitOn "\n" do
    if line.isEmpty || line.startsWith "#" then continue
    if !header then
      if line == "id\tprogram\texpect\tslice" then header := true; continue
      IO.eprintln s!"{manifest}: a row before the header line: {line}"; bad := bad + 1; continue
    let [id, program, expect, slice] := line.splitOn "\t"
      | IO.eprintln s!"{manifest}: not four tab-separated fields: {line}"; bad := bad + 1; continue
    if id.isEmpty || seen.contains id then
      IO.eprintln s!"{manifest}: empty or duplicate row id `{id}`"; bad := bad + 1; continue
    seen := id :: seen
    unless program.startsWith "con:" do continue
    if slice != "slice0" then
      IO.eprintln s!"{id}: a con: row of slice `{slice}`, not slice0"; bad := bad + 1; continue
    let claimed ← match claim (expect.splitOn " ") with
      | .ok c => pure c
      | .error why => IO.eprintln s!"{id}: malformed expectation `{expect}`: {why}"; bad := bad + 1; continue
    if claimed matches .refusal then continue
    let path := (program.drop 4).toString
    unless ← (path : System.FilePath).pathExists do
      IO.eprintln s!"{id}: no file {path}"; bad := bad + 1; continue
    let .ok input := Concrete.Stages.Input.load path (← IO.FS.readBinFile path)
      | IO.eprintln s!"{id}: invalid project path {path}"; bad := bad + 1; continue
    if let .error why := verify input.stageSource claimed then
      IO.eprintln s!"{id}: the expectation `{expect}` is not the registered compiler's: {why}"; bad := bad + 1; continue
    let (exit, trapSlot) := match claimed with
      | .exit n | .resource n .. => (some n, none)
      | .trap _ k _ => (none, some k)
      | .refusal => (none, none)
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
