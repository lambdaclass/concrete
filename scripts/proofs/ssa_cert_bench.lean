import Lean
import Concrete.Memory.ReferenceSSA
import Concrete.Profile
import Concrete.Memory.Lowering
import ConcreteChecks.SSARenaming.Fixtures
import ConcreteChecks.StageInterfaces.Memory.EntryReentrySource
import ConcreteChecks.StageInterfaces.D5Core

namespace Concrete.Validation.SSACertBench

open Lean ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces
open Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
open Concrete.Memory.SSARenamingCheck

private abbrev L := EarlyLowering slice0
private abbrev ty := EarlyTy.scalar (.int .u8)
private abbrev benchProfile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096, Profile.defaultMaxSSAWork⟩

private def fixture (functions diamonds width : Nat) : Option (EarlyMem slice0 benchProfile) := do
  let base := Concrete.Memory.bindReturnControl slice0
  let (_, _, graph) ← base.functions[0]?
  let block ← graph.blocks[0]?
  let op ← block.body[0]?
  let origin := op.origin
  let second := {origin with operation := ⟨origin.operation.id + 1⟩}
  let entries := (List.range functions).map fun i =>
    let fn := if i == 0 then base.entry else {base.entry with name := ⟨s!"bench{i}"⟩}
    -- Distinct roots and blocks prevent conversion-cache reuse of identical function terms.
    let root := fun (slot : Nat) => (⟨i * (width + 2) + slot⟩ : PlaceId)
    let physical : MemoryPlace EarlyTy ty := ⟨⟨root width, []⟩, .materialized⟩
    let virtual := fun (slot : Nat) => (⟨⟨root slot, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty)
    let flag : MemoryPlace EarlyTy (.scalar .bool) := ⟨⟨root (width + 1), []⟩, .virtual⟩
    let branchAdd : MemoryInst L :=
      .addWithOverflow .u8 (virtual 0) flag (.copy (virtual 0)) (.literal ⟨[0]⟩)
    let init : List (LocatedOp (MemoryInst L)) := (List.range width).flatMap fun slot =>
      [⟨origin, .beginLifetime (root slot)⟩, ⟨origin, .bind (virtual slot) (.literal ⟨[0]⟩)⟩]
    let add : MemoryInst L := .op (opcode := .arithmetic (.plain .add)) (types := [ty, ty])
      (virtual 0) () (.cons (.copy physical) (.cons (.copy (virtual 0)) .nil))
      [⟨0, .overflow, .residual⟩] []
    let arm : List (LocatedOp (MemoryInst L)) :=
      (List.range width).map (fun root => ⟨second, .assign physical (.copy (virtual root))⟩) ++
        [⟨origin, add⟩]
    let blockId := fun (slot : Nat) => (⟨i * (3 * diamonds + 2) + slot⟩ : BlockId)
    let entry : EarlyMemBlock slice0 :=
      ⟨blockId 0, [], init ++ [⟨origin, .beginLifetime (root width)⟩, ⟨origin, .beginLifetime (root (width + 1))⟩], .jump ⟨blockId 1, []⟩, []⟩
    let cells : List (EarlyMemBlock slice0) := (List.range diamonds).flatMap fun i =>
      let head := i * 3 + 1
      [⟨blockId head, [], [⟨second, branchAdd⟩], .branch (.copy flag) ⟨blockId (head + 1), []⟩ ⟨blockId (head + 2), []⟩, []⟩,
       ⟨blockId (head + 1), [], arm, .jump ⟨blockId (head + 3), []⟩, []⟩,
       ⟨blockId (head + 2), [], arm, .jump ⟨blockId (head + 3), []⟩, []⟩]
    let last : EarlyMemBlock slice0 :=
      ⟨blockId (diamonds * 3 + 1), [], [], .ret (some ⟨ty, .copy (virtual 0)⟩), []⟩
    let graph : EarlyMemGraph slice0 := ⟨blockId 0, (entry :: cells ++ [last]).toArray⟩
    let locals : LocalTypes EarlyTy := (List.range (width + 1)).map (fun slot => (root slot, ty)) ++
      [(root (width + 1), .scalar .bool)]
    let classes := (List.range width).map (fun slot => (root slot, StorageClass.virtual)) ++
      [(root width, .materialized), (root (width + 1), .virtual)]
    (fn, locals, graph, classes, root)
  let memory : EarlyMem slice0 benchProfile := {base.logicalView with
    functions := entries.map fun (fn, locals, graph, _, _) => (fn, locals, graph)
    signatures := entries.map fun (fn, _, _, _, _) => (fn, ⟨[], some ty⟩)
    storage := entries.map fun (fn, _, _, classes, _) => (fn, classes)
    layouts := entries.map fun (fn, _, _, _, root) => (fn, [(root width, .scalar 1 1)])
    mutableLocals := entries.map fun (fn, _, _, _, root) => (fn, [root 0, root width, root (width + 1)]) }
  return memory


private def chainFixture (length : Nat) : Option (EarlyMem slice0 benchProfile) := do
  let memory ← fixture 1 0 1
  let (fn, locals, graph) ← memory.functions.head?
  let entry ← graph.blocks[0]?
  let last ← graph.blocks[1]?
  let middle : List (EarlyMemBlock slice0) := (List.range (length - 2)).map fun i =>
    ⟨⟨i + 1⟩, [], [], .jump ⟨⟨i + 2⟩, []⟩, []⟩
  return { memory with functions := [(fn, locals, { graph with
    blocks := (entry :: middle ++ [{ last with id := ⟨max 1 (length - 1)⟩ }]).toArray })] }

private def benchInput (family : String) (functions diamonds width : Nat) : Option (EarlyMem slice0 benchProfile) :=
  if family == "cfg" then chainFixture diamonds else fixture functions diamonds width

private def runBenchSSA :=
  let passes := { ConcreteChecks.StageInterfaces.D5Core.corePasses slice0 benchProfile with
    buildSSA := buildSSAWithWork }
  (registry passes).buildSSA.run

def accepted (family : String) (functions diamonds width : Nat) : Bool :=
  ((benchInput family functions diamonds width).map fun memory => (runBenchSSA memory).isOk).getD false

/-- The ticks the renaming checker spends on `ssa`, the producer's output for `memory`, or `none`
if it refuses. The checker takes the two carriers' shared project as given (the producer copies
it, `Register.candidate`); the bench decides that identity first, so an output whose project
differs is reported as refused. -/
private def checkerTicks {profile : Profile} (memory : EarlyMem slice0 profile)
    (ssa : EarlySSA slice0 profile) : Option Nat :=
  match Concrete.Memory.SSAStaticCheck.projectEq ssa.project memory.project with
  | Decidable.isFalse _ => none
  | Decidable.isTrue shared =>
    match checkProducerRenaming memory ssa shared with
    | .ok (_, remaining) => some (profile.maxSSAWork - remaining)
    | .error _ => none

private def measure {profile : Profile} (label : String) (memory : EarlyMem slice0 profile)
    (produce : EarlyMem slice0 profile → Except StageFailure (EarlySSA slice0 profile × Nat))
    (verdict : Expr) (kernel : Bool) (maxTicks : Option Nat := none) : Elab.Command.CommandElabM Unit := do
  let start ← IO.monoNanosNow
  let .ok (ssa, _) := produce memory
    | throwError "registered SSA producer refused {label}"
  let compiled ← IO.monoNanosNow
  -- The registered edge hands on what this run left (`buildSSAWithWork_renaming`); it is rerun
  -- here only to time the checker separately from construction.
  let some spent := checkerTicks memory ssa
    | throwError "renaming checker refused {label}"
  let checked ← IO.monoNanosNow
  if let some limit := maxTicks then
    if spent > limit then
      throwError "{label}: checker used {spent} ticks (maximum {limit})"
  if !kernel then
    IO.println s!"{label},{spent},{compiled - start},{checked - compiled},"
    return
  let type := mkApp3 (mkConst ``Eq [.succ .zero]) (mkConst ``Bool) verdict (toExpr true)
  let value := mkApp2 (mkConst ``Eq.refl [.succ .zero]) (mkConst ``Bool) (toExpr true)
  let decl := Declaration.thmDecl {name := `benchCertificate, levelParams := [], type, value}
  let env ← getEnv
  let kernelStart ← IO.monoNanosNow
  match env.addDeclCore 0 100000 decl none with
  | .error _ => throwError "Lean kernel refused benchmark certificate for {label}"
  | .ok _ =>
    let finished ← IO.monoNanosNow
    IO.println s!"{label},{spent},{compiled - start},{checked - compiled},{finished - kernelStart}"

def bench (family : String) (functions diamonds width : Nat) (kernel : Bool)
    (maxTicks : Option Nat := none) : Elab.Command.CommandElabM Unit := do
  let some memory := benchInput family functions diamonds width
    | throwError "could not construct {family} benchmark memory"
  let verdict := mkApp4 (mkConst ``accepted) (toExpr family) (toExpr functions) (toExpr diamonds) (toExpr width)
  let size := if family == "cfg" then max 2 diamonds else diamonds
  measure s!"{family},{functions},{size},{width}" memory runBenchSSA verdict kernel maxTicks

open ConcreteChecks.SSARenaming StageInterfaceControls.EntryReentry in
private def registeredInput (fixture : String) : Option (EarlyMem slice0 profile) :=
  match fixture with
  | "destructure" => some destructureInput
  | "residual" => some residualInput
  | "edge" => some edgeInput
  | "entry-reentry" => some (workFixture profile.maxSSAWork)
  | _ => none

def registeredAccepted (fixture : String) : Bool :=
  ((registeredInput fixture).map fun memory =>
    (ConcreteChecks.SSARenaming.edge.run memory).isOk).getD false

def benchRegistered (fixture : String) (kernel : Bool) : Elab.Command.CommandElabM Unit := do
  let some memory := registeredInput fixture
    | throwError "unknown registered fixture {fixture}"
  measure s!"{fixture},,," memory ConcreteChecks.SSARenaming.edge.run
    (mkApp (mkConst ``registeredAccepted) (toExpr fixture)) kernel

/-! ## The benchmark table in `docs/compiler/STAGE_INTERFACES.md`

`main` computes the checker ticks of every row of the table (the family, the size, and the
benchmark input) and of the sentence naming the 160-function benchmark's ticks, from the
registered producer and the renaming checker (`checkProducerRenaming`). With `--write PATH` it rewrites them in the document
at `PATH`; with `--check PATH` it exits 1 if they differ. Run it with
`lake lean scripts/proofs/ssa_cert_bench.lean -- --run scripts/proofs/ssa_cert_bench.lean
--check docs/compiler/STAGE_INTERFACES.md`. -/

/-- The table's rows: the family's name in the table, the size, and the benchmark input
(`benchInput`'s family, functions, diamonds or chain blocks, and live-root width). -/
private def tableRows : List (String × Nat × String × Nat × Nat × Nat) :=
  ([4, 32, 64, 128, 160].map fun n => ("Functions", n, "functions", n, 2, 4)) ++
    ([32, 64, 128, 256].map fun n => ("CFG chain", n, "cfg", 1, n, 1))

/-- The function count of the benchmark the gate (`ssa_work_budget.sh`) and the sentence name. -/
private def gatedFunctions := 160

/-- `n` in decimal, with a comma between each group of three digits. -/
private def grouped (n : Nat) : String :=
  let digits := (toString n).toList
  let rec go : List Char → List Char
    | a :: b :: c :: d :: rest => a :: b :: c :: ',' :: go (d :: rest)
    | short => short
  String.ofList (go digits.reverse).reverse

/-- The number `s` writes as `grouped` writes it (digits in groups of three from the right, separated
by commas, no leading zero), if any: an empty or comma-only value, a misplaced comma, a leading zero
and any other character are refused. -/
private def ungrouped (s : String) : Option Nat := do
  let n ← (String.ofList (s.toList.filter (· != ','))).toNat?
  if grouped n == s then some n else none

/-- The tick cell of `line` if it is the canonical row of `name` and `size`
(`| name | size | ticks |`, the ticks as `grouped` writes them), else `none`. -/
private def rowTicks (name : String) (size : Nat) (line : String) : Option Nat := do
  let start := s!"| {name} | {size} | "
  unless line.startsWith start && line.endsWith " |" do none
  let cell := String.ofList ((line.toList.drop start.length).dropLast.dropLast)
  unless line == start ++ cell ++ " |" do none
  ungrouped cell

private def ticksOf (family : String) (functions diamonds width : Nat) : Except String Nat := do
  let some memory := benchInput family functions diamonds width
    | throw s!"could not construct {family} {functions} {diamonds} {width}"
  let .ok (ssa, _) := runBenchSSA memory
    | throw s!"registered SSA producer refused {family} {functions} {diamonds} {width}"
  let some spent := checkerTicks memory ssa
    | throw s!"renaming checker refused {family} {functions} {diamonds} {width}"
  return spent

private def tableHeader := "| Family | Size | Checker ticks |"
private def tableRule := "| --- | ---: | ---: |"
private def sentencePrefix := s!"The {gatedFunctions}-function benchmark uses"
private def sentenceSuffix := " ticks"

/-- `text` with the table's tick column from `rows` (each row's family name, size and ticks) and
the sentence's ticks from `gated`. The table is read whole: every line after its rule up to the first
blank line or the end of the text (where a Markdown table ends; a line without a pipe there is
still a row). Refuses a document without exactly one table header followed by its rule and then
exactly one canonical row (`rowTicks`) per element of `rows`, with the same family names and sizes in
the same order, so an extra, missing, reordered or compact row (`|Functions|161|99|`) is refused;
or without exactly one occurrence of `sentencePrefix`, followed by a space or a line break, a number
as `grouped` writes it (`ungrouped`), and `sentenceSuffix`. -/
private def rewrite (text : String) (rows : List (String × Nat × Nat)) (gated : Nat) :
    Except String String := do
  let lines := text.splitOn "\n"
  let headers := (List.range lines.length).filter fun i => lines[i]! == tableHeader
  let [header] := headers
    | throw s!"expected one line {tableHeader.quote}, found {headers.length}"
  unless lines[header + 1]? == some tableRule do
    throw s!"expected {tableRule.quote} after the table header"
  let start := header + 2
  let old := (lines.drop start).takeWhile fun line => !line.all Char.isWhitespace
  unless old.length == rows.length do
    throw s!"the table has {old.length} rows, expected {rows.length}"
  for (line, (name, size, _)) in old.zip rows do
    unless (rowTicks name size line).isSome do
      throw s!"expected the row {s!"| {name} | {size} | <ticks> |".quote}, found {line.quote}"
  let fresh := rows.map fun (name, size, ticks) => s!"| {name} | {size} | {grouped ticks} |"
  let lines := lines.take start ++ fresh ++ lines.drop (start + rows.length)
  let text := "\n".intercalate lines
  let [before, after] := text.splitOn sentencePrefix
    | throw s!"expected {sentencePrefix.quote} once, found it {(text.splitOn sentencePrefix).length - 1} times"
  let some space := after.front? | throw s!"expected the ticks after {sentencePrefix.quote}"
  unless space == ' ' || space == '\n' do
    throw s!"expected a space or a line break after {sentencePrefix.quote}"
  let number :: rest@(_ :: _) := (after.drop 1).toString.splitOn sentenceSuffix
    | throw s!"expected {sentenceSuffix.quote} after {sentencePrefix.quote}"
  unless (ungrouped number).isSome do
    throw s!"expected the ticks after {sentencePrefix.quote}, found {number.quote}"
  return s!"{before}{sentencePrefix}{space}{grouped gated}{sentenceSuffix}{sentenceSuffix.intercalate rest}"

/-! Controls, on a two-row table: the canonical document is rewritten; each of the others is refused
for the one defect it plants. -/

private def controlRows : List (String × Nat × Nat) := [("Functions", 4, 1234), ("CFG chain", 32, 5)]

private def controlDoc (rows sentence : String) : String :=
  s!"text\n\n{tableHeader}\n{tableRule}\n{rows}\nmore\n\n{sentencePrefix} {sentence}{sentenceSuffix}.\n"

private def rewritten (rows sentence : String) : Option String :=
  match rewrite (controlDoc rows sentence) controlRows 1000 with
  | .ok text => some text
  | .error _ => none

private def canonicalRows := "| Functions | 4 | 1 |\n| CFG chain | 32 | 0 |\n"

#guard rewritten canonicalRows "7" ==
  some (controlDoc "| Functions | 4 | 1,234 |\n| CFG chain | 32 | 5 |\n" "1,000")
-- A compact extra row, an extra line without a pipe, a missing row and a compact row in place.
#guard rewritten (canonicalRows ++ "|Functions|161|99|\n") "7" == none
#guard rewritten (canonicalRows ++ "Functions 161\n") "7" == none
#guard rewritten "| Functions | 4 | 1 |\n" "7" == none
#guard rewritten "|Functions|4|1|\n| CFG chain | 32 | 0 |\n" "7" == none
-- Tick cells and sentence values that are not a number as `grouped` writes it.
#guard rewritten "| Functions | 4 | , |\n| CFG chain | 32 | 0 |\n" "7" == none
#guard rewritten "| Functions | 4 | 01 |\n| CFG chain | 32 | 0 |\n" "7" == none
#guard rewritten canonicalRows "," == none
#guard rewritten canonicalRows ",,," == none
#guard rewritten canonicalRows "1,0" == none
#guard rewritten canonicalRows "1000" == none

end Concrete.Validation.SSACertBench

open Concrete.Validation.SSACertBench in
def main (args : List String) : IO UInt32 := do
  let (write, path) ← match args with
    | ["--write", path] => pure (true, path)
    | ["--check", path] => pure (false, path)
    | _ =>
      IO.eprintln "usage: --write PATH | --check PATH"
      return 2
  let mut rows := #[]
  let mut gatedTicks := none
  for (name, size, family, functions, diamonds, width) in tableRows do
    let ticks ← IO.ofExcept (ticksOf family functions diamonds width |>.mapError IO.userError)
    rows := rows.push (name, size, ticks)
    if family == "functions" && functions == gatedFunctions then gatedTicks := some ticks
  let some gated := gatedTicks
    | throw (IO.userError s!"the table has no {gatedFunctions}-function row")
  let text ← IO.FS.readFile path
  let updated ← IO.ofExcept (rewrite text rows.toList gated |>.mapError IO.userError)
  if write then
    if updated != text then IO.FS.writeFile path updated
    IO.println s!"wrote {rows.size} rows and the {gatedFunctions}-function sentence to {path}"
    return 0
  if updated == text then
    IO.println s!"ok   {path}: the benchmark table and the {gatedFunctions}-function sentence match the checker"
    return 0
  IO.eprintln s!"{path}: the benchmark table or the {gatedFunctions}-function sentence differs from the \
    checker; regenerate with --write. Expected rows:"
  for (name, size, ticks) in rows do IO.eprintln s!"| {name} | {size} | {grouped ticks} |"
  IO.eprintln s!"and {grouped gated} ticks for the {gatedFunctions}-function benchmark"
  return 1
