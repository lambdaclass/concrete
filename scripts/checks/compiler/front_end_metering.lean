import Concrete.CheckAnswer

/-!
# Controls of the front end's metering audit

`scripts/checks/compiler/ssa_metering.lean` ("The front end's compiled code") checks the code the compiler
builds for the charged front end. This program runs it: once on the tree, where it must pass, and once on
each planted fault, where it must fail with exactly one error, the planted one.

* Planted functions, appended after the audit's text: a driver that runs an unmetered definition, an
  unreviewed loop, a toolchain walk, and one fault of each kind the charge audit reports (`plants`).
* Planted modules: a copy of `Concrete/LexWork.lean`, `Concrete/LexWorkBound.lean` or
  `Concrete/ElaborationWork.lean` changed in one place, compiled into a directory of its own that comes
  first on `LEAN_PATH` (`mutations`), with the modules after it that a control names. Every other module is
  the tree's. Among them are the reviewers' faults: an uncharged walk in the string loop's step, alone and
  read through a charge's result, also as `result - result`; a walk to the end of the file at each token,
  whose charge the step cannot drop, so the lexer's bound proof refuses it; that walk's total handed on
  as a number and dropped (`fun stop _`), and the elaborator's own total dropped the same way, which the
  audit refuses; the string arm before ISS-0200 (`rescanSpell`) put in the lexer's bounded root with its
  bound derived from the production arm's, which does not prove it (no proof can, `rescan_not_bounded`);
  and that arm run by the root without the bound, which the audit refuses.

Usage: `lake lean scripts/checks/compiler/front_end_metering.lean -- --run
scripts/checks/compiler/front_end_metering.lean WORK`, from the workspace, with `WORK` a new directory for the
fixtures. It builds the modules it reads first. A control's wrong outcome is the check's verdict
(answer 1, `Concrete.CheckAnswer`); a failed build or an unreadable file is a tool's failure.
-/

open Concrete.CheckAnswer

namespace FrontEndMeteringControls

def audit : String := "scripts/checks/compiler/ssa_metering.lean"

/-- The modules the fixtures import, built before they run. -/
def modules : List String :=
  ["Concrete.Native.DevCli", "Concrete.Memory.SSARenamingCheck.Program", "Concrete.SSA.ZSTErasure.Discovery",
    "Concrete.LexWork", "Concrete.LexWorkBound", "Concrete.ElaborationWork"]

/-- The definitions the planted controls name, after the audit's text. -/
def plantedDefinitions : String := "
open Concrete.Interfaces ConcreteSpec.StageInterface

def plantedScanner (bytes : List UInt8) := Concrete.Lex.checkSource bytes
def plantedElaborator := @Concrete.IntegratedCore.elaborate
def plantedParserEntry := @parserEntry
def plantedRegistryParser {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (stream : TokenStream) := (registry passes).parser.run stream
def plantedLoop : List Nat → Nat → Nat
  | [], count => count
  | _ :: rest, count => plantedLoop rest (count + 1)
def plantedWalk (cells : List Nat) : Nat := cells.length
def plantedResult (cells : List Nat) : Nat := (Concrete.Lex.lengthWork cells).result
def plantedCost (cells : List Nat) : Nat := (Concrete.Lex.lengthWork cells).cost
def plantedFinish (cells : List Nat) : Nat := (Concrete.Lex.lengthWork cells).finish
def plantedCases (cells : List Nat) : Nat :=
  ConcreteSpec.WorkM.casesOn (motive := fun _ => Nat) (Concrete.Lex.lengthWork cells) fun count _ => count
def plantedExit (source : Source) := Concrete.Lex.lexStreamBounded.run source
def plantedHeld (cells : List Nat) : Nat := [Concrete.Lex.lengthWork cells].length
def plantedDrop (cells : List Nat) : Nat :=
  let _counted := Concrete.Lex.lengthWork cells
  0
def plantedDropParameter (_counted : ConcreteSpec.WorkM Nat) : Nat := 0
"

/-- A command after the planted definitions, and the one error it must report. -/
def plants : List (String × String × String) := [
  ("scanner", "#front_end_driver plantedScanner", "plantedScanner runs Concrete.Lex.checkSource"),
  ("elaborator", "#front_end_driver plantedElaborator", "fromTree runs ConcreteSpec.StageGrammar.decodeSurface0"),
  ("parser-entry", "#front_end_driver plantedParserEntry", "runs ConcreteSpec.StageGrammar.ParserEngine.run"),
  ("registry-parser", "#front_end_driver plantedRegistryParser", "reads the registry's parser"),
  ("loop", "#front_end_loops plantedLoop", "plantedLoop runs the unreviewed loop plantedLoop"),
  ("walk", "#front_end_loops plantedWalk", "plantedWalk calls List.lengthTR"),
  ("result", "#front_end_charges plantedResult", "plantedResult reads the result of a charge (WorkM.result)"),
  ("cost", "#front_end_charges plantedCost", "plantedCost reads the cost of a charge (WorkM.cost)"),
  ("finish", "#front_end_charges plantedFinish", "plantedFinish leaves a charge (WorkM.finish)"),
  ("cases", "#front_end_charges plantedCases", "plantedCases takes a charge apart (cases on WorkM)"),
  ("exit", "#front_end_charges plantedExit",
    "plantedExit leaves a charge outside a root (Concrete.BoundedWork.run)"),
  ("held", "#front_end_charges plantedHeld", "plantedHeld holds a charge as data"),
  ("drop", "#front_end_charges plantedDrop", "plantedDrop drops a charge (_counted)"),
  ("drop-parameter", "#front_end_charges plantedDropParameter", "plantedDropParameter drops a charge (_counted)")]

/-- A module changed in one place. `command` runs after the audit's text on the changed module; with no
command, compiling the module, or else the last of its `dependents`, must fail with `diagnostic`. -/
structure Mutation where
  name : String
  module : String
  original : String
  planted : String
  command : Option String
  /-- Proof lines in the same module that the planted shape needs changed with it, each one present
  exactly once, so that the planted module compiles and only the audit can refuse it. -/
  proofs : List (String × String) := []
  /-- Modules compiled after the changed one, against it; with no command, the last must fail. -/
  dependents : List String := []
  diagnostic : String
  detail : String := ""

/-- Where the string loop's step pays for a scalar it keeps. -/
def stringArm : String := "    WorkM.charge 1\n    if ForbiddenRaw c then return .inl (.error (.rawForbidden c, consumed))\n"

/-- Where the token loop's step pays for the walk over a token's lexeme. -/
def tokenArm : String := "          let stop ← foldlWork Position.advance pos lexeme\n"

def mutations : List Mutation := [
  -- An uncharged walk to the end of the file at each scalar of a string, which every theorem accepts.
  { name := "string-walk", module := "Concrete/LexWork", original := stringArm,
    planted := stringArm.replace "WorkM.charge 1" "WorkM.charge (1 + input.length - input.length)",
    command := "#front_end_loops Concrete.Lex.lexStreamWork",
    diagnostic := "Concrete.Lex.stringLoop calls List.lengthTR" },
  -- The same walk through the charged loop, its charge dropped by reading the result.
  { name := "string-result", module := "Concrete/LexWork", original := stringArm,
    planted := stringArm.replace "WorkM.charge 1" "WorkM.charge (1 + 0 * (lengthWork input).result)",
    command := "#front_end_charges Concrete.Lex.lexStreamWork",
    diagnostic := "Concrete.Lex.stringStep reads the result of a charge (WorkM.result)" },
  { name := "string-result-difference", module := "Concrete/LexWork", original := stringArm,
    planted := stringArm.replace "WorkM.charge 1"
      "WorkM.charge (1 + (lengthWork input).result - (lengthWork input).result)",
    command := "#front_end_charges Concrete.Lex.lexStreamWork",
    diagnostic := "Concrete.Lex.stringStep reads the result of a charge (WorkM.result)" },
  -- The reviewers' walk to the end of the file at each token. In a step, the walk's charge is in the loop's
  -- total whatever the step does with its count, so the lexer's linear bound no longer holds.
  { name := "token-walk", module := "Concrete/LexWork", original := tokenArm,
    planted := "          let _extra ← lengthWork rest\n" ++ tokenArm,
    command := none, dependents := ["Concrete/LexWorkBound"],
    diagnostic := "Concrete/LexWorkBound.lean",
    detail := "omega could not prove the goal" },
  -- The token's walk handed on as a number, its total dropped (`fun stop _`): the audit refuses the total
  -- given to code as a number.
  { name := "token-thread", module := "Concrete/LexWork",
    original := tokenArm ++ "          return .inr ⟨(fuel, rest, stop, false, .token value (pos.span stop fileId) :: acc), Nat.lt_succ_self _⟩\n",
    planted := "          WorkM.thread 0 (foldlWork Position.advance pos lexeme) fun stop _ =>\n" ++
      "          pure (.inr ⟨(fuel, rest, stop, false, .token value (pos.span stop fileId) :: acc), Nat.lt_succ_self _⟩)\n",
    -- The result proof reads the step through `WorkM.thread` instead of `bind`.
    proofs := [("              simp only [work_bind_result, work_pure_result, foldlWork_result, Sum.elim_inr]\n",
      "              simp only [WorkM.thread_eq, work_pure_result, foldlWork_result, Sum.elim_inr]\n")],
    command := "#front_end_charges Concrete.Lex.lexStreamWork",
    diagnostic := "Concrete.Lex.tokensStep hands a charge's total to its code as a number (WorkM.thread)" },
  -- The loop that makes its own call drops the total the product's charge was added to (`fun rhs _`), and
  -- goes on with the one before it.
  { name := "sum-total", module := "Concrete/ElaborationWork",
    original := "      (spent.add 8).thread (decodeProductWork rhsProd) fun rhs spent =>\n",
    planted := "      (spent.add 8).thread (decodeProductWork rhsProd) fun rhs _ =>\n",
    -- The charge is smaller, so the bound still holds; the proof only stops adding the dropped units.
    proofs := [("    simp only [work_bind_cost, WorkLoop.Total.charge_cost, WorkLoop.Total.add_units, work_pure_cost]\n" ++
        "    omega\n  case case10 =>",
      "    simp only [work_bind_cost, WorkLoop.Total.charge_cost, work_pure_cost]\n    omega\n  case case10 =>"),
      ("Nat.le_trans (work _).2 (by simp only [WorkLoop.Total.add_units]; omega)⟩",
        "Nat.le_trans (work _).2 (by omega)⟩")],
    command := "#front_end_charges Concrete.ElaborationWork.elaborateRun",
    diagnostic := "Concrete.ElaborationWork.decodeSumTailWork drops a charge" },
  -- The arm before ISS-0200 in the lexer's bounded root, its bound proved from the production arm's: the
  -- production arm's charge says nothing of this arm's. No proof can take its place: some file costs this
  -- arm more than the bound allows (`rescan_not_bounded`, from `rescan_unbounded`).
  { name := "rescan-bounded", module := "Concrete/LexWorkBound",
    original := "  ⟨lexStreamWork, lexStreamWork_result, lexStreamWork_cost⟩\n",
    planted := "  ⟨lexStreamWith rescanSpell rescanSpell_exact, lexStreamWith_result rescanSpell_exact,\n" ++
      "    fun source => by have := lexStreamWork_cost source; omega⟩\n",
    command := none,
    diagnostic := "omega could not prove the goal",
    detail := "c := ↑(lexStreamWith rescanSpell rescanSpell_exact source).cost" },
  -- That arm run by the root without the bound, proved equal to `lexStream`: the audit refuses it.
  { name := "rescan-root", module := "Concrete/LexWorkBound",
    original := "  lexStreamBounded.run source\n\n@[csimp] theorem lexStream_eq_run : @lexStream = @lexStreamRun := lexStreamBounded.run_eq.symm\n",
    planted := "  (lexStreamWith rescanSpell rescanSpell_exact source).finish\n\n@[csimp] theorem lexStream_eq_run : @lexStream = @lexStreamRun :=\n  funext fun source => (lexStreamWith_result rescanSpell_exact source).symm\n",
    command := "#front_end_charges Concrete.Lex.lexStreamRun",
    diagnostic := "Concrete.Lex.lexStreamRun leaves a charge (WorkM.finish)" }]

/-- Run a tool; a failure to start it is a tool's failure. -/
def tool (cmd : String) (args : Array String) (env : Array (String × Option String) := #[]) :
    IO IO.Process.Output :=
  IO.Process.output { cmd, args, env }

/-- The error lines Lean printed. -/
def errors (output : String) : List String :=
  (output.splitOn "\n").filter fun line => (line.splitOn ": error").length > 1

/-- Lean on `file`, with `prefixPath` before the workspace's `LEAN_PATH`. -/
def lean (leanPath prefixPath file : String) (extra : Array String := #[]) : IO IO.Process.Output :=
  tool "lean" (#["-DwarningAsError=true", "-DautoImplicit=false"] ++ extra ++ #[file])
    #[("LEAN_PATH", some (if prefixPath.isEmpty then leanPath else prefixPath ++ ":" ++ leanPath))]

/-- The run failed with exactly one error, whose line says `diagnostic` and whose message says `detail`. -/
def expectOne (name : String) (ran : IO.Process.Output) (diagnostic : String) (detail : String := "") :
    Check Unit := do
  let output := ran.stdout ++ ran.stderr
  match errors output with
  | [line] =>
    if ran.exitCode == 1 && (line.splitOn diagnostic).length > 1 &&
        (detail.isEmpty || (output.splitOn detail).length > 1) then
      IO.println s!"ok   front end metering control {name}: {diagnostic}"
    else fail s!"control {name}: expected only \"{diagnostic}\" (status {ran.exitCode}):\n{output}"
  | _ => fail s!"control {name}: expected only \"{diagnostic}\" (status {ran.exitCode}):\n{output}"

/-- A directory whose `Concrete` holds the tree's built files, linked, except those of `module`
(`Concrete/Name`), which a control compiles there: Lean takes every module of a package from the first
`LEAN_PATH` entry that has the package's directory. -/
def shadow (root : String) (modules : List String) : IO Unit := do
  let stems ← modules.mapM fun module => do
    let stem := (module.drop "Concrete/".length).toString
    unless module.startsWith "Concrete/" && !stem.contains '/' do
      throw (IO.userError s!"{module} is not a module directly under Concrete")
    pure stem
  let built := (← IO.currentDir) / ".lake" / "build" / "lib" / "lean" / "Concrete"
  let entries ← built.readDir
  let linked := entries.filter (fun entry => !stems.any (entry.fileName.startsWith <| · ++ ".")) |>.map (·.path.toString)
  IO.FS.createDirAll s!"{root}/Concrete"
  let ran ← tool "ln" (#["-s"] ++ linked ++ #[s!"{root}/Concrete/"])
  unless ran.exitCode == 0 do throw (IO.userError s!"linking the built tree failed:\n{ran.stderr}")

def main (args : List String) : IO UInt32 := check do
  let [work] := args | throwThe IO.Error (IO.userError "usage: front_end_metering.lean WORK")
  -- The controls link the built tree into `work`; they write into no directory they did not create.
  if ← System.FilePath.pathExists work then
    throwThe IO.Error (IO.userError s!"{work} exists: the controls need a new directory")
  IO.FS.createDirAll work
  let built ← tool "lake" (#["build"] ++ modules.toArray)
  unless built.exitCode == 0 do
    throwThe IO.Error (IO.userError s!"lake build failed:\n{built.stdout}{built.stderr}")
  let leanPath := (← tool "lake" #["env", "printenv", "LEAN_PATH"]).stdout.trimAscii.toString
  if leanPath.isEmpty then throwThe IO.Error (IO.userError "lake env gave no LEAN_PATH")
  let auditText ← IO.FS.readFile audit
  let header := String.join (modules.map (s!"import {·}\n"))
  -- The tree passes.
  let positive := s!"{work}/positive.lean"
  IO.FS.writeFile positive (header ++ auditText ++ "\n#front_end_metering\n")
  let ran ← lean leanPath "" positive
  unless ran.exitCode == 0 && errors (ran.stdout ++ ran.stderr) == [] do
    fail s!"the front end metering audit fails on the tree:\n{ran.stdout}{ran.stderr}"
  IO.println "ok   the compiled front end runs the bounded roots, drops no charge and makes no unreviewed walk"
  for (name, command, diagnostic) in plants do
    let file := s!"{work}/plant-{name}.lean"
    IO.FS.writeFile file (header ++ auditText ++ plantedDefinitions ++ "\n" ++ command ++ "\n")
    expectOne name (← lean leanPath "" file) diagnostic
  for mutation in mutations do
    let source ← IO.FS.readFile s!"{mutation.module}.lean"
    let mut planted := source
    for (original, replacement) in (mutation.original, mutation.planted) :: mutation.proofs do
      unless (source.splitOn original).length == 2 && original != replacement do
        fail s!"control {mutation.name}: the text it changes is not in {mutation.module}.lean exactly once"
      planted := planted.replace original replacement
    let root := s!"{work}/mutation-{mutation.name}"
    shadow root (mutation.module :: mutation.dependents)
    let compile (module : String) : IO IO.Process.Output :=
      lean leanPath root s!"{root}/{module}.lean" #[s!"--root={root}", "-o", s!"{root}/{module}.olean"]
    IO.FS.writeFile s!"{root}/{mutation.module}.lean" planted
    let mut compiled ← compile mutation.module
    for dependent in mutation.dependents do
      unless compiled.exitCode == 0 do
        fail s!"control {mutation.name}: a module before {dependent} does not compile:\n{compiled.stdout}{compiled.stderr}"
      IO.FS.writeFile s!"{root}/{dependent}.lean" (← IO.FS.readFile s!"{dependent}.lean")
      compiled ← compile dependent
    match mutation.command with
    | none => expectOne mutation.name compiled mutation.diagnostic mutation.detail
    | some command =>
      unless compiled.exitCode == 0 do
        fail s!"control {mutation.name}: the planted module does not compile:\n{compiled.stdout}{compiled.stderr}"
      -- Only the planted module and the modules the audit's own probes need, all built from the tree.
      let imports := [modules[1]!, modules[2]!, mutation.module.replace "/" "."]
      let fixture := s!"{root}/audit.lean"
      IO.FS.writeFile fixture (String.join (imports.map (s!"import {·}\n")) ++ auditText ++ "\n" ++ command ++ "\n")
      expectOne mutation.name (← lean leanPath root fixture) mutation.diagnostic

end FrontEndMeteringControls

def main (args : List String) : IO UInt32 := FrontEndMeteringControls.main args
