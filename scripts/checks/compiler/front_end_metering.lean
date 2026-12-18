import Concrete.CheckAnswer

/-!
# Controls of the front end's metering audit

`scripts/checks/compiler/ssa_metering.lean` ("The front end's compiled code") checks the code the compiler
builds for the charged front end. This program runs it: once on the tree, where it must pass, and once on
each planted fault, where it must fail with exactly one error, the planted one; a positive control must pass.

* Planted functions, appended after the audit's text (`plants`): a driver that runs an unmetered
  definition, an unreviewed loop, a toolchain walk, and one fault of each kind the charge audit reports.
  Among them are the shapes of round 5 that the audit's allow-list refuses: a charge given to
  `Function.const`, a charge captured by a closure that never runs, a charge applied to a function value, a
  charge given to an operation of `WorkM`'s instance that is not listed (`<$>`), a charge given to code
  without a definition (`@[extern]`), a charge given to a function whose `@[implemented_by]` code drops it,
  and a new loop of `WorkLoop.run` whose step is not listed, is a lambda, or is an unlisted function given in
  a closure. Then the carriers of round 6: a charge given to a local polymorphic `pick` (Claude), a thunk
  given to the toolchain's `id`, a closure that captures a charge applied to one of its two arguments, a
  bundle whose charged function is projected out, and a case analysis of a type whose constructor holds a
  thunk.
* Text that no longer compiles (`unwritable`): the reviewers' walk at each token whose charge
  `WorkLoop.Total.thread` handed on with the walk's result and `Function.const` then dropped. `Total` is
  deleted, so no code is handed a loop's total.
* Planted modules (`mutations`): a copy of `Concrete/LexWork.lean` or `Concrete/LexWorkBound.lean` changed
  in one place, compiled into a directory of its own that comes first on `LEAN_PATH`, with the modules after
  it that a control names, and the proof lines a control names changed with it. Every other module is the
  tree's. Among them are the reviewers' faults: an uncharged walk in the string loop's step, alone and read
  through a charge's result, also as `result - result`; a walk to the end of the file at each token, whose
  charge the step returns, so the lexer's bound proof refuses it; the walk over each token's lexeme
  (`foldlWork Position.advance pos lexeme`) handed on as a number with its charge dropped (`fun stop _`),
  which the audit refuses; the production spelling rule choosing between its own spelling and the arm before
  ISS-0200 (`rescanSpell`) through a polymorphic `prefer`, through a fallback computed before its thunk,
  through that fallback rule applied to the closure alone and then run (Codex, round 6), through a local
  polymorphic `prefer` (Codex, round 6), or through thunks given to a selector whose parameters are generic
  functions (Claude, round 6), all of which compile with the lexer's bound and are refused by the audit,
  each with its own diagnostic, and, as the positive control, through a fallback computed inside its thunk,
  which passes;
  `rescanSpell` put in the lexer's bounded root with its bound derived from the production arm's, which does
  not prove it (no proof can, `rescan_not_bounded`); and that arm run by the root without the bound, which
  the audit refuses.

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
def plantedConst (cells : List Nat) : ConcreteSpec.WorkM Unit :=
  Function.const _ (pure ()) (Concrete.Lex.lengthWork cells)
def plantedUnusedClosure (cells : List Nat) : ConcreteSpec.WorkM Nat :=
  let counted := Concrete.Lex.lengthWork cells
  let _keep := fun (_ : Unit) => counted
  pure 0
def plantedFunctionValue (run : ConcreteSpec.WorkM Nat → ConcreteSpec.WorkM Nat) (cells : List Nat) :
    ConcreteSpec.WorkM Nat :=
  run (Concrete.Lex.lengthWork cells)
def plantedMap (cells : List Nat) : ConcreteSpec.WorkM Nat := (· + 1) <$> Concrete.Lex.lengthWork cells
@[extern \"planted_extern\"] opaque plantedExtern (counted : ConcreteSpec.WorkM Nat) : Nat
def plantedToExtern (cells : List Nat) : Nat := plantedExtern (Concrete.Lex.lengthWork cells)
def plantedDropImplementation (_counted : ConcreteSpec.WorkM Nat) : ConcreteSpec.WorkM Nat := pure 0
@[implemented_by plantedDropImplementation]
def plantedKeep (counted : ConcreteSpec.WorkM Nat) : ConcreteSpec.WorkM Nat := counted
def plantedImplemented (cells : List Nat) : ConcreteSpec.WorkM Nat := plantedKeep (Concrete.Lex.lengthWork cells)
def plantedSkipStep : (s : List Nat) → ConcreteSpec.WorkM (Concrete.WorkLoop.Next List.length s Unit)
  | [] => pure (.inl ())
  | _ :: rest => pure (.inr ⟨rest, Nat.lt_succ_self _⟩)
def plantedSkip (cells : List Nat) : ConcreteSpec.WorkM Unit := Concrete.WorkLoop.run _ plantedSkipStep cells
def plantedLambdaLoop (cells : List Nat) : ConcreteSpec.WorkM Unit :=
  Concrete.WorkLoop.run List.length (fun
    | [] => pure (.inl ())
    | _ :: rest => pure (.inr ⟨rest, Nat.lt_succ_self _⟩)) cells
def plantedClosureLoop (cells : List Nat) : ConcreteSpec.WorkM Unit :=
  Concrete.WorkLoop.run _ (fun s => plantedSkipStep s) cells
def plantedLocalPick (cells : List Nat) : ConcreteSpec.WorkM Nat :=
  let pick : {α : Type} → α → α → α := fun a _ => a
  pick (pure 0) (Concrete.Lex.lengthWork cells)
def plantedToolchainThunk (cells : List Nat) : ConcreteSpec.WorkM Nat :=
  (id fun (_ : Unit) => Concrete.Lex.lengthWork cells) ()
def plantedPartialCapture (cells : List Nat) : ConcreteSpec.WorkM Nat :=
  let counted := Concrete.Lex.lengthWork cells
  let twice := fun (_ _ : Unit) => counted
  let once := twice ()
  once ()
def plantedOpenBundle (bundle : Concrete.BoundedWork (fun (_ : Nat) => 0) (fun _ => 0)) (n : Nat) :
    ConcreteSpec.WorkM Nat :=
  bundle.work n
inductive PlantedBox where
  | thunk (run : Unit → ConcreteSpec.WorkM Nat)
  | empty
def plantedOpenBox (box : PlantedBox) : ConcreteSpec.WorkM Nat :=
  match box with
  | .thunk run => run ()
  | .empty => pure 0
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
  ("drop-parameter", "#front_end_charges plantedDropParameter", "plantedDropParameter drops a charge (_counted)"),
  -- The reviewers' shapes of round 5 that are not in the lexer, and the other refusals of the allow-list.
  ("const", "#front_end_charges plantedConst", "plantedConst hands a charge to a toolchain function (Function.const)"),
  ("unused-closure", "#front_end_charges plantedUnusedClosure",
    "plantedUnusedClosure captures a charge in a closure that does not run on every path (counted)"),
  ("function-value", "#front_end_charges plantedFunctionValue",
    "plantedFunctionValue hands a charge to a function value (run)"),
  ("map", "#front_end_charges plantedMap",
    "plantedMap hands a charge to an operation that is not listed (ConcreteSpec.WorkM.instMonad [toApplicative, toFunctor, map])"),
  ("extern", "#front_end_charges plantedToExtern",
    "plantedExtern takes a charge into code it has no definition of"),
  ("implemented-by", "#front_end_charges plantedImplemented",
    "plantedDropImplementation drops a charge (_counted)"),
  ("skip-step", "#front_end_loops plantedSkip", "plantedSkip runs the unreviewed loop plantedSkipStep (WorkLoop.run)"),
  ("lambda-step", "#front_end_loops plantedLambdaLoop",
    "plantedLambdaLoop runs a loop whose step is not a named function"),
  -- A step given in a closure that applies it to all its arguments is read as that step, which must be listed.
  ("closure-step", "#front_end_loops plantedClosureLoop",
    "plantedClosureLoop runs the unreviewed loop plantedSkipStep (WorkLoop.run)"),
  -- The carriers of round 6: a value whose type mentions a charge, refused everywhere but a listed flow.
  ("local-pick", "#front_end_charges plantedLocalPick", "plantedLocalPick hands a charge to a local function (pick)"),
  ("toolchain-thunk", "#front_end_charges plantedToolchainThunk",
    "plantedToolchainThunk hands a charge to a toolchain function (id)"),
  ("partial-capture", "#front_end_charges plantedPartialCapture",
    "plantedPartialCapture hands a charge to a partial application (twice)"),
  ("open-bundle", "#front_end_charges plantedOpenBundle",
    "plantedOpenBundle takes a charge apart (projection of bundle)"),
  ("open-box", "#front_end_charges plantedOpenBox", "plantedOpenBox takes a charge apart (cases on box)")]

/-- Text that no longer compiles, because what it uses is deleted, with the one error it must report:
the reviewers' walk at each token whose charge `WorkLoop.Total.thread` handed on with its result and
`Function.const` dropped (round 5), which needs a total that code can hold. -/
def unwritable : List (String × String × String) := [
  ("total-thread", "open ConcreteSpec ConcreteSpec.Surface0 Concrete Concrete.Lex\n" ++
    "def plantedThread (pos : Position) (lexeme : List Nat) : WorkM Position :=\n" ++
    "  WorkLoop.Total.zero.thread (foldlWork Position.advance pos lexeme) fun stop t =>\n" ++
    "  (Function.const WorkLoop.Total WorkLoop.Total.zero t).charge >>= fun _ => pure stop\n",
    "Unknown identifier `WorkLoop.Total.zero.thread`")]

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
  /-- Proof lines in a dependent (`Concrete/Name`) that the planted shape needs changed with it, each present
  exactly once. -/
  dependentProofs : List (String × String × String) := []
  /-- The command must pass: a positive control, whose `diagnostic` is what it shows. -/
  passes : Bool := false
  diagnostic : String
  detail : String := ""

/-- Where the string loop's step pays for a scalar it keeps. -/
def stringArm : String := "    WorkM.charge 1\n    if ForbiddenRaw c then return .inl (.error (.rawForbidden c, consumed))\n"

/-- The arm before ISS-0200. -/
def rescanRule : String :=
  "/-- The string arm before ISS-0200: two walks to the end of the file for each literal. -/\n" ++
  "def rescanSpell : StringSpelling := fun input _ rest => do\n" ++
  "  let whole ← lengthWork input\n" ++
  "  let left ← lengthWork rest\n" ++
  "  let (spelling, _) ← foldTakeWork (fun acc c => c :: acc) (whole - left) [] input\n" ++
  "  WorkM.reverse spelling\n"

/-- The production spelling rule and the arm before ISS-0200 after it, which the spelling controls reorder. -/
def spellRules : String :=
  "/-- The production arm: the scanner has already built the spelling. -/\n" ++
  "@[inline] def consumedSpell : StringSpelling := fun _ taken _ => do\n" ++
  "  WorkM.charge 1\n" ++
  "  return 34 :: taken\n\n" ++ rescanRule

/-- The production rule after `rescanSpell`, choosing between its own spelling and `rescanSpell`'s through
`helper`, which `consumedSpell` calls with `call`. -/
def spellThrough (helper call : String) : String :=
  rescanRule ++ "\n" ++ helper ++ "\n\n/-- The production arm: the scanner has already built the spelling. -/\n" ++
    "@[inline] def consumedSpell : StringSpelling := fun input taken rest =>\n" ++ call ++ "\n"

/-- Where the lexer's bound reads the production rule's charge. -/
def spellBound : String :=
  "                stringScanUnits, consumedSpell, WorkM.charge_cost, List.length_cons] at *\n"

/-- A spelling control's change to that proof: it also unfolds `helper` and its test. -/
def spellBoundThrough (helper : String) : String × String × String :=
  ("Concrete/LexWorkBound", spellBound, spellBound.replace "consumedSpell," s!"consumedSpell, {helper}, ↓reduceIte,")

/-- Where the token loop's step pays for the walk over a token's lexeme. -/
def tokenArm : String := "          let stop ← foldlWork Position.advance pos lexeme\n"

/-- A spelling rule that runs `fallback` only when the fast spelling is not chosen (Codex, round 5). -/
def fallbackHelper : String :=
  "@[noinline] def spellWithFallback (fast : Bool) (taken : List Nat)\n" ++
  "    (fallback : Unit → WorkM (List Nat)) : WorkM (List Nat) :=\n" ++
  "  if fast then do WorkM.charge 1; return 34 :: taken\n" ++
  "  else fallback ()"

/-- The same rule with the fallback first, so that it can be applied to the fallback alone (Codex, round 6). -/
def fallbackFirstHelper : String :=
  "@[noinline] def spellWithFallback (fallback : Unit → WorkM (List Nat))\n" ++
  "    (fast : Bool) (taken : List Nat) : WorkM (List Nat) :=\n" ++
  "  if fast then do WorkM.charge 1; return 34 :: taken\n" ++
  "  else fallback ()"

/-- A polymorphic selector that returns one of its arguments and drops the other. -/
def pickHelper : String :=
  "@[noinline] def pick {α : Type} (fast : Bool) (a b : α) : α :=\n  if fast then a else b"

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
    -- The bound's `omega` fails on the step's added charge, not on some other goal of the module.
    detail := "(lengthWork rest).cost" },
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
  -- Round 5's eager fallback (Codex): a polymorphic selector computes both spellings and keeps the fast one's
  -- charge, so the rescan runs uncharged. Both lexer modules and the bound compile; the audit refuses the
  -- charge given to a generic parameter.
  { name := "prefer", module := "Concrete/LexWork", original := spellRules,
    planted := spellThrough
      "@[noinline] def prefer {α : Type} (fast : Bool) (a b : α) : α :=\n  if fast then a else b"
      "  prefer true (do WorkM.charge 1; return 34 :: taken)\n    (rescanSpell input taken rest)",
    command := "#front_end_charges Concrete.Lex.lexStreamWork",
    dependents := ["Concrete/LexWorkBound"], dependentProofs := [spellBoundThrough "prefer"],
    diagnostic := "Concrete.Lex.consumedSpell hands a charge to a generic parameter (Concrete.Lex.prefer)" },
  -- The same fallback computed before its thunk is built (Codex): the selected branch never runs the
  -- closure, so the rescan's charge is dropped. The audit refuses the captured charge.
  { name := "fallback", module := "Concrete/LexWork", original := spellRules,
    planted := spellThrough fallbackHelper
      "  let spare := rescanSpell input taken rest\n  spellWithFallback true taken (fun _ => spare)",
    command := "#front_end_charges Concrete.Lex.lexStreamWork",
    dependents := ["Concrete/LexWorkBound"], dependentProofs := [spellBoundThrough "spellWithFallback"],
    diagnostic :=
      "Concrete.Lex.consumedSpell captures a charge in a closure that does not run on every path (spare)" },
  -- Round 6 (Codex): the same fallback, its rule applied to the closure alone and then to the rest. The
  -- selected branch never runs the closure; the audit refuses a carrier in a partial application.
  { name := "partial-fallback", module := "Concrete/LexWork", original := spellRules,
    planted := spellThrough fallbackFirstHelper
      "  let spare := rescanSpell input taken rest\n  let choose := spellWithFallback (fun _ => spare)\n  choose true taken",
    command := "#front_end_charges Concrete.Lex.lexStreamWork",
    dependents := ["Concrete/LexWorkBound"], dependentProofs := [spellBoundThrough "spellWithFallback"],
    diagnostic :=
      "Concrete.Lex.consumedSpell hands a charge to a partial application (Concrete.Lex.spellWithFallback)" },
  -- Round 6 (Codex): the polymorphic selector behind a local function, whose parameters are generic. The
  -- audit refuses a carrier given to a local function.
  { name := "local-prefer", module := "Concrete/LexWork", original := spellRules,
    planted := spellThrough pickHelper
      ("  let prefer {α : Type} (a b : α) :=\n    pick (!input.isEmpty) a b\n" ++
        "  prefer (do WorkM.charge 1; return 34 :: taken)\n    (rescanSpell input taken rest)"),
    command := "#front_end_charges Concrete.Lex.lexStreamWork",
    dependents := ["Concrete/LexWorkBound"], dependentProofs := [spellBoundThrough "pick, List.isEmpty_cons, Bool.not_false"],
    diagnostic := "Concrete.Lex.consumedSpell hands a charge to a local function (prefer)" },
  -- Round 6 (Claude): both spellings given as thunks to a selector whose parameters are generic functions
  -- (`Unit → α`), which runs both and keeps one. The audit refuses a carrier given to a generic parameter.
  { name := "thunk-generic", module := "Concrete/LexWork", original := spellRules,
    planted := spellThrough (pickHelper ++ "\n@[noinline] def preferThunk {α : Type} (fast : Bool) " ++
        "(a b : Unit → α) : α :=\n  pick fast (a ()) (b ())")
      ("  preferThunk true (fun _ => do WorkM.charge 1; return 34 :: taken)\n" ++
        "    (fun _ => rescanSpell input taken rest)"),
    command := "#front_end_charges Concrete.Lex.lexStreamWork",
    dependents := ["Concrete/LexWorkBound"], dependentProofs := [spellBoundThrough "preferThunk, pick"],
    diagnostic := "Concrete.Lex.consumedSpell hands a charge to a generic parameter (Concrete.Lex.preferThunk)" },
  -- Positive: the fallback computed inside its thunk, which runs only when it is chosen, passes.
  { name := "fallback-thunk", module := "Concrete/LexWork", original := spellRules,
    planted := spellThrough fallbackHelper
      "  spellWithFallback true taken (fun _ => rescanSpell input taken rest)",
    command := "#front_end_charges Concrete.Lex.lexStreamWork",
    dependents := ["Concrete/LexWorkBound"], dependentProofs := [spellBoundThrough "spellWithFallback"],
    passes := true,
    diagnostic := "a fallback computed inside its thunk passes" },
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
  for (name, text, diagnostic) in unwritable do
    let file := s!"{work}/unwritable-{name}.lean"
    IO.FS.writeFile file (header ++ text)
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
      let text ← IO.FS.readFile s!"{dependent}.lean"
      let mut changed := text
      for (module, original, replacement) in mutation.dependentProofs do
        if module == dependent then
          unless (text.splitOn original).length == 2 && original != replacement do
            fail s!"control {mutation.name}: the text it changes is not in {dependent}.lean exactly once"
          changed := changed.replace original replacement
      IO.FS.writeFile s!"{root}/{dependent}.lean" changed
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
      let ran ← lean leanPath root fixture
      if mutation.passes then
        unless ran.exitCode == 0 && errors (ran.stdout ++ ran.stderr) == [] do
          fail s!"control {mutation.name}: expected to pass:\n{ran.stdout}{ran.stderr}"
        IO.println s!"ok   front end metering control {mutation.name}: {mutation.diagnostic}"
      else expectOne mutation.name ran mutation.diagnostic

end FrontEndMeteringControls

def main (args : List String) : IO UInt32 := FrontEndMeteringControls.main args
