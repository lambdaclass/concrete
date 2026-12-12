import Lean.Elab.Frontend

/-! The judge of slice 1's waiver mutation controls (R-0499; `waiver_cases` in
`scripts/checks/compiler/refusal_mutation_controls.py`), decided from the elaborated environment.

`lean --run scripts/checks/compiler/waiver_kill.lean FILE [--record PATH | --reference PATH]
[-Dkey=value ...] -- [THEOREM ...]` elaborates the Lean file `FILE` command by command under the
given options, against the modules its header imports (the mutated workspace under `LEAN_PATH`),
as the module `WaiverKillProbe`. The options are read as `lean` reads them: an
option no module registers, a value of the wrong type and an option given twice are refused.
Each named `THEOREM` is a targeted control. Lean's parser locates its command, which must be
`theorem NAME : P = true := BODY` with at most a doc comment and no binders. No step matches the
file's text: commands, statements and proofs are the parser's syntax trees, and every verdict is
read from the environment.

Each targeted control's negation twin `theorem NAME.negation : P = false := BODY` (the statement's
syntax `P` and the proof's syntax `BODY` reused unchanged) is elaborated in isolation: in the
command state the control's own command started from (the imports and every command before it, in
its scope), with an empty message log. The command state is the whole of what a command can read
(its environment, scopes and options), so the twin sees the imports and exactly the declarations
before the control, among them all it can depend on. The statement `P = true` is elaborated there
again, after the twin. That state is then discarded: neither the twin nor anything elaborating it
added is seen by the control's own command or by any later command. Later commands start from the
state the control's own command left; the judge's elaboration of the statement to judge the
control as written is discarded too.

A targeted control is refuted when
- the statement `P = true` elaborates to `@Eq Bool P true` with `P` closed;
- the control as written fails: its command reports an error, or its theorem is absent or depends
  on an axiom outside `propext`, `Classical.choice` and `Quot.sound` (a failed proof leaves
  `sorryAx`); a theorem it declares has exactly the elaborated statement as its type;
- in isolation, its twin is a theorem, its command reports no error, its type is exactly
  `@Eq Bool P' false` for the expression `P'` that `P = true` elaborates to there, and it depends
  on no axiom outside `propext`, `Classical.choice` and `Quot.sound`.
The kernel then has a proof that `P` is `false`, so `P = true` fails for that reason.

`--record PATH` takes no targets: when the judge accepts the file it writes the constants the file
added, with its imports, to `PATH` (an `.olean`-format module record). This is the unmutated
module's record: its run against the unmutated workspace. Lake's own `.olean` is not the reference:
Lake elaborates with `Elab.async` and the judge without it, and the unmutated control modules'
`.olean` files hold `_proof_` and matcher constants that the judge's elaboration of the same
source does not.
With `--reference PATH` (such a record), every untargeted declaration must elaborate as it did
there. The untargeted constants are those the file adds except those the targeted controls'
commands add. Each must be in the reference with the same kind, universe parameters and type, and,
unless it is a theorem, the same value (theorems are compared by statement: a proof may unfold a
mutated definition). Every constant of the reference must be untargeted in the file, or added by a
targeted command, or named under a targeted theorem, or a name Lean reserves (realized on demand,
such as an equation lemma). The reference must import exactly what the file's header imports.

Exit 0: every targeted control is refuted (with no targets: the file reports no error), no command
but the targeted ones reports an error, every untargeted declaration depends on no axiom outside
those three, and, with a reference, every untargeted declaration elaborates as there. Exit 3: the
file elaborates but some control is not refuted, or something else fails; each reason is printed.
Exit 2: the judge cannot read its input (an unreadable file or reference, a record with targets,
a header that does not import, a malformed option, a target that is not exactly one such
theorem). -/

open Lean Elab Command

namespace WaiverKill

/-- The axioms a control may depend on. -/
def allowed : List Name := [``propext, ``Classical.choice, ``Quot.sound]

/-- Whether the constant `name` depends on no axiom outside `allowed`. -/
def clean (name : Name) : CommandElabM Bool := do
  return (← collectAxioms name).all allowed.contains

/-- The judge's refusal to read its input. -/
def unreadable {α : Type} (why : String) : IO α := throw (IO.userError s!"waiver_kill: {why}")

/-- A targeted control's command, read by Lean's parser: `theorem NAME : P = true := BODY` with at
most a doc comment and no binders. -/
structure Control where
  id : Ident
  statement : Term
  lhs : Term
  body : TSyntax ``Parser.Command.declVal

/-- The command as a `Control`, if it has that shape. -/
def control? (cmd : Syntax) : CommandElabM (Option Control) := do
  let `(command| $[$_:docComment]? theorem $id:ident : $statement:term $body:declVal) := cmd
    | return none
  let `($lhs = $rhs) := statement | return none
  unless rhs.raw.isIdent && rhs.raw.getId == `true do return none
  return some { id, statement, lhs, body }

/-- The name a command declares when it is `theorem NAME ...` (any modifiers, any signature). -/
def theoremName? (cmd : Syntax) : Option Name :=
  if cmd.getKind == ``Parser.Command.declaration && cmd[1].getKind == ``Parser.Command.theorem then
    some cmd[1][1][0].getId
  else none

/-- The number of error messages logged so far in this command. -/
def errorCount : CommandElabM Nat := do
  return (← get).messages.toList.countP (·.severity == .error)

/-- The statement `P = true` elaborated in the current state, if it is `@Eq Bool P true` with `P`
a closed Bool, else the failure. -/
def statement (c : Control) : CommandElabM (Except String Expr) := do
  let name := c.id.getId
  let e ← try
      liftTermElabM do
        let e ← Term.elabType c.statement
        Term.synthesizeSyntheticMVarsNoPostponing
        instantiateMVars e
    catch _ => return .error s!"{name}: its statement does not elaborate"
  let some (α, p, rhs) := e.eq? | return .error s!"{name}: its statement is not an equation"
  unless α == mkConst ``Bool && rhs == mkConst ``Bool.true && !p.hasFVar && !p.hasMVar &&
      !p.hasLooseBVars && !p.hasSyntheticSorry do
    return .error s!"{name}: its statement is not `P = true` for a closed Bool `P`"
  return .ok e

/-- The failures of a targeted control as written, judged right after its command, in its scope
(whose message log holds the command's messages alone); `parseErrors` is the number of errors
parsing the command reported. -/
def judgeWritten (c : Control) (parseErrors : Nat) : CommandElabM (Array String) := do
  let name := c.id.getId
  let positiveErrors := (← errorCount) + parseErrors
  let declared := (← getCurrNamespace) ++ name
  let positive ← match ← statement c with
    | .ok e => pure e
    | .error why => return #[why]
  match (← getEnv).find? declared with
  | some info =>
    if info.type != positive then
      return #[s!"{name}: the declared theorem's type is not its statement"]
    if positiveErrors == 0 && (← clean declared) then
      return #[s!"{name}: holds as written"]
    return #[]
  | none => return #[]

/-- The failures of a targeted control's twin, elaborated in the current state, which the caller
isolates: the twin `NAME.negation : P = false := BODY`, then the statement `P = true` again. -/
def judgeTwin (c : Control) : CommandElabM (Array String) := do
  let name := c.id.getId
  let twin := (← getCurrNamespace) ++ name ++ `negation
  let twinCmd ← `(command| theorem $(mkIdent (name ++ `negation)):ident :
    $c.lhs = Bool.false $c.body:declVal)
  elabCommand twinCmd
  let twinErrors ← errorCount
  let positive ← match ← statement c with
    | .ok e => pure e
    | .error why => return #[s!"{why} after its negation"]
  let some (α, p, _) := positive.eq? | return #[s!"{name}: its statement is not an equation"]
  let failures := match (← getEnv).find? twin with
    | some (.thmInfo info) =>
      if twinErrors != 0 then #[s!"{name}: its negation reports an error"]
      else if info.type != mkApp3 positive.getAppFn α p (mkConst ``Bool.false) then
        #[s!"{name}: its negation's type is not `P = false` for its `P`"]
      else #[]
    | some _ => #[s!"{name}: its negation is not a theorem"]
    | none => #[s!"{name}: its negation does not elaborate"]
  if failures.isEmpty && !(← clean twin) then
    return #[s!"{name}: its negation is not axiom-clean"]
  return failures

/-- The failures of the file's untargeted constants (those not in `controls`): each must depend on
no axiom outside `allowed`. -/
def untargeted (controls : NameSet) : CommandElabM (Array String) := do
  let mut failures := #[]
  for (name, _) in (← getEnv).constants.map₂.toList do
    unless controls.contains name do
      let axioms ← collectAxioms name
      unless axioms.all allowed.contains do
        failures := failures.push s!"{name} depends on {axioms.toList}"
  return failures

/-- Whether two constants are the same declaration: the same kind, universe parameters and type,
and for every kind but a theorem the same value (a definition's reducibility hints aside, which
follow the heights of the definitions it uses). -/
def sameDeclaration : ConstantInfo → ConstantInfo → Bool
  | .thmInfo a, .thmInfo b => a.levelParams == b.levelParams && a.type == b.type && a.all == b.all
  | .defnInfo a, .defnInfo b => a.levelParams == b.levelParams && a.type == b.type &&
      a.value == b.value && a.safety == b.safety && a.all == b.all
  | a, b => a == b

/-- The failures of comparing the file's untargeted constants with the reference module's
constants `reference`: `controls` are the constants the targeted controls' commands added and
`targets` their theorems' full names. -/
def compare (reference : Array ConstantInfo) (controls : NameSet) (targets : List Name) :
    CommandElabM (Array String) := do
  let env ← getEnv
  let mine := env.constants.map₂
  let theirs : NameMap ConstantInfo := reference.foldl (fun m c => m.insert c.name c) {}
  let mut failures := #[]
  for (name, info) in mine.toList do
    unless controls.contains name do
      match theirs.find? name with
      | none => failures := failures.push s!"{name} is not in the reference"
      | some ref =>
        unless sameDeclaration info ref do
          failures := failures.push s!"{name} does not elaborate as in the reference"
  for c in reference do
    let user := privateToUserName c.name
    let owned := targets.any (·.isPrefixOf user)
    unless mine.contains c.name || controls.contains c.name || owned || isReservedName env c.name do
      failures := failures.push s!"{c.name} of the reference is missing"
  return failures

/-- `lean`'s reading of a `-Dkey=value` argument: an option registered so far is parsed by its
declared type, any other is kept as text for `reparseOptions` once the header is imported. -/
def parseOption (opts : Options) (arg : String) : IO Options := do
  let some body := arg.dropPrefix? "-D" | unreadable s!"unexpected argument {arg}"
  let some (key, value) := (match body.toString.splitOn "=" with
    | key :: value :: more => if key.isEmpty then none else some (key, "=".intercalate (value :: more))
    | _ => none) | unreadable s!"malformed option {arg}"
  let name := key.toName
  if opts.contains name then unreadable s!"option {key} is given twice"
  match (← getOptionDecls).find? name with
  | some decl => Language.Lean.setOption opts decl name value
  | none => return opts.set name value

/-- What elaborating the file found: the failures, the names the targeted controls' commands
added, the targeted theorems met, in order, with their full names, those refuted, the constants
the file added, and every message. -/
structure Outcome where
  failures : Array String := #[]
  controls : NameSet := {}
  found : Array Name := #[]
  declared : List Name := []
  refuted : Array Name := #[]
  constants : Array ConstantInfo := #[]
  log : MessageLog := {}

/-- Elaborate the rest of the file command by command, judging each targeted control right after
its command, in its scope, and its twin in isolation. -/
partial def walk (ctx : Parser.InputContext) (targets : List Name) (out : Outcome) :
    Frontend.FrontendM Outcome := do
  Frontend.updateCmdPos
  -- The state this command starts from: the imports and every command before it.
  let start ← Frontend.getCommandState
  let namesBefore := start.env.constants.map₂.toList.foldl (fun s (n, _) => s.insert n) NameSet.empty
  let scope := start.scopes.head!
  let pmctx := { env := start.env, options := scope.opts, currNamespace := scope.currNamespace,
                 openDecls := scope.openDecls }
  let (cmd, ps, parsed) := Parser.parseCommand ctx pmctx (← Frontend.getParserState) {}
  Frontend.setParserState ps
  -- `elabCommandTopLevel` starts each command with an empty message log.
  Frontend.elabCommandAtFrontend cmd
  let parseErrors := parsed.toList.countP (·.severity == .error)
  let mut out := { out with log := out.log ++ parsed ++ (← Frontend.getCommandState).messages }
  match (theoremName? cmd).filter targets.contains with
  | some short =>
    let some c ← Frontend.runCommandElabM (control? cmd)
      | unreadable s!"{short} is not `theorem {short} : P = true := ...` with at most a doc \
          comment and no binders"
    -- The state the command left, which later commands start from: nothing the judge
    -- elaborates to judge the control or its twin is kept.
    let after ← Frontend.getCommandState
    let written ← Frontend.runCommandElabM (judgeWritten c parseErrors)
    Frontend.setCommandState after
    let added := after.env.constants.map₂.toList.map (·.1)
    -- The twin, isolated: from the command's start state, then discarded.
    Frontend.setCommandState { start with messages := {} }
    let twin ← Frontend.runCommandElabM (judgeTwin c)
    let twinLog := (← Frontend.getCommandState).messages
    Frontend.setCommandState after
    let failures := written ++ twin
    out := { out with
      found := out.found.push short
      declared := (start.scopes.head!.currNamespace ++ short) :: out.declared
      log := out.log ++ twinLog
      refuted := if failures.isEmpty then out.refuted.push short else out.refuted
      failures := out.failures ++ failures
      controls := added.foldl (fun s n => if namesBefore.contains n then s else s.insert n)
        out.controls }
  | none =>
    if parseErrors + (← Frontend.runCommandElabM errorCount) != 0 then
      let line := (ctx.fileMap.toPosition (cmd.getPos?.getD 0)).line
      let failure := s!"the command at line {line}, not a targeted control, reports an error"
      out := { out with failures := out.failures.push failure }
  if Parser.isTerminalCommand cmd then return out else walk ctx targets out

/-- The judge's arguments: the file, the record to write or the reference to read, the option
arguments and the targets. -/
structure Arguments where
  file : String
  record : Option String := none
  reference : Option String := none
  options : List String := []
  targets : List Name := []

/-- Read the arguments `FILE [--record PATH | --reference PATH] [-Dkey=value ...] -- [THEOREM ...]`. -/
def arguments (args : List String) : IO Arguments := do
  let usage := "expected FILE [--record PATH | --reference PATH] [-Dkey=value ...] -- [THEOREM ...]"
  let file :: rest := args | unreadable usage
  let (before, after) := rest.span (· != "--")
  let some (_ :: targetArgs) := (some after).filter (!·.isEmpty) | unreadable usage
  let rec flags (a : Arguments) : List String → IO Arguments
    | "--record" :: path :: more =>
      if a.record.isSome || a.reference.isSome then unreadable usage
      else flags { a with record := some path } more
    | "--reference" :: path :: more =>
      if a.record.isSome || a.reference.isSome then unreadable usage
      else flags { a with reference := some path } more
    | more => return { a with options := more }
  let a ← flags { file } before
  if a.options.any (·.startsWith "--") then unreadable usage
  let targets := targetArgs.map String.toName
  if targets.eraseDups.length != targets.length then unreadable "a target is named twice"
  if a.record.isSome && !targets.isEmpty then unreadable "a record is of a file with no targets"
  return { a with targets }

end WaiverKill

open WaiverKill in
unsafe def main (args : List String) : IO UInt32 := do
  try
    let a ← arguments args
    let mut opts : Options := {}
    for arg in a.options do opts ← parseOption opts arg
    opts := opts.setBool `Elab.async false
    initSearchPath (← findSysroot)
    enableInitializersExecution
    let ctx := Parser.mkInputContext (← IO.FS.readFile a.file) a.file (normalizeLineEndings := true)
    let (header, parserState, messages) ← Parser.parseHeader ctx
    let (env, messages) ← processHeader ⟨header⟩ opts messages ctx (mainModule := `WaiverKillProbe)
    if messages.hasErrors then
      for m in messages.toList do IO.println (← m.toString)
      unreadable "the header does not import"
    -- Options the imports register are read now, as `lean` reads them.
    opts ← Language.Lean.reparseOptions opts
    let reference ← a.reference.mapM fun path => do
      unless ← System.FilePath.pathExists path do unreadable s!"no reference {path}"
      let (data, _) ← readModuleData path
      if data.isModule then unreadable s!"the reference {path} is a `module`: its constants are split"
      unless data.imports == env.header.imports do
        unreadable s!"the reference {path} imports {data.imports}, the file {env.header.imports}"
      pure data.constants
    let (out, _) ← (walk ctx a.targets {} >>= fun out => do
        let others ← Frontend.runCommandElabM (untargeted out.controls)
        let differences ← match reference with
          | some constants => Frontend.runCommandElabM (compare constants out.controls out.declared)
          | none => pure #[]
        let constants := (← Frontend.getCommandState).env.constants.map₂.toList.toArray.map (·.2)
        return { out with failures := out.failures ++ others ++ differences, constants }).run
          { inputCtx := ctx } |>.run
      { commandState := Command.mkState env messages opts, parserState, cmdPos := parserState.pos }
    for m in out.log.toList do IO.print (← m.toString (includeEndPos := true))
    for name in out.refuted do IO.println s!"waiver_kill: {name}: fails as written; its negation holds"
    let sort (names : List Name) := names.mergeSort (·.toString ≤ ·.toString)
    unless sort out.found.toList == sort a.targets do
      unreadable s!"expected one theorem of each target {a.targets}, found {out.found}"
    for f in out.failures do IO.println s!"waiver_kill: not refuted: {f}"
    if !out.failures.isEmpty then return 3
    if let some path := a.record then
      let data : ModuleData := {
        isModule := false
        imports := env.header.imports
        constNames := out.constants.map (·.name)
        constants := out.constants
        extraConstNames := #[]
        entries := #[] }
      saveModuleData path `WaiverKillProbe data
      IO.println s!"waiver_kill: recorded {out.constants.size} constants in {path}"
      return 0
    IO.println s!"waiver_kill: refuted {sort a.targets}"
    return 0
  catch e =>
    IO.eprintln e
    return 2
