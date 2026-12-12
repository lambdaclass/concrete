import Lean.Elab.Frontend

/-! The judge of slice 1's waiver mutation controls (R-0499; `waiver_cases` in
`scripts/checks/compiler/refusal_mutation_controls.py`), decided from the elaborated environment.

`lean --run scripts/checks/compiler/waiver_kill.lean FILE [-Dkey=value ...] -- [THEOREM ...]`
elaborates the Lean file `FILE` command by command under the given options, against the modules
its header imports (the mutated workspace under `LEAN_PATH`). Each named `THEOREM` is a targeted
control. Lean's parser locates its command, which must be `theorem NAME : P = true := BODY` with at
most a doc comment and no binders. Right after it, in the same scope, the judge elaborates its
negation twin `theorem NAME.negation : P = false := BODY`: the statement's syntax `P` and the
proof's syntax `BODY` are reused unchanged. No step matches the file's text: commands, statements
and proofs are the parser's syntax trees, and every verdict is read from the environment.

A targeted control is refuted when
- the statement `P = true` elaborates to `@Eq Bool P true` with `P` closed;
- the control as written fails: its command reports an error, or its theorem is absent or depends
  on an axiom outside `propext`, `Classical.choice` and `Quot.sound` (a failed proof leaves
  `sorryAx`); a theorem it declares has exactly the elaborated statement as its type;
- its twin is a theorem, its command reports no error, its type is exactly `@Eq Bool P false` for
  the same expression `P`, and it depends on no axiom outside `propext`, `Classical.choice` and
  `Quot.sound`.
The kernel then has a proof that `P` is `false`, so `P = true` fails for that reason.

Exit 0: every targeted control is refuted (with no targets: the file reports no error), and no
command but the targeted ones reports an error, and every other declaration of the file depends
on no axiom outside those three. Exit 3: the file elaborates but some control is not refuted, or
something else fails; each reason is printed. Exit 2: the judge cannot read the file (unreadable,
a header that does not import, a target that is not exactly one such theorem). -/

open Lean Elab Command

namespace WaiverKill

/-- The axioms a control may depend on. -/
def allowed : List Name := [``propext, ``Classical.choice, ``Quot.sound]

/-- Whether the constant `name` depends on no axiom outside `allowed`. -/
def clean (name : Name) : CommandElabM Bool := do
  return (← collectAxioms name).all allowed.contains

/-- The judge's refusal to read its input. -/
def unreadable (why : String) : IO α := throw (IO.userError s!"waiver_kill: {why}")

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

/-- The failures of one targeted control (none when it is refuted), judged right after its
command, in its scope (whose message log holds the command's messages alone); `parseErrors` is
the number of errors parsing the command reported. -/
def judgeControl (c : Control) (parseErrors : Nat) : CommandElabM (Array String) := do
  let name := c.id.getId
  let mut failures := #[]
  let positiveErrors := (← errorCount) + parseErrors
  let declared := (← getCurrNamespace) ++ name
  -- The statement as written, elaborated in the control's scope.
  let positive ← try
      liftTermElabM do
        let e ← Term.elabType c.statement
        Term.synthesizeSyntheticMVarsNoPostponing
        instantiateMVars e
    catch _ => return #[s!"{name}: its statement does not elaborate"]
  let some (α, p, rhs) := positive.eq? | return #[s!"{name}: its statement is not an equation"]
  unless α == mkConst ``Bool && rhs == mkConst ``Bool.true && !p.hasFVar && !p.hasMVar &&
      !p.hasLooseBVars && !p.hasSyntheticSorry do
    return #[s!"{name}: its statement is not `P = true` for a closed Bool `P`"]
  -- The control as written fails.
  match (← getEnv).find? declared with
  | some info =>
    if info.type != positive then
      failures := failures.push s!"{name}: the declared theorem's type is not its statement"
    else if positiveErrors == 0 && (← clean declared) then
      failures := failures.push s!"{name}: holds as written"
  | none => pure ()
  -- Its twin proves the negation of the same proposition.
  let twin := declared ++ `negation
  let twinCmd ← `(command| theorem $(mkIdent (name ++ `negation)):ident :
    $c.lhs = $(mkIdent ``Bool.false) $c.body:declVal)
  let before ← errorCount
  elabCommand twinCmd
  let twinErrors := (← errorCount) - before
  match (← getEnv).find? twin with
  | some (.thmInfo info) =>
    let expected := mkApp3 positive.getAppFn α p (mkConst ``Bool.false)
    if twinErrors != 0 then failures := failures.push s!"{name}: its negation reports an error"
    else if !(← clean twin) then failures := failures.push s!"{name}: its negation is not axiom-clean"
    else if info.type != expected then
      failures := failures.push s!"{name}: its negation's type is not `P = false` for its `P`"
  | some _ => failures := failures.push s!"{name}: its negation is not a theorem"
  | none => failures := failures.push s!"{name}: its negation does not elaborate"
  if failures.isEmpty then
    logInfo m!"waiver_kill: {name}: fails as written; its negation holds"
  return failures

/-- The failures of the file's other declarations: each must depend on no axiom outside `allowed`. -/
def untargeted (controls : NameSet) : CommandElabM (Array String) := do
  let mut failures := #[]
  for (name, _) in (← getEnv).constants.map₂.toList do
    unless controls.contains name do
      let axioms ← collectAxioms name
      unless axioms.all allowed.contains do
        failures := failures.push s!"{name} depends on {axioms.toList}"
  return failures

/-- Parse `-Dkey=value` options: `true`/`false` as Bool, digits as Nat. -/
def parseOption (opts : Options) (arg : String) : IO Options := do
  let some body := arg.dropPrefix? "-D" | unreadable s!"unexpected argument {arg}"
  let some (key, value) := (match body.toString.splitOn "=" with
    | [key, value] => if key.isEmpty then none else some (key, value)
    | _ => none) | unreadable s!"malformed option {arg}"
  match value with
  | "true" => return opts.insert key.toName (.ofBool true)
  | "false" => return opts.insert key.toName (.ofBool false)
  | _ => match value.toNat? with
    | some n => return opts.insert key.toName (.ofNat n)
    | none => unreadable s!"option {arg}: only Bool and Nat values are modelled"

/-- What elaborating the file found: the failures, the names the targeted controls' commands and
their twins added, the targeted theorems met, in order, and every message. -/
structure Outcome where
  failures : Array String := #[]
  controls : NameSet := {}
  found : Array Name := #[]
  log : MessageLog := {}

/-- Elaborate the rest of the file command by command, judging each targeted control right after
its command, in its scope. -/
partial def walk (ctx : Parser.InputContext) (targets : List Name) (out : Outcome) :
    Frontend.FrontendM Outcome := do
  Frontend.updateCmdPos
  let state ← Frontend.getCommandState
  let namesBefore := state.env.constants.map₂.toList.foldl (fun s (n, _) => s.insert n) NameSet.empty
  let scope := state.scopes.head!
  let pmctx := { env := state.env, options := scope.opts, currNamespace := scope.currNamespace,
                 openDecls := scope.openDecls }
  let (cmd, ps, parsed) := Parser.parseCommand ctx pmctx (← Frontend.getParserState) {}
  Frontend.setParserState ps
  -- `elabCommandTopLevel` starts each command with an empty message log.
  Frontend.elabCommandAtFrontend cmd
  let parseErrors := parsed.toList.countP (·.severity == .error)
  let mut out := out
  match (theoremName? cmd).filter targets.contains with
  | some short =>
    out := { out with found := out.found.push short }
    let some c ← Frontend.runCommandElabM (control? cmd)
      | unreadable s!"{short} is not `theorem {short} : P = true := ...` with at most a doc \
          comment and no binders"
    let failures ← Frontend.runCommandElabM (judgeControl c parseErrors)
    let added := (← Frontend.getCommandState).env.constants.map₂.toList.map (·.1)
    out := { out with
      failures := out.failures ++ failures
      controls := added.foldl (fun s n => if namesBefore.contains n then s else s.insert n)
        out.controls }
  | none =>
    if parseErrors + (← Frontend.runCommandElabM errorCount) != 0 then
      let line := (ctx.fileMap.toPosition (cmd.getPos?.getD 0)).line
      let failure := s!"the command at line {line}, not a targeted control, reports an error"
      out := { out with failures := out.failures.push failure }
  out := { out with log := out.log ++ parsed ++ (← Frontend.getCommandState).messages }
  if Parser.isTerminalCommand cmd then return out else walk ctx targets out

end WaiverKill

open WaiverKill in
unsafe def main (args : List String) : IO UInt32 := do
  try
    let (file :: rest) := args | unreadable "expected FILE [-Dkey=value ...] -- [THEOREM ...]"
    let (optionArgs, targetArgs) := rest.span (· != "--")
    let targets := (targetArgs.drop 1).map String.toName
    if targets.eraseDups.length != targets.length then unreadable "a target is named twice"
    let mut opts : Options := {}
    for arg in optionArgs do opts ← parseOption opts arg
    opts := opts.setBool `Elab.async false
    initSearchPath (← findSysroot)
    enableInitializersExecution
    let ctx := Parser.mkInputContext (← IO.FS.readFile file) file (normalizeLineEndings := true)
    let (header, parserState, messages) ← Parser.parseHeader ctx
    let (env, messages) ← processHeader ⟨header⟩ opts messages ctx (mainModule := `WaiverKillProbe)
    if messages.hasErrors then
      for m in messages.toList do IO.println (← m.toString)
      unreadable "the header does not import"
    let (out, _) ← (walk ctx targets {} >>= fun out => do
        let others ← Frontend.runCommandElabM (untargeted out.controls)
        return { out with failures := out.failures ++ others }).run { inputCtx := ctx } |>.run
      { commandState := Command.mkState env messages opts, parserState, cmdPos := parserState.pos }
    for m in out.log.toList do IO.print (← m.toString (includeEndPos := true))
    let sort (names : List Name) := names.mergeSort (·.toString ≤ ·.toString)
    unless sort out.found.toList == sort targets do
      unreadable s!"expected one theorem of each target {targets}, found {out.found}"
    for f in out.failures do IO.println s!"waiver_kill: not refuted: {f}"
    if !out.failures.isEmpty then return 3
    IO.println s!"waiver_kill: refuted {sort targets}"
    return 0
  catch e =>
    IO.eprintln e
    return 2
