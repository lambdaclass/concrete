import Lean.Elab.Frontend

/-! The judge of slice 1's waiver mutation controls (R-0499; `waiver_cases` in
`scripts/checks/compiler/refusal_mutation_controls.py`), decided from the elaborated environment.

`lean --run scripts/checks/compiler/waiver_kill.lean FILE [--record PATH | --reference PATH
[--restated THEOREM ...]] [-Dkey=value ...] -- [THEOREM ...]` elaborates the Lean file `FILE`
command by command under the given options, against the modules its header imports (the mutated
workspace under `LEAN_PATH`), as the module `WaiverKillProbe`. The options are read as `lean`
reads them: an option no module registers, a value of the wrong type and an option given twice are
refused. An option with Lean's `weak.` prefix, which `lean` drops when no module registers it, is
refused too.
Each named `THEOREM` is a targeted control. Lean's parser locates its command, which must be
`theorem NAME : P = true := BODY` with at most a doc comment and no binders. No step matches the
file's text: commands, statements and proofs are the parser's syntax trees, and every verdict is
read from the environment.

Each targeted control's statement `P = true` is elaborated once, before the control's own command
and before its twin, in the command state the control's command starts from (the imports and every
command before it, in its scope), with an empty message log, under the theorem's full name as the
command elaborates it. Both judgements below compare an elaborated type with this one expression,
structurally: the control's declared theorem's type and its twin's type. A statement whose
elaboration depends on the twin's presence (the round-9 review's reproducer) cannot make the twin's
proposition stand in for it. Each auxiliary constant the expression depends on that its
elaboration added (a `match` statement's matcher, and through its value the matcher's own helpers)
must be the same declaration in the command's environment and, with a reference, in the reference.

Each targeted control's negation twin `theorem NAME.negation : P = false := BODY` (the statement's
syntax `P` and the proof's syntax `BODY` reused unchanged) is elaborated in isolation: from the
same start state with only the statement's elaboration added (so the twin's statement reuses its
matcher), with an empty message log. The command state is the whole of what a command can read
(its environment, scopes and options), so the twin sees the imports and exactly the declarations
before the control, among them all it can depend on. That state is then discarded: neither the
twin nor anything elaborating it added is seen by the control's own command or by any later
command. Later commands start from the state the control's own command left.

A targeted control is refuted when
- its statement `P = true` elaborates to `@Eq Bool P true` with `P` closed;
- the control as written fails: its command reports an error, or its theorem is absent or depends
  on an axiom outside `propext`, `Classical.choice` and `Quot.sound` (a failed proof leaves
  `sorryAx`); a theorem it declares has exactly that statement as its type;
- in isolation, its twin is a theorem, its command reports no error, its type is exactly
  `@Eq Bool P false` for that statement's `P`, and it depends on no axiom outside `propext`,
  `Classical.choice` and `Quot.sound`.
The kernel then has a proof that `P` is `false`, so `P = true` fails for that reason.

`--record PATH` takes no targets: when the judge accepts the file it writes the constants the file
added, with its imports, to `PATH` (an `.olean`-format module record), with two entries of the
record's module data: each constant's command's owner, and the constants the file wrote. A command
wrote a constant when Lean gave it a declaration range, as it does every declaration a command
writes, a `where` or `let rec` declaration included; what Lean generates (an equation lemma, a
matcher, its splitter, an auxiliary `_proof_`) has none, whatever its name. A command's owner is the
full name of the theorem it declares, else the least name (as text) of the constants it wrote, else
none. This is the unmutated module's record: its run against the unmutated workspace. Lake's own
`.olean` is not the reference: Lake elaborates with `Elab.async` and the judge without it, and the
unmutated control modules' `.olean` files hold `_proof_` and matcher constants that the judge's
elaboration of the same source does not.
With `--reference PATH` (such a record), the file is compared with the reference command by
command. Exempt are only the targeted theorems (judged by their statements below) and the
constants a targeted control's command generated, in the file and, if the reference has them, in
the reference: the generated constants of a proof that now fails are not the reference's. Every
other constant the file adds, a targeted control's `where` declaration included, must be the
reference's constant of that name with the same kind, universe parameters and type, and, unless
it is a theorem, the same value (theorems are compared by statement: a proof may unfold a mutated
definition), and, when written, added by a command with the same owner as there (a generated
constant is added by whichever command first needs it). Every constant of the reference but a
targeted theorem and a targeted control's generated ones must be a constant of the file, unless
Lean reserves its name and generated it, whichever command owns it: a deleted declaration is
refused whatever its name. Lean generates such a constant (an equation lemma, a functional induction
principle) from its parent declaration when some command first asks for it, so whether it exists
depends on the proofs elaborated, not on any declaration: one the file has is compared as above,
and one it lacks is used by none of its constants (the kernel admits no constant whose type or value
names an absent one). So a
declaration the file writes outside a targeted theorem cannot change, move or vanish, even into a
targeted control's command. Each targeted control's statement must be the type of the reference's
theorem of that name, except for the targets named by `--restated`, whose statement the file
changes on purpose: theirs must differ from it. The reference must import exactly what the file's
header imports.

Exit 0: every targeted control is refuted (with no targets: the file reports no error), no command
but the targeted ones reports an error, every constant the file adds but a targeted theorem (a
targeted control's `where` declarations and the constants Lean generates for its command
included) depends on no axiom outside those three, and, with a reference, the file matches it
command by command as above. Exit 3: the file elaborates but some control is not refuted, or
something else fails; each reason is printed. Each refuted target is printed only on exit 0.
Exit 2: the judge cannot read its input (an unreadable file or reference, a record with targets,
a header that does not import, a malformed option, a target that is not exactly one such
theorem, a restated theorem that is not a target or is named twice, `--restated` without a
reference). -/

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
a closed Bool, else the failure. It is elaborated as the control's command elaborates it, under the
theorem's full name, so an auxiliary definition it adds (a `match` statement's matcher) has the
name the command gives it. The caller elaborates it once, in the state the control's command starts
from, before the command and before its twin, and judges both against it. -/
def statement (c : Control) : CommandElabM (Except String Expr) := do
  let name := c.id.getId
  let full := (← getCurrNamespace) ++ name
  let e ← try
      liftTermElabM <| Term.withDeclName full do
        let e ← Term.elabType c.statement
        Term.synthesizeSyntheticMVarsNoPostponing
        instantiateMVars e
    catch _ => return .error s!"{name}: its statement does not elaborate"
  let some (α, p, rhs) := e.eq? | return .error s!"{name}: its statement is not an equation"
  unless α == mkConst ``Bool && rhs == mkConst ``Bool.true && !p.hasFVar && !p.hasMVar &&
      !p.hasLooseBVars && !p.hasSyntheticSorry do
    return .error s!"{name}: its statement is not `P = true` for a closed Bool `P`"
  return .ok e

/-- Whether two constants are the same declaration: the same kind, universe parameters and type,
and for every kind but a theorem the same value (a definition's reducibility hints aside, which
follow the heights of the definitions it uses). -/
def sameDeclaration : ConstantInfo → ConstantInfo → Bool
  | .thmInfo a, .thmInfo b => a.levelParams == b.levelParams && a.type == b.type && a.all == b.all
  | .defnInfo a, .defnInfo b => a.levelParams == b.levelParams && a.type == b.type &&
      a.value == b.value && a.safety == b.safety && a.all == b.all
  | a, b => a == b

/-- A targeted control's statement as elaborated in the file: its theorem's short name, full name,
`statement`'s expression, and the auxiliary constants that expression uses which its elaboration
added (absent from the state the control's command starts from), as that elaboration added them. -/
structure Statement where
  short : Name
  full : Name
  expr : Expr
  auxiliaries : Array ConstantInfo

/-- The failures of comparing a statement's auxiliary constants with the constants `find` gives of
their names: each must be there, the same declaration (`sameDeclaration`); `whose` names `find`. -/
def auxiliariesIn (s : Statement) (find : Name → Option ConstantInfo) (whose : String) : Array String :=
  s.auxiliaries.filterMap fun a => match find a.name with
    | some b => if sameDeclaration b a then none
      else some s!"{s.short}: its statement's {a.name} is not {whose}"
    | none => some s!"{s.short}: its statement's {a.name} is not {whose}"

/-- The failures of a targeted control as written, judged right after its command, in its scope
(whose message log holds the command's messages alone), against its statement `s`: a theorem it
declares has exactly that type, and every auxiliary constant the statement uses is the same
declaration in the command's environment; `parseErrors` is the number of errors parsing the
command reported. -/
def judgeWritten (c : Control) (s : Statement) (parseErrors : Nat) : CommandElabM (Array String) := do
  let name := c.id.getId
  let positiveErrors := (← errorCount) + parseErrors
  let declared := (← getCurrNamespace) ++ name
  let auxiliaries := auxiliariesIn s (← getEnv).find? "the command's"
  unless auxiliaries.isEmpty do return auxiliaries
  match (← getEnv).find? declared with
  | some info =>
    if info.type != s.expr then
      return #[s!"{name}: the declared theorem's type is not its statement"]
    if positiveErrors == 0 && (← clean declared) then
      return #[s!"{name}: holds as written"]
    return #[]
  | none => return #[]

/-- The failures of a targeted control's twin `NAME.negation : P = false := BODY`, elaborated in the
current state, which the caller isolates, against the control's statement `positive`
(`statement`, `@Eq Bool P true`): the twin's type must be `@Eq Bool P false` for that `P`. -/
def judgeTwin (c : Control) (positive : Expr) : CommandElabM (Array String) := do
  let name := c.id.getId
  let twin := (← getCurrNamespace) ++ name ++ `negation
  let twinCmd ← `(command| theorem $(mkIdent (name ++ `negation)):ident :
    $c.lhs = Bool.false $c.body:declVal)
  elabCommand twinCmd
  let twinErrors ← errorCount
  let some (α, p, _) := positive.eq? | return #[s!"{name}: its statement is not an equation"]
  let failures := match (← getEnv).find? twin with
    | some (.thmInfo info) =>
      if twinErrors != 0 then #[s!"{name}: its negation reports an error"]
      else if info.type != mkApp3 positive.getAppFn α p (mkConst ``Bool.false) then
        #[s!"{name}: its negation's type is not `P = false` for its statement's `P`"]
      else #[]
    | some _ => #[s!"{name}: its negation is not a theorem"]
    | none => #[s!"{name}: its negation does not elaborate"]
  if failures.isEmpty && !(← clean twin) then
    return #[s!"{name}: its negation is not axiom-clean"]
  return failures

/-- The failures of the file's untargeted constants: every constant the file added but the targeted
theorems `targeted` (whose failure the judge requires) must depend on no axiom outside `allowed`.
Whatever else a targeted control's command adds is audited too: its `where` and `let rec`
declarations and the constants Lean generates for it. -/
def untargeted (targeted : NameSet) : CommandElabM (Array String) := do
  let mut failures := #[]
  for (name, _) in (← getEnv).constants.map₂.toList do
    unless targeted.contains name do
      let axioms ← collectAxioms name
      unless axioms.all allowed.contains do
        failures := failures.push s!"{name} depends on {axioms.toList}"
  return failures

/-- Whether a command wrote the constant `name`, rather than Lean generating it: Lean gives every
declaration a command writes a declaration range, a `where` or `let rec` declaration included (an
inductive type's recursor, `casesOn` and `noConfusion` have their type's), and none to what it
generates (an equation lemma, a matcher, its splitter and their `_sparseCasesOn_` helpers, an
auxiliary `_proof_`), which whichever command first needs it adds. Decided by provenance, not by
name: a written declaration whose name starts with `_` is written. -/
def written (name : Name) : CommandElabM Bool := return (← findDeclarationRanges? name).isSome

/-- A record: the constants a file added, each with its command's owner (`owner`), and those the
file wrote (`written`). -/
structure Record where
  constants : Array ConstantInfo
  owners : NameMap Name
  written : NameSet

/-- The owner of the constant `name` in `owners`: `.anonymous` when no command that writes a
declaration added it. -/
def ownerIn (owners : NameMap Name) (name : Name) : Name := (owners.find? name).getD .anonymous

/-- The failures of comparing the file with the reference module's record `reference`, command by
command: `controls` are the constants the targeted controls' commands added, `owners` each added
constant's owner in the file, `written` the constants the file wrote, `statements` the targeted
controls' statements, and `restated` the targets whose statement the file changes on purpose.

Only a targeted theorem and its command's generated constants (unwritten in the file, and in the
reference absent or generated by a targeted control's command too) are exempt: the generated
constants of a proof that fails are not the reference's. Every other constant the file adds, a
targeted command's `where` declaration included, must be the reference's constant of that name,
the same declaration, and, when written, added by a command with the same owner. Every constant of
the reference but a targeted theorem and a targeted command's generated ones must be in the file,
unless Lean reserves its name and generated it. -/
def compare (reference : Record) (owners : NameMap Name) (written : NameSet) (controls : NameSet)
    (statements : Array Statement) (restated : List Name) : CommandElabM (Array String) := do
  let env ← getEnv
  let mine := env.constants.map₂
  let theirs : NameMap ConstantInfo := reference.constants.foldl (fun m c => m.insert c.name c) {}
  let targets : NameSet := statements.foldl (fun s t => s.insert t.full) {}
  -- A constant a targeted control's command generated in the reference.
  let internal (name : Name) :=
    targets.contains (ownerIn reference.owners name) && !reference.written.contains name
  let mut failures := #[]
  for (name, info) in mine.toList do
    let exempt := targets.contains name ||
      (controls.contains name && !written.contains name && (!theirs.contains name || internal name))
    unless exempt do
      match theirs.find? name with
      | none => failures := failures.push s!"{name} is not in the reference"
      | some ref =>
        unless sameDeclaration info ref do
          failures := failures.push s!"{name} does not elaborate as in the reference"
        if written.contains name && ownerIn owners name != ownerIn reference.owners name then
          failures := failures.push s!"{name} is added by another command than in the reference"
  for c in reference.constants do
    unless targets.contains c.name || internal c.name || mine.contains c.name ||
        (isReservedName env c.name && !reference.written.contains c.name) do
      failures := failures.push s!"{c.name} of the reference is missing"
  for s in statements do
    match theirs.find? s.full, restated.contains s.short with
    | none, _ => failures := failures.push s!"{s.short}: its theorem is not in the reference"
    | some ref, false =>
      unless ref.type == s.expr do
        failures := failures.push s!"{s.short}: its statement is not the reference's"
      failures := failures ++ auxiliariesIn s theirs.find? "the reference's"
    | some ref, true =>
      if ref.type == s.expr then
        failures := failures.push s!"{s.short}: restated, but its statement is the reference's"
  return failures

/-- `lean`'s reading of a `-Dkey=value` argument: an option registered so far is parsed by its
declared type, any other is kept as text for `reparseOptions` once the header is imported (which
refuses it unless a module registers it). A `weak.` option, which `lean` would drop instead, and an
option given twice are refused. -/
def parseOption (opts : Options) (arg : String) : IO Options := do
  let some body := arg.dropPrefix? "-D" | unreadable s!"unexpected argument {arg}"
  let some (key, value) := (match body.toString.splitOn "=" with
    | key :: value :: more => if key.isEmpty then none else some (key, "=".intercalate (value :: more))
    | _ => none) | unreadable s!"malformed option {arg}"
  let name := key.toName
  if name.getRoot == `weak then unreadable s!"weak option {arg}: no unregistered option is read"
  if opts.contains name then unreadable s!"option {key} is given twice"
  match (← getOptionDecls).find? name with
  | some decl => Language.Lean.setOption opts decl name value
  | none => return opts.set name value

/-- What elaborating the file found: the failures, the names the targeted controls' commands
added, the targeted theorems' full names, the targeted theorems met, in order, their statements,
those refuted, each added constant's owner, the added constants the file wrote (`written`), the
constants the file added, and every message. -/
structure Outcome where
  failures : Array String := #[]
  controls : NameSet := {}
  targeted : NameSet := {}
  found : Array Name := #[]
  statements : Array Statement := #[]
  refuted : Array Name := #[]
  owners : NameMap Name := {}
  written : NameSet := {}
  constants : Array ConstantInfo := #[]
  log : MessageLog := {}

/-- The names of the constants `env` has that `before` does not. -/
def addedSince (before : NameSet) (env : Environment) : List Name :=
  env.constants.map₂.toList.filterMap fun (n, _) => if before.contains n then none else some n

/-- The constants `stated` has and `start` does not that the expression `e` uses, directly or
through such a constant's type or value (a matcher's own `_sparseCasesOn_` helper included): the
auxiliary constants a statement's elaboration added that its expression depends on. -/
partial def auxiliariesOf (start stated : Environment) (e : Expr) : Array ConstantInfo :=
  let rec go (pending : List Name) (seen : NameSet) (found : Array ConstantInfo) :=
    match pending with
    | [] => found
    | n :: rest =>
      if seen.contains n || start.contains n then go rest seen found
      else match stated.find? n with
        | none => go rest (seen.insert n) found
        | some info =>
          let uses := info.type.getUsedConstants ++ (info.value?.map (·.getUsedConstants)).getD #[]
          go (uses.toList ++ rest) (seen.insert n) (found.push info)
  go e.getUsedConstants.toList {} #[]

/-- Elaborate the rest of the file command by command. A targeted control's statement is
elaborated once, in the state its command starts from, then discarded; the control is judged
against it right after its command, in its scope, and its twin against it in isolation. -/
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
  let theoremOwner := (theoremName? cmd).map (scope.currNamespace ++ ·)
  let target := (theoremName? cmd).filter targets.contains
  -- A targeted control's statement, elaborated before its command and its twin, then discarded.
  let control ← target.mapM fun short => do
    let some c ← Frontend.runCommandElabM (control? cmd)
      | unreadable s!"{short} is not `theorem {short} : P = true := ...` with at most a doc \
          comment and no binders"
    Frontend.setCommandState { start with messages := {} }
    let positive ← Frontend.runCommandElabM (statement c)
    -- The state after the statement: its twin is elaborated from it, so that the twin's
    -- statement reuses the auxiliary definitions the statement's elaboration added.
    let stated ← Frontend.getCommandState
    Frontend.setCommandState start
    let positive := positive.map fun e =>
      ({ short, full := theoremOwner.getD short, expr := e,
         auxiliaries := auxiliariesOf start.env stated.env e } : Statement)
    pure (c, positive, stated)
  -- `elabCommandTopLevel` starts each command with an empty message log.
  Frontend.elabCommandAtFrontend cmd
  let parseErrors := parsed.toList.countP (·.severity == .error)
  -- The state the command left, which later commands start from: nothing the judge elaborates
  -- to judge the control or its twin is kept.
  let after ← Frontend.getCommandState
  let added := addedSince namesBefore after.env
  let wrote ← Frontend.runCommandElabM (added.filterM written)
  -- The command's owner: the theorem it declares, else the least name it wrote.
  let owner := theoremOwner.getD
    ((wrote.toArray.qsort (·.toString < ·.toString))[0]?.getD .anonymous)
  let mut out := { out with
    log := out.log ++ parsed ++ after.messages
    owners := added.foldl (fun m n => m.insert n owner) out.owners
    written := wrote.foldl (·.insert ·) out.written }
  match control with
  | some (c, positive, stated) =>
    let (failures, twinLog, statements) ← match positive with
      | .error why => pure (#[why], {}, out.statements)
      | .ok s => do
        let written ← Frontend.runCommandElabM (judgeWritten c s parseErrors)
        -- The twin, isolated: from the command's start state with the statement elaborated
        -- (nothing else), then discarded.
        Frontend.setCommandState { stated with messages := {} }
        let twin ← Frontend.runCommandElabM (judgeTwin c s.expr)
        let twinLog := (← Frontend.getCommandState).messages
        pure (written ++ twin, twinLog, out.statements.push s)
    Frontend.setCommandState after
    out := { out with
      found := out.found.push c.id.getId
      targeted := out.targeted.insert (theoremOwner.getD c.id.getId)
      statements
      log := out.log ++ twinLog
      refuted := if failures.isEmpty then out.refuted.push c.id.getId else out.refuted
      failures := out.failures ++ failures
      controls := added.foldl (·.insert ·) out.controls }
  | none =>
    if parseErrors + (← Frontend.runCommandElabM errorCount) != 0 then
      let line := (ctx.fileMap.toPosition (cmd.getPos?.getD 0)).line
      let failure := s!"the command at line {line}, not a targeted control, reports an error"
      out := { out with failures := out.failures.push failure }
  if Parser.isTerminalCommand cmd then return out else walk ctx targets out

/-- The judge's arguments: the file, the record to write or the reference to read, the targets
restated on purpose, the option arguments and the targets. -/
structure Arguments where
  file : String
  record : Option String := none
  reference : Option String := none
  restated : List Name := []
  options : List String := []
  targets : List Name := []

/-- Read the arguments `FILE [--record PATH | --reference PATH [--restated THEOREM ...]]
[-Dkey=value ...] -- [THEOREM ...]`. -/
def arguments (args : List String) : IO Arguments := do
  let usage := "expected FILE [--record PATH | --reference PATH [--restated THEOREM ...]] \
    [-Dkey=value ...] -- [THEOREM ...]"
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
    | "--restated" :: name :: more =>
      if a.reference.isNone then unreadable usage
      else flags { a with restated := a.restated ++ [name.toName] } more
    | more => return { a with options := more }
  let a ← flags { file } before
  if a.options.any (·.startsWith "--") then unreadable usage
  let targets := targetArgs.map String.toName
  if targets.eraseDups.length != targets.length then unreadable "a target is named twice"
  if a.record.isSome && !targets.isEmpty then unreadable "a record is of a file with no targets"
  if a.restated.eraseDups.length != a.restated.length then unreadable "a target is restated twice"
  unless a.restated.all targets.contains do unreadable "a restated theorem is not a target"
  return { a with targets }

/-- The name of a record's ownership entry. -/
def ownersEntry : Name := `WaiverKill.owners

/-- The name of a record's entry of the constants the file wrote. -/
def writtenEntry : Name := `WaiverKill.written

/-- A record's module data: the constants with the file's imports, each constant's owner as the
entry `ownersEntry` (pairs of names) and the written constants' names as the entry `writtenEntry`,
stored as `EnvExtensionEntry` values as Lean's own extensions store their entries. -/
unsafe def recordData (imports : Array Import) (r : Record) : ModuleData :=
  { isModule := false
    imports
    constNames := r.constants.map (·.name)
    constants := r.constants
    extraConstNames := #[]
    entries := #[(ownersEntry, r.constants.map fun c =>
        unsafeCast ((c.name, ownerIn r.owners c.name) : Name × Name)),
      (writtenEntry, (r.constants.filter (r.written.contains ·.name)).map fun c =>
        unsafeCast c.name)] }

/-- The record `recordData` wrote, read back from its module data, or why it cannot be. -/
unsafe def recordOf (data : ModuleData) : Except String Record := do
  let [(_, entries)] := (data.entries.filter (·.1 == ownersEntry)).toList
    | .error "it has no ownership entry"
  let [(_, wrote)] := (data.entries.filter (·.1 == writtenEntry)).toList
    | .error "it has no entry of the written constants"
  unless data.entries.size == 2 do .error "it has entries other than ownership and written"
  let pairs : Array (Name × Name) := entries.map unsafeCast
  unless pairs.map (·.1) == data.constNames && data.constNames == data.constants.map (·.name) do
    .error "its ownership entry does not list its constants"
  let names : Array Name := wrote.map unsafeCast
  unless names == data.constNames.filter names.contains do
    .error "its written entry is not a sublist of its constants"
  return { constants := data.constants, owners := pairs.foldl (fun m (n, o) => m.insert n o) {}
           written := names.foldl (·.insert ·) {} }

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
      match recordOf data with
      | .ok r => pure r
      | .error why => unreadable s!"the reference {path} is not a record: {why}"
    let (out, _) ← (walk ctx a.targets {} >>= fun out => do
        let others ← Frontend.runCommandElabM (untargeted out.targeted)
        let differences ← match reference with
          | some r => Frontend.runCommandElabM <|
              WaiverKill.compare r out.owners out.written out.controls out.statements a.restated
          | none => pure #[]
        let constants := (← Frontend.getCommandState).env.constants.map₂.toList.toArray.map (·.2)
        return { out with failures := out.failures ++ others ++ differences, constants }).run
          { inputCtx := ctx } |>.run
      { commandState := Command.mkState env messages opts, parserState, cmdPos := parserState.pos }
    for m in out.log.toList do IO.print (← m.toString (includeEndPos := true))
    let sort (names : List Name) := names.mergeSort (·.toString ≤ ·.toString)
    unless sort out.found.toList == sort a.targets do
      unreadable s!"expected one theorem of each target {a.targets}, found {out.found}"
    for f in out.failures do IO.println s!"waiver_kill: not refuted: {f}"
    if !out.failures.isEmpty then return 3
    for name in out.refuted do IO.println s!"waiver_kill: {name}: fails as written; its negation holds"
    if let some path := a.record then
      saveModuleData path `WaiverKillProbe
        (recordData env.header.imports
          { constants := out.constants, owners := out.owners, written := out.written })
      IO.println s!"waiver_kill: recorded {out.constants.size} constants in {path}"
      return 0
    IO.println s!"waiver_kill: refuted {sort a.targets}"
    return 0
  catch e =>
    IO.eprintln e
    return 2
