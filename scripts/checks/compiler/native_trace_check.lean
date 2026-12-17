import Concrete.Native.Build
import Concrete.CheckAnswer

/-! Check a published build directory against the build of the source it is given: each backend's
inventory (`<backend>.link.sha256`) must list exactly the plan's files in order (its roots, then
each job's outputs), each root's digest must be the digest of the bytes the selection of the given
source produces (so another program's directory is refused), each listed file on disk must be a
regular file whose SHA-256 is its inventory digest, and each trace record must match its plan step
and the inventory. On x86-64 each function of the two published LCB assembly files must hold every
byte of its stack slots in its frame and keep the stack pointer aligned at its calls (`checkFrames`).

Scope: the roots are bound to the given source; the job outputs (the linked executables and other
tool outputs) are bound only to the inventory and the trace, which must agree with each other. A
file replaced on disk while its inventory row is left alone is refused. A file replaced together
with its digest rewritten in both the inventory and the trace is not: this check has no
independent source for a tool output's digest. Binding the outputs to the image is R-0754's. -/

open Lean System Concrete Concrete.Driver Concrete.NativePolicy Concrete.Native

private def digests (text : String) : Except String (List (String × String)) := do
  let entries : List String ← fromJson? (← Json.parse text)
  entries.mapM fun entry => do
    let digest := (entry.takeEnd 64).toString
    let field := (entry.dropEnd 64).toString
    require (validDigest digest && field.endsWith "=" && field.length > 1)
      s!"malformed trace digest: {entry}"
    return ((field.dropEnd 1).toString, digest)

/-- Retain the field boundaries so controls can change a single field of a real published line. -/
private structure PublishedInvocation where
  job : String
  digest : String
  launcher : Option String
  argv : List String
  env : List String
  artifacts : String

private def PublishedInvocation.parse (line : String) : Except String PublishedInvocation := do
  let [header, arguments] := line.splitOn " argv=" | throw "missing argv"
  let [identity, launcher] := header.splitOn " launcher=" | throw "missing launcher"
  let [job, digest] := identity.splitOn " sha256=" | throw "missing executable digest"
  let launcher ← fromJson? (← Json.parse launcher)
  let [argv, tail] := arguments.splitOn " env=" | throw "missing environment"
  let argv ← fromJson? (← Json.parse argv)
  let [env, artifacts] := tail.splitOn " cwd=\".\" inputs=" | throw "missing stage directory or inputs"
  let env ← fromJson? (← Json.parse env)
  return ⟨job, digest, launcher, argv, env, artifacts⟩

private def checkRecord (inventory : List (String × String)) (step : Step)
    (record : PublishedInvocation) : Except String Unit := do
  let role := step.role.name.replace " " "-"
  let (tool, revision) := step.tool
  require (record.job == s!"job {role} tool={tool} revision={revision}") s!"bad identity for {role}"
  let expectedDigest := match step.action with
    | .process job => some job.executable.identity.digest
    | .lowerRuntime .. => hexDigest lcbIdentity.toUTF8
  require (some record.digest == expectedDigest) s!"unexpected executable digest for {role}"
  let expectedLauncher := step.launcher.map fun id => s!"{id.path}={id.digest}"
  require (record.launcher == expectedLauncher) s!"unexpected launcher for {role}"
  require (record.argv == step.arguments) s!"unexpected argv for {role}"
  let expectedEnv := match step.action with
    | .process job => job.env.toList.map fun (key, value) => s!"{key}={value}"
    | .lowerRuntime .. => []
  require (record.env == expectedEnv) s!"unexpected environment for {role}"
  let [inputs, tail] := record.artifacts.splitOn " outputs=" | throw "missing outputs"
  let [outputs, "0"] := tail.splitOn " exit=" | throw "expected a successful job"
  let inputs ← digests inputs
  let outputs ← digests outputs
  let localDigest (path : FilePath) : Except String (String × String) := do
    let some digest := inventory.lookup path.toString | throw s!"missing inventory row: {path}"
    return (path.toString, digest)
  let expected ← step.inputs.mapM fun input =>
    match input with
    | .local path => localDigest path
    | .pinned file => pure (file.path.toString, file.digest)
  require (inputs == expected) s!"unexpected ordered inputs for {role}"
  require (outputs == (← step.outputs.mapM localDigest)) s!"unexpected ordered outputs for {role}"

private def checkControls (inventory : List (String × String)) (step : Step)
    (record : PublishedInvocation) : Except String Unit := do
  let role := step.role.name.replace " " "-"
  let first := if record.digest.startsWith "0" then "1" else "0"
  let wrongDigest := first ++ (record.digest.drop 1).toString
  let launcherDigest := (step.launcher.map (·.digest)).getD record.digest
  let wrongLauncher := some s!"/foreign-launcher={launcherDigest}"
  let wrongEnv := record.env ++ ["CONCRETE_TRACE_CONTROL=1"]
  for (field, altered) in [
      ("executable digest", { record with digest := wrongDigest }),
      ("launcher", { record with launcher := wrongLauncher }),
      ("environment", { record with env := wrongEnv })] do
    match checkRecord inventory step altered with
    | .error reason =>
      require (reason == s!"unexpected {field} for {role}") s!"{field} control: {reason}"
    | .ok () => throw s!"accepted changed {field} for {role}"

/-- The inventory's rows as (file, digest): exactly the plan's files in order, each root with the
digest of the bytes the plan's selection produced for it. -/
private def checkInventory (plan : Plan) (inventory : String) :
    Except String (List (String × String)) := do
  require (inventory.endsWith "\n") "inventory does not end with a newline"
  let files ← ((inventory.splitOn "\n").dropLast).mapM fun line => do
    let [digest, file] := line.splitOn "  " | throw s!"malformed inventory row: {line}"
    require (validDigest digest) s!"malformed inventory digest: {line}"
    return (file, digest)
  let expected := plan.roots.map (·.1.toString) ++
    plan.steps.flatMap fun step => step.outputs.map FilePath.toString
  require (files.map (·.1) == expected) "the inventory does not list exactly the plan's files"
  for (path, bytes) in plan.roots do
    require (files.lookup path.toString == hexDigest bytes)
      s!"{path} is not the file the given source produces"
  return files

/-- The lines of each function of an assembly file LCB printed for x86-64 Linux, between its label
and its `.size` directive, with its name. -/
private def functions (assembly : String) : Except String (List (String × List String)) := do
  let lines := assembly.splitOn "\n"
  let names := lines.filterMap fun l =>
    if l.startsWith ".type " && l.endsWith ", @function" then
      some ((l.drop 6).dropEnd ", @function".length).toString else none
  require (!names.isEmpty) "no function"
  names.mapM fun name => do
    let body := (lines.dropWhile (· != s!"{name}:")).drop 1
    let inside := body.takeWhile (!·.startsWith ".size ")
    require (body.length > inside.length) s!"{name}: no label or no end"
    return (name, inside)

/-- A function's frame in bytes, and the slots it addresses from the frame pointer, each as its offset
below it and its width in bytes: the slot at `-OFFSET(%rbp)` is the `width` bytes from there up. -/
private structure Frame where
  size : Nat
  slots : List (Nat × Nat)

/-- The width of the access a `movq` or a `movl` makes, the two instructions with which LCB's code for
slice 0 reads and writes slots. -/
private def slotWidth : String → Option Nat
  | "movq" => some 8
  | "movl" => some 4
  | _ => none

/-- The instruction of a line, without its operands; empty for a label. -/
private def mnemonic (line : String) : String :=
  if line.startsWith "\t" then ((line.drop 1).takeWhile (· != ' ')).toString else ""

/-- The frame of a function. After the prologue (`pushq %rbp`, `movq %rsp, %rbp`, and one
`subq $FRAME, %rsp` unless the frame is empty) nothing but `leave` may move the stack pointer, `leave`
must be followed by `ret`, so nothing runs between them, and the frame pointer is named only in the
one slot `-OFFSET(%rbp)` of a `movq` or `movl`: LCB's code for slice 0 has no other form, and another
one is refused. An instruction is a line that starts with a tab, as LCB prints it; the text of any other line is read only for register names. -/
private def frameOf (body : List String) : Except String Frame := do
  let "\tpushq %rbp" :: "\tmovq %rsp, %rbp" :: rest := body | throw "not the expected prologue"
  let (size, rest) ← match rest with
    | [] => throw "an empty function"
    | first :: more =>
      if first.startsWith "\tsubq $" && first.endsWith ", %rsp" then
        match ((first.drop 7).dropEnd ", %rsp".length).toString.toNat? with
        | some n => pure (n, more)
        | none => throw s!"a frame that is not a number: {first}"
      else pure (0, rest)
  let mut slots := []
  for (line, next) in rest.zip (rest.drop 1 ++ [""]) do
    let instruction := mnemonic line
    require (["%rsp", "%esp", "%sp"].all (fun r => (line.splitOn r).length == 1) &&
        !["push", "pop", "enter"].any (instruction.startsWith ·))
      s!"the stack pointer moves after the prologue: {line}"
    if instruction.startsWith "leave" then
      require (line == "\tleave" && next == "\tret") s!"`leave` is not followed by `ret`: {next}"
    require (["%ebp", "%bp"].all fun r => (line.splitOn r).length == 1)
      s!"the frame pointer outside a slot: {line}"
    match line.splitOn "%rbp" with
    | [_] => pure ()
    | [before, after] =>
      let some width := slotWidth instruction | throw s!"a slot of unknown width: {line}"
      require (before.endsWith "(" && after.startsWith ")") s!"the frame pointer outside a slot: {line}"
      let operand := (before.dropEnd 1).toString
      let digits := (operand.takeEndWhile Char.isDigit).toString
      let some offset := digits.toNat? | throw s!"a slot without an offset: {line}"
      let sign := (operand.dropEnd digits.length).toString
      require (sign.endsWith " -" || sign.endsWith ",-") s!"a slot above the frame pointer: {line}"
      slots := (offset, width) :: slots
    | _ => throw s!"the frame pointer outside a slot: {line}"
  return ⟨size, slots⟩

/-- The check of one function (`checkFrames`). -/
private def checkFrame (body : List String) : Except String Unit := do
  let frame ← frameOf body
  require (frame.size % 16 == 0) s!"the frame of {frame.size} bytes misaligns the stack pointer"
  for (offset, width) in frame.slots do
    require (offset ≤ frame.size) s!"a slot at {offset} bytes is outside the frame of {frame.size}"
    require (width ≤ offset) s!"a slot of {width} bytes at {offset} reaches the saved frame pointer"

/-- **The x86-64 frames LCB printed**: in each function the frame is a multiple of 16 bytes and no
instruction between the prologue and the `ret` after a `leave` moves the stack pointer, so it is
aligned at every call as the System V ABI requires (it is 8 past a multiple of 16 at entry, and the
prologue pushes 8 bytes); and every byte of every slot is inside the frame, so a call's return
address never lands on one, and none reaches the saved frame pointer. No theorem states either on
this target: the AMD64 printer is under `P_lcb_compatibility` and `P_lcb_runtime_lowering`, and an
image that breaks them can still run correctly until a callee uses aligned vector moves or a slot
lives across a call. The final-image checker reads aarch64-linux images only.

Controls: every function that has what a control changes is judged again with one change, which breaks
one rule and keeps the others: a frame 8 bytes longer (alignment); the largest multiple of 16 that
stops short of the deepest slot as its frame (coverage); one slot moved to one byte less than its width
(the saved frame pointer); a call between a `leave` and its `ret`. Each is refused for that rule. -/
private def checkFrames (file assembly : String) : Except String Unit := do
  let refuses (name : String) (altered : List String) (reason : String) : Except String Unit :=
    match checkFrame altered with
    | .ok () => throw s!"{file}: {name}: the control for `{reason}` is accepted"
    | .error why => require ((why.splitOn reason).length == 2)
        s!"{file}: {name}: the control for `{reason}` is refused with {why}"
  for (name, body) in ← functions assembly do
    (checkFrame body).mapError (s!"{file}: {name}: {·}")
    let frame ← frameOf body
    let resized (size : Nat) := body.map fun l =>
      if l == s!"\tsubq ${frame.size}, %rsp" then s!"\tsubq ${size}, %rsp" else l
    let deepest := frame.slots.foldl (fun n slot => max n slot.1) 0
    unless frame.size == 0 do
      refuses name (resized (frame.size + 8)) "misaligns"
      unless deepest == 0 do refuses name (resized ((deepest - 1) / 16 * 16)) "outside the frame"
    let (above, rest) := body.span fun l => (l.splitOn "(%rbp)").length == 1
    if let slot :: below := rest then
      let some width := slotWidth (mnemonic slot) | throw s!"{file}: {name}: no slot in {slot}"
      let [before, after] := slot.splitOn "(%rbp)" | throw s!"{file}: {name}: no slot in {slot}"
      let moved := s!"{before.dropEndWhile Char.isDigit}{width - 1}(%rbp){after}"
      refuses name (above ++ moved :: below) "reaches the saved frame pointer"
    let (running, ending) := body.span (· != "\tleave")
    if let leave :: ret := ending then
      refuses name (running ++ leave :: s!"\tcall {name}" :: ret) "`leave` is not followed by `ret`"

/-- The published trace of `backend` against its inventory and the files on disk: a published file
that is absent or not a regular file, a digest that differs, or a trace that does not match, is the
check's verdict; a file that cannot be read for any other reason is a tool's failure
(`Concrete.CheckAnswer.present?`). -/
private def checkTrace (stage : FilePath) (backend : String) (plan : Plan) :
    Concrete.CheckAnswer.Check Unit := do
  let steps := plan.steps
  let published (file : String) : Concrete.CheckAnswer.Check String := do
    let some text ← Concrete.CheckAnswer.present? (IO.FS.readFile (stage / file))
      | Concrete.CheckAnswer.fail s!"missing published {file}"
    return text
  let trace ← published s!"{backend}.trace"
  let inventory ← published s!"{backend}.link.sha256"
  let files ← MonadExcept.ofExcept (checkInventory plan inventory)
  for (file, digest) in files do
    let path := stage / file
    let entry? ← Concrete.CheckAnswer.present? path.symlinkMetadata
    Concrete.CheckAnswer.require (entry?.any (·.type == .file)) s!"published {file} is absent or not a regular file"
    let (_, actual) ← readWithDigest path false
    Concrete.CheckAnswer.require (actual == some digest) s!"published {file} differs from its inventory digest"
  MonadExcept.ofExcept do
    let lines := (trace.splitOn "\n").dropLast
    require (trace.endsWith "\n" && lines.length == steps.length) s!"bad {backend} job count"
    for (step, line) in steps.zip lines do
      let record ← PublishedInvocation.parse line
      checkRecord files step record
      checkControls files step record

/-- The check: each backend's published directory against the plans of the given source
(`checkTrace`). Its inputs (the arguments, the target and policy the environment names) are not under
check: a missing or unusable one is a tool's failure, never the check's verdict. The compiler's
refusal of the source is the verdict (`CheckAnswer.accepted`). -/
def main (args : List String) : IO UInt32 := do
  let [stage, source] := args | throw (IO.userError "expected the published artifact directory and source")
  let some targetName ← IO.getEnv "CONCRETE_NATIVE_TARGET"
    | throw (IO.userError "missing CONCRETE_NATIVE_TARGET")
  let some policyPath ← IO.getEnv "CONCRETE_NATIVE_POLICY"
    | throw (IO.userError "missing CONCRETE_NATIVE_POLICY")
  let target ← IO.ofExcept (Target.decode targetName)
  let p ← loadFromStore target policyPath
  Concrete.CheckAnswer.check do
    let selected ← (selectBuild source none (pure target.lcb) (fun _ => pure ()) (fun _ => pure ())).run
    let plans ← Concrete.CheckAnswer.accepted source Refusal.render
      (selected >>= (selectionPlans · p stage)) (tool := (·.code == "TOOL-FAILURE"))
    for (backend, plan) in plans do
      checkTrace stage backend plan
    if target == .x86Linux then
      for file in ["lcb_body.s", "lcb_rt.s"] do
        MonadExcept.ofExcept (checkFrames file (← IO.FS.readFile (FilePath.mk stage / file)))
