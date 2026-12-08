import Concrete.Native.Trace
import Concrete.Native.Process

/-!
# The native process runner (R-0743 step 7d.2)

`run` executes a plan in a private stage directory and records its trace: it writes the plan's
roots with exclusive creation, then runs each step in order. For a process step it reads the
executable and every pinned input through `readPinned` (the declared path must resolve to the
policy's resolved path, and the bytes must have the policy's digest), reads every stage input,
starts the executable with exactly the job's argv, environment and working directory (no
inheritance, no shell), and reads the outputs back after exit. The in-process runtime lowering
reads its input, lowers it through the pinned LCB library (`lowerRuntime`) and writes its output
with exclusive creation. The first failing step ends the run; `check` then names it.

The runner proves nothing itself: `check` accepts or rejects the trace it returns, and
`Concrete.Native.Handoff` states what acceptance establishes. That the recorded bytes and statuses
are what the operating system ran is `P_build_orchestration`.

The same runner runs analysis jobs (`Role.analysis`, such as `Policy.disassemble` for the stack
analyzer), whose product is the recorded standard output.
-/

open System

set_option autoImplicit false

namespace Concrete.Native

open NativePolicy

private def readInput (stage : FilePath) : Input → IO ByteArray
  | .pinned file => readPinned file
  | .local path => withContext s!"read stage input {path}" (IO.FS.readBinFile (stage / path))

/-- Run one step in the stage directory and record it. -/
def Step.run (stage : FilePath) (s : Step) : IO Record := do
  match s.action with
  | .process job =>
    unless job.cwd == some stage do
      throw (IO.userError s!"job directory does not match its stage: {stage}")
    let inputs ← s.inputs.mapM (readInput stage)
    let binary ← readPinned job.executable.identity
    for output in job.outputs do
      if ← (stage / output).pathExists then
        throw (IO.userError s!"stage output exists before its job ran: {output}")
    let (launcher, result) ← job.start
    let outputs ← if result.exitCode == 0 then
        job.outputs.toList.mapM fun output =>
          withContext s!"read job output {output}" (IO.FS.readBinFile (stage / output))
      else pure []
    return ⟨s, binary, inputs, outputs, result.stdout, result.stderr, result.exitCode, launcher⟩
  | .lowerRuntime target _ output =>
    let inputs ← s.inputs.mapM (readInput stage)
    let some input := inputs.head? | throw (IO.userError "runtime lowering has no input")
    match lowerRuntime target input with
    | .ok lowered =>
      writeNew (stage / output) lowered
      return ⟨s, lcbIdentity.toUTF8, inputs, [lowered], "", "", 0, none⟩
    | .error message => return ⟨s, lcbIdentity.toUTF8, inputs, [], "", message, 1, none⟩

/-- Run `plan` in the empty stage directory `stage` and record its trace. Every process job of the
plan names `stage` as its working directory. -/
def run (stage : FilePath) (plan : Plan) : IO Trace := do
  for (path, bytes) in plan.roots do
    writeNew (stage / path) bytes
  let mut records := #[]
  for s in plan.steps do
    let record ← s.run stage
    records := records.push record
    if record.exitCode != 0 then break
  return ⟨records.toList⟩

/-! ## Rendering -/

private def hex (bytes : ByteArray) : String := (hexDigest bytes).getD "unhashable"

/-- The roots, then each job's outputs, in order. -/
def Trace.files (trace : Trace) (plan : Plan) : List (FilePath × ByteArray) :=
  plan.roots ++ trace.records.flatMap fun r => r.step.outputs.zip r.outputs

/-- The `sha256sum` inventory of a run. -/
def Trace.inventory (plan : Plan) (trace : Trace) : String :=
  String.join ((trace.files plan).map fun (path, bytes) => s!"{hex bytes}  {path}\n")

/-- One line per job: role, executable identity and digest, argv, environment, input and output
digests and exit status. The stage directory, which a run renames into place, is written `.`. -/
def Trace.render (stage : FilePath) (trace : Trace) : String :=
  let local_ (s : String) := s.replace stage.toString "."
  String.join <| trace.records.map fun r =>
    let (tool, revision) := r.step.tool
    let inputs := (r.step.inputs.zip r.inputs).map fun (i, b) => s!"{i.path}={hex b}"
    let outputs := (r.step.outputs.zip r.outputs).map fun (o, b) => s!"{o}={hex b}"
    let (argv, env, cwd) : List String × List String × Option String := match r.step.action with
      | .process job =>
        (job.argv.toList.map local_, job.env.toList.map (fun (k, v) => k ++ "=" ++ local_ v),
          some (local_ job.cwd.toString))
      | .lowerRuntime _ _ _ => (r.step.arguments, [], some ".")
    let launcher := match r.step.action, r.launcher with
      | .process job, some bytes => job.launcher.map fun (id : Identity) => s!"{id.path}={hex bytes}"
      | _, _ => none
    s!"job {r.step.role.name.replace " " "-"} tool={tool} revision={revision} sha256={hex r.binary} " ++
      s!"launcher={repr launcher} argv={repr argv} env={repr env} cwd={repr cwd} inputs={repr inputs} outputs={repr outputs} " ++
      s!"exit={r.exitCode}\n"

end Concrete.Native
