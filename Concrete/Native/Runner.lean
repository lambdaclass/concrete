import Concrete.Native.Trace
import Concrete.Native.Process

/-!
# The native process runner (R-0743 step 7d.2)

`run` executes a plan in a stage directory and records its trace: it writes the plan's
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

namespace Concrete.Native

open NativePolicy

private def readInput (stage : FilePath) : Input → IO ByteArray
  | .pinned file => readPinned file
  | .local path => withContext s!"read stage input {path}" (IO.FS.readBinFile (stage / path))

/-- Run one step in the stage directory and record it. -/
def Step.run (stage : FilePath) (s : Step) : IO Record := do
  match s.action with
  | .process job =>
    unless job.cwd == stage do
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

private def inputHex (reuse : Bool) (input : Input) (bytes : ByteArray) : String :=
  match reuse, input with
  | true, .pinned id => id.digest
  | _, _ => hex bytes

private def binaryHex (reuse : Bool) (r : Record) : String :=
  match reuse, r.step.action with
  | true, .process job => job.executable.identity.digest
  | _, _ => hex r.binary

private def launcherHex (reuse : Bool) (r : Record) : Option String :=
  r.launcher.bind fun bytes =>
    r.step.launcher.map fun id => s!"{id.path}={if reuse then id.digest else hex bytes}"

private def renderRecord (reuse : Bool) (r : Record) : String :=
  let json {α : Type} [Lean.ToJson α] (value : α) := (Lean.toJson value).compress
  let (tool, revision) := r.step.tool
  let inputs := (r.step.inputs.zip r.inputs).map fun (i, b) => s!"{i.path}={inputHex reuse i b}"
  let outputs := (r.step.outputs.zip r.outputs).map fun (o, b) => s!"{o}={hex b}"
  let env := match r.step.action with
    | .process job => job.env.toList.map fun (k, v) => k ++ "=" ++ v
    | .lowerRuntime .. => []
  s!"job {r.step.role.name.replace " " "-"} tool={tool} revision={revision} sha256={binaryHex reuse r} " ++
    s!"launcher={json (launcherHex reuse r)} argv={json r.step.arguments} env={json env} cwd=\".\" inputs={json inputs} outputs={json outputs} " ++
    s!"exit={r.exitCode}\n"

/-- One line per job: role, executable identity and digest, argv, environment, input and output
digests and exit status. The stage directory, which a run renames into place, is written `.`. -/
def Trace.render (trace : Trace) : String :=
  String.join (trace.records.map (renderRecord false))

/-- Render an accepted trace using the pin digests already checked against its recorded bytes. -/
def Trace.renderAccepted (trace : Trace) {plan : Plan} (_ : check plan trace = .ok ()) : String :=
  String.join (trace.records.map (renderRecord true))

private theorem renderInputs_eq {avail : List (FilePath × ByteArray)} :
    ∀ {inputs bytes}, OrderedInputs avail inputs bytes →
      (inputs.zip bytes).map (fun (i, b) => s!"{i.path}={inputHex true i b}") =
      (inputs.zip bytes).map (fun (i, b) => s!"{i.path}={inputHex false i b}")
  | [], _, _ => rfl
  | _ :: _, [], _ => rfl
  | .local _ :: _, _ :: _, ⟨_, rest⟩ => by
    simp only [List.zip_cons_cons, List.map_cons, renderInputs_eq rest]
    rfl
  | .pinned _ :: _, _ :: _, ⟨digest, rest⟩ => by
    simp only [List.zip_cons_cons, List.map_cons, renderInputs_eq rest]
    simp [inputHex, hex, digest]

private theorem renderRecords_eq :
    ∀ {avail steps records}, OrderedJobs avail steps records →
      records.map (renderRecord true) = records.map (renderRecord false)
  | _, [], [], _ => rfl
  | _, [], _ :: _, h => False.elim h
  | _, _ :: _, [], h => False.elim h
  | _, s :: _, r :: _, ⟨step, _, _, binary, launcher, inputs, rest⟩ => by
    subst s
    have binaryEq : binaryHex true r = binaryHex false r := by
      cases action : r.step.action <;> simp_all [binaryHex, hex]
    have launcherEq : launcherHex true r = launcherHex false r := by
      cases id : r.step.launcher <;> cases bytes : r.launcher <;>
        simp_all [launcherHex, hex]
    simp only [List.map_cons, renderRecords_eq rest, List.cons.injEq, and_true]
    unfold renderRecord
    rw [binaryEq, launcherEq, renderInputs_eq inputs]

/-- Pin reuse preserves the rendered bytes of the very trace accepted by the checker. -/
theorem Trace.renderAccepted_eq_render {plan : Plan} {trace : Trace}
    (accepted : check plan trace = .ok ()) :
    trace.renderAccepted accepted = trace.render := by
  simp only [Trace.renderAccepted, Trace.render, renderRecords_eq (check_orderedJobs accepted)]

end Concrete.Native
