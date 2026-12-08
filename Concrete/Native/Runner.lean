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

The runner refuses unauthorized jobs before any process IO. `check` accepts or rejects its trace,
and `Concrete.Native.Handoff` states what acceptance establishes. That the recorded bytes and statuses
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

/-- The runner's process effect carries the authorization of the exact job it receives. -/
structure RunnerOps (m : Type → Type) (policy : Policy) where
  readInput : FilePath → Input → m ByteArray
  readPinned : Identity → m ByteArray
  pathExists : FilePath → m Bool
  start : AuthorizedJob policy → m (Option ByteArray × IO.Process.Output)
  readOutput : FilePath → FilePath → m ByteArray
  writeNew : FilePath → ByteArray → m Unit

def runnerIO (policy : Policy) : RunnerOps IO policy where
  readInput := Concrete.Native.readInput
  readPinned := NativePolicy.readPinned
  pathExists path := path.pathExists
  start := AuthorizedJob.start
  readOutput stage output :=
    withContext s!"read job output {output}" (IO.FS.readBinFile (stage / output))
  writeNew := NativePolicy.writeNew

/-- Run one step in the stage directory and record it. -/
def Step.runWith {m : Type → Type} [Monad m] [MonadExceptOf IO.Error m] {policy : Policy}
    (ops : RunnerOps m policy) (stage : FilePath) (s : Step) : m Record := do
  match s.action with
  | .process job =>
    if authorized : policy.authorizes job = true then
      unless job.cwd == stage do
        throw (IO.userError s!"job directory does not match its stage: {stage}")
      let inputs ← s.inputs.mapM (ops.readInput stage)
      let binary ← ops.readPinned job.executable.identity
      for output in job.outputs do
        if ← ops.pathExists (stage / output) then
          throw (IO.userError s!"stage output exists before its job ran: {output}")
      let (launcher, result) ← ops.start ⟨job, authorized⟩
      let outputs ← if result.exitCode == 0 then
          job.outputs.toList.mapM fun output =>
            ops.readOutput stage output
        else pure []
      return ⟨s, binary, inputs, outputs, result.stdout, result.stderr, result.exitCode, launcher⟩
    else
      throw (IO.userError s!"native executable or launcher is not authorized: {job.executable.identity.path}")
  | .lowerRuntime target _ output =>
    let inputs ← s.inputs.mapM (ops.readInput stage)
    let some input := inputs.head? | throw (IO.userError "runtime lowering has no input")
    match lowerRuntime target input with
    | .ok lowered =>
      ops.writeNew (stage / output) lowered
      return ⟨s, lcbIdentity.toUTF8, inputs, [lowered], "", "", 0, none⟩
    | .error message => return ⟨s, lcbIdentity.toUTF8, inputs, [], "", message, 1, none⟩

def Step.run (policy : Policy) (stage : FilePath) (s : Step) : IO Record :=
  s.runWith (runnerIO policy) stage

/-- An unauthorized process step refuses before any runner effects. -/
theorem Step.run_unauthorized (policy : Policy) (stage : FilePath) (role : Role) (job : Job)
    (denied : policy.authorizes job = false) :
    (Step.mk role (.process job)).run policy stage =
      throw (IO.userError s!"native executable or launcher is not authorized: {job.executable.identity.path}") := by
  simp [Step.run, Step.runWith, denied]

/-- Run the steps in order up to the first failing step. -/
def runSteps {m : Type → Type} [Monad m] [MonadExceptOf IO.Error m] {policy : Policy}
    (ops : RunnerOps m policy) (stage : FilePath) (steps : List Step) : m (List Record) := do
  let mut records := #[]
  for s in steps do
    let record ← s.runWith ops stage
    records := records.push record
    if record.exitCode != 0 then break
  return records.toList

def runWith {m : Type → Type} [Monad m] [MonadExceptOf IO.Error m] {policy : Policy}
    (ops : RunnerOps m policy) (stage : FilePath) (plan : Plan) : m Trace := do
  for (path, bytes) in plan.roots do
    ops.writeNew (stage / path) bytes
  return ⟨← runSteps ops stage plan.steps⟩

/-- Run the plan in the empty stage. Every job names the stage as its working directory. -/
def run (policy : Policy) (stage : FilePath) (plan : Plan) : IO Trace :=
  runWith (runnerIO policy) stage plan

/-- Instrument the sole spawn effect of the same runner. The log is outside the exception
transformer so attempts remain visible even when a subsequent operation refuses. -/
def RunnerOps.observe {m : Type → Type} [Monad m] {policy : Policy}
    (ops : RunnerOps (ExceptT IO.Error m) policy) :
    RunnerOps (ExceptT IO.Error (StateT (List (AuthorizedJob policy)) m)) policy where
  readInput stage input := ExceptT.mk (liftM (ops.readInput stage input).run)
  readPinned id := ExceptT.mk (liftM (ops.readPinned id).run)
  pathExists path := ExceptT.mk (liftM (ops.pathExists path).run)
  start job := ExceptT.mk do
    modify (job :: ·)
    liftM (ops.start job).run
  readOutput stage path := ExceptT.mk (liftM (ops.readOutput stage path).run)
  writeNew path bytes := ExceptT.mk (liftM (ops.writeNew path bytes).run)

private def observedJobs {policy : Policy} {α : Type}
    (result : α × List (AuthorizedJob policy)) : α × List Job :=
  (result.1, result.2.map Subtype.val)

def runStepsObserved {m : Type → Type} [Monad m] {policy : Policy}
    (ops : RunnerOps (ExceptT IO.Error m) policy) (stage : FilePath) (steps : List Step) :
    m (Except IO.Error (List Record) × List Job) :=
  observedJobs <$> (runSteps ops.observe stage steps).run.run []

def runObserved {m : Type → Type} [Monad m] {policy : Policy}
    (ops : RunnerOps (ExceptT IO.Error m) policy) (stage : FilePath) (plan : Plan) :
    m (Except IO.Error Trace × List Job) :=
  observedJobs <$> (runWith ops.observe stage plan).run.run []

private theorem spawn_authorized {policy : Policy} {events : List (AuthorizedJob policy)}
    {event : Job} (observed : event ∈ events.map Subtype.val) :
    event.executable ∈ policy.executables ∧ event.launcher = policy.launcher := by
  obtain ⟨checked, _, rfl⟩ := List.mem_map.mp observed
  simpa [Policy.authorizes] using checked.property

/-- Every spawn attempt observed in the very same step runner, including on refusal, names
an executable and launcher authorized together by the policy. -/
theorem runSteps_spawns_authorized {policy : Policy}
    (ops : RunnerOps (ExceptT IO.Error Id) policy) (stage : FilePath) (steps : List Step)
    (event : Job) (observed : event ∈ (runStepsObserved ops stage steps).2) :
    event.executable ∈ policy.executables ∧ event.launcher = policy.launcher :=
  spawn_authorized observed

/-- Root creation and all steps of a plan share the same authorized spawn boundary. -/
theorem run_spawns_authorized {policy : Policy}
    (ops : RunnerOps (ExceptT IO.Error Id) policy) (stage : FilePath) (plan : Plan)
    (event : Job) (observed : event ∈ (runObserved ops stage plan).2) :
    event.executable ∈ policy.executables ∧ event.launcher = policy.launcher :=
  spawn_authorized observed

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
def Trace.render (trace : Trace) : String :=
  let json {α : Type} [Lean.ToJson α] (value : α) := (Lean.toJson value).compress
  String.join <| trace.records.map fun r =>
    let (tool, revision) := r.step.tool
    let inputs := (r.step.inputs.zip r.inputs).map fun (i, b) => s!"{i.path}={hex b}"
    let outputs := (r.step.outputs.zip r.outputs).map fun (o, b) => s!"{o}={hex b}"
    let env := match r.step.action with
      | .process job => job.env.toList.map fun (k, v) => k ++ "=" ++ v
      | .lowerRuntime .. => []
    let launcher := match r.step.action, r.launcher with
      | .process job, some bytes => job.launcher.map fun (id : Identity) => s!"{id.path}={hex bytes}"
      | _, _ => none
    s!"job {r.step.role.name.replace " " "-"} tool={tool} revision={revision} sha256={hex r.binary} " ++
      s!"launcher={json launcher} argv={json r.step.arguments} env={json env} cwd=\".\" inputs={json inputs} outputs={json outputs} " ++
      s!"exit={r.exitCode}\n"

end Concrete.Native
