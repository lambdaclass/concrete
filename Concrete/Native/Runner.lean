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
  exact of_decide_eq_true checked.property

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
  String.join ((trace.files plan).map fun (path, bytes) => inventoryLine (hex bytes) path.toString)

private theorem hex_oneLine (bytes : ByteArray) : 10 ∉ (hex bytes).toUTF8.data.toList := by
  unfold hex hexDigest
  cases Artifact.Sha256.hashStreaming bytes with
  | none => decide
  | some digest => exact digestHex_oneLine digest

/-- **The lines of the inventory**: every line is the `inventoryLine` of a file of the run and a digest
with no newline, and for every file of the run whose bytes SHA-256 accepts, the line of its digest and
path is among them. -/
theorem Trace.inventory_lines (plan : Plan) (trace : Trace) :
    ∃ ls : List String, trace.inventory plan = String.join ls ∧
      (∀ s ∈ ls, ∃ d file, file ∈ trace.files plan ∧ 10 ∉ d.toUTF8.data.toList ∧
        s = inventoryLine d file.1.toString) ∧
      ∀ path bytes digest, (path, bytes) ∈ trace.files plan → Artifact.Sha256.hashStreaming bytes = some digest →
        inventoryLine (digestHex digest) path.toString ∈ ls := by
  refine ⟨(trace.files plan).map fun (path, bytes) => inventoryLine (hex bytes) path.toString, rfl, ?_, ?_⟩
  · intro s hs
    obtain ⟨file, mem, rfl⟩ := List.mem_map.mp hs
    exact ⟨_, file, mem, hex_oneLine _, rfl⟩
  · intro path bytes digest mem h
    refine List.mem_map.mpr ⟨(path, bytes), mem, ?_⟩
    simp [hex, hexDigest_of_hash h]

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
