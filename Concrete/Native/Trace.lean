import Concrete.Native.Plan

/-!
# Build traces and their acceptance (R-0743 step 7d.2)

A trace records one run of a plan, job by job: the step as run, the bytes of the executable it ran,
the bytes of each ordered input read just before it ran, the bytes of each output read after it
exited, its standard output and its exit status. `check` accepts a trace exactly when it ran the
plan's steps in order, each on the registered bytes: every executable and pinned input has the
policy's digest, every stage input is the plan root or the earlier output of that name with the
same bytes, every job exited 0, and the in-process lowering's output is the pinned backend's
lowering of its input. A rejection names the first failing job and its exact reason (`Reason`).

`checkFrom_sound` turns an accepted trace into the declarative `AcceptedFrom`, and
`check_steps` states that an accepted trace ran exactly the plan's steps, in order, each exiting 0.
The correspondence of a trace with what the operating system actually executed is the build
orchestration premise (`P_build_orchestration`); this module proves what the trace establishes.
-/

open System

namespace Concrete.Native

open NativePolicy

/-- One executed job. -/
structure Record where
  step : Step
  /-- The bytes of the executable the step ran (the in-process lowering: `lcbIdentity`'s UTF-8). -/
  binary : ByteArray
  inputs : List ByteArray
  outputs : List ByteArray
  stdout : String
  stderr : String
  exitCode : UInt32
  launcher : Option ByteArray

/-- The records of one run of a plan, in execution order. -/
structure Trace where
  records : List Record

/-- Why a trace is rejected: the job's index in the plan and the failing obligation. -/
inductive Reason where
  | missingJob (index : Nat) (expected : Role)
  | extraJob (index : Nat) (found : Role)
  | jobOrder (index : Nat) (expected found : Role)
  | executable (index : Nat)
  | invocation (index : Nat)
  | exit (index : Nat) (code : UInt32)
  | launcherBytes (index : Nat)
  | executableBytes (index : Nat)
  | inputCount (index : Nat)
  | substitutedInput (index : Nat) (path : FilePath)
  | outputCount (index : Nat)
  | lowering (index : Nat)
  deriving DecidableEq, Repr

def Role.name : Role → String
  | .handoff .llvmComponentObject => "LLVM component object"
  | .handoff .llvmLauncherObject => "LLVM launcher object"
  | .handoff .runtimeLowering => "runtime lowering"
  | .handoff .bodyAssembler => "body assembler"
  | .handoff .runtimeAssembler => "runtime assembler"
  | .handoff .linker => "linker"
  | .analysis => "analysis"

def Reason.render : Reason → String
  | .missingJob i r => s!"job {i} ({r.name}) did not run"
  | .extraJob i r => s!"job {i} ({r.name}) is not in the plan"
  | .jobOrder i e f => s!"job {i} ran the {f.name} where the plan requires the {e.name}"
  | .executable i => s!"job {i} ran another executable than the plan's"
  | .invocation i => s!"job {i} ran with other arguments, environment, directory, inputs or outputs"
  | .exit i c => s!"job {i} exited with status {c}"
  | .launcherBytes i => s!"job {i}'s launcher bytes do not have the pinned identity"
  | .executableBytes i => s!"job {i}'s executable bytes do not have the pinned identity"
  | .inputCount i => s!"job {i} read another number of inputs than it names"
  | .substitutedInput i p => s!"job {i} read other bytes for {p} than the registered ones"
  | .outputCount i => s!"job {i} wrote another number of outputs than it names"
  | .lowering i => s!"job {i}'s output is not the pinned backend's lowering of its input"

/-- The executable component of an action, compared before the rest of the invocation. -/
def Action.executable : Action → Option (FilePath × FilePath × String)
  | .process job => some (job.executable.identity.path, job.executable.identity.resolved,
      job.executable.revision)
  | .lowerRuntime _ _ _ => none

/-- The executable bytes have the step's pinned identity. -/
def Step.binaryOk (s : Step) (binary : ByteArray) : Bool :=
  match s.action with
  | .process job => hexDigest binary == some job.executable.identity.digest
  | .lowerRuntime _ _ _ => decide (binary = lcbIdentity.toUTF8)

def Step.launcher (s : Step) : Option Identity :=
  match s.action with
  | .process job => job.launcher
  | .lowerRuntime .. => none

def Step.launcherOk (s : Step) (bytes : Option ByteArray) : Bool :=
  match s.launcher, bytes with
  | none, none => true
  | some id, some bytes => hexDigest bytes == some id.digest
  | _, _ => false

/-- The bytes of a stage path among the available stage files (structural path equality). -/
def lookupPath (path : FilePath) : List (FilePath × ByteArray) → Option ByteArray
  | [] => none
  | (key, bytes) :: rest => if key = path then some bytes else lookupPath path rest

@[simp] theorem lookupPath_nil (path : FilePath) : lookupPath path [] = none := rfl

@[simp] theorem lookupPath_cons (path key : FilePath) (bytes : ByteArray)
    (rest : List (FilePath × ByteArray)) :
    lookupPath path ((key, bytes) :: rest) = if key = path then some bytes else lookupPath path rest :=
  rfl

/-- The file a lookup finds is in the list. -/
theorem lookupPath_mem {path : FilePath} {bytes : ByteArray} : ∀ {files : List (FilePath × ByteArray)},
    lookupPath path files = some bytes → (path, bytes) ∈ files
  | [], found => by cases found
  | (key, value) :: rest, found => by
    rw [lookupPath_cons] at found
    split at found
    · rename_i same
      cases found; subst same
      exact List.mem_cons_self
    · exact List.mem_cons_of_mem _ (lookupPath_mem found)

@[simp] theorem lookupPath_append (path : FilePath) (front back : List (FilePath × ByteArray)) :
    lookupPath path (front ++ back) = (lookupPath path front).or (lookupPath path back) := by
  induction front with
  | nil => rfl
  | cons entry rest ih =>
    obtain ⟨key, bytes⟩ := entry
    by_cases h : key = path <;> simp [h, ih]

/-- An input's bytes are registered: a pinned file has its policy digest, a stage file is the
root or the earlier output of that name. -/
def inputOk (avail : List (FilePath × ByteArray)) : Input → ByteArray → Bool
  | .pinned file, bytes => hexDigest bytes == some file.digest
  | .local path, bytes => decide (lookupPath path avail = some bytes)

/-- The in-process lowering's output is the pinned backend's lowering of its input. -/
def Step.loweringOk (s : Step) (inputs outputs : List ByteArray) : Bool :=
  match s.action, inputs, outputs with
  | .lowerRuntime target _ _, [input], [output] =>
    match lowerRuntime target input with
    | .ok lowered => decide (lowered = output)
    | .error _ => false
  | .lowerRuntime _ _ _, _, _ => false
  | .process _, _, _ => true

def checkInputs (index : Nat) (avail : List (FilePath × ByteArray)) :
    List Input → List ByteArray → Except Reason Unit
  | [], [] => .ok ()
  | input :: inputs, bytes :: rest =>
    if inputOk avail input bytes then checkInputs index avail inputs rest
    else .error (.substitutedInput index input.path)
  | _, _ => .error (.inputCount index)

/-- Check one record against its planned step, in the order the reasons are reported. -/
def checkStep (index : Nat) (avail : List (FilePath × ByteArray)) (s : Step) (r : Record) :
    Except Reason Unit :=
  if r.step.role ≠ s.role then .error (.jobOrder index s.role r.step.role)
  else if r.step.action.executable ≠ s.action.executable then .error (.executable index)
  else if r.exitCode ≠ 0 then .error (.exit index r.exitCode)
  else if s.binaryOk r.binary = false then .error (.executableBytes index)
  else if s.launcherOk r.launcher = false then .error (.launcherBytes index)
  else match checkInputs index avail s.inputs r.inputs with
    | .error e => .error e
    | .ok () =>
      if r.outputs.length ≠ s.outputs.length then .error (.outputCount index)
      else if s.loweringOk r.inputs r.outputs = false then .error (.lowering index)
      else if r.step ≠ s then .error (.invocation index)
      else .ok ()

/-- The stage files available after a step: those before it and its outputs. -/
def Step.produce (avail : List (FilePath × ByteArray)) (s : Step) (r : Record) :
    List (FilePath × ByteArray) :=
  avail ++ s.outputs.zip r.outputs

def checkFrom (index : Nat) (avail : List (FilePath × ByteArray)) :
    List Step → List Record → Except Reason Unit
  | [], [] => .ok ()
  | s :: _, [] => .error (.missingJob index s.role)
  | [], r :: _ => .error (.extraJob index r.step.role)
  | s :: steps, r :: records => do
    checkStep index avail s r
    checkFrom (index + 1) (s.produce avail r) steps records

/-- Accept a trace of `plan`. -/
def check (plan : Plan) (trace : Trace) : Except Reason Unit :=
  checkFrom 0 plan.roots plan.steps trace.records

/-! ## What acceptance establishes -/

/-- Each input's bytes are registered, in order (`inputOk`). -/
def InputsOk (avail : List (FilePath × ByteArray)) : List Input → List ByteArray → Prop
  | [], [] => True
  | input :: inputs, bytes :: rest => inputOk avail input bytes = true ∧ InputsOk avail inputs rest
  | _, _ => False

/-- One record ran its planned step on the registered bytes. -/
structure StepAccepted (avail : List (FilePath × ByteArray)) (s : Step) (r : Record) : Prop where
  step : r.step = s
  exit : r.exitCode = 0
  binary : s.binaryOk r.binary = true
  launcher : s.launcherOk r.launcher = true
  inputs : InputsOk avail s.inputs r.inputs
  outputs : r.outputs.length = s.outputs.length
  lowering : s.loweringOk r.inputs r.outputs = true

/-- Every record ran its planned step, in order, on the roots and earlier outputs. -/
def AcceptedFrom : List (FilePath × ByteArray) → List Step → List Record → Prop
  | _, [], [] => True
  | avail, s :: steps, r :: records =>
    StepAccepted avail s r ∧ AcceptedFrom (s.produce avail r) steps records
  | _, _, _ => False

theorem checkInputs_sound {index : Nat} {avail : List (FilePath × ByteArray)} :
    ∀ {inputs : List Input} {bytes : List ByteArray}, checkInputs index avail inputs bytes = .ok () →
      InputsOk avail inputs bytes
  | [], [], _ => trivial
  | [], _ :: _, h => by simp [checkInputs] at h
  | _ :: _, [], h => by simp [checkInputs] at h
  | input :: inputs, b :: bs, h => by
    unfold checkInputs at h
    split at h
    · exact ⟨by assumption, checkInputs_sound h⟩
    · cases h

theorem checkStep_sound {index : Nat} {avail : List (FilePath × ByteArray)} {s : Step}
    {r : Record} (h : checkStep index avail s r = .ok ()) : StepAccepted avail s r := by
  unfold checkStep at h
  split at h; · cases h
  split at h; · cases h
  split at h; · cases h
  next hexit =>
  split at h; · cases h
  next hbinary =>
  split at h; · cases h
  next hlauncher =>
  split at h
  · cases h
  next hinputs =>
  split at h; · cases h
  next houtputs =>
  split at h; · cases h
  next hlowering =>
  split at h; · cases h
  next hstep =>
  exact ⟨Classical.not_not.mp hstep, Classical.not_not.mp hexit, by simpa using hbinary,
    by simpa using hlauncher, checkInputs_sound hinputs, Classical.not_not.mp houtputs, by simpa using hlowering⟩

theorem checkFrom_sound :
    ∀ {index : Nat} {avail : List (FilePath × ByteArray)} {steps : List Step}
      {records : List Record}, checkFrom index avail steps records = .ok () →
        AcceptedFrom avail steps records
  | _, _, [], [], _ => trivial
  | _, _, _ :: _, [], h => by simp [checkFrom] at h
  | _, _, [], _ :: _, h => by simp [checkFrom] at h
  | _, _, _ :: _, _ :: _, h => by
    simp only [checkFrom, bind, Except.bind] at h
    split at h
    · cases h
    next hstep => exact ⟨checkStep_sound hstep, checkFrom_sound h⟩

theorem AcceptedFrom.steps :
    ∀ {avail : List (FilePath × ByteArray)} {steps : List Step} {records : List Record},
      AcceptedFrom avail steps records →
        records.map Record.step = steps ∧ ∀ r ∈ records, r.exitCode = 0
  | _, [], [], _ => ⟨rfl, by simp⟩
  | _, _ :: _, [], h => h.elim
  | _, [], _ :: _, h => h.elim
  | _, _ :: _, _ :: _, ⟨step, rest⟩ => by
    obtain ⟨map, exit⟩ := AcceptedFrom.steps rest
    refine ⟨by simp [step.step, map], ?_⟩
    intro r member
    cases member with
    | head => exact step.exit
    | tail _ member => exact exit r member

/-- **An accepted trace ran the plan's jobs in order**: its records are exactly the plan's steps,
in plan order, and every job exited 0. -/
theorem check_steps {plan : Plan} {trace : Trace} (accepted : check plan trace = .ok ()) :
    trace.records.map Record.step = plan.steps ∧ ∀ r ∈ trace.records, r.exitCode = 0 :=
  (checkFrom_sound accepted).steps

/-- Position-by-position binding of the full input list, including platform libraries and SDK
stubs. Local inputs refer to the roots or outputs of preceding records. -/
def OrderedInputs (avail : List (FilePath × ByteArray)) : List Input → List ByteArray → Prop
  | [], [] => True
  | input :: inputs, bytes :: rest =>
    (match input with
     | .pinned file => hexDigest bytes = some file.digest
     | .local path => lookupPath path avail = some bytes) ∧ OrderedInputs avail inputs rest
  | _, _ => False

/-- The planned invocation and recorded executable and inputs at each position of a trace. -/
def OrderedJobs : List (FilePath × ByteArray) → List Step → List Record → Prop
  | _, [], [] => True
  | avail, s :: steps, r :: records =>
    r.step = s ∧ r.exitCode = 0 ∧ r.outputs.length = s.outputs.length ∧
    (match s.action with
     | .process job => hexDigest r.binary = some job.executable.identity.digest
     | .lowerRuntime .. => r.binary = lcbIdentity.toUTF8) ∧
    (match s.launcher, r.launcher with
     | none, none => True
     | some id, some bytes => hexDigest bytes = some id.digest
     | _, _ => False) ∧
    OrderedInputs avail s.inputs r.inputs ∧ OrderedJobs (s.produce avail r) steps records
  | _, _, _ => False

private theorem InputsOk.ordered {avail : List (FilePath × ByteArray)} :
    ∀ {inputs bytes}, InputsOk avail inputs bytes → OrderedInputs avail inputs bytes
  | [], [], _ => trivial
  | [], _ :: _, h => h
  | _ :: _, [], h => h
  | .pinned _ :: _, _ :: _, ⟨ok, rest⟩ =>
    ⟨by simpa [inputOk] using ok, InputsOk.ordered rest⟩
  | .local _ :: _, _ :: _, ⟨ok, rest⟩ =>
    ⟨by simpa [inputOk] using ok, InputsOk.ordered rest⟩

private theorem AcceptedFrom.ordered :
    ∀ {avail steps records}, AcceptedFrom avail steps records → OrderedJobs avail steps records
  | _, [], [], _ => trivial
  | _, [], _ :: _, h => h
  | _, _ :: _, [], h => h
  | _, s :: _, r :: _, ⟨job, rest⟩ =>
    ⟨job.step, job.exit, job.outputs, by
       have ok := job.binary
       cases action : s.action <;> simpa [Step.binaryOk, action] using ok,
     by
       have ok := job.launcher
       cases launcher : s.launcher <;> cases bytes : r.launcher <;>
         simp [Step.launcherOk, launcher, bytes] at ok ⊢ <;> exact ok,
     job.inputs.ordered, AcceptedFrom.ordered rest⟩

theorem check_orderedJobs {plan : Plan} {trace : Trace} (accepted : check plan trace = .ok ()) :
    OrderedJobs plan.roots plan.steps trace.records :=
  (checkFrom_sound accepted).ordered

/-! ## Inversion lemmas (owned here, used by `Concrete.Native.Handoff`) -/

/-- The bytes of the stage inputs among ordered inputs, in order. -/
def localBytes : List Input → List ByteArray → List ByteArray
  | input :: inputs, bytes :: rest =>
    match input.localPath? with
    | some _ => bytes :: localBytes inputs rest
    | none => localBytes inputs rest
  | _, _ => []

/-- The bytes of a record's stage inputs, in order: the objects a link consumes. -/
def Record.localInputs (r : Record) : List ByteArray := localBytes r.step.inputs r.inputs

theorem Record.localInputs_eq (r : Record) : r.localInputs = localBytes r.step.inputs r.inputs := rfl

theorem InputsOk.localBytes {avail : List (FilePath × ByteArray)} :
    ∀ {inputs : List Input} {bytes : List ByteArray}, InputsOk avail inputs bytes →
      (Concrete.Native.localBytes inputs bytes).map some =
        (inputs.filterMap Input.localPath?).map (fun path => lookupPath path avail)
  | [], [], _ => rfl
  | [], _ :: _, h => h.elim
  | _ :: _, [], h => h.elim
  | .pinned _ :: _, _ :: _, ⟨_, rest⟩ => by
    simpa [Concrete.Native.localBytes, Input.localPath?, List.filterMap_cons] using
      InputsOk.localBytes rest
  | .local path :: _, b :: _, ⟨ok, rest⟩ => by
    simp only [inputOk, decide_eq_true_eq] at ok
    simp [Concrete.Native.localBytes, Input.localPath?, ok, InputsOk.localBytes rest]

theorem InputsOk.single {avail : List (FilePath × ByteArray)} {path : FilePath}
    {bytes : List ByteArray} (h : InputsOk avail [.local path] bytes) :
    ∃ b, bytes = [b] ∧ lookupPath path avail = some b := by
  match bytes, h with
  | [b], ⟨ok, _⟩ =>
    simp only [inputOk, decide_eq_true_eq] at ok
    exact ⟨b, rfl, ok⟩

theorem AcceptedFrom.cons_inv {avail : List (FilePath × ByteArray)} {s : Step} {steps : List Step}
    {records : List Record} (h : AcceptedFrom avail (s :: steps) records) :
    ∃ r rest, records = r :: rest ∧ StepAccepted avail s r ∧
      AcceptedFrom (s.produce avail r) steps rest := by
  match records, h with
  | r :: rest, ⟨step, tail⟩ => exact ⟨r, rest, rfl, step, tail⟩

theorem AcceptedFrom.nil_inv {avail : List (FilePath × ByteArray)} {records : List Record}
    (h : AcceptedFrom avail [] records) : records = [] := by
  match records, h with
  | [], _ => rfl

theorem StepAccepted.output {avail : List (FilePath × ByteArray)} {s : Step} {r : Record}
    {output : FilePath} (h : StepAccepted avail s r) (outputs : s.outputs = [output]) :
    ∃ o, r.outputs = [o] ∧ s.produce avail r = avail ++ [(output, o)] := by
  have length := h.outputs
  rw [outputs] at length
  match hr : r.outputs, length with
  | [o], _ => exact ⟨o, rfl, by simp [Step.produce, outputs, hr]⟩

theorem StepAccepted.lowered {avail : List (FilePath × ByteArray)} {role : Role}
    {target : Backend.LCB.Target} {input output : FilePath} {r : Record} {i o : ByteArray}
    (h : StepAccepted avail ⟨role, .lowerRuntime target input output⟩ r)
    (inputs : r.inputs = [i]) (outputs : r.outputs = [o]) : lowerRuntime target i = .ok o := by
  have ok := h.lowering
  rw [inputs, outputs] at ok
  simp only [Step.loweringOk] at ok
  split at ok
  · next lowered h => simp only [decide_eq_true_eq] at ok; rw [h, ok]
  · cases ok

end Concrete.Native
