import Concrete.Native.Build

/-!
# Reproducing a publication (R-0743 step 7d.4)

Besides the kernel's term (`Concrete.Native.Verify`), `concrete verify` checks that a published
directory is exactly what this compiler publishes for the source under the loaded native tool
policy, given the published native outputs (objects and executable). Nothing the publication
records is taken as the expected value: the verifier derives every file it can from the source,
the policy and the native outputs, and compares bytes.

1. **Run** (`publishedOps`, `run`): the build's own runner (`Native.runWith`) runs each backend's
   plan (`selectionPlans` of the verifier's own selection of the source, `Driver.selectBuild`) over
   the publication as the verifier read it once (`Snapshot`). It differs from the build's runner in
   three operations only: nothing is written; a process job is not started, it exits 0 with no
   output, and its outputs are the published files of its output names; and the check that an
   output is absent before its job runs is skipped. Every executable, launcher and pinned input is
   read through `readPinned` (its resolved path and its digest checked against the policy), and the
   runtime input is lowered in process (`lowerRuntime`), as the build does.
2. **Check** (`check`, in this order, naming the first failure): every file of the recorded trace
   (`Trace.files`: the plan's roots, among them the body the verifier's selection assembled, and
   every job's outputs, among them the runtime lowering's) is the published file of its name; the
   plan's checker accepts the trace (`Native.check`); the published `<backend>.link.sha256` and
   `<backend>.trace` are the trace's inventory and rendering (the build writes
   `Trace.renderAccepted`, which is `Trace.render`, `Trace.renderAccepted_eq_render`);
   `runtime-premises.txt` is `Premises.runtimeReceipt`; the published receipt's tool pins are those
   of the receipt the producer makes of the trace (`Receipt.ofBackend`, whose pins are
   `Receipt.pinsOf` of the plan's invocations with the executables the run read); and the published
   receipt and certificate are the producer's files of that receipt (`Receipt.filesOf`).
3. **Check the image's policy and records** (`checkImageRecords`): the stack policy does not refuse the
   image under the verifier's manifest (`AcceptedBuild.stackRefusal`), and the published
   `<backend>.cert` or `<backend>.cert-refused`, `<backend>.stack-fact` and, on LCB, `lcb.image-receipt` or `lcb.image-receipt-refused`, are the
   records the build's writer makes of the accepted trace (`Native.imageRecordsOf`), under the names
   their outcomes give. On aarch64-linux the writer runs the final-image checker and the checks of
   the image-validated receipt, here in compiled code. The kernel checks the image's acceptance after
   this comparison (`Concrete.Native.VerifyLcbImage`).

**What passing establishes**: `check_sound` (the files, the accepted trace, the records and the
receipt), `checkImageRecords_sound` (the image's records), `lcb_lowered` (the published `lcb_rt.s` is the pinned backend's lowering of the selected
output's runtime input) and `lcb_body` (the published `lcb_body.s` is `EmitLCB.assemble` of the
selected output, on every target).

**What it rests on.** The selection, the plans, the lowering, the body's assembly and the receipt
are computed by the compiled executable, so these conclusions about the published files rest on
`P_lean_compiler`, and the files read on `P_lean_runtime`. The kernel does not re-derive the body
on the compatibility path or `lcb_rt.s` (`Concrete.Evidence.Replay`, header): the pinned backend's
emitters and runtime lowering keep their state in `Std.HashMap`, whose lookups the kernel does not
reduce. The native outputs are the published files; that they are what the tools produce from
their inputs is the native handoff's premise (`P_build_orchestration`).
-/

open System

namespace Concrete.Native.Reproduce

open NativePolicy Driver Evidence

/-- A publication as the verifier read it once: each file's name and bytes. -/
abbrev Snapshot := List (FilePath × ByteArray)

/-- The published file of `path`, or the refusal naming it absent. -/
def published (snapshot : Snapshot) (path : FilePath) : ExceptT String IO ByteArray :=
  match lookupPath path snapshot with
  | some bytes => pure bytes
  | none => throw s!"the publication has no {path}"

/-- **The runner's operations over a publication**: pinned files and launchers through
`readPinned`; stage inputs and job outputs from the snapshot; no process started, each job exiting
0 with no output; nothing written. -/
def publishedOps (policy : Policy) (snapshot : Snapshot) : RunnerOps (ExceptT String IO) policy where
  readInput _ input := match input with
    | .pinned file => readPinned file
    | .local path => published snapshot path
  readPinned file := readPinned file
  pathExists _ := pure false
  start job := do
    return (← job.val.launcher.mapM fun id => (readPinned id : IO ByteArray),
      { exitCode := 0, stdout := "", stderr := "" })
  readOutput _ path := published snapshot path
  writeNew _ _ := pure ()

/-- The trace of `plan` the build's runner records over the publication, in the directory the plan
names. -/
def run (policy : Policy) (snapshot : Snapshot) (dir : FilePath) (plan : Plan) :
    ExceptT String IO Trace :=
  runWith (publishedOps policy snapshot) dir plan

/-- The first of `files` whose published bytes differ, if any. -/
def firstDiffering (snapshot : Snapshot) (files : List (FilePath × ByteArray)) :
    Option (FilePath × ByteArray) :=
  files.find? fun e => decide (lookupPath e.1 snapshot ≠ some e.2)

theorem firstDiffering_none {snapshot : Snapshot} {files : List (FilePath × ByteArray)}
    (none : firstDiffering snapshot files = none) : ∀ e ∈ files, lookupPath e.1 snapshot = some e.2 := by
  intro e member
  have := List.find?_eq_none.mp none e member
  simpa using this

/-- The tool pins of the published receipt, if it decodes within the record limits. -/
def publishedPins (snapshot : Snapshot) (backend : String) : Option (List Certificate.PinnedInvocation) :=
  (lookupPath s!"{backend}.receipt" snapshot).bind fun bytes =>
    (Records.receiptFile.readBounded Records.within bytes.data.toList).map (·.certificate.tools)

/-- **The checks of a backend's publication against the trace recorded over it**, in order. -/
def check (snapshot : Snapshot) (env : Replay.Environment) (selection : Selection) (backend : String)
    (plan : Plan) (trace : Trace) : Except String Unit :=
  match firstDiffering snapshot (trace.files plan) with
  | some (path, _) => .error s!"the published {path} is not the bytes the verifier derives for it"
  | none =>
  match Native.check plan trace with
  | .error reason =>
    .error s!"the published files are not an accepted run of the {backend} plan: {reason.render}"
  | .ok () =>
  if lookupPath s!"{backend}.link.sha256" snapshot ≠ some (trace.inventory plan).toUTF8 then
    .error s!"the published {backend}.link.sha256 is not the inventory of the published files"
  else if lookupPath s!"{backend}.trace" snapshot ≠ some trace.render.toUTF8 then
    .error s!"the published {backend}.trace is not the trace of the published files"
  else if lookupPath "runtime-premises.txt" snapshot ≠ some Premises.runtimeReceipt.toUTF8 then
    .error "the published runtime-premises.txt is not the runtime premise receipt"
  else
  match Receipt.ofBackend env selection backend plan trace with
  | .error reason => .error s!"the verifier's producer refuses the {backend} build: {reason}"
  | .ok r =>
    if publishedPins snapshot backend ≠ some r.certificate.tools then
      .error s!"the {backend} receipt's tool pins are not the loaded policy's pins of the plan"
    else
    match firstDiffering snapshot (Receipt.filesOf backend r) with
    | some (path, _) => .error s!"the published {path} is not the file the verifier's producer writes"
    | none => .ok ()

/-- **What a passing check establishes**: every file of the trace is published; the plan's checker
accepts the trace; the published inventory, trace and runtime premise receipt are the trace's and
the catalog's; and the published receipt and certificate are the files of the receipt the producer
makes of the trace. -/
theorem check_sound {snapshot : Snapshot} {env : Replay.Environment} {selection : Selection}
    {backend : String} {plan : Plan} {trace : Trace}
    (passed : check snapshot env selection backend plan trace = .ok ()) :
    (∀ e ∈ trace.files plan, lookupPath e.1 snapshot = some e.2) ∧
    Native.check plan trace = .ok () ∧
    lookupPath s!"{backend}.link.sha256" snapshot = some (trace.inventory plan).toUTF8 ∧
    lookupPath s!"{backend}.trace" snapshot = some trace.render.toUTF8 ∧
    lookupPath "runtime-premises.txt" snapshot = some Premises.runtimeReceipt.toUTF8 ∧
    ∃ r, Receipt.ofBackend env selection backend plan trace = .ok r ∧
      ∀ e ∈ Receipt.filesOf backend r, lookupPath e.1 snapshot = some e.2 := by
  unfold check at passed
  split at passed
  · cases passed
  rename_i files
  split at passed
  · cases passed
  rename_i accepted
  split at passed
  · cases passed
  rename_i inventory
  split at passed
  · cases passed
  rename_i rendered
  split at passed
  · cases passed
  rename_i premises
  split at passed
  · cases passed
  rename_i r produced
  split at passed
  · cases passed
  split at passed
  · cases passed
  rename_i receipt
  exact ⟨firstDiffering_none files, accepted, Decidable.of_not_not inventory,
    Decidable.of_not_not rendered, Decidable.of_not_not premises, r, produced, firstDiffering_none receipt⟩

/-- **The check of a build's image records**: the files the build writes for the image
(`imageRecordsOf`: its detached certificate or the note of why it has none, its stack fact and, on
LCB, its image-validated receipt or the note of why it has none) are published under their names with
their bytes, and the stack policy does not refuse the image: a publication whose image is above the
project's limit is not one this compiler makes. -/
def checkImageRecords (snapshot : Snapshot) (env : Replay.Environment) (policy : Policy) (dir : FilePath)
    (selection : Selection) (build : AcceptedBuild) : Except String Unit :=
  match build.stackRefusal selection with
  | some refusal => .error s!"the image breaks the project's stack policy: {refusal.message}"
  | none =>
  match firstDiffering snapshot (imageRecordsOf env policy dir selection build) with
  | some (path, _) => .error s!"the published {path} is not the image record the verifier derives"
  | none => .ok ()

theorem checkImageRecords_sound {snapshot : Snapshot} {env : Replay.Environment} {policy : Policy}
    {dir : FilePath} {selection : Selection} {build : AcceptedBuild}
    (passed : checkImageRecords snapshot env policy dir selection build = .ok ()) :
    build.stackRefusal selection = none ∧
      ∀ e ∈ imageRecordsOf env policy dir selection build, lookupPath e.1 snapshot = some e.2 := by
  unfold checkImageRecords at passed
  split at passed
  · cases passed
  rename_i within
  split at passed
  · cases passed
  · rename_i same
    exact ⟨within, firstDiffering_none same⟩

/-- A trace's files: the plan's roots, then each record's outputs (`Trace.files`, by definition). -/
theorem files_eq (trace : Trace) (plan : Plan) :
    trace.files plan = plan.roots ++ trace.records.flatMap fun r => r.step.outputs.zip r.outputs :=
  rfl

/-- **The published body is the selected output's assembly**, on every target: when the plan is the
LCB plan of a selected output, a passing check finds `EmitLCB.assemble` of that output, as bytes, at
`lcb_body.s`. -/
theorem lcb_body {snapshot : Snapshot} {env : Replay.Environment} {selection : Selection} {plan : Plan}
    {trace : Trace} {p : Policy} {dir : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LCBInput profile}
    {body : {body : String // Backend.EmitLCB.assemble output = .ok body}}
    (planned : lcbPlanSelected p dir output body = .ok plan)
    (passed : check snapshot env selection "lcb" plan trace = .ok ()) :
    ∃ assembly, Backend.EmitLCB.assemble output = .ok assembly ∧
      lookupPath "lcb_body.s" snapshot = some assembly.toUTF8 := by
  rw [lcbPlanSelected_eq] at planned
  obtain ⟨assembly, assembled, rfl⟩ := lcbPlan_ok planned
  exact ⟨assembly, assembled, (check_sound passed).1 ("lcb_body.s", assembly.toUTF8) (by simp [files_eq])⟩

/-- **The published runtime assembly is the pinned backend's lowering** of the selected output's
runtime input: when the plan is the LCB plan of a selected output, a passing check finds
`lowerRuntime` of the output's runtime input, at the output's target, at `lcb_rt.s`. -/
theorem lcb_lowered {snapshot : Snapshot} {env : Replay.Environment} {selection : Selection}
    {plan : Plan} {trace : Trace} {p : Policy} {dir : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LCBInput profile}
    {body : {body : String // Backend.EmitLCB.assemble output = .ok body}}
    (planned : lcbPlanSelected p dir output body = .ok plan)
    (passed : check snapshot env selection "lcb" plan trace = .ok ()) :
    ∃ lowered, lowerRuntime profile.backendTarget output.runtimeInput = .ok lowered ∧
      lookupPath "lcb_rt.s" snapshot = some lowered := by
  obtain ⟨files, accepted, -⟩ := check_sound passed
  rw [lcbPlanSelected_eq] at planned
  obtain ⟨assembly, -, rfl⟩ := lcbPlan_ok planned
  obtain ⟨records⟩ := trace
  have acc := checkFrom_sound accepted
  obtain ⟨r0, rest, rfl, a0, acc⟩ := acc.cons_inv
  obtain ⟨r1, rest, rfl, a1, -⟩ := acc.cons_inv
  obtain ⟨o0, -, produced⟩ := a0.output (by
    rw [Step.outputs_process, Policy.assemble_eq, Policy.codeJob_outputs])
  have inputs := a1.inputs
  rw [Step.inputs_lower, produced] at inputs
  obtain ⟨i, hi, looked⟩ := InputsOk.single inputs
  simp at looked
  subst looked
  obtain ⟨o, ho, -⟩ := a1.output (Step.outputs_lower _ _ _ _)
  refine ⟨o, a1.lowered hi ho, files ("lcb_rt.s", o) ?_⟩
  simp only [files_eq, List.flatMap_cons, List.mem_append]
  right; right; left
  rw [a1.step, ho]
  simp [Step.outputs_lower]

end Concrete.Native.Reproduce
