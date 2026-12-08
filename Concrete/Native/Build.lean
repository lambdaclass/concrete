import Concrete.Native.Runner
import Concrete.Driver.Build

/-!
# The native build of a selection (R-0743 step 7d.2)

`buildSelection` runs the native continuation of the outputs one `concrete build` selects
(`Driver.selectBuild`): for each backend it builds the plan (`llvmPlan`, `lcbPlan`) for the stage
directory, runs it (`run`), and accepts the trace (`check`) or reports the exact reason. A second
run of the same plans in a sibling replay directory must write the same bytes at every output.
The stage then holds the roots, the jobs' outputs, each backend's `sha256sum` inventory
(`<backend>.link.sha256`) and trace (`<backend>.trace`), and the runtime premise receipt.

Publication is 7d.3's transaction; until then `publishNew` moves a completed stage into place only
at an absent output path, by one rename.
-/

open System

namespace Concrete.Native

open NativePolicy Driver

/-- The plans of a selection for a stage directory, LLVM first, each with its backend name. -/
def selectionPlans (selection : Selection) (p : Policy) (stage : FilePath) :
    Except Refusal (List (String × Plan)) := do
  let llvm ← match selection.llvm with
    | some output => do pure [("llvm", ← llvmPlan p stage output)]
    | none => pure []
  let lcb ← match selection.lcb with
    | some ⟨output, body⟩ => do pure [("lcb", ← lcbPlanSelected p stage output body)]
    | none => pure []
  return llvm ++ lcb

/-- Outputs published for these plans, in addition to the shared premise receipt. -/
def artifactNames (plans : List (String × Plan)) : Array String :=
  (plans.flatMap fun (backend, plan) =>
    plan.roots.map (fun (path, _) => path.toString) ++
    (plan.steps.flatMap (fun step => step.outputs.map FilePath.toString)) ++
    [s!"{backend}.link.sha256", s!"{backend}.trace"]).toArray.push "runtime-premises.txt"

/-- The planned and recorded build handed to publication and receipt generation. -/
structure AcceptedBuild where
  backend : String
  plan : Plan
  trace : Trace
  accepted : check plan trace = .ok ()

/-- Run each plan in `stage` and accept its trace. -/
def runAccepted (policy : Policy) (stage : FilePath) (plans : List (String × Plan)) :
    ExceptT Refusal IO (List AcceptedBuild) :=
  plans.mapM fun (backend, plan) => do
    let trace ← toolIO s!"run the {backend} native build" (run policy stage plan)
    match accepted : check plan trace with
    | .ok () => pure ⟨backend, plan, trace, accepted⟩
    | .error reason =>
      let detail := match trace.records.getLast? with
        | some r => if r.exitCode != 0 then s!": {r.stderr.trimAscii}" else ""
        | none => ""
      throw (.toolFailure s!"{backend} native build rejected: {reason.render}{detail}")

/-- A fresh directory beside `dir`, created exclusively. -/
def freshSibling (dir : FilePath) (label : String) : IO FilePath := do
  let parent := (dir.parent.getD ".")
  let pid ← IO.Process.getPID
  let mut attempt := 0
  repeat
    let candidate := parent / s!".concrete-{label}-{pid}-{attempt}"
    try
      IO.FS.createDir candidate
    catch e =>
      match e with
      | .alreadyExists .. =>
        if attempt ≥ 64 then throw e
        attempt := attempt + 1
        continue
      | _ => throw e
    return ← IO.FS.realPath candidate
  throw (IO.userError "unreachable")

private def verifyRetained (stage : FilePath) (builds : List AcceptedBuild) :
    ExceptT Refusal IO Unit :=
  toolIO "verify retained build files" do
    for build in builds do
      for (path, bytes) in build.trace.files build.plan do
        let retained ← IO.FS.readBinFile (stage / path)
        unless retained == bytes do
          throw (IO.userError s!"retained build file changed during native build: {path}")

/-- Run the selection's plans in `stage`, replay them in a fresh sibling directory, require the
same bytes at every output, and write the inventories, traces and runtime premise receipt into
`stage`. -/
def buildSelection (p : Policy) (stage : FilePath) (selection : Selection) :
    ExceptT Refusal IO (List AcceptedBuild) := do
  let built ← runAccepted p stage (← liftExcept (selectionPlans selection p stage))
  let replay ← toolIO "create the replay directory" (freshSibling stage "replay")
  try
    let replayed ← runAccepted p replay (← liftExcept (selectionPlans selection p replay))
    verifyRetained replay replayed
    for (build, again) in built.zip replayed do
      unless build.plan.pins == again.plan.pins do
        throw (.toolFailure s!"{build.backend} native build tool pins differ from its pinned replay")
      unless build.trace.records.map (·.outputs) == again.trace.records.map (·.outputs) do
        throw (.toolFailure s!"{build.backend} native build differs from its pinned replay")
  finally
    try IO.FS.removeDirAll replay catch _ => pure ()
  verifyRetained stage built
  toolIO "write the build records" do
    for build in built do
      writeNew (stage / s!"{build.backend}.link.sha256") (build.trace.inventory build.plan).toUTF8
      writeNew (stage / s!"{build.backend}.trace") build.trace.render.toUTF8
    writeNew (stage / "runtime-premises.txt") Premises.runtimeReceipt.toUTF8
  return built

private def verifyStageInventory (stage : FilePath) (names : Array String) : IO Unit := do
  let entries ← stage.readDir
  unless entries.size == names.size do
    throw (IO.userError "stage contains an unexpected number of artifacts")
  for entry in entries do
    unless names.contains entry.fileName && (← entry.path.symlinkMetadata).type == .file do
      throw (IO.userError s!"unexpected stage entry: {entry.fileName}")

private def requireAbsent (dir : FilePath) : ExceptT Refusal IO Unit := do
  let occupied ← toolIO "inspect the output directory" do
    match ← dir.symlinkMetadata.toBaseIO with
    | .ok _ => pure true
    | .error (.noFileOrDirectory ..) => pure false
    | .error e => throw e
  if occupied then
    throw (.toolFailure (s!"output directory exists: {dir}; replacing a published build " ++
      "is not available until the publication transaction lands"))

/-- Interim publication checks that `dir` is absent before renaming the completed stage. The
rename can replace an empty directory created after the check. Step 7d.3 owns the
absent-at-commit guarantee and replacement of published generations. -/
def publishNew (stage dir : FilePath) : ExceptT Refusal IO Unit := do
  requireAbsent dir
  toolIO "publish the build" (IO.FS.rename stage dir)

/-- `concrete build` after selection: build in a fresh stage beside `dir`, then publish. -/
def buildInto (p : Policy) (dir : FilePath) (selection : Selection) :
    ExceptT Refusal IO Unit := do
  let normalized := dir.toString.dropEndWhile (· == FilePath.pathSeparator) |>.toString
  if normalized.isEmpty then
    throw (.toolFailure s!"invalid output directory: {dir}")
  let dir := FilePath.mk normalized
  requireAbsent dir
  let stage ← toolIO "create the build stage" (freshSibling dir "build")
  try
    let built ← buildSelection p stage selection
    let plans := built.map fun b => (b.backend, b.plan)
    toolIO "verify the stage inventory" (verifyStageInventory stage (artifactNames plans))
    writeOutput "stdout" IO.getStdout s!"language-rules version {selection.version.canonical}\n"
    publishNew stage dir
  finally
    if ← stage.pathExists then
      try IO.FS.removeDirAll stage catch _ => pure ()

end Concrete.Native
