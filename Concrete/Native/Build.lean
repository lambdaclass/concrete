import Concrete.Native.Runner
import Concrete.Driver.Build
import Concrete.Native.Publication

/-!
# The native build of a selection (R-0743 step 7d.2)

`buildSelection` runs the native continuation of the outputs one `concrete build` selects
(`Driver.selectBuild`): for each backend it builds the plan (`llvmPlan`, `lcbPlan`) for the stage
directory, runs it (`run`), and accepts the trace (`check`) or reports the exact reason. A second
run of the same plans in a private replay directory must write the same bytes at every output.
The transaction writes each backend's `sha256sum` inventory (`<backend>.link.sha256`) and
trace (`<backend>.trace`) and the runtime premise receipt alongside the roots and job outputs.

Both CLIs use `buildInto` to publish the completed, validated stage by one rename.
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
  let parent ← IO.FS.realPath (dir.parent.getD ".")
  -- Keep the destination distinct even on case-insensitive filesystems.
  let stagePrefix := if (dir.fileName.getD "").toLower.startsWith ".concrete-" then
    ".stage-concrete-" else ".concrete-"
  let pid ← IO.Process.getPID
  let mut attempt := 0
  repeat
    let candidate := parent / s!"{stagePrefix}{label}-{pid}-{attempt}"
    try
      IO.FS.createDir candidate
    catch e =>
      match e with
      | .alreadyExists .. =>
        if attempt ≥ 64 then throw e
        attempt := attempt + 1
        continue
      | _ => throw e
    return candidate
  throw (IO.userError "unreachable")

private def verifyRetained (stage : FilePath) (builds : List AcceptedBuild) :
    ExceptT Refusal IO Unit :=
  toolIO "verify retained build files" do
    for build in builds do
      for (path, bytes) in build.trace.files build.plan do
        let retained ← IO.FS.readBinFile (stage / path)
        unless retained == bytes do
          throw (IO.userError s!"retained build file changed during native build: {path}")

private def reportCleanup (stage : FilePath) (cleanup : Refusal) :
    ExceptT Refusal IO Unit :=
  liftM <| discard (writeOutput "stderr" IO.getStderr
    s!"cleanup of {stage} also failed: {cleanup.render}\n").run

/-- Under `P_output_directory_exclusive`, run the selection's plans in `stage`, replay them in
a private subdirectory, and require the same bytes at every output. -/
def buildSelection (p : Policy) (stage : FilePath) (selection : Selection) :
    ExceptT Refusal IO (List AcceptedBuild) := do
  let built ← runAccepted p stage (← liftExcept (selectionPlans selection p stage))
  let replay ← toolIO "create the replay directory" (freshSibling (stage / "replay") "replay")
  let result ← liftM <| (do
    let replayed ← runAccepted p replay (← liftExcept (selectionPlans selection p replay))
    verifyRetained replay replayed
    for (build, again) in built.zip replayed do
      unless build.plan.pins == again.plan.pins do
        throw (.toolFailure s!"{build.backend} native build tool pins differ from its pinned replay")
      unless build.trace.records.map (·.outputs) == again.trace.records.map (·.outputs) do
        throw (.toolFailure s!"{build.backend} native build differs from its pinned replay")
    : ExceptT Refusal IO Unit).run
  let cleanup ← liftM <| (toolIO "remove the replay directory" (IO.FS.removeDirAll replay)).run
  match result, cleanup with
  | .ok (), .ok () => pure ()
  | .ok (), .error error | .error error, .ok () => throw error
  | .error primary, .error error =>
    reportCleanup replay error
    throw primary
  verifyRetained stage built
  return built

private def buildRecords (built : List AcceptedBuild) : List (FilePath × ByteArray) :=
  (built.flatMap fun build =>
    [(FilePath.mk s!"{build.backend}.link.sha256", (build.trace.inventory build.plan).toUTF8),
     (FilePath.mk s!"{build.backend}.trace", build.trace.render.toUTF8)]) ++
    [(FilePath.mk "runtime-premises.txt", Premises.runtimeReceipt.toUTF8)]

private def occupiedPath (path : FilePath) : IO Bool := do
  match ← path.symlinkMetadata.toBaseIO with
  | .ok _ => pure true
  | .error (.noFileOrDirectory ..) => pure false
  | .error e => throw e

/-- Resolve each existing parent component before processing the next component. Missing
components can be normalized through `..` without creating them. The final entry is left
unresolved so that the absence check also detects dangling symlinks. -/
def resolveDestination (original : FilePath) : ExceptT Refusal IO FilePath := do
  let normalized := original.toString.dropEndWhile (· == FilePath.pathSeparator) |>.toString
  let dir := FilePath.mk normalized
  let invalid := Refusal.toolFailure s!"invalid output directory: {original}"
  let some name := dir.fileName | throw invalid
  if normalized.contains (Char.ofNat 0) then throw invalid
  toolIO s!"resolve the output directory {original}" do
    let root ← IO.FS.realPath (if dir.isAbsolute then "/" else ".")
    let mut parent := root
    for component in (dir.parent.getD ".").components do
      if component == ".." then
        parent := parent.parent.getD root
      else if !component.isEmpty && component != "." then
        let next := parent / component
        if ← occupiedPath next then
          parent ← IO.FS.realPath next
          unless ← parent.isDir do
            throw (IO.userError s!"output ancestor is not a directory: {next}")
        else
          parent := next
    return parent / name

/-- The IO interpretation of publication effects, under `P_lean_runtime` and
`P_output_directory_exclusive`. The published inventory is read from the owned stage. -/
def publicationIO (p : Policy) (selection : Selection) (flush : ExceptT Refusal IO Unit) :
    Publication.Ops IO Refusal where
  occupied path _ := (toolIO "inspect the output directory" (occupiedPath path)).run
  allocate dir := (toolIO "create the build stage" do
    IO.FS.createDirAll (dir.parent.getD ".")
    freshSibling dir "build").run
  prepare stage := (do
    let built ← buildSelection p stage selection
    -- Step 7d.4 adds receipt records here, using these accepted builds.
    let plans := built.map fun build => (build.backend, build.plan)
    return ⟨(artifactNames plans).toList, buildRecords built⟩
    : ExceptT Refusal IO Publication.Prepared).run
  write stage records := (toolIO "write the build records" do
    for (path, bytes) in records do
      writeNew (stage / path) bytes).run
  inspect stage := (toolIO "verify the stage inventory" do
    (← stage.readDir).toList.mapM fun entry => do
      return ⟨entry.fileName, (← entry.path.symlinkMetadata).type == .file⟩).run
  flush _ := flush.run
  rename stage dir := (toolIO "publish the build" (IO.FS.rename stage dir)).run
  remove stage := (toolIO "remove the build stage" (IO.FS.removeDirAll stage)).run

/-- Both CLIs use this transaction. `P_output_directory_exclusive` protects the resolved
destination and its ancestors and the owned stage from first check through cleanup. -/
def buildInto (p : Policy) (original : FilePath) (selection : Selection)
    (flush : ExceptT Refusal IO Unit :=
      writeOutput "stdout" IO.getStdout s!"language-rules version {selection.version.canonical}\n") :
    ExceptT Refusal IO Unit := do
  let dir ← resolveDestination original
  let occupied := Refusal.toolFailure (s!"output directory exists: {original}; replacing a published generation " ++
    "is refused; choose an absent output path")
  let invalid := Refusal.toolFailure "verify the stage inventory: unexpected artifact inventory"
  match ← liftM <| Publication.transaction (publicationIO p selection flush) occupied invalid dir with
  | .published _ => pure ()
  | .refused primary .unallocated | .refused primary (.removed _) => throw primary
  | .refused primary (.failed stage cleanup) =>
    reportCleanup stage cleanup
    throw primary

end Concrete.Native
