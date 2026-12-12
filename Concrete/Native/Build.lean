import Concrete.Native.Runner
import Concrete.Native.Receipt
import Concrete.Native.Publication

/-!
# The native build of a selection (R-0743 step 7d.2)

`buildSelection` runs the native continuation of the outputs one `concrete build` selects
(`Driver.selectBuild`): for each backend it builds the plan (`llvmPlan`, `lcbPlan`) for the stage
directory, runs it (`run`), and accepts the trace (`check`) or reports the exact reason. A second
run of the same plans in a private replay directory must write the same bytes at every output.
The transaction writes each backend's `sha256sum` inventory (`<backend>.link.sha256`), trace
(`<backend>.trace`), evidence receipt (`<backend>.receipt`) and pre-link certificate
(`<backend>.certificate`, `Concrete.Native.Receipt`), and the runtime premise receipt, alongside
the roots and job outputs.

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

/-- The files one backend's plan publishes: its roots, its steps' outputs, its `sha256sum`
inventory, its trace, its receipt and its certificate. -/
def planNames (backend : String) (plan : Plan) : List String :=
  plan.roots.map (fun (path, _) => path.toString) ++
    (plan.steps.flatMap (fun step => step.outputs.map FilePath.toString)) ++
    [s!"{backend}.link.sha256", s!"{backend}.trace", s!"{backend}.receipt", s!"{backend}.certificate"]

/-- Outputs published for these plans, in addition to the shared premise receipt. -/
def artifactNames (plans : List (String × Plan)) : Array String :=
  (plans.flatMap fun (backend, plan) => planNames backend plan).toArray.push "runtime-premises.txt"

/-- The files a backend's build publishes, in plan order (`llvmPlan_names`,
`lcbPlanSelected_names`). -/
def backendNames : String → List String
  | "llvm" => ["component.ll", "launcher.ll", "component.o", "launcher.o", "llvm.exe",
      "llvm.link.sha256", "llvm.trace", "llvm.receipt", "llvm.certificate"]
  | "lcb" => ["lcb_body.s", "lcb_rt.ssa", "lcb_body.o", "lcb_rt.s", "lcb_rt.o",
      "lcb.exe", "lcb.link.sha256", "lcb.trace", "lcb.receipt", "lcb.certificate"]
  | _ => []

/-- The objects each backend's plan links, in link order (`llvmPlan_links`, `lcbPlanSelected_links`).
`concrete verify` forms the link inputs of a publication from these. -/
def llvmObjects : Array FilePath := #["component.o", "launcher.o"]
def lcbObjects : Array FilePath := #["lcb_body.o", "lcb_rt.o"]

theorem llvmPlan_links {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LLVMInput profile} {plan : Plan} (planned : llvmPlan p cwd output = .ok plan) :
    plan.steps.getLast? = some ⟨.handoff .linker, .process (p.link cwd llvmObjects "llvm.exe")⟩ := by
  rw [llvmPlan_ok planned]
  rfl

theorem lcbPlanSelected_links {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LCBInput profile}
    {body : {body : String // Backend.EmitLCB.assemble output = .ok body}} {plan : Plan}
    (planned : lcbPlanSelected p cwd output body = .ok plan) :
    plan.steps.getLast? = some ⟨.handoff .linker, .process (p.link cwd lcbObjects "lcb.exe")⟩ := by
  rw [lcbPlanSelected_eq] at planned
  obtain ⟨_, _, rfl⟩ := lcbPlan_ok planned
  rfl

/-- **The LLVM plan pins the LLVM handoff roles, in order** (`Certificate.llvmRoles`), so the
receipt `concrete build` records of it passes the production profile's role check. -/
theorem llvmPlan_roles {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LLVMInput profile} {plan : Plan} (planned : llvmPlan p cwd output = .ok plan) :
    plan.pins.map (·.role) = Certificate.llvmRoles := by
  rw [llvmPlan_ok planned]
  rfl

/-- **The LCB plan pins the LCB handoff roles, in order** (`Certificate.lcbRoles`). -/
theorem lcbPlanSelected_roles {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LCBInput profile}
    {body : {body : String // Backend.EmitLCB.assemble output = .ok body}} {plan : Plan}
    (planned : lcbPlanSelected p cwd output body = .ok plan) :
    plan.pins.map (·.role) = Certificate.lcbRoles := by
  rw [lcbPlanSelected_eq] at planned
  obtain ⟨_, _, rfl⟩ := lcbPlan_ok planned
  rfl

private theorem llvmPlan_names {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LLVMInput profile} {plan : Plan} (planned : llvmPlan p cwd output = .ok plan) :
    planNames "llvm" plan = backendNames "llvm" := by
  unfold llvmPlan at planned
  cases same : sameTarget p profile with
  | error e => simp [same, bind, Except.bind] at planned
  | ok u =>
    simp only [same, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at planned
    subst planned
    rfl

private theorem lcbPlanSelected_names {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LCBInput profile}
    {body : {body : String // Backend.EmitLCB.assemble output = .ok body}} {plan : Plan}
    (planned : lcbPlanSelected p cwd output body = .ok plan) :
    planNames "lcb" plan = backendNames "lcb" := by
  unfold lcbPlanSelected at planned
  cases same : sameTarget p profile with
  | error e => simp [same, bind, Except.bind] at planned
  | ok u =>
    simp only [same, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at planned
    subst planned
    rfl

/-- **Every name a selection publishes is safe and distinct**, for every selection, policy, stage
and output: the names `prepare` hands to publication (`artifactNames` of the selection's plans)
are `Publication.SafeName`s, pairwise distinct, so publication's validation (`Publication.validate`)
never refuses the compiler's own inventory. -/
theorem selectionPlans_names_safe {selection : Selection} {p : Policy} {stage : FilePath}
    {plans : List (String × Plan)} (planned : selectionPlans selection p stage = .ok plans) :
    (artifactNames plans).toList.all Publication.SafeName = true ∧
      (artifactNames plans).toList.Nodup := by
  unfold selectionPlans at planned
  rcases hl : selection.llvm with _ | output <;> rcases hc : selection.lcb with _ | ⟨output', body⟩ <;>
    simp only [hl, hc, bind, Except.bind, pure, Except.pure] at planned
  · cases planned; decide
  · split at planned
    · cases planned
    · rename_i plan lcb
      cases planned
      simp only [artifactNames, List.nil_append, List.flatMap_cons, List.flatMap_nil, List.append_nil,
        lcbPlanSelected_names lcb]
      decide
  · split at planned
    · cases planned
    · rename_i plan llvm
      cases planned
      simp only [artifactNames, List.append_nil, List.flatMap_cons, List.flatMap_nil, List.append_nil,
        llvmPlan_names llvm]
      decide
  · split at planned
    · cases planned
    · rename_i plan llvm
      split at planned
      · cases planned
      · rename_i plan' lcb
        cases planned
        simp only [artifactNames, List.flatMap_cons, List.flatMap_nil, List.cons_append,
          List.nil_append, List.append_nil, llvmPlan_names llvm, lcbPlanSelected_names lcb]
        decide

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

private def childPath (parent : FilePath) (name : String) : FilePath :=
  if parent == FilePath.mk "/" then FilePath.mk ("/" ++ name) else parent / name

/-- The bounded, ordered sibling names tried by the allocator. A leading dot and ASCII
digits distinguish the prefix from the destination even with APFS case folding and
canonical Unicode normalization. -/
def siblingCandidates (parent : FilePath) (name label : String) (pid : UInt32) : List FilePath :=
  let stagePrefix := if name.startsWith ".0" then ".1-concrete-"
    else if name.startsWith "." then ".0-concrete-" else ".concrete-"
  (List.range 65).map fun attempt => childPath parent s!"{stagePrefix}{label}-{pid}-{attempt}"

/-- Retry exclusive creation only on EEXIST, preserving the final error on exhaustion. -/
def createFirstSibling {m : Type → Type} [Monad m]
    (mkdir : FilePath → m (Except IO.Error Unit)) :
    List FilePath → m (Except IO.Error FilePath)
  | [] => pure (.error (IO.userError "no stage candidates"))
  | candidate :: rest => do
    match ← mkdir candidate with
    | .ok () => return .ok candidate
    | .error e@(.alreadyExists ..) =>
      if rest.isEmpty then return .error e
      else createFirstSibling mkdir rest
    | .error e => return .error e

/-- A fresh directory beside dir, created exclusively. -/
def freshSibling (dir : FilePath) (label : String) : IO FilePath := do
  let parent ← IO.FS.realPath (dir.parent.getD ".")
  let pid ← IO.Process.getPID
  IO.ofExcept (← createFirstSibling (fun path => (IO.FS.createDir path).toBaseIO)
    (siblingCandidates parent (dir.fileName.getD "") label pid))

private def verifyRetained (stage : FilePath) (builds : List AcceptedBuild) :
    ExceptT Refusal IO Unit :=
  toolIO "verify retained build files" do
    for build in builds do
      for (path, bytes) in build.trace.files build.plan do
        let retained ← IO.FS.readBinFile (stage / path)
        unless retained == bytes do
          throw (IO.userError s!"retained build file changed during native build: {path}")

def reportCleanup (stage : FilePath) (cleanup : Refusal) :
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

/-- The replay environment of an executable without a verifier library (the installed package):
`Receipt.environment` of its bytes as both the executable and the library. The development CLI
records its library instead (`Native.Library.environment`). -/
def executableEnvironment : ExceptT Refusal IO Evidence.Replay.Environment := do
  let bytes ← toolIO "read the concrete executable" do IO.FS.readBinFile (← IO.appPath)
  let some env := Receipt.environment bytes bytes
    | throw (.toolFailure "the concrete executable is outside SHA-256's domain")
  return env

/-- Each accepted build's receipt and certificate files (`Receipt.files`). -/
def receiptRecords (env : Evidence.Replay.Environment) (selection : Selection) (built : List AcceptedBuild) :
    Except Refusal (List (FilePath × ByteArray)) :=
  built.flatMapM fun build =>
    (Receipt.files env selection build.backend build.plan build.trace).mapError fun reason =>
      .toolFailure s!"{build.backend} receipt refused: {reason}"

def buildRecords (built : List AcceptedBuild) : List (FilePath × ByteArray) :=
  (built.flatMap fun build =>
    [(FilePath.mk s!"{build.backend}.link.sha256", (build.trace.inventory build.plan).toUTF8),
     (FilePath.mk s!"{build.backend}.trace", (build.trace.renderAccepted build.accepted).toUTF8)]) ++
    [(FilePath.mk "runtime-premises.txt", Premises.runtimeReceipt.toUTF8)]

def occupiedPath (path : FilePath) : IO Bool := do
  match ← path.symlinkMetadata.toBaseIO with
  | .ok _ => pure true
  | .error (.noFileOrDirectory ..) => pure false
  | .error e => throw e

/-- Resolve each existing parent component before processing the next component. Missing
components can be normalized through `..` without creating them. The final entry is left
unresolved so that the absence check also detects dangling symlinks. -/
def resolveDestination (original : FilePath) : ExceptT Refusal IO FilePath := do
  let raw := original.toString
  let invalid := Refusal.toolFailure s!"invalid output directory: {original}"
  if raw.isEmpty then throw invalid
  let normalized := (if raw.startsWith "/" then
      "/" ++ (raw.dropWhile (· == '/')).toString else raw).dropEndWhile (· == '/') |>.toString
  let dir := FilePath.mk normalized
  let some name := dir.fileName | throw invalid
  if normalized.contains (Char.ofNat 0) then throw invalid
  toolIO s!"resolve the output directory {original}" do
    let root : FilePath := "/"
    let mut parent ← if dir.isAbsolute then pure root else IO.FS.realPath "."
    for component in (dir.parent.getD ".").components do
      if component == ".." then
        parent := parent.parent.getD root
      else if !component.isEmpty && component != "." then
        let next := childPath parent component
        if ← occupiedPath next then
          parent ← IO.FS.realPath next
          unless ← parent.isDir do
            throw (IO.userError s!"output ancestor is not a directory: {next}")
        else
          parent := next
    return childPath parent name

/-- Emit the receipt, then optionally wait on stdin for the publication control. The
controller reads the receipt before either allowing rename or interrupting the process. -/
def publicationReceipt (selection : Selection) : ExceptT Refusal IO Unit := do
  writeOutput "stdout" IO.getStdout s!"language-rules version {selection.version.canonical}\n"
  if (← IO.getEnv "CONCRETE_PUBLICATION_CONTROL") == some "wait" then
    let command ← toolIO "read publication control" do
      (← IO.getStdin).getLine
    unless command == "publish\n" do
      throw (.toolFailure "publication control did not release the build")

/-- Convert uncaught IO errors at the publication boundary to the same internal refusal
used by both CLI handlers. BaseIO preserves the final world on either outcome, so the
transaction can clean up an acquired stage even after an uncaught IO error. -/
def publicationResult {α : Type} (action : IO (Except Refusal α)) : BaseIO (Except Refusal α) := do
  match ← action.toBaseIO with
  | .ok result => pure result
  | .error error => pure (.error (.internal (toString error)))

/-- The concrete operations interpreted by `LeanRuntimePublication` under
`P_output_directory_exclusive`. -/
def publicationIO (p : Policy) (selection : Selection) (env : Evidence.Replay.Environment) :
    Publication.Ops BaseIO Refusal where
  occupied path _ := publicationResult <| (toolIO "inspect the output directory" (occupiedPath path)).run
  allocate dir := publicationResult <| (toolIO "create the build stage" do
    IO.FS.createDirAll (dir.parent.getD ".")
    freshSibling dir "build").run
  prepare stage := publicationResult <| (do
    let built ← buildSelection p stage selection
    let receipts ← liftExcept (receiptRecords env selection built)
    let plans := built.map fun build => (build.backend, build.plan)
    return ⟨(artifactNames plans).toList, buildRecords built ++ receipts⟩
    : ExceptT Refusal IO Publication.Prepared).run
  write stage records := publicationResult <| (toolIO "write the build records" do
    for (path, bytes) in records do
      let name := path.toString
      unless Publication.SafeName name do
        throw (IO.userError s!"invalid publication record name: {repr name}")
      writeNew (stage / path) bytes).run
  inspect stage := publicationResult <| (toolIO "verify the stage inventory" do
    (← stage.readDir).toList.mapM fun entry => do
      return ⟨entry.fileName, (← entry.path.symlinkMetadata).type == .file⟩).run
  flush _ := publicationResult <| (publicationReceipt selection).run
  rename stage dir := publicationResult <| (toolIO "publish the build" (IO.FS.rename stage dir)).run
  remove stage := publicationResult <| (toolIO "remove the build stage" (IO.FS.removeDirAll stage)).run

/-- Run the publication transaction and preserve its primary refusal when cleanup fails. -/
def buildIntoWith (ops : Publication.Ops BaseIO Refusal) (original : FilePath) :
    ExceptT Refusal IO Unit := do
  let dir ← ExceptT.mk (liftM (publicationResult (resolveDestination original).run))
  let occupied := Refusal.toolFailure (s!"output directory exists: {original}; replacing a published generation " ++
    "is refused; choose an absent output path")
  let invalid := Refusal.toolFailure "verify the stage inventory: unexpected artifact inventory"
  match ← liftM <| Publication.transaction ops occupied invalid dir with
  | .published _ => pure ()
  | .refused primary .unallocated | .refused primary (.removed _) => throw primary
  | .refused primary (.failed stage cleanup) =>
    reportCleanup stage cleanup
    throw primary

/-- Both CLIs select these operations and use the same publication transaction; each names its
replay environment (`executableEnvironment`, `Native.Library.environment`). -/
def buildInto (p : Policy) (original : FilePath) (selection : Selection)
    (env : Evidence.Replay.Environment) : ExceptT Refusal IO Unit :=
  buildIntoWith (publicationIO p selection env) original

open Publication in
/-- The publication clause of P_lean_runtime for one returning execution. The interpreter
preserves the order of the concrete BaseIO actions. Each action already returns either
a value or a refusal, including errors raised by its underlying IO. The clock observes
resolution entry and transaction return. The allocator's resulting state records the time
of successful exclusive mkdir and the preceding filesystem snapshot. The change history
records edits by other processes using the alias convention in P_output_directory_exclusive.

After successful resolution, exclusivity licenses the operation contracts on these
resolved paths. This also relies on P_build_orchestration for stage-local effects of the
policy-verified native producer, on inherited stream behavior, and on complete successful
readDir enumeration (Contracts.enumerationComplete). -/
def LeanRuntimePublication {World : Type} (execute : {α : Type} → BaseIO α → StateM World α)
    (view : World → Filesystem) (changed : Nat → FilePath → Prop) (time : World → Nat) (created : World → Acquisition)
    (p : Policy) (selection : Selection) (env : Evidence.Replay.Environment)
    (original destination : FilePath) (occupied invalid : Refusal) (before resolved : World) : Prop :=
  let ops := (publicationIO p selection env).interpret execute
  (execute (publicationResult (resolveDestination original).run)).run before = (.ok destination, resolved) →
  (executionWindow ops changed time created occupied invalid destination before resolved).Exclusive destination →
  view resolved destination = view before destination ∧
    ∃ active, active resolved none ∧ Contracts ops view active created destination

open Publication in
theorem publicationIO_contract {World : Type} {execute : {α : Type} → BaseIO α → StateM World α}
    {view : World → Filesystem} {changed : Nat → FilePath → Prop} {time : World → Nat}
    {created : World → Acquisition}
    {p : Policy} {selection : Selection} {env : Evidence.Replay.Environment}
    {original destination : FilePath} (occupied invalid : Refusal) (before resolved : World)
    (runtime : LeanRuntimePublication execute view changed time created p selection env
      original destination occupied invalid before resolved)
    (resolution : (execute (publicationResult (resolveDestination original).run)).run before = (.ok destination, resolved))
    (exclusive : (executionWindow ((publicationIO p selection env).interpret execute)
      changed time created occupied invalid destination before resolved).Exclusive destination) :
    let (result, after) :=
      (transaction ((publicationIO p selection env).interpret execute) occupied invalid destination).run resolved
    TransactionPost destination (view before) result (view after) := by
  have ⟨same, _, inScope, contracts⟩ := runtime resolution exclusive
  have post := transaction_contract contracts occupied invalid resolved inScope
  generalize (transaction ((publicationIO p selection env).interpret execute)
    occupied invalid destination).run resolved = execution at post ⊢
  obtain ⟨result, after⟩ := execution
  exact TransactionPost.withBefore same post

end Concrete.Native
