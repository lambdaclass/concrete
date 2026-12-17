import Concrete.Native.Runner
import Concrete.Native.Receipt
import Concrete.Native.Publication
import Concrete.NativeImage.Receipt
import Concrete.Native.StackFact

/-!
# The native build of a selection (R-0743 step 7d.2)

`buildSelection` runs the native continuation of the outputs one `concrete build` selects
(`Driver.selectBuild`): for each backend it builds the plan (`llvmPlan`, `lcbPlan`) for the stage
directory, runs it (`run`), and accepts the trace (`check`) or reports the exact reason. A second
run of the same plans in a private replay directory must write the same bytes at every output.
The transaction writes each backend's `sha256sum` inventory (`<backend>.link.sha256`), trace
(`<backend>.trace`), evidence receipt (`<backend>.receipt`) and pre-link certificate
(`<backend>.certificate`, `Concrete.Native.Receipt`), and the runtime premise receipt, alongside
the roots and job outputs, and, for each image, its detached certificate (`<backend>.cert`, another
file than the pre-link certificate) or the note of why it has none
(`<backend>.cert-refused`: the target is not aarch64-linux, or the reason the certificate's writer
refuses; `certificateRecord`), and, for the LCB image, its image-validated receipt
(`lcb.image-receipt`) or the note of why it has none (`lcb.image-receipt-refused`;
`imageReceiptRecord`). The image-validated receipt is a file beside `lcb.receipt`, not a change of
it: the kernel term of `concrete verify` that replays a build reads `lcb.receipt`. The reproduction
compares the image-validated receipt (`Reproduce.checkImageRecords`), and a term of its own has the kernel
check the image (`Concrete.Native.VerifyLcbImage`). `imageReceipt_issued`: a published one is what
`NativeImage.Receipt.issue` gives for the build and its published certificate, and
`lcb_exe_image`: the `lcb.exe` published with it is an image the source-to-image correspondence
holds of. The certificate's writer is given the build's published
`sha256sum` inventory, which must name for the image the backend the image's code shows;
`inventory_lists`: for every file of the run named as a backend's image whose SHA-256 the
certificate's verifier computes (`CertificateFile.listedDigest` gives some digest: the file is
within SHA-256's length bound), that inventory lists the file under that name with that digest. `prepared_names_safe`: every name publication expects is safe and distinct.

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

/-- **The selected LCB plan pins the LCB handoff roles, in order** (`Certificate.lcbRoles`): it is
the LCB plan (`lcbPlan_roles`). -/
theorem lcbPlanSelected_roles {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LCBInput profile}
    {body : {body : String // Backend.EmitLCB.assemble output = .ok body}} {plan : Plan}
    (planned : lcbPlanSelected p cwd output body = .ok plan) :
    plan.pins.map (·.role) = Certificate.lcbRoles := by
  rw [lcbPlanSelected_eq] at planned
  exact lcbPlan_roles planned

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

/-- A selection's plans in `stage`, with the equation that gives them. -/
def selectionPlansOf (selection : Selection) (p : Policy) (stage : FilePath) :
    Except Refusal {plans : List (String × Plan) // selectionPlans selection p stage = .ok plans} :=
  go (selectionPlans selection p stage) rfl
where
  go : (planned : Except Refusal (List (String × Plan))) → selectionPlans selection p stage = planned →
      Except Refusal {plans : List (String × Plan) // selectionPlans selection p stage = .ok plans}
    | .ok plans, h => .ok ⟨plans, h⟩
    | .error e, _ => .error e

/-- The plan a selection's plans name `lcb` is the LCB plan of an output at the selection's production
profile. -/
theorem selectionPlans_lcb {selection : Selection} {p : Policy} {stage : FilePath} {plans : List (String × Plan)}
    {plan : Plan} (planned : selectionPlans selection p stage = .ok plans) (mem : ("lcb", plan) ∈ plans) :
    ∃ output : Interfaces.LCBInput (productionProfile .lcb selection.target selection.ssaWork selection.imageStack),
      lcbPlan p stage output = .ok plan := by
  obtain ⟨route, loaded, target, llvm, lcb⟩ := selection
  unfold selectionPlans at planned
  dsimp only at planned
  rcases lcb with _ | ⟨output, body⟩
  · rcases llvm with _ | llvm
    · cases planned; cases mem
    · cases hl : llvmPlan p stage llvm with
      | error e => simp [hl, bind, Except.bind] at planned
      | ok q =>
        simp only [hl, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at planned
        subst planned
        simp at mem
  · refine ⟨output, (lcbPlanSelected_eq p stage output body).symm.trans ?_⟩
    cases hp : lcbPlanSelected p stage output body with
    | error e =>
      rcases llvm with _ | llvm
      · simp [hp, bind, Except.bind, pure, Except.pure] at planned
      · cases hl : llvmPlan p stage llvm <;> simp [hl, hp, bind, Except.bind, pure, Except.pure] at planned
    | ok q =>
      have only : plan = q := by
        rcases llvm with _ | llvm
        · simp only [hp, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at planned
          subst planned
          simpa using mem
        · cases hl : llvmPlan p stage llvm with
          | error e => simp [hl, bind, Except.bind] at planned
          | ok l =>
            simp only [hl, hp, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at planned
            subst planned
            simpa using mem
      rw [only]

/-- The planned and recorded build handed to publication and receipt generation. -/
structure AcceptedBuild where
  backend : String
  plan : Plan
  trace : Trace
  accepted : check plan trace = .ok ()

/-- The backend and plan of each accepted build. -/
def AcceptedBuild.planned (build : AcceptedBuild) : String × Plan := (build.backend, build.plan)

/-- The bytes of a build's published `sha256sum` inventory (`<backend>.link.sha256`). -/
def AcceptedBuild.inventory (build : AcceptedBuild) : ByteArray := (build.trace.inventory build.plan).toUTF8

/-- Run a plan in `stage` and accept its trace. The process effects `ops` are the runner's own
(`runnerIO`) in every build; only the controls of the replay comparison and of the retained-file
check pass others (`scripts/checks/compiler/replay_control.lean`). -/
def runOne (policy : Policy) (stage : FilePath) (backend : String) (plan : Plan)
    (ops : RunnerOps IO policy := runnerIO policy) :
    ExceptT Refusal IO {build : AcceptedBuild // build.planned = (backend, plan)} := do
  let trace ← toolIO s!"run the {backend} native build" (runWith ops stage plan)
  match accepted : check plan trace with
  | .ok () => pure ⟨⟨backend, plan, trace, accepted⟩, rfl⟩
  | .error reason =>
    let detail := match trace.records.getLast? with
      | some r => if r.exitCode != 0 then s!": {r.stderr.trimAscii}" else ""
      | none => ""
    throw (.toolFailure s!"{backend} native build rejected: {reason.render}{detail}")

/-- Run each plan in `stage`, in order, and accept its trace: the accepted builds of exactly
these plans. -/
def runPlanned (policy : Policy) (stage : FilePath) (plans : List (String × Plan))
    (ops : RunnerOps IO policy := runnerIO policy) :
    ExceptT Refusal IO {built : List AcceptedBuild // built.map AcceptedBuild.planned = plans} :=
  match plans with
  | [] => pure ⟨[], rfl⟩
  | (backend, plan) :: rest => do
    let ⟨build, planned⟩ ← runOne policy stage backend plan ops
    let ⟨built, plannedRest⟩ ← runPlanned policy stage rest ops
    pure ⟨build :: built, by simp [planned, plannedRest]⟩

/-- Run each plan in `stage` and accept its trace. -/
def runAccepted (policy : Policy) (stage : FilePath) (plans : List (String × Plan))
    (ops : RunnerOps IO policy := runnerIO policy) : ExceptT Refusal IO (List AcceptedBuild) :=
  Subtype.val <$> runPlanned policy stage plans ops

/-- The accepted builds of the plans a selection has in `stage`. -/
abbrev PlannedBuilds (selection : Selection) (p : Policy) (stage : FilePath) :=
  {built : List AcceptedBuild // selectionPlans selection p stage = .ok (built.map AcceptedBuild.planned)}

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

/-- Run the selection's plans in `stage`, replay them in a private subdirectory, and require
the same bytes at every output. The catalog's output-directory exclusivity premise keeps other
processes from editing `stage` meanwhile. Both runs use the process effects `ops` (`runOne`), which
every build leaves at the runner's own. -/
def buildSelection (p : Policy) (stage : FilePath) (selection : Selection)
    (ops : RunnerOps IO p := runnerIO p) :
    ExceptT Refusal IO (PlannedBuilds selection p stage) := do
  let ⟨plans, planned⟩ ← liftExcept (selectionPlansOf selection p stage)
  let ⟨built, ran⟩ ← runPlanned p stage plans ops
  let replay ← toolIO "create the replay directory" (freshSibling (stage / "replay") "replay")
  let result ← liftM <| (do
    let replayed ← runAccepted p replay (← liftExcept (selectionPlans selection p replay)) ops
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
  return ⟨built, ran ▸ planned⟩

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
    [(FilePath.mk s!"{build.backend}.link.sha256", build.inventory),
     (FilePath.mk s!"{build.backend}.trace", (build.trace.renderAccepted build.accepted).toUTF8)]) ++
    [(FilePath.mk "runtime-premises.txt", Premises.runtimeReceipt.toUTF8)]

/-- The backend a plan's name names. -/
def backendNamed : String → Option Interfaces.BackendKind
  | "llvm" => some .llvm
  | "lcb" => some .lcb
  | _ => none

/-- The linked image a build publishes, `<backend>.exe`, with its backend. Every build of a
selection's plans has one (`built_image`). -/
def AcceptedBuild.image? (build : AcceptedBuild) : Option (Interfaces.BackendKind × ByteArray) := do
  let backend ← backendNamed build.backend
  let image ← lookupPath (NativeImage.CertificateFile.imageName backend) (build.trace.files build.plan)
  return (backend, image)

/-- **The stack policy's refusal of a build**: that of the image it publishes
(`Driver.imageStackRefusal`), under the selection's own manifest and target. A build without an image is
refused; none of a selection's plans gives one (`built_image`). -/
def AcceptedBuild.stackRefusal (selection : Selection) (build : AcceptedBuild) : Option Refusal :=
  match build.image? with
  | some (backend, image) => imageStackRefusal selection.manifestBytes selection.target backend image
  | none => some (.internal s!"the {build.backend} build has no image")

/-- Admit the builds under the stack policy, or give the first refusal, in plan order. -/
def admitStack (selection : Selection) (built : List AcceptedBuild) :
    Except Refusal {_u : Unit // ∀ build ∈ built, build.stackRefusal selection = none} :=
  match first : built.findSome? (·.stackRefusal selection) with
  | none => .ok ⟨(), List.findSome?_eq_none_iff.mp first⟩
  | some refusal => .error refusal

/-- The stack fact of a build's image (`StackFact`), and its file name. -/
def stackFactName (backend : String) : String := s!"{backend}.stack-fact"

def stackFactRecord (selection : Selection) (build : AcceptedBuild) : ByteArray :=
  match build.image? with
  | some (backend, image) =>
    (StackFact.of backend selection.target selection.loaded.resolution.settings.maxStackBytes image).render.toUTF8
  | none => ByteArray.empty

/-- The name of a built image's certificate file, `<backend>.cert`, or, when it has none, of the
note that says why, `<backend>.cert-refused`. -/
def certificateName (backend : String) (issued : Bool) : String :=
  if issued then s!"{backend}.cert" else s!"{backend}.cert-refused"

/-- The text of a note: `no certificate: ` and the reason. -/
def certificateNote (reason : String) : ByteArray := s!"no certificate: {reason}\n".toUTF8

/-- **The detached certificate of a built image** (R-0754 milestone 3 part C), and whether it was
issued: on aarch64-linux, the text `NativeImage.CertificateFile.issue` writes for the image
(`<backend>.exe`) with the selection's route, the loaded source, the project's manifest identity and the bytes of the
build's published inventory (`AcceptedBuild.inventory`), which must name the backend the image's
code shows (`CertificateFile.bindingOf`); otherwise the
note of why there is none: the target is not one the checker supports, or the reason `issue`
refuses. -/
def certificateRecord (selection : Selection) (build : AcceptedBuild) : Bool × ByteArray :=
  if selection.target ≠ .aarch64Linux then (false, certificateNote "target not supported by the checker")
  else
    match lookupPath (FilePath.mk s!"{build.backend}.exe") (build.trace.files build.plan) with
    | none => (false, certificateNote s!"no {build.backend}.exe among the build's files")
    | some image =>
      match NativeImage.CertificateFile.issue (NativeImage.Elf64.LEBytes.ofByteArray image)
          ⟨selection.route, selection.input, selection.manifest, build.inventory.data.toList⟩ with
      | .ok text => (true, ⟨text.toArray⟩)
      | .error refusal => (false, certificateNote refusal.render)

/-- **The published inventory lists a backend's image under its name**: for a file of the build's
run named as a backend's image (`CertificateFile.imageName`) whose SHA-256 is `d`
(`CertificateFile.listedDigest`, the digest the verifier computes; `none` for a file outside
SHA-256's length bound, of which this says nothing), the inventory's bytes list the line of `d`
under that name, the line `CertificateFile.listedBackend` looks for. -/
theorem inventory_lists (build : AcceptedBuild) {path : FilePath} {bytes d : ByteArray}
    {backend : Interfaces.BackendKind} (mem : (path, bytes) ∈ build.trace.files build.plan)
    (named : path.toString = NativeImage.CertificateFile.imageName backend)
    (hd : NativeImage.CertificateFile.listedDigest (NativeImage.Elf64.LEBytes.ofByteArray bytes) = some d) :
    NativeImage.CertificateFile.Lists build.inventory.data.toList
      (NativeImage.CertificateFile.inventoryLineOf d backend) := by
  obtain ⟨ls, eq, lines, has⟩ := Trace.inventory_lines build.plan build.trace
  rw [NativeImage.CertificateFile.listedDigest_ofByteArray] at hd
  have mem := has path bytes d mem hd
  rw [named] at mem
  have listed := NativeImage.CertificateFile.lists_join
    (fun s hs => let ⟨d, file, _, _, eq⟩ := lines s hs; ⟨d, file.1.toString, eq⟩) mem
  rw [← eq] at listed
  exact listed

/-- The name of the LCB image's image-validated receipt, `lcb.image-receipt`, or, when the build has
none, of the note that says why, `lcb.image-receipt-refused`. -/
def imageReceiptName (issued : Bool) : String :=
  if issued then "lcb.image-receipt" else "lcb.image-receipt-refused"

/-- The text of that note: the reason, and that the claim of the build's `lcb.receipt` stays
conditional. -/
def imageReceiptNote (reason : String) : ByteArray :=
  s!"no image-validated receipt: {reason}; the claim of lcb.receipt stays conditional on its open premises\n".toUTF8

/-- **The image-validated receipt of a built LCB image**, given its certificate record
(`certificateRecord`), and whether it was issued: the receipt file `NativeImage.Receipt.issue`
produces from the issued certificate; otherwise the note of why there is none: the image has no
certificate, or the reason `issue` refuses. -/
def imageReceiptRecord (env : Evidence.Replay.Environment) (p : Policy) (stage : FilePath)
    (selection : Selection) (build : AcceptedBuild) (certificate : Bool × ByteArray) : Bool × ByteArray :=
  if certificate.1 then
    match NativeImage.Receipt.issue env p stage selection build.trace certificate.2.data.toList with
    | .ok file => (true, ⟨file.toArray⟩)
    | .error refusal => (false, imageReceiptNote refusal.render)
  else (false, imageReceiptNote "the image has no certificate (lcb.cert-refused)")

/-- The names of a built image's records, given whether its certificate and, on LCB, its
image-validated receipt were issued: the certificate or its note, the stack fact and, on LCB, the
receipt or its note. An LLVM image has no image-validated receipt. -/
def imageNames (backend : String) (certified validated : Bool) : List String :=
  certificateName backend certified :: stackFactName backend :: if backend = "lcb" then [imageReceiptName validated] else []

/-- A built image's records: its certificate file or note, its stack fact and, on LCB, its
image-validated receipt or note. -/
def imageRecordsOf (env : Evidence.Replay.Environment) (p : Policy) (stage : FilePath)
    (selection : Selection) (build : AcceptedBuild) : List (FilePath × ByteArray) :=
  let certificate := certificateRecord selection build
  (FilePath.mk (certificateName build.backend certificate.1), certificate.2) ::
  (FilePath.mk (stackFactName build.backend), stackFactRecord selection build) ::
    if build.backend = "lcb" then
      let receipt := imageReceiptRecord env p stage selection build certificate
      [(FilePath.mk (imageReceiptName receipt.1), receipt.2)]
    else []

/-- The records of every built image. -/
def imageRecords (env : Evidence.Replay.Environment) (p : Policy) (stage : FilePath)
    (selection : Selection) (built : List AcceptedBuild) : List (FilePath × ByteArray) :=
  built.flatMap (imageRecordsOf env p stage selection)

/-- **What a published `lcb.image-receipt` is.** When an accepted build's records hold a file of that
name, the build is the LCB one, its records hold the issued certificate `lcb.cert`, and the file is
what `NativeImage.Receipt.issue` produces from that certificate's bytes; so `Receipt.issue_sound`,
`issue_image`, `issue_bytes_image` and `issue_returnWords` apply to it. -/
theorem imageReceipt_issued {env : Evidence.Replay.Environment} {p : Policy} {stage : FilePath}
    {selection : Selection} {build : AcceptedBuild} {bytes : ByteArray}
    (mem : (FilePath.mk "lcb.image-receipt", bytes) ∈ imageRecordsOf env p stage selection build) :
    build.backend = "lcb" ∧ ∃ text,
      (FilePath.mk "lcb.cert", text) ∈ imageRecordsOf env p stage selection build ∧
        NativeImage.Receipt.issue env p stage selection build.trace text.data.toList =
          .ok bytes.data.toList := by
  obtain ⟨backend, plan, trace, accepted⟩ := build
  unfold imageRecordsOf at mem ⊢
  generalize certificateRecord selection ⟨backend, plan, trace, accepted⟩ = certificate at mem ⊢
  obtain ⟨certified, text⟩ := certificate
  by_cases lcb : backend = "lcb"
  · subst lcb
    refine ⟨rfl, text, ?_⟩
    simp only [↓reduceIte, List.mem_cons, List.not_mem_nil, or_false, Prod.mk.injEq] at mem ⊢
    rcases mem with ⟨name, -⟩ | ⟨name, -⟩ | ⟨name, same⟩
    rotate_left
    · exact absurd (congrArg FilePath.toString name) (by decide)
    rotate_left
    · cases certified <;> exact absurd (congrArg FilePath.toString name) (by decide)
    · cases certified with
      | false => exact absurd (congrArg FilePath.toString name : "lcb.image-receipt" = "lcb.image-receipt-refused") (by decide)
      | true =>
        unfold imageReceiptRecord at name same
        simp only [↓reduceIte] at name same
        split at same
        · next file issued => exact ⟨.inl ⟨rfl, trivial⟩, by rw [same]; exact issued⟩
        · next refused =>
          rw [refused] at name
          exact absurd (congrArg FilePath.toString name : "lcb.image-receipt" = "lcb.image-receipt-refused")
            (by decide)
  · simp only [lcb, ↓reduceIte, List.mem_cons, List.not_mem_nil, or_false, Prod.mk.injEq] at mem
    exfalso
    rcases mem with mem | mem
    rotate_left
    · have ends := congrArg (fun s => s.toList.reverse.take 8) (congrArg FilePath.toString mem.1)
      have fact : (toString ".stack-fact").toList = ['.', 's', 't', 'a', 'c', 'k', '-', 'f', 'a', 'c', 't'] := rfl
      simp [stackFactName, String.toList_append, fact] at ends
    have name := congrArg FilePath.toString mem.1
    change "lcb.image-receipt" = certificateName backend certified at name
    have ends := congrArg (fun s => s.toList.reverse.take 8) name
    have cert : (toString ".cert").toList = ['.', 'c', 'e', 'r', 't'] := rfl
    have refused : (toString ".cert-refused").toList =
        ['.', 'c', 'e', 'r', 't', '-', 'r', 'e', 'f', 'u', 's', 'e', 'd'] := rfl
    cases certified <;> simp [certificateName, String.toList_append, cert, refused] at ends

/-- **The published LCB image is the traced one**: among the files an accepted trace of an LCB plan
publishes (`Trace.files`), `lcb.exe` is the image of the build the trace records. -/
theorem lcb_image_published {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LCBInput profile} {plan : Plan} {trace : Trace}
    (planned : lcbPlan p cwd output = .ok plan) (accepted : check plan trace = .ok ()) :
    lookupPath "lcb.exe" (trace.files plan) = some trace.lcbBuild.image := by
  obtain ⟨body, -, shape⟩ := lcbPlan_ok planned
  subst shape
  obtain ⟨records⟩ := trace
  have acc := checkFrom_sound accepted
  obtain ⟨⟨s0, b0, i0, o0, _, _, e0, _⟩, rest, rfl, a0, acc⟩ := acc.cons_inv
  obtain ⟨⟨s1, b1, i1, o1, _, _, e1, _⟩, rest, rfl, a1, acc⟩ := acc.cons_inv
  obtain ⟨⟨s2, b2, i2, o2, _, _, e2, _⟩, rest, rfl, a2, acc⟩ := acc.cons_inv
  obtain ⟨⟨s3, b3, i3, o3, _, _, e3, _⟩, rest, rfl, a3, acc⟩ := acc.cons_inv
  cases acc.nil_inv
  cases a0.step; cases a1.step; cases a2.step; cases a3.step
  obtain ⟨ob, rfl, -⟩ := a0.output (by
    rw [Step.outputs_process, Policy.assemble_eq, Policy.codeJob_outputs])
  obtain ⟨ra, rfl, -⟩ := a1.output (Step.outputs_lower _ _ _ _)
  obtain ⟨orr, rfl, -⟩ := a2.output (by
    rw [Step.outputs_process, Policy.assemble_eq, Policy.codeJob_outputs])
  obtain ⟨img, rfl, -⟩ := a3.output (by rw [Step.outputs_process, Policy.link_outputs])
  delta Trace.files
  simp [Trace.lcbBuild, Trace.produced, Step.outputs_process, Step.outputs_lower,
    Policy.assemble_eq, Policy.codeJob_outputs, Policy.link_outputs]

/-- The published LLVM image is the output of the link job: among the files an accepted trace of an
LLVM plan publishes, there is an `llvm.exe`. -/
theorem llvm_image_published {p : Policy} {cwd : FilePath} {profile : Interfaces.Profile}
    {output : Interfaces.LLVMInput profile} {plan : Plan} {trace : Trace}
    (planned : llvmPlan p cwd output = .ok plan) (accepted : check plan trace = .ok ()) :
    ∃ image, lookupPath "llvm.exe" (trace.files plan) = some image := by
  have shape := llvmPlan_ok planned
  subst shape
  obtain ⟨records⟩ := trace
  have acc := checkFrom_sound accepted
  obtain ⟨⟨s0, b0, i0, o0, _, _, e0, _⟩, rest, rfl, a0, acc⟩ := acc.cons_inv
  obtain ⟨⟨s1, b1, i1, o1, _, _, e1, _⟩, rest, rfl, a1, acc⟩ := acc.cons_inv
  obtain ⟨⟨s2, b2, i2, o2, _, _, e2, _⟩, rest, rfl, a2, acc⟩ := acc.cons_inv
  cases acc.nil_inv
  cases a0.step; cases a1.step; cases a2.step
  obtain ⟨oc, rfl, -⟩ := a0.output (by
    rw [Step.outputs_process, Policy.compile_eq, Policy.codeJob_outputs])
  obtain ⟨ol, rfl, -⟩ := a1.output (by
    rw [Step.outputs_process, Policy.compile_eq, Policy.codeJob_outputs])
  obtain ⟨img, rfl, -⟩ := a2.output (by rw [Step.outputs_process, Policy.link_outputs])
  refine ⟨img, ?_⟩
  delta Trace.files
  simp [Step.outputs_process, Policy.compile_eq, Policy.codeJob_outputs, Policy.link_outputs]

/-- A selection's plans are, by name, the LLVM plan of its LLVM output and the LCB plan of its LCB
output, each planned exactly when the selection has that output. -/
theorem selectionPlans_mem {selection : Selection} {p : Policy} {stage : FilePath}
    {plans : List (String × Plan)} (planned : selectionPlans selection p stage = .ok plans) :
    (∀ name plan, (name, plan) ∈ plans →
      (name = "llvm" ∧ ∃ output ∈ selection.llvm, llvmPlan p stage output = .ok plan) ∨
      (name = "lcb" ∧ ∃ output ∈ selection.lcb, lcbPlan p stage output.1 = .ok plan)) ∧
    (selection.llvm.isSome = true → ∃ plan, ("llvm", plan) ∈ plans) ∧
    (selection.lcb.isSome = true → ∃ plan, ("lcb", plan) ∈ plans) := by
  obtain ⟨route, loaded, target, llvm, lcb⟩ := selection
  unfold selectionPlans at planned
  dsimp only at planned ⊢
  rcases llvm with _ | output <;> rcases lcb with _ | ⟨output', body⟩
  · cases planned; simp
  · obtain ⟨_, none, planned⟩ := ExceptLemmas.bind_eq_ok.mp planned
    cases none
    obtain ⟨plan, ok, planned⟩ := ExceptLemmas.bind_eq_ok.mp planned
    cases planned
    rw [lcbPlanSelected_eq] at ok
    simp [ok]
  · obtain ⟨plan, ok, planned⟩ := ExceptLemmas.bind_eq_ok.mp planned
    cases planned
    simp [ok]
  · obtain ⟨plan, ok, planned⟩ := ExceptLemmas.bind_eq_ok.mp planned
    obtain ⟨_, one, planned⟩ := ExceptLemmas.bind_eq_ok.mp planned
    cases one
    obtain ⟨plan', ok', planned⟩ := ExceptLemmas.bind_eq_ok.mp planned
    cases planned
    rw [lcbPlanSelected_eq] at ok'
    simp only [List.cons_append, List.nil_append, List.mem_cons, Prod.mk.injEq, List.not_mem_nil,
      or_false, Option.mem_def, Option.some.injEq, Option.isSome_some, true_implies]
    refine ⟨?_, ⟨plan, by simp⟩, ⟨plan', by simp⟩⟩
    rintro name _ (⟨rfl, rfl⟩ | ⟨rfl, rfl⟩)
    · exact .inl ⟨rfl, output, rfl, ok⟩
    · exact .inr ⟨rfl, _, rfl, ok'⟩

/-- **Every build of a selection publishes one image per selected backend**: each accepted build of its
plans has an image (`AcceptedBuild.image?`), and each backend the selection has an output of has a
build whose image is that backend's. -/
theorem built_image {selection : Selection} {p : Policy} {stage : FilePath}
    (built : PlannedBuilds selection p stage) :
    (∀ build ∈ built.val, ∃ backend image, build.image? = some (backend, image)) ∧
    (selection.llvm.isSome = true → ∃ build ∈ built.val, ∃ image, build.image? = some (.llvm, image)) ∧
    (selection.lcb.isSome = true → ∃ build ∈ built.val, ∃ image, build.image? = some (.lcb, image)) := by
  obtain ⟨named, llvm, lcb⟩ := selectionPlans_mem built.property
  have each : ∀ build ∈ built.val,
      (build.backend = "llvm" ∧ ∃ image, build.image? = some (.llvm, image)) ∨
      (build.backend = "lcb" ∧ ∃ image, build.image? = some (.lcb, image)) := by
    intro build mem
    obtain ⟨backend, plan, trace, accepted⟩ := build
    rcases named backend plan (List.mem_map.mpr ⟨_, mem, rfl⟩) with
      ⟨rfl, output, -, planned⟩ | ⟨rfl, output, -, planned⟩
    · obtain ⟨image, found⟩ := llvm_image_published planned accepted
      exact .inl ⟨rfl, image, by
        simp only [AcceptedBuild.image?, backendNamed, NativeImage.CertificateFile.imageName,
          Option.bind_eq_bind, Option.bind_some]
        change (lookupPath "llvm.exe" (trace.files plan)).bind _ = _
        rw [found]; rfl⟩
    · have found := lcb_image_published planned accepted
      exact .inr ⟨rfl, _, by
        simp only [AcceptedBuild.image?, backendNamed, NativeImage.CertificateFile.imageName,
          Option.bind_eq_bind, Option.bind_some]
        change (lookupPath "lcb.exe" (trace.files plan)).bind _ = _
        rw [found]; rfl⟩
  refine ⟨fun build mem => ?_, fun some => ?_, fun some => ?_⟩
  · rcases each build mem with ⟨-, image, found⟩ | ⟨-, image, found⟩ <;> exact ⟨_, image, found⟩
  · obtain ⟨plan, mem⟩ := llvm some
    obtain ⟨build, mem, same⟩ := List.mem_map.mp mem
    have name : build.backend = "llvm" := congrArg Prod.fst same
    rcases each build mem with ⟨-, found⟩ | ⟨other, -⟩
    · exact ⟨build, mem, found⟩
    · exact absurd (name.symm.trans other) (by decide)
  · obtain ⟨plan, mem⟩ := lcb some
    obtain ⟨build, mem, same⟩ := List.mem_map.mp mem
    have name : build.backend = "lcb" := congrArg Prod.fst same
    rcases each build mem with ⟨other, -⟩ | ⟨-, found⟩
    · exact absurd (name.symm.trans other) (by decide)
    · exact ⟨build, mem, found⟩

/-- A build's image is one of the files it publishes, under the backend's image name. -/
theorem AcceptedBuild.image?_mem {build : AcceptedBuild} {backend : Interfaces.BackendKind}
    {image : ByteArray} (found : build.image? = some (backend, image)) :
    (FilePath.mk (NativeImage.CertificateFile.imageName backend), image) ∈ build.trace.files build.plan := by
  simp only [AcceptedBuild.image?, bind, Option.bind_eq_some_iff, pure, Option.some.injEq,
    Prod.mk.injEq] at found
  obtain ⟨_, -, _, looked, rfl, rfl⟩ := found
  exact lookupPath_mem looked

/-- **The published `lcb.exe` of a build with an image-validated receipt.** For a build of a
selection's plans whose records hold `lcb.image-receipt`, the file `lcb.exe` among those the build
publishes is an image whose source-to-image correspondence holds, as `NativeImage.Receipt.issue_image`
states it. `issue` plans the selection again (`Receipt.traced`); the build's own plan and that one
accept the same trace, whose image both give. That the file on disk has these bytes is
`verifyRetained`'s run-time comparison and publication's. -/
theorem lcb_exe_image {env : Evidence.Replay.Environment} {p : Policy} {stage : FilePath} {selection : Selection}
    (built : PlannedBuilds selection p stage) {build : AcceptedBuild} (mem : build ∈ built.val) {bytes : ByteArray}
    (receipt : (FilePath.mk "lcb.image-receipt", bytes) ∈ imageRecordsOf env p stage selection build) :
    ∃ image, lookupPath "lcb.exe" (build.trace.files build.plan) = some image ∧
      ∃ c plan, NativeImage.Receipt.traced p stage selection build.trace = .ok (c, plan) ∧
        ∃ reg, ImageTheorem.nativeReference selection.target = some reg ∧
          ∀ views : ImageTheorem.NativeModels reg.Env (Receipt.profile selection plan) reg.reference,
            Chain.SourceImage (reg.policy.models views) (Driver.production (NativeImage.Receipt.lcbProfile selection))
              selection.input.stageSource image := by
  obtain ⟨lcb, _, -, issued⟩ := imageReceipt_issued receipt
  have planned : ("lcb", build.plan) ∈ built.val.map AcceptedBuild.planned :=
    List.mem_map.mpr ⟨build, mem, by rw [AcceptedBuild.planned, lcb]⟩
  obtain ⟨_, own⟩ := selectionPlans_lcb built.property planned
  exact ⟨_, lcb_image_published own build.accepted, NativeImage.Receipt.issue_image issued⟩

/-- **What `prepare` hands to publication**: the inventory (the plans' outputs, the shared premise
receipt, and each image's records, `imageRecords`), the builds' files, already in the stage, and the
records still to write, except the
evidence receipts and pre-link certificates (`receiptRecords`), which `publicationIO` adds. -/
def prepared (env : Evidence.Replay.Environment) (p : Policy) (stage : FilePath) (selection : Selection)
    (built : List AcceptedBuild) : Publication.Prepared :=
  let images := imageRecords env p stage selection built
  ⟨(artifactNames (built.map AcceptedBuild.planned)).toList ++ images.map (·.1.toString),
    buildRecords built ++ images, built.flatMap fun build => build.trace.files build.plan⟩

/-- **Every name a selection publishes is safe and distinct**, for every selection, policy, stage
and accepted build of its plans, whatever the outcome of each image's certificate and receipt: the
inventory `prepare` hands to publication (`prepared`) is of `Publication.SafeName`s, pairwise
distinct: the two conjuncts of publication's validation (`Publication.validate`) on the expected
names hold. Its conjuncts on the stage's listing (regular files, named exactly the expected names)
are not covered. -/
theorem prepared_names_safe {env : Evidence.Replay.Environment} {selection : Selection} {p : Policy}
    {stage : FilePath} (built : PlannedBuilds selection p stage) :
    (prepared env p stage selection built.val).inventory.all Publication.SafeName = true ∧
      (prepared env p stage selection built.val).inventory.Nodup := by
  obtain ⟨built, planned⟩ := built
  -- The inventory is a function of each build's plan and its two outcomes.
  let outcome (b : AcceptedBuild) : Bool × Bool :=
    let certificate := certificateRecord selection b
    (certificate.1, (imageReceiptRecord env p stage selection b certificate).1)
  have names : (imageRecords env p stage selection built).map (·.1.toString) =
      (built.map fun b => (b.planned, outcome b)).flatMap fun q => imageNames q.1.1 q.2.1 q.2.2 := by
    simp only [imageRecords, List.map_flatMap, List.flatMap_map]
    refine congrArg (List.flatMap · built) (funext fun b => ?_)
    by_cases lcb : b.backend = "lcb" <;>
      simp [imageRecordsOf, imageNames, outcome, AcceptedBuild.planned, lcb]
  have plans : built.map AcceptedBuild.planned =
      (built.map fun b => (b.planned, outcome b)).map Prod.fst := by simp
  simp only [prepared, names]
  rw [plans] at planned ⊢
  generalize built.map (fun b => (b.planned, outcome b)) = qs at planned ⊢
  unfold selectionPlans at planned
  rcases hl : selection.llvm with _ | output <;> rcases hc : selection.lcb with _ | ⟨output', body⟩ <;>
    simp only [hl, hc, bind, Except.bind, pure, Except.pure] at planned
  · injection planned with planned
    rcases qs with _ | ⟨⟨k, x⟩, rest⟩ <;> simp only [List.map_cons, List.map_nil] at planned <;>
      cases planned
    decide
  · split at planned
    · cases planned
    · rename_i plan lcb
      injection planned with planned
      rcases qs with _ | ⟨⟨k, x, y⟩, _ | ⟨q, rest⟩⟩ <;> simp only [List.map_cons, List.map_nil] at planned <;>
        cases planned
      simp only [artifactNames, List.map_cons, List.map_nil, List.flatMap_cons, List.flatMap_nil,
        List.append_nil, lcbPlanSelected_names lcb]
      cases x <;> cases y <;> decide
  · split at planned
    · cases planned
    · rename_i plan llvm
      injection planned with planned
      rcases qs with _ | ⟨⟨k, x, y⟩, _ | ⟨q, rest⟩⟩ <;> simp only [List.map_cons, List.map_nil] at planned <;>
        cases planned
      simp only [artifactNames, List.map_cons, List.map_nil, List.flatMap_cons, List.flatMap_nil,
        List.append_nil, llvmPlan_names llvm]
      cases x <;> cases y <;> decide
  · split at planned
    · cases planned
    · rename_i plan llvm
      split at planned
      · cases planned
      · rename_i plan' lcb
        injection planned with planned
        rcases qs with _ | ⟨⟨k, x, y⟩, _ | ⟨⟨k', x', y'⟩, _ | ⟨q, rest⟩⟩⟩ <;>
          simp only [List.map_cons, List.map_nil] at planned <;> cases planned
        simp only [artifactNames, List.map_cons, List.map_nil, List.flatMap_cons, List.flatMap_nil,
          List.append_nil, llvmPlan_names llvm, lcbPlanSelected_names lcb]
        cases x <;> cases y <;> cases x' <;> cases y' <;> decide

/-- What publication admits for a selection: a preparation with the inventory and files of accepted
builds of the selection's plans in the stage, none of which the stack policy refuses. -/
def StackAdmitted (env : Evidence.Replay.Environment) (p : Policy) (selection : Selection)
    (stage : FilePath) (prepared : Publication.Prepared) : Prop :=
  ∃ built : PlannedBuilds selection p stage,
    prepared.inventory = (Native.prepared env p stage selection built.val).inventory ∧
    prepared.files = (Native.prepared env p stage selection built.val).files ∧
    ∀ build ∈ built.val, build.stackRefusal selection = none

/-- **The files publication admits include every selected backend's image, and each is within the
project's stack limit**: the image's demand, computed from those bytes, is established and at most the
limit when the project sets one. -/
theorem StackAdmitted.images {env : Evidence.Replay.Environment} {p : Policy} {selection : Selection}
    {stage : FilePath} {prepared : Publication.Prepared}
    (admitted : StackAdmitted env p selection stage prepared) {backend : Interfaces.BackendKind}
    (selected : match backend with
      | .llvm => selection.llvm.isSome = true
      | .lcb => selection.lcb.isSome = true) :
    ∃ image, (FilePath.mk (NativeImage.CertificateFile.imageName backend), image) ∈ prepared.files ∧
      ∀ limit, selection.loaded.resolution.settings.maxStackBytes = some limit →
        ∃ demand, imageStackDemand selection.target image = some demand ∧ demand ≤ limit := by
  obtain ⟨built, -, files, policy⟩ := admitted
  obtain ⟨-, llvm, lcb⟩ := built_image built
  obtain ⟨build, mem, image, found⟩ :
      ∃ build ∈ built.val, ∃ image, build.image? = some (backend, image) := by
    cases backend with
    | llvm => exact llvm selected
    | lcb => exact lcb selected
  refine ⟨image, files ▸ List.mem_flatMap.mpr ⟨build, mem, AcceptedBuild.image?_mem found⟩, ?_⟩
  have none := policy build mem
  unfold AcceptedBuild.stackRefusal at none
  rw [found] at none
  exact (imageStackRefusal_eq_none_iff selection.loaded.resolved).mp none

/-- **What the stack policy refuses of a selection's builds**: exactly when one has an image that
`Driver.imageStackRefusal` refuses, and then the refusal is that image's, of the first such build in
plan order (`Driver.imageStackRefusal_eq_some_iff` states its number, limit and key). -/
theorem admitStack_error_iff {selection : Selection} {p : Policy} {stage : FilePath}
    (built : PlannedBuilds selection p stage) {refusal : Refusal} :
    admitStack selection built.val = .error refusal ↔
      ∃ before build after backend image, built.val = before ++ build :: after ∧
        (∀ earlier ∈ before, earlier.stackRefusal selection = none) ∧
        build.image? = some (backend, image) ∧
        imageStackRefusal selection.manifestBytes selection.target backend image = some refusal := by
  have first : admitStack selection built.val = .error refusal ↔
      built.val.findSome? (·.stackRefusal selection) = some refusal := by
    unfold admitStack
    split
    · rename_i none; simp [none]
    · rename_i found; simp [found]
  rw [first, List.findSome?_eq_some_iff]
  constructor
  · rintro ⟨before, build, after, same, refused, none⟩
    obtain ⟨backend, image, found⟩ := (built_image built).1 build (by rw [same]; simp)
    exact ⟨before, build, after, backend, image, same, none, found, by
      simpa [AcceptedBuild.stackRefusal, found] using refused⟩
  · rintro ⟨before, build, after, backend, image, same, none, found, refused⟩
    exact ⟨before, build, after, same, by simpa [AcceptedBuild.stackRefusal, found] using refused, none⟩

/-- **A refusal of the publication is the stack policy refusal replay recomputes**: the refusal `admitStack`
gives of a selection's builds is `Driver.stackPolicyRefusal` of one of them, at its backend, on its image, or
on no image for a target without a final-image checker, whose refusal is the same for every image
(`Driver.targetStackRefusal_eq`). -/
theorem admitStack_policy {selection : Selection} {p : Policy} {stage : FilePath}
    (built : PlannedBuilds selection p stage) {refusal : Refusal}
    (refused : admitStack selection built.val = .error refusal) :
    ∃ build ∈ built.val, ∃ backend image, build.image? = some (backend, image) ∧
      stackPolicyRefusal selection.manifestBytes selection.target backend
        (if checksImages selection.target then some image else none) = some refusal := by
  obtain ⟨before, build, after, backend, image, same, -, found, refused⟩ := (admitStack_error_iff built).mp refused
  refine ⟨build, same ▸ by simp, backend, image, found, ?_⟩
  cases checks : checksImages selection.target with
  | true => simpa [stackPolicyRefusal, checks] using refused
  | false =>
    simpa [stackPolicyRefusal] using (targetStackRefusal_eq checks _ _ image).trans refused

/-- **What the producer records of a publication's refusal**: for the build `admitStack` refuses, at the
profile the selection ran its backend at, the refusal producer's stack-policy record is the certificate of
exactly that refusal, with that image's digest on a target with a final-image checker and no digest on a
target without one, whose refusal is of no image. The producer gives no certificate only for an image outside
SHA-256's domain, or a project or source it cannot identify. `concrete build` does not write it. -/
theorem admitStack_recorded {selection : Selection} {p : Policy} {stage : FilePath}
    (built : PlannedBuilds selection p stage) {refusal : Refusal}
    (refused : admitStack selection built.val = .error refusal) (env : Evidence.Replay.Environment) :
    ∃ build ∈ built.val, ∃ backend image, build.image? = some (backend, image) ∧
      let inputs : Evidence.Replay.RefusalBuildInputs :=
        ⟨backend, selection.target, selection.input, selection.manifestBytes, env,
          if checksImages selection.target then some image else none⟩
      let profile := productionProfile backend selection.target selection.ssaWork selection.imageStack
      Evidence.Produce.stackRefusalAt inputs profile =
        (Evidence.Produce.refusedImageDigest inputs.image).bind fun digest =>
          Evidence.Produce.refusalRecord inputs (.stack profile digest) refusal := by
  obtain ⟨build, mem, backend, image, found, policy⟩ := admitStack_policy built refused
  refine ⟨build, mem, backend, image, found, ?_⟩
  dsimp only [Evidence.Produce.stackRefusalAt, bind]
  refine congrArg _ (funext fun digest => ?_)
  rw [policy]
  rfl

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

/-- Emit the receipt. It reads no environment variable and no input: the publication
qualification's barrier exists only in the qualification entry points
(`Concrete.Native.PublicationControl`), never in either CLI. -/
def publicationReceipt (selection : Selection) : ExceptT Refusal IO Unit :=
  writeOutput "stdout" IO.getStdout s!"language-rules version {selection.version.canonical}\n"

/-- Convert uncaught IO errors at the publication boundary to the same internal refusal
used by both CLI handlers. BaseIO preserves the final world on either outcome, so the
transaction can clean up an acquired stage even after an uncaught IO error. -/
def publicationResult {α : Type} (action : IO (Except Refusal α)) : BaseIO (Except Refusal α) := do
  match ← action.toBaseIO with
  | .ok result => pure result
  | .error error => pure (.error (.internal (toString error)))

/-- **The preparation of a selection's builds**, its images linked and nothing published: the stack policy
admits every image (`admitStack`), or the publication is refused; then the records. -/
def prepareBuilds (p : Policy) (selection : Selection) (env : Evidence.Replay.Environment) (stage : FilePath)
    (built : PlannedBuilds selection p stage) :
    Except Refusal {prepared // StackAdmitted env p selection stage prepared} := do
  let ⟨_, within⟩ ← admitStack selection built.val
  let receipts ← receiptRecords env selection built.val
  let publication := prepared env p stage selection built.val
  return ⟨{ publication with records := publication.records ++ receipts }, built, rfl, rfl, within⟩

/-- The concrete operations interpreted by `LeanRuntimePublication`, under the catalog's
output-directory exclusivity premise. -/
def publicationIO (p : Policy) (selection : Selection) (env : Evidence.Replay.Environment) :
    Publication.Ops BaseIO Refusal where
  admitted := StackAdmitted env p selection
  occupied path _ := publicationResult <| (toolIO "inspect the output directory" (occupiedPath path)).run
  allocate dir := publicationResult <| (toolIO "create the build stage" do
    IO.FS.createDirAll (dir.parent.getD ".")
    freshSibling dir "build").run
  prepare stage := publicationResult <| (do
    liftExcept (prepareBuilds p selection env stage (← buildSelection p stage selection))
    : ExceptT Refusal IO {prepared // StackAdmitted env p selection stage prepared}).run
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
/-- The publication clause of the catalog's Lean runtime premise for one returning execution.
The interpreter
preserves the order of the concrete BaseIO actions. Each action already returns either
a value or a refusal, including errors raised by its underlying IO. The clock observes
resolution entry and transaction return. The allocator's resulting state records the time
of successful exclusive mkdir and the preceding filesystem snapshot. The change history
records edits by other processes using the alias convention of the catalog's output-directory
exclusivity premise.

After resolution succeeds, exclusivity licenses the operation contracts on the paths it
returned. This also relies on the catalog's build orchestration premise for stage-local effects of
the policy-verified native producer, on inherited stream behavior, and on complete successful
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
    TransactionPost (StackAdmitted env p selection) destination (view before) result (view after) := by
  have ⟨same, _, inScope, contracts⟩ := runtime resolution exclusive
  have post := transaction_contract contracts occupied invalid resolved inScope
  generalize (transaction ((publicationIO p selection env).interpret execute)
    occupied invalid destination).run resolved = execution at post ⊢
  obtain ⟨result, after⟩ := execution
  exact TransactionPost.withBefore same post

/-- The demand the policy compares is the registered native reference's, on every target that has one:
the demand of the image claims (`Certificate.ImageClaim`), for an image of either backend. -/
theorem imageStackDemand_eq_reference {target : Backend.LCB.Target}
    {reg : ImageTheorem.RegisteredReference target}
    (registered : ImageTheorem.nativeReference target = some reg) (image : ByteArray) :
    imageStackDemand target image = reg.reference.stackDemand image := by
  cases target <;> cases registered
  rfl

open Publication in
/-- **Every image `concrete build` publishes is within the project's stack limit.** Under the premises
of `publicationIO_contract`, when the transaction publishes, the destination is a directory that holds,
for each backend the selection has an output of, a regular file of that backend's image name whose
bytes have an established stack demand at most the project's `[policy] max-stack-bytes`, if it sets
one. The directory has one entry of each name (`validate`). -/
theorem published_images_within {World : Type} {execute : {α : Type} → BaseIO α → StateM World α}
    {view : World → Filesystem} {changed : Nat → FilePath → Prop} {time : World → Nat}
    {created : World → Acquisition}
    {p : Policy} {selection : Selection} {env : Evidence.Replay.Environment}
    {original destination : FilePath} {occupied invalid : Refusal} {before resolved after : World}
    (runtime : LeanRuntimePublication execute view changed time created p selection env
      original destination occupied invalid before resolved)
    (resolution : (execute (publicationResult (resolveDestination original).run)).run before = (.ok destination, resolved))
    (exclusive : (executionWindow ((publicationIO p selection env).interpret execute)
      changed time created occupied invalid destination before resolved).Exclusive destination)
    {inventory : Inventory}
    (published : (transaction ((publicationIO p selection env).interpret execute) occupied invalid
      destination).run resolved = (.published inventory, after))
    {backend : Interfaces.BackendKind}
    (selected : match backend with
      | .llvm => selection.llvm.isSome = true
      | .lcb => selection.lcb.isSome = true) :
    ∃ children image, view after destination = some (.directory children) ∧
      (children.map (·.1)).Nodup ∧
      (NativeImage.CertificateFile.imageName backend, Node.file image) ∈ children ∧
      ∀ limit, selection.loaded.resolution.settings.maxStackBytes = some limit →
        ∃ demand, imageStackDemand selection.target image = some demand ∧ demand ≤ limit := by
  have post := publicationIO_contract occupied invalid before resolved runtime resolution exclusive
  rw [published] at post
  obtain ⟨_, children, -, -, valid, tree, -, _, admitted, -, found, same, holds⟩ := post
  obtain ⟨image, mem, within⟩ := admitted.images selected
  rw [tree] at same
  cases same
  refine ⟨children, image, tree, ?_, holds _ mem, within⟩
  have names : (entries children).map (·.name) = children.map (·.1) := by
    simp [entries, Function.comp_def]
  rw [← names]
  exact (validate_inventory valid).2.nodup_iff.mpr (validate_safe valid).2

end Concrete.Native
