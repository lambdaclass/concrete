import Lean.Environment
import Concrete.Native.Verify
import Concrete.Native.Library
import Concrete.Native.Reproduce
import Concrete.Native.LcbImageCommand
import Concrete.Native.VerifyImage

/-!
# `concrete verify` (R-0743 step 7d.4)

**Two evaluators, one set of checks** (`Evaluator`; owner, 2026-12-30,
`docs/decisions.md`, "Kernel replay is a release audit"). `concrete verify` has the Lean kernel evaluate
the terms below: it is the audit a release needs, and costs minutes and gigabytes for each image.
`concrete verify --compiled` evaluates the same terms on the same bytes in this executable's compiled
code, in seconds: it is the routine check, and its verdict rests on `P_lean_compiler`, as
`concrete build`'s own checks do. A line of the first starts `verified` and names the kernel; a line of
the second starts `checked` and says that no kernel checked it. Everything else (the reads, the
reproduction, the refusals' names) is common to the two. The text below describes the first; the second
differs in steps 2, 3 and 5: it hashes the library in place, imports nothing, and evaluates the terms itself.

`concrete verify OUTPUT-DIRECTORY SOURCE.con` checks a directory `concrete build` published for
`SOURCE.con`, offline. It selects the source as `concrete build` does (`Driver.selectBuild`: the
canonical project-relative path, `Concrete.toml` in the working directory, at the verifier's target)
for the backends whose receipts the directory holds, forms their plans under the loaded native tool
policy (`selectionPlans`), and then:

1. **Reads the publication once** (`readSnapshot`): its entries must be exactly the plans'
   published inventory (`artifactNames`, and for each image its certificate `<backend>.cert` or the
   note `<backend>.cert-refused` and its stack fact `<backend>.stack-fact`, and for the LCB image its image-validated receipt
   `lcb.image-receipt` or the note `lcb.image-receipt-refused`, `expectedNames`), each a regular file no longer than its bound
   (`recordBound` for evidence receipts, the image-validated receipt and pre-link certificates,
   refused beyond it, as the kernel term refuses a
   longer receipt; `textBound` for the files the kernel or the comparison reads as bytes and
   `nativeBound` for objects and executables, incomplete beyond them). Every later check reads
   this snapshot, so it sees one state of the directory.
2. **Copies and identifies its library** (`Library.snapshot`, `Library.identity`): every file of
   the import closure of `Library.root` the importer can read is read once, hashed and copied into
   a fresh private directory; the manifest of those digests and the executable's bytes are the
   replay environment the kernel term compares with the receipt's build identity. The environment
   is imported from that directory alone (`Library.importSnapshot`), so the library the receipt is
   compared with is the library the kernel checks in. The directory is removed at the end.
3. **Has the kernel check, for each backend,** the declaration `Verify.lcb p = true` (or
   `Verify.llvm p = true`) for the read `p` given as literals, in the environment imported from
   that copy (`Library.root` and its imports), within `kernelBudget`. When the kernel refuses,
   the compiled evaluation of `Verify.Refusal`, which follows the term's checks, names one the read
   fails; the name explains the refusal, the verdict is the kernel's.
4. **Reproduces the publication, for each backend** (`Reproduce.run`, `Reproduce.check`,
   `Reproduce.checkImageRecords`): the
   build's runner over the snapshot, without starting a process, and every file it derives (the
   body, the runtime input, the runtime lowering, the inventory, the trace, the runtime premise
   receipt, the receipt and its tool pins, the certificate, the image's detached certificate or
   note, its stack fact, and the LCB image's image-validated receipt or note) compared with the published
   bytes; and the image is within the project's stack policy.
5. **Has the kernel check the published LCB image**, for a publication that holds
   `lcb.image-receipt`: the theorem `Verify.lcbImage p = true` for the published `lcb.exe`,
   `lcb.cert` and `lcb.link.sha256` with the source, project, route and target
   (`Concrete.Native.VerifyLcbImage`, `Concrete.Native.LcbImageCommand`). When the kernel refuses, the
   message names the term it refused and a check the image fails.

Backends are checked in plan order, each step in this order, and the first refusal ends the run.
It accepts only when every backend passes them all, and then prints, per backend, the declaration the
kernel checked and its measured cost (elapsed time and heartbeats), and for `lcb` the same of the image's
theorem, or that the publication makes no claim of its image. What acceptance establishes is
`Verify.lcb_check`, `Verify.lcb_reads` and `Verify.lcb_carriers` (and the LLVM counterparts) for the
read, `Verify.lcbImage_sound` for the image, and `Reproduce.check_sound` and
`Reproduce.checkImageRecords_sound` for the snapshot; their headers list the premises.

An image is verified with its certificate and no receipt by `concrete verify-image`
(`Concrete.Native.VerifyImage`), which in this CLI has the kernel check an LCB image by the same theorem
(`imageVerdict`), or with `--compiled` evaluates the same term in compiled code. It serves a publication this command refuses at the receipt's build identity, such as
one the installed compiler made.

Outcomes: accepted (exit 0); refused, a publication the verifier read and a check refuses, written
`verify refused: …` (exit 1); incomplete, a file it could not read or that exceeds its bound, an
import that failed, or a declaration the kernel did not decide within its budget (a
`Refusal.toolFailure`, exit 2).

What each layer reads. The kernel's term (`Verify.lcb`, `Verify.llvm`) is given the source, the
root manifest and the assembly or modules (`lcb_body.s`, `lcb_rt.ssa`, `lcb_rt.s`; `component.ll`,
`launcher.ll`) as bytes it hashes; the receipt's bytes, which it decodes within the record limits,
hashing the canonical encoding of the certificate inside it against the receipt's certificate
digest (`Replay.EnvelopeChecks`); the certificate file's bytes, which it compares byte for byte
with the record-file encoding of that certificate (`Verify.LCBRead.published`,
`Verify.LLVMRead.published`), hashing neither file; the executable's and the library's identity;
and the native objects, the link inputs and the executable as the verifier's digests
(`Digest.sha`, compiled). `Concrete.Native.Verify`, header, gives the kernel's hashing cost. The image's term
(`Verify.lcbImage`, step 5) is given the source, the root manifest and the bytes of `lcb.exe`, `lcb.cert`
and `lcb.link.sha256`. The traces (`<backend>.trace`), `llvm.link.sha256`, `runtime-premises.txt`,
`llvm.cert`, the stack facts, the notes and the image-validated receipt are not given to the kernel: the reproduction
compares them byte for byte with the files it derives
(`Reproduce.check`, `Reproduce.checkImageRecords`), as it compares `lcb_rt.s` and, on Linux,
`lcb_body.s`, in compiled code under `P_lean_compiler`.

**What the kernel says of the image, and what it does not.** `lcb.image-receipt` is written at build time
by compiled code, so its evidence of the final image is `compilerChecked` and stays so in the file. The
claim it makes of the image (`NativeImage.Receipt.issue_image`, `issue_returnWords`) is what
`Verify.lcbImage_sound` derives from the term the kernel checks here, so for a publication this command
accepts that claim rests on the kernel's evaluation, not on the compiled producer. The kernel does not
read the receipt file: that its digests, pins and graph are the ones of this build is the compiled
comparison of step 4. The command's verdict is the conjunction of all the layers.
-/

open System Lean

namespace Concrete.Native.VerifyCommand

open Concrete.Native.Verify Concrete.Native.KernelCheck Concrete.Driver Concrete.NativePolicy

/-! ## Bounds -/

/-- The longest evidence receipt, image-validated receipt or pre-link certificate
(`<backend>.certificate`) the verifier reads: the magic and the record limit.
The kernel term refuses every longer receipt (`Records.within`, `Tree.within_of_long`). -/
def recordBound : Nat := Evidence.Codecs.magic.length + Evidence.Codecs.recordLimits.bytes

/-- The longest assembly, module, runtime input, inventory, trace, premise receipt, detached image
certificate (`<backend>.cert`) or note the verifier reads. The kernel hashes about 270 bytes a second (`Concrete.Native.Verify`), so a longer file
handed to it could not be decided within `kernelBudget`. -/
def textBound : Nat := 2 ^ 20

/-- The longest object or executable the verifier reads and hashes. -/
def nativeBound : Nat := 2 ^ 30

/-- A published file's bound, by name, and whether exceeding it is a refusal (a record file the
term would refuse) or leaves verification incomplete. -/
def boundOf (name : String) : Nat × Bool :=
  if name.endsWith ".receipt" || name.endsWith ".image-receipt" || name.endsWith ".certificate" then (recordBound, true)
  else if name.endsWith ".o" || name.endsWith ".exe" then (nativeBound, false)
  else (textBound, false)

/-! ## Literals -/

def lcbExpr (p : LCBRead) : Expr :=
  mkAppN (mkConst ``LCBRead.mk) #[targetExpr p.target, .lit (.strVal p.sourcePath), blobExpr p.source,
    optionExpr (mkConst ``Blob) (p.manifest.map blobExpr), blobExpr p.compiler, blobExpr p.spec,
    blobExpr p.receipt, blobExpr p.certificate, blobExpr p.body, blobExpr p.runtimeInput,
    blobExpr p.runtimeAssembly, blobExpr p.bodyObject, blobExpr p.runtimeObject,
    listExpr (mkConst ``Blob) (p.linkInputs.map blobExpr), blobExpr p.executable]

def llvmExpr (p : LLVMRead) : Expr :=
  mkAppN (mkConst ``LLVMRead.mk) #[targetExpr p.target, .lit (.strVal p.sourcePath), blobExpr p.source,
    optionExpr (mkConst ``Blob) (p.manifest.map blobExpr), blobExpr p.compiler, blobExpr p.spec,
    blobExpr p.receipt, blobExpr p.certificate, blobExpr p.component, blobExpr p.launcher,
    blobExpr p.componentObject, blobExpr p.launcherObject,
    listExpr (mkConst ``Blob) (p.linkInputs.map blobExpr), blobExpr p.executable]

/-! ## Reading the publication -/

/-- At most `bound` bytes of a regular file: `none` when it holds more. -/
def readAtMost (path : FilePath) (bound : Nat) : IO (Option ByteArray) := do
  let handle ← IO.FS.Handle.mk path .read
  let mut bytes := ByteArray.empty
  repeat
    let chunk ← handle.read (64 * 1024)
    if chunk.isEmpty then break
    bytes := bytes ++ chunk
    if bytes.size > bound then return none
  return some bytes

/-- **The publication read once**: each of `names` in `dir`, refusing an entry that is not a
regular file or a record file longer than `recordBound`, and leaving verification incomplete for
any other file longer than its bound (`boundOf`). -/
def readSnapshot (dir : FilePath) (names : List String) :
    ExceptT Refusal IO (Except String Reproduce.Snapshot) := do
  let mut snapshot := []
  for name in names do
    let path := dir / name
    unless (← toolIO s!"inspect the published {name}" path.symlinkMetadata).type == .file do
      return .error s!"the published {name} is not a regular file"
    let (bound, refuse) := boundOf name
    match ← toolIO s!"read the published {name}" (readAtMost path bound) with
    | some bytes => snapshot := snapshot ++ [(FilePath.mk name, bytes)]
    | none =>
      if refuse then return .error s!"the published {name} is longer than the record limit ({bound} bytes)"
      throw (.toolFailure s!"the published {name} is longer than the verifier reads ({bound} bytes)")
  return .ok snapshot

/-- A file of the snapshot (`readSnapshot` read every name the verifier asks for). -/
def snapshotFile (snapshot : Reproduce.Snapshot) (name : String) : ExceptT Refusal IO ByteArray :=
  match lookupPath name snapshot with
  | some bytes => pure bytes
  | none => throw (.internal s!"the snapshot has no {name}")

def readBlob (snapshot : Reproduce.Snapshot) (name : String) : ExceptT Refusal IO Blob :=
  return Blob.of (← snapshotFile snapshot name).data.toList

/-- The verifier's digest of `bytes` in domain `d`, as the kernel's literal. -/
def digestBlob (d : Evidence.DigestDomain) (what : String) (bytes : ByteArray) :
    ExceptT Refusal IO Blob := do
  let some digest := Evidence.Digest.sha d bytes
    | throw (.toolFailure s!"{what} is outside SHA-256's domain")
  return Blob.of digest.bytes.data.toList

/-- The verifier's digest of a published file. -/
def readDigest (d : Evidence.DigestDomain) (snapshot : Reproduce.Snapshot) (name : String) :
    ExceptT Refusal IO Blob := do
  digestBlob d s!"the published {name}" (← snapshotFile snapshot name)

/-- The digests of the link inputs of `objects` in link order (`Platform.orderedLinkInputs`, the
inputs of the plan's link job, `Policy.link_orderedInputs`, `llvmPlan_links`,
`lcbPlanSelected_links`): each published object, and each pinned file (`readPinned` checks its
pinned digest). -/
def readLinkInputs (policy : Policy) (snapshot : Reproduce.Snapshot) (objects : Array FilePath) :
    ExceptT Refusal IO (List Blob) :=
  (policy.platform.orderedLinkInputs objects).toList.mapM fun
    | .local path => readDigest .linkInput snapshot path.toString
    | .pinned file => do
      let bytes ← toolIO s!"read the pinned link input {file.path}" (readPinned file)
      digestBlob .linkInput s!"the pinned link input {file.path}" bytes

/-- What the verifier hands every backend's term besides the published files. -/
structure Context where
  target : Backend.LCB.Target
  sourcePath : String
  source : Blob
  manifest : Option Blob
  compiler : Blob
  spec : Blob
  policy : Policy

def readLCB (ctx : Context) (snapshot : Reproduce.Snapshot) : ExceptT Refusal IO LCBRead := do
  return {
    target := ctx.target, sourcePath := ctx.sourcePath, source := ctx.source, manifest := ctx.manifest,
    compiler := ctx.compiler, spec := ctx.spec
    receipt := ← readBlob snapshot "lcb.receipt", certificate := ← readBlob snapshot "lcb.certificate"
    body := ← readBlob snapshot "lcb_body.s", runtimeInput := ← readBlob snapshot "lcb_rt.ssa"
    runtimeAssembly := ← readBlob snapshot "lcb_rt.s"
    bodyObject := ← readDigest .objectFile snapshot "lcb_body.o"
    runtimeObject := ← readDigest .objectFile snapshot "lcb_rt.o"
    linkInputs := ← readLinkInputs ctx.policy snapshot lcbObjects
    executable := ← readDigest .executable snapshot "lcb.exe" }

def readLLVM (ctx : Context) (snapshot : Reproduce.Snapshot) : ExceptT Refusal IO LLVMRead := do
  return {
    target := ctx.target, sourcePath := ctx.sourcePath, source := ctx.source, manifest := ctx.manifest,
    compiler := ctx.compiler, spec := ctx.spec
    receipt := ← readBlob snapshot "llvm.receipt", certificate := ← readBlob snapshot "llvm.certificate"
    component := ← readBlob snapshot "component.ll", launcher := ← readBlob snapshot "launcher.ll"
    componentObject := ← readDigest .objectFile snapshot "component.o"
    launcherObject := ← readDigest .objectFile snapshot "launcher.o"
    linkInputs := ← readLinkInputs ctx.policy snapshot llvmObjects
    executable := ← readDigest .executable snapshot "llvm.exe" }

/-- Which evaluator a command names: the kernel (`concrete verify`, `concrete verify-image`) or
compiled code (the same commands with `--compiled`). -/
inductive Mode where
  | kernel
  | compiled

/-- **Who evaluates the terms of a verification** (`Verify.lcb`, `Verify.llvm`, `Verify.lcbImage`) on
what the command read (header). What a term's truth establishes (`Verify.lcb_check`,
`Verify.lcbImage_sound`) does not depend on the evaluator; what says that it is true does. -/
inductive Evaluator where
  /-- The Lean kernel, in the environment imported from the verifier's copy of its library: the
  term's truth rests on `P_lean_kernel`. -/
  | kernel (env : Environment)
  /-- This executable's compiled code, and no kernel: the term's truth rests on `P_lean_compiler`. -/
  | compiled

/-- The start of a backend's verdict line. -/
def Evaluator.verdict (backend : String) : Evaluator → String
  | .kernel _ => s!"verified {backend}: "
  | .compiled => s!"checked {backend} in compiled code, not by the Lean kernel: "

/-- Evaluate `term` (`Verify.{backend}` of what was read), whose value compiled code computes as
`value`: the clause of the verdict that says who found it true; when it is false, the refusal with the
name of a failed check (`named`). -/
def verifyOne (evaluator : Evaluator) (backend : String) (named : Unit → Except String Unit) (name : Name)
    (term : Expr) (value : Unit → Bool) : ExceptT Refusal IO (Except String String) := do
  let refused (who : String) : Except String String :=
    let reason := match named () with
      | .error reason => reason
      | .ok () => "the compiled diagnosis names no failed check"
    .error s!"{backend}: {who} refused Concrete.Native.Verify.{backend} = true: {reason}"
  match evaluator with
  | .compiled =>
    return if value () then .ok s!"Concrete.Native.Verify.{backend} evaluates to true" else refused "compiled code"
  | .kernel env =>
    match ← liftM (kernelCheck env name term) with
    | .checked cost _ =>
      return .ok (s!"the kernel checked Concrete.Native.Verify.{backend} = true in " ++
        s!"{cost.milliseconds} ms, {cost.heartbeats} heartbeats (budget {kernelBudget})")
    | .undecided reason => throw (.toolFailure s!"verify {backend}: {reason}")
    | .refused => return refused "the kernel"

/-- The evaluation of one backend's term on the snapshot. -/
def verifyBackend (evaluator : Evaluator) (ctx : Context) (snapshot : Reproduce.Snapshot) (backend : String) :
    ExceptT Refusal IO (Except String String) := do
  if backend == "lcb" then
    let p ← readLCB ctx snapshot
    verifyOne evaluator backend (fun () => Refusal.lcb p) `Concrete.Native.VerifyCommand.verifiedLCB
      (mkApp (mkConst ``Verify.lcb) (lcbExpr p)) (fun () => Verify.lcb p)
  else
    let p ← readLLVM ctx snapshot
    verifyOne evaluator backend (fun () => Refusal.llvm p) `Concrete.Native.VerifyCommand.verifiedLLVM
      (mkApp (mkConst ``Verify.llvm) (llvmExpr p)) (fun () => Verify.llvm p)

/-- The published LCB image as the kernel's term reads it (`Verify.LCBImageRead`): the selection's route,
path, source and manifest with the published inventory, certificate and image. -/
def readLCBImage (ctx : Context) (route : Interfaces.Route) (snapshot : Reproduce.Snapshot) :
    ExceptT Refusal IO LCBImageRead := do
  return {
    target := ctx.target, route, sourcePath := Blob.of ctx.sourcePath.toUTF8.data.toList
    source := ctx.source, manifest := ctx.manifest
    inventory := ← readBlob snapshot "lcb.link.sha256"
    certificate := ← readBlob snapshot (certificateName "lcb" true)
    image := NativeImage.Elf64.LEBytes.ofByteArray (← snapshotFile snapshot "lcb.exe") }

/-- Have the kernel check `Verify.lcbImage p = true` for the LCB image `name` (`LcbImageCommand.check`):
the clause of the verdict that says so, or the term it refused with a check the image fails. -/
def kernelImage (env : Environment) (name : String) (p : LCBImageRead) :
    ExceptT Refusal IO (Except String String) := do
  match ← liftM (LcbImageCommand.check env p (LcbImageCommand.hintsOf p)) with
  | .checked cost =>
    return .ok (s!"the kernel checked Concrete.Native.Verify.lcbImage = true of {name} in " ++
      s!"{cost.milliseconds} ms, {cost.heartbeats} heartbeats")
  | .refused piece =>
    return .error s!"{name}: the kernel refused {piece} = true: {LcbImageCommand.reason p}"
  | .undecided reason => throw (.toolFailure s!"verify {name}: {reason}")

/-- Evaluate the same term, `Verify.lcbImage p`, in compiled code: no hints, no budget and no kernel. -/
def compiledImage (name : String) (p : LCBImageRead) : Except String String :=
  if lcbImage p then .ok s!"Concrete.Native.Verify.lcbImage evaluates to true of {name}"
  else .error s!"{name}: compiled code refused Concrete.Native.Verify.lcbImage = true: {LcbImageCommand.reason p}"

/-- **The check of the published LCB image** (`kernelImage`, `compiledImage`), when the publication
holds an image-validated receipt: `Verify.lcbImage` of the published files. It gives the clause of the
verdict line about the image. A publication with the note in the receipt's place claims nothing of its
image, and the clause says so. -/
def verifyPublishedImage (evaluator : Evaluator) (ctx : Context) (route : Interfaces.Route)
    (snapshot : Reproduce.Snapshot) : ExceptT Refusal IO (Except String String) := do
  if (lookupPath (imageReceiptName true) snapshot).isNone then
    return .ok ("lcb.exe has no image-validated receipt, so " ++ match evaluator with
      | .kernel _ => "the kernel checked no claim of the image"
      | .compiled => "no claim of the image was checked")
  let p ← readLCBImage ctx route snapshot
  match evaluator with
  | .kernel env => kernelImage env "lcb.exe" p
  | .compiled => return compiledImage "lcb.exe" p

/-- Run `act` on a copy of the compiler's library (`Library.snapshot`), removed at the end. -/
def withLibrary {α : Type} (act : Library.Snapshot → ExceptT Refusal IO α) : ExceptT Refusal IO α := do
  let library ← toolIO "copy the compiler's library" do Library.snapshot (← Library.searchPath)
  try act library
  finally
    discard (IO.FS.removeDirAll library.dir |>.toBaseIO)

/-- The files of `concrete verify-image` as the kernel's term reads them. The target is the one an image
certificate binds (`CertificateFile.bindingOf`). -/
def imageRead (files : ImageFiles) : LCBImageRead where
  target := .aarch64Linux
  route := files.route
  sourcePath := .of files.loaded.input.path.toUTF8.data.toList
  source := .of files.loaded.input.source.data.toList
  manifest := files.loaded.manifest.map (.of ·.data.toList)
  inventory := .of files.inventory.data.toList
  certificate := .of files.certificate.data.toList
  image := .ofByteArray files.image

/-- **The development CLI's `concrete verify-image`**: the compiled verifier, whose refusals are named and
cheap, and then, for an image whose code shows the LCB backend, the kernel's check of
`Verify.lcbImage p = true` for the files read (`imageRead`), in a copy of this CLI's library, so that the
acceptance of an LCB image is the kernel's. The term asks more than the compiled verifier: the
certificate is the one the image's bytes determine, and the image passes the checks against the
registered run. An LLVM image is verified in compiled code alone, and the line says so.
With `--compiled` compiled code evaluates the same term, and the line says that no kernel did. -/
def imageVerdict (mode : Mode) : ImageVerdict := fun files => do
  match ← compiledVerdict files with
  | .error refused => return .error refused
  | .ok line =>
    let p := imageRead files
    unless NativeImage.ImageBackend.imageBackend p.image = some .lcb do
      return .ok s!"{line}; the kernel checks LCB images only"
    match mode with
    | .compiled => return (compiledImage "the image" p).map (s!"{line}; " ++ ·)
    | .kernel => withLibrary fun library => do
      let env ← toolIO "import the compiler's library" (Library.importSnapshot library)
      return (← kernelImage env "the image" p).map ("verified; " ++ ·)

/-- The reproduction of one backend's publication on the snapshot (`Reproduce`). -/
def reproduce (policy : Policy) (dir : FilePath) (snapshot : Reproduce.Snapshot)
    (env : Evidence.Replay.Environment) (selection : Selection) (backend : String) (plan : Plan) :
    ExceptT Refusal IO (Except String Unit) := do
  match ← toolIO s!"reproduce the {backend} build" (Reproduce.run policy snapshot dir plan).run with
  | .error refused => return .error s!"{backend}: {refused}"
  | .ok trace =>
    let checked : Except String Unit := match passed : Reproduce.check snapshot env selection backend plan trace with
      | .error reason => .error reason
      | .ok () => Reproduce.checkImageRecords snapshot env policy dir selection
          ⟨backend, plan, trace, (Reproduce.check_sound passed).2.1⟩
    return checked.mapError (s!"{backend}: " ++ ·)

/-- The checks of `verify` after the publication is read, by `evaluator`, with the replay environment
`env` of the verifier's executable and library. -/
def checkWith (policy : Policy) (dir : FilePath) (selection : Selection) (plans : List (String × Plan))
    (snapshot : Reproduce.Snapshot) (target : Backend.LCB.Target) (env : Evidence.Replay.Environment)
    (evaluator : Evaluator) : ExceptT Refusal IO (Option String) := do
  let ctx : Context := ⟨target, selection.input.path, Blob.of selection.input.source.data.toList,
    selection.manifestBytes.map (Blob.of ·.data.toList),
    Blob.of env.compiler.bytes.data.toList, Blob.of env.spec.bytes.data.toList, policy⟩
  let mut lines := #[]
  for (backend, plan) in plans do
    match ← verifyBackend evaluator ctx snapshot backend with
    | .error refused => return some refused
    | .ok checked =>
      match ← reproduce policy dir snapshot env selection backend plan with
      | .error refused => return some refused
      | .ok () =>
        let image ← if backend == "lcb" then verifyPublishedImage evaluator ctx selection.route snapshot else pure (.ok "")
        match image with
        | .error refused => return some refused
        | .ok clause =>
          lines := lines.push (evaluator.verdict backend ++ checked ++
            "; the publication is the verifier's reproduction" ++ (if clause.isEmpty then "" else s!"; {clause}") ++ "\n")
  for line in lines do
    writeOutput "stdout" IO.getStdout line
  return none

/-- The files a publication of `plans` holds, given its `entries`: the plans' inventory and, for each
image, its certificate if the directory has one, else the note, and its stack fact. The reproduction, not this
choice, decides which of the two the build writes (`Reproduce.checkImageRecords`); so too for the
LCB image's image-validated receipt. -/
def expectedNames (plans : List (String × Plan)) (entries : List String) : List String :=
  (artifactNames plans).toList ++ plans.flatMap fun (backend, _) =>
    imageNames backend (entries.contains (certificateName backend true))
      (entries.contains (imageReceiptName true))

/-- `concrete verify DIR SOURCE` (`--compiled` in the mode `.compiled`) at `target` under `policy`: the
refusal, if any. It writes the
verdict lines only when every backend is accepted. `onManifest` is told the manifest's bytes and
`onLoad` the loaded input, as `Driver.selectBuild` states, so the CLI renders a refusal against them. -/
def verify (mode : Mode) (dir source : FilePath) (target : Backend.LCB.Target) (policy : Policy)
    (onManifest : ByteArray → IO Unit) (onLoad : Stages.Input → IO Unit) :
    ExceptT Refusal IO (Option String) := do
  let entries ← toolIO s!"list {dir}" do
    return (← dir.readDir).toList.map (·.fileName)
  let backends := ["llvm", "lcb"].filter fun backend => entries.contains s!"{backend}.receipt"
  let kind : Option Interfaces.BackendKind := match backends with
    | ["llvm"] => some .llvm
    | ["lcb"] => some .lcb
    | _ => none
  if backends.isEmpty then
    return some s!"{dir} holds no receipt"
  let selection ← selectBuild source kind (pure target) onManifest onLoad
  let plans ← liftExcept (selectionPlans selection policy dir)
  let expected := expectedNames plans entries
  unless expected.mergeSort == entries.mergeSort do
    return some s!"{dir} is not the published inventory of its receipts' backends"
  let snapshot ← match ← readSnapshot dir expected with
    | .error refused => return some refused
    | .ok snapshot => pure snapshot
  let checks := checkWith policy dir selection plans snapshot target
  match mode with
  | .compiled => checks (← Library.environment) .compiled
  | .kernel =>
    let exe ← toolIO "read the concrete executable" do IO.FS.readBinFile (← IO.appPath)
    withLibrary fun library => do
      let env ← Library.identity exe library.manifest
      checks env (.kernel (← toolIO "import the compiler's library" (Library.importSnapshot library)))

end Concrete.Native.VerifyCommand
