import Lean.Environment
import Concrete.Native.Verify
import Concrete.Native.Library
import Concrete.Native.Reproduce

/-!
# `concrete verify` (R-0743 step 7d.4)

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
   note, its stack fact, and the LCB image's image-validated receipt or note) compared with the published bytes; and the image is within the project's stack policy.

Backends are checked in plan order, kernel then reproduction, and the first refusal ends the run.
It accepts only when every backend passes both, and then prints, per backend, the declaration the
kernel checked and its measured cost (elapsed time and heartbeats). What acceptance establishes is
`Verify.lcb_check`, `Verify.lcb_reads` and `Verify.lcb_carriers` (and the LLVM counterparts) for the
read, and `Reproduce.check_sound` and `Reproduce.checkImageRecords_sound` for the snapshot; their
headers list the premises.

The image certificate here is compared, not verified against an image of unknown origin: that is
`concrete verify-image` (`Concrete.Native.VerifyImage`), which needs no receipt and no library.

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
(`Digest.sha`, compiled). `Concrete.Native.Verify`, header, gives the kernel's hashing cost. The trace (`<backend>.trace`), the link inventory (`<backend>.link.sha256`),
`runtime-premises.txt`, the image's certificate or note, its stack fact and the image-validated receipt or note are not given to the kernel: the
reproduction compares them byte for byte with the files it derives (`Reproduce.check`,
`Reproduce.checkImageRecords`), as it compares `lcb_rt.s` and, on Linux,
`lcb_body.s`, in compiled code under `P_lean_compiler`. So the kernel checks no image certificate
and no image-validated receipt: the claim `lcb.image-receipt` makes of the image
(`NativeImage.Receipt.issue_image`) rests on `P_lean_compiler`. The command's verdict is the conjunction of
both layers.
-/

open System Lean

namespace Concrete.Native.VerifyCommand

open Concrete.Native.Verify Concrete.Driver Concrete.NativePolicy

/-- The kernel budget of one backend's declaration, in heartbeats (the kernel's deterministic
resource count, `maxHeartbeats` of `Environment.addDeclCore`). Measured on `tests/slice0/answer.con`
with its pin-only manifest on `x86_64-linux` (2026-12-14, round 5): the LLVM declaration took
219,275,229 heartbeats (28 s), the LCB declaration 271,677,386 (36 s), and the process peaked at
9.1 GB. The budget is about four times the larger. A declaration the kernel does not decide within
it leaves verification incomplete. -/
def kernelBudget : Nat := 1200000000

/-- The kernel's recursion limit for the declaration (the evidence controls check the same terms
at `maxRecDepth 100000`). -/
def kernelRecDepth : Nat := 100000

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

def chunkExpr (c : Chunk) : Expr :=
  mkApp2 (mkConst ``Chunk.mk) (.lit (.natVal c.length)) (.lit (.natVal c.value))

def listExpr (type : Expr) : List Expr → Expr
  | [] => mkApp (mkConst ``List.nil [Level.zero]) type
  | e :: rest => mkApp3 (mkConst ``List.cons [Level.zero]) type e (listExpr type rest)

def blobExpr (b : Blob) : Expr :=
  mkApp (mkConst ``Blob.mk) (listExpr (mkConst ``Chunk) (b.chunks.map chunkExpr))

def optionExpr (type : Expr) : Option Expr → Expr
  | none => mkApp (mkConst ``Option.none [Level.zero]) type
  | some e => mkApp2 (mkConst ``Option.some [Level.zero]) type e

def targetExpr : Backend.LCB.Target → Expr
  | .x86_64Linux => mkConst ``Backend.LCB.Target.x86_64Linux
  | .aarch64Linux => mkConst ``Backend.LCB.Target.aarch64Linux
  | .aarch64Macos => mkConst ``Backend.LCB.Target.aarch64Macos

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

/-! ## The kernel check -/

/-- What one kernel check cost. -/
structure Cost where
  milliseconds : Nat
  heartbeats : Nat

/-- What the kernel did with a declaration: checked it, at a cost; refused it; or did not decide
it within its limits. -/
inductive KernelResult where
  | checked (cost : Cost)
  | refused
  | undecided (reason : String)

/-- Have the kernel check `term = true` as a theorem, within `kernelBudget`. -/
def kernelCheck (env : Environment) (name : Name) (term : Expr) : IO KernelResult := do
  let bool := mkConst ``Bool
  let type := mkApp3 (mkConst ``Eq [Level.one]) bool term (mkConst ``Bool.true)
  let proof := mkApp2 (mkConst ``Eq.refl [Level.one]) bool (mkConst ``Bool.true)
  let decl := Declaration.thmDecl { name, levelParams := [], type, value := proof }
  let start ← IO.monoMsNow
  let beats ← IO.getNumHeartbeats
  let result := env.addDeclCore kernelBudget.toUSize kernelRecDepth.toUSize decl none
  match result with
  | .ok _ =>
    return .checked ⟨(← IO.monoMsNow) - start, (← IO.getNumHeartbeats) - beats⟩
  | .error .deterministicTimeout =>
    return .undecided s!"the kernel did not decide it within the budget of {kernelBudget} heartbeats"
  | .error .deepRecursion => return .undecided "the kernel exceeded its recursion limit"
  | .error .excessiveMemory => return .undecided "the kernel exceeded its memory limit"
  | .error .interrupted => return .undecided "the kernel was interrupted"
  -- The proof `Eq.refl true` has the declared type only if the term reduces to `true`.
  | .error (.declTypeMismatch ..) => return .refused
  | .error _ => return .undecided "the kernel could not check the declaration in the imported environment"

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

/-- Have the kernel check the declaration; when it refuses, name the check (`named`). -/
def verifyOne (env : Environment) (backend : String) (named : Unit → Except String Unit) (name : Name)
    (term : Expr) : ExceptT Refusal IO (Except String Cost) := do
  match ← liftM (kernelCheck env name term) with
  | .checked cost => return .ok cost
  | .undecided reason => throw (.toolFailure s!"verify {backend}: {reason}")
  | .refused =>
    let reason := match named () with
      | .error reason => reason
      | .ok () => "the compiled diagnosis names no failed check"
    return .error s!"{backend}: the kernel refused Concrete.Native.Verify.{backend} = true: {reason}"

/-- The kernel's check of one backend's term on the snapshot. -/
def kernelVerify (env : Environment) (ctx : Context) (snapshot : Reproduce.Snapshot) (backend : String) :
    ExceptT Refusal IO (Except String Cost) := do
  if backend == "lcb" then
    let p ← readLCB ctx snapshot
    verifyOne env backend (fun () => Refusal.lcb p) `Concrete.Native.VerifyCommand.verifiedLCB
      (mkApp (mkConst ``Verify.lcb) (lcbExpr p))
  else
    let p ← readLLVM ctx snapshot
    verifyOne env backend (fun () => Refusal.llvm p) `Concrete.Native.VerifyCommand.verifiedLLVM
      (mkApp (mkConst ``Verify.llvm) (llvmExpr p))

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

/-- The checks of `verify` after the publication is read, with the executable's bytes `exe` and the
copy `library` of its library. -/
def checkWith (policy : Policy) (dir : FilePath) (selection : Selection) (plans : List (String × Plan))
    (snapshot : Reproduce.Snapshot) (target : Backend.LCB.Target) (exe : ByteArray)
    (library : Library.Snapshot) : ExceptT Refusal IO (Option String) := do
  let env ← Library.identity exe library.manifest
  let imported ← toolIO "import the compiler's library" (Library.importSnapshot library)
  let ctx : Context := ⟨target, selection.input.path, Blob.of selection.input.source.data.toList,
    selection.manifestBytes.map (Blob.of ·.data.toList),
    Blob.of env.compiler.bytes.data.toList, Blob.of env.spec.bytes.data.toList, policy⟩
  let mut lines := #[]
  for (backend, plan) in plans do
    match ← kernelVerify imported ctx snapshot backend with
    | .error refused => return some refused
    | .ok cost =>
      match ← reproduce policy dir snapshot env selection backend plan with
      | .error refused => return some refused
      | .ok () =>
        lines := lines.push (s!"verified {backend}: the kernel checked Concrete.Native.Verify.{backend} = true in " ++
          s!"{cost.milliseconds} ms, {cost.heartbeats} heartbeats (budget {kernelBudget}); " ++
          s!"the publication is the verifier's reproduction\n")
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

/-- `concrete verify DIR SOURCE` at `target` under `policy`: the refusal, if any. It writes the
verdict lines only when every backend is accepted. `onManifest` is told the manifest's bytes and
`onLoad` the loaded input, as `Driver.selectBuild` states, so the CLI renders a refusal against them. -/
def verify (dir source : FilePath) (target : Backend.LCB.Target) (policy : Policy)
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
  let exe ← toolIO "read the concrete executable" do IO.FS.readBinFile (← IO.appPath)
  let library ← toolIO "copy the compiler's library" do Library.snapshot (← Library.searchPath)
  try checkWith policy dir selection plans snapshot target exe library
  finally
    discard (IO.FS.removeDirAll library.dir |>.toBaseIO)

end Concrete.Native.VerifyCommand
