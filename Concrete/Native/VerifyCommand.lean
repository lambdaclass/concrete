import Lean.Environment
import Lean.Util.Path
import Concrete.Native.Verify
import Concrete.Native.Build

/-!
# `concrete verify` (R-0743 step 7d.4)

`concrete verify OUTPUT-DIRECTORY SOURCE.con` checks a directory `concrete build` published for
`SOURCE.con`, offline. It reads the source and the root manifest as `concrete build` does
(canonical project-relative path, `Concrete.toml` in the working directory), then, for each
backend whose receipt the directory holds:

1. reads the backend's published files by their fixed names (`Native.backendNames`), refusing a
   directory whose entries are not exactly the published inventory of those backends or any entry
   that is not a regular file, and the native tool policy's pinned link inputs
   (`readPinned`, which checks each file's pinned digest);
2. has the Lean kernel check the declaration `Verify.lcb p = true` (or `Verify.llvm p = true`) for
   the read `p` given as literals, in an environment imported from the compiler's `.olean` files
   (`Concrete.Native.Verify` and its imports), within the kernel budget `kernelBudget`;
3. when the kernel refuses, names the first check the read fails by the compiled evaluation of
   `Verify.Refusal`, which mirrors the term's checks in order. The name explains the refusal; the
   verdict is the kernel's.

It accepts only when the kernel accepts every backend's declaration, and then prints, per backend,
the declaration the kernel checked and its measured cost (elapsed time and heartbeats). What
acceptance establishes is `Verify.lcb_check`, `Verify.lcb_reads` and `Verify.lcb_carriers` (and the
LLVM counterparts) for the read; their header lists the premises.

Outcomes: accepted (exit 0); refused, a publication the verifier read and a check refuses, written
`verify refused: …` (exit 1); incomplete, a file it could not read, an import that failed or a
declaration the kernel did not decide within its budget (a `Refusal.toolFailure`, exit 2).

The native objects, the link inputs and the executable are given to the kernel by the verifier's
digests (`Digest.sha`, compiled); every other published file is given as bytes and the kernel
hashes it (`Concrete.Native.Verify`, header, for the kernel's hashing cost).
-/

open System Lean

namespace Concrete.Native.VerifyCommand

open Concrete.Native.Verify Concrete.Driver Concrete.NativePolicy

/-- The kernel budget of one backend's declaration, in heartbeats (the kernel's deterministic
resource count, `maxHeartbeats` of `Environment.addDeclCore`). Measured on `tests/slice0/answer.con`
on `x86_64-linux` (2026-12-12): the LLVM declaration took 228,297,009 heartbeats (40 s), the LCB
declaration 283,592,477 (59 s), and the process peaked at 9.0 GB. The budget is about four times the
larger. A declaration the kernel does not decide within it leaves verification incomplete. -/
def kernelBudget : Nat := 1200000000

/-- The kernel's recursion limit for the declaration (the evidence controls check the same terms
at `maxRecDepth 100000`). -/
def kernelRecDepth : Nat := 100000

/-! ## Literals -/

def blobExpr (b : Blob) : Expr :=
  mkApp2 (mkConst ``Blob.mk) (.lit (.natVal b.length)) (.lit (.natVal b.value))

def optionExpr (type : Expr) : Option Expr → Expr
  | none => mkApp (mkConst ``Option.none [Level.zero]) type
  | some e => mkApp2 (mkConst ``Option.some [Level.zero]) type e

def listExpr (type : Expr) : List Expr → Expr
  | [] => mkApp (mkConst ``List.nil [Level.zero]) type
  | e :: rest => mkApp3 (mkConst ``List.cons [Level.zero]) type e (listExpr type rest)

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

/-- The search path of the compiler's `.olean` files: those of the Lake build this executable
belongs to (`.lake/build/lib/lean` beside `.lake/build/bin`, and each package's) and the toolchain's. -/
def initSearchPath : IO Unit := do
  let exe ← IO.FS.realPath (← IO.appPath)
  let some build := exe.parent >>= (·.parent)
    | throw (IO.userError "cannot locate the compiler's build directory")
  let mut paths : System.SearchPath := [build / "lib" / "lean"]
  if let some lake := build.parent then
    let packages := lake / "packages"
    if ← packages.isDir then
      for entry in ← packages.readDir do
        let lib := entry.path / ".lake" / "build" / "lib" / "lean"
        if ← lib.isDir then paths := paths ++ [lib]
  Lean.initSearchPath (← findSysroot) paths

/-- Import the term's module from the compiler's `.olean` files. -/
def importEnvironment : IO Environment := do
  initSearchPath
  importModules #[{ module := `Concrete.Native.Verify }] {}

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

/-- A published file's bytes, refusing an entry that is not a regular file. -/
def readFile (dir : FilePath) (name : String) : ExceptT Refusal IO ByteArray :=
  toolIO s!"read the published {name}" do
    let path := dir / name
    unless (← path.symlinkMetadata).type == .file do
      throw (IO.userError s!"{name} is not a regular file")
    IO.FS.readBinFile path

def readBlob (dir : FilePath) (name : String) : ExceptT Refusal IO Blob :=
  return Blob.of (← readFile dir name).data.toList

/-- The verifier's digest of `bytes` in domain `d`, as the kernel's literal. -/
def digestBlob (d : Evidence.DigestDomain) (what : String) (bytes : ByteArray) :
    ExceptT Refusal IO Blob := do
  let some digest := Evidence.Digest.sha d bytes
    | throw (.toolFailure s!"{what} is outside SHA-256's domain")
  return Blob.of digest.bytes.data.toList

/-- The verifier's digest of a published file. -/
def readDigest (d : Evidence.DigestDomain) (dir : FilePath) (name : String) :
    ExceptT Refusal IO Blob := do
  digestBlob d s!"the published {name}" (← readFile dir name)

/-- The digests of the link inputs of `objects` in link order (`Platform.orderedLinkInputs`, the
inputs of the plan's link job, `Policy.link_orderedInputs`, `llvmPlan_links`,
`lcbPlanSelected_links`): each published object, and each pinned file (`readPinned` checks its
pinned digest). -/
def readLinkInputs (policy : Policy) (dir : FilePath) (objects : Array FilePath) :
    ExceptT Refusal IO (List Blob) :=
  (policy.platform.orderedLinkInputs objects).toList.mapM fun
    | .local path => readDigest .linkInput dir path.toString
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

def readLCB (ctx : Context) (dir : FilePath) : ExceptT Refusal IO LCBRead := do
  return {
    target := ctx.target, sourcePath := ctx.sourcePath, source := ctx.source, manifest := ctx.manifest,
    compiler := ctx.compiler, spec := ctx.spec
    receipt := ← readBlob dir "lcb.receipt", certificate := ← readBlob dir "lcb.certificate"
    body := ← readBlob dir "lcb_body.s", runtimeInput := ← readBlob dir "lcb_rt.ssa"
    runtimeAssembly := ← readBlob dir "lcb_rt.s"
    bodyObject := ← readDigest .objectFile dir "lcb_body.o"
    runtimeObject := ← readDigest .objectFile dir "lcb_rt.o"
    linkInputs := ← readLinkInputs ctx.policy dir lcbObjects
    executable := ← readDigest .executable dir "lcb.exe" }

def readLLVM (ctx : Context) (dir : FilePath) : ExceptT Refusal IO LLVMRead := do
  return {
    target := ctx.target, sourcePath := ctx.sourcePath, source := ctx.source, manifest := ctx.manifest,
    compiler := ctx.compiler, spec := ctx.spec
    receipt := ← readBlob dir "llvm.receipt", certificate := ← readBlob dir "llvm.certificate"
    component := ← readBlob dir "component.ll", launcher := ← readBlob dir "launcher.ll"
    componentObject := ← readDigest .objectFile dir "component.o"
    launcherObject := ← readDigest .objectFile dir "launcher.o"
    linkInputs := ← readLinkInputs ctx.policy dir llvmObjects
    executable := ← readDigest .executable dir "llvm.exe" }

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

/-- `concrete verify DIR SOURCE`: the published inventory, then each backend's kernel check. It
returns the refusal, if any; it writes each backend's verdict as it is reached. -/
def verify (dir source : FilePath) (target : Backend.LCB.Target) (policy : Policy) :
    ExceptT Refusal IO (Option String) := do
  let project ← readProject source
  let entries ← toolIO s!"list {dir}" do
    return (← dir.readDir).toList.map (·.fileName)
  let backends := ["llvm", "lcb"].filter fun backend => entries.contains s!"{backend}.receipt"
  if backends.isEmpty then
    return some s!"{dir} holds no receipt"
  let expected := backends.flatMap backendNames ++ ["runtime-premises.txt"]
  unless expected.mergeSort == entries.mergeSort do
    return some s!"{dir} is not the published inventory of its receipts' backends"
  for name in expected do
    unless (← toolIO s!"inspect the published {name}" (dir / name).symlinkMetadata).type == .file do
      return some s!"the published {name} is not a regular file"
  let replay ← replayEnvironment
  let ctx : Context := ⟨target, project.pathText, Blob.of project.source.data.toList,
    project.manifestBytes.map (Blob.of ·.data.toList),
    Blob.of replay.compiler.bytes.data.toList, Blob.of replay.spec.bytes.data.toList, policy⟩
  let env ← toolIO "import the compiler's environment" importEnvironment
  for backend in backends do
    let verdict ← match backend with
      | "lcb" => do
        let p ← readLCB ctx dir
        verifyOne env backend (fun () => Refusal.lcb p) `Concrete.Native.VerifyCommand.verifiedLCB
          (mkApp (mkConst ``Verify.lcb) (lcbExpr p))
      | _ => do
        let p ← readLLVM ctx dir
        verifyOne env backend (fun () => Refusal.llvm p) `Concrete.Native.VerifyCommand.verifiedLLVM
          (mkApp (mkConst ``Verify.llvm) (llvmExpr p))
    match verdict with
    | .error refused => return some refused
    | .ok cost =>
      writeOutput "stdout" IO.getStdout
        (s!"verified {backend}: the kernel checked Concrete.Native.Verify.{backend} = true in " ++
          s!"{cost.milliseconds} ms, {cost.heartbeats} heartbeats (budget {kernelBudget})\n")
  return none

end Concrete.Native.VerifyCommand
