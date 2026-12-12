import Concrete.Premises
import Concrete.Driver.Project
import Concrete.Driver.Registry
import Concrete.Backend.StackBound.Slice0Check

/-!
# The selection of one `concrete build` and per-backend stack facts

`selectBuild` is the front of `concrete build`, shared by the development CLI (`Main.lean`) and the
installed CLI (`nix/PackageMain.lean`): it admits the source, resolves the root manifest once
(including `[policy] max-stack-bytes` via `Driver.imageStackBytesOf`), and selects each requested
backend's registered output through the shared claim selection of build and replay
(`Driver.selectClaim` over `Driver.cliClaims`). The native continuation of those outputs is the
typed plan and runner (`Concrete.Native`).

**2026-12-09 interim Coordinator Ruling (under Amendment 2026-12-06):**
Until each backend's final linked binary is decoded in Lean (needs the ELF reader on
`wip/image-checker-m1`, R-0754):
* `selectBuild` does **not** accept or refuse any build on either LCB or LLVM based on LCB's
  internal `planFrame` body-frame bytes;
* `productionProfile`'s `maxImageStackBytes` stays fixed at the 8 MiB OS-provisioning allowance
  (`Driver.productionImageStackBytes`), never instantiated with the user's `[policy]
  max-stack-bytes` budget (`Selection.policyMaxStackBytes` is kept separate from `P_image_stack`);
* `lcbStackFact` and `llvmStackFact` both report the whole-image `[policy] max-stack-bytes` budget
  as `notEstablished` (with `imageBoundBytes := none` and `accepted := false`), while `lcbStackFact`
  records `internalBodyFrameBytes` separately as an internal `concrete_body` body-frame fact
  excluding return address, saved frame pointer, `main`, `concrete_rt_write_all`, startup, and libc.
-/

open System

namespace Concrete.Driver

open Concrete.Backend

def toolIO {α : Type} (operation : String) (action : IO α) : ExceptT Refusal IO α :=
  ExceptT.mk do
    try
      return .ok (← action)
    catch e =>
      return .error (.toolFailure s!"{operation}: {e}")

def writeOutput (name : String) (getStream : BaseIO IO.FS.Stream) (text : String) :
    ExceptT Refusal IO Unit :=
  toolIO s!"write {name}" do
    let stream ← getStream
    stream.putStr text
    stream.flush

/-- The registered outputs one `concrete build` selects, at the target and effective SSA work limit
of the project's manifest. `policyMaxStackBytes` carries the resolved `[policy] max-stack-bytes`
budget (`Driver.imageStackBytesOf`) separately from `productionProfile.maxImageStackBytes` (fixed
at the 8 MiB OS-provisioning allowance for `P_image_stack`). An LCB output carries the body
assembly `EmitLCB.assemble` produces from it, so assembly refusals precede publication.
`route` is the registered route the outputs were run on (`concrete build` selects `.checked`).
`manifestBytes` is the root manifest's exact bytes (`none` in single-file mode), the bytes the
selection resolved (`Driver.Project.resolve`) and the bytes a receipt binds
(`Concrete.Native.Receipt`). -/
structure Selection where
  route : Interfaces.Route
  version : ConcreteSpec.Project.LanguageRulesVersion
  target : LCB.Target
  ssaWork : Nat
  policyMaxStackBytes : Nat
  llvm : Option (Interfaces.LLVMInput (productionProfile .llvm target ssaWork))
  lcb : Option ((output : Interfaces.LCBInput (productionProfile .lcb target ssaWork)) ×
    {body : String // EmitLCB.assemble output = .ok body})
  input : Stages.Input
  manifest : Project.ManifestIdentity
  manifestBytes : Option ByteArray

/-- A source's project as `concrete build` reads it (`readProject`). -/
structure ReadProject where
  path : ConcreteSpec.Core.SourcePath
  pathText : String
  manifestBytes : Option ByteArray
  resolution : Project.Resolution
  source : ByteArray

/-- Read the project of a source as `concrete build` does: `source` must be a canonical
project-relative `.con` path of the working directory, the project root; the root manifest is read
once and resolved (`Driver.Project.resolve`), then the source is read. `concrete verify` reads a
project the same way. -/
def readProject (source : FilePath) : ExceptT Refusal IO ReadProject := do
  let sourcePath ← liftExcept (Stages.Input.parsePath source.toString)
  unless source.extension == some "con" do
    throw (.usageError "expected a project-relative .con path")
  let path ← toolIO "resolve source path" (IO.FS.realPath source)
  let root ← toolIO "resolve project root" (IO.FS.realPath ".")
  unless path == root / source do
    throw (.usageError "source path must be canonical and project-relative")
  -- The root manifest is read and resolved once, before compilation (`Driver.Project.resolve`, the
  -- function certificate replay binds): it selects the language-rules version, the effective SSA
  -- work limit (`budgets.ssa-work-ticks`), and the resolved policy budget (`[policy]
  -- max-stack-bytes`, kept separate from `productionProfile.maxImageStackBytes`).
  let manifestBytes ← liftExcept <|
    (← Driver.Project.readManifest (root / "Concrete.toml")).mapError Refusal.manifest
  let resolution ← liftExcept ((Driver.Project.resolve manifestBytes).mapError Refusal.manifest)
  let bytes ← toolIO "read source" (IO.FS.readBinFile path)
  return ⟨sourcePath, source.toString, manifestBytes, resolution, bytes⟩

/-- Admit `source` and select the requested backends' registered outputs (both when `backend` is
`none`). `target` runs only after the source phase, so a source refusal wins over installation and
target failures. Per the 2026-12-09 interim Coordinator Ruling, neither backend accepts or refuses
a build on the basis of LCB's internal `planFrame` body-frame number alone, and
`productionProfile.maxImageStackBytes` stays fixed at 8 MiB (`P_image_stack` is never instantiated
with `policyMaxStackBytes`). -/
def selectBuild (source : FilePath) (backend : Option Interfaces.BackendKind)
    (target : ExceptT Refusal IO LCB.Target) : ExceptT Refusal IO Selection := do
  let ⟨sourcePath, _, manifestBytes, resolution, bytes⟩ ← readProject source
  let ssaWork := Driver.ssaWorkOf resolution.settings
  let policyMaxStackBytes := Driver.imageStackBytesOf resolution.settings
  let input ← liftExcept (Stages.Input.ofPath sourcePath bytes)
  -- Each backend's checked instance and claim are selected by the shared selection of build and
  -- replay (`Driver.selectClaim` over `Driver.cliClaims`), at the key and a full profile of its
  -- backend. The source phase of the first backend built runs first, at that backend's source
  -- profile; each backend's target phase runs at its selection at the full profile the target
  -- selects. `Driver.cliClaims_build` shows that, for either backend and whichever backend's
  -- selection ran the source phase, the two phases are `Driver.build`
  -- (`Driver.ClaimSelection.shared_phases_eq_run`).
  let keyOf (b : Interfaces.BackendKind) : InstanceKey :=
    ⟨ConcreteSpec.StageInterface.slice0, b, .checked⟩
  let selectAt (b : Interfaces.BackendKind) (p : ProfileFor b) :
      ExceptT Refusal IO (ClaimSelection (fun _ => Unit) (keyOf b) p) :=
    liftExcept (selectClaim cliClaims (keyOf b) p (cliClaim (keyOf b)))
  let first : Interfaces.BackendKind := if backend == some .llvm then .llvm else .lcb
  let front ← selectAt first (sourceProfile first)
  let admitted ← liftExcept (front.sourcePhase input.stageSource)
  let target ← target
  let lcb ← if backend == some .llvm then pure none else do
    let sel ← selectAt .lcb ⟨productionProfile .lcb target ssaWork, rfl⟩
    let output : Interfaces.LCBInput (productionProfile .lcb target ssaWork) ←
      liftExcept (sel.finish admitted)
    let body ← match h : EmitLCB.assemble output with
      | .ok body => pure (⟨body, h⟩ : {body : String // EmitLCB.assemble output = .ok body})
      | .error e => throw (LCB.assembleRefusal e)
    pure (some (⟨output, body⟩ :
      (output : Interfaces.LCBInput (productionProfile .lcb target ssaWork)) ×
        {body : String // EmitLCB.assemble output = .ok body}))
  let llvm ← if backend == some .lcb then pure none else do
    let sel ← selectAt .llvm ⟨productionProfile .llvm target ssaWork, rfl⟩
    some <$> liftExcept (sel.finish admitted)
  return ⟨.checked, resolution.version, target, ssaWork, policyMaxStackBytes, llvm, lcb,
    input, resolution.identity, manifestBytes⟩

/-! ## Per-backend stack-bound facts (2026-12-09 interim ruling: `notEstablished` on both backends) -/

/-- Structured per-backend stack-bound fact. Under the 2026-12-09 interim Coordinator Ruling
(pending final linked binary decoding in R-0754), `status` and `policyStatus` are
`"notEstablished"`, `imageBoundBytes` is `none`, and `accepted` is `false` on **both** LCB and
LLVM. On LCB, `internalBodyFrameBytes` separately records LCB's pre-emission `planFrame` body
frame size (excluding return address, saved frame pointer, `main`, `concrete_rt_write_all`,
startup, and libc), never compared against `budgetBytes`.

Staging for the image-level round: `lcbStackFact` and `llvmStackFact` have no production caller
(not `selectBuild`, `Main` or `concrete facts`); only the controls in
`ConcreteChecks/StageInterfaces/Backend/StackBound/Policy.lean` use them. -/
structure BackendStackFact where
  backend : Interfaces.BackendKind
  sourceKind : String
  status : String
  imageBoundBytes : Option Nat
  internalBodyFrameBytes : Option Nat
  budgetBytes : Nat
  policyStatus : String
  accepted : Bool
  rule : ConcreteSpec.Core.RuleId
  detail : String
  openPremises : List String
  deriving DecidableEq, Repr

/-- Pure LCB stack-bound fact: the whole-image bound fails closed via
`unavailableFrameSource "lcb"` as `notEstablished` (`imageBoundBytes := none`, `accepted := false`)
for every `budgetBytes`. LCB's `planFrame` size is recorded separately as
`internalBodyFrameBytes` (excluding return address, saved frame pointer, `main`,
`concrete_rt_write_all`, startup, and libc) and is never compared against `budgetBytes`. -/
def lcbStackFact {profile : Interfaces.Profile} (output : Interfaces.LCBInput profile)
    (budgetBytes : Nat) : BackendStackFact :=
  let skeleton : StackBound.CallGraphSkeleton Unit :=
    { functions := [{ id := StackBound.slice0EntryId, payload := (), recursion := .forbidden, calls := [] }] }
  let bodyFrame := StackBound.lcbBodyFrameBytes output.body
  let detail := match StackBound.analyzeWithSource (StackBound.unavailableFrameSource "lcb")
      skeleton StackBound.slice0EntryId with
    | .error err =>
      s!"{StackBound.renderStackBoundError err}; final linked binary decoder pending R-0754 " ++
      s!"(internal LCB concrete_body body frame is {bodyFrame} bytes, excluding return address, " ++
      s!"saved frame pointer, main, concrete_rt_write_all, startup and libc; not compared against [policy] max-stack-bytes)"
    | .ok _ => "unexpected bound"
  { backend := .lcb
    sourceKind := "final-linked-binary (unavailable; pending R-0754)"
    status := "notEstablished"
    imageBoundBytes := none
    internalBodyFrameBytes := some bodyFrame
    budgetBytes
    policyStatus := "notEstablished"
    accepted := false
    rule := StackBound.stackPolicyRule
    detail
    openPremises := ["P_image_stack", "P_lcb_native", "P_lcb_runtime_lowering",
      "P_assembler", "P_linker", "P_image_decode", "P_loader", "P_rt", "P_isa", "P_launch"] }

/-- Pure LLVM stack-bound fact via `unavailableFrameSource "llvm"`: fails closed as
`notEstablished` (`imageBoundBytes := none`, `accepted := false`) until R-0754 connects the
final-image decoder (never substituting BIR slot counts, R-0581). -/
def llvmStackFact (budgetBytes : Nat) : BackendStackFact :=
  let skeleton : StackBound.CallGraphSkeleton Unit :=
    { functions := [{ id := StackBound.slice0EntryId, payload := (), recursion := .forbidden, calls := [] }] }
  let detail := match StackBound.analyzeWithSource (StackBound.unavailableFrameSource "llvm")
      skeleton StackBound.slice0EntryId with
    | .error err =>
      s!"{StackBound.renderStackBoundError err}; final linked binary decoder pending R-0754 (BIR slots not used, R-0581)"
    | .ok _ => "unexpected bound"
  { backend := .llvm
    sourceKind := "final-linked-binary (unavailable; pending R-0754)"
    status := "notEstablished"
    imageBoundBytes := none
    internalBodyFrameBytes := none
    budgetBytes
    policyStatus := "notEstablished"
    accepted := false
    rule := StackBound.stackPolicyRule
    detail
    openPremises := ["P_image_stack", "P_print", "P_toolchain[llvm]",
      "P_linker", "P_image_decode", "P_loader", "P_rt", "P_isa", "P_launch"] }

end Concrete.Driver
