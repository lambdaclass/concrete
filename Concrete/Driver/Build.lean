import Concrete.Premises
import Concrete.Driver.Project
import Concrete.Driver.Registry
import Concrete.Driver.SourceLimits
import Concrete.Backend.StackBound.Slice0Check

/-!
# The selection of one `concrete build` and per-backend stack facts

`selectBuild` is the front of `concrete build`, shared by the development CLI (`Main.lean`) and the
installed CLI (`nix/PackageMain.lean`): it admits the source, resolves the root manifest once
(including `[policy] max-stack-bytes` via `Driver.imageStackBytesOf`), and selects each requested
backend's registered output through the shared claim selection of build and replay
(`Driver.selectClaim` over `Driver.cliClaims`). The native continuation of those outputs is the
typed plan and runner (`Concrete.Native`).

**2026-12-11 interim fail-closed Coordinator Ruling (under Amendment 2026-12-06, item 3):** until
the final-image stack bound is computed (R-0754), the bound is unknown on both backends, and an
unknown bound is a policy refusal (exit 1). `selectBuild` therefore refuses a build whose manifest
sets `[policy] max-stack-bytes` (`stackPolicyRefusal`), after the source and target phases and
before any native job; a manifest without the key builds, and `concrete facts` reports the default
budget as `notEstablished`. Full enforcement lands with the image decoder.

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
assembly `EmitLCB.assemble` produces from it, so assembly refusals precede publication. -/
structure Selection where
  version : ConcreteSpec.Project.LanguageRulesVersion
  target : LCB.Target
  ssaWork : Nat
  policyMaxStackBytes : Nat
  llvm : Option (Interfaces.LLVMInput (productionProfile .llvm target ssaWork))
  lcb : Option ((output : Interfaces.LCBInput (productionProfile .lcb target ssaWork)) ×
    {body : String // EmitLCB.assemble output = .ok body})
  input : Stages.Input
  manifest : Project.ManifestIdentity

/-- Why the stack policy cannot be checked yet: the reason `stackPolicyRefusal` reports. -/
def stackBoundPending : String :=
  "the final-image stack bound is not computed until the image decoder lands (R-0754)"

/-- The interim fail-closed stack policy (2026-12-11 coordinator ruling, amendment 2026-12-06 item
3): a manifest that sets `[policy] max-stack-bytes` asks for a bound no backend establishes yet, so
the build is refused as a policy refusal with the bound unknown (`measured = none`, exit 1). -/
def stackPolicyRefusal (settings : ConcreteSpec.Project.Manifest.Settings)
    (backend : Interfaces.BackendKind) : Option Refusal :=
  settings.maxStackBytes.map fun limit => .stackBudget backend.displayName none limit stackBoundPending

/-- Exactly a manifest that sets the key is refused; the refusal is the stack-policy refusal (exit
1) at the limit the manifest sets. -/
theorem stackPolicyRefusal_spec (settings : ConcreteSpec.Project.Manifest.Settings)
    (backend : Interfaces.BackendKind) :
    (stackPolicyRefusal settings backend = none ↔ settings.maxStackBytes = none) ∧
    ∀ refusal ∈ stackPolicyRefusal settings backend,
      refusal.exitCode = 1 ∧ refusal.code = "POLICY" ∧
      ∃ limit, settings.maxStackBytes = some limit ∧
        refusal = .stackBudget backend.displayName none limit stackBoundPending := by
  unfold stackPolicyRefusal
  cases settings.maxStackBytes with
  | none => simp
  | some limit =>
    refine ⟨by simp, ?_⟩
    intro refusal member
    simp only [Option.map_some, Option.mem_def, Option.some.injEq] at member
    subst member
    exact ⟨rfl, rfl, limit, rfl, rfl⟩

/-- What `concrete build` reads before compiling: the root manifest, resolved once, and the source
text with its canonical project-relative path. -/
structure BuildSource where
  resolution : Driver.Project.Resolution
  input : Stages.Input

/-- Read the source `concrete build` compiles and the root manifest (`selectBuild`'s first step,
which every refusal of a later step can be rendered against: `Refusal.renderIn`). -/
def readBuildSource (source : FilePath) : ExceptT Refusal IO BuildSource := do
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
  let resolution ← liftExcept <|
    (← Driver.Project.checkInvocation (root / "Concrete.toml")).mapError Refusal.manifest
  let bytes ← toolIO "read source" (IO.FS.readBinFile path)
  let input ← liftExcept (Stages.Input.ofPath sourcePath bytes)
  return ⟨resolution, input⟩

/-- Admit the source `read` and select the requested backends' registered outputs (both when
`backend` is `none`). `target` runs only after the source phase, so a source refusal wins over
installation and target failures. A manifest that sets `[policy] max-stack-bytes` is refused after
both phases (`stackPolicyRefusal`, the 2026-12-11 interim fail-closed ruling). Per the 2026-12-09
interim Coordinator Ruling, neither backend accepts or refuses a build on the basis of LCB's
internal `planFrame` body-frame number alone, and `productionProfile.maxImageStackBytes` stays
fixed at 8 MiB (`P_image_stack` is never instantiated with `policyMaxStackBytes`). -/
def selectBuildFrom (read : BuildSource) (backend : Option Interfaces.BackendKind)
    (target : ExceptT Refusal IO LCB.Target) : ExceptT Refusal IO Selection := do
  let ⟨resolution, input⟩ := read
  let ssaWork := Driver.ssaWorkOf resolution.settings
  let policyMaxStackBytes := Driver.imageStackBytesOf resolution.settings
  -- Token count and delimiter nesting are resource limits checked before the parser runs, whose
  -- stack grows with both (`Driver.sourceLimitRefusal`, `Slice0Rules.WithinLimit@1`, exit 2).
  if let some refusal := sourceLimitRefusal input.stageSource then throw refusal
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
  -- Source and target refusals precede the stack policy, which precedes every native job.
  if let some refusal := stackPolicyRefusal resolution.settings first then throw refusal
  return ⟨resolution.version, target, ssaWork, policyMaxStackBytes, llvm, lcb,
    input, resolution.identity⟩

/-- `concrete build`'s selection: read the source and the manifest (`readBuildSource`), then admit
and select (`selectBuildFrom`). -/
def selectBuild (source : FilePath) (backend : Option Interfaces.BackendKind)
    (target : ExceptT Refusal IO LCB.Target) : ExceptT Refusal IO Selection := do
  selectBuildFrom (← readBuildSource source) backend target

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
