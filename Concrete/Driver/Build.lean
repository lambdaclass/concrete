import Concrete.Premises
import Concrete.Driver.Project
import Concrete.Driver.Registry
import Concrete.Driver.SourceLimits
import Concrete.Driver.Bytes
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

def writeOutput (name : String) (getStream : BaseIO IO.FS.Stream) (text : String) :
    ExceptT Refusal IO Unit :=
  toolIO s!"write {name}" do
    let stream ← getStream
    stream.putStr text
    stream.flush

/-- The registered outputs one `concrete build` selects for what it loaded, at the target and the
effective SSA work limit of the loaded manifest. An LCB output carries the body assembly
`EmitLCB.assemble` produces from it, so assembly refusals precede publication. `route` is the
registered route the outputs were run on (`concrete build` selects `.checked`).

`loaded` is the selection's one project: the input, the manifest's bytes, its identity, its
language-rules version, its SSA work limit and its policy budget are all read from it (the
definitions below), and `Loaded.resolved` ties the last four to those bytes. So the project a
receipt binds (`manifestBytes`, `Concrete.Native.Receipt`), the project a certificate names
(`manifest`) and the profile the outputs were run at (`ssaWork`) are one project's
(`Selection.identity`). -/
structure Selection where
  route : Interfaces.Route
  loaded : Loaded
  target : LCB.Target
  llvm : Option (Interfaces.LLVMInput (productionProfile .llvm target (ssaWorkOf loaded.resolution.settings)))
  lcb : Option ((output : Interfaces.LCBInput (productionProfile .lcb target (ssaWorkOf loaded.resolution.settings))) ×
    {body : String // EmitLCB.assemble output = .ok body})

namespace Selection

/-- The loaded input. -/
abbrev input (s : Selection) : Stages.Input := s.loaded.input
/-- The root manifest's exact bytes, `none` in single-file mode. -/
abbrev manifestBytes (s : Selection) : Option ByteArray := s.loaded.manifest
/-- The identity of those bytes (`Selection.identity`). -/
abbrev manifest (s : Selection) : Project.ManifestIdentity := s.loaded.resolution.identity
/-- The language-rules version those bytes select. -/
abbrev version (s : Selection) : ConcreteSpec.Project.LanguageRulesVersion := s.loaded.resolution.version
/-- The SSA work limit those bytes select. -/
abbrev ssaWork (s : Selection) : Nat := ssaWorkOf s.loaded.resolution.settings
/-- The `[policy] max-stack-bytes` budget those bytes select, kept separate from
`productionProfile.maxImageStackBytes` (fixed at the 8 MiB OS-provisioning allowance for
`P_image_stack`; interim ruling of 2026-12-09, item 4). -/
abbrev policyMaxStackBytes (s : Selection) : Nat := imageStackBytesOf s.loaded.resolution.settings

/-- **The project a selection names is the one whose bytes it holds.** -/
theorem identity (s : Selection) : Project.ManifestIdentity.of? s.manifestBytes = some s.manifest :=
  s.loaded.identity

end Selection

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

/-- Admit `source` and select the requested backends' registered outputs (both when `backend` is
`none`). `target` runs only after the source phase, so a source refusal wins over installation and
target failures. `onLoad` is told the loaded input once, after loading and before the source limits
and the source phase, so a CLI can render every later refusal against the source it read
(`Refusal.renderIn`), and `onManifest` the manifest's bytes when they are read, for a manifest
refusal; neither returns anything the selection uses. `concrete verify` selects a source
through this function, so it loads the project as `concrete build` does. A manifest that sets `[policy] max-stack-bytes` is refused after both phases
(`stackPolicyRefusal`, the 2026-12-11 interim fail-closed ruling). Per the 2026-12-09 interim
Coordinator Ruling, neither backend accepts or refuses a build on the basis of LCB's internal
`planFrame` body-frame number alone, and `productionProfile.maxImageStackBytes` stays fixed at
8 MiB (`P_image_stack` is never instantiated with `policyMaxStackBytes`). -/
def selectBuild (source : FilePath) (backend : Option Interfaces.BackendKind)
    (target : ExceptT Refusal IO LCB.Target) (onManifest : ByteArray → IO Unit)
    (onLoad : Stages.Input → IO Unit) :
    ExceptT Refusal IO Selection := do
  -- The loading is `BuildBytes.loadVia` with the CLI's reads, the one definition the byte roots
  -- load through (`BuildBytes.load`, `BuildBytes.loadCli_reads`): admission of the argument's
  -- bytes (path admission and the `.con` rule), the canonical-path check, the root manifest read
  -- and resolved once before compilation (`Driver.Project.resolve`, the function certificate
  -- replay binds: the language-rules version, the effective SSA work limit and the resolved
  -- `[policy] max-stack-bytes`, kept separate from `productionProfile.maxImageStackBytes`), then
  -- the source file's bytes as the project's only file.
  let loaded ← BuildBytes.loadVia source.toString.toUTF8 (BuildBytes.cliLocate source)
    (BuildBytes.cliReadManifest onManifest) BuildBytes.cliReadSource
  let input := loaded.input
  onLoad input
  let ssaWork := Driver.ssaWorkOf loaded.resolution.settings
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
  if let some refusal := stackPolicyRefusal loaded.resolution.settings first then throw refusal
  return ⟨.checked, loaded, target, llvm, lcb⟩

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
