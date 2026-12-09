import Concrete.Premises
import Concrete.Driver.Project
import Concrete.Driver.Registry
import Concrete.Backend.StackBound.Slice0Check

/-!
# The selection of one `concrete build` and `concrete facts`

`selectBuild` is the front of `concrete build`, shared by the development CLI (`Main.lean`) and the
installed CLI (`nix/PackageMain.lean`): it admits the source, resolves the root manifest once
(including `[policy] max-stack-bytes`), selects each requested backend's registered output through
the shared claim selection of build and replay (`Driver.selectClaim` over `Driver.cliClaims`), and
enforces the static stack budget (`MaxStackBytesAccepted@1`) before publication. The native
continuation of those outputs is the typed plan and runner (`Concrete.Native`).

`factsForSource` shares the same admission, manifest resolution, and backend selection to report
per-backend stack-bound facts and policy status for `concrete facts SOURCE.con`.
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

/-- The registered outputs one `concrete build` selects, at the target and the effective SSA work
and stack-budget limits of the project's manifest. An LCB output carries the body assembly
`EmitLCB.assemble` produces from it and its accepted `StackBudgetCertificate`
(`MaxStackBytesAccepted@1`), so assembly and stack-budget refusals precede publication. -/
structure Selection where
  version : ConcreteSpec.Project.LanguageRulesVersion
  target : LCB.Target
  ssaWork : Nat
  imageStackBytes : Nat
  llvm : Option (Interfaces.LLVMInput (productionProfile .llvm target ssaWork imageStackBytes))
  lcb : Option ((output : Interfaces.LCBInput (productionProfile .lcb target ssaWork imageStackBytes)) ×
    {body : String // EmitLCB.assemble output = .ok body})
  lcbStackBound : Option StackBound.StackBudgetCertificate
  input : Stages.Input
  manifest : Project.ManifestIdentity

/-- Admit `source` and select the requested backends' registered outputs (both when `backend` is
`none`). `target` runs only after the source phase, so a source refusal wins over installation and
target failures. On LCB, enforces `[policy] max-stack-bytes` (`MaxStackBytesAccepted@1`) before
returning a selection to publication. -/
def selectBuild (source : FilePath) (backend : Option Interfaces.BackendKind)
    (target : ExceptT Refusal IO LCB.Target) : ExceptT Refusal IO Selection := do
  let sourcePath ← liftExcept (Stages.Input.parsePath source.toString)
  unless source.extension == some "con" do
    throw (.usageError "expected a project-relative .con path")
  let path ← toolIO "resolve source path" (IO.FS.realPath source)
  let root ← toolIO "resolve project root" (IO.FS.realPath ".")
  unless path == root / source do
    throw (.usageError "source path must be canonical and project-relative")
  -- The root manifest is read and resolved once, before compilation (`Driver.Project.resolve`, the
  -- function certificate replay binds): it selects the language-rules version, the effective SSA
  -- work limit (`budgets.ssa-work-ticks`), and the stack budget (`[policy] max-stack-bytes`).
  let resolution ← liftExcept <|
    (← Driver.Project.checkInvocation (root / "Concrete.toml")).mapError Refusal.manifest
  let ssaWork := Driver.ssaWorkOf resolution.settings
  let imageStackBytes := Driver.imageStackBytesOf resolution.settings
  let bytes ← toolIO "read source" (IO.FS.readBinFile path)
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
  let lcbResult ← if backend == some .llvm then pure none else do
    let sel ← selectAt .lcb ⟨productionProfile .lcb target ssaWork imageStackBytes, rfl⟩
    let output : Interfaces.LCBInput (productionProfile .lcb target ssaWork imageStackBytes) ←
      liftExcept (sel.finish admitted)
    let body ← match h : EmitLCB.assemble output with
      | .ok body => pure (⟨body, h⟩ : {body : String // EmitLCB.assemble output = .ok body})
      | .error e => throw (LCB.assembleRefusal e)
    let stackCert ← liftExcept (StackBound.enforceLCBInputBudget output imageStackBytes)
    pure (some ((⟨output, body⟩ :
      (output : Interfaces.LCBInput (productionProfile .lcb target ssaWork imageStackBytes)) ×
        {body : String // EmitLCB.assemble output = .ok body}), stackCert))
  let lcb := lcbResult.map Prod.fst
  let lcbStackBound := lcbResult.map Prod.snd
  let llvm ← if backend == some .lcb then pure none else do
    let sel ← selectAt .llvm ⟨productionProfile .llvm target ssaWork imageStackBytes, rfl⟩
    some <$> liftExcept (sel.finish admitted)
  return ⟨resolution.version, target, ssaWork, imageStackBytes, llvm, lcb, lcbStackBound,
    input, resolution.identity⟩

/-! ## Per-program stack-bound facts (`concrete facts SOURCE.con`) -/

/-- Per-backend stack-bound fact reported by `concrete facts SOURCE.con`. -/
structure BackendStackFact where
  backend : Interfaces.BackendKind
  sourceKind : String
  status : String
  boundBytes : Option Nat
  budgetBytes : Nat
  accepted : Bool
  rule : ConcreteSpec.Core.RuleId
  detail : String
  openPremises : List String
  deriving DecidableEq, Repr

/-- Pure LCB stack-bound fact from a registered `LCBInput` handoff and configured budget. -/
def lcbStackFact {profile : Interfaces.Profile} (output : Interfaces.LCBInput profile)
    (budgetBytes : Nat) : BackendStackFact :=
  let analysis := StackBound.analyzeSlice0 StackBound.slice0EntryId output.body
  let check := StackBound.checkLCBInputBudget StackBound.slice0EntryId output budgetBytes
  let openPrems := ["P_image_stack", "P_lcb_native", "P_lcb_runtime_lowering",
    "P_assembler", "P_linker", "P_image_decode", "P_loader", "P_rt", "P_isa", "P_launch"]
  let srcKind := "lcb-planFrame (concrete_body pre-emission; final linked binary pending R-0754)"
  match analysis, check with
  | .ok report, .ok _ =>
    { backend := .lcb, sourceKind := srcKind, status := "conditional",
      boundBytes := some report.boundBytes, budgetBytes, accepted := true,
      rule := StackBound.stackPolicyRule,
      detail := "accepted against [policy] max-stack-bytes",
      openPremises := openPrems }
  | .ok report, .error _ =>
    { backend := .lcb, sourceKind := srcKind, status := "conditional",
      boundBytes := some report.boundBytes, budgetBytes, accepted := false,
      rule := StackBound.stackPolicyRule,
      detail := s!"exceeds [policy] max-stack-bytes = {budgetBytes} bytes",
      openPremises := openPrems }
  | .error err, _ =>
    { backend := .lcb, sourceKind := srcKind, status := "notEstablished",
      boundBytes := none, budgetBytes, accepted := false,
      rule := StackBound.stackPolicyRule,
      detail := StackBound.renderStackBoundError err,
      openPremises := ["P_image_stack"] }

/-- Pure LLVM stack-bound fact via `unavailableFrameSource "llvm"`: fails closed as
`notEstablished` until R-0754 connects the final-image decoder (never using BIR slots, R-0581). -/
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
    boundBytes := none
    budgetBytes
    accepted := false
    rule := StackBound.stackPolicyRule
    detail
    openPremises := ["P_image_stack", "P_print", "P_toolchain[llvm]",
      "P_linker", "P_image_decode", "P_loader", "P_rt", "P_isa", "P_launch"] }

/-- Structured `concrete facts SOURCE.con` stack-bound report. -/
structure StackFactsReport where
  source : String
  version : ConcreteSpec.Project.LanguageRulesVersion
  budgetBytes : Nat
  budgetFromManifest : Bool
  backends : List BackendStackFact
  deriving DecidableEq, Repr

def BackendStackFact.renderLines (f : BackendStackFact) : List String :=
  let backendName := match f.backend with | .lcb => "lcb" | .llvm => "llvm"
  let boundText := match f.boundBytes with
    | some b => s!"{b} bytes"
    | none => "unknown"
  let verdict := if f.accepted then "accepted" else "refused"
  [ s!"stack-bound.{backendName}.status: {f.status}"
  , s!"stack-bound.{backendName}.source: {f.sourceKind}"
  , s!"stack-bound.{backendName}.bound-bytes: {boundText}"
  , s!"stack-bound.{backendName}.budget-bytes: {f.budgetBytes}"
  , s!"stack-bound.{backendName}.policy: {verdict} [rule {f.rule.name}@{f.rule.rev}] ({f.detail})"
  , s!"stack-bound.{backendName}.open-premises: {", ".intercalate f.openPremises}" ]

def StackFactsReport.renderLines (r : StackFactsReport) : List String :=
  let budgetSource :=
    if r.budgetFromManifest then "Concrete.toml [policy] max-stack-bytes"
    else "default (8 MiB)"
  [ s!"facts-source: {r.source}"
  , s!"language-rules-version: {r.version.canonical}"
  , s!"policy.max-stack-bytes: {r.budgetBytes} ({budgetSource})" ] ++
  r.backends.flatMap BackendStackFact.renderLines

/-- Admit `source`, resolve `Concrete.toml`, and compute per-backend stack-bound facts without
publishing or aborting on an over-budget bound (the policy verdict is reported in the facts). -/
def factsForSource (source : FilePath) (backend : Option Interfaces.BackendKind)
    (target : ExceptT Refusal IO LCB.Target) : ExceptT Refusal IO StackFactsReport := do
  let sourcePath ← liftExcept (Stages.Input.parsePath source.toString)
  unless source.extension == some "con" do
    throw (.usageError "expected a project-relative .con path")
  let path ← toolIO "resolve source path" (IO.FS.realPath source)
  let root ← toolIO "resolve project root" (IO.FS.realPath ".")
  unless path == root / source do
    throw (.usageError "source path must be canonical and project-relative")
  let resolution ← liftExcept <|
    (← Driver.Project.checkInvocation (root / "Concrete.toml")).mapError Refusal.manifest
  let ssaWork := Driver.ssaWorkOf resolution.settings
  let imageStackBytes := Driver.imageStackBytesOf resolution.settings
  let bytes ← toolIO "read source" (IO.FS.readBinFile path)
  let input ← liftExcept (Stages.Input.ofPath sourcePath bytes)
  let keyOf (b : Interfaces.BackendKind) : InstanceKey :=
    ⟨ConcreteSpec.StageInterface.slice0, b, .checked⟩
  let selectAt (b : Interfaces.BackendKind) (p : ProfileFor b) :
      ExceptT Refusal IO (ClaimSelection (fun _ => Unit) (keyOf b) p) :=
    liftExcept (selectClaim cliClaims (keyOf b) p (cliClaim (keyOf b)))
  let first : Interfaces.BackendKind := if backend == some .llvm then .llvm else .lcb
  let front ← selectAt first (sourceProfile first)
  let admitted ← liftExcept (front.sourcePhase input.stageSource)
  let target ← target
  let lcbFacts ← if backend == some .llvm then pure [] else do
    let sel ← selectAt .lcb ⟨productionProfile .lcb target ssaWork imageStackBytes, rfl⟩
    let output : Interfaces.LCBInput (productionProfile .lcb target ssaWork imageStackBytes) ←
      liftExcept (sel.finish admitted)
    pure [lcbStackFact output imageStackBytes]
  let llvmFacts ← if backend == some .lcb then pure [] else do
    let sel ← selectAt .llvm ⟨productionProfile .llvm target ssaWork imageStackBytes, rfl⟩
    let _ ← liftExcept (sel.finish admitted)
    pure [llvmStackFact imageStackBytes]
  return {
    source := source.toString
    version := resolution.version
    budgetBytes := imageStackBytes
    budgetFromManifest := resolution.settings.maxStackBytes.isSome
    backends := lcbFacts ++ llvmFacts
  }

end Concrete.Driver
