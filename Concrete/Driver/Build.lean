import Concrete.Premises
import Concrete.Driver.Project
import Concrete.Driver.Registry

/-!
# The selection of one `concrete build`

`selectBuild` is the front of `concrete build`, shared by the development CLI (`Main.lean`) and the
installed CLI (`nix/PackageMain.lean`): it admits the source, resolves the root manifest once, and
selects each requested backend's registered output through the shared claim selection of build and
replay (`Driver.selectClaim` over `Driver.cliClaims`). The native continuation of those outputs is
the typed plan and runner (`Concrete.Native`).
-/

open System

set_option autoImplicit false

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
limit of the project's manifest. An LCB output carries the body assembly `EmitLCB.assemble`
produces from it, so an assembly refusal precedes the LLVM selection as before the cutover. -/
structure Selection where
  version : ConcreteSpec.Project.LanguageRulesVersion
  target : LCB.Target
  ssaWork : Nat
  llvm : Option (Interfaces.LLVMInput (productionProfile .llvm target ssaWork))
  lcb : Option ((output : Interfaces.LCBInput (productionProfile .lcb target ssaWork)) ×
    {body : String // EmitLCB.assemble output = .ok body})
  input : Stages.Input
  manifest : Project.ManifestIdentity

/-- Admit `source` and select the requested backends' registered outputs (both when `backend` is
`none`). `target` runs only after the source phase, so a source refusal wins over installation and
target failures. -/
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
  -- function certificate replay binds): it selects the language-rules version, and its effective
  -- SSA work limit (`budgets.ssa-work-ticks` or the default) selects the profile of both backends.
  let resolution ← liftExcept <|
    (← Driver.Project.checkInvocation (root / "Concrete.toml")).mapError Refusal.manifest
  let ssaWork := Driver.ssaWorkOf resolution.settings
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
  let lcb ← if backend == some .llvm then pure none else do
    let sel ← selectAt .lcb ⟨productionProfile .lcb target ssaWork, rfl⟩
    let output : Interfaces.LCBInput (productionProfile .lcb target ssaWork) ←
      liftExcept (sel.finish admitted)
    match h : EmitLCB.assemble output with
    | .ok body => pure (some ⟨output, body, h⟩)
    | .error e => throw (LCB.assembleRefusal e)
  let llvm ← if backend == some .lcb then pure none else do
    let sel ← selectAt .llvm ⟨productionProfile .llvm target ssaWork, rfl⟩
    some <$> liftExcept (sel.finish admitted)
  return ⟨resolution.version, target, ssaWork, llvm, lcb, input, resolution.identity⟩

end Concrete.Driver
