import Concrete.Premises
import Concrete.Driver.Project
import Concrete.Driver.Registry
import Concrete.Driver.SourceLimits
import Concrete.Driver.Bytes
import Concrete.Driver.StackPolicy

/-!
# The selection of one `concrete build`

`selectBuild` is the front of `concrete build`, shared by the development CLI (`Main.lean`) and the
installed CLI (`nix/PackageMain.lean`): it admits the source, resolves the root manifest once, and
selects each requested backend's registered output through the shared claim selection of build and
replay (`Driver.selectClaim` over `Driver.cliClaims`). The native continuation of those outputs is the
typed plan and runner (`Concrete.Native`).

**The stack policy.** A manifest that sets `[policy] max-stack-bytes` bounds each published image's
stack demand (`Concrete.Driver.StackPolicy`, header, with the records it follows). On a target with a
final-image checker the comparison needs the linked image, so it is made after the link and before
publication (`Native.publicationIO`). On a target without one no image has a bound, so `selectBuild`
refuses the build (`targetStackRefusal`), after the source and target phases and before any native
job. `productionProfile`'s `maxImageStackBytes` stays the 8 MiB OS-provisioning allowance, and the
policy budget is kept apart from it (`Selection.policyMaxStackBytes`; ruling of 2026-12-09, item 4).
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

/-- Admit `source` and select the requested backends' registered outputs (both when `backend` is
`none`). `target` runs only after the source phase, so a source refusal wins over installation and
target failures. `onLoad` is told the loaded input once, after loading and before the source limits
and the source phase, so a CLI can render every later refusal against the source it read
(`Refusal.renderIn`), and `onManifest` the manifest's bytes when they are read, for a manifest
refusal; neither returns anything the selection uses. `concrete verify` selects a source
through this function, so it loads the project as `concrete build` does. A manifest that sets
`[policy] max-stack-bytes` is refused after both phases when the target has no final-image checker
(`targetStackRefusal`); on a target with one the linked image is compared with it
(`imageStackRefusal`, in `Native.publicationIO`). -/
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
  if let some refusal := targetStackRefusal loaded.manifest target first then throw refusal
  return ⟨.checked, loaded, target, llvm, lcb⟩

end Concrete.Driver
