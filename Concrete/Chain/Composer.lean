import Concrete.Chain.NativeLinks
import Concrete.PremiseCatalog

/-!
# The chain composer

`compose` is the one composition of a registered Slice 0 chain. Its type takes the chain witness
of the run's route (`SlotChainProof`: each registry slot's exact contract at the bundle, in
pipeline order), one successful run of the bundle (`Premises.NativeRun`) and the route's entry
invariant at its input, and it concludes the chain's claim about that run (`Claim`):

* the backend's run conclusion (`RunPost`): source safety and behavioral refinement by the LCB
  output (`SourceToLCB`) on LCB; on LLVM, source safety and refinement by the exact module pair
  `concrete build` writes, under the trusted interpretation of its bytes (`SourceToLLVM`), where
  the witness is conditional on the printer premise;
* the native continuation: every registered gap of the backend at that run (`Gaps`) gives the
  backend's image conclusion (`ImagePost`), the source program's correspondence with the image
  of every build whose pinned handoff consumes the run's exact output under the backend's named
  premises. Every other link of the continuation is proved (`Concrete.Chain.NativeLinks`) and
  reported with its endpoints (`provedLinks`); a gap stands only where no proof exists, and the
  composer's proof consumes each one. No gap remains on either backend: the links after the run
  conclusion follow from the named premises (`lcb_outputImage`, `lcb_sourceImage`,
  `llvm_sourceImage`), so `Gaps` is `True`.

A registered root is `compose` applied to its registered spine, projected to the run conclusion,
and nothing else (the theorem-chain gate checks the root's arm has exactly that shape). The
registration supplies neither a composition nor a continuation: the composition is this theorem,
and the continuation is `Gaps`, the conjunction of the backend's registered gap statements, with
its report inventory `continuation`. A dropped, replaced or weakened gap changes this module's
types, which the gate checks against its own contracts, not a registration's input.
-/

namespace Concrete.Chain

open Concrete.Contracts ConcreteSpec.Transition Concrete.Interfaces Concrete.ImageTheorem
open ConcreteSpec.Core ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open Concrete.Premises (Bundle nativeProfile NativeRun)

/-! ## The continuation inventory -/

/-- The artifact endpoints of the native continuation of one registered run on `backend`: the
input the run reads, its registered output, the exact module pair `concrete build` writes for an
LLVM output (a point only the LLVM backend has), the ordered link inputs of a pinned build, and
the image it links. -/
inductive NativePoint : BackendKind → Type where
  | source {backend : BackendKind} : NativePoint backend
  | output {backend : BackendKind} : NativePoint backend
  | modules : NativePoint .llvm
  | linkInputs {backend : BackendKind} : NativePoint backend
  | image {backend : BackendKind} : NativePoint backend
  deriving DecidableEq

/-- The name of a point, for reports. -/
def NativePoint.name {backend : BackendKind} : NativePoint backend → String
  | .source => "source"
  | .output => "output"
  | .modules => "modules"
  | .linkInputs => "link inputs"
  | .image => "image"

/-- A registered gap of the continuation on `backend`: its endpoints, its issue and its fixed
statement (`Premises.NativeLinkStatement backend`), a proposition about one run. -/
structure Gap (backend : BackendKind) where
  source : NativePoint backend
  target : NativePoint backend
  issue : String
  statement : Lean.Name
  deriving DecidableEq

/-- The registered gaps of each backend's continuation, in the order `Gaps` conjoins them: none,
every link is proved. -/
def continuation : (backend : BackendKind) → List (Gap backend)
  | .lcb => []
  | .llvm => []

/-- Every registered gap of `backend` at one run, conjoined in `continuation`'s order. -/
def Gaps : (backend : BackendKind) → (bundle : Bundle) → (route : Route) →
    (profile : ImageTheorem.Profile) → NativeRun backend bundle route profile → Prop
  | .lcb, _, _, _, _ => True
  | .llvm, _, _, _, _ => True

/-- A proved link of the continuation on `backend`: its endpoints, what it composes besides the
named premises (the run conclusion or a gap, as prose that names no premise), and its theorems (in
`Concrete.Chain`, used by the composer's proof). -/
structure ProvedLink (backend : BackendKind) where
  source : NativePoint backend
  target : NativePoint backend
  composes : Premises.Prose
  proofs : List Lean.Name
  deriving DecidableEq

/-- The proved links of each backend's continuation, for reports. On LCB: the ordered link inputs
refine the output, the image's process refines the link inputs, the two compose into the
output-to-image link, and the run conclusion with that link composes into the source program's
correspondence with the image. On LLVM: the module pair refines the source program (the module
endpoint, the run conclusion itself), the ordered link inputs refine the module pair, the image's
process refines the link inputs, and the run conclusion with the module semantics composes into
the source program's correspondence with the image (the native endpoint). -/
def provedLinks : (backend : BackendKind) → List (ProvedLink backend)
  | .lcb =>
    [⟨.output, .linkInputs, [], [``lcb_output_linkInputs]⟩,
     ⟨.linkInputs, .image, [], [``linkInputs_image_launch, ``linkInputs_image_run]⟩,
     ⟨.output, .image, [], [``lcb_outputImage]⟩,
     ⟨.source, .image, [.text "run conclusion"], [``lcb_sourceImage]⟩]
  | .llvm =>
    [⟨.source, .modules, [], [``route_refines_llvm]⟩,
     ⟨.modules, .linkInputs, [], [``llvm_modules_linkInputs]⟩,
     ⟨.linkInputs, .image, [], [``linkInputs_image_launch, ``linkInputs_image_run]⟩,
     ⟨.source, .image, [.text "run conclusion"], [``llvm_sourceImage]⟩]

/-! ## The claim -/

/-- The run conclusion of a chain on `backend` about one run from `input` to `output` of `passes`
of either route: `SourceToLCB` on LCB, `SourceToLLVM` on LLVM. -/
def RunPost : (backend : BackendKind) → {profile : ImageTheorem.Profile} →
    Passes slice0 (nativeProfile backend profile) → Source →
    BackendOutput (nativeProfile backend profile) → Prop
  | .lcb, _, passes, input, output => SourceToLCB passes input output
  | .llvm, _, passes, input, output => SourceToLLVM passes input output

/-- The source program `passes` lexes and parses from `input`, with the exact lexer and parser
runs and their registered judgments, corresponds with the modeled process of `image`
(`Premises.SourceImageObservations`). -/
def SourceImage {Env : Type} {profile : ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    {iprofile : Interfaces.Profile} (passes : Passes slice0 iprofile) (input : Source)
    (image : ByteArray) : Prop :=
  SourceProgram passes input fun program =>
    Premises.SourceImageObservations n input.project program image

/-- The image conclusion of a chain on `backend` about one run from `input` to `output` of
`bundle`: every build whose pinned handoff consumes the exact output (on LLVM, its module pair)
and satisfies the backend's named premises at it yields an image the source program corresponds
with. On LLVM the printer premise enters through the chain's witness, not here. -/
def ImagePost : (backend : BackendKind) → (bundle : Bundle) → (profile : ImageTheorem.Profile) →
    Source → BackendOutput (nativeProfile backend profile) → Prop
  | .lcb, bundle, profile, input, output =>
    ∀ {Env : Type} {platform : TargetReference Env profile.target}
      (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
      (build : Premises.RegistryLCBBuild),
      Premises.RegistryLCBHandoffs profile tools resolve output build →
      Premises.RegistryLCBPremises n input.project output build →
      SourceImage n (bundle (nativeProfile .lcb profile)) input build.image
  | .llvm, bundle, profile, input, output =>
    ∀ {Env : Type} {platform : TargetReference Env profile.target}
      (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
      (build : Premises.RegistryLLVMBuild),
      Premises.RegistryLLVMHandoffs profile tools resolve output build →
      Premises.RegistryLLVMPremises n output build →
      SourceImage n (bundle (nativeProfile .llvm profile)) input build.image

/-- The claim of a chain about one run: the backend's run conclusion, and the native
continuation, every registered gap of the backend at that run giving its image conclusion. -/
def Claim (backend : BackendKind) (bundle : Bundle) (route : Route)
    (profile : ImageTheorem.Profile) (run : NativeRun backend bundle route profile) : Prop :=
  RunPost backend (bundle (nativeProfile backend profile)) run.input run.output ∧
    (Gaps backend bundle route profile run → ImagePost backend bundle profile run.input run.output)

/-! ## The composer -/

/-- **The chain composer.** A witness that every slot of the route meets its exact contract at
the bundle, in pipeline order, composes one successful run from a ready input into the chain's
claim: the witness realizes the run slot by slot (`SlotChainProof.realize`), the realized
handoffs compose into the run conclusion (`route_refines_lcb`; on LLVM `route_refines_llvm` at
`llvmBehaviors`, with the printer contract the emitter's slot proves), and the
image conclusion composes from it: on LCB with the proved output-to-image link
(`lcb_outputImage`, `lcb_sourceImage`); on LLVM with the module semantics, the
module-to-link-input and link-input-to-image links under the named premises
(`llvm_sourceImage`). -/
theorem compose {backend : BackendKind} {bundle : Bundle} {route : Route}
    {profile : ImageTheorem.Profile}
    (spine : SlotChainProof (bundle (nativeProfile backend profile)) (routeSlots route))
    (run : NativeRun backend bundle route profile)
    (ready : (Registry.pipeline (bundle (nativeProfile backend profile)) route).Ready run.input) :
    Claim backend bundle route profile run := by
  cases backend with
  | lcb =>
    have root := route_refines_lcb (spine.realize ready run.ran)
    refine ⟨root, fun _ => ?_⟩
    intro Env platform n tools resolve build handoffs premises
    obtain ⟨launch, maximal, progress⟩ := lcb_outputImage run n tools resolve build handoffs premises
    exact root.imp fun _ refines => lcb_sourceImage refines launch maximal progress
  | llvm =>
    have ⟨before, emit⟩ := spine.before_emit
    have root : SourceToLLVM _ run.input run.output :=
      route_refines_llvm before emit.1 (registeredPrints_of_sound emit) ready run.ran
    refine ⟨root, fun _ => ?_⟩
    intro Env platform n tools resolve build _handoffs premises
    exact root.imp fun _ refines => llvm_sourceImage refines premises

end Concrete.Chain
