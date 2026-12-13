import Concrete.Chain.NativeLinks
import Concrete.PremiseCatalog

/-!
# The chain composer

`compose` is the one composition of a registered Slice 0 chain. Its type takes the chain witness
of the run's route (`SlotChainProof`: each registry slot's exact contract at the bundle, in
pipeline order), one successful run of the bundle (`Premises.NativeRun`) and the route's entry
invariant at its input, and it concludes the chain's claim about that run (`Claim`):

* the backend's run conclusion (`RunPost`): source safety and behavioral refinement by the LCB
  output (`SourceToLCB`) on LCB; the slot-by-slot realization of the route on LLVM, whose source
  composition is ISS-0156's gap;
* the native continuation: every registered gap of the backend at that run (`Gaps`) gives the
  backend's image conclusion (`ImagePost`), the source program's correspondence with the image
  of every build whose pinned handoff consumes the run's exact output under the backend's named
  premises. Every other link of the continuation is proved (`Concrete.Chain.NativeLinks`) and
  reported with its endpoints (`provedLinks`); a gap stands only where no proof exists, and the
  composer's proof consumes each one. On LCB no gap remains: the output-to-image link follows from
  the named premises (`lcb_outputImage`), so `Gaps .lcb` is `True`. On LLVM, ISS-0156's source
  composition to the module pair.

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

/-- The registered gaps of each backend's continuation, in the order `Gaps` conjoins them. On
LCB: none, every link is proved. On LLVM: ISS-0156's source composition to the module pair. -/
def continuation : (backend : BackendKind) → List (Gap backend)
  | .lcb => []
  | .llvm => [⟨.source, .modules, "ISS-0156", ``Premises.LLVMSourceToModules⟩]

/-- Every registered gap of `backend` at one run, conjoined in `continuation`'s order. -/
def Gaps : (backend : BackendKind) → (bundle : Bundle) → (route : Route) →
    (profile : ImageTheorem.Profile) → NativeRun backend bundle route profile → Prop
  | .lcb, _, _, _, _ => True
  | .llvm, bundle, route, profile, run => Premises.LLVMSourceToModules bundle route profile run

/-- A proved link of the continuation on `backend`: its endpoints, the links and named premises
it composes, and its theorems (in `Concrete.Chain`, used by the composer's proof). -/
structure ProvedLink (backend : BackendKind) where
  source : NativePoint backend
  target : NativePoint backend
  composes : List Premises.Prose.Part
  proofs : List Lean.Name
  deriving DecidableEq

/-- The proved links of each backend's continuation, for reports. On LCB: the ordered link inputs
refine the output, the image's process refines the link inputs, the two compose into the
output-to-image link, and the run conclusion with that link composes into the source program's
correspondence with the image. On LLVM: the ordered link inputs refine the module pair, the
image's process refines the link inputs, and ISS-0156's source composition with the module
semantics composes into the source program's correspondence with the image. -/
def provedLinks : (backend : BackendKind) → List (ProvedLink backend)
  | .lcb =>
    [⟨.output, .linkInputs, [.lcbNative, .lcbCompatibility, .runtimeLowering, .assembler, .linkInputs].map Premises.ref,
       [``lcb_output_linkInputs]⟩,
     ⟨.linkInputs, .image, [.linker, .decoder, .loader, .runtime, .trapRendering].map Premises.ref,
       [``linkInputs_image_launch, ``linkInputs_image_run]⟩,
     ⟨.output, .image, [Premises.ref .osLiveness], [``lcb_outputImage]⟩,
     ⟨.source, .image, [.text "run conclusion"], [``lcb_sourceImage]⟩]
  | .llvm =>
    [⟨.modules, .linkInputs, [.llvmModuleWellFormed, .llvmObject, .linkInputs].map Premises.ref,
       [``llvm_modules_linkInputs]⟩,
     ⟨.linkInputs, .image, [.linker, .decoder, .loader, .runtime, .trapRendering].map Premises.ref,
       [``linkInputs_image_launch, ``linkInputs_image_run]⟩,
     ⟨.source, .image, [.text "ISS-0156", Premises.ref .llvmModuleSemantics, Premises.ref .osLiveness],
       [``llvm_sourceImage]⟩]

/-! ## The claim -/

/-- The run conclusion of a chain on `backend` about one run from `input` to `output` of `passes`
at `route`: `SourceToLCB` on LCB; on LLVM, the route's slot-by-slot realization. -/
def RunPost : (backend : BackendKind) → (route : Route) → {profile : ImageTheorem.Profile} →
    Passes slice0 (nativeProfile backend profile) → Source →
    BackendOutput (nativeProfile backend profile) → Prop
  | .lcb, _, _, passes, input, output => SourceToLCB passes input output
  | .llvm, route, _, passes, input, output =>
    (routeSlots route).Realizes (registry passes) input output

/-- The source program `passes` lexes and parses from `input`, with the exact lexer and parser
runs and their registered judgments, corresponds with the modeled process of `image`
(`Premises.SourceImageObservations`). -/
def SourceImage {Env : Type} {profile : ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    {iprofile : Interfaces.Profile} (passes : Passes slice0 iprofile) (input : Source)
    (image : ByteArray) : Prop :=
  ∃ stream ast tree program,
    (registry passes).lexer.run input = .ok stream ∧
    Lexes input stream ∧
    (registry passes).parser.run stream = .ok ast ∧
    ParsesWith (sliceParser slice0) stream.parserView ast ∧
    cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
    Concrete.Elab.surfaceProgram tree = some program ∧
    Premises.SourceImageObservations n input.project program image

/-- The image conclusion of a chain on `backend` about one run from `input` to `output` of
`bundle`: every build whose pinned handoff consumes the exact output (on LLVM, its module pair)
and satisfies the backend's named premises at it yields an image the source program corresponds
with; on LLVM, under the exact printer premise of the bundle. -/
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
    Premises.P_registered_print (bundle (nativeProfile .llvm profile)) →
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
  RunPost backend route (bundle (nativeProfile backend profile)) run.input run.output ∧
    (Gaps backend bundle route profile run → ImagePost backend bundle profile run.input run.output)

/-! ## The composer -/

/-- **The chain composer.** A witness that every slot of the route meets its exact contract at
the bundle, in pipeline order, composes one successful run from a ready input into the chain's
claim: the witness realizes the run slot by slot (`SlotChainProof.realize`), the realized
handoffs compose into the run conclusion (`checked_refines`, `unchecked_refines` on LCB), and the
image conclusion composes from the gaps at the run: on LCB, which has none, the run conclusion
with the proved output-to-image link (`lcb_outputImage`, `lcb_sourceImage`); on LLVM, ISS-0156's source composition with the module
semantics, the module-to-link-input and link-input-to-image links under the named premises
(`llvm_sourceImage`). -/
theorem compose {backend : BackendKind} {bundle : Bundle} {route : Route}
    {profile : ImageTheorem.Profile}
    (spine : SlotChainProof (bundle (nativeProfile backend profile)) (routeSlots route))
    (run : NativeRun backend bundle route profile)
    (ready : (Registry.pipeline (bundle (nativeProfile backend profile)) route).Ready run.input) :
    Claim backend bundle route profile run := by
  have realized := spine.realize ready run.ran
  cases backend with
  | lcb =>
    have root : SourceToLCB (bundle (nativeProfile .lcb profile)) run.input run.output := by
      cases route with
      | checked => exact checked_refines realized
      | unchecked => exact unchecked_refines realized
    refine ⟨root, fun _ => ?_⟩
    intro Env platform n tools resolve build handoffs premises
    obtain ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded, refines⟩ :=
      root
    obtain ⟨launch, maximal, progress⟩ := lcb_outputImage run n tools resolve build handoffs premises
    exact ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded,
      lcb_sourceImage refines launch maximal progress⟩
  | llvm =>
    refine ⟨realized, fun gap print => ?_⟩
    intro Env platform n tools resolve build _handoffs premises
    obtain ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded, safe,
      behaviors⟩ := gap print
    exact ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded,
      llvm_sourceImage safe behaviors premises⟩

end Concrete.Chain
