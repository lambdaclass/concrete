import Concrete.Chain.Native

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
  premises.

A registered root is `compose` applied to its registered spine, projected to the run conclusion,
and nothing else (the theorem-chain gate checks the root's arm has exactly that shape). The
registration supplies neither a composition nor a continuation: the composition is this theorem,
and the continuation is `Gaps`, the conjunction of the backend's registered gap statements, with
its report inventory `continuation`. A dropped, replaced or weakened gap changes this module's
types, which the gate checks against its own contracts, not a registration's input.
-/

namespace Concrete.Chain

open Concrete.Contracts Concrete.Interfaces Concrete.ImageTheorem
open ConcreteSpec.Core ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open Concrete.Premises (Bundle nativeProfile NativeRun)

/-! ## The continuation inventory -/

/-- The artifact endpoints of the native continuation of one registered run on `backend`: the
input the run reads, its registered output, the exact module pair `concrete build` writes for an
LLVM output (a point only the LLVM backend has), and the image a pinned build links. -/
inductive NativePoint : BackendKind → Type where
  | source {backend : BackendKind} : NativePoint backend
  | output {backend : BackendKind} : NativePoint backend
  | modules : NativePoint .llvm
  | image {backend : BackendKind} : NativePoint backend
  deriving DecidableEq

/-- The name of a point, for reports. -/
def NativePoint.name {backend : BackendKind} : NativePoint backend → String
  | .source => "source"
  | .output => "output"
  | .modules => "modules"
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
LCB: ISS-0159's image obligation from the output to the image, and its bridge from the source to
the image. On LLVM: ISS-0156's source composition to the module pair, ISS-0157's module-to-image
tool handoff, and ISS-0159's image obligation from the source to the image. -/
def continuation : (backend : BackendKind) → List (Gap backend)
  | .lcb =>
    [⟨.output, .image, "ISS-0159", ``Premises.LCBImageGap⟩,
     ⟨.source, .image, "ISS-0159", ``Premises.LCBImageBridge⟩]
  | .llvm =>
    [⟨.source, .modules, "ISS-0156", ``Premises.LLVMSourceToModules⟩,
     ⟨.modules, .image, "ISS-0157", ``Premises.LLVMImageHandoffGap⟩,
     ⟨.source, .image, "ISS-0159", ``Premises.LLVMImageGap⟩]

/-- Every registered gap of `backend` at one run, conjoined in `continuation`'s order. -/
def Gaps : (backend : BackendKind) → (bundle : Bundle) → (route : Route) →
    (profile : ImageTheorem.Profile) → NativeRun backend bundle route profile → Prop
  | .lcb, bundle, route, profile, run =>
    Premises.LCBImageGap bundle route profile run ∧ Premises.LCBImageBridge bundle route profile run
  | .llvm, bundle, route, profile, run =>
    Premises.LLVMSourceToModules bundle route profile run ∧
      Premises.LLVMImageHandoffGap bundle route profile run ∧
      Premises.LLVMImageGap bundle route profile run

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
handoffs compose into the run conclusion (`checked_refines`, `unchecked_refines` on LCB), and,
on LCB, the run conclusion with the two ISS-0159 gaps at the run gives the image conclusion; on
LLVM the ISS-0159 gap states the image conclusion of the run itself. -/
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
    refine ⟨root, fun gaps => ?_⟩
    intro Env platform n tools resolve build handoffs premises
    obtain ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded, refines⟩ :=
      root
    obtain ⟨safe, maximal, progress⟩ := gaps.1 n tools resolve build handoffs premises
    exact ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded,
      gaps.2 n tools resolve build handoffs premises stream ast tree program lexed parsed shape
        decoded refines safe maximal progress⟩
  | llvm => exact ⟨realized, fun gaps => gaps.2.2⟩

end Concrete.Chain
