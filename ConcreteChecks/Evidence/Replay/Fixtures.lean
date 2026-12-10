import Concrete.Evidence.Produce
import Concrete.Driver.Slice0Registration

/-!
# Kernel replay controls: the LCB fixtures (R-0743 step 7d.4)

The inputs and the produced publication the LCB replay controls share
(`ConcreteChecks.Evidence.Replay`, header): the CLI's registration, the answer program in a project
whose manifest pins the language-rules version, the replay environment's 32-byte fixtures, and the
producer's publication of the checked build on `aarch64-macos` (`Produce.lcbPublish`: the body that
build publishes and the receipt recorded for it, from one run).
-/

namespace ConcreteChecks.Evidence.Replay

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

/-- The CLI's registration of Slice 0, with an evidence reader that accepts nothing (replay of a
driver-attested receipt reads no evidence). -/
def registry : ClaimRegistry := slice0Claims ⟨fun _ _ => False⟩

/-- The LCB instance key of `route` for Slice 0. -/
def key (route : Interfaces.Route) : Driver.InstanceKey :=
  ⟨ConcreteSpec.StageInterface.slice0, .lcb, route⟩

/-- The claim the registration records for the LCB key of `route`. -/
def claimFor (route : Interfaces.Route) : Driver.ClaimId :=
  ((registry.claims (key route)).map (·.claim)).getD ⟨key route, .anonymous, 0, 0⟩

/-- The claim the registration records for the checked LCB key. -/
def claim : Driver.ClaimId := claimFor .checked

/-- The production LCB profile on `target`, with no tool pins (replay does not read them). -/
def profile (target : Backend.LCB.Target) : ImageTheorem.Profile :=
  ⟨target, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork, []⟩

/-- A fixture digest of the replay environment: 32 copies of `b`. -/
def fixture (d : DigestDomain) (b : UInt8) : Digest d := ⟨⟨(List.replicate 32 b).toArray⟩, rfl⟩

/-- The replay environment: fixture compiler and specification digests, no replay commands, one
execution-trust entry. -/
def env : Replay.Environment :=
  ⟨fixture .compiler 1, fixture .spec 2, [], ["fixture execution trust"]⟩

/-- The native digests: fixture object, link-input and executable digests. -/
def native : Replay.NativeDigests :=
  ⟨fixture .objectFile 3, fixture .objectFile 4, [fixture .linkInput 5, fixture .linkInput 6],
    fixture .executable 7⟩

/-- The project's root manifest: the language-rules pin alone, so the effective SSA work limit is the
compiler's default. -/
def manifest : ByteArray := "language-rules-version = \"0.1\"\n".toUTF8

/-- The registered run of `route` (checked unless given) on the answer program at the production
profile of `target`, through the sparse parse, handed to `f`. -/
def withRun {β : Type} (target : Backend.LCB.Target) (fallback : β)
    (f : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLCBProfile (profile target)) → β)
    (route : Interfaces.Route := .checked) : β :=
  match Driver.selectClaim registry (key route) ⟨Premises.RegistryLCBProfile (profile target), rfl⟩
      (claimFor route) with
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) route
        (Sanity.answerInput.stageSourceFor ConcreteSpec.StageInterface.slice0) with
    | some (.ok c) => f c
    | _ => fallback
  | .error _ => fallback

/-- The verifier's inputs with route `route`, target `target` and published body `body`. -/
def build (route : Interfaces.Route) (target : Backend.LCB.Target) (body : ByteArray) :
    Replay.BuildInputs :=
  ⟨ConcreteSpec.StageInterface.slice0, route, target, Sanity.answerInput, some manifest, body, .empty, env,
    native⟩

/-- The producer's publication of the build of `route` on `aarch64-macos`: the body it publishes and
the receipt recorded for the inputs with that body, from one run (`Produce.lcbPublish`). -/
def publicationFor (route : Interfaces.Route) : Option (ByteArray × Receipt) :=
  Produce.lcbPublish registry (claimFor route) (profile .aarch64Macos) [] (build route .aarch64Macos .empty)

set_option maxRecDepth 100000

/-- The kernel evaluates the producer on the checked run: it publishes. -/
theorem published : (publicationFor .checked).isSome = true := by decide +kernel

/-- The checked build's publication. -/
def publication : ByteArray × Receipt := (publicationFor .checked).get published

/-- The checked build's published body: the in-process assembly of the run's output. -/
def bodyFile : ByteArray := publication.1

/-- The produced receipt of the checked build. -/
def receipt : Receipt := publication.2

/-- Another published body: the kernel's assembly with one more byte. -/
def otherBody : ByteArray := bodyFile.push 0x0a

/-- The checked term on the file of receipt `r`, with the verifier's inputs `i`. -/
def replay (i : Replay.BuildInputs) (r : Receipt) : Bool :=
  Replay.check registry ⟨i, Records.receiptFile.encode r⟩

end ConcreteChecks.Evidence.Replay
