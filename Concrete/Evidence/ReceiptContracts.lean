import Concrete.Evidence.Replay
import Concrete.Native.Handoff
import Concrete.Native.Build
import Concrete.Slice0EndToEnd

/-!
# The contract of each receipt kind

What a valid receipt of each kind (`Concrete.Premises.ReceiptKind`) certifies, stated as one
proposition (`ReceiptKind.Contract`), and its proof (`ReceiptKind.contract`). Each contract is the
conjunction of the statements its validator and producer establish; each conjunct is the full
statement of one theorem, and the proof is the anonymous constructor of exactly those theorems.

* **A driver-attested receipt** (the image bound by the build's handoff, the receipt
  `concrete build` writes) is valid when the replay check accepts it. It certifies what that
  check gives (`Evidence.Replay.sound`, `soundLLVM`, `soundRefusal`); what the run the receipt
  records is (the chain roots, driver theorems and byte roots of `Driver.chains`, the registry
  the build's selection consults); the composed theorem's image step (`Premises.composed`); the
  handoffs and traced images an accepted trace of the native plan establishes
  (`Native.tracedLinks`, the registry the native build consults); and the publication of the
  build's files by one transaction (`Native.publicationIO_contract`, the contract of the
  `publicationIO` operations `concrete build` publishes through).
* **An image-validated receipt** is valid when it passes the validated checks
  (`Certificate.ValidatedReceiptChecks`, which the image checker's receipt is checked against).
  It certifies the source-to-image correspondence of the published executable
  (`Certificate.ValidatedReceiptChecks.sourceImageObservations`); a proved-stack claim also
  certifies the stack adequacy its replay establishes (`Certificate.ImageClaim.checkedStackAdequate`).

The premise catalog gate (`scripts/checks/compiler/premise_catalog.lean`) reads the theorems from
the proof of `ReceiptKind.contract`, checks that each theorem's type is its conjunct, pins the
image-validated contract against an independent restatement, checks that every theorem of the
registries the production path consults is a conjunct of the driver-attested contract, and derives
each premise's status on each kind from the conjuncts of the kind's contract.
-/

namespace Concrete.Evidence.Replay

open Concrete.Certificate Concrete.ImageTheorem

/-- The statement of `sound`: what an accepted LCB replay check gives. -/
def SoundStatement : Prop :=
  ∀ {registry : ClaimRegistry} {i : Inputs}, check registry i = true →
    ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
    ∃ sel, Driver.selectClaim registry i.key
        ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    Attested r ∧ r.certificate.profile.target = i.target ∧
    ∃ bir output, KernelBody (lcbPath i.target) output i.bodyAssemblyFile ∧
      ∀ (ctx : ReplayContext), IdentityOf ctx i.env →
      ∀ (build : Premises.RegistryLCBBuild) (exe : ByteArray), ReadsBuild i.toBuildInputs build exe →
      ∀ (tools : NativeTools) (format : NoteFormat),
        PreLinkToolsMatch ctx tools r.certificate output build →
        NotePlaced format r.certificate r.certificateDigest .lcb build.image exe r.note →
        RegistryReceiptChecks ctx tools format i.input i.manifest r sel bir output build exe

/-- The statement of `soundLLVM`: what an accepted LLVM replay check gives. -/
def SoundLLVMStatement : Prop :=
  ∀ {registry : ClaimRegistry} {i : LLVMInputs}, checkLLVM registry i = true →
    ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
    ∃ sel, Driver.selectClaim registry i.key
        ⟨Premises.RegistryLLVMProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    Attested r ∧ r.certificate.profile.target = i.target ∧
    NoteDigest r.certificate r.certificateDigest .llvm r.note ∧
    ∃ bir output,
      ∀ (ctx : ReplayContext), IdentityOf ctx i.env →
      ∀ (build : Premises.RegistryLLVMBuild) (exe : ByteArray), ReadsLLVMBuild i.toLLVMBuildInputs build exe →
        ReceiptEnvelope ctx exe r ∧ ReceiptGraphChecks r ∧
        (ToolPinsMatch ctx r.certificate →
          RegistryLLVMPreLinkChecks ctx i.input i.manifest r.certificate sel bir output build)

/-- The statement of `soundRefusal`: what an accepted refusal replay check gives. -/
def SoundRefusalStatement : Prop :=
  ∀ {i : RefusalInputs}, checkRefusal i = true →
    ∃ c, Records.refusalFile.readBounded Records.within i.file = some c ∧
      RegistryRefusalAt i.input c.stage c.refusal ∧
      (∃ work, (manifestSelection i.manifest).map (·.2.2.1) = some work ∧
        Driver.build i.backend i.target work i.input.stageSource = .error c.refusal) ∧
      ∃ d, refusalEvidence c = some d ∧ c.evidenceGraph = refusalGraph d ∧
      ∀ (ctx : ReplayContext), IdentityOf ctx i.env →
      ∀ (read : Digest .evidence → Prop → Prop), read d (RegistryRefusalAt i.input c.stage c.refusal) →
        RegistryRefusalChecks read ctx i.input i.manifest c

end Concrete.Evidence.Replay

namespace Concrete.Native

open System NativePolicy ImageTheorem Premises Interfaces

/-- The statement of `check_orderedJobs`: an accepted trace records the plan's jobs in order. -/
def CheckOrderedJobsStatement : Prop :=
  ∀ {plan : Plan} {trace : Trace}, check plan trace = .ok () →
    OrderedJobs plan.roots plan.steps trace.records

/-- The statement of `llvm_handoffs`: the LLVM handoff an accepted trace establishes. -/
def LLVMHandoffsStatement : Prop :=
  ∀ {p : Policy} {cwd : FilePath} {profile : ImageTheorem.Profile}
    {output : LLVMInput (RegistryLLVMProfile profile)} {plan : Plan} {trace : Trace},
    llvmPlan p cwd output = .ok plan → check plan trace = .ok () →
    RegistryLLVMHandoffs (plan.profile profile) trace.tools trace.resolve output trace.llvmBuild

/-- The statement of `lcb_handoffs`: the LCB handoff an accepted trace establishes. -/
def LCBHandoffsStatement : Prop :=
  ∀ {p : Policy} {cwd : FilePath} {profile : ImageTheorem.Profile}
    {output : LCBInput (RegistryLCBProfile profile)} {plan : Plan} {trace : Trace},
    lcbPlan p cwd output = .ok plan → check plan trace = .ok () →
    RegistryLCBHandoffs (plan.profile profile) trace.tools trace.resolve output trace.lcbBuild

/-- The statement of `lcb_runtimeLowered`: an accepted LCB trace's runtime assembly is the pinned
backend's lowering of the output's runtime input. -/
def LCBRuntimeLoweredStatement : Prop :=
  ∀ {p : Policy} {cwd : FilePath} {profile : ImageTheorem.Profile}
    {output : LCBInput (RegistryLCBProfile profile)} {plan : Plan} {trace : Trace},
    lcbPlan p cwd output = .ok plan → check plan trace = .ok () →
    lowerRuntime profile.target output.runtimeInput = .ok trace.lcbBuild.runtimeAssembly

/-- The statement of `lcb_tracedImage`: the traced LCB image. -/
def LCBTracedImageStatement : Prop :=
  ∀ {bundle : Bundle} {route : Route} {profile : ImageTheorem.Profile}
    (_ : Chain.SlotChainProof (bundle (nativeProfile .lcb profile)) (Chain.routeSlots route))
    (run : NativeRun .lcb bundle route profile),
    (Registry.pipeline (bundle (nativeProfile .lcb profile)) route).Ready run.input →
    ∀ {p : Policy} {cwd : FilePath} {plan : Plan} {trace : Trace},
    lcbPlan p cwd run.lcb = .ok plan → check plan trace = .ok () →
    ∀ {Env : Type} {platform : TargetReference Env profile.target}
      (n : NativeModels Env (plan.profile profile) platform),
    RegistryLCBPremises n run.input.project run.lcb trace.lcbBuild →
    Chain.SourceImage n (bundle (nativeProfile .lcb profile)) run.input trace.lcbBuild.image

/-- The statement of `llvm_tracedImage`: the traced LLVM image. -/
def LLVMTracedImageStatement : Prop :=
  ∀ {bundle : Bundle} {route : Route} {profile : ImageTheorem.Profile}
    (_ : Chain.SlotChainProof (bundle (nativeProfile .llvm profile)) (Chain.routeSlots route))
    (run : NativeRun .llvm bundle route profile),
    (Registry.pipeline (bundle (nativeProfile .llvm profile)) route).Ready run.input →
    LLVMSourceToModules bundle route profile run →
    P_registered_print (bundle (nativeProfile .llvm profile)) →
    ∀ {p : Policy} {cwd : FilePath} {plan : Plan} {trace : Trace},
    llvmPlan p cwd run.llvm = .ok plan → check plan trace = .ok () →
    ∀ {Env : Type} {platform : TargetReference Env profile.target}
      (n : NativeModels Env (plan.profile profile) platform),
    RegistryLLVMPremises n run.llvm trace.llvmBuild →
    Chain.SourceImage n (bundle (nativeProfile .llvm profile)) run.input trace.llvmBuild.image

open Publication in
/-- The statement of `publicationIO_contract`: the transaction `concrete build` publishes through
meets its postcondition under the Lean runtime's publication clause and the exclusivity of the
resolved destination. -/
def PublicationContractStatement : Prop :=
  ∀ {World : Type} {execute : {α : Type} → BaseIO α → StateM World α}
    {view : World → Filesystem} {changed : Nat → FilePath → Prop} {time : World → Nat}
    {created : World → Acquisition}
    {p : Policy} {selection : Driver.Selection} {original destination : FilePath}
    (occupied invalid : Refusal) (before resolved : World),
    LeanRuntimePublication execute view changed time created p selection
      original destination occupied invalid before resolved →
    (execute (publicationResult (resolveDestination original).run)).run before = (.ok destination, resolved) →
    (executionWindow ((publicationIO p selection).interpret execute)
      changed time created occupied invalid destination before resolved).Exclusive destination →
    let (result, after) :=
      (transaction ((publicationIO p selection).interpret execute) occupied invalid destination).run resolved
    TransactionPost destination (view before) result (view after)

end Concrete.Native

namespace Concrete.Certificate

open ImageTheorem

/-- The statement of `ValidatedReceiptChecks.sourceImageObservations`: a receipt that passes the
validated checks with an image-validated binding gives the source-to-image correspondence of the
published executable. -/
def ImageValidatedStatement : Prop :=
  ∀ {slice : ConcreteSpec.StageInterface.Slice}
    {route : Interfaces.Route} {ctx : ReplayContext} {references : NativeReferenceRegistry}
    {tools : NativeTools} {format : NoteFormat} {input : Stages.Input} {manifest : Option ByteArray}
    {r : Receipt}
    {sel : ClaimSelection ⟨slice, .lcb, route⟩ ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile)}
    {output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile)}
    {build : Premises.RegistryLCBBuild} {exe : ByteArray} {claim : ImageClaim}
    {d : Concrete.Evidence.Digest .evidence},
    ValidatedReceiptChecks ctx references tools format input manifest r sel bir output build exe →
    r.binding = .imageValidated claim d →
    ∃ program, SourceProgram input program ∧ ∃ reg, references r.certificate.profile.target = some reg ∧
      ∀ views : NativeModels reg.Env r.certificate.profile reg.reference,
        Premises.SourceImageObservations (reg.policy.models views) input.project program exe

/-- The statement of `ImageClaim.checkedStackAdequate`: checked evidence of a proved-stack claim
gives the image's stack adequacy. -/
def ProvedStackStatement : Prop :=
  ∀ {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} {n : NativeModels Env profile reference}
    {project : ConcreteSpec.Core.SourcePathSpan.Project} {program : ConcreteSpec.Surface0.Program}
    {exe : ByteArray} {read : Concrete.Evidence.Digest .evidence → Prop → Prop}
    {digest : Concrete.Evidence.Digest .evidence},
    Checked read digest (ImageClaim.provedStack.proposition n project program exe) →
    ImageStackAdequate n exe

end Concrete.Certificate

namespace Concrete.Premises

/-- **What a valid driver-attested receipt certifies**: what the replay checks give, the registered
chains' roots, driver theorems and byte roots, the composed theorem's image step, the traced links
of both backends, and the publication transaction's contract. -/
def DriverAttestedContract : Prop :=
  Evidence.Replay.SoundStatement ∧ Evidence.Replay.SoundLLVMStatement ∧
  Evidence.Replay.SoundRefusalStatement ∧
  Slice0SourceToLCB ∧ Slice0DriverRefines ∧ Slice0BytesToLCB ∧
  RegistryLLVMRealizes ∧ Slice0DriverLLVMRealizes ∧ Slice0BytesLLVMRealizes ∧
  Slice0LCBImage ∧
  Native.CheckOrderedJobsStatement ∧ Native.LCBRuntimeLoweredStatement ∧ Native.LCBHandoffsStatement ∧
  Native.LCBTracedImageStatement ∧ Native.LLVMHandoffsStatement ∧ Native.LLVMTracedImageStatement ∧
  Native.PublicationContractStatement

/-- **What a valid conditional-stack image-validated receipt certifies**: the source-to-image
correspondence its validated checks give. -/
def ConditionalStackContract : Prop := Certificate.ImageValidatedStatement

/-- **What a valid proved-stack image-validated receipt certifies**: the source-to-image
correspondence and the stack adequacy its replay establishes. -/
def ProvedStackContract : Prop := Certificate.ImageValidatedStatement ∧ Certificate.ProvedStackStatement

/-- The contract of a receipt kind. -/
def ReceiptKind.Contract : ReceiptKind → Prop
  | .driverAttested => DriverAttestedContract
  | .conditionalStack => ConditionalStackContract
  | .provedStack => ProvedStackContract

/-- **Every receipt kind's contract holds**: the anonymous constructor of the theorems that
establish its conjuncts, in conjunct order. -/
theorem ReceiptKind.contract : (kind : ReceiptKind) → kind.Contract
  | .driverAttested =>
    ⟨Evidence.Replay.sound, Evidence.Replay.soundLLVM, Evidence.Replay.soundRefusal,
      Slice0EndToEnd.registered_refines, Driver.run_refines, Driver.bytes_refines,
      Slice0EndToEnd.registered_realizes_llvm, Driver.run_realizes_llvm, Driver.bytes_realizes_llvm,
      Slice0EndToEnd.registered_lcb_image,
      Native.check_orderedJobs, Native.lcb_runtimeLowered, Native.lcb_handoffs,
      Native.lcb_tracedImage, Native.llvm_handoffs, Native.llvm_tracedImage,
      Native.publicationIO_contract⟩
  | .conditionalStack => Certificate.ValidatedReceiptChecks.sourceImageObservations
  | .provedStack =>
    ⟨Certificate.ValidatedReceiptChecks.sourceImageObservations, Certificate.ImageClaim.checkedStackAdequate⟩

end Concrete.Premises
