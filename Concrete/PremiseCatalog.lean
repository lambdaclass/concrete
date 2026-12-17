/- The typed Slice 0 premise catalog shared by the image certificate and facts report. -/
namespace Concrete.ImageTheorem

inductive LoweringPath where
  | llvm
  | lcbVerified
  | lcbCompatibility
  deriving DecidableEq

inductive ExternalPremise where
  | llvmPrinter | llvmModuleWellFormed | llvmModuleSemantics | llvmObject | lcbNative | lcbCompatibility | runtimeLowering
  | assembler | linkInputs | linker | decoder | loader | runtime | trapRendering
  | imageStack | stackProvision | launch | osLiveness | stderrProgress | isa | processFidelity
  | buildOrchestration | digestBinding
  deriving DecidableEq, Repr

end Concrete.ImageTheorem

namespace Concrete.Premises

open ImageTheorem

inductive Trust where
  | implementation | toolchain | environment
  deriving Repr, DecidableEq

def Trust.name : Trust → String
  | .implementation => "implementation"
  | .toolchain => "toolchain"
  | .environment => "environment"

/-- The typed key of every premise the catalog states (`all`): an external image premise by its
`ExternalPremise`, or one of the catalog's other premises. A premise's id is printed only on lines
the gates compute from checked data; catalog prose (`Prose`) never names a premise. -/
inductive Key where
  | image (key : ExternalPremise)
  | isaAarch64
  | leanKernel
  | leanCompiler
  | leanRuntime
  | outputDirectoryExclusive
  | replayIdentity
  deriving DecidableEq, Repr

/-- A piece of the catalog's prose: free text, or a Lean declaration the text names. Prose has no
premise part: no prose names a premise or states a premise status, and both gates refuse prose that
does, or that names a declaration the environment lacks (`Prose.refusals`). -/
inductive Prose.Part where
  | text (text : String)
  | decl (name : Lean.Name)
  deriving DecidableEq, Repr

/-- Prose that renderers print: free text interleaved with the declarations it names. -/
abbrev Prose := List Prose.Part

instance : Coe String Prose.Part := ⟨.text⟩
instance : Coe String Prose := ⟨fun text => [.text text]⟩

inductive Location where
  | declaration (name : Lean.Name)
  | privateDeclaration (moduleName name : Lean.Name)
  | file (path : String)
  | external

def Location.render : Location → String
  | .declaration name => toString name
  | .privateDeclaration mod name => s!"{mod}.lean#{name}"
  | .file path => path
  | .external => "external"

structure Premise where
  id : String
  trust : Trust
  locations : List Location
  statement : Prose
  stageProposition : Option Lean.Name := none

/-- How the premise enters the dependency inventory of an image-validated receipt.
A direct final-image proof can bypass an intermediate contract. A discharge
names the premise's Lean proposition and the theorem that derives it from the
checked replay. Residual entries stay open. -/
inductive ImagePremiseUse where
  | notNeededForCheckedImage
  | dischargedByStackProof (proposition theoremName : Lean.Name)
  | residual
  deriving DecidableEq

/-- The theorem and receipt share this exhaustive catalog of external image obligations. -/
structure ImagePremise where
  name : String
  paths : List LoweringPath
  use : ImagePremiseUse
  premise : Premise

def image : ExternalPremise → ImagePremise
  | .llvmPrinter => ⟨"LLVM printer", [.llvm], .notNeededForCheckedImage,
    ⟨"P_print", .implementation,
    [.declaration `Concrete.Interfaces.P_print,
      .declaration `Concrete.Premises.P_registered_print,
      .declaration `Concrete.Premises.registered_print_iff_emit],
    "for ProgramSafe BIR, the opaque llvmBehaviors on LLVMInput.packageBytes (both modules with profile target headers) match terminating observations and divergent traces and exclude wrong behavior", some `Concrete.Premises.P_registered_print⟩⟩
  | .llvmModuleWellFormed => ⟨"LLVM module well-formedness", [.llvm], .notNeededForCheckedImage,
    ⟨"P_llvm_module_wf", .implementation,
    [.declaration `Concrete.Premises.RegistryLLVMWellFormed],
    ["the two LLVM modules concrete build writes for a registered output (LLVMInput.bytesAt) are well formed in the native LLVM model, the antecedent under which ", .decl `Concrete.Premises.RegistryLLVMPremises, " states that compiling them preserves behavior; the printer contract ", .decl `Concrete.Backend.ValidateEmit.LLVMPrintContract, " does not state it"], none⟩⟩
  | .llvmModuleSemantics => ⟨"LLVM module semantics", [.llvm], .notNeededForCheckedImage,
    ⟨"P_llvm_module_semantics", .implementation,
    [.declaration `Concrete.Premises.RegistryLLVMModuleBehaviors],
    "the native LLVM module model on the exact module pair behaves only as the opaque llvmBehaviors interprets LLVMInput.packageBytes: finite executions are safe, permitted and prefixes of interpreted behaviors, terminations and divergences are interpreted ones, and a stuck execution is the interpreted wrong behavior", none⟩⟩
  | .llvmObject => ⟨"LLVM object compilation", [.llvm], .notNeededForCheckedImage,
    ⟨"P_toolchain[llvm]", .toolchain,
    [.declaration `Concrete.Premises.RegistryLLVMPremises],
    "given that the native LLVM model holds both modules well formed, compiling both LLVM inputs preserves behavior in their ordered object pair", none⟩⟩
  | .lcbNative => ⟨"LCB verified native lowering", [.lcbVerified], .notNeededForCheckedImage,
    ⟨"P_lcb_native", .toolchain,
    [.declaration `Concrete.Premises.RegistryLCBPremises],
    "LCB native lowering including MIR-to-assembly preserves behavior", none⟩⟩
  | .lcbCompatibility => ⟨"LCB Linux compatibility lowering", [.lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_lcb_compatibility", .toolchain,
    [.declaration `Concrete.Premises.RegistryLCBPremises],
    "the Linux compatibility path preserves behavior", none⟩⟩
  | .runtimeLowering => ⟨"LCB runtime lowering", [.lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_lcb_runtime_lowering", .toolchain,
    [.declaration `Concrete.Premises.RegistryLCBPremises],
    "lowering the LCB runtime input to assembly preserves behavior", none⟩⟩
  | .assembler => ⟨"assembler", [.lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_assembler", .toolchain,
    [.declaration `Concrete.Premises.RegistryLCBPremises],
    "assembling the LCB body and runtime preserves behavior", none⟩⟩
  | .linkInputs => ⟨"driver-selected linker inputs", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_link_inputs", .toolchain,
    [.declaration `Concrete.Premises.RegistryLLVMPremises, .declaration `Concrete.Premises.RegistryLCBPremises],
    "the link inputs the driver selects preserve the behavior of the backend objects", none⟩⟩
  | .linker => ⟨"linker", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_linker", .toolchain,
    [.declaration `Concrete.ImageTheorem.ImagePremises.linker],
    "linking the driver-selected inputs into the exact image preserves behavior", none⟩⟩
  | .decoder => ⟨"exact image decoding", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_image_decode", .implementation,
    [.declaration `Concrete.ImageTheorem.ImagePremises.decoder,
      .declaration `Concrete.ImageTheorem.ImagePremises.decodedExecution,
      .declaration `Concrete.ImageTheorem.ImagePremises.decodedLiveness],
    "decoding the final image succeeds and the process follows the decoded execution with liveness", none⟩⟩
  -- `P_loader` is the modeled refinement from the `linked` view to the `loaded` view
  -- (`ImagePremises.loader`). Separately: the checked replay proves correctness over the
  -- reference's `platform.process` (`NativeModels.process`), not over `loaded`; the registered
  -- aarch64-linux reference (R-0754) supplies neither this refinement nor a correspondence between
  -- `platform.process` and real OS execution.
  -- Receipts keep `P_loader` open because it is classified `.residual` here and
  -- `ImageClaim.openPremises` keeps residual entries. The fidelity of `platform.process` (for
  -- aarch64-linux, its loading rule, initial state, system-call model and observation reading) to
  -- real OS execution is `P_process_fidelity` below, distinct from `P_isa` (the machine model).
  | .loader => ⟨"loader", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_loader", .environment,
    [.declaration `Concrete.ImageTheorem.ImagePremises.loader],
    "loading the exact image for an admitted launch with adequate stack preserves behavior", none⟩⟩
  | .runtime => ⟨"runtime", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_rt", .implementation,
    [.declaration `Concrete.ImageTheorem.ImagePremises.runtimeSafety, .declaration `Concrete.ImageTheorem.ImagePremises.runtime],
    "the runtime entry preserves behavior for finite prefixes and maximal runs", none⟩⟩
  | .trapRendering => ⟨"trap rendering", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_trap_site", .implementation,
    [.declaration `Concrete.ImageTheorem.ImagePremises.trapRenderingSafety, .declaration `Concrete.ImageTheorem.ImagePremises.trapRendering],
    "the runtime renders the specified trap and stderr observation", none⟩⟩
  | .imageStack => ⟨"image stack budget", [.llvm, .lcbVerified, .lcbCompatibility], .dischargedByStackProof
      `Concrete.ImageTheorem.ImageStackAdequate `Concrete.Certificate.ImageClaim.checkedStackAdequate,
    ⟨"P_image_stack", .environment,
    [.declaration `Concrete.ImageTheorem.ImageStackAdequate, .declaration `Concrete.ImageTheorem.LaunchReady,
      .declaration `Concrete.ImageTheorem.TargetReference.stackDemand],
    "the exact image's stack demand, which the target's checker determines from the image bytes (Concrete.ImageTheorem.TargetReference.stackDemand; for aarch64-linux the window of the certificate the final-image checker computes from the bytes, when it accepts that certificate), is within its target profile's byte bound and every admitted launch of the image provides it; readiness (LaunchReady, RunReady) asks each launch for that demand, and the proved-stack replay establishes the premise for all admitted launches", none⟩⟩
  | .stackProvision => ⟨"stack provisioning", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_stack_provision", .environment,
    [.declaration `Concrete.NativeImage.LinuxEntry.StackProvision,
      .declaration `Concrete.NativeImage.LinuxEntry.mappingLow],
    ["the stack mapping at an aarch64-linux image's first instruction (setup_arg_pages' stack_expand, clamped by RLIMIT_STACK, grown to the stack pointer's page by create_elf_tables) reaches the image's stack demand below the entry stack pointer; it depends on the stack rlimit and the sizes of the strings and the initial frame, which the image does not determine; ", .decl `Concrete.Certificate.ImageClaim.checkedStackAdequate, " concludes ", .decl `Concrete.ImageTheorem.ImageStackAdequate, " from a checked proved-stack claim, not ", .decl `Concrete.NativeImage.LinuxEntry.StackProvision], none⟩⟩
  | .launch => ⟨"launch admission", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_launch", .environment,
    [.declaration `Concrete.ImageTheorem.LaunchReady],
    "the OS admits the launch of the exact image", none⟩⟩
  | .osLiveness => ⟨"OS liveness", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_live", .environment,
    [.declaration `Concrete.ImageTheorem.RunReady, .declaration `Concrete.ImageTheorem.ImagePremises.liveness],
    "the OS schedules the launch and a safe nondiverging execution reaches an observation", none⟩⟩
  | .stderrProgress => ⟨"stderr and exit progress", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_stderr_exit", .environment,
    [.declaration `Concrete.ImageTheorem.RunReady, .declaration `Concrete.NativeImage.Arm64Run.StderrReady],
    "the stderrAndExitAvailable conjunct of Concrete.ImageTheorem.RunReady, the selected native models' predicate on the exact image and launch environment; separately, Concrete.NativeImage.Arm64Run.StderrReady, a page-size-indexed predicate on pairs of aarch64-linux machine states stated only in its documentation, restricts the executions that the aarch64-linux model's run controls stated with Runs, EveryReadyRun, ReadyPossible, ReadyStuck or ReadyVia in ConcreteChecks.NativeImage.RunControls quantify over or exhibit, not those of its controls stated with Possible or PossibleVia (the SIGPIPE and errno outcomes, over unrestricted steps); for the registered aarch64-linux process (Concrete.NativeImage.Arm64Process.process) the two coincide: under Concrete.ImageTheorem.aarch64LinuxPolicy, stderrAndExitAvailable holds of an environment whose stderr accepts writes, and every step of the process in such an environment satisfies Concrete.NativeImage.Arm64Run.StderrReady", none⟩⟩
  | .isa => ⟨"target ISA model", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_isa", .environment,
    [.declaration `Concrete.ImageTheorem.TargetReference.machine],
    "the selected machine model agrees with the target ISA and hardware", none⟩⟩
  | .processFidelity => ⟨"process model fidelity", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_process_fidelity", .environment,
    [.declaration `Concrete.ImageTheorem.TargetReference.process,
      .declaration `Concrete.NativeImage.Arm64Process.process],
    ["the registered process specification admits every behavior the operating system exhibits for the exact image and an admitted launch: for aarch64-linux (Concrete.NativeImage.Arm64Process.process), Linux loads the image's PT_LOAD rows and builds the initial stack as its loading rule and initial state say, its system calls behave as Concrete.NativeImage.Arm64Svc.SvcStep allows, and a parent reads the exit status and stderr as its observation reading says; it does not state the agreement of the machine model ", .decl `Concrete.ImageTheorem.TargetReference.machine, " with the hardware or the linked-to-loaded refinement (", .decl `Concrete.ImageTheorem.ImagePremises.loader, ")"], none⟩⟩
  | .buildOrchestration => ⟨"build orchestration", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_build_orchestration", .implementation,
    [.declaration `Concrete.Native.run, .declaration `Concrete.Native.buildSelection,
      .declaration `Concrete.Native.Publication.publishNew, .declaration `Concrete.NativePolicy.verifyFiles,
      .declaration `Concrete.ImageTheorem.ToolResolver,
      .declaration `Concrete.NativePolicy.AuthorizedJob.start,
      .declaration `Concrete.NativePolicy.AuthorizedJob.spawnArgs_dispatch,
      .declaration `Concrete.Native.run_spawns_authorized],
    "the Lean runner records the actual native invocations and bytes; accepted traces establish the exact build handoffs (Concrete.Native.llvm_handoffs, Concrete.Native.lcb_handoffs); every child-process start by either pinned CLI, including at startup, dispatches an exact policy-authorized job through Concrete.NativePolicy.AuthorizedJob.start. The audit checks for accidental process creation and dynamic loading by exhaustively scanning linked project and dependency modules and their initializer records. It follows sysroot IR from references and trusts startup code in the sysroot archives. The linked binary and adversarial repository code are outside the audit evidence. Pin reads assume store paths are not replaced during the build. Replacement or a stalled filesystem can make the sweep wait. Acceptance still requires the digest of the bytes read to match the pin.", none⟩⟩
  | .digestBinding => ⟨"digest binding", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_digest_binding", .implementation,
    [.declaration `Concrete.Evidence.Digest.sha, .declaration `Concrete.Evidence.Digest.binding,
      .declaration `Concrete.Evidence.Sha256Collision, .declaration `Concrete.Native.check,
      .declaration `Concrete.Native.Trace.inventory],
    "digest-based replay and published inventories rely on collision resistance over canonical, domain-specific inputs: every evidence check is the fail-closed equation Concrete.Evidence.Digest.sha d payload = some recorded, and Concrete.Evidence.Digest.binding reduces two checked payloads with equal digests to equal domains and payloads unless Concrete.Evidence.Sha256Collision holds", none⟩⟩

/-- Enumerate the typed cases using Lean's constructor indices. The coverage
gate checks the upper bound against the inductive declaration. -/
def external : List ExternalPremise :=
  (List.range (ExternalPremise.digestBinding.ctorIdx + 1)).map ExternalPremise.ofNat

/-- A discharged premise and the theorem establishing its full proposition. -/
structure PremiseDischarge where
  id : String
  proposition : Lean.Name
  theoremName : Lean.Name

def discharges : List PremiseDischarge := [
  ⟨"P_source_core", `Concrete.Premises.P_source_core, `Concrete.registeredSlice0Parsed_refines⟩,
  ⟨"P_memory_ssa", `Concrete.Premises.P_memory_ssa, `Concrete.Premises.registeredMemorySSA_refines⟩,
  ⟨"P_image_return_words", `Concrete.NativeImage.Receipt.RouteReturnWords,
    `Concrete.NativeImage.Receipt.issue_returnWords⟩
]

/-- A theorem composed from registered edge theorems, the proposition it proves, the catalog premises
it assumes, and the trust boundaries that remain open beyond its conclusion. -/
structure ComposedTheorem where
  id : String
  proposition : Lean.Name
  theoremName : Lean.Name
  scope : Prose
  /-- The step between the theorem's conclusion and the artifact a user runs: from the output (LCB)
  or restated from the source (LLVM) to the native image. -/
  image : Prose
  /-- The Lean statement of that step. -/
  imageStatement : Lean.Name
  /-- The theorem proving that step under the named premises it states. -/
  imageTheorem : Lean.Name
  /-- Catalog premises the theorem itself takes as hypotheses. -/
  hypotheses : List Key
  /-- The other catalog premises open between the source and the running image, beyond the theorem's
  conclusion. -/
  openBeyond : List Key

/-- What `concrete build` writes on LLVM profiles and what the composed theorem covers of it, shared
verbatim by that theorem's scope and the build-route line. -/
def llvmCoverage : Prose :=
  ["on LLVM profiles concrete build writes the component and launcher modules' bytes (LLVMInput.bytesAt); slice0_source_to_llvm concludes source safety and behavioral refinement by those exact bytes (LLVMInput.packageBytes), as the opaque interpretation Concrete.Interfaces.llvmBehaviors reads them, under one hypothesis besides the run's success, the printer contract of the bundle's emitter (", .decl `Concrete.Backend.ValidateEmit.LLVMPrintContract, ", through ", .decl `Concrete.Backend.ValidateEmit.emit_sound_llvm_of_print, "); no theorem establishes that contract"]

/-- What `concrete build` writes on LCB profiles and what the composed theorem covers of it, shared
verbatim by the composed theorem's scope and the build-route line. -/
def lcbCoverage : Prose :=
  "on LCB profiles concrete build writes lcb_body.s, the assembly EmitLCB.assemble produces from the registered output's body, and lcb_rt.ssa, the output's runtime-input bytes; slice0_source_to_lcb concludes refinement by that output as the LCBInput carrier (Concrete.Driver.finish_lcb_ran, Concrete.Driver.run_refines), not by those files, and relating that output to the native image is Concrete.Premises.Slice0LCBImage, proved under the named LCB-path premises (Concrete.Slice0EndToEnd.registered_lcb_image)"

def composed : List ComposedTheorem := [
  ⟨"slice0_source_to_lcb", `Concrete.Premises.Slice0SourceToLCB,
    `Concrete.Slice0EndToEnd.registered_refines,
    (["both Slice 0 routes of the reference registry bundle Concrete.Slice0EndToEnd.passes on LCB profiles: source safety and behavioral refinement by the emitted LCB output, with the run's success as the theorem's only hypothesis; Concrete.Driver.bytes_refines restates it from the bytes concrete build reads (Concrete.Driver.BuildBytes: the SOURCE argument, Concrete.toml or its absence, and the source file), with path admission, the manifest's resolution and the single-file project inside the proof (Concrete.Driver.BuildBytes.run_ok); applying it to the run the installed concrete executable performs relies on the Lean kernel, the Lean compiler and the Lean runtime. concrete build runs the checked route of this bundle (Concrete.Driver.production_eq): "] : Prose) ++ lcbCoverage ++ ([". LCBInput.Execution observes only returns and traps, so its model cannot express resource exhaustion; that the Memory execution matched to a terminating output execution does not end in .resourceExhausted is proved on both backends from the BIR it lowers to (Concrete.Backend.NoExhaustion.result_ne_resourceExhausted, consumed by Concrete.Slice0EndToEnd.LowersMemory.refines_through), and the theorem does not establish ReferenceSSA.NoMemoryResourceExhaustion for the intermediate Memory program"] : Prose),
    ["the native image of every build whose handoff consumes the registered LCB output exactly (Concrete.Premises.RegistryLCBHandoffs: pinned revision and compiler identity, body assembly, runtime lowering of its runtime input, both assemblers, the ordered link to the image) refines that output under the LCB-path premises at it (Concrete.Premises.RegistryLCBPremises), on every successful registry run: its process prefixes are safe under the launch conditions, its maximal runs refine the output's under the run conditions, and it observes something under the run conditions when the output does; the handoff's assembly validates the body job, so the selected body premise applies (Concrete.Chain.lcb_outputImage). Concrete.Native.lcb_handoffs supplies that handoff from an accepted trace of the build plan; no theorem relates that trace to the build's actual invocations. The verifier's reference registry registers aarch64-linux only (Concrete.ImageTheorem.nativeReference); for a traced aarch64-linux LCB build with an image-validated receipt (Concrete.NativeImage.Receipt.issue, which concrete build publishes as lcb.image-receipt and whose checks compiled code makes, relying on the Lean compiler and the Lean runtime; concrete verify has the Lean kernel check them of the published image, Concrete.Native.Verify.lcbImage_sound), Concrete.NativeImage.Receipt.issue_image gives the image step's source-to-image correspondence at the image's stack demand without those LCB-path premises, Concrete.NativeImage.Receipt.issue_bytes_image states it from the bytes concrete build reads, and Concrete.NativeImage.Arm64Claim.decodedPremises proves from such a claim the conclusions of the fields decoder, decodedExecution and decodedLiveness of Concrete.ImageTheorem.ImagePremises over the aarch64-linux policy's models; the receipt of such a binding lists the premises Concrete.Certificate.ImageClaim.openPremises returns for it, and each premise line above states its image-receipt status; no native reference is registered for the other targets (ISS-0159)"],
    `Concrete.Premises.Slice0LCBImage,
    `Concrete.Slice0EndToEnd.registered_lcb_image,
    [],
    ([.lcbNative, .lcbCompatibility, .runtimeLowering, .assembler, .linkInputs, .linker, .decoder,
      .loader, .runtime, .trapRendering, .imageStack, .stackProvision, .launch, .osLiveness,
      .stderrProgress, .isa, .processFidelity, .buildOrchestration, .digestBinding].map Key.image ++
      [.leanKernel, .leanCompiler, .leanRuntime, .outputDirectoryExclusive])⟩,
  ⟨"slice0_source_to_llvm", `Concrete.Premises.Slice0SourceToLLVM,
    `Concrete.Slice0EndToEnd.registered_refines_llvm,
    (["both Slice 0 routes of the same bundle on LLVM profiles: "] : Prose) ++ llvmCoverage ++ (["; Concrete.Driver.bytes_refines_llvm restates it from the bytes concrete build reads, and applying it to the run the installed concrete executable performs relies on the Lean kernel, the Lean compiler and the Lean runtime. Without the printer contract the same run is proved safe and refined by the well-formed BIR its emitter ran on (Concrete.Slice0EndToEnd.registered_refines_bir)"] : Prose),
    ["the source program corresponds with the native image of every build whose handoff consumes the registered module pair exactly (Concrete.Premises.RegistryLLVMHandoffs: both modules' bytes, their objects, the ordered link to the image), on every successful registry run, under the printer contract and the LLVM-path premises at that output (", .decl `Concrete.Premises.RegistryLLVMPremises, ": the modules' well-formedness and semantics, the object compiler, the link inputs and the image premises). Concrete.Native.llvm_handoffs supplies that handoff from an accepted trace of the build plan; no theorem relates that trace to the build's actual invocations. The claim is conditional on these premises: slice 0 does not independently check the LLVM image a build produces (R-0754 checks LLVM images in slice 1), and no registered native reference instantiates these premises for one (ISS-0159)"],
    `Concrete.Premises.Slice0LLVMImage,
    `Concrete.Slice0EndToEnd.registered_llvm_image,
    [.image .llvmPrinter],
    ([.llvmModuleWellFormed, .llvmModuleSemantics, .llvmObject, .linkInputs, .linker,
      .decoder, .loader, .runtime, .trapRendering, .imageStack, .stackProvision, .launch, .osLiveness,
      .stderrProgress, .isa, .processFidelity, .buildOrchestration, .digestBinding].map Key.image ++
      [.leanKernel, .leanCompiler, .leanRuntime, .outputDirectoryExclusive])⟩
]

/-- Publication runs on POSIX paths, with aliases recorded by the filesystem interpreter. -/
def outputPathComponents (path : System.FilePath) : List String :=
  (List.splitOnPTR (· == '/') path.toString.toList).filterMap fun part =>
    if part.isEmpty then none else some (String.ofList part)

/-- Other processes leave the destination's entry and tree and its ancestors' entries, as
destination resolution names them, unchanged from the start of that resolution until rename or
cleanup returns. The same protection applies to the owned stage from acquisition. `changed`
records edits to individual entries by the names resolution gives them. On volumes such as case-insensitive APFS,
an edit is recorded under every equivalent spelling of an entry, including aliases from case
folding and Unicode normalization. Edits to unrelated siblings remain allowed. -/
def P_output_directory_exclusive (changed : Nat → System.FilePath → Prop)
    (destination : System.FilePath) (stage : Option (System.FilePath × Nat))
    (first last : Nat) : Prop :=
  let components := outputPathComponents
  first ≤ last ∧ (∀ owned ∈ stage, first ≤ owned.2 ∧ owned.2 ≤ last) ∧
  ∀ time path, first ≤ time → time ≤ last → changed time path →
    ¬ components path <+: components destination ∧
    ¬ components destination <+: components path ∧
    ∀ owned ∈ stage, owned.2 ≤ time →
      ¬ components path <+: components owned.1 ∧ ¬ components owned.1 <+: components path

def outputDirectoryExclusive : Premise :=
  ⟨"P_output_directory_exclusive", .environment,
    [.declaration `Concrete.Premises.P_output_directory_exclusive,
      .declaration `Concrete.Native.Publication.publishNew,
      .declaration `Concrete.Native.Publication.commit,
      .declaration `Concrete.Native.Publication.transaction,
      .declaration `Concrete.Native.Publication.Contracts,
      .declaration `Concrete.Native.Publication.commit_contract,
      .declaration `Concrete.Native.Publication.transaction_contract,
      .declaration `Concrete.Native.buildSelection,
      .declaration `Concrete.Native.publicationIO,
      .declaration `Concrete.Native.LeanRuntimePublication,
      .declaration `Concrete.Native.publicationIO_contract,
      .declaration `Concrete.Native.buildInto],
    "other processes preserve the destination and its ancestor entries that destination resolution finds, from that resolution through rename or cleanup, and likewise the owned stage from acquisition, including edits through filesystem aliases", none⟩

/-- The fidelity of the vendored DeepMind AArch64 model to the processor, on the instruction subset
the slice-0 corpus uses (stated in `Concrete/NativeImage/Arm64Fidelity.lean`'s header). Never proved;
R-0746's differential conformance testing qualifies it. -/
def isaAarch64 : Premise :=
  ⟨"P_isa_aarch64", .environment,
    [.declaration `Concrete.NativeImage.Arm64Fidelity.inSubset,
      .declaration `Concrete.NativeImage.Arm64Fidelity.allocated,
      .declaration `Concrete.NativeImage.Arm64Fidelity.logicalImmAllocated,
      .declaration `Concrete.NativeImage.Arm64Fidelity.nonCanonicalRotation,
      .declaration `Concrete.NativeImage.Arm64Fidelity.observe,
      .declaration `Concrete.NativeImage.Arm64Svc.Step,
      .declaration `Arm64.decode,
      .declaration `Arm64.execInstWithSvc],
    ["an AArch64 processor running a Linux process at EL0 executes each instruction word in Concrete.NativeImage.Arm64Fidelity.inSubset of the reachable forms of the slice-0 aarch64-linux corpus census (decided by encoding fields, without the vendored decoder) as the inst rule of Concrete.NativeImage.Arm64Svc.Step does with the vendored DeepMind model (Arm64.decode gives an instruction in the checked domain, then Arm64.execInstWithSvc Arm64.noSyscalls), on X0-X30, SP, PC and NZCV (Concrete.NativeImage.Arm64Fidelity.observe) and the memory bytes the instruction reads and writes, from every state where the processor does not fault; it covers neither the exception and udf classes (the svc #0 and UDF rules of Arm64Svc.Step, the process model), nor logical immediates with a non-canonical rotation (Arm64Fidelity.nonCanonicalRotation: legal encodings the vendored decoder refuses, a recorded disagreement), nor faults, other registers, other state or encoding classes Arm64Fidelity.allocated does not vet; Concrete.ImageTheorem.nativeReference registers the aarch64-linux machine (Concrete.NativeImage.Arm64ProcessLink.machine, whose steps are Concrete.NativeImage.Arm64Process.step over Arm64Svc.Step), so for that target this statement is, on its subset, the ISA half of the agreement of the machine model ", .decl `Concrete.ImageTheorem.TargetReference.machine, " with the hardware; R-0746's hardware conformance runs qualify it only on the vectors and corpus images they execute"], none⟩

/-- The premise each catalog key names. -/
def Key.premise : Key → Premise
  | .image key => (Concrete.Premises.image key).premise
  | .isaAarch64 => Concrete.Premises.isaAarch64
  | .leanKernel =>
    ⟨"P_lean_kernel", .implementation,
      [.external],
      "the Lean kernel checks the stated theorems correctly", none⟩
  | .leanCompiler =>
    ⟨"P_lean_compiler", .toolchain,
      [.external],
      "the pinned Lean compiler, its C emitter, headers, prebuilt sysroot archives, C compiler and linker faithfully build the concrete executable without introducing unmodeled process creation or dynamic loading; and the front-end fallback ban's one exception (ConcreteChecks.FrontendFallback.sealedAccesses, a finding for the next reseal): the one Array.get!InternalBorrowed call in each compiled declaration it pins by SHA-256 is the sealed table verifier's groups[a]! in factChecks or groups[n]! in Layout.cellChecks, whose indices Concrete.Driver.factChecks_bound and cellChecks_bound prove in bounds", none⟩
  | .leanRuntime =>
    ⟨"P_lean_runtime", .environment,
      [.external, .declaration `Concrete.Native.LeanRuntimePublication,
        .declaration `Concrete.Native.publicationIO_contract,
        .declaration `Concrete.Driver.BuildBytes.loadCli_reads],
      "the Lean runtime faithfully runs concrete, including executing IO.Process.output with AuthorizedJob.spawnArgs without unmodeled process creation or dynamic loading in startup or runtime libraries, the publication filesystem and stream effects in LeanRuntimePublication, complete successful readDir enumeration, and the input reads of concrete build: the SOURCE argument reaches Lean as the String whose UTF-8 encoding is the argument's bytes, and the canonical-path check, Concrete.Driver.Project.readManifest and IO.FS.readBinFile return the place and the current bytes of Concrete.toml (or its absence) and of the source file, unchanged between the reads (Concrete.Driver.BuildBytes.loadCli_reads takes only what the three reads returned as hypotheses; that those are the argument's and the files' bytes is this premise)", none⟩
  | .outputDirectoryExclusive => Concrete.Premises.outputDirectoryExclusive
  | .replayIdentity =>
    ⟨"P_replay_identity", .environment,
      [.declaration `Concrete.Evidence.Replay.IdentityOf, .declaration `Concrete.Evidence.Replay.sound,
        .declaration `Concrete.Evidence.Replay.soundLLVM, .declaration `Concrete.Evidence.Replay.soundRefusal],
      "the compiler and specification digests a replay hands the kernel's checked terms (Concrete.Evidence.Replay.Environment) are Concrete.Evidence.Digest.sha of the build identity bytes of the pinned Concrete library in whose environment the kernel evaluates Concrete.Evidence.Replay.check, checkLLVM and checkRefusal, and its replay commands and execution-trust list are those of that replay environment; Concrete.Evidence.Replay.sound, soundLLVM and soundRefusal take this as the hypothesis Concrete.Evidence.Replay.IdentityOf", none⟩

/-- Every catalog key, in catalog order: the external image premises, then the others. -/
def keys : List Key :=
  external.map .image ++
    [.isaAarch64, .leanKernel, .leanCompiler, .leanRuntime, .outputDirectoryExclusive, .replayIdentity]

/-- Open trust boundaries for both Slice 0 build paths and the distributed tool. -/
def all : List Premise := keys.map Key.premise

/-- The id of the premise a key names; it is printed only on the lines the gates compute. -/
def Key.id (key : Key) : String := key.premise.id

/-- The environment assumptions left open even after image validation and stack proof. -/
def runtimePremises : List Premise :=
  external.filterMap fun key =>
    let entry := image key
    if entry.use == .residual && entry.premise.trust == .environment then
      some entry.premise
    else none

/-- Retired identifiers retained for historical changelog and proposal references. -/
def retiredIds : List String :=
  ["P_adapter", "P_lex", "P_lower", "P_parse"]

/-- The text a piece of prose renders as: free text as itself, a declaration as its full name. Every
renderer of catalog prose prints it through this function. -/
def Prose.Part.render : Prose.Part → String
  | .text s => s
  | .decl name => toString name

/-- The text prose renders as (`Prose.Part.render`). -/
def Prose.render (prose : Prose) : String := String.join (prose.map Prose.Part.render)

/-- The declarations prose names (`Prose.Part.decl`); both gates resolve each (`Prose.refusals`). -/
def Prose.decls (prose : Prose) : List Lean.Name :=
  prose.filterMap fun | .decl name => some name | _ => none

/-- The premise-status vocabulary: phrases of lowercase words with single spaces, the last word a
stem. Text whose words (`scanTexts`, `scanWords`) hold one is refused (`statusRefusals`,
`textRefusals`). A true sentence that needs such a word states instead what a theorem proves, by its
Lean name; a premise's status is printed only on the lines the gates compute and compare by
equality. The one list both gates use (`scripts/checks/compiler/premise_catalog.lean`,
`ConcreteChecks.TrustReport.gate`). -/
def statusWords : List String :=
  ["retire", "discharg", "not needed", "no longer needed", "continuing", "closed by", "superseded",
    "obsolete", "resolved", "eliminated", "covered by"]

/-- Whether `c` is a Unicode format character (general category Cf, Unicode 15.1: U+00AD,
U+0600 to U+0605, U+061C, U+06DD, U+070F, U+0890, U+0891, U+08E2, U+180E, U+200B to U+200F, U+202A
to U+202E, U+2060 to U+2064, U+2066 to U+206F, U+FEFF, U+FFF9 to U+FFFB, U+110BD, U+110CD, U+13430
to U+1343F, U+1BCA0 to U+1BCA3, U+1D173 to U+1D17A, U+E0001, U+E0020 to U+E007F). Such a character
prints as nothing between two letters, or only steers how its neighbours print. -/
def formatChar (c : Char) : Bool :=
  let v := c.val
  let within (lo hi : UInt32) := lo ≤ v && v ≤ hi
  v == 0xAD || within 0x600 0x605 || v == 0x61C || v == 0x6DD || v == 0x70F || within 0x890 0x891 ||
    v == 0x8E2 || v == 0x180E || within 0x200B 0x200F || within 0x202A 0x202E ||
    within 0x2060 0x2064 || within 0x2066 0x206F || v == 0xFEFF || within 0xFFF9 0xFFFB ||
    v == 0x110BD || v == 0x110CD || within 0x13430 0x1343F || within 0x1BCA0 0x1BCA3 ||
    within 0x1D173 0x1D17A || v == 0xE0001 || within 0xE0020 0xE007F

/-- The names of the inline HTML tags the scans remove (`inlineTag`), lowercase. -/
def inlineTagNames : List String :=
  ["a", "b", "i", "u", "s", "em", "strong", "code", "span", "sup", "sub", "small", "mark", "kbd",
    "del", "ins", "br"]

/-- How many characters of `chars`, the text after an inline tag's name, the rest of the tag takes,
its closing `>` included: characters other than `<` and `>` up to a `>`, where a `"` or `'` after a
`=` (with only ASCII whitespace between) opens a quoted attribute value that runs to the same quote
character, inside which `<` and `>` are text. `none` when a `<` outside a value, or the end of the
text, comes first: then there is no tag. `quote` is the open value's quote; `afterEquals` holds when
only whitespace follows the last `=` outside a value. -/
def tagRestLength (quote : Option Char) (afterEquals : Bool) : List Char → Option Nat
  | [] => none
  | c :: rest =>
    let more : Option Nat := match quote with
      | some q => if c == q then tagRestLength none false rest else tagRestLength (some q) false rest
      | none =>
        if c == '>' then some 0
        else if c == '<' then none
        else if afterEquals && (c == '"' || c == '\'') then tagRestLength (some c) false rest
        else tagRestLength none (c == '=' || (afterEquals && c.isWhitespace)) rest
    more.map (· + 1)

/-- The inline HTML tag `chars`, the text after a `<`, starts, if any: its name and how many
characters it takes, its `>` included. A tag is an optional `/`, a name of `inlineTagNames`
(ASCII letters and digits, any case), then ASCII whitespace, `/>` or `>`, then the rest
`tagRestLength` takes (`<b>`, `<b >`, `</em>`, `<br/>`, `<span class="x">`,
`<span title="x > y">`). Anything else is text: `a < b`, `->`, `<discharged>`, `<bold>`,
`<b/not-a-tag>`, an HTML comment, an autolink (`<https://example.com>`, whose text the scans read
with its angle brackets, which separate words as every punctuation does). -/
def inlineTag (chars : List Char) : Option (String × Nat) :=
  let slash := if chars.head? == some '/' then 1 else 0
  let name := (chars.drop slash).takeWhile Char.isAlphanum
  let rest := chars.drop (slash + name.length)
  let lower := String.ofList (name.map Char.toLower)
  let ends := match rest with
    | c :: more => c.isWhitespace || c == '>' || (c == '/' && more.head? == some '>')
    | [] => false
  if ends && inlineTagNames.contains lower then
    (tagRestLength none false rest).map fun n => (lower, slash + name.length + n)
  else none

/-- `chars` with each inline HTML tag (`inlineTag`) removed, a `<br>` replaced by a space (it
renders as a line break), every other tag by nothing (it renders as nothing); and the text of each
removed tag, its `<` dropped (its name and attributes, `title="..."` included, which plain text and
a code span print literally). A `<` that starts no tag stays. One pass: `skip` counts the characters
of a removed tag still to pass; `text` and `tags` accumulate, reversed. -/
def withoutTags (chars : List Char) : List Char × List (List Char) :=
  go chars 0 [] []
where
  go : List Char → Nat → List Char → List (List Char) → List Char × List (List Char)
    | [], _, text, tags => (text.reverse, tags.reverse)
    | _ :: rest, skip + 1, text, tags => go rest skip text tags
    | c :: rest, 0, text, tags =>
      if c == '<' then
        match inlineTag rest with
        | some (name, n) => go rest n (if name == "br" then ' ' :: text else text) (rest.take n :: tags)
        | none => go rest 0 ('<' :: text) tags
      else go rest 0 (c :: text) tags

/-- The characters a backslash escapes in Markdown: ASCII punctuation. -/
def escapable (c : Char) : Bool :=
  33 ≤ c.val && c.val ≤ 126 && !c.isAlphanum

/-- How many characters of `chars`, the text after a link's `(`, its destination and title take,
its closing `)` included, if they are one (CommonMark's inline link): optional ASCII whitespace;
a destination, either `<` then characters other than `<`, `>` and a line feed up to `>`, or a
possibly empty run of characters other than ASCII whitespace and control characters whose
unescaped parentheses balance; then, after ASCII whitespace, optionally a title in `"`, `'` or
parentheses that holds no blank line; optional ASCII whitespace; `)`. A backslash escapes the
punctuation after it. `none` otherwise: then the `(` is text. -/
def inlineLinkRest (chars : List Char) : Option Nat :=
  let space (c : Char) := c == ' ' || c == '\t' || c == '\n' || c == '\r'
  let lead := (chars.takeWhile space).length
  let afterLead := chars.drop lead
  let destination : Option Nat := match afterLead with
    | '<' :: more => angle more 1 false
    | _ => raw afterLead 0 0 false
  destination.bind fun d =>
    let afterDestination := afterLead.drop d
    let gap := (afterDestination.takeWhile space).length
    let afterGap := afterDestination.drop gap
    let title : Option Nat := if gap == 0 then some 0 else match afterGap with
      | '"' :: more => quoted '"' '"' more 1 false false
      | '\'' :: more => quoted '\'' '\'' more 1 false false
      | '(' :: more => quoted ')' '(' more 1 false false
      | _ => some 0
    title.bind fun t =>
      let afterTitle := afterGap.drop t
      let trail := if t == 0 then 0 else (afterTitle.takeWhile space).length
      if (afterTitle.drop trail).head? == some ')' then some (lead + d + gap + t + trail + 1) else none
where
  /-- A `<`-delimited destination: `n` characters taken so far, its `<` included; `escaped` after
  an unescaped backslash. -/
  angle : List Char → Nat → Bool → Option Nat
    | [], _, _ => none
    | c :: rest, n, escaped =>
      if escaped && escapable c then angle rest (n + 1) false
      else if c == '>' then some (n + 1)
      else if c == '<' || c == '\n' then none
      else angle rest (n + 1) (c == '\\')
  /-- A raw destination: `n` characters taken so far, `depth` unclosed parentheses; `escaped`
  after an unescaped backslash. -/
  raw : List Char → Nat → Nat → Bool → Option Nat
    | [], n, depth, _ => if depth == 0 then some n else none
    | c :: rest, n, depth, escaped =>
      if c.val ≤ 32 || c.val == 127 then (if depth == 0 then some n else none)
      else if escaped && escapable c then raw rest (n + 1) depth false
      else if c == '(' then raw rest (n + 1) (depth + 1) false
      else if c == ')' then (if depth == 0 then some n else raw rest (n + 1) (depth - 1) false)
      else raw rest (n + 1) depth (c == '\\')
  /-- A title closed by `close` that holds no unescaped `forbidden` (a parenthesized title's `(`;
  for a quoted title `forbidden` is `close`) and no blank line: `n` characters taken so far, its
  opener included; `newline` after a line feed and only spaces and tabs, `escaped` after an
  unescaped backslash. -/
  quoted (close forbidden : Char) : List Char → Nat → Bool → Bool → Option Nat
    | [], _, _, _ => none
    | c :: rest, n, newline, escaped =>
      if escaped && escapable c then quoted close forbidden rest (n + 1) false false
      else if c == close then some (n + 1)
      else if c == '\n' then (if newline then none else quoted close forbidden rest (n + 1) true false)
      else if c == forbidden then none
      else quoted close forbidden rest (n + 1) (newline && (c == ' ' || c == '\t')) (c == '\\')

/-- How many characters of `chars`, the text after a reference link's `]`, its label takes (`[`,
at most 999 characters holding no unescaped `[` or `]`, `]`; CommonMark's full and collapsed
reference links), if it is one. -/
def referenceLabelLength (chars : List Char) : Option Nat :=
  match chars with
  | '[' :: rest => go rest 1 false
  | _ => none
where
  /-- `n` characters taken so far, the `[` included; `escaped` after an unescaped backslash. -/
  go : List Char → Nat → Bool → Option Nat
    | [], _, _ => none
    | c :: rest, n, escaped =>
      if n > 1000 then none
      else if escaped && escapable c then go rest (n + 1) false
      else if c == ']' then some (n + 1)
      else if c == '[' then none
      else go rest (n + 1) (c == '\\')

/-- `chars` with each Markdown link and image replaced by its text: `[text](destination "title")`,
`![text](destination "title")` (`inlineLinkRest`), `[text][label]` and `[text][]`
(`referenceLabelLength`) read as `text`; and the destination, title or label of each, which a
reader of the rendering does not see between the text and what follows. A `]` closes the nearest
open unescaped `[` (CommonMark's bracket matching; a `[` or `]` after a backslash is text); when
no link follows it, both brackets are text. One pass: `skip` counts the characters of a removed
destination still to pass, `opens` holds for each open `[`, innermost first, how many characters
of `text` precede it and whether a `!` before it makes an image; `bang` holds after an unescaped
`!` and `escaped` after an unescaped backslash. `text`, its length `length` and `targets`
accumulate, reversed; removing an image's or link's brackets costs the length of its text. -/
def withoutLinks (chars : List Char) : List Char × List (List Char) :=
  go chars 0 [] 0 [] [] false false
where
  go : List Char → Nat → List Char → Nat → List (List Char) → List (Nat × Bool) → Bool → Bool →
      List Char × List (List Char)
    | [], _, text, _, targets, _, _, _ => (text.reverse, targets.reverse)
    | _ :: rest, skip + 1, text, length, targets, opens, _, _ =>
      go rest skip text length targets opens false false
    | c :: rest, 0, text, length, targets, opens, bang, escaped =>
      if escaped then go rest 0 (c :: text) (length + 1) targets opens false false
      else if c == '\\' then go rest 0 (c :: text) (length + 1) targets opens false true
      else if c == '[' then go rest 0 (c :: text) (length + 1) targets ((length, bang) :: opens) false false
      else if c == ']' then
        match opens with
        | [] => go rest 0 (c :: text) (length + 1) targets [] false false
        | (before, image) :: outer =>
          let tail := match rest with
            | '(' :: more => (inlineLinkRest more).map (· + 1)
            | _ => referenceLabelLength rest
          match tail with
          | some n =>
            -- The link's text is the `length - before - 1` characters after its `[`.
            let inner := length - before - 1
            let brackets := if image then 2 else 1
            go rest n (text.take inner ++ text.drop (inner + brackets)) (length - brackets)
              (rest.take n :: targets) outer false false
          | none => go rest 0 (c :: text) (length + 1) targets outer false false
      else go rest 0 (c :: text) (length + 1) targets opens (c == '!') false

/-- The named character references the scans decode (`characterReference`): the five of HTML's
markup (`&nbsp;`, `&amp;`, `&lt;`, `&gt;`, `&quot;`), and HTML's names for a character the scans
would otherwise read differently once printed: the format characters (`formatChar`) `&shy;`,
`&zwnj;`, `&zwj;`, `&lrm;`, `&rlm;`, `&ZeroWidthSpace;` and its four `&Negative...Space;`
aliases, `&NoBreak;`, `&af;`, `&ApplyFunction;`, `&it;`, `&InvisibleTimes;`, `&ic;`,
`&InvisibleComma;`, and the underscore `&lowbar;` and `&UnderBar;`. Names are case-sensitive, as in
HTML. -/
def namedCharacters : List (String × Char) :=
  [("nbsp", ' '), ("amp", '&'), ("lt", '<'), ("gt", '>'), ("quot", '"'), ("shy", '­'),
    ("zwnj", '‌'), ("zwj", '‍'), ("lrm", '‎'), ("rlm", '‏'),
    ("ZeroWidthSpace", '​'), ("NegativeVeryThinSpace", '​'),
    ("NegativeThinSpace", '​'), ("NegativeMediumSpace", '​'),
    ("NegativeThickSpace", '​'), ("NoBreak", '⁠'), ("af", '⁡'),
    ("ApplyFunction", '⁡'), ("it", '⁢'), ("InvisibleTimes", '⁢'), ("ic", '⁣'),
    ("InvisibleComma", '⁣'), ("lowbar", '_'), ("UnderBar", '_')]

/-- The character reference `chars`, the text after a `&`, starts, if any: the character it prints
and how many characters it takes, its `;` included. A decimal reference is `#`, one to seven
digits, `;`; a hexadecimal one is `#x` or `#X`, one to six hexadecimal digits, `;` (CommonMark's
limits); either prints U+FFFD when its number is 0, a surrogate or beyond U+10FFFF. A named one is
a name of `namedCharacters` and `;`. Anything else, an unknown name or a name without `;`, is text. -/
def characterReference (chars : List Char) : Option (Char × Nat) :=
  let digit (base : Nat) (c : Char) : Option Nat :=
    if c.isDigit then some (c.toNat - '0'.toNat)
    else if base == 16 && 'a' ≤ c.toLower && c.toLower ≤ 'f' then some (c.toLower.toNat - 'a'.toNat + 10)
    else none
  let number (base most taken : Nat) (rest : List Char) : Option (Char × Nat) :=
    let digits := rest.takeWhile fun c => (digit base c).isSome
    if digits.isEmpty || digits.length > most || rest[digits.length]? != some ';' then none
    else
      let n := digits.foldl (fun acc c => acc * base + (digit base c).getD 0) 0
      some (if n != 0 && n.isValidChar then Char.ofNat n else '�', taken + digits.length + 1)
  match chars with
  | '#' :: 'x' :: rest | '#' :: 'X' :: rest => number 16 6 2 rest
  | '#' :: rest => number 10 7 1 rest
  | _ =>
    let name := chars.takeWhile Char.isAlphanum
    if chars[name.length]? != some ';' then none
    else (namedCharacters.lookup (String.ofList name)).map fun c => (c, name.length + 1)

/-- `chars` with each character reference (`characterReference`) replaced by the character it
prints, decoded once (`&amp;lt;` prints `&lt;`), and each format character (`formatChar`) dropped,
a reference's included: such a character prints as nothing. One pass: `skip` counts the characters
of a decoded reference still to pass; `out` accumulates, reversed. -/
def decodeReferences (chars : List Char) : List Char :=
  go chars 0 []
where
  go : List Char → Nat → List Char → List Char
    | [], _, out => out.reverse
    | _ :: rest, skip + 1, out => go rest skip out
    | c :: rest, 0, out =>
      if c == '&' then
        match characterReference rest with
        | some (d, n) => go rest n (if formatChar d then out else d :: out)
        | none => go rest 0 ('&' :: out)
      else go rest 0 (if formatChar c then out else c :: out)

/-- Whether the premise-id scan (`scanIdentifiers`) drops `c` as Markdown inline markup: `*`, `~`,
a backtick or a backslash (emphasis, strikethrough, a code span, an escape). -/
def markdownMarker (c : Char) : Bool :=
  c == '*' || c == '~' || c == '`' || c == '\\'

/-- The texts the scans read in `text`, the one function both scans of both gates apply
(`statusRefusals`, `idRefusals`): first `text` with its Markdown links and images replaced by their
text (`withoutLinks`, so a link's destination is never read as a tag) and then its inline HTML tags
removed (`withoutTags`); then the text of each removed tag; then each removed link's destination,
title or label. In each, character references are decoded and format characters (`formatChar`)
dropped (`decodeReferences`). So `dis<b>charged</b>`, `dis&shy;charged` and
`[no longer](#x) needed` read as the words they print, a tag's attributes and a link's destination
are read on their own, and a `<` that starts no tag (`a < b`, `x -> y`, `<discharged>`) is text.
Nothing else is dropped: the status scan reads every other character as it is (`scanWords`), the
id scan drops Markdown markers (`scanIdentifiers`). -/
def scanTexts (text : String) : List (List Char) :=
  let (unlinked, targets) := withoutLinks text.toList
  let (untagged, tags) := withoutTags unlinked
  (untagged :: tags ++ targets).map decodeReferences

/-- The words of `chars` (a text of `scanTexts`): its maximal runs of ASCII letters and digits,
ASCII letters lowercase. Every other character separates words and none joins two: a space of any
kind, punctuation, a Markdown marker or escape (`no longer\*needed` is `no`, `longer`, `needed`),
Markdown's `_`, a non-ASCII character. -/
def scanWords (chars : List Char) : List String :=
  let push (word : List Char) (words : List String) :=
    if word.isEmpty then words else String.ofList word.reverse :: words
  let (words, word) := chars.foldl (init := (([] : List String), ([] : List Char))) fun (words, word) c =>
    if c.isAlphanum then (words, c.toLower :: word) else (push word words, [])
  (push word words).reverse

/-- Whether `words` holds `phrase` (lowercase words): its words as consecutive words, the last as a
prefix (a stem: `discharg` holds in `discharged`), the others equal. -/
def holdsPhrase (phrase : List String) : List String → Bool
  | [] => false
  | word :: rest => startsAt phrase (word :: rest) || holdsPhrase phrase rest
where
  startsAt : List String → List String → Bool
    | [stem], word :: _ => word.startsWith stem
    | first :: more, word :: rest => word == first && startsAt more rest
    | _, _ => false

/-- The identifiers of `chars` (a text of `scanTexts`): with its Markdown markers
(`markdownMarker`) dropped first, so `**P_**loader` and `P\_loader` read as `P_loader`, its maximal
runs of ASCII letters, digits and `_`, ASCII letters lowercase. -/
def scanIdentifiers (chars : List Char) : List String :=
  let identifier (c : Char) := c.isAlphanum || c == '_'
  let push (run : List Char) (runs : List String) :=
    if run.isEmpty then runs else String.ofList run.reverse :: runs
  let (runs, run) := chars.foldl (init := (([] : List String), ([] : List Char))) fun (runs, run) c =>
    if markdownMarker c then (runs, run)
    else if identifier c then (runs, c.toLower :: run) else (push run runs, [])
  (push run runs).reverse

/-- Every id the catalog defines: the active premises, the stage discharges and the retired ids. -/
def catalogIds : List String :=
  all.map (·.id) ++ discharges.map (·.id) ++ retiredIds

/-- Whether the identifier `identifier` (lowercase, `scanIdentifiers`) is a literal premise id:
after its leading `_`s (emphasis, `_P_loader_`), `p_` and a letter or digit. A dotted name's
components are identifiers of their own (`Concrete.Premises.P_loader`). -/
def literalPremiseId (identifier : String) : Bool :=
  match identifier.toList.dropWhile (· == '_') with
  | 'p' :: '_' :: c :: _ => c.isAlphanum
  | _ => false

/-- The status words (`statusWords`) the words (`scanWords`) of a text of `text` (`scanTexts`)
hold (`holdsPhrase`): one reason for each. -/
def statusRefusals (text : String) : List String :=
  let texts := (scanTexts text).map scanWords
  (statusWords.filter fun phrase => texts.any (holdsPhrase (phrase.splitOn " "))).map
    fun phrase => s!"status word {repr phrase}"

/-- The premise ids the identifiers (`scanIdentifiers`) of the texts of `text` (`scanTexts`)
contain: one reason if one is a literal premise id (`literalPremiseId`), then one for each catalog
id (`catalogIds`, ASCII letters lowercase) one contains. Only an identifier holding the first two
characters of some catalog id can contain one, so the catalog ids are matched against those
alone. -/
def idRefusals (text : String) : List String :=
  let identifiers := (scanTexts text).flatMap scanIdentifiers
  let ids := catalogIds.map fun id => (id, id.toLower)
  let starts := (ids.map fun (_, lower) => String.ofList (lower.toList.take 2)).eraseDups
  let candidates := identifiers.filter fun i => starts.any fun s => (i.splitOn s).length > 1
  (if identifiers.any literalPremiseId then ["a literal premise id"] else []) ++
    (ids.filter fun (_, lower) => candidates.any fun i => (i.splitOn lower).length > 1).map
      fun (id, _) => s!"catalog id {id}"

/-- Why the text `text` is refused: its status words (`statusRefusals`), then its premise ids
(`idRefusals`), both read through `scanTexts`. Empty when `text` may be printed outside the lines
the gates compute. -/
def textRefusals (text : String) : List String :=
  statusRefusals text ++ idRefusals text

/-- The source boundary of catalog and report prose, the one function both gates apply: why `prose`
is refused. Each status word and each premise id (`textRefusals`) in what it renders
as (`Prose.render`, so a word or an id split across parts, or a component of a declaration's name
that is a word (`scanWords`: `retiredLoader` holds `retired`; `loaderRetired` is the one word
`loaderretired`, which holds none), is found), and each declaration it names (`Prose.decls`) that `declared` (the environment's `contains`) does
not hold. Empty when `prose` may be printed. -/
def Prose.refusals (declared : Lean.Name → Bool) (prose : Prose) : List String :=
  textRefusals prose.render ++
    (prose.decls.filter (!declared ·)).map fun name => s!"{name} is not a declaration"

/-- Why `text` may not fill a cell of a Markdown table: one reason for each cell delimiter `|`, line
break (line feed or carriage return) and code fence (three backticks or three tildes) it contains.
Empty when `text` stays in its cell. The stage-interface table's one renderer (`Premise.tableRow`)
prints premise statements and locations into cells; the premise catalog gate applies this to each. -/
def cellRefusals (text : String) : List String :=
  [("|", "a cell delimiter `|`"), ("\n", "a line feed"), ("\r", "a carriage return"),
      ("```", "a backtick fence"), ("~~~", "a tilde fence")].filterMap fun (bad, reason) =>
    if (text.splitOn bad).length > 1 then some reason else none

/-- The composed theorem's line in `concrete facts`. -/
def ComposedTheorem.line (entry : ComposedTheorem) : String :=
  s!"composed {entry.id} proved by {entry.theoremName} :: {entry.scope.render}; image step: {entry.image.render} [{entry.imageStatement} proved by {entry.imageTheorem}]; {if entry.hypotheses.isEmpty then "" else s!"hypothesis: {", ".intercalate (entry.hypotheses.map Key.id)}; "}open beyond its conclusion: {", ".intercalate (entry.openBeyond.map Key.id)}"

end Concrete.Premises

namespace Concrete.ImageTheorem

def ExternalPremise.name (p : ExternalPremise) : String :=
  (Concrete.Premises.image p).name

/-- The driver-attested image assumptions are selected from the catalog by build path. -/
def LoweringPath.premises (path : LoweringPath) : List ExternalPremise :=
  Concrete.Premises.external.filter fun p => (Concrete.Premises.image p).paths.contains path

end Concrete.ImageTheorem
