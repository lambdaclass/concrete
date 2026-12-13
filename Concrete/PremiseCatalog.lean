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
`ExternalPremise`, or one of the catalog's other premises. Prose names a premise only by its key
(`Prose.Part.premise`), never by its id in free text. -/
inductive Key where
  | image (key : ExternalPremise)
  | isaAarch64
  | leanKernel
  | leanCompiler
  | leanRuntime
  | outputDirectoryExclusive
  | replayIdentity
  deriving DecidableEq, Repr

/-- A piece of the catalog's prose: free text, a typed premise reference, or a Lean declaration the
text names. Free text may not name a premise or state a premise status (`Prose.Part.refusals`); a
premise reference renders as the premise's id and nothing else (`Prose.Part.render`). -/
inductive Prose.Part where
  | text (text : String)
  | premise (key : Key)
  | decl (name : Lean.Name)
  deriving DecidableEq, Repr

/-- Prose that renderers print: free text interleaved with typed premise references. -/
abbrev Prose := List Prose.Part

instance : Coe String Prose.Part := ⟨.text⟩
instance : Coe String Prose := ⟨fun text => [.text text]⟩

/-- A typed reference to the external image premise `key`. -/
def ref (key : ExternalPremise) : Prose.Part := .premise (.image key)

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
    ["the two LLVM modules concrete build writes for a registered output (LLVMInput.bytesAt) are well formed in the native LLVM model, the antecedent of ", ref .llvmObject, "; ", ref .llvmPrinter, " does not establish it"], none⟩⟩
  | .llvmModuleSemantics => ⟨"LLVM module semantics", [.llvm], .notNeededForCheckedImage,
    ⟨"P_llvm_module_semantics", .implementation,
    [.declaration `Concrete.Premises.RegistryLLVMModuleBehaviors],
    ["the native LLVM module model on the exact module pair behaves only as ", ref .llvmPrinter, "'s opaque llvmBehaviors interprets LLVMInput.packageBytes: finite executions are safe, permitted and prefixes of interpreted behaviors, terminations and divergences are interpreted ones, and a stuck execution is the interpreted wrong behavior"], none⟩⟩
  | .llvmObject => ⟨"LLVM object compilation", [.llvm], .notNeededForCheckedImage,
    ⟨"P_toolchain[llvm]", .toolchain,
    [.declaration `Concrete.Premises.RegistryLLVMPremises],
    ["given ", ref .llvmModuleWellFormed, ", compiling both LLVM inputs preserves behavior in their ordered object pair"], none⟩⟩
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
  -- `platform.process` and real OS execution, and no production receipt is image-validated today.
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
    ["the stack mapping at an aarch64-linux image's first instruction (setup_arg_pages' stack_expand, clamped by RLIMIT_STACK, grown to the stack pointer's page by create_elf_tables) reaches the image's stack demand below the entry stack pointer; it depends on the stack rlimit and the sizes of the strings and the initial frame, which the image does not determine; Concrete.Certificate.ImageClaim.checkedStackAdequate concludes Concrete.ImageTheorem.ImageStackAdequate, the proposition of ", ref .imageStack, ", from a checked proved-stack claim"], none⟩⟩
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
    ["the registered process specification admits every behavior the operating system exhibits for the exact image and an admitted launch: for aarch64-linux (Concrete.NativeImage.Arm64Process.process), Linux loads the image's PT_LOAD rows and builds the initial stack as its loading rule and initial state say, its system calls behave as Concrete.NativeImage.Arm64Svc.SvcStep allows, and a parent reads the exit status and stderr as its observation reading says; ", ref .isa, " covers the machine model and ", ref .loader, " the linked-to-loaded refinement"], none⟩⟩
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
  ⟨"P_memory_ssa", `Concrete.Premises.P_memory_ssa, `Concrete.Premises.registeredMemorySSA_refines⟩
]

/-- A theorem composed from registered edge theorems, the proposition it proves, and
the trust boundaries that remain open beyond its conclusion. -/
structure ComposedTheorem where
  id : String
  proposition : Lean.Name
  theoremName : Lean.Name
  scope : Prose
  /-- The step between the theorem's conclusion and the artifact a user runs. -/
  image : Prose
  /-- The Lean statement of that step. -/
  imageStatement : Lean.Name
  /-- The theorem proving that step under the named premises it states. -/
  imageTheorem : Lean.Name
  /-- Catalog premises that stay open between the conclusion and the running image. -/
  openBeyond : List Key

/-- What covers the LLVM output `concrete build` writes, shared verbatim by the composed
theorem's scope and the build-route line. -/
def llvmCoverage : Prose :=
  ["on LLVM profiles the registered edges before emit are validated, Concrete.Premises.emit_sound_of_registered_print covers the registered LLVM emitter at its exact output, the LLVMInput carrier, conditionally on ", ref .llvmPrinter, " (", .decl `Concrete.Premises.P_registered_print, ", through Concrete.Backend.ValidateEmit.emit_sound_llvm_of_print), and no theorem composes the source-to-LLVM run under ", ref .llvmPrinter, " (ISS-0156)"]

/-- What `concrete build` writes on LCB profiles and what the composed theorem covers of it, shared
verbatim by the composed theorem's scope and the build-route line. -/
def lcbCoverage : Prose :=
  "on LCB profiles concrete build writes lcb_body.s, the assembly EmitLCB.assemble produces from the registered output's body, and lcb_rt.ssa, the output's runtime-input bytes; slice0_source_to_lcb concludes refinement by that output as the LCBInput carrier (Concrete.Driver.finish_lcb_ran, Concrete.Driver.run_refines), not by those files, and relating that output to the native image is Concrete.Premises.Slice0LCBImage, proved under the named LCB-path premises (Concrete.Slice0EndToEnd.registered_lcb_image)"

def composed : List ComposedTheorem := [
  ⟨"slice0_source_to_lcb", `Concrete.Premises.Slice0SourceToLCB,
    `Concrete.Slice0EndToEnd.registered_refines,
    (["both Slice 0 routes of the reference registry bundle Concrete.Slice0EndToEnd.passes on LCB profiles: source safety and behavioral refinement by the emitted LCB output, with the run's success as the theorem's only hypothesis; Concrete.Driver.bytes_refines restates it from the bytes concrete build reads (Concrete.Driver.BuildBytes: the SOURCE argument, Concrete.toml or its absence, and the source file), with path admission, the manifest's resolution and the single-file project inside the proof (Concrete.Driver.BuildBytes.run_ok); applying it to the run the installed concrete executable performs relies on ", .premise .leanKernel, ", ", .premise .leanCompiler, " and ", .premise .leanRuntime, ". concrete build runs the checked route of this bundle (Concrete.Driver.production_eq): "] : Prose) ++ lcbCoverage ++ ([". It does not cover the LLVM output concrete build writes: "] : Prose) ++ llvmCoverage ++ ([". LCBInput.Execution observes only returns and traps (Concrete.Slice0EndToEnd.lcbResult_ne_resourceExhausted), so its model cannot express resource exhaustion: the proof shows only that the Memory execution matched to a terminating LCB execution does not end in .resourceExhausted (Concrete.Slice0EndToEnd.LowersMemory.refines_through), and it does not establish ReferenceSSA.NoMemoryResourceExhaustion for the intermediate Memory program"] : Prose),
    ["the native image of every build whose handoff consumes the registered LCB output exactly (Concrete.Premises.RegistryLCBHandoffs: pinned revision and compiler identity, body assembly, runtime lowering of its runtime input, both assemblers, the ordered link to the image) refines that output under the LCB-path premises at it (Concrete.Premises.RegistryLCBPremises), on every successful registry run: its process prefixes are safe under the launch conditions, its maximal runs refine the output's under the run conditions, and it observes something under the run conditions when the output does; the handoff's assembly validates the body job, so the selected body premise applies (Concrete.Chain.lcb_outputImage). Concrete.Native.lcb_handoffs supplies that handoff from an accepted trace of the build plan, which ", ref .buildOrchestration, " binds to the build's actual invocations. The verifier's reference registry registers aarch64-linux only (Concrete.ImageTheorem.nativeReference); for an image the final-image checker accepts, an image-validated claim (Concrete.Certificate.ImageBindingReplays), which concrete build does not produce, gives the image step's source-to-image correspondence at the image's stack demand, and Concrete.NativeImage.Arm64Claim.decodedPremises proves from such a claim the conclusions of the fields decoder, decodedExecution and decodedLiveness of Concrete.ImageTheorem.ImagePremises over the aarch64-linux policy's models; the receipt of such a binding lists the premises Concrete.Certificate.ImageClaim.openPremises returns for it, and each premise line above states its image-receipt status; no native reference is registered for the other targets (ISS-0159)"],
    `Concrete.Premises.Slice0LCBImage,
    `Concrete.Slice0EndToEnd.registered_lcb_image,
    ([.lcbNative, .lcbCompatibility, .runtimeLowering, .assembler, .linkInputs, .linker, .decoder,
      .loader, .runtime, .trapRendering, .imageStack, .stackProvision, .launch, .osLiveness,
      .stderrProgress, .isa, .processFidelity, .buildOrchestration, .digestBinding].map Key.image ++
      [.leanKernel, .leanCompiler, .leanRuntime, .outputDirectoryExclusive])⟩
]

/-- Publication runs on POSIX paths, with aliases recorded by the filesystem interpreter. -/
def outputPathComponents (path : System.FilePath) : List String :=
  (List.splitOnPTR (· == '/') path.toString.toList).filterMap fun part =>
    if part.isEmpty then none else some (String.ofList part)

/-- Other processes leave the resolved destination's entry and tree and its resolved
ancestors' entries unchanged from the start of destination resolution until rename or cleanup returns.
The same protection applies to the owned stage from acquisition. `changed` records edits
to individual entries by their resolved names. On volumes such as case-insensitive APFS,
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
    ["an AArch64 processor running a Linux process at EL0 executes each instruction word in Concrete.NativeImage.Arm64Fidelity.inSubset of the reachable forms of the slice-0 aarch64-linux corpus census (decided by encoding fields, without the vendored decoder) as the inst rule of Concrete.NativeImage.Arm64Svc.Step does with the vendored DeepMind model (Arm64.decode gives an instruction in the checked domain, then Arm64.execInstWithSvc Arm64.noSyscalls), on X0-X30, SP, PC and NZCV (Concrete.NativeImage.Arm64Fidelity.observe) and the memory bytes the instruction reads and writes, from every state where the processor does not fault; it covers neither the exception and udf classes (the svc #0 and UDF rules of Arm64Svc.Step, the process model), nor logical immediates with a non-canonical rotation (Arm64Fidelity.nonCanonicalRotation: legal encodings the vendored decoder refuses, a recorded disagreement), nor faults, other registers, other state or encoding classes Arm64Fidelity.allocated does not vet; Concrete.ImageTheorem.nativeReference registers the aarch64-linux machine (Concrete.NativeImage.Arm64ProcessLink.machine, whose steps are Concrete.NativeImage.Arm64Process.step over Arm64Svc.Step), so this premise is the ISA half of ", ref .isa, " for that target; R-0746's hardware conformance runs qualify it only on the vectors and corpus images they execute"], none⟩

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

/-- The id of the premise a key names: the only text a premise reference renders as. -/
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

/-- The text a piece of prose renders as. A premise reference renders as the premise's id, a
declaration as its full name, free text as itself: every renderer of catalog prose prints it through
this function, so what prose says of a premise is its id and nothing else. -/
def Prose.Part.render : Prose.Part → String
  | .text s => s
  | .premise key => key.id
  | .decl name => toString name

/-- The text prose renders as (`Prose.Part.render`). -/
def Prose.render (prose : Prose) : String := String.join (prose.map Prose.Part.render)

/-- The declarations prose names (`Prose.Part.decl`); the premise catalog gate resolves each. -/
def Prose.decls (prose : Prose) : List Lean.Name :=
  prose.filterMap fun | .decl name => some name | _ => none

/-- The premise-status vocabulary, lowercase stems: free prose containing one, in any case, is
refused (`textRefusals`). A true sentence that needs such a word states instead what a theorem
proves, by its Lean name; a premise's status is printed only at the positions the gates compute
and compare by equality. The one list both gates use (`scripts/checks/compiler/premise_catalog.lean`,
`ConcreteChecks.TrustReport.gate`). -/
def statusWords : List String :=
  ["retire", "discharg", "not needed", "no longer needed", "continuing", "closed by", "superseded",
    "obsolete", "resolved", "eliminated", "covered by"]

/-- Every id the catalog defines: the active premises, the stage discharges and the retired ids. -/
def catalogIds : List String :=
  all.map (·.id) ++ discharges.map (·.id) ++ retiredIds

/-- Whether `text` contains a literal premise id: `P_` followed by a letter or digit, where the `P`
starts an identifier or a component of a dotted name (it does not follow a letter, a digit or `_`). -/
def literalPremiseId (text : String) : Bool :=
  let identifier (c : Char) := c.isAlphanum || c == '_'
  let rec go : List Char → Bool
    | before :: 'P' :: '_' :: after :: rest =>
      (!identifier before && after.isAlphanum) || go ('P' :: '_' :: after :: rest)
    | _ :: rest => go rest
    | [] => false
  go (' ' :: text.toList)

/-- The status words (`statusWords`) `text` contains, in any case, one reason each. -/
def statusRefusals (text : String) : List String :=
  let lower := text.toLower
  (statusWords.filter fun word => (lower.splitOn word).length > 1).map
    fun word => s!"status word {repr word}"

/-- The premise ids `text` names as free text, one reason each: a literal premise id
(`literalPremiseId`) or a catalog id (`catalogIds`). -/
def idRefusals (text : String) : List String :=
  (if literalPremiseId text then ["a literal premise id"] else []) ++
    (catalogIds.filter fun id => (text.splitOn id).length > 1).map (fun id => s!"catalog id {id}")

/-- Why the free text `text` is refused (`statusRefusals`, `idRefusals`). Empty when `text` may be
printed. -/
def textRefusals (text : String) : List String :=
  statusRefusals text ++ idRefusals text

/-- Prose's free text with each typed part replaced by one space: adjacent text parts join, so a
premise id split across them is still found, and a typed part never joins the text around it. -/
def Prose.freeText (prose : Prose) : String :=
  String.join (prose.map fun | .text s => s | _ => " ")

/-- Why prose is refused: a status word anywhere in what it renders as (`statusRefusals` of
`Prose.render`, so a word split across parts is found), or a premise id in its free text
(`idRefusals` of `Prose.freeText`; a premise reference is typed and renders as its id). -/
def Prose.refusals (prose : Prose) : List String :=
  statusRefusals prose.render ++ idRefusals prose.freeText

/-- The composed theorem's line in `concrete facts`. -/
def ComposedTheorem.line (entry : ComposedTheorem) : String :=
  s!"composed {entry.id} proved by {entry.theoremName} :: {entry.scope.render}; image step: {entry.image.render} [{entry.imageStatement} proved by {entry.imageTheorem}]; open beyond its conclusion: {", ".intercalate (entry.openBeyond.map Key.id)}"

end Concrete.Premises

namespace Concrete.ImageTheorem

def ExternalPremise.name (p : ExternalPremise) : String :=
  (Concrete.Premises.image p).name

/-- The driver-attested image assumptions are selected from the catalog by build path. -/
def LoweringPath.premises (path : LoweringPath) : List ExternalPremise :=
  Concrete.Premises.external.filter fun p => (Concrete.Premises.image p).paths.contains path

end Concrete.ImageTheorem
