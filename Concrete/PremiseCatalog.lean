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

/-- The kinds of receipt a native build's premises are stated for: a driver-attested receipt (the
image bound by the build's handoff, what `concrete build` writes) and the two image-validated
claims (`Concrete.Certificate.ImageClaim`: conditional stack and proved stack). -/
inductive ReceiptKind where
  | driverAttested | conditionalStack | provedStack
  deriving DecidableEq, Repr

def ReceiptKind.all : List ReceiptKind := [.driverAttested, .conditionalStack, .provedStack]

def ReceiptKind.name : ReceiptKind → String
  | .driverAttested => "driver-attested"
  | .conditionalStack => "conditional-stack image-validated"
  | .provedStack => "proved-stack image-validated"

/-- Where a premise stands on one receipt kind. It is derived from the kind's contract (what a
valid receipt of the kind certifies, `ReceiptKind.Contract`, `Concrete/Evidence/ReceiptContracts.lean`):
the premise catalog gate (`scripts/checks/compiler/premise_catalog.lean`) computes, for each
premise, whether one of the Lean propositions that state it (`Premise.propositions`) occurs in the
hypotheses of one of the contract's conjuncts, or is the conclusion of one, and requires
`Premise.status` to be exactly what that computation gives. -/
inductive Status where
  /-- A conjunct of the kind's contract takes the premise in a hypothesis: it stays a premise of
  the receipt. A premise no Lean proposition states is open on every kind. -/
  | open
  /-- The theorem, named, that proves a conjunct of the kind's contract concluding the premise's
  proposition without taking the premise. -/
  | discharged (theoremName : Lean.Name)
  /-- No conjunct of the kind's contract takes the premise or concludes it. -/
  | notNeeded
  /-- No conjunct of the kind's contract takes the premise or concludes it, and the roadmap row
  retired it for the kind. -/
  | retired (row : String)
  deriving DecidableEq, Repr

def Status.render : Status → String
  | .open => "open"
  | .discharged theoremName => s!"discharged by {theoremName}"
  | .notNeeded => "not needed"
  | .retired row => s!"retired by {row}"

structure Premise where
  id : String
  trust : Trust
  /-- The roadmap rows that track work on the premise, with their scope: ownership, never a status
  (`Premise.status` is the status). `none` when no row does. -/
  tracking : Option String
  locations : List Location
  statement : String
  stageProposition : Option Lean.Name := none
  /-- The Lean propositions that state the premise: definitions whose values are propositions, and
  proof fields of propositional structures, each also a located declaration. The status on each
  receipt kind is derived from where they occur in the kind's contract (`ReceiptKind.Contract`). Empty when no
  Lean proposition states the premise (the fidelity of a model to the machine or operating system,
  the Lean toolchain, collision resistance): such a premise is open on every kind. -/
  propositions : List Lean.Name := []
  /-- The receipt kinds on which a roadmap row retired the premise, with that row. -/
  retired : List (ReceiptKind × String) := []
  /-- The receipt kinds, besides those `ImagePremiseUse` settles for an image premise, on which no
  conjunct of the kind's contract takes the premise. -/
  notNeeded : List ReceiptKind := []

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
    ⟨"P_print", .implementation, none,
    [.declaration `Concrete.Interfaces.P_print,
      .declaration `Concrete.Premises.P_registered_print,
      .declaration `Concrete.Premises.registered_print_iff_emit],
    "for ProgramSafe BIR, the opaque llvmBehaviors on LLVMInput.packageBytes (both modules with profile target headers) match terminating observations and divergent traces and exclude wrong behavior", some `Concrete.Premises.P_registered_print, [`Concrete.Premises.P_registered_print], [], []⟩⟩
  | .llvmModuleWellFormed => ⟨"LLVM module well-formedness", [.llvm], .notNeededForCheckedImage,
    ⟨"P_llvm_module_wf", .implementation, none,
    [.declaration `Concrete.Premises.RegistryLLVMWellFormed],
    "the two LLVM modules concrete build writes for a registered output (LLVMInput.bytesAt) are well formed in the native LLVM model, the antecedent of P_toolchain[llvm]; P_print does not establish it", none, [`Concrete.Premises.RegistryLLVMWellFormed], [], []⟩⟩
  | .llvmModuleSemantics => ⟨"LLVM module semantics", [.llvm], .notNeededForCheckedImage,
    ⟨"P_llvm_module_semantics", .implementation, none,
    [.declaration `Concrete.Premises.RegistryLLVMModuleBehaviors],
    "the native LLVM module model on the exact module pair behaves only as P_print's opaque llvmBehaviors interprets LLVMInput.packageBytes: finite executions are safe, permitted and prefixes of interpreted behaviors, terminations and divergences are interpreted ones, and a stuck execution is the interpreted wrong behavior", none, [`Concrete.Premises.RegistryLLVMModuleBehaviors], [], []⟩⟩
  | .llvmObject => ⟨"LLVM object compilation", [.llvm], .notNeededForCheckedImage,
    ⟨"P_toolchain[llvm]", .toolchain, none,
    [.declaration `Concrete.Premises.RegistryLLVMPremises],
    "given P_llvm_module_wf, compiling both LLVM inputs preserves behavior in their ordered object pair", none, [`Concrete.Premises.RegistryLLVMPremises], [], []⟩⟩
  | .lcbNative => ⟨"LCB verified native lowering", [.lcbVerified], .notNeededForCheckedImage,
    ⟨"P_lcb_native", .toolchain, some "LP0 / R-0505",
    [.declaration `Concrete.Premises.RegistryLCBPremises],
    "LCB native lowering including MIR-to-assembly preserves behavior", none, [`Concrete.Premises.RegistryLCBPremises], [], []⟩⟩
  | .lcbCompatibility => ⟨"LCB Linux compatibility lowering", [.lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_lcb_compatibility", .toolchain, none,
    [.declaration `Concrete.Premises.RegistryLCBPremises],
    "the Linux compatibility path preserves behavior", none, [`Concrete.Premises.RegistryLCBPremises], [], []⟩⟩
  | .runtimeLowering => ⟨"LCB runtime lowering", [.lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_lcb_runtime_lowering", .toolchain, some "R-0621",
    [.declaration `Concrete.Premises.RegistryLCBPremises],
    "lowering the LCB runtime input to assembly preserves behavior", none, [`Concrete.Premises.RegistryLCBPremises], [], []⟩⟩
  | .assembler => ⟨"assembler", [.lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_assembler", .toolchain, some "R-0517 / R-0754 (aarch64-linux) / R-0505 (later targets)",
    [.declaration `Concrete.Premises.RegistryLCBPremises],
    "assembling the LCB body and runtime preserves behavior", none, [`Concrete.Premises.RegistryLCBPremises], [], []⟩⟩
  | .linkInputs => ⟨"driver-resolved linker inputs", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_link_inputs", .toolchain, some "R-0517 / R-0754 (aarch64-linux) / R-0505 (later targets)",
    [.declaration `Concrete.Premises.RegistryLLVMPremises, .declaration `Concrete.Premises.RegistryLCBPremises],
    "the driver-resolved link inputs preserve the behavior of the backend objects", none, [`Concrete.Premises.RegistryLLVMPremises, `Concrete.Premises.RegistryLCBPremises], [], []⟩⟩
  | .linker => ⟨"linker", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_linker", .toolchain, some "R-0517 / R-0754 (aarch64-linux) / R-0505 (later targets)",
    [.declaration `Concrete.ImageTheorem.ImagePremises.linker],
    "linking the resolved inputs into the exact image preserves behavior", none, [`Concrete.ImageTheorem.ImagePremises.linker], [], []⟩⟩
  | .decoder => ⟨"exact image decoding", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_image_decode", .implementation, some "R-0754 (aarch64-linux) / R-0505 (later targets)",
    [.declaration `Concrete.ImageTheorem.ImagePremises.decoder,
      .declaration `Concrete.ImageTheorem.ImagePremises.decodedExecution,
      .declaration `Concrete.ImageTheorem.ImagePremises.decodedLiveness],
    "decoding the final image succeeds and the process follows the decoded execution with liveness", none, [`Concrete.ImageTheorem.ImagePremises.decoder, `Concrete.ImageTheorem.ImagePremises.decodedExecution, `Concrete.ImageTheorem.ImagePremises.decodedLiveness], [], []⟩⟩
  -- `P_loader` is the modeled refinement from the `linked` view to the `loaded` view
  -- (`ImagePremises.loader`). The checked replay proves correctness over the reference's
  -- `platform.process` (`NativeModels.process`), not over `loaded`, so the image-validated
  -- receipt's theorem (`Certificate.ValidatedReceiptChecks.sourceImageObservations`) does not take
  -- it and the premise catalog gate derives it not needed there, as it does `P_linker` and `P_rt`.
  -- The fidelity of `platform.process` (for aarch64-linux, its loading rule, initial state,
  -- system-call model and observation reading) to real OS execution is `P_process_fidelity` below,
  -- distinct from `P_isa` (the machine model); no production receipt is image-validated today.
  | .loader => ⟨"loader", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_loader", .environment, some "R-0754 (aarch64-linux) / R-0505 (later targets)",
    [.declaration `Concrete.ImageTheorem.ImagePremises.loader],
    "loading the exact image for an admitted launch with adequate stack preserves behavior", none, [`Concrete.ImageTheorem.ImagePremises.loader], [], []⟩⟩
  | .runtime => ⟨"runtime", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_rt", .implementation, some "R-0621",
    [.declaration `Concrete.ImageTheorem.ImagePremises.runtimeSafety, .declaration `Concrete.ImageTheorem.ImagePremises.runtime],
    "the runtime entry preserves behavior for finite prefixes and maximal runs", none, [`Concrete.ImageTheorem.ImagePremises.runtimeSafety, `Concrete.ImageTheorem.ImagePremises.runtime], [], []⟩⟩
  | .trapRendering => ⟨"trap rendering", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_trap_site", .implementation, some "R-0621",
    [.declaration `Concrete.ImageTheorem.ImagePremises.trapRenderingSafety, .declaration `Concrete.ImageTheorem.ImagePremises.trapRendering],
    "the runtime renders the specified trap and stderr observation", none, [`Concrete.ImageTheorem.ImagePremises.trapRenderingSafety, `Concrete.ImageTheorem.ImagePremises.trapRendering], [], []⟩⟩
  | .imageStack => ⟨"image stack budget", [.llvm, .lcbVerified, .lcbCompatibility], .dischargedByStackProof
      `Concrete.ImageTheorem.ImageStackAdequate `Concrete.Certificate.ImageClaim.checkedStackAdequate,
    ⟨"P_image_stack", .environment, some "R-0754 (aarch64-linux) / R-0505 (later targets)",
    [.declaration `Concrete.ImageTheorem.ImageStackAdequate, .declaration `Concrete.ImageTheorem.LaunchReady,
      .declaration `Concrete.ImageTheorem.TargetReference.stackDemand],
    "the exact image's stack demand, which the target's checker determines from the image bytes (Concrete.ImageTheorem.TargetReference.stackDemand; for aarch64-linux the window of the certificate the final-image checker computes from the bytes, when it accepts that certificate), is within its target profile's byte bound and every admitted launch of the image provides it; readiness (LaunchReady, RunReady) asks each launch for that demand, and the proved-stack replay establishes the premise for all admitted launches", none, [`Concrete.ImageTheorem.ImageStackAdequate, `Concrete.ImageTheorem.LaunchReady], [], []⟩⟩
  | .stackProvision => ⟨"stack provisioning", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_stack_provision", .environment, none,
    [.declaration `Concrete.NativeImage.LinuxEntry.StackProvision,
      .declaration `Concrete.NativeImage.LinuxEntry.mappingLow, .declaration `Concrete.ImageTheorem.LaunchReady],
    "the stack mapping at an aarch64-linux image's first instruction (setup_arg_pages' stack_expand, clamped by RLIMIT_STACK, grown to the stack pointer's page by create_elf_tables) reaches the image's stack demand below the entry stack pointer; it depends on the stack rlimit and the sizes of the strings and the initial frame, which the image does not determine, so the proved-stack claim never discharges it", none, [`Concrete.NativeImage.LinuxEntry.StackProvision, `Concrete.ImageTheorem.LaunchReady], [], []⟩⟩
  | .launch => ⟨"launch admission", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_launch", .environment, none,
    [.declaration `Concrete.ImageTheorem.LaunchReady],
    "the OS admits the launch of the exact image", none, [`Concrete.ImageTheorem.LaunchReady], [], []⟩⟩
  | .osLiveness => ⟨"OS liveness", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_live", .environment, none,
    [.declaration `Concrete.ImageTheorem.RunReady, .declaration `Concrete.ImageTheorem.ImagePremises.liveness],
    "the OS schedules the launch and a safe nondiverging execution reaches an observation", none, [`Concrete.ImageTheorem.RunReady, `Concrete.ImageTheorem.ImagePremises.liveness], [], []⟩⟩
  | .stderrProgress => ⟨"stderr and exit progress", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_stderr_exit", .environment, none,
    [.declaration `Concrete.ImageTheorem.RunReady, .declaration `Concrete.NativeImage.Arm64Run.StderrReady],
    "the stderrAndExitAvailable conjunct of Concrete.ImageTheorem.RunReady, the selected native models' predicate on the exact image and launch environment; separately, Concrete.NativeImage.Arm64Run.StderrReady, a page-size-indexed predicate on pairs of aarch64-linux machine states stated only in its documentation, restricts the executions that the aarch64-linux model's run controls stated with Runs, EveryReadyRun, ReadyPossible, ReadyStuck or ReadyVia in ConcreteChecks.NativeImage.RunControls quantify over or exhibit, not those of its controls stated with Possible or PossibleVia (the SIGPIPE and errno outcomes, over unrestricted steps); for the registered aarch64-linux process (Concrete.NativeImage.Arm64Process.process) the two coincide: under Concrete.ImageTheorem.aarch64LinuxPolicy, stderrAndExitAvailable holds of an environment whose stderr accepts writes, and every step of the process in such an environment satisfies Concrete.NativeImage.Arm64Run.StderrReady", none, [`Concrete.ImageTheorem.RunReady, `Concrete.NativeImage.Arm64Run.StderrReady], [], []⟩⟩
  | .isa => ⟨"target ISA model", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_isa", .environment, some "R-0746 (qualifies its aarch64-linux ISA half P_isa_aarch64 without retiring it)",
    [.declaration `Concrete.ImageTheorem.TargetReference.machine],
    "the selected machine model agrees with the target ISA and hardware", none, [], [], []⟩⟩
  | .processFidelity => ⟨"process model fidelity", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_process_fidelity", .environment, none,
    [.declaration `Concrete.ImageTheorem.TargetReference.process,
      .declaration `Concrete.NativeImage.Arm64Process.process],
    "the registered process specification admits every behavior the operating system exhibits for the exact image and an admitted launch: for aarch64-linux (Concrete.NativeImage.Arm64Process.process), Linux loads the image's PT_LOAD rows and builds the initial stack as its loading rule and initial state say, its system calls behave as Concrete.NativeImage.Arm64Svc.SvcStep allows, and a parent reads the exit status and stderr as its observation reading says; P_isa covers the machine model and P_loader the linked-to-loaded refinement", none, [], [], []⟩⟩
  | .buildOrchestration => ⟨"build orchestration", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_build_orchestration", .implementation, some "LP0 / R-0505",
    [.declaration `Concrete.Native.run, .declaration `Concrete.Native.buildSelection,
      .declaration `Concrete.Native.Publication.publishNew, .declaration `Concrete.NativePolicy.verifyFiles,
      .declaration `Concrete.ImageTheorem.ToolResolver,
      .declaration `Concrete.NativePolicy.AuthorizedJob.start,
      .declaration `Concrete.NativePolicy.AuthorizedJob.spawnArgs_dispatch,
      .declaration `Concrete.Native.run_spawns_authorized],
    "the Lean runner records the actual native invocations and bytes; accepted traces establish the exact build handoffs (Concrete.Native.llvm_handoffs, Concrete.Native.lcb_handoffs); every child-process start by either pinned CLI, including at startup, dispatches an exact policy-authorized job through Concrete.NativePolicy.AuthorizedJob.start. The audit checks for accidental process creation and dynamic loading by exhaustively scanning linked project and dependency modules and their initializer records. It follows sysroot IR from references and trusts startup code in the sysroot archives. The linked binary and adversarial repository code are outside the audit evidence. Pin reads assume store paths are not replaced during the build. Replacement or a stalled filesystem can make the sweep wait. Acceptance still requires the digest of the bytes read to match the pin.", none, [], [], []⟩⟩
  | .digestBinding => ⟨"digest binding", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_digest_binding", .implementation, none,
    [.declaration `Concrete.Evidence.Digest.sha, .declaration `Concrete.Evidence.Digest.binding,
      .declaration `Concrete.Evidence.Sha256Collision, .declaration `Concrete.Native.check,
      .declaration `Concrete.Native.Trace.inventory],
    "digest-based replay and published inventories rely on collision resistance over canonical, domain-specific inputs: every evidence check is the fail-closed equation Concrete.Evidence.Digest.sha d payload = some recorded, and Concrete.Evidence.Digest.binding reduces two checked payloads with equal digests to equal domains and payloads unless Concrete.Evidence.Sha256Collision holds", none, [], [], []⟩⟩

/-- Enumerate the typed cases using Lean's constructor indices. The coverage
gate checks the upper bound against the inductive declaration. -/
def external : List ExternalPremise :=
  (List.range (ExternalPremise.digestBinding.ctorIdx + 1)).map ExternalPremise.ofNat

/-- A premise's status on a receipt kind, the one field every rendering of the catalog prints (the
build receipt, `concrete facts`, the stage-interface table and the trust report): a retirement the
catalog records for the kind; otherwise, on an image-validated kind, what the image-validated claim
does with an image premise (`ImagePremiseUse`, from which `Concrete.Certificate.ImageClaim.openPremises`
selects the receipt's open premises); otherwise not needed on the kinds `notNeeded` lists, and open.
The premise catalog gate requires it to equal the status it derives from the kind's registered
theorems. -/
def Premise.status (p : Premise) (kind : ReceiptKind) : Status :=
  match p.retired.lookup kind with
  | some row => .retired row
  | none =>
    let use := (external.find? fun key => (image key).premise.id == p.id).map fun key => (image key).use
    match kind, use with
    | .provedStack, some (.dischargedByStackProof _ theoremName) => .discharged theoremName
    | .conditionalStack, some .notNeededForCheckedImage | .provedStack, some .notNeededForCheckedImage =>
      .notNeeded
    | _, _ => if p.notNeeded.contains kind then .notNeeded else .open

/-- The receipt kinds `kinds` as one phrase. -/
private def ReceiptKind.phrase (kinds : List ReceiptKind) : String :=
  if kinds == ReceiptKind.all then "every receipt"
  else if kinds == [.conditionalStack, .provedStack] then "image-validated receipts"
  else " and ".intercalate (kinds.map ReceiptKind.name) ++ " receipts"

/-- The status on every receipt kind, kinds of equal status grouped in `ReceiptKind.all` order. -/
def Premise.statusText (p : Premise) : String :=
  let statuses := (ReceiptKind.all.map (p.status ·)).eraseDups
  "; ".intercalate (statuses.map fun status =>
    s!"{status.render} on {ReceiptKind.phrase (ReceiptKind.all.filter (p.status · == status))}")

/-- The status, then the roadmap rows that track the premise (`tracking`), never worded as a
status. -/
def Premise.disposition (p : Premise) : String :=
  p.statusText ++ (p.tracking.map (s!"; tracked by {·}")).getD ""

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
  scope : String
  /-- The step between the theorem's conclusion and the artifact a user runs. -/
  image : String
  /-- The Lean statement of that step. -/
  imageStatement : Lean.Name
  /-- The theorem proving that step under the named premises it states. -/
  imageTheorem : Lean.Name
  /-- Catalog premises that stay open between the conclusion and the running image. -/
  openBeyond : List String

/-- What covers the LLVM output `concrete build` writes, shared verbatim by the composed
theorem's scope, the build-route line and `Concrete/README.md`. -/
def llvmCoverage : String :=
  "on LLVM profiles the registered edges before emit are validated, Concrete.Premises.emit_sound_of_registered_print covers the registered LLVM emitter at its exact output, the LLVMInput carrier, conditionally on P_print (Concrete.Premises.P_registered_print, through Concrete.Backend.ValidateEmit.emit_sound_llvm_of_print), and no theorem composes the source-to-LLVM run under P_print (ISS-0156)"

/-- What `concrete build` writes on LCB profiles and what the composed theorem covers of it, shared
verbatim by the composed theorem's scope and the build-route line. -/
def lcbCoverage : String :=
  "on LCB profiles concrete build writes lcb_body.s, the assembly EmitLCB.assemble produces from the registered output's body, and lcb_rt.ssa, the output's runtime-input bytes; slice0_source_to_lcb concludes refinement by that output as the LCBInput carrier (Concrete.Driver.finish_lcb_ran, Concrete.Driver.run_refines), not by those files, and relating that output to the native image is Concrete.Premises.Slice0LCBImage, proved under the named LCB-path premises (Concrete.Slice0EndToEnd.registered_lcb_image)"

def composed : List ComposedTheorem := [
  ⟨"slice0_source_to_lcb", `Concrete.Premises.Slice0SourceToLCB,
    `Concrete.Slice0EndToEnd.registered_refines,
    s!"both Slice 0 routes of the reference registry bundle Concrete.Slice0EndToEnd.passes on LCB profiles: source safety and behavioral refinement by the emitted LCB output, with the run's success as the theorem's only hypothesis; Concrete.Driver.bytes_refines restates it from the bytes concrete build reads (Concrete.Driver.BuildBytes: the SOURCE argument, Concrete.toml or its absence, and the source file), with path admission, the manifest's resolution and the single-file project inside the proof (Concrete.Driver.BuildBytes.run_ok); applying it to the run the installed concrete executable performs relies on P_lean_kernel, P_lean_compiler and P_lean_runtime. concrete build runs the checked route of this bundle (Concrete.Driver.production_eq): {lcbCoverage}. It does not cover the LLVM output concrete build writes: {llvmCoverage}. LCBInput.Execution observes only returns and traps (Concrete.Slice0EndToEnd.lcbResult_ne_resourceExhausted), so its model cannot express resource exhaustion: the proof shows only that the Memory execution matched to a terminating LCB execution does not end in .resourceExhausted (Concrete.Slice0EndToEnd.LowersMemory.refines_through), and it does not establish ReferenceSSA.NoMemoryResourceExhaustion for the intermediate Memory program",
    "the native image of every build whose handoff consumes the registered LCB output exactly (Concrete.Premises.RegistryLCBHandoffs: pinned revision and compiler identity, body assembly, runtime lowering of its runtime input, both assemblers, the ordered link to the image) refines that output under the LCB-path premises at it (Concrete.Premises.RegistryLCBPremises), on every successful registry run: its process prefixes are safe under the launch conditions, its maximal runs refine the output's under the run conditions, and it observes something under the run conditions when the output does; the handoff's assembly validates the body job, so the selected body premise applies (Concrete.Chain.lcb_outputImage). Concrete.Native.lcb_handoffs supplies that handoff from an accepted trace of the build plan, which P_build_orchestration binds to the build's actual invocations. The verifier's reference registry registers aarch64-linux only (Concrete.ImageTheorem.nativeReference); for an image the final-image checker accepts, an image-validated claim (Concrete.Certificate.ImageBindingReplays), which concrete build does not produce, gives the image step's source-to-image correspondence at the image's stack demand and discharges the decoded-process image premises (Concrete.NativeImage.Arm64Claim.decodedPremises), while the binding's open premises stay open (Concrete.Certificate.ImageClaim.openPremises on the LCB path: P_image_stack for a conditional-stack claim, P_stack_provision, P_launch, P_live, P_stderr_exit, P_isa, P_process_fidelity, P_build_orchestration, P_digest_binding); no native reference is registered for the other targets (ISS-0159)",
    `Concrete.Premises.Slice0LCBImage,
    `Concrete.Slice0EndToEnd.registered_lcb_image,
    ["P_lcb_native", "P_lcb_compatibility", "P_lcb_runtime_lowering", "P_assembler", "P_link_inputs",
      "P_linker", "P_image_decode", "P_loader", "P_rt", "P_trap_site", "P_image_stack",
      "P_stack_provision", "P_launch",
      "P_live", "P_stderr_exit", "P_isa", "P_process_fidelity", "P_build_orchestration",
      "P_digest_binding",
      "P_lean_kernel", "P_lean_compiler", "P_lean_runtime", "P_output_directory_exclusive"]⟩
]

def ComposedTheorem.line (entry : ComposedTheorem) : String :=
  s!"composed {entry.id} proved by {entry.theoremName} :: {entry.scope}; image step: {entry.image} [{entry.imageStatement} proved by {entry.imageTheorem}]; open beyond its conclusion: {", ".intercalate entry.openBeyond}"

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
  ⟨"P_output_directory_exclusive", .environment, none,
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
    "other processes preserve the resolved destination and its ancestor entries from destination resolution through rename or cleanup, and likewise the owned stage from acquisition, including edits through filesystem aliases", none, [`Concrete.Premises.P_output_directory_exclusive], [],
    [.conditionalStack, .provedStack]⟩

/-- The fidelity of the vendored DeepMind AArch64 model to the processor, on the instruction subset
the slice-0 corpus uses (stated in `Concrete/NativeImage/Arm64Fidelity.lean`'s header). Never proved;
R-0746's differential conformance testing qualifies it. -/
def isaAarch64 : Premise :=
  ⟨"P_isa_aarch64", .environment, some "R-0746 (qualifies it without retiring it)",
    [.declaration `Concrete.NativeImage.Arm64Fidelity.inSubset,
      .declaration `Concrete.NativeImage.Arm64Fidelity.allocated,
      .declaration `Concrete.NativeImage.Arm64Fidelity.logicalImmAllocated,
      .declaration `Concrete.NativeImage.Arm64Fidelity.nonCanonicalRotation,
      .declaration `Concrete.NativeImage.Arm64Fidelity.observe,
      .declaration `Concrete.NativeImage.Arm64Svc.Step,
      .declaration `Arm64.decode,
      .declaration `Arm64.execInstWithSvc],
    "an AArch64 processor running a Linux process at EL0 executes each instruction word in Concrete.NativeImage.Arm64Fidelity.inSubset of the reachable forms of the slice-0 aarch64-linux corpus census (decided by encoding fields, without the vendored decoder) as the inst rule of Concrete.NativeImage.Arm64Svc.Step does with the vendored DeepMind model (Arm64.decode gives an instruction in the checked domain, then Arm64.execInstWithSvc Arm64.noSyscalls), on X0-X30, SP, PC and NZCV (Concrete.NativeImage.Arm64Fidelity.observe) and the memory bytes the instruction reads and writes, from every state where the processor does not fault; it covers neither the exception and udf classes (the svc #0 and UDF rules of Arm64Svc.Step, the process model), nor logical immediates with a non-canonical rotation (Arm64Fidelity.nonCanonicalRotation: legal encodings the vendored decoder refuses, a recorded disagreement), nor faults, other registers, other state or encoding classes Arm64Fidelity.allocated does not vet; Concrete.ImageTheorem.nativeReference registers the aarch64-linux machine (Concrete.NativeImage.Arm64ProcessLink.machine, whose steps are Concrete.NativeImage.Arm64Process.step over Arm64Svc.Step), so this premise is the ISA half of P_isa for that target; R-0746's hardware conformance runs qualify it only on the vectors and corpus images they execute", none, [], [], []⟩

/-- Open trust boundaries for both Slice 0 build paths and the distributed tool. -/
def all : List Premise :=
  external.map (fun p => (image p).premise) ++ [
  isaAarch64,
  ⟨"P_lean_kernel", .implementation, none,
    [.external],
    "the Lean kernel checks the stated theorems correctly", none, [], [], []⟩,
  ⟨"P_lean_compiler", .toolchain, some "R-0521 / R-0552 (artifact correspondence)",
    [.external],
    "the pinned Lean compiler, its C emitter, headers, prebuilt sysroot archives, C compiler and linker faithfully build the concrete executable without introducing unmodeled process creation or dynamic loading; and the front-end fallback ban's one exception (ConcreteChecks.FrontendFallback.sealedAccesses, a finding for the next reseal): the one Array.get!InternalBorrowed call in each compiled declaration it pins by SHA-256 is the sealed table verifier's groups[a]! in factChecks or groups[n]! in Layout.cellChecks, whose indices Concrete.Driver.factChecks_bound and cellChecks_bound prove in bounds", none, [], [], []⟩,
  ⟨"P_lean_runtime", .environment, some "R-0521 / R-0552 (artifact correspondence)",
    [.external, .declaration `Concrete.Native.LeanRuntimePublication,
      .declaration `Concrete.Native.publicationIO_contract,
      .declaration `Concrete.Driver.BuildBytes.loadCli_reads],
    "the Lean runtime faithfully runs concrete, including executing IO.Process.output with AuthorizedJob.spawnArgs without unmodeled process creation or dynamic loading in startup or runtime libraries, the publication filesystem and stream effects in LeanRuntimePublication, complete successful readDir enumeration, and the input reads of concrete build: the SOURCE argument reaches Lean as the String whose UTF-8 encoding is the argument's bytes, and the canonical-path check, Concrete.Driver.Project.readManifest and IO.FS.readBinFile return the place and the current bytes of Concrete.toml (or its absence) and of the source file, unchanged between the reads (Concrete.Driver.BuildBytes.loadCli_reads takes only what the three reads returned as hypotheses; that those are the argument's and the files' bytes is this premise)", none, [], [], []⟩,
  outputDirectoryExclusive,
  ⟨"P_replay_identity", .environment, none,
    [.declaration `Concrete.Evidence.Replay.IdentityOf, .declaration `Concrete.Evidence.Replay.sound,
      .declaration `Concrete.Evidence.Replay.soundLLVM, .declaration `Concrete.Evidence.Replay.soundRefusal],
    "the compiler and specification digests a replay hands the kernel's checked terms (Concrete.Evidence.Replay.Environment) are Concrete.Evidence.Digest.sha of the build identity bytes of the pinned Concrete library in whose environment the kernel evaluates Concrete.Evidence.Replay.check, checkLLVM and checkRefusal, and its replay commands and execution-trust list are those of that replay environment; Concrete.Evidence.Replay.sound, soundLLVM and soundRefusal take this as the hypothesis Concrete.Evidence.Replay.IdentityOf", none, [`Concrete.Evidence.Replay.IdentityOf], [], [.conditionalStack, .provedStack]⟩
]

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

end Concrete.Premises

namespace Concrete.ImageTheorem

def ExternalPremise.name (p : ExternalPremise) : String :=
  (Concrete.Premises.image p).name

/-- The driver-attested image assumptions are selected from the catalog by build path. -/
def LoweringPath.premises (path : LoweringPath) : List ExternalPremise :=
  Concrete.Premises.external.filter fun p => (Concrete.Premises.image p).paths.contains path

end Concrete.ImageTheorem
