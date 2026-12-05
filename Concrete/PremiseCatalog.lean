/- The typed Slice 0 premise catalog shared by the image certificate and facts report. -/
namespace Concrete.ImageTheorem

inductive LoweringPath where
  | llvm
  | lcbVerified
  | lcbCompatibility
  deriving DecidableEq

inductive ExternalPremise where
  | llvmPrinter | llvmObject | lcbNative | lcbCompatibility | runtimeLowering
  | assembler | linkInputs | linker | decoder | loader | runtime | trapRendering
  | imageStack | launch | osLiveness | stderrProgress | isa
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

structure Premise where
  id : String
  trust : Trust
  retiredBy : String
  location : String
  statement : String
  stageProposition : Option Lean.Name := none

/-- The theorem and receipt share this exhaustive catalog of external image obligations. -/
structure ImagePremise where
  name : String
  paths : List LoweringPath
  premise : Premise

def image : ExternalPremise → ImagePremise
  | .llvmPrinter => ⟨"LLVM printer", [.llvm],
    ⟨"P_print_scalar", .implementation, "Continuing LLVM premise",
    "Concrete.ImageTheorem.LLVMPremises.printer",
    "on the checked BIR.WF scalar build, Driver.Launcher.renderedBytes (component then launcher) is well formed in the supplied LLVM model and Refines BIR, including finite-prefix safety and maximal refinement", none⟩⟩
  | .llvmObject => ⟨"LLVM object compilation", [.llvm],
    ⟨"P_toolchain[llvm]", .toolchain, "Continuing LLVM premise",
    "Concrete.ImageTheorem.LLVMPremises.toolchain",
    "compiling both LLVM inputs preserves behavior in their ordered object pair", none⟩⟩
  | .lcbNative => ⟨"LCB verified native lowering", [.lcbVerified],
    ⟨"P_lcb_native", .toolchain, "LP0 / R-0505",
    "Concrete.ImageTheorem.LCBPremises.nativeLowering",
    "LCB native lowering including MIR-to-assembly preserves behavior", none⟩⟩
  | .lcbCompatibility => ⟨"LCB Linux compatibility lowering", [.lcbCompatibility],
    ⟨"P_lcb_compatibility", .toolchain, "Continuing Linux compatibility premise",
    "Concrete.ImageTheorem.LCBPremises.compatibilityLowering",
    "the Linux compatibility path preserves behavior", none⟩⟩
  | .runtimeLowering => ⟨"LCB runtime lowering", [.lcbVerified, .lcbCompatibility],
    ⟨"P_lcb_runtime_lowering", .toolchain, "R-0621",
    "Concrete.ImageTheorem.LCBPremises.runtimeLowering",
    "lowering the LCB runtime input to assembly preserves behavior", none⟩⟩
  | .assembler => ⟨"assembler", [.lcbVerified, .lcbCompatibility],
    ⟨"P_assembler", .toolchain, "R-0517 / R-0505",
    "Concrete.ImageTheorem.LCBPremises.assembler",
    "assembling the LCB body and runtime preserves behavior", none⟩⟩
  | .linkInputs => ⟨"driver-resolved linker inputs", [.llvm, .lcbVerified, .lcbCompatibility],
    ⟨"P_link_inputs", .toolchain, "R-0517 / R-0505",
    "Concrete.ImageTheorem.LLVMPremises.resolveLinkInputs; Concrete.ImageTheorem.LCBPremises.resolveLinkInputs",
    "the driver-resolved link inputs preserve the behavior of the backend objects", none⟩⟩
  | .linker => ⟨"linker", [.llvm, .lcbVerified, .lcbCompatibility],
    ⟨"P_linker", .toolchain, "R-0517 / R-0505",
    "Concrete.ImageTheorem.ImagePremises.linker",
    "linking the resolved inputs into the exact image preserves behavior", none⟩⟩
  | .decoder => ⟨"exact image decoding", [.llvm, .lcbVerified, .lcbCompatibility],
    ⟨"P_image_decode", .implementation, "R-0505",
    "Concrete.ImageTheorem.ImagePremises.decoder, decodedExecution, decodedLiveness",
    "decoding the final image succeeds and the process follows the decoded execution with liveness", none⟩⟩
  | .loader => ⟨"loader", [.llvm, .lcbVerified, .lcbCompatibility],
    ⟨"P_loader", .environment, "R-0505",
    "Concrete.ImageTheorem.ImagePremises.loader",
    "loading the exact image for an admitted launch with adequate stack preserves behavior", none⟩⟩
  | .runtime => ⟨"runtime", [.llvm, .lcbVerified, .lcbCompatibility],
    ⟨"P_rt", .implementation, "R-0621",
    "Concrete.ImageTheorem.ImagePremises.runtimeSafety, runtime",
    "the runtime entry preserves behavior for finite prefixes and maximal runs", none⟩⟩
  | .trapRendering => ⟨"trap rendering", [.llvm, .lcbVerified, .lcbCompatibility],
    ⟨"P_trap_site", .implementation, "R-0621",
    "Concrete.ImageTheorem.ImagePremises.trapRenderingSafety, trapRendering",
    "the runtime renders the specified trap and stderr observation", none⟩⟩
  | .imageStack => ⟨"image stack budget", [.llvm, .lcbVerified, .lcbCompatibility],
    ⟨"P_image_stack", .environment, "R-0505",
    "Concrete.ImageTheorem.LaunchReady",
    "the launched image has adequate stack for its target profile", none⟩⟩
  | .launch => ⟨"launch admission", [.llvm, .lcbVerified, .lcbCompatibility],
    ⟨"P_launch", .environment, "Continuing environment premise",
    "Concrete.ImageTheorem.LaunchReady",
    "the OS admits the launch of the exact image", none⟩⟩
  | .osLiveness => ⟨"OS liveness", [.llvm, .lcbVerified, .lcbCompatibility],
    ⟨"P_live", .environment, "Continuing environment premise",
    "Concrete.ImageTheorem.RunReady; Concrete.ImageTheorem.ImagePremises.liveness",
    "the OS schedules the launch and a safe nondiverging execution reaches an observation", none⟩⟩
  | .stderrProgress => ⟨"stderr and exit progress", [.llvm, .lcbVerified, .lcbCompatibility],
    ⟨"P_stderr_exit", .environment, "Continuing environment premise",
    "Concrete.ImageTheorem.RunReady",
    "stderr writes and exit can make progress", none⟩⟩
  | .isa => ⟨"target ISA model", [.llvm, .lcbVerified, .lcbCompatibility],
    ⟨"P_isa", .environment, "R-0746",
    "Concrete.ImageTheorem.TargetReference.machine",
    "the selected machine model agrees with the target ISA and hardware", none⟩⟩

/-- Enumerate the typed cases using Lean's constructor indices. The coverage
gate checks the upper bound against the inductive declaration. -/
def external : List ExternalPremise :=
  (List.range (ExternalPremise.isa.ctorIdx + 1)).map ExternalPremise.ofNat

/-- Open trust boundaries for both Slice 0 build paths and the distributed tool. -/
def all : List Premise :=
  [⟨"P_source_core", .implementation, "R-0745",
    "Concrete.Premises.P_source_core; Concrete.Admission.prepareParsed_preservesLocated",
    "lift the existing located scalar preparation proof to BehaviorRefinement for the registered source-to-Core edge", some `Concrete.Premises.P_source_core⟩,
  ⟨"P_memory_ssa", .implementation, "R-0743 step 6",
    "Concrete.Premises.P_memory_ssa; Concrete.Interfaces.BuildsSSA",
    "the exact successful registered SSA output behaviorally refines its Memory input", some `Concrete.Premises.P_memory_ssa⟩,
  ⟨"P_print", .implementation, "Continuing LLVM premise",
    "Concrete.Interfaces.P_print, Concrete.Premises.P_registered_print",
    "for ProgramSafe BIR, the opaque llvmBehaviors on LLVMInput.packageBytes (both modules with profile target headers) match terminating observations and divergent traces and exclude wrong behavior", some `Concrete.Premises.P_registered_print⟩] ++
  external.map (fun p => (image p).premise) ++ [
  ⟨"P_build_orchestration", .implementation, "R-0743 step 6 / CLI integration",
    "Main.buildNative; scripts/checks/lib/slice0_native.sh; Concrete.ImageTheorem.ToolResolver",
    "the driver, Bash helper and tool resolution bind the actual invocations and retained inputs to the exact build handoffs", none⟩,
  ⟨"P_digest_binding", .implementation, "Continuing artifact identity premise",
    "Concrete.Certificate.Codec.hash; scripts/checks/lib/slice0_native.sh",
    "digest-based replay and published inventories rely on collision resistance over canonical, domain-specific inputs", none⟩,
  ⟨"P_lean_kernel", .implementation, "Continuing proof-checking trust",
    "Lean kernel; Concrete.Premises.report records theorem axiom closure",
    "the Lean kernel checks the stated theorems correctly", none⟩,
  ⟨"P_lean_compiler", .toolchain, "R-0521 / R-0552 (artifact correspondence)",
    "Concrete.Premises.all (execution assumption)",
    "the pinned Lean compiler and its native toolchain faithfully build the concrete executable", none⟩,
  ⟨"P_lean_runtime", .environment, "R-0521 / R-0552 (artifact correspondence)",
    "Concrete.Premises.all (execution assumption)",
    "the Lean runtime faithfully runs concrete, including its IO", none⟩
]

end Concrete.Premises

namespace Concrete.ImageTheorem

def ExternalPremise.name (p : ExternalPremise) : String :=
  (Concrete.Premises.image p).name

def ExternalPremise.disposition (p : ExternalPremise) : String :=
  (Concrete.Premises.image p).premise.retiredBy

/-- The residual image assumptions are selected from the catalog by build path. -/
def LoweringPath.premises (path : LoweringPath) : List ExternalPremise :=
  Concrete.Premises.external.filter fun p => (Concrete.Premises.image p).paths.contains path

end Concrete.ImageTheorem
