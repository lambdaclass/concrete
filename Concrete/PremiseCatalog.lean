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

structure Premise where
  id : String
  trust : Trust
  retiredBy : String
  locations : List Location
  statement : String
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
    ⟨"P_print_scalar", .implementation, "Continuing LLVM premise",
    [.declaration `Concrete.ImageTheorem.LLVMPremises.printer],
    "on the checked BIR.WF scalar build, Driver.Launcher.renderedBytes (component then launcher) is well formed in the supplied LLVM model and Refines BIR, including safety of every finite initial segment of the run and maximal refinement", none⟩⟩
  | .llvmObject => ⟨"LLVM object compilation", [.llvm], .notNeededForCheckedImage,
    ⟨"P_toolchain[llvm]", .toolchain, "Continuing LLVM premise",
    [.declaration `Concrete.ImageTheorem.LLVMPremises.toolchain],
    "compiling both LLVM inputs preserves behavior in their ordered object pair", none⟩⟩
  | .lcbNative => ⟨"LCB verified native lowering", [.lcbVerified], .notNeededForCheckedImage,
    ⟨"P_lcb_native", .toolchain, "LP0 / R-0505",
    [.declaration `Concrete.ImageTheorem.LCBPremises.nativeLowering],
    "LCB native lowering including MIR-to-assembly preserves behavior", none⟩⟩
  | .lcbCompatibility => ⟨"LCB Linux compatibility lowering", [.lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_lcb_compatibility", .toolchain, "Continuing Linux compatibility premise",
    [.declaration `Concrete.ImageTheorem.LCBPremises.compatibilityLowering],
    "the Linux compatibility path preserves behavior", none⟩⟩
  | .runtimeLowering => ⟨"LCB runtime lowering", [.lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_lcb_runtime_lowering", .toolchain, "R-0621",
    [.declaration `Concrete.ImageTheorem.LCBPremises.runtimeLowering],
    "lowering the LCB runtime input to assembly preserves behavior", none⟩⟩
  | .assembler => ⟨"assembler", [.lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_assembler", .toolchain, "R-0517 / R-0505",
    [.declaration `Concrete.ImageTheorem.LCBPremises.assembler],
    "assembling the LCB body and runtime preserves behavior", none⟩⟩
  | .linkInputs => ⟨"driver-resolved linker inputs", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_link_inputs", .toolchain, "R-0517 / R-0505",
    [.declaration `Concrete.ImageTheorem.LLVMPremises.resolveLinkInputs, .declaration `Concrete.ImageTheorem.LCBPremises.resolveLinkInputs],
    "the driver-resolved link inputs preserve the behavior of the backend objects", none⟩⟩
  | .linker => ⟨"linker", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_linker", .toolchain, "R-0517 / R-0505",
    [.declaration `Concrete.ImageTheorem.ImagePremises.linker],
    "linking the resolved inputs into the exact image preserves behavior", none⟩⟩
  | .decoder => ⟨"exact image decoding", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_image_decode", .implementation, "R-0505",
    [.declaration `Concrete.ImageTheorem.ImagePremises.decoder,
      .declaration `Concrete.ImageTheorem.ImagePremises.decodedExecution,
      .declaration `Concrete.ImageTheorem.ImagePremises.decodedLiveness],
    "decoding the final image succeeds and the process follows the decoded execution with liveness", none⟩⟩
  -- `P_loader` is the modeled refinement from the `linked` view to the `loaded` view
  -- (`ImagePremises.loader`). Separately: the checked replay proves correctness over the
  -- reference's `platform.process` (`NativeModels.process`), not over `loaded`; registering a
  -- `TargetReference` would supply neither this refinement nor a correspondence between
  -- `platform.process` and real OS execution; and `nativeReference` registers no target, so no
  -- production receipt is image-validated today. Receipts keep `P_loader` open because it is
  -- classified `.residual` here and `ImageClaim.openPremises` keeps residual entries. The
  -- fidelity of `platform.process` to real OS execution is a distinct open R-0505 obligation,
  -- not a catalog premise (`P_isa` covers only the machine model).
  | .loader => ⟨"loader", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_loader", .environment, "R-0505",
    [.declaration `Concrete.ImageTheorem.ImagePremises.loader],
    "loading the exact image for an admitted launch with adequate stack preserves behavior", none⟩⟩
  | .runtime => ⟨"runtime", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_rt", .implementation, "R-0621",
    [.declaration `Concrete.ImageTheorem.ImagePremises.runtimeSafety, .declaration `Concrete.ImageTheorem.ImagePremises.runtime],
    "the runtime entry preserves behavior for finite prefixes and maximal runs", none⟩⟩
  | .trapRendering => ⟨"trap rendering", [.llvm, .lcbVerified, .lcbCompatibility], .notNeededForCheckedImage,
    ⟨"P_trap_site", .implementation, "R-0621",
    [.declaration `Concrete.ImageTheorem.ImagePremises.trapRenderingSafety, .declaration `Concrete.ImageTheorem.ImagePremises.trapRendering],
    "the runtime renders the specified trap and stderr observation", none⟩⟩
  | .imageStack => ⟨"image stack budget", [.llvm, .lcbVerified, .lcbCompatibility], .dischargedByStackProof
      `Concrete.ImageTheorem.ImageStackAdequate `Concrete.Certificate.ImageClaim.checkedStackAdequate,
    ⟨"P_image_stack", .environment, "R-0505",
    [.declaration `Concrete.ImageTheorem.ImageStackAdequate, .declaration `Concrete.ImageTheorem.LaunchReady],
    "each admitted launch of the exact image has adequate stack at its target profile's byte bound; driver-attested receipts assume it per launch environment (LaunchReady), and the proved-stack replay establishes it for all admitted launches", none⟩⟩
  | .launch => ⟨"launch admission", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_launch", .environment, "Continuing environment premise",
    [.declaration `Concrete.ImageTheorem.LaunchReady],
    "the OS admits the launch of the exact image", none⟩⟩
  | .osLiveness => ⟨"OS liveness", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_live", .environment, "Continuing environment premise",
    [.declaration `Concrete.ImageTheorem.RunReady, .declaration `Concrete.ImageTheorem.ImagePremises.liveness],
    "the OS schedules the launch and a safe nondiverging execution reaches an observation", none⟩⟩
  | .stderrProgress => ⟨"stderr and exit progress", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_stderr_exit", .environment, "Continuing environment premise",
    [.declaration `Concrete.ImageTheorem.RunReady],
    "stderr writes and exit can make progress", none⟩⟩
  | .isa => ⟨"target ISA model", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_isa", .environment, "R-0746",
    [.declaration `Concrete.ImageTheorem.TargetReference.machine],
    "the selected machine model agrees with the target ISA and hardware", none⟩⟩
  | .buildOrchestration => ⟨"build orchestration", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_build_orchestration", .implementation, "R-0743 step 7 / CLI integration",
    [.privateDeclaration `Main `buildNative,
      .file "scripts/checks/lib/slice0_native.sh",
      .declaration `Concrete.ImageTheorem.ToolResolver],
    "the driver, Bash helper and tool resolution bind the actual invocations and retained inputs to the exact build handoffs", none⟩⟩
  | .digestBinding => ⟨"digest binding", [.llvm, .lcbVerified, .lcbCompatibility], .residual,
    ⟨"P_digest_binding", .implementation, "Continuing artifact identity premise",
    [.declaration `Concrete.Certificate.Codec.hash, .file "scripts/checks/lib/slice0_native.sh"],
    "digest-based replay and published inventories rely on collision resistance over canonical, domain-specific inputs", none⟩⟩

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
  scope : String
  /-- The step between the theorem's conclusion and the artifact a user runs. -/
  gap : String
  /-- The Lean statement of that step. -/
  gapStatement : Lean.Name
  /-- Catalog premises that stay open between the conclusion and the running image. -/
  openBeyond : List String

def composed : List ComposedTheorem := [
  ⟨"slice0_source_to_lcb", `Concrete.Premises.Slice0SourceToLCB,
    `Concrete.Slice0EndToEnd.registered_refines,
    "both Slice 0 routes of the reference registry bundle Concrete.Slice0EndToEnd.passes on LCB profiles: source safety and behavioral refinement by the emitted LCB output, with no premise. The shipped concrete build is not covered: it runs Stages.compile and Stages.prepareLCB, a different lowering sequence, until the registry cutover (R-0743 step 7 / CLI integration). LCBInput.Execution observes only returns and traps (Concrete.Slice0EndToEnd.lcbResult_ne_resourceExhausted), so its model cannot express resource exhaustion: the proof shows only that the Memory execution matched to a terminating LCB execution does not end in .resourceExhausted (Concrete.Slice0EndToEnd.LowersMemory.refines_through), and it does not establish ReferenceSSA.NoMemoryResourceExhaustion for the intermediate Memory program",
    "no theorem or premise yet relates the registered LCB output to a native image. The open statement quantifies over successful registry runs and builds whose handoff consumes that exact output (Concrete.Premises.RegistryLCBHandoffs: pinned revision and compiler identity, body assembly, runtime lowering of its runtime input, both assemblers, the ordered link to the image) under the LCB-path premises at that output (Concrete.Premises.RegistryLCBPremises). Concrete.ImageTheorem.LCBCorrect requires a successful Stages.compile run and applies ImageCorrect to its output, and concrete build does not run the registry (R-0743 step 7 / CLI integration)",
    `Concrete.Premises.Slice0LCBImageGap,
    ["P_lcb_native", "P_lcb_compatibility", "P_lcb_runtime_lowering", "P_assembler", "P_link_inputs",
      "P_linker", "P_image_decode", "P_loader", "P_rt", "P_trap_site", "P_image_stack", "P_launch",
      "P_live", "P_stderr_exit", "P_isa", "P_build_orchestration", "P_digest_binding",
      "P_lean_kernel", "P_lean_compiler", "P_lean_runtime"]⟩
]

def ComposedTheorem.line (entry : ComposedTheorem) : String :=
  s!"composed {entry.id} proved by {entry.theoremName} :: {entry.scope}; gap: {entry.gap} [{entry.gapStatement}]; open beyond its conclusion: {", ".intercalate entry.openBeyond}"

/-- Open trust boundaries for both Slice 0 build paths and the distributed tool. -/
def all : List Premise :=
  [⟨"P_print", .implementation, "Continuing LLVM premise",
    [.declaration `Concrete.Interfaces.P_print,
      .declaration `Concrete.Premises.P_registered_print,
      .declaration `Concrete.Premises.registered_print_iff_emit],
    "for ProgramSafe BIR, the opaque llvmBehaviors on LLVMInput.packageBytes (both modules with profile target headers) match terminating observations and divergent traces and exclude wrong behavior", some `Concrete.Premises.P_registered_print⟩] ++
  external.map (fun p => (image p).premise) ++ [
  ⟨"P_lean_kernel", .implementation, "Continuing proof-checking trust",
    [.external],
    "the Lean kernel checks the stated theorems correctly", none⟩,
  ⟨"P_lean_compiler", .toolchain, "R-0521 / R-0552 (artifact correspondence)",
    [.external],
    "the pinned Lean compiler and its native toolchain faithfully build the concrete executable", none⟩,
  ⟨"P_lean_runtime", .environment, "R-0521 / R-0552 (artifact correspondence)",
    [.external],
    "the Lean runtime faithfully runs concrete, including its IO", none⟩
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

/-- A spelling that matches the premise-identifier pattern but is not a catalog premise,
exempted only inside one exact quoted span of one tracked Markdown or TSV file: a Concrete
identifier in a language record, or a legacy-pipeline name cited by a historical record. -/
structure QuotedName where
  name : String
  path : String
  /-- The exact text of one Markdown code span, its backtick delimiters included, that
  contains `name`. Only occurrences of `name` inside a real code span of `path` whose text is
  exactly this are exempt. -/
  context : String
  /-- The exact number of real code spans in `path` whose text is `context`. -/
  count : Nat
  reason : String

/-- The file types whose quoted spans the reference scanner can find: CommonMark code spans
(with GFM table cells) in Markdown, and the same code spans within each field of a TSV line.
Any other file type, Lean included, takes no entry: a premise spelling in Lean source must be a
catalog ID. -/
def quotedSpanSuffixes : List String := [".md", ".tsv"]

/-- The lengths of the maximal backtick runs in `chars`, last run first. -/
def backtickRuns (chars : List Char) : List Nat :=
  let (runs, open_) := chars.foldl (init := ([], 0)) fun (runs, current) c =>
    if c == '`' then (runs, current + 1)
    else if current > 0 then (current :: runs, 0) else (runs, 0)
  if open_ > 0 then open_ :: runs else runs

/-- Whether `s` has the shape of one CommonMark code span on one line: it opens and closes
with maximal backtick runs of the same length `n`, its interior is nonempty, and no backtick
run of length exactly `n` lies inside it. -/
def isCodeSpan (s : String) : Bool :=
  let chars := s.toList
  let n := (chars.takeWhile (· == '`')).length
  let interior := (chars.drop n).take (chars.length - 2 * n)
  n > 0 && chars.length > 2 * n && (chars.reverse.takeWhile (· == '`')).length == n &&
    interior.head? != some '`' && interior.getLast? != some '`' &&
    !(backtickRuns interior).contains n && !chars.any (fun c => c == '\t' || c == '\n' || c == '\r')

/-- The reference scanner (scripts/checks/compiler/premise_references.py) tokenizes each file
an entry names into its real quoted spans and exempts the name only inside a span whose exact
text is `context`, in that file as tracked by git. It refuses an entry whose `context` also
occurs there other than as a whole real span (across a span boundary, inside a longer span or
outside any span), and an entry whose span occurs a number of times other than `count`, so a
second copy, a removed quotation or an untracked file fails. A use of the same spelling outside
the span fails as an unknown premise. The premise catalog check refuses entries whose shape
breaks these rules. -/
def quotedNames : List QuotedName := [
  ⟨"P_get", "docs/decisions.md", "`fn P_get(a: Int) -> Int`", 1,
    "OD135 quotes a free function named like the method get of type P"⟩,
  ⟨"P_get", "docs/decisions.md",
    "`a function named 'P_get' is also declared in this module as an impl method`", 1,
    "OD135 quotes the E0299 message for that free function"⟩,
  ⟨"P_get", "docs/archive/bugs-2026-11/bug_disposition.tsv", "`P_get`", 1,
    "bug 239 quotes a free function named like the method get of type P"⟩
]

end Concrete.Premises

namespace Concrete.ImageTheorem

def ExternalPremise.name (p : ExternalPremise) : String :=
  (Concrete.Premises.image p).name

def ExternalPremise.disposition (p : ExternalPremise) : String :=
  (Concrete.Premises.image p).premise.retiredBy

/-- The driver-attested image assumptions are selected from the catalog by build path. -/
def LoweringPath.premises (path : LoweringPath) : List ExternalPremise :=
  Concrete.Premises.external.filter fun p => (Concrete.Premises.image p).paths.contains path

end Concrete.ImageTheorem
