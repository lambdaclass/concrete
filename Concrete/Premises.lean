/-
Slice 0's named trust boundaries and headline theorems. The native facts command
uses this registry. The trusted-base gate checks the documentation projection,
registry stage coverage and theorem axiom closure.
-/
import Lean.Meta.Basic
import Lean.PrettyPrinter
import Lean.Util.CollectAxioms
import Concrete.BIR.Progress
import Concrete.Backend.LCB
import Concrete.Backend.LLVM
import Concrete.Lex
import Concrete.Stages
import Concrete.Theorem
import Concrete.Frontend.Validate
import Concrete.IntegratedCore
import Concrete.Memory.Refinement
import Concrete.BIR.Build
import Concrete.Backend.ValidateEmit

namespace Concrete

/-- The LLVM type mapping preserves the bit width of every Core integer type.
Keeping the proof in the audit layer lets the printer mutation gate exercise
the exact-output check independently. -/
theorem Backend.LLVM.Width.ofCore_bits (t : ConcreteSpec.Core.IntTy) :
    (Backend.LLVM.Width.ofCore t).bits = t.bits := by
  cases t <;> rfl

/-- The retired Slice 0 parser obligation (`P_parse`), proved directly from the
certified `sliceParser slice0` and frozen `Elab.surfaceProgram` cutover
(`Parse.parseStream_derives`). -/
theorem FrontendPremises.parse_discharged
    (stream : ConcreteSpec.StageInterface.TokenStream)
    (ast : ConcreteSpec.Surface0.Program)
    (hslice : stream.source.slice = ConcreteSpec.StageInterface.slice0)
    (hok : Parse.parseStream stream = .ok ast) :
    ConcreteSpec.Surface0.Derives (Parse.surfaceTokens stream) ast :=
  Parse.parseStream_derives hslice hok

end Concrete

namespace Concrete.Premises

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

open ImageTheorem Interfaces ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-- The behavior part of the registered Memory-to-SSA success contract. -/
def P_memory_ssa {slice : Slice} {profile : Concrete.Interfaces.Profile}
    (passes : Passes slice profile) : Prop :=
  ∀ memory ssa, memory.HandoffWF (language := sliceLanguage slice) →
    (registry passes).buildSSA.run memory = .ok ssa →
    BehaviorRefinement (Interfaces.Memory.Execution (language := sliceLanguage slice))
      (Interfaces.SSA.Execution (language := sliceLanguage slice))
      (Interfaces.Memory.Execution (language := sliceLanguage slice)).result
      (Interfaces.SSA.Execution (language := sliceLanguage slice)).result memory ssa

/-- Open trust boundaries for the two Slice 0 build paths. Execution-base entries
name assumptions about the tools running Lean, outside the object-language theorem. -/
def all : List Premise := [
  ⟨"P_source_core", .implementation, "R-0745",
    "Concrete.Interfaces.registry (elaborator); Concrete.Admission.prepareParsed_preservesLocated",
    "lift the existing located scalar preparation proof to BehaviorRefinement for the registered source-to-Core edge"⟩,
  ⟨"P_memory_ssa", .implementation, "R-0743 step 6",
    "Concrete.Premises.P_memory_ssa; Concrete.Interfaces.BuildsSSA",
    "the exact successful registered SSA output behaviorally refines its Memory input"⟩,
  ⟨"P_print", .implementation, "Continuing LLVM premise",
    "Concrete.Interfaces.P_print; Concrete.ImageTheorem.LLVMPremises.printer",
    "the exact component and launcher LLVM inputs refine BIR; LLVM builds are unproven"⟩,
  ⟨"P_toolchain[llvm]", .toolchain, "Continuing LLVM premise",
    "Concrete.ImageTheorem.LLVMPremises.toolchain",
    "compiling both LLVM inputs preserves behavior in their ordered object pair"⟩,
  ⟨"P_lcb_native", .toolchain, "LP0 / R-0505",
    "Concrete.ImageTheorem.LCBPremises.nativeLowering",
    "LCB native lowering including MIR-to-assembly preserves behavior"⟩,
  ⟨"P_lcb_compatibility", .toolchain, "Continuing Linux compatibility premise",
    "Concrete.ImageTheorem.LCBPremises.compatibilityLowering",
    "the Linux compatibility path preserves behavior"⟩,
  ⟨"P_lcb_runtime_lowering", .toolchain, "R-0621",
    "Concrete.ImageTheorem.LCBPremises.runtimeLowering",
    "lowering the LCB runtime input to assembly preserves behavior"⟩,
  ⟨"P_assembler", .toolchain, "R-0517 / R-0505",
    "Concrete.ImageTheorem.LCBPremises.assembler",
    "assembling the LCB body and runtime preserves behavior"⟩,
  ⟨"P_link_inputs", .toolchain, "R-0517 / R-0505",
    "Concrete.ImageTheorem.LLVMPremises.resolveLinkInputs; Concrete.ImageTheorem.LCBPremises.resolveLinkInputs",
    "the driver-resolved link inputs preserve the behavior of the backend objects"⟩,
  ⟨"P_linker", .toolchain, "R-0517 / R-0505",
    "Concrete.ImageTheorem.ImagePremises.linker",
    "linking the resolved inputs into the exact image preserves behavior"⟩,
  ⟨"P_loader", .environment, "R-0505",
    "Concrete.ImageTheorem.ImagePremises.loader",
    "loading the exact image for an admitted launch with adequate stack preserves behavior"⟩,
  ⟨"P_image_decode", .implementation, "R-0505",
    "Concrete.ImageTheorem.ImagePremises.decoder, decodedExecution, decodedLiveness",
    "decoding the final image succeeds and the process follows the decoded execution with liveness"⟩,
  ⟨"P_rt", .implementation, "R-0621",
    "Concrete.ImageTheorem.ImagePremises.runtimeSafety, runtime",
    "the runtime entry preserves behavior for finite prefixes and maximal runs"⟩,
  ⟨"P_trap_site", .implementation, "R-0621",
    "Concrete.ImageTheorem.ImagePremises.trapRenderingSafety, trapRendering",
    "the runtime renders the specified trap and stderr observation"⟩,
  ⟨"P_image_stack", .environment, "R-0505",
    "Concrete.ImageTheorem.LaunchReady",
    "the launched image has adequate stack for its target profile"⟩,
  ⟨"P_launch", .environment, "Continuing environment premise",
    "Concrete.ImageTheorem.LaunchReady",
    "the OS admits the launch of the exact image"⟩,
  ⟨"P_live", .environment, "Continuing environment premise",
    "Concrete.ImageTheorem.RunReady; Concrete.ImageTheorem.ImagePremises.liveness",
    "the OS schedules the launch and a safe nondiverging execution reaches an observation"⟩,
  ⟨"P_stderr_exit", .environment, "Continuing environment premise",
    "Concrete.ImageTheorem.RunReady",
    "stderr writes and exit can make progress"⟩,
  ⟨"P_isa", .environment, "R-0746",
    "Concrete.ImageTheorem.TargetReference.machine",
    "the selected machine model agrees with the target ISA and hardware"⟩,
  ⟨"P_lean_kernel", .implementation, "Continuing proof-checking trust",
    "Lean kernel; Concrete.Premises.report records theorem axiom closure",
    "the Lean kernel checks the stated theorems correctly"⟩,
  ⟨"P_lean_compiler", .toolchain, "R-0521 / R-0552 (artifact correspondence)",
    "Concrete.Premises.all (execution assumption)",
    "the pinned Lean compiler and its native toolchain faithfully build the concrete executable"⟩,
  ⟨"P_lean_runtime", .environment, "R-0521 / R-0552 (artifact correspondence)",
    "Concrete.Premises.all (execution assumption)",
    "the Lean runtime faithfully runs concrete, including its IO"⟩
]

/-- Coverage is indexed by projection name so the gate can compare it with
every field of the sealed Registry, including the intra-IR pipelines. -/
structure StageCoverage where
  field : Lean.Name
  theoremName : Option Lean.Name := none
  premise : Option String := none

def stageCoverage : List StageCoverage := [
  ⟨`lexer, some ``Concrete.Frontend.Validate.lexer_sound, none⟩,
  ⟨`parser, some ``Concrete.Frontend.Validate.parser_sound, none⟩,
  ⟨`elaborator, none, some "P_source_core"⟩,
  ⟨`eligibility, some ``Interfaces.eligibilityEntry_validated, none⟩,
  ⟨`typing, some ``Concrete.IntegratedCore.typingEntry_validated, none⟩,
  ⟨`admission, some ``Concrete.IntegratedCore.admission_sound, none⟩,
  ⟨`lowerCore, some ``Concrete.Core.LowerMIR.lowerCore_sound, none⟩,
  ⟨`lowerUnchecked, some ``Concrete.Core.LowerMIR.lowerUnchecked_sound, none⟩,
  ⟨`mirPasses, some ``Interfaces.foldPasses_validated_iff, none⟩,
  ⟨`lowerMemory, some ``Concrete.Memory.LowersMemory.refines_of_bound, none⟩,
  ⟨`memoryPasses, some ``Interfaces.foldPasses_validated_iff, none⟩,
  ⟨`buildSSA, none, some "P_memory_ssa"⟩,
  ⟨`ssaPasses, some ``Interfaces.foldPasses_validated_iff, none⟩,
  ⟨`buildBIR, some ``Concrete.BIR.Build.build_registered_sound, none⟩,
  ⟨`birPasses, some ``Interfaces.foldPasses_validated_iff, none⟩,
  ⟨`emit, some ``Concrete.Backend.ValidateEmit.emit_sound_lcb, some "P_print"⟩
]

/-- The headline theorems, whose axioms the golden records. -/
def theorems : List Lean.Name := [
  ``ConcreteSpec.Surface0.grammar0_ll1,
  -- Choice-free parser, refusal, and lexer-parametric frontend theorems.
  ``Concrete.Refusal.ofParseRefusal_diagnosticAt_iff,
  ``Concrete.Parse.parseStreamFor_derives,
  ``Concrete.Parse.parseStreamFor_parity,
  ``Concrete.Parse.parseStreamFor_parity_wf,
  ``Concrete.Parse.parserEngine_run_error_of_wf,
  ``Concrete.Parse.parseStreamWithRefusalFor_ne_error_none,
  ``Concrete.Parse.parseStreamFor_exhaustive,
  ``Concrete.Parse.parseWith_derives,
  ``Concrete.Parse.parseWith_parity,
  -- Registered `sliceParser slice0` stream theorems (sole choice dependency is `sliceParser`).
  ``Concrete.Parse.parseStream_derives,
  ``Concrete.Parse.parseStream_parity,
  ``Concrete.Parse.parseStreamWithRefusal_ne_error_none,
  ``Concrete.Parse.parseStream_exhaustive,
  ``Concrete.FrontendPremises.parse_discharged,
  ``Concrete.Admission.prepareParsed_preservesExecution,
  ``Concrete.ImageTheorem.ElaborationContract.sound,
  ``Concrete.ImageTheorem.sourceTrap_coreObservation,
  ``ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface0_preservesLocated,
  ``ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface0_firstTrap,
  -- Whole-driver lex+parse compositions (compose `Lex.lexStream` with `sliceParser slice0`).
  ``Concrete.Parse.driver_registry_parse_parity,
  ``Concrete.Parse.parseForDriver_derives,
  ``Concrete.Lex.lex_correct,
  ``Concrete.Lex.lexLossless_correct,
  ``Concrete.Lex.lexLossless_pieces,
  ``Concrete.Lex.PieceStream.pieceFileId,
  ``Concrete.Lex.lex_projection,
  ``Concrete.Lex.lexLossless_roundTrip,
  ``Concrete.Lex.LosslessStream.reconstruct_eq,
  ``Concrete.Stages.compile_lexes,
  ``Concrete.Stages.compile_parses,
  ``Concrete.Admission.admit_checked,
  ``Concrete.Admission.check_evidence,
  ``Concrete.Admission.admit_never_traps,
  ``Concrete.MIR.lower_correct,
  ``Concrete.MIR.lowerUnchecked_correct,
  ``Concrete.Memory.lower_correct,
  ``Concrete.Memory.lower_admitted_correct,
  ``Concrete.Memory.lower_unchecked_correct,
  ``Concrete.Stages.compile_core_correct,
  ``Concrete.SSA.lower_wf,
  ``Concrete.SSA.validate_correct,
  ``Concrete.SSA.lower_correct,
  ``Concrete.Stages.compile_ssa_correct,
  ``Concrete.Stages.compile_of_edges,
  ``Concrete.Stages.prepareLCB_of_edges,
  ``Concrete.Lex.checkSource_ok_iff,
  ``Concrete.Lex.checkSource_error_offset_iff,
  ``Concrete.Lex.checkSource_error_complete,
  ``Concrete.Lex.checkSource_error_iff,
  ``Concrete.Lex.lineComment_none_iff,
  ``Concrete.Lex.lineComment_error_iff,
  ``Concrete.Lex.decodeStep_complete,
  ``Concrete.Lex.decodeStep_error_first,
  ``Concrete.Lex.decodeLoop_sound,
  ``Concrete.Lex.decodeLoop_complete,
  ``Concrete.Lex.decodeLoop_error_first,
  ``Concrete.Lex.decode_error_first,
  ``Concrete.Lex.decode_error_offset_iff,
  ``Concrete.Lex.decode_error_complete,
  ``Concrete.Lex.decode_error_iff,
  ``Concrete.Lex.sourceLoop_error_first,
  ``Concrete.Lex.checkSource_error_first,
  ``Concrete.Lex.checkSource_error_not_sourceOk,
  ``Concrete.Lex.decodeAt_sound,
  ``Concrete.Lex.decodeAt_complete,
  ``Concrete.Lex.decodeUtf8_sound,
  ``Concrete.Lex.decodeUtf8_complete,
  ``Concrete.Lex.sourceAt_iff,
  ``Concrete.Lex.checkSource_sound,
  ``Concrete.Lex.checkSource_complete,
  ``Concrete.Lex.identStart?_iff,
  ``Concrete.Lex.identContinue?_iff,
  ``Concrete.Lex.scanLine_sound,
  ``Concrete.Lex.scanLine_complete,
  ``Concrete.Lex.lineComment_sound,
  ``Concrete.Lex.lineComment_complete,
  ``Concrete.Lex.decode_ok_iff,
  ``Concrete.Lex.lineComment_some_iff,
  ``Concrete.Lex.decode_error_not_decodes,
  ``Concrete.Lex.whitespace?_iff,
  ``Concrete.Lex.commentBody_rest_length_le,
  ``Concrete.Lex.lineComment_rest_length_lt,
  ``Concrete.Lex.skipTriviaAux_sound,
  ``Concrete.Lex.skipTriviaAux_complete,
  ``Concrete.Lex.skipTrivia_sound,
  ``Concrete.Lex.skipTrivia_complete,
  ``Concrete.Lex.trivia_unique,
  ``Concrete.Lex.scanIdentBody_sound,
  ``Concrete.Lex.scanIdentBody_complete,
  ``Concrete.Lex.identifier_sound,
  ``Concrete.Lex.identifier_complete,
  ``Concrete.Lex.identifier_unique,
  ``Concrete.Lex.decodeEscape_sound,
  ``Concrete.Lex.decodeEscape_complete,
  ``Concrete.Lex.stringPrepend_ok,
  ``Concrete.Lex.stringBody_sound,
  ``Concrete.Lex.stringBody_complete,
  ``Concrete.Lex.stringBody_unique,
  ``Concrete.Lex.decodeByteEscape_sound,
  ``Concrete.Lex.decodeByteEscape_complete,
  ``Concrete.Lex.byteLiteral_sound,
  ``Concrete.Lex.byteLiteral_complete,
  ``Concrete.Lex.byteLiteral_unique,
  ``Concrete.Lex.byteLiteral_none_iff,
  ``Concrete.Lex.label_sound,
  ``Concrete.Lex.label_complete,
  ``Concrete.Lex.label_unique,
  ``Concrete.Lex.prefixRest_sound,
  ``Concrete.Lex.prefixRest_complete,
  ``Concrete.Lex.longestMatch_cons_of_no_match,
  ``Concrete.Lex.longestMatchAux_sound,
  ``Concrete.Lex.longestMatch_sound,
  ``Concrete.Lex.longestMatch_unique,
  ``Concrete.Lex.longestMatch_complete,
  ``Concrete.Lex.scanDigits_sound,
  ``Concrete.Lex.scanDigits_complete,
  ``Concrete.Lex.decodeSuffix_sound,
  ``Concrete.Lex.decodeSuffix_complete,
  ``Concrete.Lex.splitRadix_spec,
  ``Concrete.Lex.integerDigits_sound,
  ``Concrete.Lex.integerDigits_complete,
  ``Concrete.Lex.integerLiteral_sound,
  ``Concrete.Lex.decimal_prefixed_refused,
  ``Concrete.Lex.integerLiteral_complete,
  ``Concrete.Lex.integerLiteral_unique,
  -- F30 representation correspondences: retain all existing headlines and audit the bridge too.
  ``Concrete.BIR.ScalarBridge.fromCore_toCore,
  ``Concrete.BIR.ScalarBridge.toCore_fromCore,
  ``Concrete.BIR.ScalarBridge.bits,
  ``Concrete.BIR.ScalarBridge.signed,
  ``Concrete.BIR.ScalarBridge.min,
  ``Concrete.BIR.ScalarBridge.max,
  ``Concrete.BIR.ScalarBridge.inRange,
  ``Concrete.BIR.ScalarBridge.checked,
  ``Concrete.BIR.ScalarBridge.wrap,
  ``Concrete.BIR.ScalarBridge.toBits,
  ``Concrete.BIR.ScalarBridge.ofBits,
  ``Concrete.BIR.ScalarBridge.intValue_valid,
  ``Concrete.BIR.hasTy_int_core,
  ``Concrete.Backend.LCB.Proof.enc_int_core,
  -- F31 scalar immediate encoding.
  ``Concrete.Backend.LLVM.Width.ofCore_bits,
  ``Concrete.Backend.LLVM.pattern_agrees,
  ``Concrete.Backend.LLVM.pattern_fits,
  ``Concrete.Backend.LLVM.pattern_roundTrip,
  ``Concrete.BIR.decode_encode,
  ``Concrete.BIR.run_progress,
  ``Concrete.BIR.behaviour_diverges_iff,
  ``Concrete.Backend.LCB.Proof.adapter_correct,
  ``Concrete.Backend.LCB.Proof.emit_correct,
  ``Concrete.Backend.LCB.Proof.artifact_of_emit_error,
  ``Concrete.Backend.LCB.Proof.artifact_correct
]

/-- The generated row in the stage interface trusted-base table. -/
def Premise.tableRow (p : Premise) : String :=
  s!"| `{p.id}` | {p.trust.name} | {p.location} | {p.retiredBy} |"

def Premise.line (p : Premise) : String :=
  s!"premise {p.id} [{p.trust.name}] retired-by: {p.retiredBy} :: {p.statement} ({p.location})"

/-- A production discharge entry must bind an actual registered reference and
the correctness proof for the same profile. -/
abbrev ImageDischarge := { profile : ImageTheorem.Profile // ImageTheorem.ProductionDischarge profile }

def imageDischarges : List ImageDischarge := []

private def imageDischargeLines (entries : List ImageDischarge) : List String :=
  entries.map fun entry => s!"image claim discharged: {reprStr entry.val}"

def imageObligation : String :=
  "image claim open [LP0 / R-0505]: production reference registration and joint backend non-vacuity witnesses for the same profile, reference, policy, models and tools"

/-- Even a vacuous conditional proof cannot populate the report while every
production target lookup is empty. This exercises the input to the report's
discharge renderer, including attempted alternative entries. -/
example (entries : List ImageDischarge) : imageDischargeLines entries = [] := by
  cases entries with
  | nil => rfl
  | cons entry _ =>
    obtain ⟨profile, ⟨env, reference, _, _, _, _, registered, _⟩⟩ := entry
    have missing : ImageTheorem.nativeReference profile.target = none := by
      cases profile.target <;> rfl
    rw [missing] at registered
    cases registered

/-- Shared output for the runtime facts command and the build-time golden. -/
def trustedBaseLines : List String :=
  all.map Premise.line ++ [imageObligation] ++ imageDischargeLines imageDischarges

open Lean in
/-- The trusted-base report: one line per premise, then for each theorem its sorted axioms, then
    each axiom once with its type (so an axiom restated under the same name changes the report). -/
def report (thms : List Name) : CoreM (List String) := do
  let mut lines := trustedBaseLines
  let mut seen : Array Name := #[]
  for n in thms do
    let axs := (← collectAxioms n).qsort Name.lt
    let names := if axs.isEmpty then "" else " " ++ ", ".intercalate (axs.map toString).toList
    lines := lines ++ [s!"theorem {n} axioms:{names}"]
    for a in axs do
      unless seen.contains a do seen := seen.push a
  for a in seen.qsort Name.lt do
    let ty ← Meta.MetaM.run' (PrettyPrinter.ppExpr (← getConstInfo a).type)
    lines := lines ++ [s!"axiom {a} : {toString ty}"]
  return lines

end Concrete.Premises
