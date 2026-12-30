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
import Concrete.SSA
import Concrete.Theorem
import Concrete.Frontend.Validate
import Concrete.IntegratedCore
import Concrete.Memory.Refinement
import Concrete.Memory.Validate
import Concrete.BIR.Build
import Concrete.Backend.ValidateEmit
import Concrete.SourceCoreRefinement
import Concrete.Memory.ReferenceSSAStage
import Concrete.Slice0EndToEnd
import Concrete.Driver.Refines
import Concrete.Driver.BytesRefines
import Concrete.Driver.BytesFront
import Concrete.Premises.Statements
import Concrete.Driver.Slice0Registration
import Concrete.Driver.StackPolicy

namespace Concrete

/-- The LLVM type mapping preserves the bit width of every Core integer type.
Keeping the proof in the audit layer lets the printer mutation gate exercise
the exact-output check independently. -/
theorem Backend.LLVM.Width.ofCore_bits (t : ConcreteSpec.Core.IntTy) :
    (Backend.LLVM.Width.ofCore t).bits = t.bits := by
  cases t <;> rfl

/-- The Slice 0 parser obligation, proved directly from the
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

open ImageTheorem Interfaces ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-- Source safety and hosted refinement from the registered parse tree through
the exact successful elaboration, eligibility and typing outputs. -/
abbrev P_source_core {profile : Concrete.Interfaces.Profile} (passes : Passes slice0 profile) : Prop :=
  ∀ {ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)}
    {pending : AdmissionInput (sliceLanguage slice0)} {prepared core : Concrete.Slice0Core},
    passes.elaborate = Concrete.IntegratedCore.elaborate slice0 →
    Parsed.ElaborationDomain slice0 ast →
    (registry passes).elaborator.run ast = .ok pending →
    (registry passes).eligibility.run pending = .ok prepared →
    (registry passes).typing.run prepared = .ok core →
    ∃ tree program,
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      Concrete.PreparedSlice0Refines ast.source.project program core

example {profile : Concrete.Interfaces.Profile} (passes : Passes slice0 profile) :
    P_source_core passes :=
  Concrete.registeredSlice0Parsed_refines passes

/-- The behavior part of the registered Memory-to-SSA success contract, on the SSA
edge wired to the reference producer. -/
abbrev P_memory_ssa {slice : Slice} {profile : Concrete.Interfaces.Profile}
    (passes : Passes slice profile) : Prop :=
  passes.buildSSA = Concrete.Memory.ReferenceSSA.buildSSAWithWork →
  ∀ memory ssa, memory.HandoffWF (language := sliceLanguage slice) →
    (registry passes).buildSSA.run memory = .ok ssa →
    BehaviorRefinement (Interfaces.Memory.Execution (language := sliceLanguage slice))
      (Interfaces.SSA.Execution (language := sliceLanguage slice))
      (Interfaces.Memory.Execution (language := sliceLanguage slice)).result
      (Interfaces.SSA.Execution (language := sliceLanguage slice)).result memory ssa.1

/-- The reference SSA producer's validation supplies the behavior conjunct of `BuildsSSA`. -/
theorem registeredMemorySSA_refines {slice : Slice} {profile : Concrete.Interfaces.Profile}
    (passes : Passes slice profile) :
    passes.buildSSA = Concrete.Memory.ReferenceSSA.buildSSAWithWork →
    ∀ memory ssa, memory.HandoffWF (language := sliceLanguage slice) →
      (registry passes).buildSSA.run memory = .ok ssa →
      BehaviorRefinement (Interfaces.Memory.Execution (language := sliceLanguage slice))
        (Interfaces.SSA.Execution (language := sliceLanguage slice))
        (Interfaces.Memory.Execution (language := sliceLanguage slice)).result
        (Interfaces.SSA.Execution (language := sliceLanguage slice)).result memory ssa.1 :=
  fun producer memory ssa handoff ran =>
    ((Concrete.Memory.ReferenceSSA.buildSSA_validated passes producer).1 memory ssa handoff ran).2.1.2.2.2.2.2.2

example : Slice0SourceToLCB := Concrete.Slice0EndToEnd.registered_refines

example : Slice0BytesToLCB := Concrete.Driver.bytes_refines

example : Slice0SourceToLLVM := Concrete.Slice0EndToEnd.registered_refines_llvm

example : Slice0BytesToLLVM := Concrete.Driver.bytes_refines_llvm

/-- Coverage is indexed by projection name so the gate can compare it with
every field of the sealed Registry, including the intra-IR pipelines. -/
structure StageCoverage where
  field : Lean.Name
  theoremNames : List Lean.Name := []
  premise : Option String := none

/-- Registry stage coverage, projected from a registration's chains: for each registry slot, the
coverage theorem every chain whose route contains the slot binds there (`Driver.SlotBinding`), in
chain order. A slot whose theorem in the conditional chains differs from every unconditional
chain's records those chains' catalog premise: the emitter's LLVM theorem, under `P_print`. -/
def coverageOf (chains : List Driver.ChainEntry) : List StageCoverage :=
  Chain.allSlots.map fun s =>
    let bound := chains.filter fun c => (Chain.routeSlots c.key.route).fields.contains s.slot.field
    let unconditional := (bound.filter (·.premises.isEmpty)).map fun c => (c.binding s).coverage
    let conditional := bound.filter fun c =>
      !c.premises.isEmpty && !unconditional.contains (c.binding s).coverage
    { field := s.slot.field, theoremNames := (bound.map fun c => (c.binding s).coverage).eraseDups
      premise := ((conditional.flatMap (·.premises)).eraseDups.head?).map Key.id }

/-- Registry stage coverage, projected from the registered chains (`coverageOf`). -/
def stageCoverage : List StageCoverage := coverageOf Driver.chains

/-- The theorems of the registered chains, in chain order without repeats. -/
def chainTheorems : List Lean.Name := (Driver.chains.flatMap Driver.ChainEntry.theorems).eraseDups

/-- Slice 0's published end theorem: the root over the bytes `concrete build` reads (R-0760) of
the registered chain whose root is the composed source-to-LCB theorem. The trust report states it
in full, and the external checkers re-check it (`Concrete.FinalRoots`, R-0762). -/
def endTheorem : Lean.Name := ``Concrete.Driver.bytes_refines

/-- The registered chain whose byte root is `end_`, if any: its root is the composed theorem
`end_` restates from the bytes, and its byte statement is what `end_` states. -/
def endChain (end_ : Lean.Name) : Option Driver.ChainEntry :=
  Driver.chains.find? fun c => c.bytes.map (·.1) == some end_

/-- The composed theorem the end theorem `end_` restates from the bytes: the root of the registered
chain whose byte root is `end_` (`endChain`). -/
def endRoot (end_ : Lean.Name) : Option Lean.Name := (endChain end_).map (·.root)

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
  ``Concrete.Admission.prepareParsed_preservesLocated,
  ``Concrete.prepareSurface0_refines,
  ``Concrete.registeredSlice0Frontend_refines,
  ``Concrete.registeredSlice0Parsed_refines,
  ``Concrete.registeredSlice0ParsedAdmitted_refines,
  ``Concrete.Premises.registeredMemorySSA_refines,
  -- The Slice 0 source-to-BIR theorem both backends compose with, and its non-exhaustion bridge.
  ``Concrete.Slice0EndToEnd.registered_refines_bir,
  ``Concrete.Backend.NoExhaustion.result_ne_resourceExhausted,
  ``Concrete.Slice0EndToEnd.LowersMemory.refines_through,
  -- The ordered chain: the descriptor equals the sealed routes and the witness realizes a run
  -- (the registered chains' own theorems are appended from the registration, `chainTheorems`).
  ``Concrete.Chain.assemble_routeSlots,
  ``Concrete.Chain.SlotChainProof.realize,
  -- The driver's run: the production bundle, its typed run and the refusal map.
  ``Concrete.Driver.production_eq,
  ``Concrete.Driver.run_erase,
  ``Concrete.Driver.build_eq_phases,
  ``Concrete.Driver.cliClaims_build,
  ``Concrete.Driver.finish_lcb_ran,
  ``Concrete.Driver.finish_llvm_ran,
  ``Concrete.Interfaces.StageFailure.toRefusal_exitCode,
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
  ``Concrete.Admission.admit_checked,
  ``Concrete.Admission.check_evidence,
  ``Concrete.Admission.admit_never_traps,
  ``Concrete.MIR.lower_correct,
  ``Concrete.MIR.lowerUnchecked_correct,
  ``Concrete.Memory.lower_correct,
  ``Concrete.Memory.lower_admitted_correct,
  ``Concrete.Memory.lower_unchecked_correct,
  ``Concrete.SSA.lower_wf,
  ``Concrete.SSA.validate_correct,
  ``Concrete.SSA.lower_correct,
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
  -- The source-byte roots (R-0760): the driver theorems from the bytes `concrete build` reads,
  -- the CLI's loading as the loading they state, and the front end's verdict on every byte input.
  ``Concrete.Driver.bytes_refines,
  ``Concrete.Driver.bytes_refines_llvm,
  ``Concrete.Driver.BuildBytes.loadCli_reads,
  ``Concrete.Driver.BuildBytes.front_total,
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
] ++ chainTheorems

def Premise.location (p : Premise) : String :=
  "; ".intercalate (p.locations.map Location.render)

/-- The status every rendering of the catalog (the build receipt, `concrete facts`, the
stage-interface table and the trust report) prints for a premise. The catalog records what a premise
states and what it locates, not whether a roadmap row retires it, so a rendering claims only that the
premise is assumed. The gates compare each rendered status with the one they expect by equality
(`scripts/checks/compiler/premise_catalog.lean`, check 2 of `ConcreteChecks.TrustReport.gate`).
The catalog prose those renderings print names no premise, contains no status word and names only
declarations the environment has; both gates refuse it otherwise (`Prose.refusals`). -/
def assumed : String := "assumed"

/-- What the receipt of an image-validated build says of a premise under the image classification
`catalog` (the catalog's own, `image`, unless a gate's control supplies another): that the premise
stays open, or the theorem discharging it for proved-stack receipts. A premise the image-validated
receipt omits gets no wording. `scripts/checks/compiler/premise_catalog.lean` computes the status it
expects of each premise from the receipt inventories (`Concrete.Certificate.ImageClaim.openPremises`,
per lowering path and claim) and the registered discharge theorem it checks, and compares every
rendered line with the line carrying that status by equality. -/
private def Premise.imageUse (p : Premise) (catalog : ExternalPremise → ImagePremise) : Option String := do
  let key ← external.find? (fun key => (catalog key).premise.id == p.id)
  match (catalog key).use with
  | .notNeededForCheckedImage => none
  | .dischargedByStackProof _ theoremName =>
    some s!"discharged for proved-stack receipts by {theoremName}"
  | .residual => some "open on image-validated receipts"

/-- The generated row in the stage interface trusted-base table. -/
def Premise.tableRow (p : Premise) (catalog : ExternalPremise → ImagePremise := image) : String :=
  s!"| `{p.id}` | {p.trust.name} | {p.location} | {p.statement.render} | {assumed} | {(p.imageUse catalog).getD "—"} |"

/-- The premise's line in the build receipt and `concrete facts`. -/
def Premise.line (p : Premise) (catalog : ExternalPremise → ImagePremise := image) : String :=
  let use := (p.imageUse catalog).map (fun status => s!" [image receipt: {status}]")
  s!"premise {p.id} [{p.trust.name}] {assumed} :: {p.statement.render} ({p.location}){use.getD ""}"

/-- The bytes of `runtime-premises.txt`, the receipt a native build writes beside its images. -/
def runtimeReceipt : String :=
  "\n".intercalate (runtimePremises.map fun p => p.line) ++ "\n"

def imageObligation : Prose :=
  ["image claims [LP0 / R-0754 (aarch64-linux) / R-0505 (later targets)]: for an aarch64-linux LCB image, concrete build publishes an image-validated receipt (lcb.image-receipt, produced by Concrete.NativeImage.Receipt.issue) when the image's detached certificate and the checks of the image against the registered run accept it; for every build with such a receipt, on either route, Concrete.NativeImage.Receipt.issue_image proves the source-to-image correspondence of the traced image (Concrete.Chain.SourceImage) under the registered reference and policy (Concrete.ImageTheorem.nativeReference), with no LCB-path premise and the launch conditions inside its conclusion, and the receipt lists the premises its conditional-stack claim keeps (Concrete.Certificate.ImageClaim.openPremises), the image's stack budget among them. Compiled code makes those checks when it writes the receipt, so the receipt records the final image as compiler-checked, and that the published lcb.image-receipt is what Receipt.issue gives relies on the Lean compiler and the Lean runtime. concrete verify, the audit every release needs, has the Lean kernel check that the published lcb.exe and lcb.cert pass the same checks for the source (Concrete.Native.Verify.lcbImage, with Concrete.Native.Verify.lcbImage_sound stating what follows), so for a publication the audit accepts the image's correspondence relies on the kernel's verdict and not on the compiled checks; concrete verify --compiled evaluates the same term in compiled code, and its verdict relies on the Lean compiler; that the kernel was given the published bytes relies on the Lean compiler and the Lean runtime. A build whose LCB image gets none publishes the reason (lcb.image-receipt-refused), and its image claim is conditional on the named LCB-path premises (Concrete.Premises.Slice0LCBImage by Concrete.Slice0EndToEnd.registered_lcb_image), as is that of every LCB image of another target, which has no registered reference. Every claim about an LLVM image is conditional on its named premises and the image is not independently checked: its receipt is driver-attested, no claim is made from its detached certificate, its source-to-image correspondence is proved under the printer contract and the named LLVM-path premises (Concrete.Premises.Slice0LLVMImage by Concrete.Slice0EndToEnd.registered_llvm_image), and those premises, including the modules' well-formedness and their semantics, which the printer contract ", .decl `Concrete.Backend.ValidateEmit.LLVMPrintContract, " does not state, are stated at the registered output by ", .decl `Concrete.Premises.RegistryLLVMPremises]

/-- **What a check of a build rests on, by who makes it** (owner, 2026-12-30, `docs/decisions.md`,
"Kernel replay is a release audit"): the one statement `concrete facts` and the trust report both print
(`docs/slice0/TRUST_REPORT.txt`). A build's receipts are made and checked by compiled code, on the Lean
compiler and runtime. The audit has the kernel evaluate the same terms; the compiler and the runtime stay
for what surrounds them. The third line keeps the two apart: no producer records a kernel's check
(`Concrete.Certificate.EdgeEvidence.kernelChecked` is issued by none), so no published file can claim one. -/
def buildCheckLines : List String :=
  let ids (keys : List Key) := ", ".intercalate (keys.map Key.id)
  ["compiler-checked: every published build; compiled code makes its checks (concrete build; again concrete verify --compiled, verify-image --compiled and the installed verify-image) and no kernel does, on " ++
      ids [.leanCompiler, .leanRuntime],
    "kernel-checked: only what the release audit accepts (concrete verify; for an LCB image, the development CLI's verify-image); the Lean kernel evaluates Concrete.Native.Verify.lcb, llvm and lcbImage, on " ++
      ids [.leanKernel, .replayIdentity] ++ "; file reads, native digests and the reproduction stay in compiled code, on " ++
      ids [.leanCompiler, .leanRuntime],
    "no published file says that a kernel checked it; only the audit's output does, for the files it read"]

/-- `buildCheckLines` as `concrete facts` prints them. -/
def buildCheckFacts : List String := buildCheckLines.map ("build check: " ++ ·)

def buildRoute : Prose :=
  (["build route: on a source Concrete.Driver.sourceLimitRefusal does not refuse (token count within Concrete.Driver.tokenLimit and delimiter nesting within Concrete.Driver.nestingLimit, Concrete.Driver.sourceLimitRefusal_spec; the rest are refused under Slice0Rules.WithinLimit@1 before the parser runs), concrete build runs Concrete.Driver.build (as Concrete.Driver.sourcePhase then Concrete.Driver.finish, Concrete.Driver.build_eq_phases), the checked route of Concrete.Driver.production (equal to Concrete.Slice0EndToEnd.passes by Concrete.Driver.production_eq) at Concrete.Driver.productionProfile, and writes files determined by its output; "] : Prose) ++ lcbCoverage ++
    (["; "] : Prose) ++ llvmCoverage

/-- The premises an image's stack fact rests on: the launch is admitted and provides the bound, the
processor and the operating system behave as the checker's models say, the image is the one the build's
jobs wrote, no other process changes the output directory while the build publishes it (so the published
file holds the bytes the bound is computed from, `Native.published_images_within`), and the compiled
checker computes what its Lean definition does. -/
def stackFactPremises : List Key :=
  [.image .launch, .image .stackProvision, .image .isa, .isaAarch64, .image .processFidelity,
    .image .buildOrchestration, .outputDirectoryExclusive, .leanCompiler, .leanRuntime]

/-- What an image's stack bound covers. -/
def stackFactScope : String :=
  "the process's user stack below its entry stack pointer, from the image's entry to its exit: startup, main, concrete_body, concrete_rt_write_all and every library instruction the run reaches; not the kernel's stacks, and not whether the system provides the bound"

/-- The stack-bound line of `concrete facts` for one backend's images at one target: the status of
the bound and, where it is conditional, its premises. The bound of one image is in the `stack-fact`
file published beside it (`Native.StackFact`). -/
def stackFactLine (target : Backend.LCB.Target) (backend : Interfaces.BackendKind) : String :=
  let subject := s!"stack bound {backend.displayName} {target.name}"
  if Driver.checksImages target then
    s!"{subject}: conditional on {", ".intercalate (stackFactPremises.map Key.id)} for every image the final-image checker accepts, else notEstablished; compared with [policy] max-stack-bytes after linking"
  else
    s!"{subject}: notEstablished (no final-image checker for {target.name}); a manifest that sets [policy] max-stack-bytes is refused"

/-- The stack-bound lines of `concrete facts`, one per backend and target. -/
def stackFactLines : List String :=
  [.x86_64Linux, .aarch64Linux, .aarch64Macos].flatMap fun target =>
    [.llvm, .lcb].map (stackFactLine target)

def stackBudgetStatus : Prose :=
  ["stack budget: after linking and before publication, concrete build compares [policy] max-stack-bytes with the stack demand of each linked image, computed from its exact bytes (", .decl `Concrete.Driver.imageStackDemand, "), and refuses (POLICY, exit 1) an image whose demand is above the limit and an image the final-image checker does not accept; on a target without a final-image checker it refuses such a manifest before any native job (", .decl `Concrete.Driver.targetStackRefusal, "). Without the key the limit is 8 MiB: every established demand is within it (", .decl `Concrete.Driver.imageStackDemand_le_default, "), and an image without an established demand is built and its stack fact says notEstablished. The bound covers ", .text stackFactScope, ". It is a number about the image's bytes under the checker's models, not a claim that the image is correct for the source. ", .decl `Concrete.ImageTheorem.ImageStackAdequate, " bounds the demand by the same limit: the profile of an image claim carries the manifest's limit, or 8 MiB without the key"]

 /-- Shared output for the runtime facts command and the build-time golden. -/
def trustedBaseLines : List String :=
  all.map (fun p => p.line) ++
    discharges.map (fun entry => s!"premise {entry.id} discharged by {entry.theoremName}") ++
    composed.map ComposedTheorem.line ++
    Driver.chains.map Driver.ChainEntry.line ++
    [buildRoute.render, imageObligation.render, stackBudgetStatus.render] ++ (stackFactLines ++ buildCheckFacts)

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

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
#guard_msgs (drop info) in #print axioms Concrete.Premises.trustedBaseLines.eq_1
