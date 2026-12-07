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

/-- The frozen printer premise on the exact successful output of the LLVM edge. -/
def P_registered_print {slice : Slice} {target : Backend.LCB.Target}
    {maxSlots maxStack maxWork : Nat}
    (passes : Passes slice ⟨.llvm, target, maxSlots, maxStack, maxWork⟩) : Prop :=
  ∀ bir output, Interfaces.BIR.WF (language := sliceLanguage slice) bir →
    (registry passes).emit.run bir = .ok output →
    P_print (language := sliceLanguage slice) bir output

/-- Wiring the registered emitter to production gives exactly the printer
hypothesis of `emit_sound_llvm_of_print`. -/
theorem registered_print_iff_emit {slice : Slice} {target : Backend.LCB.Target}
    {maxSlots maxStack maxWork : Nat}
    (passes : Passes slice ⟨.llvm, target, maxSlots, maxStack, maxWork⟩)
    (hEmit : passes.emit = Backend.ValidateEmit.emit (language := sliceLanguage slice)) :
    P_registered_print passes ↔ Backend.ValidateEmit.LLVMPrintContract (slice := slice)
      (target := target) (maxSlots := maxSlots) (maxStack := maxStack) (maxWork := maxWork) := by
  unfold P_registered_print Backend.ValidateEmit.LLVMPrintContract
  have sameRun (bir : Interfaces.BIR (sliceLoweringLanguage slice)
      ⟨.llvm, target, maxSlots, maxStack, maxWork⟩) :
      (registry passes).emit.run bir =
        Backend.EmitLLVM.emitBIR (language := sliceLanguage slice) bir := by
    change emitGuarded (language := sliceLanguage slice) passes.emit bir = _
    rw [hEmit, Backend.ValidateEmit.emitGuarded_emit_llvm]
  constructor
  · intro h bir output wf run
    exact h bir output wf ((sameRun bir).trans run)
  · intro h bir output wf run
    exact h bir output wf ((sameRun bir).symm.trans run)

/-- The behavior part of the registered Memory-to-SSA success contract, on the SSA
edge wired to the reference producer. -/
abbrev P_memory_ssa {slice : Slice} {profile : Concrete.Interfaces.Profile}
    (passes : Passes slice profile) : Prop :=
  passes.buildSSA = Concrete.Memory.ReferenceSSA.buildSSA →
  ∀ memory ssa, memory.HandoffWF (language := sliceLanguage slice) →
    (registry passes).buildSSA.run memory = .ok ssa →
    BehaviorRefinement (Interfaces.Memory.Execution (language := sliceLanguage slice))
      (Interfaces.SSA.Execution (language := sliceLanguage slice))
      (Interfaces.Memory.Execution (language := sliceLanguage slice)).result
      (Interfaces.SSA.Execution (language := sliceLanguage slice)).result memory ssa

/-- The reference SSA producer's validation supplies the behavior conjunct of `BuildsSSA`. -/
theorem registeredMemorySSA_refines {slice : Slice} {profile : Concrete.Interfaces.Profile}
    (passes : Passes slice profile) :
    passes.buildSSA = Concrete.Memory.ReferenceSSA.buildSSA →
    ∀ memory ssa, memory.HandoffWF (language := sliceLanguage slice) →
      (registry passes).buildSSA.run memory = .ok ssa →
      BehaviorRefinement (Interfaces.Memory.Execution (language := sliceLanguage slice))
        (Interfaces.SSA.Execution (language := sliceLanguage slice))
        (Interfaces.Memory.Execution (language := sliceLanguage slice)).result
        (Interfaces.SSA.Execution (language := sliceLanguage slice)).result memory ssa :=
  fun producer memory ssa handoff ran =>
    ((Concrete.Memory.ReferenceSSA.buildSSA_validated passes producer).1 memory ssa handoff ran).2.1.2.2.2.2.2.2

/-- Source safety and behavioral refinement by the emitted LCB output for every
successful run of either Slice 0 route of the reference registry bundle on an LCB
profile, with the exact lexer and parser runs that produce the source program. The
shipped `concrete build` runs the checked route of this bundle: `Driver.production` is
`Slice0EndToEnd.passes` (`Driver.production_eq`), and `Driver.run_refines` instantiates
this statement at the driver's own run on `Driver.productionProfile`. -/
abbrev Slice0SourceToLCB : Prop :=
  ∀ {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source}
    {output : LCBInput (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)},
    (Registry.pipeline (Concrete.Slice0EndToEnd.passes
      (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)) route).run input =
        .ok output →
    ∃ stream ast tree program,
      (registry (Concrete.Slice0EndToEnd.passes
        (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork))).lexer.run input =
          .ok stream ∧
      Lexes input stream ∧
      (registry (Concrete.Slice0EndToEnd.passes
        (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork))).parser.run stream =
          .ok ast ∧
      ParsesWith (sliceParser slice0) stream.parserView ast ∧
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      Concrete.Slice0EndToEnd.SourceLCBRefines input.project program output

example : Slice0SourceToLCB := Concrete.Slice0EndToEnd.registered_refines

/-- The Interfaces LCB profile that a native image profile selects for the registry. -/
abbrev RegistryLCBProfile (profile : ImageTheorem.Profile) (maxWork : Nat) : Concrete.Interfaces.Profile :=
  Concrete.Slice0EndToEnd.LCBProfile profile.target profile.maxBIRSlots profile.maxImageStackBytes maxWork

/-- Native artifacts built from a registered LCB output. The output itself supplies the
body, sites and runtime input, so the build records only what the tools produce. -/
structure RegistryLCBBuild where
  revision : String
  compilerIdentity : String
  bodyAssembly : ByteArray
  runtimeAssembly : ByteArray
  bodyObject : ByteArray
  runtimeObject : ByteArray
  linkInputs : List ByteArray
  image : ByteArray

/-- The handoff from the exact registered LCB `output` to the exact image: the pinned
backend revision and compiler identity, the
in-process body assembly of `output` (`EmitLCB.assemble`), the runtime lowering of the
output's own `runtimeInput` (its sites are bound by the emit contract's
`LCBInput.RuntimeMatches`), both assembler invocations, and the ordered link of the two
objects into `build.image`. Every tool step is a pinned invocation of the resolved binary. -/
def RegistryLCBHandoffs (profile : ImageTheorem.Profile) {maxWork : Nat} (tools : NativeTools)
    (resolve : ToolResolver) (output : LCBInput (RegistryLCBProfile profile maxWork))
    (build : RegistryLCBBuild) : Prop :=
  pinnedLCBRevision = some build.revision ∧
  build.compilerIdentity = LeanCompilerBackend.Verified.compilerBuildIdentity ∧
  (∃ assembly, Backend.EmitLCB.assemble output = .ok assembly ∧
    build.bodyAssembly = assembly.toUTF8) ∧
  (∃ pin binary, profile.invocation .runtimeLowering pin ∧ resolve pin = some binary ∧
    tools.runtimeLowering pin binary output.runtimeInput build.runtimeAssembly) ∧
  (∃ pin binary, profile.invocation .bodyAssembler pin ∧ resolve pin = some binary ∧
    tools.assemble pin binary build.bodyAssembly build.bodyObject) ∧
  (∃ pin binary, profile.invocation .runtimeAssembler pin ∧ resolve pin = some binary ∧
    tools.assemble pin binary build.runtimeAssembly build.runtimeObject) ∧
  (∃ pin binary, profile.invocation .linker pin ∧ resolve pin = some binary ∧
    tools.link pin binary [build.bodyObject, build.runtimeObject] build.linkInputs build.image)

/-- The named LCB-path premises (`P_lcb_native` or `P_lcb_compatibility`,
`P_lcb_runtime_lowering`, `P_assembler`, `P_link_inputs`, and the image premises of
`ImageTheorem.ImagePremises`) instantiated at the registered output, observed through
`LCBInput.Execution` in the source project. -/
def RegistryLCBPremises {Env : Type} {profile : ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    {maxWork : Nat} (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (output : LCBInput (RegistryLCBProfile profile maxWork)) (build : RegistryLCBBuild) : Prop :=
  let source := LCBInput.Execution Empty project
  -- `P_lcb_native` and `P_lcb_compatibility`, selected by the target's lowering path.
  (LeanCompilerBackend.Verified.validateJob (Backend.LCB.job output.body) = .ok () →
    lcbPath profile.target = .lcbVerified →
    Contracts.Refines source n.lcbBodyAssembly output (build.bodyAssembly, output.runtimeInput)) ∧
  (LeanCompilerBackend.Verified.validateJob (Backend.LCB.job output.body) = .ok () →
    lcbPath profile.target = .lcbCompatibility →
    Contracts.Refines source n.lcbBodyAssembly output (build.bodyAssembly, output.runtimeInput)) ∧
  -- `P_lcb_runtime_lowering`, `P_assembler` and `P_link_inputs`.
  Contracts.Refines n.lcbBodyAssembly n.lcbAssembly
    (build.bodyAssembly, output.runtimeInput) (build.bodyAssembly, build.runtimeAssembly) ∧
  Contracts.Refines n.lcbAssembly n.objectOperands
    (build.bodyAssembly, build.runtimeAssembly) [build.bodyObject, build.runtimeObject] ∧
  Contracts.Refines n.objectOperands n.objects [build.bodyObject, build.runtimeObject]
    build.linkInputs ∧
  -- The linker, decoder, loader, runtime and trap-rendering premises at the exact image.
  ImagePremises n build.linkInputs build.image

/-- The Interfaces LLVM profile that a native image profile selects for the registry. -/
abbrev RegistryLLVMProfile (profile : ImageTheorem.Profile) (maxWork : Nat) : Concrete.Interfaces.Profile :=
  ⟨.llvm, profile.target, profile.maxBIRSlots, profile.maxImageStackBytes, maxWork⟩

/-- Native artifacts built from a registered LLVM output, whose two modules are the bytes
`concrete build` writes (`LLVMInput.bytesAt`). -/
structure RegistryLLVMBuild where
  componentObject : ByteArray
  launcherObject : ByteArray
  linkInputs : List ByteArray
  image : ByteArray

/-- `P_llvm_module_wf`: the two modules `concrete build` writes for a registered LLVM
output (`LLVMInput.bytesAt`) are well formed in the native LLVM model. This is the
antecedent under which `P_toolchain[llvm]` yields object refinement. The retired scalar
printer contract supplied it as its output invariant; `P_print` does not establish it. -/
def RegistryLLVMWellFormed {Env : Type} {profile : ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    {maxWork : Nat} (output : LLVMInput (RegistryLLVMProfile profile maxWork)) : Prop :=
  n.llvmWellFormed (output.bytesAt .component, output.bytesAt .launcher)

/-- `P_llvm_module_semantics`: the native LLVM model `n.llvmModule` on the exact module
pair behaves only as `P_print`'s opaque `llvmBehaviors` interprets `output.packageBytes`
(the same two byte arrays, `LLVMInput.packageBytes`). Every finite execution is safe, its
events are permitted by the model, and its trace is a prefix of an interpreted behavior;
every terminating execution is the interpreted termination with the same result and
trace; every divergent execution has the same visible trace as an interpreted divergence;
and a stuck execution is the interpreted `.wrong`. `P_print` speaks only of `llvmBehaviors`,
so without this link it says nothing about `n.llvmModule`. With `P_print` and
`ProgramSafe` of the BIR it gives maximal refinement of the BIR by `n.llvmModule` on the
pair and the trace-prefix part of prefix safety; the BIR-side safety and permission of the
matched prefix are not supplied here. -/
def RegistryLLVMModuleBehaviors {Env : Type} {profile : ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    {maxWork : Nat} (output : LLVMInput (RegistryLLVMProfile profile maxWork)) : Prop :=
  let modules := (output.bytesAt .component, output.bytesAt .launcher)
  let m := n.llvmModule
  let interpreted := llvmBehaviors (E := Empty) output.packageBytes
  (∀ q, m.finite modules q → m.safe modules q ∧ (∀ e ∈ m.trace modules q, m.permitted modules e) ∧
    ∃ behavior, interpreted behavior ∧
      match behavior with
      | .terminates _ trace => ConcreteSpec.Transition.TracePrefix (m.trace modules q) trace
      | .diverges trace => ∃ i, ConcreteSpec.Transition.TracePrefix (m.trace modules q) (trace i)
      | .wrong => True) ∧
  (∀ q o, m.finite modules q → m.result modules q o →
    interpreted (.terminates o (m.trace modules q))) ∧
  (∀ run, m.diverges modules run → ∃ trace, interpreted (.diverges trace) ∧
    ConcreteSpec.Transition.SameInfiniteTrace (fun i => m.trace modules (run i)) trace) ∧
  (∀ q, m.stuck modules q → interpreted .wrong)

/-- The named LLVM-path premises after `P_print` at the exact module bytes of the
registered output: `P_llvm_module_wf` and `P_llvm_module_semantics`, which a native
composition owes beyond `P_print`, then `P_toolchain[llvm]`, `P_link_inputs`, and the image
premises of `ImageTheorem.ImagePremises`. -/
def RegistryLLVMPremises {Env : Type} {profile : ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    {maxWork : Nat} (output : LLVMInput (RegistryLLVMProfile profile maxWork))
    (build : RegistryLLVMBuild) : Prop :=
  let modules := (output.bytesAt .component, output.bytesAt .launcher)
  -- `P_llvm_module_wf` and `P_llvm_module_semantics`.
  RegistryLLVMWellFormed n output ∧
  RegistryLLVMModuleBehaviors n output ∧
  -- `P_toolchain[llvm]`.
  (n.llvmWellFormed modules →
    Contracts.Refines n.llvmModule n.objectOperands modules
      [build.componentObject, build.launcherObject]) ∧
  -- `P_link_inputs`.
  Contracts.Refines n.objectOperands n.objects [build.componentObject, build.launcherObject]
    build.linkInputs ∧
  ImagePremises n build.linkInputs build.image

/-- The open step after `Slice0SourceToLCB`, from the registered LCB output that
`concrete build` writes to its native image, in the shape of `ImageTheorem.ImageCorrect`.
For every successful run of a registered Slice 0 route on the LCB profile that a native
profile selects, every build whose handoff consumes that exact output
(`RegistryLCBHandoffs`) and satisfies the named LCB-path premises at it
(`RegistryLCBPremises`) yields an image that refines the output's LCB semantics in the
input's project. Neither a theorem nor a catalog premise states it yet. A proof owes, from
the registry run: (a) `output.additionalJobs = []`, since `EmitLCB.assemble` assembles only
the body (Slice 0 BIR has the single entry function, and `EmitsLCB` keys the additional
jobs by the non-entry functions); (b) job validation of `output.body` from `EmitsLCB`.
Composing it with `Slice0EndToEnd.registered_refines` also needs a bridge from
`BehaviorRefinement` to `PrefixSafety` and `MaximalRefinement`. -/
abbrev Slice0LCBImageGap : Prop :=
  ∀ {Env : Type} {profile : ImageTheorem.Profile} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (tools : NativeTools) {maxWork : Nat} (route : Route)
    {input : Source} {output : LCBInput (RegistryLCBProfile profile maxWork)},
    (Registry.pipeline (Concrete.Slice0EndToEnd.passes (RegistryLCBProfile profile maxWork)) route).run
      input = .ok output →
    ∀ resolve build, RegistryLCBHandoffs profile tools resolve output build →
      RegistryLCBPremises n input.project output build →
      let source := LCBInput.Execution Empty input.project
      (∀ env, LaunchReady n build.image env →
        Contracts.PrefixSafety source n.process output (build.image, env)) ∧
      (∀ env, RunReady n build.image env →
        Contracts.MaximalRefinement source n.process output (build.image, env)) ∧
      ((∃ o, source.observes output o) →
        ∀ env, RunReady n build.image env → ∃ o, n.process.observes (build.image, env) o)

theorem registeredEligibility_validated {slice : Slice} {profile : Concrete.Interfaces.Profile}
    (passes : Passes slice profile) : (registry passes).eligibility.Validated :=
  eligibilityEntry_validated (sliceLanguage slice) slice

theorem registeredTyping_validated {slice : Slice} {profile : Concrete.Interfaces.Profile}
    (passes : Passes slice profile) : (registry passes).typing.Validated :=
  Concrete.IntegratedCore.typingEntry_validated (sliceLanguage slice) slice

private def PassesCertified {slice : Slice} {profile : Concrete.Interfaces.Profile} {k : IRPoint}
    (passes : Passes slice profile) : Prop :=
  ∀ pass ∈ passes.passesAt k, ∀ input candidate account,
    AtLang.WF (language := sliceLanguage slice) input →
    pass input = some (candidate, account) →
    ∃ acc, PassPostLang (language := sliceLanguage slice) input candidate acc

theorem registeredMirPasses_validated
    {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile)
    (certified : PassesCertified (k := .mir) passes) : (registry passes).mirPasses.Validated :=
  (foldPasses_validated_iff (language := sliceLanguage slice) _).mpr certified

theorem registeredMemoryPasses_validated
    {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile)
    (certified : PassesCertified (k := .memory) passes) : (registry passes).memoryPasses.Validated :=
  (foldPasses_validated_iff (language := sliceLanguage slice) _).mpr certified

theorem registeredSsaPasses_validated
    {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile)
    (certified : PassesCertified (k := .ssa) passes) : (registry passes).ssaPasses.Validated :=
  (foldPasses_validated_iff (language := sliceLanguage slice) _).mpr certified

theorem registeredBirPasses_validated
    {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile)
    (certified : PassesCertified (k := .bir) passes) : (registry passes).birPasses.Validated :=
  (foldPasses_validated_iff (language := sliceLanguage slice) _).mpr certified

/-- Coverage is indexed by projection name so the gate can compare it with
every field of the sealed Registry, including the intra-IR pipelines. -/
structure StageCoverage where
  field : Lean.Name
  theoremNames : List Lean.Name := []
  premise : Option String := none

def stageCoverage : List StageCoverage := [
  ⟨`lexer, [``Concrete.Frontend.Validate.lexer_sound], none⟩,
  ⟨`parser, [``Concrete.Frontend.Validate.parser_sound], none⟩,
  ⟨`elaborator, [``Concrete.Frontend.Validate.elaborator_sound], none⟩,
  ⟨`eligibility, [``registeredEligibility_validated], none⟩,
  ⟨`typing, [``registeredTyping_validated], none⟩,
  ⟨`admission, [``Concrete.IntegratedCore.admission_sound], none⟩,
  ⟨`lowerCore, [``Concrete.Core.LowerMIR.lowerCore_sound], none⟩,
  ⟨`lowerUnchecked, [``Concrete.Core.LowerMIR.lowerUnchecked_sound], none⟩,
  ⟨`mirPasses, [``registeredMirPasses_validated], none⟩,
  ⟨`lowerMemory, [``Concrete.Memory.Validate.lowerMemory_sound], none⟩,
  ⟨`memoryPasses, [``registeredMemoryPasses_validated], none⟩,
  ⟨`buildSSA, [``Concrete.Memory.ReferenceSSA.buildSSA_sound], none⟩,
  ⟨`ssaPasses, [``registeredSsaPasses_validated], none⟩,
  ⟨`buildBIR, [``Concrete.BIR.Build.build_registered_sound], none⟩,
  ⟨`birPasses, [``registeredBirPasses_validated], none⟩,
  ⟨`emit, [``Concrete.Backend.ValidateEmit.emit_sound_lcb,
    ``Concrete.Backend.ValidateEmit.emit_sound_llvm_of_print], some "P_print"⟩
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
  ``Concrete.Admission.prepareParsed_preservesLocated,
  ``Concrete.prepareSurface0_refines,
  ``Concrete.registeredSlice0Frontend_refines,
  ``Concrete.registeredSlice0Parsed_refines,
  ``Concrete.registeredSlice0ParsedAdmitted_refines,
  ``Concrete.Premises.registeredMemorySSA_refines,
  -- The composed Slice 0 source-to-LCB theorem and its non-exhaustion bridge.
  ``Concrete.Slice0EndToEnd.lcbResult_ne_resourceExhausted,
  ``Concrete.Slice0EndToEnd.LowersMemory.refines_through,
  ``Concrete.Slice0EndToEnd.registered_refines,
  -- The driver's run: the production bundle, its typed run and the refusal map.
  ``Concrete.Driver.production_eq,
  ``Concrete.Driver.run_erase,
  ``Concrete.Driver.run_refines,
  ``Concrete.Driver.build_eq_phases,
  ``Concrete.Driver.finish_lcb_ran,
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

def Premise.location (p : Premise) : String :=
  "; ".intercalate (p.locations.map Location.render)

private def Premise.imageUse (p : Premise) : Option String := do
  let key ← external.find? (fun key => (image key).premise.id == p.id)
  return match (image key).use with
  | .notNeededForCheckedImage => "not needed for the checked final-image claim"
  | .dischargedByStackProof _ theoremName =>
    s!"discharged for proved-stack receipts by {theoremName}"
  | .residual => "open on image-validated receipts"

/-- The generated row in the stage interface trusted-base table. -/
def Premise.tableRow (p : Premise) : String :=
  s!"| `{p.id}` | {p.trust.name} | {p.location} | {p.statement} | {p.retiredBy} | {p.imageUse.getD "—"} |"

def Premise.line (p : Premise) : String :=
  let use := p.imageUse.map (fun status => s!" [image receipt: {status}]")
  s!"premise {p.id} [{p.trust.name}] retired-by: {p.retiredBy} :: {p.statement} ({p.location}){use.getD ""}"

/-- The bytes of `runtime-premises.txt`, the receipt a native build writes beside its images. -/
def runtimeReceipt : String :=
  "\n".intercalate (runtimePremises.map Premise.line) ++ "\n"

def imageObligation : String :=
  "image claim open [LP0 / R-0505]: no theorem or catalog premise relates the output concrete build writes to its native image (the LCB step is the open statement Concrete.Premises.Slice0LCBImageGap; the LLVM route has no composed source theorem, and its native premises, including P_llvm_module_wf and P_llvm_module_semantics that P_print does not supply, are stated at the registered output by Concrete.Premises.RegistryLLVMPremises), and no production native reference is registered"

def buildRoute : String :=
  s!"build route: concrete build runs Concrete.Driver.build (as Concrete.Driver.sourcePhase then Concrete.Driver.finish, Concrete.Driver.build_eq_phases), the checked route of Concrete.Driver.production (equal to Concrete.Slice0EndToEnd.passes by Concrete.Driver.production_eq) at Concrete.Driver.productionProfile, and writes the bytes of its output; on LCB that output is the one slice0_source_to_lcb covers (Concrete.Driver.finish_lcb_ran, Concrete.Driver.run_refines); slice0_source_to_lcb does not cover the LLVM output: {llvmCoverage}"

 /-- Shared output for the runtime facts command and the build-time golden. -/
def trustedBaseLines : List String :=
  all.map Premise.line ++
    discharges.map (fun entry => s!"premise {entry.id} discharged by {entry.theoremName}") ++
    composed.map ComposedTheorem.line ++
    [buildRoute, imageObligation]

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
