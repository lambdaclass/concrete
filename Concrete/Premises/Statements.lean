import Concrete.Theorem
import Concrete.Slice0EndToEnd
import Concrete.Driver.Registry

/-!
# The registered claim and continuation statements

The fixed propositions the registered chains are bound to (`Concrete.Driver.Slice0Registration`):
the public source-to-LCB statement, the driver and LLVM run statements, and the statements of the
native continuation after the registered output, including the registered gaps' fixed
propositions. They are stated independently of the proofs; the theorem-chain gate checks each
registered root against its statement and each gap against its pinned proposition.
-/

namespace Concrete.Premises

open ImageTheorem Interfaces ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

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


/-- The Interfaces LCB profile that a native image profile selects for the registry. -/
abbrev RegistryLCBProfile (profile : ImageTheorem.Profile) : Concrete.Interfaces.Profile :=
  Concrete.Slice0EndToEnd.LCBProfile profile.target profile.maxBIRSlots profile.maxImageStackBytes
    profile.maxSSAWork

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
def RegistryLCBHandoffs (profile : ImageTheorem.Profile) (tools : NativeTools)
    (resolve : ToolResolver) (output : LCBInput (RegistryLCBProfile profile))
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
    (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (output : LCBInput (RegistryLCBProfile profile)) (build : RegistryLCBBuild) : Prop :=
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
abbrev RegistryLLVMProfile (profile : ImageTheorem.Profile) : Concrete.Interfaces.Profile :=
  ⟨.llvm, profile.target, profile.maxBIRSlots, profile.maxImageStackBytes, profile.maxSSAWork⟩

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
    (output : LLVMInput (RegistryLLVMProfile profile)) : Prop :=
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
    (output : LLVMInput (RegistryLLVMProfile profile)) : Prop :=
  let modules := (output.bytesAt .component, output.bytesAt .launcher)
  let m := n.llvmModule
  let interpreted := llvmBehaviors (E := Empty) output.packageBytes
  (∀ q, m.finite modules q → m.safe modules q ∧ (∀ e ∈ m.trace modules q, m.permitted modules e) ∧
    ∃ behavior, interpreted behavior ∧
      match behavior with
      | .terminates _ trace => Contracts.TracePrefix (m.trace modules q) trace
      | .diverges trace => ∃ i, Contracts.TracePrefix (m.trace modules q) (trace i)
      | .wrong => True) ∧
  (∀ q o, m.finite modules q → m.result modules q o →
    interpreted (.terminates o (m.trace modules q))) ∧
  (∀ run, m.diverges modules run → ∃ trace, interpreted (.diverges trace) ∧
    Contracts.SameInfiniteTrace (fun i => m.trace modules (run i)) trace) ∧
  (∀ q, m.stuck modules q → interpreted .wrong)

/-- The named LLVM-path premises after `P_print` at the exact module bytes of the
registered output: `P_llvm_module_wf` and `P_llvm_module_semantics`, which a native
composition owes beyond `P_print`, then `P_toolchain[llvm]`, `P_link_inputs`, and the image
premises of `ImageTheorem.ImagePremises`. -/
def RegistryLLVMPremises {Env : Type} {profile : ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (output : LLVMInput (RegistryLLVMProfile profile))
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

/-! ## Generic pass-block contracts -/

/-- The four pass blocks' soundness from the ordered certification of their members
(`Chain.PassesCertified`), on every bundle. -/
theorem registeredMirPasses_sound
    {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile)
    (certified : Chain.PassesCertified passes .mir) : (registry passes).mirPasses.Sound :=
  Chain.RegistrySlot.sound .mirPasses certified

theorem registeredMemoryPasses_sound
    {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile)
    (certified : Chain.PassesCertified passes .memory) : (registry passes).memoryPasses.Sound :=
  Chain.RegistrySlot.sound .memoryPasses certified

theorem registeredSsaPasses_sound
    {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile)
    (certified : Chain.PassesCertified passes .ssa) : (registry passes).ssaPasses.Sound :=
  Chain.RegistrySlot.sound .ssaPasses certified

theorem registeredBirPasses_sound
    {slice : Slice} {profile : Concrete.Interfaces.Profile} (passes : Passes slice profile)
    (certified : Chain.PassesCertified passes .bir) : (registry passes).birPasses.Sound :=
  Chain.RegistrySlot.sound .birPasses certified

/-! ## Root statements of the registered chains -/

/-- **Registered LLVM run statement.** Under the exact printer premise, every successful run of
either Slice 0 route of the production bundle on an LLVM profile is realized slot by slot over
the route's slot sequence, each stage's run and accepted contract retained up to the exact LLVM
output. -/
abbrev RegistryLLVMRealizes : Prop :=
  ∀ {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source}
    {output : LLVMInput (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)},
    P_registered_print (Concrete.Slice0EndToEnd.passes
      (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)) →
    (Registry.pipeline (Concrete.Slice0EndToEnd.passes
      (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)) route).run input =
        .ok output →
    (Chain.routeSlots route).Realizes (registry (Concrete.Slice0EndToEnd.passes
      (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork))) input output

/-- **The driver's run statement.** The run `concrete build` executes on the production bundle
at an LCB profile (`Driver.run`, the typed run with stage-tagged failures) is covered by the
source-to-LCB statement at its exact output. -/
abbrev Slice0DriverRefines : Prop :=
  ∀ {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source}
    {output : LCBInput (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)},
    Driver.run (Driver.production
      (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)) route input = .ok output →
    ∃ stream ast tree program,
      (registry (Driver.production
        (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork))).lexer.run input =
          .ok stream ∧
      Lexes input stream ∧
      (registry (Driver.production
        (Concrete.Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork))).parser.run stream =
          .ok ast ∧
      ParsesWith (sliceParser slice0) stream.parserView ast ∧
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      Concrete.Slice0EndToEnd.SourceLCBRefines input.project program output

/-- **The driver's LLVM run statement.** Under the exact printer premise of the production bundle,
the run `concrete build` executes on that bundle at an LLVM profile (`Driver.run`, the typed run
with stage-tagged failures) is realized slot by slot over the route's slot sequence up to its
exact LLVM output, as `RegistryLLVMRealizes` states for the registered run. -/
abbrev Slice0DriverLLVMRealizes : Prop :=
  ∀ {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source}
    {output : LLVMInput (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)},
    P_registered_print (Driver.production
      (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)) →
    Driver.run (Driver.production
      (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)) route input = .ok output →
    (Chain.routeSlots route).Realizes (registry (Driver.production
      (Concrete.Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork))) input output

/-! ## The native continuation of a registered run

Every link of a registered chain's continuation after its registered output is a proposition
about one successful run of the chain's own bundle at the chain's own route (`NativeRun`): its
statement has type `NativeLinkStatement backend`. Its endpoints are that run's artifacts: the
input it reads, the registered output it writes, the exact module pair `concrete build` writes for
an LLVM output (`LLVMInput.bytesAt`), and the image a pinned build of exactly those bytes links.
Adjacent links of one continuation are stated over the same run, so they share the same artifact
values and bytes. The registered gaps' fixed propositions below are such statements; none is
proved or assumed: a gap blocks composition at its link until a later step discharges it. The
theorem-chain gate checks each gap's statement, instantiated at the chain's bundle and route,
against its own contract. -/

/-- A registered Slice 0 bundle: its pass bundle at every profile. -/
abbrev Bundle : Type := (profile : Concrete.Interfaces.Profile) → Passes slice0 profile

/-- The Interfaces profile on `backend` that a native image profile selects for the registry. -/
abbrev nativeProfile (backend : BackendKind) (profile : ImageTheorem.Profile) :
    Concrete.Interfaces.Profile :=
  ⟨backend, profile.target, profile.maxBIRSlots, profile.maxImageStackBytes, profile.maxSSAWork⟩

/-- One successful run of the registered bundle `passes` on `backend` and `route`, at the profile
a native image profile selects: the input it reads, the registered output it writes, and the run
itself. The native continuation of a chain is stated over this run. -/
structure NativeRun (backend : BackendKind) (passes : Bundle) (route : Route)
    (profile : ImageTheorem.Profile) where
  input : Source
  output : BackendOutput (nativeProfile backend profile)
  ran : (Registry.pipeline (passes (nativeProfile backend profile)) route).run input = .ok output

/-- The registered LCB output of an LCB run. -/
abbrev NativeRun.lcb {passes : Bundle} {route : Route} {profile : ImageTheorem.Profile}
    (run : NativeRun .lcb passes route profile) : LCBInput (RegistryLCBProfile profile) :=
  run.output

/-- The registered LLVM output of an LLVM run, whose two modules' bytes are the module pair. -/
abbrev NativeRun.llvm {passes : Bundle} {route : Route} {profile : ImageTheorem.Profile}
    (run : NativeRun .llvm passes route profile) : LLVMInput (RegistryLLVMProfile profile) :=
  run.output

/-- The statement of a link of a continuation on `backend`: a proposition about one run of a
registered bundle, whose artifacts are the link's endpoints. -/
abbrev NativeLinkStatement (backend : BackendKind) : Type :=
  (passes : Bundle) → (route : Route) → (profile : ImageTheorem.Profile) →
    NativeRun backend passes route profile → Prop

/-- **ISS-0159, LCB image obligation** (a link from the registered output to the image), in the
shape of `ImageTheorem.ImageCorrect`. Every build whose pinned handoff consumes the run's exact
output (`RegistryLCBHandoffs`) and satisfies the named LCB-path premises at it
(`RegistryLCBPremises`) yields an image that refines the output's LCB semantics in the input's
project. Neither a theorem nor a catalog premise states it yet. A proof owes, from the registry
run: (a) `output.additionalJobs = []`, since `EmitLCB.assemble` assembles only the body (Slice 0
BIR has the single entry function, and `EmitsLCB` keys the additional jobs by the non-entry
functions); (b) job validation of `output.body` from `EmitsLCB`. Composing it with
`Slice0EndToEnd.registered_refines` is the bridge `LCBImageBridge`. -/
def LCBImageGap : NativeLinkStatement .lcb := fun _ _ profile run =>
  ∀ {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
    (build : RegistryLCBBuild),
    RegistryLCBHandoffs profile tools resolve run.lcb build →
    RegistryLCBPremises n run.input.project run.lcb build →
    let source := LCBInput.Execution Empty run.input.project
    (∀ env, LaunchReady n build.image env →
      Contracts.PrefixSafety source n.process run.lcb (build.image, env)) ∧
    (∀ env, RunReady n build.image env →
      Contracts.MaximalRefinement source n.process run.lcb (build.image, env)) ∧
    ((∃ o, source.observes run.lcb o) →
      ∀ env, RunReady n build.image env → ∃ o, n.process.observes (build.image, env) o)

/-- The ISS-0159 image obligation of the production bundle, on every route and native profile:
the open step after `Slice0SourceToLCB` the premise catalog records. -/
abbrev Slice0LCBImageGap : Prop :=
  ∀ (route : Route) (profile : ImageTheorem.Profile)
    (run : NativeRun .lcb Concrete.Slice0EndToEnd.passes route profile),
    LCBImageGap Concrete.Slice0EndToEnd.passes route profile run

/-- The source program's correspondence with the modeled native process of `image`, at
observations: the source program is safe; under the launch conditions every finite process
prefix is safe; every terminating process execution under the run conditions has a terminating
source execution with the same observation, and every divergent one a divergent source execution;
and a source program that observes something makes the process observe something under the run
conditions. Traces are not related here: the source semantics carries the language's events and
the native models carry none. -/
def SourceImageObservations {Env : Type} {profile : ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (program : ConcreteSpec.Surface0.Program)
    (image : ByteArray) : Prop :=
  let src := ConcreteSpec.Slice0Source.Execution
  ProgramSafe src (project, program) ∧
  (∀ env, LaunchReady n image env → ∀ q, n.process.finite (image, env) q →
    n.process.safe (image, env) q) ∧
  (∀ env, RunReady n image env → ∀ q o, n.process.finite (image, env) q →
    n.process.result (image, env) q o →
      ∃ p, src.finite (project, program) p ∧ src.result (project, program) p o) ∧
  (∀ env, RunReady n image env → ∀ run, n.process.diverges (image, env) run →
    ∃ source, src.diverges (project, program) source) ∧
  ((∃ o, src.observes (project, program) o) →
    ∀ env, RunReady n image env → ∃ o, n.process.observes (image, env) o)

/-- **ISS-0159, LCB bridge** (a link from the source to the image, separate from the image
obligation `LCBImageGap`). For every build whose pinned handoff consumes the run's exact output
and satisfies the named LCB-path premises at it, the source program the run's own lexer and
parser produce, refined by the run's output (`SourceLCBRefines`, the conclusion of
`registered_refines`), corresponds with the build's image (`SourceImageObservations`) whenever
the image obligation's conclusion holds at that output and image, including the transfer of
observation existence from the source to the output that the obligation's progress conjunct
needs. -/
def LCBImageBridge : NativeLinkStatement .lcb := fun passes _ profile run =>
  ∀ {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
    (build : RegistryLCBBuild),
    RegistryLCBHandoffs profile tools resolve run.lcb build →
    RegistryLCBPremises n run.input.project run.lcb build →
    ∀ stream ast tree program,
      (registry (passes (nativeProfile .lcb profile))).lexer.run run.input = .ok stream →
      (registry (passes (nativeProfile .lcb profile))).parser.run stream = .ok ast →
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree →
      Concrete.Elab.surfaceProgram tree = some program →
      Concrete.Slice0EndToEnd.SourceLCBRefines run.input.project program run.lcb →
      let lcb := LCBInput.Execution Empty run.input.project
      (∀ env, LaunchReady n build.image env →
        Contracts.PrefixSafety lcb n.process run.lcb (build.image, env)) →
      (∀ env, RunReady n build.image env →
        Contracts.MaximalRefinement lcb n.process run.lcb (build.image, env)) →
      ((∃ o, lcb.observes run.lcb o) → ∀ env, RunReady n build.image env →
        ∃ o, n.process.observes (build.image, env) o) →
      SourceImageObservations n run.input.project program build.image

/-- The handoff from the exact registered LLVM `output` to the exact image: each of the two
module byte arrays `concrete build` writes (`LLVMInput.bytesAt`) is compiled to its object by a
pinned invocation of the resolved binary, and the two objects are linked in order into
`build.image`. -/
def RegistryLLVMHandoffs (profile : ImageTheorem.Profile) (tools : NativeTools)
    (resolve : ToolResolver) (output : LLVMInput (RegistryLLVMProfile profile))
    (build : RegistryLLVMBuild) : Prop :=
  (∃ pin binary, profile.invocation .llvmComponentObject pin ∧ resolve pin = some binary ∧
    tools.llvmObject pin binary (output.bytesAt .component) build.componentObject) ∧
  (∃ pin binary, profile.invocation .llvmLauncherObject pin ∧ resolve pin = some binary ∧
    tools.llvmObject pin binary (output.bytesAt .launcher) build.launcherObject) ∧
  (∃ pin binary, profile.invocation .linker pin ∧ resolve pin = some binary ∧
    tools.link pin binary [build.componentObject, build.launcherObject] build.linkInputs build.image)

/-- **ISS-0156, LLVM source composition** (a link from the source to the module pair). Under the
exact printer premise of the bundle, the run lexes and parses its input into a surface program,
with the exact lexer and parser runs and their registered judgments; that program is safe, and
every behavior the trusted LLVM interpretation gives the exact module pair the run writes
(`output.packageBytes`, the two `LLVMInput.bytesAt` arrays) is a source behavior: a termination
with the same observation and trace, reached by a safe source prefix whose events are permitted,
or a divergence with the same visible trace; no interpreted behavior goes wrong. -/
def LLVMSourceToModules : NativeLinkStatement .llvm := fun passes _ profile run =>
  P_registered_print (passes (nativeProfile .llvm profile)) →
  ∃ stream ast tree program,
    (registry (passes (nativeProfile .llvm profile))).lexer.run run.input = .ok stream ∧
    Lexes run.input stream ∧
    (registry (passes (nativeProfile .llvm profile))).parser.run stream = .ok ast ∧
    ParsesWith (sliceParser slice0) stream.parserView ast ∧
    cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
    Concrete.Elab.surfaceProgram tree = some program ∧
    let src := ConcreteSpec.Slice0Source.Execution
    let a := (run.input.project, program)
    ProgramSafe src a ∧
    ∀ behavior : Behavior (sliceLanguage slice0).operands.Event,
      llvmBehaviors run.llvm.packageBytes behavior →
      match behavior with
      | .terminates o trace => ∃ p, src.finite a p ∧ src.safe a p ∧
          (∀ e ∈ trace, src.permitted a e) ∧ src.result a p o ∧ src.trace a p = trace
      | .diverges trace => ∃ run, src.diverges a run ∧
          Contracts.SameInfiniteTrace (fun i => src.trace a (run i)) trace
      | .wrong => False

/-- **ISS-0157, LLVM module-to-image tool handoff** (a link from the module pair to the image).
Every build whose pinned tool handoff consumes the run's exact module pair
(`RegistryLLVMHandoffs`) and satisfies the named LLVM-path premises at it
(`RegistryLLVMPremises`) yields an image whose process refines the native module semantics on
that pair: prefix safety under the launch conditions and maximal refinement under the run
conditions. -/
def LLVMImageHandoffGap : NativeLinkStatement .llvm := fun _ _ profile run =>
  ∀ {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
    (build : RegistryLLVMBuild),
    RegistryLLVMHandoffs profile tools resolve run.llvm build →
    RegistryLLVMPremises n run.llvm build →
    let modules := (run.llvm.bytesAt .component, run.llvm.bytesAt .launcher)
    (∀ env, LaunchReady n build.image env →
      Contracts.PrefixSafety n.llvmModule n.process modules (build.image, env)) ∧
    (∀ env, RunReady n build.image env →
      Contracts.MaximalRefinement n.llvmModule n.process modules (build.image, env))

/-- **ISS-0159, LLVM image obligation** (a link from the source to the image). Under the exact
printer premise of the bundle, for every build whose pinned handoff consumes the run's exact
module pair and satisfies the named LLVM-path premises at it, the source program the run lexes
and parses, with the exact lexer and parser runs and their registered judgments, corresponds
with the build's image (`SourceImageObservations`). -/
def LLVMImageGap : NativeLinkStatement .llvm := fun passes _ profile run =>
  P_registered_print (passes (nativeProfile .llvm profile)) →
  ∀ {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
    (build : RegistryLLVMBuild),
    RegistryLLVMHandoffs profile tools resolve run.llvm build →
    RegistryLLVMPremises n run.llvm build →
    ∃ stream ast tree program,
      (registry (passes (nativeProfile .llvm profile))).lexer.run run.input = .ok stream ∧
      Lexes run.input stream ∧
      (registry (passes (nativeProfile .llvm profile))).parser.run stream = .ok ast ∧
      ParsesWith (sliceParser slice0) stream.parserView ast ∧
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      SourceImageObservations n run.input.project program build.image

end Concrete.Premises
