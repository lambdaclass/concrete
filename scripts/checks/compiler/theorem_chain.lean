import Lean.Elab.Command
import Concrete.Premises
import Concrete.Native.Handoff
import Concrete.Native.Build
import Concrete.Driver.Build
import ConcreteChecks.SemanticBinders
import ConcreteChecks.NativeBoundary
import ConcreteChecks.StageInterfaces.LLVMNonvacuity
import ConcreteChecks.StageInterfaces.NativeNonvacuity
import ConcreteChecks.StageInterfaces.SecondInstanceControl

/-!
Theorem-chain gate (R-0743 step 7d.1). For every registered chain (`Concrete.Driver.chains`) it
checks, against the live proof terms, that the chain's theorem is the chain composer
(`Concrete.Chain.compose`) applied to a witness that proves each slot's contract by the slot's
registered theorem, in the descriptor's pipeline order. The gate reads the registration as data
and names no slice, key count or instance of its own. A registration supplies only its selector,
its selection domain theorem, its keys and, per key, the names of its proofs (`ChainEntry`); the
premise contracts, the gap inventory and every contract compared below are the gate's own.

Composition is by construction. `Concrete.Chain.compose` is the only composition: its type takes
the route's witness (`SlotChainProof`, each slot's exact contract at the bundle, in pipeline
order), one run and its entry invariant, and concludes the chain's claim about that run, whose
native continuation takes every registered gap of the backend at that run. A root's arm must be
exactly that composer applied to the registered spine, projected to the run conclusion; nothing
else may stand between them, so a discarded argument, a repacked realization or a composition
re-proved from the stages' `*_validated` theorems is not the composer's application and fails.
The composer itself is audited once: its statement against the gate's composer contract (which
pins the run conclusion, every gap and the image conclusion), its axioms and its binders.

1. Registry fields: every field of the sealed `Registry` is exactly one descriptor slot and
   every descriptor slot is a field (reflected from the structure).
2. Route order: each route's descriptor sequence equals both an inventory written here and the
   ordered projections extracted from the sealed route construction (`Registry.pipeline` at an
   abstract bundle, through `pipelineAppend` boundaries).
3. Keys: the registration is nonempty, its keys are exactly the selection domain of its instance
   selector (`Driver.select_ok_iff` for the CLI's `Driver.select`), unique, and complete over the
   reflected backends and routes of every registered slice; every key has exactly one chain, and
   at every full profile of the key's backend the instance the selector returns at the key runs
   exactly the chain's bundle (`checkSelected`).
4. Witness: each spine's statement is exactly a `SlotChainProof` of the chain's bundle over the
   route's slot sequence at a profile of the key's backend whose other fields are universally
   quantified, with one hypothesis per registered premise, each by body the gate's contract of
   that premise (`premiseContracts`) at that bundle; the registered premises are exactly the
   premises the sealed registry's stages on the route name (`routePremises`), in pipeline order.
   Unfolding only the chain's designated adapters, its slots are the route's slots, in order,
   each proved by the slot's registered theorem; a premise enters a slot's proof only where the
   registry stage at that slot is that named premise.
5. Composer: `Concrete.Chain.compose`, at each backend, has by body the gate's composer contract
   (`composerContract`): over every bundle, route and native profile, from the route's witness,
   a run and its entry invariant, the backend's run conclusion, and every allowed gap of the
   backend at the run, in inventory order, giving the backend's image conclusion. The composer's
   report inventory (`Concrete.Chain.continuation`) is exactly the gate's gap inventory
   (`gapsOf`: issue and typed endpoints, in order), each statement is by body its contract at
   every bundle, and their conjunction is the composer's `Gaps`. A gap stands only where no proof
   exists: every other link of the continuation is proved under the named premises, and the
   composer's proved-link inventory (`Concrete.Chain.provedLinks`) is exactly the gate's
   (`provedOf`: typed endpoints and theorems), each theorem used by the composer's proof. The
   inventory admits no gap on either backend: every link follows from the run conclusion and the
   named premises (`Concrete.Chain.lcb_outputImage`, `llvm_sourceImage`), so the composer's image
   conclusion is proved outright. On LLVM the module endpoint (source to modules, the run
   conclusion) and the native endpoint (source to image) are separate links.
6. Roots and drivers: each root statement, at the key's route, is by body the gate's root
   contract: every run of the chain's bundle at the route on a profile of the key's backend with
   four independent variables, under exactly the route's named premises (the gate's contracts),
   has the backend's conclusion (`TheoremChainContracts.sourceToLCB` on LCB;
   `TheoremChainContracts.sourceToLLVM`, about the exact module pair, on LLVM). In the root's arm for the
   key's route, the proof is exactly `And.left (Concrete.Chain.compose spine run ready)` with
   `spine` the key's registered spine applied to the root's own variables. Every chain has a
   driver transfer whose statement is by body the gate's driver contract (the same conclusion for
   every typed run, `Driver.runFor`, of the instance the selector returns at the key) and whose
   proof applies the root to its own route and run.
7. Coverage, per key: every slot's binding is one value from which both its witness theorem and
   its coverage are derived (`SlotBinding`). For every key and every slot of its route, the
   coverage is in the registry coverage of that field (`coverageOf` the registration's chains),
   and the binding proves that key's own contract, written here (`expectedKind`): a stage theorem
   concludes the soundness of the field's edge at the key's bundle on the key's backend, leaving
   only `rfl` wiring or, at a stage that is a named premise, exactly that premise's contract at
   the bundle; a pass block's certification certifies the key's bundle at the field's IR point and
   its coverage is the block's soundness from that certification. Every theorem in the coverage of
   a field is bound at that field by some key whose route contains it.
8. Native run and builds: the run every gap is stated over (`Concrete.Premises.NativeRun`) is the
   successful run of the bundle at the route from its input to its output, and the native build
   records the gap contracts quantify over (`RegistryLCBBuild`, `RegistryLLVMBuild`) have exactly
   the fields written here, reflected from their own constructors.
9. Axioms: everything the gate trusts (`trustedDeclarations`: the selector and its selection
   domain theorem, every chain's bundle, slot theorems and pass-block contracts, spine, root and
   statement, driver transfer and statement, the continuation statements, the gate's own
   contracts and every `Concrete.Chain` declaration, the composer included) depends only on
   propext, Quot.sound and Classical.choice.
10. Semantic binders: the shared engine of the frozen audit (`ConcreteChecks.SemanticBinders`)
   finds no open semantic binder in the spines, driver theorems, every root and its statement,
   both run conclusions of the composer, the realization and the pass-block contract, with the
   registered bundles audited as data whose registered pass lists the audit follows
   (`auditedDeclarations`, `checkBinders`). A successful run equation is a carrier only at a
   sealed refusal type.

11. Native boundary: the native vocabulary both sides of the comparisons above are written over
   (`Concrete.ImageTheorem`: the profile and tools, the target reference, the native models, the
   launch and run conditions and the image premises) is by body the independent restatement of
   `ConcreteChecks.NativeBoundary`, so it cannot change on both sides at once. The LCB native
   antecedent is inhabited for the registered checked run of the answer source
   (`ConcreteChecks.StageInterfaces.NativeNonvacuity.answer_native_antecedent`), whose statement
   is by body the gate's antecedent (`TheoremChainContracts.lcbAntecedent`) at that run. The other
   evidence over registered runs is an inventory (`runEvidence`), each theorem by body the gate's
   contract at its run: the LCB witness of an unchecked run that traps
   (`TheoremChainContracts.lcbTrap`), and on LLVM the witnesses of a checked run that exits
   (`llvmExit`) and of an unchecked one that traps (`llvmTrap`), the suppressed launch
   (`llvmSuppressed`) and the wrong printer (`llvmWrongPrinter`). No behavior of the opaque
   `llvmBehaviors` is provable (R-0755), so the LLVM contracts are stated at the gate's own
   reference interpretation (`TheoremChainContracts.reference`), one definition that names no
   program, and they ask for the registered printer contract at every well-formed BIR
   (`registeredPrintAt`), not at the run's. The theorem the witnesses go through is
   `Concrete.Slice0EndToEnd.registered_refines_llvm_under`, by body the source-to-LLVM claim at
   every interpretation (`TheoremChainContracts.llvmUnder`); at `llvmBehaviors` its hypothesis is
   the catalog's premise (`TheoremChainContracts.llvmPremiseUnder`).

12. Traced links (step 7d.2, ISS-0157): the handoff hypothesis of each image conclusion is
   discharged for real builds. The production inventory (`Concrete.Native.tracedLinks`) is exactly
   the gate's (`tracedOf`): on each backend, the theorem that an accepted trace of the plan of a
   registered output establishes that output's handoff at the plan's profile, for the runs the
   trace records (`Concrete.Native.llvm_handoffs`, `lcb_handoffs`), and its composition with the
   composer into the traced image's source correspondence (`llvm_tracedImage`,
   `lcb_tracedImage`). Each statement is by body the gate's contract, written over the gate's own
   handoffs, premises and source correspondence and its own restatement of what a trace attests
   (`traceTools`, `traceResolve`, `traceLLVMBuild`, `traceLCBBuild`), so an attestation that admits
   unrecorded runs fails; each traced image applies the composer to its traced handoff; and each
   depends only on the standard axioms. That a trace records what the operating system ran stays
   `P_build_orchestration`.
13. Bytes and the CLI's loading (R-0760): a CLI registration (`Inputs.cli`) names the CLI's
   selection (`Driver.selectBuild`) and the reads theorem (`BuildBytes.loadCli_reads`). The
   selection is, declaration by declaration, the gate's restatement of the whole selection
   (`TheoremChainContracts.cliSelect`): its code and its auxiliary declarations' (matchers, proof
   auxiliaries) equal the restatement's syntactically, with the auxiliary names and the CLI's three
   reads taken as the restatement's, and none of them has other compiled code
   (`@[implemented_by]`, `@[extern]`). Each of the three reads (`BuildBytes.cliLocate`,
   `cliReadManifest`, `cliReadSource`) is, by definitional equality, the gate's restatement of it:
   the canonical-path check, `Concrete.toml`'s read and `IO.FS.readBinFile` of the located path.
   So the selection loads once, through `BuildBytes.loadVia` on the UTF-8 bytes of its `SOURCE`
   argument with those reads (`TheoremChainContracts.cliLoad`), runs the source limits and the
   source phase on the loaded input's stage source, and selects each target profile at the SSA
   work limit of the loaded resolution; every callback the selection passes and every use of the
   loaded result is pinned. The caller's `onLoad` is told the loaded input and returns nothing
   the selection uses (its code is the caller's, not pinned). The reads
   theorem states, by body, the gate's `TheoremChainContracts.cliReads` (in `IO`, when those
   three reads return a place, a manifest and a source, the CLI's loading returns
   `BuildBytes.load` of the argument's bytes and those bytes). Every chain then has a byte root
   (`ChainEntry.bytes`) whose statement is, by body, the gate's byte-root contract: every run from
   the bytes (`TheoremChainContracts.bytesRun`, the loading followed by the typed run of the
   key's selected instance at the production profile the resolved manifest selects), under the
   route's named premises, admitted the argument's bytes as a `.con` path, resolved the
   manifest's bytes to the run's resolution and has the backend's conclusion on the stage source
   they denote (`TheoremChainContracts.bytesPost`); its proof takes the loaded source from
   `BuildBytes.run_ok` and applies the chain's driver transfer. The byte roots are audited for
   axioms and semantic binders with the other roots.

Controls run the same checker on mutated inputs, or on mutated copies of the declarations it
inspects, and require the targeted diagnostic next to a passing baseline. A second registration
(`ConcreteChecks.StageInterfaces.SecondInstanceControl`: its own selector, chains, root and
statement) runs through the same checker unedited.
-/

/-! ## The gate's contracts

The propositions the gate compares registered statements with, written here independently of
`Concrete.Chain.Native` and `Concrete.Premises.Statements` (as `premise_catalog.lean` does for the
image step): the printer premise, the handoffs, the named native premises, the source refinement,
the source-to-image correspondence, each gap and each backend's image conclusion are restated, so
a statement replaced by `True`, a dropped conjunct or hypothesis, or a handoff consuming other
bytes than the run's fails. Each gap contract is a proposition about one run of a bundle at a
route (`Concrete.Premises.NativeRun`, whose shape the gate checks separately), and the gate checks
each gap at every bundle, route, profile and run. -/

namespace TheoremChainContracts

open Concrete Concrete.ImageTheorem Concrete.Interfaces ConcreteSpec.StageInterface
  ConcreteSpec.StageGrammar

/-- The Interfaces profile on `backend` a native image profile selects. -/
abbrev checkerProfile (backend : BackendKind) (profile : Concrete.ImageTheorem.Profile) :
    Concrete.Interfaces.Profile :=
  ⟨backend, profile.target, profile.maxBIRSlots, profile.maxImageStackBytes, profile.maxSSAWork⟩

/-- A registered Slice 0 bundle. -/
abbrev CheckerBundle : Type := (profile : Concrete.Interfaces.Profile) → Passes slice0 profile

/-- A run of a bundle on a backend and route at a native profile. -/
abbrev CheckerRun (backend : BackendKind) (passes : CheckerBundle) (route : Route)
    (profile : Concrete.ImageTheorem.Profile) : Type :=
  Concrete.Premises.NativeRun backend passes route profile

/-- The catalog's printer premise `P_print` at a bundle, restated: the frozen printer contract on
every well-formed BIR the bundle's registered LLVM edge emits successfully. The gate owns this
proposition (`TheoremChain.premiseContracts`): spine hypotheses, coverage hypotheses, root and
driver contracts and the gap contracts are compared with it, never with a catalog entry. -/
def registeredPrint {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (passes : Passes slice0 ⟨.llvm, target, maxSlots, maxStack, maxWork⟩) : Prop :=
  ∀ bir output, Concrete.Interfaces.BIR.WF (language := sliceLanguage slice0) bir →
    (registry passes).emit.run bir = .ok output →
    P_print (language := sliceLanguage slice0) bir output

def lcbOut {passes : CheckerBundle} {route : Route} {profile : Concrete.ImageTheorem.Profile}
    (run : CheckerRun .lcb passes route profile) : LCBInput (checkerProfile .lcb profile) :=
  run.output

def llvmOut {passes : CheckerBundle} {route : Route} {profile : Concrete.ImageTheorem.Profile}
    (run : CheckerRun .llvm passes route profile) : LLVMInput (checkerProfile .llvm profile) :=
  run.output

def lcbHandoff (profile : Concrete.ImageTheorem.Profile) (tools : NativeTools)
    (resolve : ToolResolver) (output : LCBInput (checkerProfile .lcb profile))
    (build : Concrete.Premises.RegistryLCBBuild) : Prop :=
  pinnedLCBRevision = some build.revision ∧
  build.compilerIdentity = LeanCompilerBackend.Verified.compilerBuildIdentity ∧
  (∃ assembly, Concrete.Backend.EmitLCB.assemble output = .ok assembly ∧
    build.bodyAssembly = assembly.toUTF8) ∧
  (∃ pin binary, profile.invocation .runtimeLowering pin ∧ resolve pin = some binary ∧
    tools.runtimeLowering pin binary output.runtimeInput build.runtimeAssembly) ∧
  (∃ pin binary, profile.invocation .bodyAssembler pin ∧ resolve pin = some binary ∧
    tools.assemble pin binary build.bodyAssembly build.bodyObject) ∧
  (∃ pin binary, profile.invocation .runtimeAssembler pin ∧ resolve pin = some binary ∧
    tools.assemble pin binary build.runtimeAssembly build.runtimeObject) ∧
  (∃ pin binary, profile.invocation .linker pin ∧ resolve pin = some binary ∧
    tools.link pin binary [build.bodyObject, build.runtimeObject] build.linkInputs build.image)

def lcbPremises {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (output : LCBInput (checkerProfile .lcb profile)) (build : Concrete.Premises.RegistryLCBBuild) :
    Prop :=
  (LeanCompilerBackend.Verified.validateJob (Concrete.Backend.LCB.job output.body) = .ok () →
    lcbPath profile.target = .lcbVerified →
    Concrete.Contracts.Refines (LCBInput.Execution Empty project) n.lcbBodyAssembly output
      (build.bodyAssembly, output.runtimeInput)) ∧
  (LeanCompilerBackend.Verified.validateJob (Concrete.Backend.LCB.job output.body) = .ok () →
    lcbPath profile.target = .lcbCompatibility →
    Concrete.Contracts.Refines (LCBInput.Execution Empty project) n.lcbBodyAssembly output
      (build.bodyAssembly, output.runtimeInput)) ∧
  Concrete.Contracts.Refines n.lcbBodyAssembly n.lcbAssembly
    (build.bodyAssembly, output.runtimeInput) (build.bodyAssembly, build.runtimeAssembly) ∧
  Concrete.Contracts.Refines n.lcbAssembly n.objectOperands
    (build.bodyAssembly, build.runtimeAssembly) [build.bodyObject, build.runtimeObject] ∧
  Concrete.Contracts.Refines n.objectOperands n.objects [build.bodyObject, build.runtimeObject]
    build.linkInputs ∧
  ImagePremises n build.linkInputs build.image

def sourceRefines (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (program : ConcreteSpec.Surface0.Program) {profile : Concrete.Interfaces.Profile}
    (output : LCBInput profile) : Prop :=
  ProgramSafe ConcreteSpec.Slice0Source.Execution (project, program) ∧
    BehaviorRefinement ConcreteSpec.Slice0Source.Execution (LCBInput.Execution Empty project)
      ConcreteSpec.Slice0Source.Execution.result (LCBInput.Execution Empty project).result
      (project, program) output

def sourceImage {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (program : ConcreteSpec.Surface0.Program)
    (image : ByteArray) : Prop :=
  ProgramSafe ConcreteSpec.Slice0Source.Execution (project, program) ∧
  (∀ env, LaunchReady n image env → ∀ q, n.process.finite (image, env) q →
    n.process.safe (image, env) q) ∧
  (∀ env, RunReady n image env → ∀ q o, n.process.finite (image, env) q →
    n.process.result (image, env) q o →
      ∃ p, ConcreteSpec.Slice0Source.Execution.finite (project, program) p ∧
        ConcreteSpec.Slice0Source.Execution.result (project, program) p o) ∧
  (∀ env, RunReady n image env → ∀ run, n.process.diverges (image, env) run →
    ∃ source, ConcreteSpec.Slice0Source.Execution.diverges (project, program) source) ∧
  ((∃ o, ConcreteSpec.Slice0Source.Execution.observes (project, program) o) →
    ∀ env, RunReady n image env → ∃ o, n.process.observes (image, env) o)

def llvmModules {profile : Concrete.Interfaces.Profile} (output : LLVMInput profile) :
    ByteArray × ByteArray :=
  (output.bytesAt .component, output.bytesAt .launcher)

def llvmHandoff (profile : Concrete.ImageTheorem.Profile) (tools : NativeTools)
    (resolve : ToolResolver) (output : LLVMInput (checkerProfile .llvm profile))
    (build : Concrete.Premises.RegistryLLVMBuild) : Prop :=
  (∃ pin binary, profile.invocation .llvmComponentObject pin ∧ resolve pin = some binary ∧
    tools.llvmObject pin binary (output.bytesAt .component) build.componentObject) ∧
  (∃ pin binary, profile.invocation .llvmLauncherObject pin ∧ resolve pin = some binary ∧
    tools.llvmObject pin binary (output.bytesAt .launcher) build.launcherObject) ∧
  (∃ pin binary, profile.invocation .linker pin ∧ resolve pin = some binary ∧
    tools.link pin binary [build.componentObject, build.launcherObject] build.linkInputs build.image)

/-- An interpretation of the bytes of an emitted module pair; the registered premises are stated at
the opaque `llvmBehaviors`. -/
abbrev Interpretation : Type := LLVMPackageBytes → Behavior (sliceLanguage slice0).operands.Event → Prop

def llvmModuleBehaviorsAt (interpreted : Interpretation) {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (output : LLVMInput (checkerProfile .llvm profile)) : Prop :=
  (∀ q, n.llvmModule.finite (llvmModules output) q →
    n.llvmModule.safe (llvmModules output) q ∧
    (∀ e ∈ n.llvmModule.trace (llvmModules output) q, n.llvmModule.permitted (llvmModules output) e) ∧
    ∃ behavior, interpreted output.packageBytes behavior ∧
      match behavior with
      | .terminates _ trace => ConcreteSpec.Transition.TracePrefix (n.llvmModule.trace (llvmModules output) q) trace
      | .diverges trace => ∃ i, ConcreteSpec.Transition.TracePrefix (n.llvmModule.trace (llvmModules output) q) (trace i)
      | .wrong => True) ∧
  (∀ q o, n.llvmModule.finite (llvmModules output) q → n.llvmModule.result (llvmModules output) q o →
    interpreted output.packageBytes (.terminates o (n.llvmModule.trace (llvmModules output) q))) ∧
  (∀ run, n.llvmModule.diverges (llvmModules output) run → ∃ trace,
    interpreted output.packageBytes (.diverges trace) ∧
    ConcreteSpec.Transition.SameInfiniteTrace (fun i => n.llvmModule.trace (llvmModules output) (run i)) trace) ∧
  (∀ q, n.llvmModule.stuck (llvmModules output) q → interpreted output.packageBytes .wrong)

def llvmPremisesAt (interpreted : Interpretation) {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (output : LLVMInput (checkerProfile .llvm profile)) (build : Concrete.Premises.RegistryLLVMBuild) :
    Prop :=
  n.llvmWellFormed (llvmModules output) ∧
  llvmModuleBehaviorsAt interpreted n output ∧
  (n.llvmWellFormed (llvmModules output) →
    Concrete.Contracts.Refines n.llvmModule n.objectOperands (llvmModules output)
      [build.componentObject, build.launcherObject]) ∧
  Concrete.Contracts.Refines n.objectOperands n.objects [build.componentObject, build.launcherObject]
    build.linkInputs ∧
  ImagePremises n build.linkInputs build.image

def llvmPremises {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (output : LLVMInput (checkerProfile .llvm profile)) (build : Concrete.Premises.RegistryLLVMBuild) :
    Prop :=
  llvmPremisesAt llvmBehaviors n output build

/-- The source-to-LCB conclusion of one run of a bundle, restated independently of
`Concrete.Chain.SourceToLCB` and `Concrete.Premises.Slice0SourceToLCB`: the exact lexer and parser
runs with their registered judgments, the decoded surface program, its safety and behavioral
refinement by the output. The conclusion every LCB root, driver transfer and composition must
have. -/
def sourceToLCB {profile : Concrete.Interfaces.Profile} (passes : Passes slice0 profile)
    (input : Source) (output : LCBInput profile) : Prop :=
  ∃ stream ast tree program,
    (registry passes).lexer.run input = .ok stream ∧
    Lexes input stream ∧
    (registry passes).parser.run stream = .ok ast ∧
    ConcreteSpec.StageGrammar.ParsesWith (ConcreteSpec.StageGrammar.sliceParser slice0) stream.parserView ast ∧
    cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
    Concrete.Elab.surfaceProgram tree = some program ∧
    sourceRefines input.project program output

/-- The source-to-LLVM conclusion of one run of a bundle at an interpretation of the emitted bytes,
restated independently of `Concrete.Chain.SourceToLLVMUnder`: the exact lexer and parser runs with
their registered judgments, the decoded surface program, its safety, and that every behavior
`interpreted` gives the output's exact module bytes is a source behavior (a safe, permitted
termination with the same observation and trace, or a divergence with the same visible trace), none
wrong. -/
def sourceToLLVMAt (interpreted : Interpretation) {profile : Concrete.Interfaces.Profile}
    (passes : Passes slice0 profile) (input : Source) (output : LLVMInput profile) : Prop :=
  ∃ stream ast tree program,
    (registry passes).lexer.run input = .ok stream ∧
    Lexes input stream ∧
    (registry passes).parser.run stream = .ok ast ∧
    ConcreteSpec.StageGrammar.ParsesWith (ConcreteSpec.StageGrammar.sliceParser slice0) stream.parserView ast ∧
    cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
    Concrete.Elab.surfaceProgram tree = some program ∧
    ProgramSafe ConcreteSpec.Slice0Source.Execution (input.project, program) ∧
    ∀ behavior : Behavior (sliceLanguage slice0).operands.Event,
      interpreted output.packageBytes behavior →
      match behavior with
      | .terminates o trace => ∃ p,
          ConcreteSpec.Slice0Source.Execution.finite (input.project, program) p ∧
          ConcreteSpec.Slice0Source.Execution.safe (input.project, program) p ∧
          (∀ e ∈ trace, ConcreteSpec.Slice0Source.Execution.permitted (input.project, program) e) ∧
          ConcreteSpec.Slice0Source.Execution.result (input.project, program) p o ∧
          ConcreteSpec.Slice0Source.Execution.trace (input.project, program) p = trace
      | .diverges trace => ∃ source,
          ConcreteSpec.Slice0Source.Execution.diverges (input.project, program) source ∧
          ConcreteSpec.Transition.SameInfiniteTrace
            (fun i => ConcreteSpec.Slice0Source.Execution.trace (input.project, program) (source i)) trace
      | .wrong => False

/-- The source-to-LLVM conclusion at the opaque `llvmBehaviors`, restated independently of
`Concrete.Chain.SourceToLLVM` and `Concrete.Premises.Slice0SourceToLLVM`: the conclusion every LLVM
root, driver transfer and composition must have. -/
def sourceToLLVM {profile : Concrete.Interfaces.Profile} (passes : Passes slice0 profile)
    (input : Source) (output : LLVMInput profile) : Prop :=
  sourceToLLVMAt llvmBehaviors passes input output

/-- The contract of the gap the continuation controls register (`TheoremChainControls.sourceGap`):
the source-to-LLVM conclusion at the run, under the bundle's printer premise. No production
inventory has it. -/
def controlGap (passes : CheckerBundle) (_route : Route)
    (profile : Concrete.ImageTheorem.Profile) (run : CheckerRun .llvm passes _route profile) : Prop :=
  registeredPrint (passes (checkerProfile .llvm profile)) →
    sourceToLLVM (passes (checkerProfile .llvm profile)) run.input (llvmOut run)

/-- The source program `passes` lexes and parses from `input`, with the exact lexer and parser
runs and their judgments, corresponds with the modeled process of `image`. -/
def sourceImageOf {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    {iprofile : Concrete.Interfaces.Profile} (passes : Passes slice0 iprofile) (input : Source)
    (image : ByteArray) : Prop :=
  ∃ stream ast tree program,
    (registry passes).lexer.run input = .ok stream ∧
    Lexes input stream ∧
    (registry passes).parser.run stream = .ok ast ∧
    ConcreteSpec.StageGrammar.ParsesWith (ConcreteSpec.StageGrammar.sliceParser slice0) stream.parserView ast ∧
    cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
    Concrete.Elab.surfaceProgram tree = some program ∧
    sourceImage n input.project program image

/-- The LCB image conclusion of a run from `input` to `output`: every build whose pinned handoff
consumes the exact output under the LCB-path premises at it yields an image the source program
corresponds with. -/
def lcbImagePost (passes : CheckerBundle) (profile : Concrete.ImageTheorem.Profile)
    (input : Source) (output : LCBInput (checkerProfile .lcb profile)) : Prop :=
  ∀ {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
    (build : Concrete.Premises.RegistryLCBBuild),
    lcbHandoff profile tools resolve output build →
    lcbPremises n input.project output build →
    sourceImageOf n (passes (checkerProfile .lcb profile)) input build.image

/-- The LLVM image conclusion of a run from `input` to `output`: every build whose pinned handoff
consumes the exact module pair under the LLVM-path premises at it yields an image the source
program corresponds with. -/
def llvmImagePost (passes : CheckerBundle) (profile : Concrete.ImageTheorem.Profile)
    (input : Source) (output : LLVMInput (checkerProfile .llvm profile)) : Prop :=
  ∀ {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
    (build : Concrete.Premises.RegistryLLVMBuild),
    llvmHandoff profile tools resolve output build →
    llvmPremises n output build →
    sourceImageOf n (passes (checkerProfile .llvm profile)) input build.image

/-- The LCB native antecedent at one output, in the gate's own terms: a build whose pinned handoff
consumes the output under the named LCB-path premises, and an environment satisfying the run
conditions (`ConcreteChecks.NativeBoundary.runReadySpec`). -/
def lcbAntecedent (profile : Concrete.ImageTheorem.Profile)
    (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (output : LCBInput (checkerProfile .lcb profile)) : Prop :=
  ∃ (build : Concrete.Premises.RegistryLCBBuild) (Env : Type) (platform : TargetReference Env profile.target)
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver) (env : Env),
    lcbHandoff profile tools resolve output build ∧ lcbPremises n project output build ∧
    ConcreteChecks.NativeBoundary.runReadySpec n build.image env

/-- The printer contract at one BIR and output, for an interpretation of the emitted bytes: the
frozen `P_print` with `llvmBehaviors` replaced by `interpreted`. -/
def printsAt (interpreted : Interpretation) {profile : Concrete.Interfaces.Profile}
    (bir : BIR (sliceLoweringLanguage slice0) profile) (output : LLVMInput profile) : Prop :=
  ProgramSafe (BIR.Execution (language := sliceLanguage slice0)) bir →
    ∀ behavior, interpreted output.packageBytes behavior →
      match behavior with
      | .terminates o trace => ∃ p,
          (BIR.Execution (language := sliceLanguage slice0)).finite bir p ∧
          (BIR.Execution (language := sliceLanguage slice0)).result bir p o ∧
          (BIR.Execution (language := sliceLanguage slice0)).trace bir p = trace
      | .diverges trace => ∃ source,
          (BIR.Execution (language := sliceLanguage slice0)).diverges bir source ∧
          ConcreteSpec.Transition.SameInfiniteTrace
            (fun i => (BIR.Execution (language := sliceLanguage slice0)).trace bir (source i)) trace
      | .wrong => False

/-- The printer contract of a bundle at an interpretation: `printsAt` at every well-formed BIR its
registered LLVM edge emits. At `llvmBehaviors` it is `registeredPrint`. -/
def registeredPrintAt (interpreted : Interpretation) {target : Concrete.Backend.LCB.Target}
    {maxSlots maxStack maxWork : Nat}
    (passes : Passes slice0 ⟨.llvm, target, maxSlots, maxStack, maxWork⟩) : Prop :=
  ∀ bir output, Concrete.Interfaces.BIR.WF (language := sliceLanguage slice0) bir →
    (registry passes).emit.run bir = .ok output → printsAt interpreted bir output

/-- The source-to-LLVM claim of the production bundle at every interpretation: under the printer
contract at that interpretation, with its full quantifier, every run has the conclusion at it. -/
def llvmUnder : Prop :=
  ∀ {interpreted : Interpretation} {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (route : Route) {input : Source} {output : LLVMInput ⟨.llvm, target, maxSlots, maxStack, maxWork⟩},
    registeredPrintAt interpreted
      (Concrete.Slice0EndToEnd.passes ⟨.llvm, target, maxSlots, maxStack, maxWork⟩) →
    (Registry.pipeline (Concrete.Slice0EndToEnd.passes ⟨.llvm, target, maxSlots, maxStack, maxWork⟩)
      route).run input = .ok output →
    sourceToLLVMAt interpreted
      (Concrete.Slice0EndToEnd.passes ⟨.llvm, target, maxSlots, maxStack, maxWork⟩) input output

/-- At the opaque `llvmBehaviors`, the parametrized printer contract is the catalog's premise. -/
def llvmPremiseUnder : Prop :=
  ∀ {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (passes : Passes slice0 ⟨.llvm, target, maxSlots, maxStack, maxWork⟩),
    registeredPrintAt llvmBehaviors passes = registeredPrint passes

/-- A safe, well-formed BIR that the bundle's registered LLVM edge prints as `bytes`. -/
def printedAs {profile : Concrete.ImageTheorem.Profile} (passes : CheckerBundle)
    (bir : BIR (sliceLoweringLanguage slice0) (checkerProfile .llvm profile)) (bytes : LLVMPackageBytes) : Prop :=
  Concrete.Interfaces.BIR.WF (language := sliceLanguage slice0) bir ∧
  ProgramSafe (BIR.Execution (language := sliceLanguage slice0)) bir ∧
  ∃ output : LLVMInput (checkerProfile .llvm profile),
    (registry (passes (checkerProfile .llvm profile))).emit.run bir = .ok output ∧ output.packageBytes = bytes

/-- The reference interpretation of a bundle's printed bytes, the only one the LLVM evidence may use.
It names no program: bytes have a behavior exactly when some safe, well-formed BIR prints as them
and every such BIR has it. It is not LLVM's meaning of the bytes. -/
def reference (passes : CheckerBundle) (profile : Concrete.ImageTheorem.Profile) : Interpretation :=
  fun bytes behavior =>
    (∃ bir, printedAs (profile := profile) passes bir bytes) ∧
    ∀ bir, printedAs (profile := profile) passes bir bytes →
      match behavior with
      | .terminates o trace => ∃ p,
          (BIR.Execution (language := sliceLanguage slice0)).finite bir p ∧
          (BIR.Execution (language := sliceLanguage slice0)).result bir p o ∧
          (BIR.Execution (language := sliceLanguage slice0)).trace bir p = trace
      | .diverges trace => ∃ source,
          (BIR.Execution (language := sliceLanguage slice0)).diverges bir source ∧
          ConcreteSpec.Transition.SameInfiniteTrace
            (fun i => (BIR.Execution (language := sliceLanguage slice0)).trace bir (source i)) trace
      | .wrong => ∃ p, (BIR.Execution (language := sliceLanguage slice0)).stuck bir p

/-- An environment satisfies the run conditions of `image`, and on it the image observes exactly
`o`. -/
def exhibits {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (image : ByteArray) (o : ConcreteSpec.Transition.Observation) : Prop :=
  ∃ env, ConcreteChecks.NativeBoundary.runReadySpec n image env ∧
    ∀ o', n.process.observes (image, env) o' ↔ o' = o

/-- The LLVM claim about one run is not vacuous, with observation `o`, in the gate's own terms and at
the reference interpretation: the bundle's printer contract holds at every well-formed BIR, the
module pair has the observation, the run has the source-to-LLVM conclusion, and a build whose pinned
handoff consumes the pair satisfies the LLVM-path premises and has an image that exhibits `o`. -/
def llvmWitness {passes : CheckerBundle} {route : Route} {profile : Concrete.ImageTheorem.Profile}
    (run : CheckerRun .llvm passes route profile) (o : ConcreteSpec.Transition.Observation) : Prop :=
  registeredPrintAt (reference passes profile) (passes (checkerProfile .llvm profile)) ∧
  (∃ trace, reference passes profile (llvmOut run).packageBytes (.terminates o trace)) ∧
  sourceToLLVMAt (reference passes profile) (passes (checkerProfile .llvm profile)) run.input (llvmOut run) ∧
  ∃ (build : Concrete.Premises.RegistryLLVMBuild) (Env : Type) (platform : TargetReference Env profile.target)
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver),
    llvmHandoff profile tools resolve (llvmOut run) build ∧
    llvmPremisesAt (reference passes profile) n (llvmOut run) build ∧
    exhibits n build.image o

/-- A checked run whose program exits, and an unchecked run whose program traps on overflow. -/
def llvmExit {passes : CheckerBundle} {profile : Concrete.ImageTheorem.Profile}
    (run : CheckerRun .llvm passes .checked profile) : Prop :=
  llvmWitness run (.returned 42 ByteArray.empty)

def llvmTrap {passes : CheckerBundle} {profile : Concrete.ImageTheorem.Profile}
    (run : CheckerRun .llvm passes .unchecked profile) : Prop :=
  ∃ site stderr, llvmWitness run (.trapped 134 .overflow site stderr)

/-- `n` with launch admission replaced by the empty relation. -/
def noLaunch {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform) :
    NativeModels Env profile platform :=
  { n with launchAdmitted := fun _ _ => False }

/-- Launch admission alone decides whether the exit is exhibited: a build and models satisfy the
handoff and the premises and exhibit it; with no launch admitted (`noLaunch`) the premises still hold, and no environment satisfies the run conditions of any image. -/
def llvmSuppressed {passes : CheckerBundle} {profile : Concrete.ImageTheorem.Profile}
    (run : CheckerRun .llvm passes .checked profile) : Prop :=
  ∃ (build : Concrete.Premises.RegistryLLVMBuild) (Env : Type) (platform : TargetReference Env profile.target)
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver),
    llvmHandoff profile tools resolve (llvmOut run) build ∧
    llvmPremisesAt (reference passes profile) n (llvmOut run) build ∧
    exhibits n build.image (.returned 42 ByteArray.empty) ∧
    llvmPremisesAt (reference passes profile) (noLaunch n) (llvmOut run) build ∧
    ∀ image env, ¬ ConcreteChecks.NativeBoundary.runReadySpec (noLaunch n) image env

/-- The bundle at a native profile with its LLVM emitter replaced. -/
def withEmitter (passes : CheckerBundle) (profile : Concrete.ImageTheorem.Profile)
    (emit : BIR (sliceLoweringLanguage slice0) (checkerProfile .llvm profile) →
      Except StageFailure (LLVMInput (checkerProfile .llvm profile))) :
    Passes slice0 (checkerProfile .llvm profile) :=
  { passes (checkerProfile .llvm profile) with emit := emit }

/-- A wrong printer is refused, for the exiting run and another: at the reference interpretation of
the registered bundle, its printer contract and the conclusion at both runs hold; with its emitter
changed only at the BIR the exiting run printed, which gets the other run's modules, the bundle runs
the exiting source to those modules, and the contract and the conclusion fail. -/
def llvmWrongPrinter {passes : CheckerBundle} {profile : Concrete.ImageTheorem.Profile}
    (run : CheckerRun .llvm passes .checked profile) (other : CheckerRun .llvm passes .unchecked profile) : Prop :=
  registeredPrintAt (reference passes profile) (passes (checkerProfile .llvm profile)) ∧
  sourceToLLVMAt (reference passes profile) (passes (checkerProfile .llvm profile)) run.input (llvmOut run) ∧
  sourceToLLVMAt (reference passes profile) (passes (checkerProfile .llvm profile)) other.input (llvmOut other) ∧
  ∃ bir emit,
    (registry (passes (checkerProfile .llvm profile))).emit.run bir = .ok (llvmOut run) ∧
    (∀ kept, kept ≠ bir → (registry (withEmitter passes profile emit)).emit.run kept =
      (registry (passes (checkerProfile .llvm profile))).emit.run kept) ∧
    (registry (withEmitter passes profile emit)).emit.run bir = .ok (llvmOut other) ∧
    (Registry.pipeline (withEmitter passes profile emit) .checked).run run.input = .ok (llvmOut other) ∧
    ¬ registeredPrintAt (reference passes profile) (withEmitter passes profile emit) ∧
    ¬ sourceToLLVMAt (reference passes profile) (withEmitter passes profile emit) run.input (llvmOut other)

/-- The LCB claim about an unchecked run whose program traps on overflow is not vacuous: the output
observes exactly the trap in the input's project, and a build whose pinned handoff consumes it
satisfies the LCB-path premises and has an image that exhibits it. -/
def lcbTrap {passes : CheckerBundle} {profile : Concrete.ImageTheorem.Profile}
    (run : CheckerRun .lcb passes .unchecked profile) : Prop :=
  ∃ site stderr,
    (∀ o', (LCBInput.Execution Empty run.input.project).observes (lcbOut run) o' ↔
      o' = .trapped 134 .overflow site stderr) ∧
    ∃ (build : Concrete.Premises.RegistryLCBBuild) (Env : Type) (platform : TargetReference Env profile.target)
      (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver),
      lcbHandoff profile tools resolve (lcbOut run) build ∧
      lcbPremises n run.input.project (lcbOut run) build ∧
      exhibits n build.image (.trapped 134 .overflow site stderr)

/-! ### Traced handoffs (step 7d.2)

What a build's trace attests, restated: a record ran the pin with the executable bytes on the
stage objects among its ordered inputs, wrote the outputs and exited 0; a pin resolves to the
executable bytes of the first record that ran it; the build records are the bytes the jobs wrote.
An attestation weakened to admit runs the trace does not record, or a build read from other
bytes, is not these by body. -/

def traceRan (t : Concrete.Native.Trace) (pin : ToolInvocation) (binary : ByteArray)
    (objects inputs outputs : List ByteArray) : Prop :=
  ∃ r ∈ t.records, r.step.pin? = some pin ∧ r.binary = binary ∧ r.localInputs = objects ∧
    r.inputs = inputs ∧ r.outputs = outputs ∧ r.exitCode = 0

def traceTools (t : Concrete.Native.Trace) : NativeTools :=
  ⟨fun pin binary input output => traceRan t pin binary [input] [input] [output],
   fun pin binary input output => traceRan t pin binary [input] [input] [output],
   fun pin binary input output => traceRan t pin binary [input] [input] [output],
   fun pin binary objects inputs image => traceRan t pin binary objects inputs [image]⟩

def traceResolve (t : Concrete.Native.Trace) : ToolResolver :=
  fun pin => (t.records.find? (·.step.pin? == some pin)).map (·.binary)

def traceProduced (t : Concrete.Native.Trace) (path : System.FilePath) : ByteArray :=
  (Concrete.Native.lookupPath path (t.records.flatMap fun r => r.step.outputs.zip r.outputs)).getD
    .empty

def traceInputs (t : Concrete.Native.Trace) (role : ToolRole) : List ByteArray :=
  ((t.records.find? (·.step.role == .handoff role)).map (·.inputs)).getD []

def traceLLVMBuild (t : Concrete.Native.Trace) : Concrete.Premises.RegistryLLVMBuild :=
  ⟨traceProduced t "component.o", traceProduced t "launcher.o", traceInputs t .linker,
    traceProduced t "llvm.exe"⟩

def traceLCBBuild (t : Concrete.Native.Trace) : Concrete.Premises.RegistryLCBBuild :=
  let identity := LeanCompilerBackend.Verified.compilerBuildIdentity
  let runtime := t.records.find? (·.step.role == .handoff .runtimeLowering)
  let recordedIdentity := if runtime.map (·.binary) = some identity.toUTF8 then identity else ""
  ⟨Concrete.Native.lcbRevision, recordedIdentity,
    (traceInputs t .bodyAssembler).headD .empty, traceProduced t "lcb_rt.s",
    traceProduced t "lcb_body.o", traceProduced t "lcb_rt.o", traceInputs t .linker,
    traceProduced t "lcb.exe"⟩

section OrderedTraceContract

open Concrete Concrete.Native Concrete.NativePolicy System

-- Pin the authorization predicate independently of the runner's refusal theorem.
example (policy : Policy) (job : Job) :
    policy.authorizes job = decide
      (job.executable ∈ ([policy.clang, policy.linker, policy.objdump] ++
        (match policy.platform with
        | .x86Linux musl | .armLinux musl => [musl.readelf]
        | .armLinuxFreestanding fs => [fs.readelf]
        | .armDarwin _ => [])) ∧
       job.launcher = (match policy.platform with
        | .x86Linux _ | .armLinux _ | .armLinuxFreestanding _ => none
        | .armDarwin sdk => some sdk.launcher)) := by
  cases h : policy.platform <;> simp [Policy.authorizes, Policy.executables, Policy.launcher, h]

def unauthorizedStep : Prop :=
  ∀ (p : Policy) (stage : FilePath) (role : Role) (job : Job),
    p.authorizes job = false →
    (Step.mk role (.process job)).run p stage =
      throw (IO.userError s!"native executable or launcher is not authorized: {job.executable.identity.path}")


def authorizedSteps : Prop :=
  ∀ {p : Policy} (ops : RunnerOps (ExceptT IO.Error Id) p) stage steps
    (event : Job), event ∈ (runStepsObserved ops stage steps).2 →
      event.executable ∈ p.executables ∧ event.launcher = p.launcher

def authorizedPlan : Prop :=
  ∀ {p : Policy} (ops : RunnerOps (ExceptT IO.Error Id) p) stage plan
    (event : Job), event ∈ (runObserved ops stage plan).2 →
      event.executable ∈ p.executables ∧ event.launcher = p.launcher

example (p : Policy) (stage : FilePath) (plan : Plan) :
    Concrete.Native.run p stage plan = runWith (runnerIO p) stage plan := rfl

example (p : Policy) (stage : FilePath) (step : Step) :
    step.run p stage = step.runWith (runnerIO p) stage := rfl

example {p : Policy} (checked : AuthorizedJob p) :
    (runnerIO p).start checked = AuthorizedJob.start checked := rfl

example {p : Policy} (checked : AuthorizedJob p) :
    let job := checked.val
    checked.start = (do
      let launcher ← job.launcher.mapM readPinned
      try
        checked.checkEnvironment
        let result ← IO.Process.output checked.spawnArgs
        return (launcher, result)
      catch e =>
        throw (IO.userError s!"run {commandContext job.executable.identity.path job.argv job.cwd}: {e}")) := rfl

example {p : Policy} (checked : AuthorizedJob p) :
    let job := checked.val
    let args := checked.spawnArgs
    job.executable ∈ p.executables ∧ job.launcher = p.launcher ∧
      args.cwd = some job.cwd ∧ args.inheritEnv = false ∧
      match p.launcher with
      | none => args.cmd = job.executable.identity.path.toString ∧ args.args = job.argv ∧
          args.env = job.env.map (fun (k, v) => (k, some v))
      | some launcher => args.cmd = launcher.path.toString ∧ args.env = #[] ∧
          args.args = #["-i", "--"] ++ job.env.map (fun (k, v) => k ++ "=" ++ v) ++
            #[job.executable.identity.path.toString] ++ job.argv :=
  checked.spawnArgs_dispatch

-- Keep the original authorization while attempting to change the job at the spawn boundary.
example {p : Policy} (checked : AuthorizedJob p) (_other : Job) :
    IO (Option ByteArray × IO.Process.Output) := by
  fail_if_success exact (runnerIO p).start ⟨_other, checked.property⟩
  exact (runnerIO p).start checked


variable (avail : List (FilePath × ByteArray)) (inputs : List Input) (bytes : List ByteArray)

example : OrderedInputs avail [] [] := trivial
example (b : ByteArray) : OrderedInputs avail [] (b :: bytes) = False := rfl
example (i : Input) : OrderedInputs avail (i :: inputs) [] = False := rfl
example (i : Identity) (b : ByteArray) :
    OrderedInputs avail (.pinned i :: inputs) (b :: bytes) =
      (hexDigest b = some i.digest ∧ OrderedInputs avail inputs bytes) := rfl
example (p : FilePath) (b : ByteArray) :
    OrderedInputs avail (.local p :: inputs) (b :: bytes) =
      (lookupPath p avail = some b ∧ OrderedInputs avail inputs bytes) := rfl

example : OrderedJobs avail [] [] := trivial
example (r : Record) (rs : List Record) : OrderedJobs avail [] (r :: rs) = False := rfl
example (s : Step) (ss : List Step) : OrderedJobs avail (s :: ss) [] = False := rfl
example (s : Step) (ss : List Step) (r : Record) (rs : List Record) :
    OrderedJobs avail (s :: ss) (r :: rs) =
      (r.step = s ∧ r.exitCode = 0 ∧ r.outputs.length = s.outputs.length ∧
        (match s.action with
         | .process job => hexDigest r.binary = some job.executable.identity.digest
         | .lowerRuntime .. => r.binary = lcbIdentity.toUTF8) ∧
        (match (match s.action with
                | .process job => job.launcher
                | .lowerRuntime .. => none), r.launcher with
         | none, none => True
         | some id, some bytes => hexDigest bytes = some id.digest
         | _, _ => False) ∧
        OrderedInputs avail s.inputs r.inputs ∧
        OrderedJobs (avail ++ s.outputs.zip r.outputs) ss rs) := rfl

def tracedJobs : Prop :=
  ∀ {plan : Plan} {trace : Trace},
    check plan trace = .ok () → OrderedJobs plan.roots plan.steps trace.records

example (p : Policy) (lang : String) (cwd input output : FilePath) :
    (p.codeJob lang cwd input output).launcher = p.launcher := rfl

example (p : Policy) (cwd : FilePath) (objects : Array FilePath) (output : FilePath) :
    (p.link cwd objects output).launcher = p.launcher := rfl

example (p : Policy) (cwd : FilePath) {profile : Interfaces.Profile}
    (output : Interfaces.LLVMInput profile) (plan : Plan)
    (planned : llvmPlan p cwd output = .ok plan) :
    plan.steps.getLast?.map Step.inputs = some (match p.platform with
      | .x86Linux m | .armLinux m =>
        [.pinned m.crt1, .pinned m.crti, .local "component.o", .local "launcher.o",
          .pinned m.libc, .pinned m.crtn]
      | .armLinuxFreestanding fs => [.local "component.o", .local "launcher.o", .pinned fs.entry]
      | .armDarwin sdk =>
        [.local "component.o", .local "launcher.o", .pinned sdk.libSystem] ++
          sdk.stubs.toList.map Input.pinned) := by
  rw [llvmPlan_linkInputs planned]
  cases p.platform <;> simp [Platform.orderedLinkInputs]

example (p : Policy) (cwd : FilePath) {profile : Interfaces.Profile}
    (output : Interfaces.LCBInput profile) (plan : Plan)
    (body : {body : String // Concrete.Backend.EmitLCB.assemble output = .ok body})
    (planned : lcbPlanSelected p cwd output body = .ok plan) :
    plan.steps.getLast?.map Step.inputs = some (match p.platform with
      | .x86Linux m | .armLinux m =>
        [.pinned m.crt1, .pinned m.crti, .local "lcb_body.o", .local "lcb_rt.o",
          .pinned m.libc, .pinned m.crtn]
      | .armLinuxFreestanding fs => [.local "lcb_body.o", .local "lcb_rt.o", .pinned fs.entry]
      | .armDarwin sdk =>
        [.local "lcb_body.o", .local "lcb_rt.o", .pinned sdk.libSystem] ++
          sdk.stubs.toList.map Input.pinned) := by
  rw [lcbPlanSelected_linkInputs planned]
  cases p.platform <;> simp [Platform.orderedLinkInputs]

end OrderedTraceContract

def lcbTracedRuntime : Prop :=
  ∀ {p : Concrete.NativePolicy.Policy} {cwd : System.FilePath} {profile : Concrete.ImageTheorem.Profile}
    {output : LCBInput (checkerProfile .lcb profile)} {plan : Concrete.Native.Plan}
    {trace : Concrete.Native.Trace},
    Concrete.Native.lcbPlan p cwd output = .ok plan → Concrete.Native.check plan trace = .ok () →
    Concrete.Native.lowerRuntime profile.target output.runtimeInput = .ok (traceLCBBuild trace).runtimeAssembly

/-- An accepted trace of the plan of an LLVM output establishes the output's handoff at the plan's
profile, for the runs it records. -/
def llvmTracedHandoff : Prop :=
  ∀ {p : Concrete.NativePolicy.Policy} {cwd : System.FilePath} {profile : Concrete.ImageTheorem.Profile}
    {output : LLVMInput (checkerProfile .llvm profile)} {plan : Concrete.Native.Plan}
    {trace : Concrete.Native.Trace},
    Concrete.Native.llvmPlan p cwd output = .ok plan → Concrete.Native.check plan trace = .ok () →
    llvmHandoff (plan.profile profile) (traceTools trace) (traceResolve trace) output
      (traceLLVMBuild trace)

/-- An accepted trace of the plan of an LCB output establishes the output's handoff at the plan's
profile, for the runs it records. -/
def lcbTracedHandoff : Prop :=
  ∀ {p : Concrete.NativePolicy.Policy} {cwd : System.FilePath} {profile : Concrete.ImageTheorem.Profile}
    {output : LCBInput (checkerProfile .lcb profile)} {plan : Concrete.Native.Plan}
    {trace : Concrete.Native.Trace},
    Concrete.Native.lcbPlan p cwd output = .ok plan → Concrete.Native.check plan trace = .ok () →
    lcbHandoff (plan.profile profile) (traceTools trace) (traceResolve trace) output
      (traceLCBBuild trace)

/-- For a run of an LCB chain from a ready input, the image an accepted trace of the run's plan
linked corresponds with the source program under the named LCB-path premises at the traced
build. -/
def lcbTracedImage : Prop :=
  ∀ {bundle : CheckerBundle} {route : Route} {profile : Concrete.ImageTheorem.Profile},
    Concrete.Chain.SlotChainProof (bundle (checkerProfile .lcb profile))
      (Concrete.Chain.routeSlots route) →
    ∀ (run : CheckerRun .lcb bundle route profile),
    (Registry.pipeline (bundle (checkerProfile .lcb profile)) route).Ready run.input →
    ∀ {p : Concrete.NativePolicy.Policy} {cwd : System.FilePath} {plan : Concrete.Native.Plan}
      {trace : Concrete.Native.Trace},
    Concrete.Native.lcbPlan p cwd (lcbOut run) = .ok plan → Concrete.Native.check plan trace = .ok () →
    ∀ {Env : Type} {platform : TargetReference Env profile.target}
      (n : NativeModels Env (plan.profile profile) platform),
    lcbPremises n run.input.project (lcbOut (profile := profile) run) (traceLCBBuild trace) →
    sourceImageOf n (bundle (checkerProfile .lcb profile)) run.input (traceLCBBuild trace).image

/-- For a run of an LLVM chain from a ready input, the image an accepted trace of the run's plan
linked corresponds with the source program under the named LLVM-path premises at the traced
build. The printer premise is the witness's. -/
def llvmTracedImage : Prop :=
  ∀ {bundle : CheckerBundle} {route : Route} {profile : Concrete.ImageTheorem.Profile},
    Concrete.Chain.SlotChainProof (bundle (checkerProfile .llvm profile))
      (Concrete.Chain.routeSlots route) →
    ∀ (run : CheckerRun .llvm bundle route profile),
    (Registry.pipeline (bundle (checkerProfile .llvm profile)) route).Ready run.input →
    ∀ {p : Concrete.NativePolicy.Policy} {cwd : System.FilePath} {plan : Concrete.Native.Plan}
      {trace : Concrete.Native.Trace},
    Concrete.Native.llvmPlan p cwd (llvmOut run) = .ok plan → Concrete.Native.check plan trace = .ok () →
    ∀ {Env : Type} {platform : TargetReference Env profile.target}
      (n : NativeModels Env (plan.profile profile) platform),
    llvmPremises n (llvmOut (profile := profile) run) (traceLLVMBuild trace) →
    sourceImageOf n (bundle (checkerProfile .llvm profile)) run.input (traceLLVMBuild trace).image

/-! ### The CLI's input path (R-0760)

What `concrete build` reads and how it loads it, restated: the run of a chain from the bytes the
CLI reads (`bytesRun`), what a byte root concludes about them (`bytesPost`), the CLI's reads and
loading (`cliLocate`, `cliReadManifest`, `cliReadSource`, `cliLoad`), and that loading as the
loading of the bytes its reads return (`cliReads`). -/

/-- The run from the bytes `concrete build` reads: their loading (`BuildBytes.load`), then `run`
(the selected instance's typed run in the gate) at the production profile whose SSA work limit the
resolved manifest selects, on the loaded stage source, with the backend's refusal. -/
def bytesRun (backend : BackendKind) (target : Concrete.Backend.LCB.Target)
    (run : (work : Nat) → Source →
      Except Concrete.Driver.Failure (BackendOutput (Concrete.Driver.productionProfile backend target work)))
    (bytes : Concrete.Driver.BuildBytes) :
    Except Concrete.Refusal (Σ resolution : Concrete.Driver.Project.Resolution,
      BackendOutput (Concrete.Driver.productionProfile backend target
        (Concrete.Driver.ssaWorkOf resolution.settings))) := do
  let loaded ← bytes.load
  let output ← (run (Concrete.Driver.ssaWorkOf loaded.resolution.settings)
    loaded.input.stageSource).mapError (Concrete.Driver.Failure.toRefusal backend)
  return ⟨loaded.resolution, output⟩

/-- A byte root's conclusion: the argument's exact bytes admit a path naming a `.con` file, the
manifest's bytes resolve to the run's resolution, and `post` holds of the stage source that path
and the source file's bytes denote. -/
def bytesPost (bytes : Concrete.Driver.BuildBytes) (resolution : Concrete.Driver.Project.Resolution)
    (post : ConcreteSpec.Core.SourcePath → Prop) : Prop :=
  ∃ path, ConcreteSpec.Core.SourcePath.parse (.ofBytes bytes.path.data.toList) = .ok path ∧
    Concrete.Driver.conFile path = true ∧
    Concrete.Driver.Project.resolve bytes.manifest = .ok resolution ∧ post path

/-- The CLI's location of `SOURCE`, restated: the canonical paths of the file and of the working
directory, refused unless the first is the second joined with `SOURCE`. -/
def cliLocate (source : System.FilePath) :
    ExceptT Concrete.Refusal IO (System.FilePath × System.FilePath) := do
  let path ← Concrete.Driver.toolIO "resolve source path" (IO.FS.realPath source)
  let root ← Concrete.Driver.toolIO "resolve project root" (IO.FS.realPath ".")
  unless path == root / source do
    throw (.usageError "source path must be canonical and project-relative")
  return (path, root)

/-- The CLI's manifest read, restated: `Concrete.toml` at the located root
(`Project.readManifest`), which tells `onRead` the bytes read. -/
def cliReadManifest (onRead : ByteArray → IO Unit) (place : System.FilePath × System.FilePath) :
    ExceptT Concrete.Refusal IO (Option ByteArray) :=
  ExceptT.mk do
    return (← Concrete.Driver.Project.readManifest onRead (place.2 / "Concrete.toml")).mapError
      Concrete.Refusal.manifest

/-- The CLI's source read, restated: the bytes of the file at the located path. -/
def cliReadSource (place : System.FilePath × System.FilePath) :
    ExceptT Concrete.Refusal IO ByteArray :=
  Concrete.Driver.toolIO "read source" (IO.FS.readBinFile place.1)

/-- The CLI's loading, restated: `loadVia` on `SOURCE`'s UTF-8 bytes with the CLI's three reads. -/
def cliLoad (source : System.FilePath) (onRead : ByteArray → IO Unit) :
    ExceptT Concrete.Refusal IO Concrete.Driver.Loaded :=
  Concrete.Driver.BuildBytes.loadVia source.toString.toUTF8 (cliLocate source)
    (cliReadManifest onRead) cliReadSource

/-- The CLI's loading is the loading of the bytes its reads return, in `IO`: when the CLI's three
reads, run in turn from the world `w₀`, return a place, `manifest` and `bytes`, `cliLoad` from
`w₀` returns `BuildBytes.load` of `SOURCE`'s UTF-8 bytes, `manifest` and `bytes`. -/
def cliReads : Prop :=
  ∀ (source : System.FilePath) (onRead : ByteArray → IO Unit) {w₀ w₁ w₂ w₃ : Void IO.RealWorld}
    {place : System.FilePath × System.FilePath} {manifest : Option ByteArray} {bytes : ByteArray},
    (cliLocate source).run w₀ = .ok (.ok place) w₁ →
    (cliReadManifest onRead place).run w₁ = .ok (.ok manifest) w₂ →
    (cliReadSource place).run w₂ = .ok (.ok bytes) w₃ →
    ∃ w, (cliLoad source onRead).run w₀ =
      .ok (Concrete.Driver.BuildBytes.load ⟨source.toString.toUTF8, manifest, bytes⟩) w

section CliSelection

open Concrete.Driver Concrete.Backend System

/-- The CLI's selection, restated whole: the CLI's loading (`cliLoad`: `SOURCE`'s UTF-8 bytes and
the gate's three reads, of which the manifest's tells `onManifest` its bytes), then, from what it
returns, the manifest bytes it read (recorded in the selection for the receipt), the caller's observation of the loaded input
(`onLoad`, whose result the selection does not use), the SSA work limit and policy stack budget of
its resolution, the source limits (`sourceLimitRefusal`) on the loaded input's stage source, the
source phase of the first requested backend at that backend's source profile on that stage
source, each requested backend's target phase at the production profile the target and that work
limit select, through the shared claim selection (`selectClaim cliClaims`), and the interim stack
policy (`stackPolicyRefusal`) of the resolution. The gate requires the code of the registered selection to be this
code (`checkCli`), so every callback, every argument and every use of what the loading returns
is pinned, not only the loading's. -/
def cliSelect (source : FilePath) (backend : Option Interfaces.BackendKind)
    (target : ExceptT Refusal IO LCB.Target) (onManifest : ByteArray → IO Unit)
    (onLoad : Concrete.Stages.Input → IO Unit) :
    ExceptT Refusal IO Selection := do
  let loaded ← BuildBytes.loadVia source.toString.toUTF8 (cliLocate source)
    (cliReadManifest onManifest) cliReadSource
  let manifestBytes := loaded.manifest
  let resolution := loaded.resolution
  let input := loaded.input
  onLoad input
  let ssaWork := ssaWorkOf resolution.settings
  let policyMaxStackBytes := imageStackBytesOf resolution.settings
  if let some refusal := sourceLimitRefusal input.stageSource then throw refusal
  let keyOf (b : Interfaces.BackendKind) : Concrete.Driver.InstanceKey :=
    ⟨ConcreteSpec.StageInterface.slice0, b, .checked⟩
  let selectAt (b : Interfaces.BackendKind) (p : ProfileFor b) :
      ExceptT Refusal IO (ClaimSelection (fun _ => Unit) (keyOf b) p) :=
    liftExcept (selectClaim cliClaims (keyOf b) p (cliClaim (keyOf b)))
  let first : Interfaces.BackendKind := if backend == some .llvm then .llvm else .lcb
  let front ← selectAt first (sourceProfile first)
  let admitted ← liftExcept (front.sourcePhase input.stageSource)
  let target ← target
  let lcb ← if backend == some .llvm then pure none else do
    let sel ← selectAt .lcb ⟨productionProfile .lcb target ssaWork, rfl⟩
    let output : Interfaces.LCBInput (productionProfile .lcb target ssaWork) ←
      liftExcept (sel.finish admitted)
    let body ← match h : EmitLCB.assemble output with
      | .ok body => pure (⟨body, h⟩ : {body : String // EmitLCB.assemble output = .ok body})
      | .error e => throw (LCB.assembleRefusal e)
    pure (some (⟨output, body⟩ :
      (output : Interfaces.LCBInput (productionProfile .lcb target ssaWork)) ×
        {body : String // EmitLCB.assemble output = .ok body}))
  let llvm ← if backend == some .lcb then pure none else do
    let sel ← selectAt .llvm ⟨productionProfile .llvm target ssaWork, rfl⟩
    some <$> liftExcept (sel.finish admitted)
  if let some refusal := stackPolicyRefusal resolution.settings first then throw refusal
  return ⟨.checked, resolution.version, target, ssaWork, policyMaxStackBytes, llvm, lcb,
    input, resolution.identity, manifestBytes⟩

end CliSelection

end TheoremChainContracts

open Lean Meta Elab Command Term
open Concrete.Interfaces Concrete.Chain Concrete.Driver ConcreteSpec.StageInterface

namespace TheoremChain

/-! ## The gate's own inventories -/

private def lowering : List Name :=
  [`mirPasses, `lowerMemory, `memoryPasses, `buildSSA, `ssaPasses, `buildBIR, `birPasses, `emit]

/-- The expected field order of each route, written independently of the descriptor. -/
private def expectedRoute : Route → List Name
  | .checked => [`lexer, `parser, `elaborator, `admission, `lowerCore] ++ lowering
  | .unchecked => [`lexer, `parser, `elaborator, `eligibility, `typing, `lowerUnchecked] ++ lowering

private def standardAxioms : List Name := [``propext, ``Quot.sound, ``Classical.choice]

/-- The premise catalog the gate owns: each premise a registry stage may name, with the gate's
contract of its proposition at a bundle. A stage's named premise outside this list fails. -/
def premiseContracts : List (String × Name) :=
  [("P_print", ``TheoremChainContracts.registeredPrint)]

/-- A gap the gate's inventory admits on `backend`: its issue, its typed endpoints and its pinned
contract, a proposition about one run of a bundle at a route (`TheoremChainContracts`)
(docs/decisions.md, step 7d.1). -/
structure AllowedGap (backend : BackendKind) where
  issue : String
  source : NativePoint backend
  target : NativePoint backend
  contract : Name

/-- The gap inventory of each backend, in the order the composer conjoins its gaps. Neither has
any: every link is proved under the named premises. -/
def gapsOf : (backend : BackendKind) → List (AllowedGap backend)
  | .lcb => []
  | .llvm => []

/-- The proved links of each backend's continuation the gate's inventory admits: their typed
endpoints and theorems. Every link between the run's artifacts follows from the named premises, so
it is proved, not a gap: on LCB the output refines the link inputs
(the handoff's assembly validates the body job, so the selected body premise applies), the link
inputs refine the image's process, the two give the output-to-image link, and the run conclusion
with it gives the source-to-image correspondence; on LLVM the run conclusion relates the source to
the module pair (the module endpoint), the link inputs refine the module pair, the image's process
refines the link inputs, and the run conclusion with the module semantics gives the
source-to-image correspondence (the native endpoint). -/
def provedOf : (backend : BackendKind) → List (NativePoint backend × NativePoint backend × List Name)
  | .lcb =>
    [(.output, .linkInputs, [``Concrete.Chain.lcb_output_linkInputs]),
     (.linkInputs, .image, [``Concrete.Chain.linkInputs_image_launch, ``Concrete.Chain.linkInputs_image_run]),
     (.output, .image, [``Concrete.Chain.lcb_outputImage]),
     (.source, .image, [``Concrete.Chain.lcb_sourceImage])]
  | .llvm =>
    [(.source, .modules, [``Concrete.Chain.route_refines_llvm]),
     (.modules, .linkInputs, [``Concrete.Chain.llvm_modules_linkInputs]),
     (.linkInputs, .image, [``Concrete.Chain.linkInputs_image_launch, ``Concrete.Chain.linkInputs_image_run]),
     (.source, .image, [``Concrete.Chain.llvm_sourceImage])]

/-- The fields of the native build records the gap contracts quantify over, written here. -/
def expectedBuilds : List (Name × List (Name × Name)) :=
  [(``Concrete.Premises.RegistryLCBBuild,
     [(`revision, ``String), (`compilerIdentity, ``String), (`bodyAssembly, ``ByteArray),
      (`runtimeAssembly, ``ByteArray), (`bodyObject, ``ByteArray), (`runtimeObject, ``ByteArray),
      (`linkInputs, ``List), (`image, ``ByteArray)]),
   (``Concrete.Premises.RegistryLLVMBuild,
     [(`componentObject, ``ByteArray), (`launcherObject, ``ByteArray), (`linkInputs, ``List),
      (`image, ``ByteArray)])]

/-- The selection domain of a registration's instance selector: exactly its keys. -/
def SelectionDomainOf
    (select : (key : Concrete.Driver.InstanceKey) → Except Concrete.Refusal (ExecutableInstance key))
    (keys : List Concrete.Driver.InstanceKey) : Prop :=
  ∀ key : Concrete.Driver.InstanceKey, (∃ inst, select key = .ok inst) ↔ key ∈ keys

/-! ## Term inspection -/

private def lastName (n : Name) : Name :=
  match n with
  | .str _ s => Name.mkSimple s
  | _ => n

/-- Unfold the named theorems and definitions wherever they head an application. -/
private def unfoldNamed (names : List Name) (e : Expr) : MetaM Expr :=
  Core.transform e (pre := fun e => do
    let .const c us := e.getAppFn | return .continue
    unless names.contains c do return .continue
    let info ← getConstInfo c
    let some value := info.value? (allowOpaque := true) | return .continue
    return .visit ((value.instantiateLevelParams info.levelParams us).beta e.getAppArgs))

/-- Peel binding structure at the head: metadata, `let`s, `have`s and beta-redexes. A local
bound and never used disappears here. -/
private partial def peel (e : Expr) : Expr :=
  match e with
  | .mdata _ b => peel b
  | .letE _ _ v b _ => peel (b.instantiate1 v)
  | _ =>
    if e.isAppOf ``letFun && e.getAppNumArgs ≥ 4 then
      peel (mkAppN (e.getArg! 3 |>.beta #[e.getArg! 2]) (e.getAppArgs.extract 4 e.getAppNumArgs))
    else
      let e' := e.headBeta
      if e' == e then e else peel e'

/-- The slots of a witness term, in order, with each slot's proof. -/
private partial def witnessSlots (e : Expr) : MetaM (List (Name × Expr)) := do
  let e := peel e
  match e.getAppFn with
  | .const ``SlotChainProof.nil _ => return []
  | .const ``SlotChainProof.cons _ =>
    let args := e.getAppArgs
    match args[6]?.map Expr.getAppFn with
    | some (Expr.const slot _) => return (lastName slot, args[8]!) :: (← witnessSlots args[9]!)
    | _ => throwError "a slot is not a constructor"
  | f => throwError "the witness is not a slot chain at {f}"

/-- The registry fields a sealed pipeline term reads, in order, unfolding the route
construction and keeping each folded pass block as its field. -/
private partial def sealedFields (e : Expr) : MetaM (List Name) := do
  let e ← whnfCore e
  match e.getAppFn with
  | .const ``Pipeline.done _ => return []
  | .const ``Pipeline.next _ =>
    let stage := e.getAppArgs[4]!
    let field := match stage.getAppFn with
      | .const ``AdmissionEntry.toStage _ => `admission
      | .const c _ => lastName c
      | _ => `unknown
    return field :: (← sealedFields e.getAppArgs[5]!)
  | .const ``pipelineAppend _ =>
    return (← sealedFields e.getAppArgs[3]!) ++ (← sealedFields e.getAppArgs[4]!)
  | .const c _ =>
    if (`Concrete.Interfaces.Registry).isPrefixOf c && lastName c != `pipeline then
      return [lastName c]
    let info ← getConstInfo c
    let some value := info.value? | throwError "cannot unfold {c} in the sealed route"
    sealedFields ((value.instantiateLevelParams info.levelParams e.getAppFn.constLevels!).beta
      e.getAppArgs)
  | .proj _ i s =>
    let s ← whnf s
    sealedFields s.getAppArgs[s.getAppNumArgs - (1 - i)]!
  | f => throwError "unexpected sealed route term {f}"

private def routeCtor : Route → Name
  | .checked => ``Route.checked
  | .unchecked => ``Route.unchecked

private def backendCtor : BackendKind → Name
  | .lcb => ``BackendKind.lcb
  | .llvm => ``BackendKind.llvm

private def routeName (r : Route) : Name := lastName (routeCtor r)
private def backendName (b : BackendKind) : Name := lastName (backendCtor b)

private def keyName (key : Concrete.Driver.InstanceKey) : String :=
  s!"slice {key.slice.val} {backendName key.backend} {routeName key.route}"

/-- The head of an application, by name when it is a constant. -/
private def headName (e : Expr) : MetaM String := do
  match e.getAppFn with
  | .const c _ => return toString c
  | f => return toString (← ppExpr f)

/-! ## The checker -/

/-- The checker's inputs: what a registration supplies. Controls mutate them. -/
structure Inputs where
  fields : Array Name
  chains : List ChainEntry
  keys : List Concrete.Driver.InstanceKey
  selector : Name := ``select
  selection : Name := ``select_ok_iff
  /-- The CLI's input path, when the registration is the CLI's: its selection, whose code must load
  through `BuildBytes.loadVia` alone, with the CLI's reads, and run the source phase on what it
  loaded; and the theorem that, at those reads in `IO`, the loading is `load` of the bytes the reads
  return. When set, every chain has a byte root. -/
  cli : Option (Name × Name) := some (``selectBuild, ``BuildBytes.loadCli_reads)

private def fail {α : Type} (message : String) : MetaM (Except String α) := return .error message

private def checkFields (fields : Array Name) : MetaM (Except String Unit) := do
  let slots := allSlots.map (·.slot.field)
  for field in fields do
    unless (slots.filter (· == field)).length == 1 do
      return .error s!"{field}: unclassified registry field"
  for slot in slots do
    unless fields.contains slot do return .error s!"{slot}: descriptor slot is no registry field"
  return .ok ()

private def checkRoutes : MetaM (Except String Unit) := do
  for route in [Route.checked, Route.unchecked] do
    let descriptor := (routeSlots route).fields
    unless descriptor == expectedRoute route do
      return .error s!"route order: the descriptor differs from the expected inventory"
    let sealed ← withLocalDeclD `slice (mkConst ``Slice) fun slice =>
      withLocalDeclD `profile (mkConst ``Profile) fun profile => do
        let passesTy := mkApp2 (mkConst ``Passes) slice profile
        withLocalDeclD `passes passesTy fun passes => do
          let pipeline := mkApp4 (mkConst ``RoutePipeline.pipeline) slice profile
            (mkConst (routeCtor route))
            (mkApp4 (mkConst ``Registry.pipeline) slice profile passes (mkConst (routeCtor route)))
          sealedFields pipeline
    unless sealed == descriptor do
      return .error s!"route order: the sealed construction reads {sealed}"
  return .ok ()

/-- The key as a term. -/
private def keyExpr (key : Concrete.Driver.InstanceKey) : Expr :=
  mkApp3 (mkConst ``Concrete.Driver.InstanceKey.mk)
    (mkApp (mkConst ``ConcreteSpec.Core.SliceId.mk) (toExpr key.slice.n))
    (mkConst (backendCtor key.backend)) (mkConst (routeCtor key.route))

private def checkKeys (inputs : Inputs) : MetaM (Except String Unit) := do
  if inputs.keys.isEmpty then return .error "an empty registration: no registered key"
  let some info := (← getEnv).find? inputs.selection | fail s!"{inputs.selection}: no selection domain theorem"
  unless (info.type.find? (·.isConstOf inputs.selector)).isSome do
    return .error s!"{inputs.selection}: not a selection domain of {inputs.selector}"
  let keys ← mkListLit (mkConst ``Concrete.Driver.InstanceKey) (inputs.keys.map keyExpr)
  unless ← isDefEq info.type (mkApp2 (mkConst ``SelectionDomainOf) (mkConst inputs.selector) keys) do
    return .error s!"{inputs.selection}: the registered keys are not the selection domain"
  let backends := (← getConstInfoInduct ``BackendKind).ctors
  let routes := (← getConstInfoInduct ``Route).ctors
  for key in inputs.keys do
    for b in backends do
      for r in routes do
        let same := inputs.keys.filter fun k =>
          k.slice == key.slice && backendCtor k.backend == b && routeCtor k.route == r
        unless same.length == 1 do
          return .error s!"slice {key.slice.val}: {same.length} keys for {lastName b} {lastName r}"
  for key in inputs.keys do
    match (inputs.chains.filter (·.key == key)).length with
    | 0 => return .error s!"missing chain for {keyName key}"
    | 1 => pure ()
    | _ => return .error s!"duplicate chain for {keyName key}"
  for entry in inputs.chains do
    unless inputs.keys.contains entry.key do
      return .error s!"a chain for {keyName entry.key} outside the selection domain"
  return .ok ()

/-- The registration's selector at every chain's key returns an instance whose bundle, at every
full profile of the key's backend, is the chain's bundle: the executable the key selects is the
bundle the chain's spine proves. -/
private def checkSelected (inputs : Inputs) (entry : ChainEntry) : MetaM (Except String Unit) := do
  let selected ← whnf (mkApp (mkConst inputs.selector) (keyExpr entry.key))
  unless selected.isAppOfArity ``Except.ok 3 do
    return .error s!"{inputs.selector} refuses {keyName entry.key}: {← ppExpr selected}"
  let inst := selected.appArg!
  let profileTy := mkApp (mkConst ``Concrete.Driver.ProfileFor) (mkConst (backendCtor entry.key.backend))
  withLocalDeclD `profile profileTy fun p => do
    let run ← mkAppM ``Concrete.Driver.ExecutableInstance.passes #[inst, p]
    let chain := mkApp (mkConst entry.passes) (← mkAppM ``Subtype.val #[p])
    unless ← isDefEq run chain do
      return .error s!"{inputs.selector} at {keyName entry.key} does not select the chain's bundle {entry.passes}"
    return .ok ()

/-- The kind the registry assigns to the stage at `field` in `registry passes`, when the field
is a stage. -/
private def stageKind? (registryExpr : Expr) (field : Name) : MetaM (Option Expr) := do
  try
    let stage ← mkAppM (`Concrete.Interfaces.Registry ++ field) #[registryExpr]
    let kind ← whnf (← mkAppM ``Stage.kind #[stage])
    return some kind
  catch _ => return none

private def namedPremiseKind (id : String) : Expr :=
  mkApp (mkConst ``Concrete.Contracts.EvidenceKind.namedPremise) (mkStrLit id)

/-- Run `k` on the chain's bundle at a profile of the key's backend whose other fields are
variables. -/
private def withKeyBundle {α : Type} (entry : ChainEntry) (k : Expr → MetaM α) : MetaM α :=
  withLocalDeclD `target (mkConst ``Concrete.Backend.LCB.Target) fun target =>
  withLocalDeclD `slots (mkConst ``Nat) fun slots =>
  withLocalDeclD `stack (mkConst ``Nat) fun stack =>
  withLocalDeclD `work (mkConst ``Nat) fun work => do
    let profile := mkAppN (mkConst ``Profile.mk)
      #[mkConst (backendCtor entry.key.backend), target, slots, stack, work]
    k (mkApp (mkConst entry.passes) profile)

/-- The gate's contract of premise `id` at `bundle`. -/
private def premiseAt (id : String) (bundle : Expr) : MetaM (Except String Expr) := do
  let some (_, contract) := premiseContracts.find? (·.1 == id)
    | return .error s!"{id} is no premise of the gate's catalog"
  try return .ok (← mkAppM contract #[bundle])
  catch _ => return .error s!"{id}'s contract does not apply at {← ppExpr bundle}"

/-- The premises the sealed registry's stages on the key's route name at `registryExpr`, in
pipeline order, each with the gate's contract: the only premises a chain may assume. -/
private def routePremises (entry : ChainEntry) (registryExpr : Expr) :
    MetaM (Except String (List (String × Name))) := do
  let mut found : List (String × Name) := []
  for s in (routeSlots entry.key.route).slots do
    let some kind ← stageKind? registryExpr s.slot.field | continue
    unless kind.isAppOfArity ``Concrete.Contracts.EvidenceKind.namedPremise 1 do continue
    let .lit (.strVal id) := kind.appArg! | return .error s!"{s.slot.field}: a named premise without a literal id"
    let some (_, contract) := premiseContracts.find? (·.1 == id)
      | return .error s!"{s.slot.field}: {id} is no premise of the gate's catalog"
    unless found.any (·.1 == id) do found := found ++ [(id, contract)]
  return .ok found

/-- Check one witness: its statement, then its slots and their proofs. -/
private def checkSpine (entry : ChainEntry) : MetaM (Except String Unit) := do
  let some info := (← getEnv).find? entry.spine | fail s!"{entry.spine}: no such witness"
  let some value := info.value? (allowOpaque := true) | fail s!"{entry.spine}: no proof term"
  -- The registered premises are exactly the premises the registry's stages on the route name,
  -- in pipeline order.
  let named ← withKeyBundle entry fun bundle => do routePremises entry (← mkAppM ``registry #[bundle])
  let named ← match named with
    | .ok n => pure n
    | .error e => return .error s!"{entry.spine}: {e}"
  let ids := entry.premises.map Concrete.Premises.Key.id
  unless ids == named.map (·.1) do
    return .error s!"{entry.spine}: premises {ids}, but the route's stages name {named.map (·.1)}"
  -- The statement: the profile's fields after the backend, then one hypothesis per premise, each
  -- the gate's contract of that premise at the chain's bundle.
  let statement ← forallTelescope info.type fun xs concl => do
    unless concl.isAppOfArity ``SlotChainProof 6 do
      return Except.error s!"{entry.spine}: not a chain witness"
    let passes := concl.getAppArgs[2]!
    unless passes.isAppOfArity entry.passes 1 do
      return .error s!"{entry.spine}: not a witness for the chain's bundle {entry.passes}"
    let profile ← whnf passes.getAppArgs[0]!
    let fieldsOk := profile.isAppOfArity ``Profile.mk 5 &&
      profile.getAppArgs[0]! == Lean.mkConst (backendCtor entry.key.backend)
    let quantified := profile.getAppArgs.extract 1 5
    unless fieldsOk && quantified.all (·.isFVar) && quantified.toList.eraseDups.length == 4 &&
        xs.extract 0 4 == quantified do
      return .error s!"{entry.spine}: not at an arbitrary profile of the key's backend: {← ppExpr profile}"
    let hypotheses := xs.extract 4 xs.size
    unless hypotheses.size == named.length do
      match hypotheses[named.length]? with
      | some extra => return .error s!"{entry.spine}: hypothesis of type {← ppExpr (← inferType extra)}"
      | none => return .error s!"{entry.spine}: {hypotheses.size} hypotheses for {named.length} registered premises"
    for (h, (id, _)) in hypotheses.toList.zip named do
      let ty ← inferType h
      let .ok expected ← premiseAt id passes | return .error s!"{entry.spine}: {id} has no contract at the chain's bundle"
      unless ← withDefault (isDefEq ty expected) do
        return .error s!"{entry.spine}: hypothesis of type {← ppExpr ty} is not the gate's {id} contract at the chain's bundle"
    let seq := concl.getAppArgs[5]!
    unless seq == mkApp (mkConst ``routeSlots) (mkConst (routeCtor entry.key.route)) do
      return .error s!"{entry.spine}: index failure, the witness is over {← ppExpr seq}, not the route's slot sequence"
    return .ok ()
  if let .error e := statement then return .error e
  -- The proof: the route's slots in order, each by its registered theorem.
  lambdaTelescope value fun xs body => do
    let body ← unfoldNamed entry.adapters body
    let slots ← try witnessSlots body catch e => return .error s!"{entry.spine}: {← e.toMessageData.toString}"
    let expected := (routeSlots entry.key.route).slots
    unless slots.map (·.1) == expected.map (·.slot.field) do
      return .error s!"{entry.spine}: slot order {slots.map (·.1)}"
    let registryExpr ← do
      let ty ← inferType (mkAppN value xs)
      mkAppM ``registry #[ty.getAppArgs[2]!]
    for ((field, proof), slot) in slots.zip expected do
      let theoremName := (entry.binding slot).witness
      let proof := peel proof
      if proof.isFVar then
        return .error s!"{entry.spine}: {field} is an assumed hypothesis, expected {theoremName}"
      unless proof.getAppFn.isConstOf theoremName do
        return .error s!"{entry.spine}: {field} is proved by {proof.getAppFn}, expected {theoremName}"
      for (x, i) in xs.toList.zipIdx do
        if i < 4 || !proof.containsFVar x.fvarId! then continue
        let some id := named[i - 4]?.map (·.1) | return .error s!"{entry.spine}: {field}'s proof uses a hypothesis"
        unless (← stageKind? registryExpr field) == some (namedPremiseKind id) do
          return .error s!"{entry.spine}: {field}'s proof uses {id}, which is not that stage's named premise"
    return .ok ()

/-! ## Contracts of the roots, driver transfers and the composer

The gate writes the proposition every root, driver transfer and the composer must state, from the
key, the chain's bundle, the key's selected instance and the registry; the registration names
only the theorems and the statements it claims, and each statement is compared by body with the
gate's contract (`isDefEq`). A route-quantified statement is compared at the key's route. -/

/-- The conclusion the gate requires of a chain on `backend` about one run from `input` to
`output` of `bundle`: source-to-LCB refinement on LCB (`sourceToLCB`), source-to-module-pair
refinement on LLVM (`sourceToLLVM`). -/
private def runPost (backend : BackendKind) (bundle input output : Expr) : MetaM Expr :=
  match backend with
  | .lcb => mkAppM ``TheoremChainContracts.sourceToLCB #[bundle, input, output]
  | .llvm => mkAppM ``TheoremChainContracts.sourceToLLVM #[bundle, input, output]

/-- `∀ target slots stack work input output, premises → ran → post` at a profile of the key's
backend whose other fields are the bound variables: `bundleOf profile` is the bundle the premises
and the conclusion are about, and `ranOf profile input output` the run hypothesis. The premises
are the registry's named premises on the key's route, each the gate's contract. -/
private def runContract (entry : ChainEntry) (bundleOf : Expr → MetaM Expr)
    (ranOf : Expr → Expr → Expr → MetaM Expr) : MetaM (Except String Expr) :=
  withLocalDeclD `target (mkConst ``Concrete.Backend.LCB.Target) fun target =>
  withLocalDeclD `slots (mkConst ``Nat) fun slots =>
  withLocalDeclD `stack (mkConst ``Nat) fun stack =>
  withLocalDeclD `work (mkConst ``Nat) fun work => do
    let profile := mkAppN (mkConst ``Profile.mk)
      #[mkConst (backendCtor entry.key.backend), target, slots, stack, work]
    let bundle ← bundleOf profile
    let premises ← match ← routePremises entry (← mkAppM ``registry #[bundle]) with
      | .ok p => pure p
      | .error e => return .error s!"{entry.spine}: {e}"
    withLocalDeclD `input (mkConst ``Source) fun input =>
    withLocalDeclD `output (mkApp (mkConst ``BackendOutput) profile) fun output => do
      let premiseTys := premises.toArray.map fun (id, p) => (Name.mkSimple id, fun _ => mkAppM p #[bundle])
      withLocalDeclsD premiseTys fun hs => do
        withLocalDeclD `ran (← ranOf profile input output) fun ran => do
          let post ← runPost entry.key.backend bundle input output
          return .ok (← mkForallFVars (#[target, slots, stack, work, input, output] ++ hs ++ #[ran]) post)

/-- `lhs = .ok output` at the error and value types of `lhs`. -/
private def okEq (lhs output : Expr) : MetaM Expr := do
  let ty ← whnf (← inferType lhs)
  unless ty.isAppOfArity ``Except 2 do throwError "not a run: {← ppExpr ty}"
  mkEq lhs (← mkAppOptM ``Except.ok #[some ty.appFn!.appArg!, some ty.appArg!, some output])

/-- The registered pipeline's run of `bundle` at `route`. -/
private def registryRan (route bundle input output : Expr) : MetaM Expr := do
  okEq (← mkAppM ``RoutePipeline.run #[← mkAppM ``Registry.pipeline #[bundle, route], input]) output

/-- The full profile `⟨profile, rfl⟩` of the key's backend. -/
private def profileFor (entry : ChainEntry) (profile : Expr) : MetaM Expr := do
  let backend := Lean.mkConst (backendCtor entry.key.backend)
  let pred ← withLocalDeclD `p (Lean.mkConst ``Profile) fun p => do
    mkLambdaFVars #[p] (← mkEq (← mkAppM ``Profile.backend #[p]) backend)
  return mkApp4 (Lean.mkConst ``Subtype.mk [Level.one]) (Lean.mkConst ``Profile) pred profile (← mkEqRefl backend)

/-- The instance the registration's selector returns at the key. -/
private def selectedInstance (inputs : Inputs) (entry : ChainEntry) : MetaM (Except String Expr) := do
  let selected ← whnf (mkApp (mkConst inputs.selector) (keyExpr entry.key))
  unless selected.isAppOfArity ``Except.ok 3 do
    return .error s!"{inputs.selector} refuses {keyName entry.key}: {← ppExpr selected}"
  return .ok selected.appArg!

/-- The contract of the chain's root: every run of the chain's bundle at the key's route, under
the route's named premises, has the backend's conclusion (`runPost`). -/
private def rootContract (entry : ChainEntry) : MetaM (Except String Expr) :=
  runContract entry (fun profile => pure (mkApp (mkConst entry.passes) profile))
    fun profile input output =>
      registryRan (mkConst (routeCtor entry.key.route)) (mkApp (mkConst entry.passes) profile) input output

/-- The contract of the chain's driver transfer: every typed run of the key's selected instance at
a full profile (`Driver.runFor`, the run `concrete build` executes), under the route's named
premises of the instance's bundle, has the backend's conclusion about that bundle. -/
private def driverContract (inputs : Inputs) (entry : ChainEntry) : MetaM (Except String Expr) := do
  let .ok inst ← selectedInstance inputs entry | return .error s!"{inputs.selector}: no instance at {keyName entry.key}"
  let bundleOf := fun profile => do
    mkAppM ``Concrete.Driver.ExecutableInstance.passes #[inst, ← profileFor entry profile]
  runContract entry bundleOf fun profile input output => do
    okEq (← mkAppM ``Concrete.Driver.runFor #[inst, ← profileFor entry profile, input]) output

/-- A statement at the key's route: a statement quantified over a route, instantiated at it, or
the statement itself. -/
private def atRoute (entry : ChainEntry) (statement : Expr) : MetaM (Except String Expr) :=
  forallTelescopeReducing statement fun xs body => do
    let routes ← xs.filterM fun x => return (← inferType x).isConstOf ``Route
    match routes with
    | #[] => return .ok statement
    | #[r] =>
      let rest := xs.filter (· != r)
      return .ok ((← mkForallFVars rest body).replaceFVar r (mkConst (routeCtor entry.key.route)))
    | _ => return .error "quantifies over more than one route"

/-- `statement` is a proposition whose body, at the key's route, is `contract`. -/
private def matchesContract (entry : ChainEntry) (statement : Name) (contract : Except String Expr)
    (what : String) : MetaM (Except String Unit) := do
  let contract ← match contract with
    | .ok c => pure c
    | .error e => return .error s!"{statement}: no {what} contract at {keyName entry.key}: {e}"
  let some info := (← getEnv).find? statement | return .error s!"{statement}: no statement"
  unless info.type == mkSort Level.zero do return .error s!"{statement}: not a proposition"
  let .ok stated ← atRoute entry (mkConst statement) | return .error s!"{statement}: quantifies over more than one route"
  unless ← isDefEq stated contract do
    return .error s!"{statement}: at {keyName entry.key} it is not the gate's {what} contract"
  return .ok ()

/-- The image conclusion the gate requires of a run on `backend` from `input` to `output` of
`bundle` at the native profile `profile`. -/
private def imagePost (backend : BackendKind) (bundle profile input output : Expr) : MetaM Expr :=
  match backend with
  | .lcb => mkAppM ``TheoremChainContracts.lcbImagePost #[bundle, profile, input, output]
  | .llvm => mkAppM ``TheoremChainContracts.llvmImagePost #[bundle, profile, input, output]

/-- The conjunction, in order, of `props` (`True` for none). -/
private def conj : List Expr → Expr
  | [] => mkConst ``True
  | [p] => p
  | p :: ps => mkApp2 (mkConst ``And) p (conj ps)

/-- Run `k` on an abstract bundle, route, native profile and run of `backend`. -/
private def withRun {α : Type} (backend : BackendKind) (k : Expr → Expr → Expr → Expr → MetaM α) :
    MetaM α :=
  withLocalDeclD `bundle (mkConst ``TheoremChainContracts.CheckerBundle) fun bundle =>
  withLocalDeclD `route (mkConst ``Route) fun route =>
  withLocalDeclD `profile (mkConst ``Concrete.ImageTheorem.Profile) fun profile => do
    let runTy := mkAppN (mkConst ``TheoremChainContracts.CheckerRun)
      #[mkConst (backendCtor backend), bundle, route, profile]
    withLocalDeclD `run runTy fun run => k bundle route profile run

/-- The composer contract at `backend`: for every bundle, route and native profile, the route's
witness at the bundle, a run and its entry invariant give the backend's run conclusion, and
every gap of the gate's inventory for the backend at the run, conjoined in order, gives the
backend's image conclusion. -/
private def composerContract (backend : BackendKind) : MetaM Expr :=
  withRun backend fun bundle route profile run => do
    let iprofile := mkApp2 (mkConst ``TheoremChainContracts.checkerProfile)
      (mkConst (backendCtor backend)) profile
    let passes := mkApp bundle iprofile
    let input ← mkAppM ``Concrete.Premises.NativeRun.input #[run]
    let output ← mkAppM ``Concrete.Premises.NativeRun.output #[run]
    let spineTy ← mkAppM ``SlotChainProof #[passes, mkApp (mkConst ``routeSlots) route]
    let readyTy ← mkAppM ``RoutePipeline.Ready #[← mkAppM ``Registry.pipeline #[passes, route], input]
    withLocalDeclD `spine spineTy fun spine =>
    withLocalDeclD `ready readyTy fun ready => do
      let gaps := (gapsOf backend).map fun g => mkAppN (mkConst g.contract) #[bundle, route, profile, run]
      let claim := mkApp2 (mkConst ``And) (← runPost backend passes input output)
        (← mkArrow (conj gaps) (← imagePost backend bundle profile input output))
      mkForallFVars #[bundle, route, profile, spine, run, ready] claim

/-- The composer, at each backend, states the gate's composer contract. -/
def checkComposer (composer : Name) : MetaM (Except String Unit) := do
  let some info := (← getEnv).find? composer | return .error s!"{composer}: no composer"
  unless info matches .thmInfo _ do return .error s!"{composer}: not a theorem"
  for b in [BackendKind.lcb, .llvm] do
    let ok ← try
        let ty ← instantiateForall info.type #[mkConst (backendCtor b)]
        withDefault <| isDefEq ty (← composerContract b)
      catch _ => pure false
    unless ok do
      return .error s!"{composer}: at {backendName b} it is not the gate's composer contract"
  return .ok ()

/-- A gap statement is a proposition about one run of a bundle on `backend` at a route, and its
body, at every bundle, route, native profile and run, is its pinned contract. -/
private def checkGapBody (backend : BackendKind) (issue : String) (contract statement : Name) :
    MetaM (Except String Unit) := do
  let some info := (← getEnv).find? statement
    | return .error s!"gap {issue}: no statement {statement}"
  let expectedTy ← withRun backend fun bundle route profile run => do
    mkForallFVars #[bundle, route, profile] (← mkArrow (← inferType run) (mkSort .zero))
  unless ← isDefEq info.type expectedTy do
    return .error s!"gap {issue}: {statement} is not a proposition about a run of a bundle"
  let pinned ← try
      withRun backend fun bundle route profile run => do
        let args := #[bundle, route, profile, run]
        withDefault <| isDefEq (mkAppN (mkConst statement) args) (mkAppN (mkConst contract) args)
    catch _ => pure false
  unless pinned do
    return .error s!"widened gap {issue}: {statement} is not its pinned contract"
  return .ok ()

/-- The composer's continuation inventory on `backend` (`links`, `Concrete.Chain.continuation` in
production) is exactly the gate's (`gapsOf`): the same issues at the same typed endpoints, in
order, each statement by body its contract; and the composer's gaps (`gaps`,
`Concrete.Chain.Gaps` in production) are their conjunction in that order. `allowed` is another
inventory only in the controls of a registered gap, which production has none of. -/
def checkContinuation (backend : BackendKind) (links : List (Gap backend)) (gaps : Name)
    (allowed : List (AllowedGap backend) := gapsOf backend) : MetaM (Except String Unit) := do
  for link in links do
    let ends := s!"{link.source.name} -> {link.target.name}"
    unless allowed.any (·.issue == link.issue) do
      return .error s!"{backendName backend} continuation: unregistered gap {link.issue}"
    unless allowed.any fun g => g.issue == link.issue && g.source == link.source && g.target == link.target do
      return .error s!"{backendName backend} continuation: gap {link.issue} at other endpoints ({ends})"
  for g in allowed do
    let present := links.filter fun l => l.issue == g.issue && l.source == g.source && l.target == g.target
    unless present.length == 1 do
      return .error s!"{backendName backend} continuation: missing gap {g.issue} ({g.source.name} -> {g.target.name})"
  unless links.map (fun l => (l.issue, l.source, l.target)) == allowed.map (fun g => (g.issue, g.source, g.target)) do
    return .error s!"{backendName backend} continuation: its gaps are not in the inventory's order"
  for (link, g) in links.zip allowed do
    if let .error e ← checkGapBody backend link.issue g.contract link.statement then
      return .error s!"{backendName backend} continuation: {e}"
  let conjoined ← try
      withRun backend fun bundle route profile run => do
        let args := #[bundle, route, profile, run]
        let stated := mkAppN (Lean.mkConst gaps) (#[Lean.mkConst (backendCtor backend)] ++ args)
        withDefault <| isDefEq stated (conj (links.map fun l => mkAppN (Lean.mkConst l.statement) args))
    catch _ => pure false
  unless conjoined do
    return .error s!"{backendName backend} continuation: {gaps} is not the conjunction of its gaps"
  return .ok ()

/-- The `Concrete.Chain` theorems the proof of `root` uses, directly or through other
`Concrete.Chain` declarations. -/
private partial def chainUses (root : Name) : MetaM (List Name) := do
  let env ← getEnv
  let rec visit (todo : List Name) (seen : List Name) : List Name :=
    match todo with
    | [] => seen
    | n :: rest =>
      if seen.contains n then visit rest seen else
      let next := match env.find? n with
        | some info => match info.value? (allowOpaque := true) with
          | some v => v.getUsedConstants.toList.filter fun c => (`Concrete.Chain).isPrefixOf c
          | none => []
        | none => []
      visit (next ++ rest) (n :: seen)
  return visit [root] []

/-- The composer's proved-link inventory on `backend` (`links`, `Concrete.Chain.provedLinks` in
production) is exactly the gate's (`provedOf`: typed endpoints and theorems, in order), and each
listed theorem is a theorem the composer's proof uses, so a reported link is the link the
composition consumes. -/
def checkProvedLinks (backend : BackendKind) (links : List (ProvedLink backend)) (composer : Name) :
    MetaM (Except String Unit) := do
  unless links.map (fun l => (l.source, l.target, l.proofs)) == provedOf backend do
    return .error s!"{backendName backend} continuation: its proved links are not the gate's inventory"
  let used ← chainUses composer
  for link in links do
    for proof in link.proofs do
      let some info := (← getEnv).find? proof
        | return .error s!"{backendName backend} continuation: no theorem {proof}"
      unless info matches .thmInfo _ do
        return .error s!"{backendName backend} continuation: {proof} is not a theorem"
      unless used.contains proof do
        return .error s!"{backendName backend} continuation: {composer} does not use {proof} ({link.source.name} -> {link.target.name})"
  return .ok ()

/-- A structure the gate reflects has exactly the fields written here, of exactly these types
(the head constant of each field's type), and its own constructor takes exactly them. -/
def checkStructure (name : Name) (expected : List (Name × Name)) : MetaM (Except String Unit) := do
  let env ← getEnv
  unless isStructure env name do return .error s!"{name}: not a structure"
  unless getStructureFields env name == (expected.map (·.1)).toArray do
    return .error s!"{name}: its fields are {getStructureFields env name}, not {expected.map (·.1)}"
  let ctor := getStructureCtor env name
  unless ctor.numParams == 0 do return .error s!"{name}: a parameterized structure"
  forallTelescope ctor.type fun xs result => do
    unless result.isConstOf name && xs.size == expected.length do
      return .error s!"{name}: its constructor does not build it from exactly its fields"
    for (x, (field, head)) in xs.toList.zip expected do
      let ty ← whnf (← inferType x)
      unless ty.getAppFn.isConstOf head do
        return .error s!"{name}: field {field} is of type {← ppExpr ty}, not {head}"
      if head == ``List then
        unless ty.appArg!.isConstOf ``ByteArray do
          return .error s!"{name}: field {field} is of type {← ppExpr ty}, not List ByteArray"
    return .ok ()

/-- Check one root: its statement against the gate's root contract, and its arm for the key's
route: exactly the chain composer applied to the key's spine at the root's own variables,
projected to the run conclusion. -/
private def checkRoot (entry : ChainEntry) : MetaM (Except String Unit) := do
  let some info := (← getEnv).find? entry.root | fail s!"{entry.root}: no such theorem"
  let some value := info.value? (allowOpaque := true) | fail s!"{entry.root}: no proof term"
  if let .error e ← matchesContract entry entry.rootStatement (← rootContract entry) "root" then
    return .error e
  unless ← isDefEq info.type (mkConst entry.rootStatement) do
    return .error s!"{entry.root}: its statement is not {entry.rootStatement}"
  lambdaTelescope value fun xs body => do
    let routeVar ← xs.findM? fun x => return (← inferType x).isConstOf ``Route
    let arm ← match routeVar with
      | some v => whnfR ((body.abstract #[v]).instantiate1 (mkConst (routeCtor entry.key.route)))
      | none => whnfR body
    let arm := peel arm
    let route := routeName entry.key.route
    let claim? := if arm.isAppOfArity ``And.left 3 then some (peel arm.appArg!) else
      match arm with
      | .proj ``And 0 c => some (peel c)
      | _ => none
    let some claim := claim?
      | return .error s!"{entry.root}: the {route} arm is {← headName arm}, not the chain composer's run conclusion"
    unless claim.isAppOfArity ``Concrete.Chain.compose 7 do
      return .error s!"{entry.root}: the {route} arm projects {← headName claim}, not the chain composer"
    let spine := peel claim.getAppArgs[4]!
    unless spine.getAppFn.isConstOf entry.spine do
      return .error s!"{entry.root}: the {route} arm composes {← headName spine}, not its witness {entry.spine}"
    for a in spine.getAppArgs do
      let a ← whnfR a
      unless a.isFVar && xs.contains a do
        return .error s!"{entry.root}: its witness {entry.spine} is applied to {← ppExpr a}, not the root's own variables"
    return .ok ()

/-- Check the driver transfer every chain has: its statement against the gate's driver contract
at the key's selected instance, and that its proof applies the root to its own route and run. -/
private def checkDriver (inputs : Inputs) (entry : ChainEntry) : MetaM (Except String Unit) := do
  let (driver, statement) := entry.driver
  let some info := (← getEnv).find? driver | fail s!"{driver}: no such theorem"
  let some value := info.value? (allowOpaque := true) | fail s!"{driver}: no proof term"
  if let .error e ← matchesContract entry statement (← driverContract inputs entry) "driver" then
    return .error e
  unless ← isDefEq info.type (mkConst statement) do
    return .error s!"{driver}: its statement is not {statement}"
  lambdaTelescope value fun xs body => do
    let body := peel (← whnfR body)
    unless body.getAppFn.isConstOf entry.root do
      return .error s!"{driver}: does not apply {entry.root}, but {← headName body}"
    if let some routeVar ← xs.findM? fun x => return (← inferType x).isConstOf ``Route then
      unless body.getAppArgs.contains routeVar do
        return .error s!"{driver}: applies {entry.root} at another route"
    let some ran := xs.back? | return .error s!"{driver}: has no run"
    unless body.getAppArgs.back?.any (·.containsFVar ran.fvarId!) do
      return .error s!"{driver}: does not apply {entry.root} to its own run"
    return .ok ()

/-- The contract of the chain's byte root: every run from the bytes `concrete build` reads
(`TheoremChainContracts.bytesRun` of the key's selected instance, on every target, at the
production profile whose SSA work limit the resolved manifest selects), under the route's named
premises of the instance's bundle at that profile, admitted the argument's bytes as a `.con` path,
resolved the manifest's bytes to the run's resolution and has the backend's conclusion on the stage
source that path and the source file's bytes denote (`TheoremChainContracts.bytesPost`). -/
private def bytesContract (inputs : Inputs) (entry : ChainEntry) : MetaM (Except String Expr) := do
  let .ok inst ← selectedInstance inputs entry
    | return .error s!"{inputs.selector}: no instance at {keyName entry.key}"
  let backend := Lean.mkConst (backendCtor entry.key.backend)
  withLocalDeclD `target (mkConst ``Concrete.Backend.LCB.Target) fun target => do
  let run ← withLocalDeclD `work (mkConst ``Nat) fun work =>
    withLocalDeclD `input (mkConst ``Source) fun input => do
      let profile ← mkAppM ``productionProfile #[backend, target, work]
      mkLambdaFVars #[work, input] (← mkAppM ``runFor #[inst, ← profileFor entry profile, input])
  let outputOf := fun resolution => do
    let work ← mkAppM ``ssaWorkOf #[← mkAppM ``Project.Resolution.settings #[resolution]]
    let profile ← mkAppM ``productionProfile #[backend, target, work]
    return (profile, mkApp (mkConst ``BackendOutput) profile)
  let family ← withLocalDeclD `resolution (mkConst ``Project.Resolution) fun r => do
    mkLambdaFVars #[r] (← outputOf r).2
  withLocalDeclD `bytes (mkConst ``BuildBytes) fun bytes =>
  withLocalDeclD `resolution (mkConst ``Project.Resolution) fun resolution => do
    let (profile, outputTy) ← outputOf resolution
    let bundle ← mkAppM ``ExecutableInstance.passes #[inst, ← profileFor entry profile]
    let premises ← match ← routePremises entry (← mkAppM ``registry #[bundle]) with
      | .ok p => pure p
      | .error e => return .error s!"{entry.spine}: {e}"
    withLocalDeclD `output outputTy fun output => do
      let premiseTys := premises.toArray.map fun (id, p) => (Name.mkSimple id, fun _ => mkAppM p #[bundle])
      withLocalDeclsD premiseTys fun hs => do
        let pair ← mkAppOptM ``Sigma.mk
          #[some (mkConst ``Project.Resolution), some family, some resolution, some output]
        let ran ← okEq (← mkAppM ``TheoremChainContracts.bytesRun #[backend, target, run, bytes]) pair
        withLocalDeclD `ran ran fun ran => do
          let post ← withLocalDeclD `path (mkConst ``ConcreteSpec.Core.SourcePath) fun path => do
            mkLambdaFVars #[path] (← runPost entry.key.backend bundle
              (← mkAppM ``BuildBytes.stageSource #[bytes, path]) output)
          let claim ← mkAppM ``TheoremChainContracts.bytesPost #[bytes, resolution, post]
          return .ok (← mkForallFVars (#[target, bytes, resolution, output] ++ hs ++ #[ran]) claim)

/-- Check the chain's byte root, which a CLI registration requires: its statement against the
gate's byte-root contract at the key's selected instance, and that its proof takes the loaded
source from the run on the bytes (`BuildBytes.run_ok`) and applies the chain's driver transfer. -/
private def checkBytes (inputs : Inputs) (entry : ChainEntry) : MetaM (Except String Unit) := do
  if inputs.cli.isNone then return .ok ()
  let some (root, statement) := entry.bytes
    | fail s!"{keyName entry.key}: no root over the bytes concrete build reads"
  let some info := (← getEnv).find? root | fail s!"{root}: no such theorem"
  unless info matches .thmInfo _ do return .error s!"{root}: not a theorem"
  let some value := info.value? (allowOpaque := true) | fail s!"{root}: no proof term"
  if let .error e ← matchesContract entry statement (← bytesContract inputs entry) "byte root" then
    return .error e
  unless ← isDefEq info.type (mkConst statement) do
    return .error s!"{root}: its statement is not {statement}"
  let used := value.getUsedConstants
  unless used.contains ``BuildBytes.run_ok do
    return .error s!"{root}: does not take the loaded source from {``BuildBytes.run_ok}"
  unless used.contains entry.driver.1 do
    return .error s!"{root}: does not apply the driver transfer {entry.driver.1}"
  return .ok ()

/-- The CLI's reads, each named in the production selection with the gate's restatement it must be
definitionally equal to (`checkCli`). -/
private def cliReadPairs : List (Name × Name) :=
  [(``BuildBytes.cliLocate, ``TheoremChainContracts.cliLocate),
   (``BuildBytes.cliReadManifest, ``TheoremChainContracts.cliReadManifest),
   (``BuildBytes.cliReadSource, ``TheoremChainContracts.cliReadSource)]

/-- `e` with every constant `rename` maps replaced. -/
private def renameConstants (rename : Name → Option Name) (e : Expr) : Expr :=
  e.replace fun
    | .const n us => (rename n).map (.const · us)
    | _ => none

/-- Whether `code`, a declaration of the production side, is `gate`, the gate's restatement of it,
up to the names `rename` maps: the same kind, the same type and (for a definition) the same value,
syntactically, and neither replaced in compiled code (`@[implemented_by]`, `@[extern]`). The
auxiliary declarations `code` names under its own name (its matchers and proof auxiliaries) are
compared with the restatement's the same way. A difference is reported with the constants one side
uses and the other does not. -/
private partial def sameCode (rename : Name → Option Name) (code gate : Name) :
    MetaM (Except String Unit) := do
  let rec go (todo : List (Name × Name)) (seen : NameSet) : MetaM (Except String Unit) := do
    match todo with
    | [] => return .ok ()
    | (p, g) :: rest =>
      if seen.contains p then return ← go rest seen
      let env ← getEnv
      let some pi := env.find? p | return .error s!"{p}: no declaration"
      let some gi := env.find? g
        | return .error s!"{p}: the gate's restatement {gate} has no counterpart {g}"
      if let some impl := Compiler.getImplementedBy? env p then
        return .error s!"{p}: its compiled code is {impl} (@[implemented_by]), not its definition"
      if isExtern env p then return .error s!"{p}: its compiled code is external (@[extern])"
      let kindOf : ConstantInfo → String
        | .thmInfo _ => "theorem" | .defnInfo _ => "definition" | _ => "other"
      unless kindOf pi == kindOf gi && kindOf pi != "other" do
        return .error s!"{p}: a {kindOf pi}, the gate's {g} a {kindOf gi}"
      let differ (what : String) (a b : Expr) : Except String Unit :=
        if a == b then .ok () else
          let ca := a.getUsedConstants; let cb := b.getUsedConstants
          let only (xs ys : Array Name) := (xs.filter (!ys.contains ·)).toList
          .error s!"{p}: its {what} is not the gate's {g}: it uses {only ca cb} where the \
            restatement uses {only cb ca}"
      let ptype := renameConstants rename pi.type
      if let .error e := differ "type" ptype gi.type then return .error e
      let mut aux := (pi.type.getUsedConstants.filter (code.isPrefixOf ·)).toList
      if let .defnInfo d := pi then
        let .defnInfo gd := gi | return .error s!"{g}: not a definition"
        if let .error e := differ "code" (renameConstants rename d.value) gd.value then
          return .error e
        aux := aux ++ (d.value.getUsedConstants.filter (code.isPrefixOf ·)).toList
      go (rest ++ aux.filterMap fun n => (rename n).map (n, ·)) (seen.insert p)
  go [(code, gate)] {}

/-- The CLI's input path (`inputs.cli`):

* the CLI's selection is, declaration by declaration, the gate's restatement of it
  (`TheoremChainContracts.cliSelect`; `sameCode`): its code and its auxiliary declarations'
  equal the restatement's, syntactically, with the selection's auxiliary names and the CLI's
  three reads (`BuildBytes.cliLocate`, `cliReadManifest`, `cliReadSource`) taken as the
  restatement's. So it loads once, through `BuildBytes.loadVia`, from the UTF-8 bytes of its
  `SOURCE` argument and the CLI's reads; it runs the source phase on the loaded input's stage
  source; it selects the target profiles at the SSA work limit of the loaded resolution; and
  nothing else differs. Neither the selection nor its auxiliary declarations nor the reads have
  other compiled code (`@[implemented_by]`, `@[extern]`);
* each of the three reads is, by definitional equality, the gate's restatement of it, so a read
  that returns other bytes is refused;
* the reads theorem states, by body, the gate's `cliReads` (its axioms are checked with
  `trustedDeclarations`). -/
private def checkCli (inputs : Inputs) : MetaM (Except String Unit) := do
  let some (cli, reads) := inputs.cli | return .ok ()
  unless (← getEnv).contains cli do return ← fail s!"{cli}: no CLI selection"
  for (code, gate) in cliReadPairs do
    let env ← getEnv
    if (Compiler.getImplementedBy? env code).isSome || isExtern env code then
      return .error s!"{code}: its compiled code is not its definition"
    unless ← withDefault (isDefEq (mkConst code) (mkConst gate)) do
      return .error s!"{code}: it is not the gate's {gate}"
  let contract := ``TheoremChainContracts.cliSelect
  let rename (n : Name) : Option Name :=
    match cliReadPairs.lookup n with
    | some g => some g
    | none => if cli.isPrefixOf n then some (n.replacePrefix cli contract) else none
  if let .error e ← sameCode rename cli contract then return .error e
  let some info := (← getEnv).find? reads | fail s!"{reads}: no such theorem"
  unless info matches .thmInfo _ do return .error s!"{reads}: not a theorem"
  let same ← try withDefault <| isDefEq info.type (mkConst ``TheoremChainContracts.cliReads)
    catch _ => pure false
  unless same do return .error s!"{reads}: it is not the gate's cliReads"
  return .ok ()

/-- The kind of each registry field, written independently of the descriptor: the stage edge
it runs, or the IR point of its pass block. -/
private def expectedKind : Name → Option (Sum Name Name)
  | `lexer => some (.inl ``Edge.lexer)
  | `parser => some (.inl ``Edge.parser)
  | `elaborator => some (.inl ``Edge.elaborator)
  | `eligibility => some (.inl ``Edge.eligibility)
  | `typing => some (.inl ``Edge.typing)
  | `admission => some (.inl ``Edge.admission)
  | `lowerCore => some (.inl ``Edge.lowerCore)
  | `lowerUnchecked => some (.inl ``Edge.lowerUnchecked)
  | `mirPasses => some (.inr ``IRPoint.mir)
  | `lowerMemory => some (.inl ``Edge.lowerMemory)
  | `memoryPasses => some (.inr ``IRPoint.memory)
  | `buildSSA => some (.inl ``Edge.buildSSA)
  | `ssaPasses => some (.inr ``IRPoint.ssa)
  | `buildBIR => some (.inl ``Edge.buildBIR)
  | `birPasses => some (.inr ``IRPoint.bir)
  | `emit => some (.inl ``Edge.emit)
  | _ => none

/-- Whether `thm` applies at the key's bundle with conclusion `expected`: its conclusion unifies
with `expected`, and every hypothesis left is an equation that holds by `rfl` at the key's
bundle, one of the `granted` propositions, or, at a slot whose registry stage is one of the key's
named premises, exactly the gate's contract of that premise at the key's bundle. -/
private def appliesAt (entry : ChainEntry) (bundle registryExpr : Expr) (field thm : Name)
    (expected : Expr) (granted : List Expr := []) : MetaM (Except String Unit) := do
  let some info := (← getEnv).find? thm | return .error s!"{thm}: no such theorem"
  let ty ← instantiateTypeLevelParams info.toConstantVal (← mkFreshLevelMVars info.levelParams.length)
  let (mvars, _, concl) ← forallMetaTelescope ty
  unless ← isDefEq concl expected do
    return .error s!"does not conclude {← ppExpr expected}"
  let kind ← stageKind? registryExpr field
  for m in mvars do
    let m ← instantiateMVars m
    unless m.isMVar do continue
    let hTy ← instantiateMVars (← inferType m)
    unless ← isProp hTy do return .error s!"leaves {← ppExpr hTy} undetermined"
    if let some (_, lhs, rhs) := hTy.eq? then
      unless ← isDefEq lhs rhs do
        return .error s!"needs {← ppExpr hTy}, which does not hold by rfl"
    else if ← granted.anyM (isDefEq hTy) then
      continue
    else
      let some id := (entry.premises.map Concrete.Premises.Key.id).find? fun id => kind == some (namedPremiseKind id)
        | return .error s!"needs {← ppExpr hTy}, which is no named premise of the key at that stage"
      let .ok contract ← premiseAt id bundle
        | return .error s!"{id} has no contract at the key's bundle"
      unless ← withDefault (isDefEq hTy contract) do
        return .error s!"needs {← ppExpr hTy}, which is not the gate's {id} contract at the key's bundle"
  return .ok ()

/-- A binding's theorem, by its constructor. -/
private def bindingParts {kind : SlotKind} : SlotBinding kind → Sum Name Name
  | .stage t => .inl t
  | .passes certified => .inr certified

/-- Coverage per key: for every key and every slot of its route, the coverage derived from the
slot's binding is registered for the field, and the binding proves that key's applicable
contract. At a stage slot the stage theorem concludes the soundness of the field's own edge
(`expectedKind`) at the key's bundle on the key's backend. At a pass block the certification
concludes the ordered certification of the key's bundle at the field's own IR point, and the
coverage concludes the block's soundness from exactly that certification. Every registered
theorem of a field is the coverage at that field of some key whose route contains it. -/
def checkCoverage (chains : List ChainEntry) (coverage : List Concrete.Premises.StageCoverage) :
    MetaM (Except String Unit) := do
  for entry in chains do
    for s in (routeSlots entry.key.route).slots do
      let field := s.slot.field
      let at_ := s!"{field} of {keyName entry.key}"
      let some cov := coverage.find? (·.field == field)
        | return .error s!"{field}: no coverage entry"
      let binding := entry.binding s
      unless cov.theoremNames.contains binding.coverage do
        return .error s!"{at_}: {binding.coverage} is not registered for the field"
      let some kind := expectedKind field | return .error s!"{field}: unclassified field"
      let result ← withKeyBundle entry fun bundle => do
        let registryExpr ← mkAppM ``registry #[bundle]
        match kind, bindingParts binding with
        | .inl edge, .inl t =>
          let expected ← mkAppM ``Stage.Sound #[bundle, mkConst edge]
          return (← appliesAt entry bundle registryExpr field t expected).mapError
            fun e => s!"{at_}: {t} does not apply at the key's bundle: {e}"
        | .inr k, .inr certified =>
          let certifiedTy ← mkAppM ``PassesCertified #[bundle, mkConst k]
          if let .error e ← appliesAt entry bundle registryExpr field certified certifiedTy then
            return .error s!"{at_}: {certified} does not certify the key's bundle: {e}"
          let contract := binding.coverage
          let sound ← mkAppM ``Pipeline.Sound
            #[← mkAppM (`Concrete.Interfaces.Registry ++ field) #[registryExpr]]
          return (← appliesAt entry bundle registryExpr field contract sound [certifiedTy]).mapError
            fun e => s!"{at_}: {contract} is not the block's soundness from its certification: {e}"
        | _, _ => return Except.error s!"{at_}: the binding's kind is not the field's"
      if let .error e := result then return .error e
  for cov in coverage do
    for name in cov.theoremNames do
      let used := chains.any fun c =>
        (routeSlots c.key.route).slots.any fun s =>
          s.slot.field == cov.field && (c.binding s).coverage == name
      unless used do
        return .error s!"{name}: registered for {cov.field} but absent from every applicable chain"
  return .ok ()

/-- The run the continuation statements are about binds the bundle's run: its fields are the
input, the output on the backend at the profile the native profile selects, and the successful
run of the bundle at the route from that input to that output. The constructor inspected is the
supplied structure's own (`run ++ mk`), reflected from the environment. -/
def checkNativeRun (run : Name) : MetaM (Except String Unit) := do
  unless isStructure (← getEnv) run do
    return .error s!"{run}: not a structure"
  unless getStructureFields (← getEnv) run == #[`input, `output, `ran] do
    return .error s!"{run}: its fields are not the run's input, output and run"
  let ctor := (getStructureCtor (← getEnv) run).name
  for b in [BackendKind.lcb, .llvm] do
    let ok ← withLocalDeclD `passes (mkConst ``TheoremChainContracts.CheckerBundle) fun passes =>
      withLocalDeclD `route (mkConst ``Route) fun route =>
      withLocalDeclD `profile (mkConst ``Concrete.ImageTheorem.Profile) fun profile => do
        let iprofile := mkApp2 (mkConst ``TheoremChainContracts.checkerProfile)
          (mkConst (backendCtor b)) profile
        let outTy := mkApp (mkConst ``BackendOutput) iprofile
        withLocalDeclD `input (mkConst ``Source) fun input =>
        withLocalDeclD `output outTy fun output => do
          let ranTy ← registryRan route (mkApp passes iprofile) input output
          let mk := mkAppN (mkConst ctor)
            #[mkConst (backendCtor b), passes, route, profile, input, output]
          let typed ← try isTypeCorrect mk catch _ => pure false
          unless typed do return false
          let expected ← mkArrow ranTy (mkAppN (Lean.mkConst run) #[mkConst (backendCtor b), passes, route, profile])
          isDefEq (← inferType mk) expected
    unless ok do
      return .error s!"{run}: at {backendName b} its run is not the successful run of the bundle at the route from its input to its output"
  return .ok ()

private def checkAxioms (names : List Name) : MetaM (Except String Unit) := do
  for name in names do
    for ax in ← collectAxioms name do
      unless standardAxioms.contains ax do
        return .error s!"{name}: depends on axiom {ax}"
  return .ok ()

/-- Every non-internal declaration of the `Concrete.Chain` namespace. -/
def chainDeclarations : MetaM (List Name) := do
  let env ← getEnv
  return env.constants.toList.filterMap fun (n, _) =>
    if (`Concrete.Chain).isPrefixOf n && !n.isInternalDetail then some n else none

/-- Everything the gate trusts, spines first: every chain's spine; the selector and its selection
domain theorem; every chain's bundle, adapters, slot witnesses and coverage (stage theorems,
pass-block certifications and pass-block contracts), root, root statement, driver transfer and its
statement; the continuation statements; the gate's own premise and gap contracts; and every
`Concrete.Chain` declaration, the composer included. -/
def trustedDeclarations (inputs : Inputs) : MetaM (List Name) := do
  let perChain := inputs.chains.flatMap fun c =>
    [c.passes, c.root, c.rootStatement] ++ c.adapters ++ [c.driver.1, c.driver.2] ++
      ((routeSlots c.key.route).slots.flatMap fun s => [(c.binding s).witness, (c.binding s).coverage]) ++
      (c.bytes.map fun (root, statement) => [root, statement]).getD []
  let continuation := (continuation .lcb).map (·.statement) ++ (continuation .llvm).map (·.statement)
  let cli := (inputs.cli.map fun (_, reads) => [reads, ``TheoremChainContracts.cliReads]).getD []
  return (inputs.chains.map (·.spine) ++ [inputs.selector, inputs.selection] ++ perChain ++ cli ++
    continuation ++ premiseContracts.map (·.2) ++ (gapsOf .lcb).map (·.contract) ++
    (gapsOf .llvm).map (·.contract) ++
    (← chainDeclarations)).eraseDups

/-- The registered executable bundles: each chain's bundle and, when its body is exactly another
bundle applied to the profile (`fun profile => bundle profile`), that bundle. -/
def bundles (chains : List ChainEntry) : MetaM (List Name) := do
  let mut names := []
  for c in chains do
    names := names ++ [c.passes]
    if let some value := (← getConstInfo c.passes).value? then
      let head ← lambdaTelescope value fun xs b => do
        let b := b.headBeta
        match b.getAppFn.constName?, xs with
        | some head, #[profile] => return if b.getAppArgs == #[profile] then some head else none
        | _, _ => return none
      if let some head := head then names := names ++ [head]
  return names.eraseDups

/-- The declarations whose statements the semantic-binder audit inspects: every spine, root and
driver theorem with its statement; the two run conclusions of the composer (`RunPost`'s arms,
`SourceToLCB` and `SourceToLLVM`); the realization (`SlotChainProof.realize`); the pass-block
contract; and every slot theorem of the `Concrete.Chain` namespace. `RunPost` itself dispatches on the backend, which the audit
does not follow, and the composer's native continuation quantifies over native models by design,
as the gap statements do; both are pinned by body to the gate's composer contract instead. -/
def auditedDeclarations (inputs : Inputs) : List Name :=
  (inputs.chains.flatMap (fun c =>
    [c.spine, c.root, c.rootStatement, c.driver.1, c.driver.2] ++
      ((c.bytes.map fun (root, statement) => [root, statement]).getD []) ++
      ((routeSlots c.key.route).slots.map (c.binding · |>.witness)).filter (`Concrete.Chain).isPrefixOf) ++
    [``SlotChainProof.realize, ``PassesCertified, ``Concrete.Chain.SourceToLCB,
      ``Concrete.Chain.SourceToLLVM]).eraseDups

/-- No audited declaration has an open semantic binder. The registered bundles are audited as
data: their executable fields' types are audited by `badRegisteredPasses`, and their code is not
a statement, so they are made irreducible for the audit and their bodies are not scanned. A
successful registered run with a data output may be a hypothesis of an audited statement. -/
def checkBinders (atoms names : List Name) : MetaM (Except String Unit) := do
  let env ← getEnv
  try
    for a in atoms do setReducibilityStatus a .irreducible
    let (result, _) ← (do
      if let some (field, reason) ← EndToEndAudit.badRegisteredPasses then
        return Except.error s!"the registered pass field {field} contains an open semantic model: {reason}"
      for name in names do
        if let some (origin, binder) ← EndToEndAudit.checkDecl name then
          return Except.error s!"{name}: open semantic binder {binder} in {origin}"
      return .ok () : EndToEndAudit.AuditM (Except String Unit)).run
        { opaqueData := atoms, runOrigins := names }
    return result
  finally
    setEnv env

/-- The non-vacuity witness of the native antecedent (`witness`) states, by body, the gate's LCB
antecedent at the run it names (`run`, a `Concrete.Premises.NativeRun` of the bundle of a
registered LCB chain), and depends only on the standard axioms. -/
def checkNonvacuity (witness run : Name) : MetaM (Except String Unit) := do
  let some info := (← getEnv).find? witness | return .error s!"{witness}: no witness"
  unless info matches .thmInfo _ do return .error s!"{witness}: not a theorem"
  let runTy ← whnf (← inferType (mkConst run))
  let registered := (Concrete.Driver.chains.filter (·.key.backend == .lcb)).map (·.passes)
  unless runTy.isAppOfArity ``Concrete.Premises.NativeRun 4 && (runTy.getArg! 0).isConstOf ``BackendKind.lcb &&
      registered.any (runTy.getArg! 1).isConstOf do
    return .error s!"{run}: not a run of a registered LCB bundle"
  let profile := runTy.getArg! 3
  let input ← mkAppM ``Concrete.Premises.NativeRun.input #[mkConst run]
  let output ← mkAppM ``Concrete.Premises.NativeRun.output #[mkConst run]
  let expected ← mkAppM ``TheoremChainContracts.lcbAntecedent
    #[profile, ← mkAppM ``ConcreteSpec.StageInterface.Source.project #[input], output]
  let same ← try withDefault <| isDefEq info.type expected catch _ => pure false
  unless same do return .error s!"{witness}: it is not the gate's LCB native antecedent at {run}"
  checkAxioms [witness]

/-- `evidence` is a theorem whose statement is by body the gate's `contract` at `runs`, each a run of
a registered bundle on `backend` on the contract's route. -/
def checkRunEvidence (backend : BackendKind) (evidence : Name) (runs : List Name) (contract : Name) :
    MetaM (Except String Unit) := do
  let some info := (← getEnv).find? evidence | return .error s!"{evidence}: no such theorem"
  unless info matches .thmInfo _ do return .error s!"{evidence}: not a theorem"
  let registered := (Concrete.Driver.chains.filter (·.key.backend == backend)).map (·.passes)
  for run in runs do
    let runTy ← whnf (← inferType (mkConst run))
    unless runTy.isAppOfArity ``Concrete.Premises.NativeRun 4 &&
        (runTy.getArg! 0).isConstOf (backendCtor backend) && registered.any (runTy.getArg! 1).isConstOf do
      return .error s!"{run}: not a run of a registered {backendName backend} bundle"
  let same ← try
      -- Smart unfolding would leave `Behaves`, a match on a free behavior, folded.
      withOptions (smartUnfolding.set · false) <| withDefault <|
        isDefEq info.type (← mkAppM contract (runs.map (Lean.mkConst ·)).toArray)
    catch _ => pure false
  unless same do return .error s!"{evidence}: it is not the gate's {contract} at {runs}"
  checkAxioms [evidence]

/-- The evidence over registered runs: each theorem with its backend, its runs and its contract. The
witnesses show the claims are not vacuous; the LLVM controls show what they depend on. -/
def runEvidence : List (BackendKind × Name × List Name × Name) :=
  [(.lcb, ``ConcreteChecks.StageInterfaces.NativeNonvacuity.trap_witness,
      [``ConcreteChecks.StageInterfaces.NativeNonvacuity.trapRun], ``TheoremChainContracts.lcbTrap),
   (.llvm, ``ConcreteChecks.StageInterfaces.LLVMNonvacuity.answer_witness,
      [``ConcreteChecks.StageInterfaces.LLVMNonvacuity.answerRun], ``TheoremChainContracts.llvmExit),
   (.llvm, ``ConcreteChecks.StageInterfaces.LLVMNonvacuity.trap_witness,
      [``ConcreteChecks.StageInterfaces.LLVMNonvacuity.trapRun], ``TheoremChainContracts.llvmTrap),
   (.llvm, ``ConcreteChecks.StageInterfaces.LLVMNonvacuity.suppressed_launch,
      [``ConcreteChecks.StageInterfaces.LLVMNonvacuity.answerRun], ``TheoremChainContracts.llvmSuppressed),
   (.llvm, ``ConcreteChecks.StageInterfaces.LLVMNonvacuity.wrong_printer_refused,
      [``ConcreteChecks.StageInterfaces.LLVMNonvacuity.answerRun,
       ``ConcreteChecks.StageInterfaces.LLVMNonvacuity.trapRun], ``TheoremChainContracts.llvmWrongPrinter)]

/-- `theorem_` is a theorem whose statement is by body the gate's closed `contract`. -/
def checkStatement (theorem_ contract : Name) : MetaM (Except String Unit) := do
  let some info := (← getEnv).find? theorem_ | return .error s!"{theorem_}: no such theorem"
  unless info matches .thmInfo _ do return .error s!"{theorem_}: not a theorem"
  let same ← try withDefault <| isDefEq info.type (mkConst contract) catch _ => pure false
  unless same do return .error s!"{theorem_}: it is not the gate's {contract}"
  checkAxioms [theorem_]

/-- The traced links of each backend the gate's inventory admits (step 7d.2, ISS-0157): the
handoff an accepted trace establishes and its composition into the traced image, each with the
gate's contract. -/
def tracedOf : BackendKind → List (Name × Name)
  | .lcb => [(``Concrete.Native.check_orderedJobs, ``TheoremChainContracts.tracedJobs),
      (``Concrete.Native.lcb_runtimeLowered, ``TheoremChainContracts.lcbTracedRuntime),
      (``Concrete.Native.lcb_handoffs, ``TheoremChainContracts.lcbTracedHandoff),
      (``Concrete.Native.lcb_tracedImage, ``TheoremChainContracts.lcbTracedImage)]
  | .llvm => [(``Concrete.Native.check_orderedJobs, ``TheoremChainContracts.tracedJobs),
      (``Concrete.Native.llvm_handoffs, ``TheoremChainContracts.llvmTracedHandoff),
      (``Concrete.Native.llvm_tracedImage, ``TheoremChainContracts.llvmTracedImage)]

/-- The traced-link inventory on `backend` (`links`, `Concrete.Native.tracedLinks` in production) is
exactly the gate's (`tracedOf`, in order); each is a theorem whose statement is by body the gate's
contract; the traced image applies the composer (`composer`) and the traced handoff; and each
depends only on the standard axioms. -/
def checkTraced (backend : BackendKind) (links : List Name) (composer : Name)
    (expected : List (Name × Name) := tracedOf backend) : MetaM (Except String Unit) := do
  unless links == expected.map (·.1) do
    return .error s!"{backendName backend} traced links: not the gate's inventory"
  for (thm, contract) in expected do
    let some info := (← getEnv).find? thm
      | return .error s!"{backendName backend} traced links: no theorem {thm}"
    unless info matches .thmInfo _ do
      return .error s!"{backendName backend} traced links: {thm} is not a theorem"
    let same ← try withDefault <| isDefEq info.type (mkConst contract) catch _ => pure false
    unless same do
      return .error s!"{backendName backend} traced links: {thm} is not the gate's contract {contract}"
  match expected.reverse with
  | (image, _) :: (handoff, _) :: _ =>
    let some value := (← getEnv).find? image >>= (·.value? (allowOpaque := true))
      | return .error s!"{backendName backend} traced links: no proof of {image}"
    let applied ← lambdaTelescope value fun _ body => do
      let body := peel body
      let args := body.getAppArgs
      -- The image arm is And.right applied to the composer's result, then to its
      -- premises. The traced handoff supplies the premise immediately before the native premises.
      return body.getAppFn.isConstOf ``And.right &&
        (args[2]?.any fun arg => (peel arg).getAppFn.isConstOf composer) &&
        (args[args.size - 2]?.any fun arg => (peel arg).getAppFn.isConstOf handoff)
    unless applied do
      return .error s!"{backendName backend} traced links: {image} does not apply {composer} to {handoff}"
  | _ => return .error s!"{backendName backend} traced links: malformed inventory"
  checkAxioms links

/-- The checks of the composer and its continuation, which no registration input reaches. -/
def checkComposition : MetaM (Except String Unit) := do
  if let .error e ← checkComposer ``Concrete.Chain.compose then return .error e
  if let .error e ← checkContinuation .lcb (continuation .lcb) ``Concrete.Chain.Gaps then return .error e
  if let .error e ← checkContinuation .llvm (continuation .llvm) ``Concrete.Chain.Gaps then return .error e
  if let .error e ← checkProvedLinks .lcb (provedLinks .lcb) ``Concrete.Chain.compose then return .error e
  if let .error e ← checkProvedLinks .llvm (provedLinks .llvm) ``Concrete.Chain.compose then return .error e
  for b in [BackendKind.lcb, .llvm] do
    if let .error e ← checkTraced b (Concrete.Native.tracedLinks b) ``Concrete.Chain.compose then
      return .error e
  for (name, statement) in
      [(``Concrete.Native.Step.run_unauthorized, ``TheoremChainContracts.unauthorizedStep),
       (``Concrete.Native.runSteps_spawns_authorized, ``TheoremChainContracts.authorizedSteps),
       (``Concrete.Native.run_spawns_authorized, ``TheoremChainContracts.authorizedPlan)] do
    let authorization ← getConstInfo name
    unless authorization matches .thmInfo _ do
      return .error s!"{name} is not a theorem"
    unless ← isDefEq authorization.type (mkConst statement) do
      return .error s!"{name} changed its authorization contract"
    if let .error e ← checkAxioms [name] then return .error e
  if let .error e ← checkNativeRun ``Concrete.Premises.NativeRun then return .error e
  if let .error e ← ConcreteChecks.NativeBoundary.check then return .error e
  if let .error e ← checkNonvacuity
      ``ConcreteChecks.StageInterfaces.NativeNonvacuity.answer_native_antecedent
      ``ConcreteChecks.StageInterfaces.NativeNonvacuity.answerRun then return .error e
  for (backend, evidence, runs, contract) in runEvidence do
    if let .error e ← checkRunEvidence backend evidence runs contract then return .error e
  for (name, contract) in
      [(``Concrete.Slice0EndToEnd.registered_refines_llvm_under, ``TheoremChainContracts.llvmUnder),
       (``Concrete.Slice0EndToEnd.registeredPrintsUnder_llvmBehaviors,
         ``TheoremChainContracts.llvmPremiseUnder)] do
    if let .error e ← checkStatement name contract then return .error e
  for (name, fields) in expectedBuilds do
    if let .error e ← checkStructure name fields then return .error e
  return .ok ()

/-- The whole gate. -/
def check (inputs : Inputs) : MetaM (Except String Unit) := do
  let steps : List (MetaM (Except String Unit)) :=
    [checkFields inputs.fields, checkRoutes, checkKeys inputs, checkComposition] ++
    inputs.chains.map (checkSelected inputs) ++
    [checkCoverage inputs.chains (Concrete.Premises.coverageOf inputs.chains)] ++
    inputs.chains.map checkSpine ++ [do checkAxioms (← trustedDeclarations inputs)] ++
    inputs.chains.map checkRoot ++ inputs.chains.map (checkDriver inputs) ++
    [checkCli inputs] ++ inputs.chains.map (checkBytes inputs) ++
    [do checkBinders (← bundles inputs.chains) (auditedDeclarations inputs)]
  for step in steps do
    if let .error message ← step then return .error message
  return .ok ()

end TheoremChain

/-! ## Control declarations -/

namespace TheoremChainControls

open Concrete.Slice0EndToEnd

/-- An attestation that admits every run, whether or not a trace records it. -/
def vacuousTools : Concrete.ImageTheorem.NativeTools :=
  ⟨fun _ _ _ _ => True, fun _ _ _ _ => True, fun _ _ _ _ => True, fun _ _ _ _ _ => True⟩

/-- The traced LLVM handoff at the vacuous attestation: proved from the production theorem, but
not the gate's contract (the attestation no longer binds the runs to the trace). -/
theorem weakLLVMHandoff {p : Concrete.NativePolicy.Policy} {cwd : System.FilePath}
    {profile : Concrete.ImageTheorem.Profile}
    {output : LLVMInput (TheoremChainContracts.checkerProfile .llvm profile)}
    {plan : Concrete.Native.Plan} {trace : Concrete.Native.Trace}
    (planned : Concrete.Native.llvmPlan p cwd output = .ok plan)
    (accepted : Concrete.Native.check plan trace = .ok ()) :
    TheoremChainContracts.llvmHandoff (plan.profile profile) vacuousTools
      (TheoremChainContracts.traceResolve trace) output (TheoremChainContracts.traceLLVMBuild trace) := by
  obtain ⟨⟨p0, b0, i0, r0, _⟩, ⟨p1, b1, i1, r1, _⟩, ⟨p2, b2, i2, r2, _⟩⟩ :=
    Concrete.Native.llvm_handoffs planned accepted
  exact ⟨⟨p0, b0, i0, r0, trivial⟩, ⟨p1, b1, i1, r1, trivial⟩, ⟨p2, b2, i2, r2, trivial⟩⟩

/-- A sequence with the empty SSA pass block dropped: well typed, but not the route. -/
def droppedSlots : SlotSeq .source .output :=
  .cons .lexer <| .cons .parser <| .cons .elaborator <| .cons .admission <| .cons .lowerCore <|
  .cons .mirPasses <| .cons .lowerMemory <| .cons .memoryPasses <| .cons .buildSSA <|
  .cons .buildBIR <| .cons .birPasses <| .cons .emit .nil

theorem droppedSpine {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} :
    SlotChainProof (passes (LCBProfile target maxSlots maxStack maxWork)) droppedSlots :=
  .cons (slot := .lexer) (Concrete.Frontend.Validate.lexer_sound _ rfl) <|
  .cons (slot := .parser) (Concrete.Frontend.Validate.parser_sound _) <|
  .cons (slot := .elaborator) (Concrete.Frontend.Validate.elaborator_sound _ rfl) <|
  .cons (slot := .admission) (Concrete.IntegratedCore.admission_sound _ rfl) <|
  .cons (slot := .lowerCore) (Concrete.Core.LowerMIR.lowerCore_sound _ rfl) <|
  .cons (slot := .mirPasses) (passes_certified _ .mir) <|
  .cons (slot := .lowerMemory) (Concrete.Memory.Validate.lowerMemory_sound _ rfl) <|
  .cons (slot := .memoryPasses) (passes_certified _ .memory) <|
  .cons (slot := .buildSSA) (Concrete.Memory.ReferenceSSA.buildSSA_sound _ rfl) <|
  .cons (slot := .buildBIR) (Concrete.BIR.Build.build_registered_sound _ rfl) <|
  .cons (slot := .birPasses) (passes_certified _ .bir) <|
  .cons (slot := .emit) lcbEmit .nil

/-- The checked LCB spine with the SSA construction's contract assumed. -/
theorem assumedSpine {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (ssa : Stage.Sound (passes (LCBProfile target maxSlots maxStack maxWork)) .buildSSA) :
    SlotChainProof (passes (LCBProfile target maxSlots maxStack maxWork)) (routeSlots .checked) :=
  .cons (slot := .lexer) (Concrete.Frontend.Validate.lexer_sound _ rfl) <|
  .cons (slot := .parser) (Concrete.Frontend.Validate.parser_sound _) <|
  .cons (slot := .elaborator) (Concrete.Frontend.Validate.elaborator_sound _ rfl) <|
  .cons (slot := .admission) (Concrete.IntegratedCore.admission_sound _ rfl) <|
  .cons (slot := .lowerCore) (Concrete.Core.LowerMIR.lowerCore_sound _ rfl) <|
  .cons (slot := .mirPasses) (passes_certified _ .mir) <|
  .cons (slot := .lowerMemory) (Concrete.Memory.Validate.lowerMemory_sound _ rfl) <|
  .cons (slot := .memoryPasses) (passes_certified _ .memory) <|
  .cons (slot := .buildSSA) ssa <|
  .cons (slot := .ssaPasses) (passes_certified _ .ssa) <|
  .cons (slot := .buildBIR) (Concrete.BIR.Build.build_registered_sound _ rfl) <|
  .cons (slot := .birPasses) (passes_certified _ .bir) <|
  .cons (slot := .emit) lcbEmit .nil

/-- An adapter that hides a planted axiom behind the SSA construction's slot. -/
axiom plantedSSA : ∀ {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat},
  Stage.Sound (passes (LCBProfile target maxSlots maxStack maxWork)) .buildSSA

theorem plantedAdapter {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} :
    Stage.Sound (passes (LCBProfile target maxSlots maxStack maxWork)) .buildSSA := plantedSSA

theorem plantedSpine {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} :
    SlotChainProof (passes (LCBProfile target maxSlots maxStack maxWork)) (routeSlots .checked) :=
  .cons (slot := .lexer) (Concrete.Frontend.Validate.lexer_sound _ rfl) <|
  .cons (slot := .parser) (Concrete.Frontend.Validate.parser_sound _) <|
  .cons (slot := .elaborator) (Concrete.Frontend.Validate.elaborator_sound _ rfl) <|
  .cons (slot := .admission) (Concrete.IntegratedCore.admission_sound _ rfl) <|
  .cons (slot := .lowerCore) (Concrete.Core.LowerMIR.lowerCore_sound _ rfl) <|
  .cons (slot := .mirPasses) (passes_certified _ .mir) <|
  .cons (slot := .lowerMemory) (Concrete.Memory.Validate.lowerMemory_sound _ rfl) <|
  .cons (slot := .memoryPasses) (passes_certified _ .memory) <|
  .cons (slot := .buildSSA) plantedAdapter <|
  .cons (slot := .ssaPasses) (passes_certified _ .ssa) <|
  .cons (slot := .buildBIR) (Concrete.BIR.Build.build_registered_sound _ rfl) <|
  .cons (slot := .birPasses) (passes_certified _ .bir) <|
  .cons (slot := .emit) lcbEmit .nil

/-- The checked LCB conclusion composed directly from the stage theorems, without a witness. -/
theorem directChecked {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {input : Source} {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (ran : (Registry.pipeline (passes (LCBProfile target maxSlots maxStack maxWork)) .checked).run
      input = .ok output) :
    Concrete.Chain.SourceToLCB (passes (LCBProfile target maxSlots maxStack maxWork)) input output := by
  have validated := Registry.pipeline_validated_checked (passes (LCBProfile target maxSlots maxStack maxWork))
    (Concrete.Frontend.Validate.lexer_validated _ rfl) (Concrete.Frontend.Validate.parser_validated _)
    (Concrete.Frontend.Validate.elaborator_validated _ rfl)
    (Concrete.IntegratedCore.admission_validated _ rfl) (Concrete.IntegratedCore.lowerCore_validated _ rfl)
    (fun _ member => nomatch member) (Concrete.Memory.Validate.lowerMemory_validated _ rfl)
    (fun _ member => nomatch member) (Concrete.Memory.ReferenceSSA.buildSSA_validated _ rfl)
    (fun _ member => nomatch member) (Concrete.BIR.Build.build_registered_validated _ rfl)
    (fun _ member => nomatch member) (Concrete.Backend.ValidateEmit.emit_validated _ rfl)
  have corresponds := Pipeline.endToEnd _ _ validated
    (Registry.pipeline_trusted_of_lcb _ _ rfl) (ready ran) ran
  have corresponds : ((Registry.pipeline (passes (LCBProfile target maxSlots maxStack maxWork))
      .checked).pipeline).Corresponds input output := corresponds
  rw [← assemble_routeSlots] at corresponds
  exact Concrete.Chain.route_refines_lcb (route := .checked) ((SlotSeq.corresponds_iff _ _ _ _).mp corresponds)

/-- The public statement, with the checked arm composed directly from the stage theorems
through a helper: a same-statement export that bypasses its intact witness. -/
theorem bypassRefines : Concrete.Premises.Slice0SourceToLCB := by
  intro target maxSlots maxStack maxWork route input output ran
  cases route with
  | checked => exact directChecked ran
  | unchecked => exact Concrete.Chain.route_refines_lcb (uncheckedLCBSpine.realize (ready ran) ran)

/-- The public statement, with the checked arm realizing its intact witness, binding the
realization to an unused local, and returning the direct composition through a helper. -/
theorem discardedRefines : Concrete.Premises.Slice0SourceToLCB := by
  intro target maxSlots maxStack maxWork route input output ran
  cases route with
  | checked =>
    have _unused := checkedLCBSpine.realize (ready ran) ran
    exact directChecked ran
  | unchecked => exact Concrete.Chain.route_refines_lcb (uncheckedLCBSpine.realize (ready ran) ran)

/-- The driver statement proved through the bypassing root. -/
theorem bypassDriver : Concrete.Premises.Slice0DriverRefines := by
  intro target maxSlots maxStack maxWork route input output ran
  exact bypassRefines route
    ((congrArg (Except.mapError Failure.erase) ran).symm.trans (run_erase _ route input)).symm

/-- agy's probe: a composition stated at the production bundle that takes only the run out of the
realization and re-proves the checked conclusion from the stage `*_validated` theorems. -/
theorem sneakyCheckedCompose {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {input : Source} {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (realized : (routeSlots .checked).Realizes
      (registry (passes (LCBProfile target maxSlots maxStack maxWork))) input output) :
    Concrete.Chain.SourceToLCB (passes (LCBProfile target maxSlots maxStack maxWork)) input output := by
  have corresponds := (SlotSeq.corresponds_iff _ _ _ _).mpr realized
  rw [assemble_routeSlots] at corresponds
  exact directChecked (Pipeline.corresponds_run corresponds)

/-- The public statement through the sneaky composition of the intact realized witness. -/
theorem sneakyRefines : Concrete.Premises.Slice0SourceToLCB := by
  intro target maxSlots maxStack maxWork route input output ran
  cases route with
  | checked => exact sneakyCheckedCompose (checkedLCBSpine.realize (ready ran) ran)
  | unchecked => exact Concrete.Chain.route_refines_lcb (uncheckedLCBSpine.realize (ready ran) ran)

/-- A composition over every bundle that hands the whole realization to another lemma (it
reassembles the pipeline) instead of consuming its slots. -/
theorem assembledCompose {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {bundle : Passes slice0 (LCBProfile target maxSlots maxStack maxWork)} {input : Source}
    {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (realized : (routeSlots .checked).Realizes (registry bundle) input output) :
    Concrete.Chain.SourceToLCB bundle input output :=
  Concrete.Chain.route_refines_lcb (route := .checked)
    ((SlotSeq.corresponds_iff _ _ _ _).mp ((SlotSeq.corresponds_iff _ _ _ _).mpr realized))

/-- The public statement through the reassembling composition. -/
theorem assembledRefines : Concrete.Premises.Slice0SourceToLCB := by
  intro target maxSlots maxStack maxWork route input output ran
  cases route with
  | checked => exact assembledCompose (checkedLCBSpine.realize (ready ran) ran)
  | unchecked => exact Concrete.Chain.route_refines_lcb (uncheckedLCBSpine.realize (ready ran) ran)

/-- The public statement made vacuous. -/
def VacuousSourceToLCB : Prop := False → Concrete.Premises.Slice0SourceToLCB

theorem vacuousRefines : VacuousSourceToLCB := by
  intro _ target maxSlots maxStack maxWork route input output ran
  exact registered_refines route ran

/-- The public statement weakened to source safety: behavioral refinement dropped. -/
def SafetyOnlySourceToLCB : Prop :=
  ∀ {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source} {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)},
    (Registry.pipeline (passes (LCBProfile target maxSlots maxStack maxWork)) route).run input =
      .ok output →
    ∃ stream ast tree program,
      (registry (passes (LCBProfile target maxSlots maxStack maxWork))).lexer.run input = .ok stream ∧
      Lexes input stream ∧
      (registry (passes (LCBProfile target maxSlots maxStack maxWork))).parser.run stream = .ok ast ∧
      ConcreteSpec.StageGrammar.ParsesWith (ConcreteSpec.StageGrammar.sliceParser slice0)
        stream.parserView ast ∧
      cast (ConcreteSpec.StageGrammar.sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      ProgramSafe ConcreteSpec.Slice0Source.Execution (input.project, program)

theorem safetyOnlyRefines : SafetyOnlySourceToLCB := by
  intro target maxSlots maxStack maxWork route input output ran
  obtain ⟨stream, ast, tree, program, h1, h2, h3, h4, h5, h6, safe, _⟩ := registered_refines route ran
  exact ⟨stream, ast, tree, program, h1, h2, h3, h4, h5, h6, safe⟩

/-- The LLVM run statement restricted to one target. -/
def RestrictedLLVMRefines : Prop :=
  ∀ {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source} {output : LLVMInput (LLVMProfile target maxSlots maxStack maxWork)},
    target = .x86_64Linux →
    Concrete.Premises.P_registered_print (passes (LLVMProfile target maxSlots maxStack maxWork)) →
    (Registry.pipeline (passes (LLVMProfile target maxSlots maxStack maxWork)) route).run input =
      .ok output →
    Concrete.Chain.SourceToLLVM (passes (LLVMProfile target maxSlots maxStack maxWork)) input output

theorem restrictedLLVMRefines : RestrictedLLVMRefines := by
  intro target maxSlots maxStack maxWork route input output _ print ran
  exact registered_refines_llvm route print ran

/-- The LLVM run statement with the profile's three limits aliased to one. -/
def AliasedLLVMRefines : Prop :=
  ∀ {target : Concrete.Backend.LCB.Target} {n : Nat} (route : Route)
    {input : Source} {output : LLVMInput (LLVMProfile target n n n)},
    Concrete.Premises.P_registered_print (passes (LLVMProfile target n n n)) →
    (Registry.pipeline (passes (LLVMProfile target n n n)) route).run input = .ok output →
    Concrete.Chain.SourceToLLVM (passes (LLVMProfile target n n n)) input output

theorem aliasedLLVMRefines : AliasedLLVMRefines := by
  intro target n route input output print ran
  exact registered_refines_llvm route print ran

/-- Codex's probe: the driver statement made vacuous. -/
def VacuousDriver : Prop := False → Concrete.Premises.Slice0DriverRefines

theorem vacuousDriver : VacuousDriver := by
  intro _ target maxSlots maxStack maxWork route input output ran
  exact Concrete.Driver.run_refines route ran

/-- The driver statement restricted to one target. -/
def RestrictedDriver : Prop :=
  ∀ {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source} {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)},
    target = .x86_64Linux →
    Concrete.Driver.run (Concrete.Driver.production (LCBProfile target maxSlots maxStack maxWork)) route
      input = .ok output →
    Concrete.Chain.SourceToLCB (Concrete.Driver.production (LCBProfile target maxSlots maxStack maxWork))
      input output

theorem restrictedDriver : RestrictedDriver := by
  intro target maxSlots maxStack maxWork route input output _ ran
  exact Concrete.Driver.run_refines route ran

/-- The LLVM run statement under a caller-selected decoder: an open semantic binder in a root. -/
def OpenDecoderLLVMRefines : Prop :=
  ∀ decode : ByteArray → Option UInt8, decode ByteArray.empty = none →
    Concrete.Premises.Slice0SourceToLLVM

/-- The LLVM root under that decoder, which it ignores. -/
theorem openDecoderRefines : OpenDecoderLLVMRefines := by
  intro _ _ target maxSlots maxStack maxWork route input output print ran
  exact registered_refines_llvm route print ran

/-- The LLVM conclusion at a caller-selected interpretation. -/
def OpenInterpretation : Prop :=
  ∀ (interpreted : Concrete.Slice0EndToEnd.LLVMInterpretation) (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (program : ConcreteSpec.Surface0.Program) (output : LLVMInput (LLVMProfile .x86_64Linux 1 1 1)),
    Concrete.Slice0EndToEnd.SourceLLVMRefinesUnder interpreted project program output

/-- The LLVM conclusion at an interpretation that hides a decoder. -/
def DecoderInterpretation : Prop :=
  ∀ (project : ConcreteSpec.Core.SourcePathSpan.Project) (program : ConcreteSpec.Surface0.Program)
    (output : LLVMInput (LLVMProfile .x86_64Linux 1 1 1)),
    Concrete.Slice0EndToEnd.SourceLLVMRefinesUnder
      (fun bytes _ => ∃ decode : ByteArray → UInt64, decode bytes.component = 0) project program output

/-- The opaque interpretation used outside the printer contract and the LLVM conclusion. -/
def LooseInterpretation : Prop :=
  ∀ output : LLVMInput (LLVMProfile .x86_64Linux 1 1 1),
    ¬ llvmBehaviors (E := Empty) output.packageBytes .wrong

/-- A successful run whose error type is a decoder: not a sealed refusal type. -/
def DecoderErrorRun : Prop :=
  (Except.ok 0 : Except (ByteArray → Option UInt8) Nat) = Except.ok 0

/-- A successful run whose error type hides a decoder in a subtype. -/
def SubtypeErrorRun : Prop :=
  (Except.ok 0 : Except { _n : Nat // ¬ ∃ d : ByteArray → UInt64, d ByteArray.empty = 0 } Nat) =
    Except.ok 0

/-- The production bundle with a Memory lowering that always fails. -/
def broken (profile : Profile) : Passes slice0 profile :=
  { passes profile with
    lowerMemory := fun _ => .error (.invalidInput ⟨`broken, 1⟩) }

/-- The CLI's selection, with the broken bundle at the LCB checked key (agy's probe). -/
def brokenSelect (key : Concrete.Driver.InstanceKey) :
    Except Concrete.Refusal (ExecutableInstance key) :=
  if h : key = ⟨slice0, .lcb, .checked⟩ then
    .ok (cast (congrArg ExecutableInstance h.symm) ⟨fun p => broken p.val⟩)
  else select key

/-- The broken selection's domain is the registered keys. -/
theorem brokenSelect_ok_iff (key : Concrete.Driver.InstanceKey) :
    (∃ inst, brokenSelect key = .ok inst) ↔ key ∈ registeredKeys := by
  unfold brokenSelect
  split
  · rename_i h
    subst h
    exact ⟨fun _ => by decide, fun _ => ⟨_, rfl⟩⟩
  · exact select_ok_iff key

/-- The CLI's selection domain, axiomatized instead of proved (Codex's and agy's probe). -/
axiom fakeSelect_ok_iff : TheoremChain.SelectionDomainOf select registeredKeys

/-- A source composition registered as a gap: the fixture of the continuation controls, by body the
gate's `TheoremChainContracts.controlGap`. -/
def sourceGap : Concrete.Premises.NativeLinkStatement .llvm := fun passes _ profile run =>
  Concrete.Premises.P_registered_print (passes (Concrete.Premises.nativeProfile .llvm profile)) →
    Concrete.Chain.SourceToLLVM (passes (Concrete.Premises.nativeProfile .llvm profile)) run.input run.llvm

/-- The gaps of a composer whose LLVM continuation registers `sourceGap`. -/
def SourceGaps : (backend : BackendKind) → (bundle : Concrete.Premises.Bundle) → (route : Route) →
    (profile : Concrete.ImageTheorem.Profile) → Concrete.Premises.NativeRun backend bundle route profile → Prop
  | .llvm, bundle, route, profile, run => sourceGap bundle route profile run
  | backend, bundle, route, profile, run => Concrete.Chain.Gaps backend bundle route profile run

section EvidenceControls

open ConcreteChecks.StageInterfaces TheoremChainContracts

/-- The gate's exit witness of the registered checked LLVM run with its printer contract and its
interpretation as parameters, and `launched` in place of the exhibited observation. -/
def exitWitness (contract : Prop) (interpreted : Interpretation)
    (launched : ∀ {Env : Type} {platform : Concrete.ImageTheorem.TargetReference Env LLVMNonvacuity.imageProfile.target},
      Concrete.ImageTheorem.NativeModels Env LLVMNonvacuity.imageProfile platform → ByteArray → Prop :=
      fun n image => exhibits n image (.returned 42 ByteArray.empty)) : Prop :=
  let run := LLVMNonvacuity.answerRun
  contract ∧
  (∃ trace, interpreted run.llvm.packageBytes (.terminates (.returned 42 ByteArray.empty) trace)) ∧
  sourceToLLVMAt interpreted LLVMNonvacuity.bundle run.input run.llvm ∧
  ∃ (build : Concrete.Premises.RegistryLLVMBuild) (Env : Type)
    (platform : Concrete.ImageTheorem.TargetReference Env LLVMNonvacuity.imageProfile.target)
    (n : Concrete.ImageTheorem.NativeModels Env LLVMNonvacuity.imageProfile platform)
    (tools : Concrete.ImageTheorem.NativeTools) (resolve : Concrete.ImageTheorem.ToolResolver),
    llvmHandoff LLVMNonvacuity.imageProfile tools resolve run.llvm build ∧
    llvmPremisesAt interpreted n run.llvm build ∧
    launched n build.image

/-- The printer contract at the one BIR the exit run was printed from: what the witnesses stated
before the contract was asked for at every BIR. -/
def oneProgramPrint (interpreted : Interpretation) : Prop :=
  ∃ bir, (registry LLVMNonvacuity.bundle).emit.run bir = .ok LLVMNonvacuity.answerRun.llvm ∧
    printsAt interpreted bir LLVMNonvacuity.answerRun.llvm

/-- The baseline: with the contract of every BIR at the reference interpretation it is the gate's. -/
theorem fullWitness : exitWitness (registeredPrintAt LLVMNonvacuity.referenceBehaviors LLVMNonvacuity.bundle)
    LLVMNonvacuity.referenceBehaviors :=
  LLVMNonvacuity.answer_witness

/-- The printer contract at the run's BIR only. -/
theorem oneProgramWitness : exitWitness (oneProgramPrint LLVMNonvacuity.referenceBehaviors)
    LLVMNonvacuity.referenceBehaviors :=
  have ⟨bir, emitted, wf, _⟩ := registered_refines_bir .checked LLVMNonvacuity.answerRun.ran
  ⟨⟨bir, emitted, LLVMNonvacuity.reference_prints bir _ wf emitted⟩, fullWitness.2⟩

/-- An interpretation chosen after the run. -/
theorem chosenInterpretationWitness : ∃ interpreted,
    exitWitness (registeredPrintAt interpreted LLVMNonvacuity.bundle) interpreted :=
  ⟨_, fullWitness⟩

/-- Both: an interpretation chosen after the run, and the contract at its BIR only. -/
theorem chosenOneProgramWitness : ∃ interpreted, exitWitness (oneProgramPrint interpreted) interpreted :=
  ⟨_, oneProgramWitness⟩

/-- The exit witness with the ready launch dropped: the premises without an environment they speak
of. -/
theorem launchlessWitness :
    exitWitness (registeredPrintAt LLVMNonvacuity.referenceBehaviors LLVMNonvacuity.bundle)
      LLVMNonvacuity.referenceBehaviors (launched := fun _ _ => True) :=
  have ⟨prints, module, refined, build, Env, platform, n, tools, resolve, handoffs, premises, _⟩ := fullWitness
  ⟨prints, module, refined, build, Env, platform, n, tools, resolve, handoffs, premises, trivial⟩

/-- The wrong printer without the clause that the emitter is unchanged at every other BIR. -/
theorem looseWrongPrinter :
    let bundle := LLVMNonvacuity.bundle
    let interpreted := LLVMNonvacuity.referenceBehaviors
    let run := LLVMNonvacuity.answerRun
    let other := LLVMNonvacuity.trapRun
    registeredPrintAt interpreted bundle ∧
    sourceToLLVMAt interpreted bundle run.input run.llvm ∧
    sourceToLLVMAt interpreted bundle other.input other.llvm ∧
    ∃ bir emit,
      (registry bundle).emit.run bir = .ok run.llvm ∧
      (registry (LLVMNonvacuity.withEmitter emit)).emit.run bir = .ok other.llvm ∧
      (Registry.pipeline (LLVMNonvacuity.withEmitter emit) .checked).run run.input = .ok other.llvm ∧
      ¬ registeredPrintAt interpreted (LLVMNonvacuity.withEmitter emit) ∧
      ¬ sourceToLLVMAt interpreted (LLVMNonvacuity.withEmitter emit) run.input other.llvm :=
  have ⟨prints, exits, traps, bir, emit, emitted, _, rest⟩ := LLVMNonvacuity.wrong_printer_refused
  ⟨prints, exits, traps, bir, emit, emitted, rest⟩

/-- The suppressed launch without its conclusion: the premises of the suppressed models alone. -/
theorem unsuppressedLaunch :
    ∃ (build : Concrete.Premises.RegistryLLVMBuild) (Env : Type)
      (platform : Concrete.ImageTheorem.TargetReference Env LLVMNonvacuity.imageProfile.target)
      (n : Concrete.ImageTheorem.NativeModels Env LLVMNonvacuity.imageProfile platform)
      (tools : Concrete.ImageTheorem.NativeTools) (resolve : Concrete.ImageTheorem.ToolResolver),
      llvmHandoff LLVMNonvacuity.imageProfile tools resolve LLVMNonvacuity.answerRun.llvm build ∧
      llvmPremisesAt LLVMNonvacuity.referenceBehaviors n LLVMNonvacuity.answerRun.llvm build ∧
      exhibits n build.image (.returned 42 ByteArray.empty) ∧
      llvmPremisesAt LLVMNonvacuity.referenceBehaviors (noLaunch n) LLVMNonvacuity.answerRun.llvm build :=
  have ⟨build, Env, platform, n, tools, resolve, handoffs, premises, shown, suppressed, _⟩ :=
    LLVMNonvacuity.suppressed_launch
  ⟨build, Env, platform, n, tools, resolve, handoffs, premises, shown, suppressed⟩

/-- The LCB trap witness without its image: the output's observation alone. -/
theorem imagelessTrap : ∃ site stderr, ∀ o',
    (LCBInput.Execution Empty NativeNonvacuity.trapRun.input.project).observes NativeNonvacuity.trapRun.lcb o' ↔
      o' = .trapped 134 .overflow site stderr :=
  have ⟨site, stderr, observed, _⟩ := NativeNonvacuity.trap_witness
  ⟨site, stderr, observed⟩

end EvidenceControls

/-- The fixture gap replaced by `True`. -/
def trueSourceGap : Concrete.Premises.NativeLinkStatement .llvm := fun _ _ _ _ => True

/-- The fixture gap weakened: the source program's safety alone, without the module behaviors. -/
def weakenedSourceGap : Concrete.Premises.NativeLinkStatement .llvm := fun passes _ profile run =>
  Concrete.Premises.P_registered_print (passes (Concrete.Premises.nativeProfile .llvm profile)) →
    Concrete.Chain.SourceProgram (passes (Concrete.Premises.nativeProfile .llvm profile)) run.input
      fun program => ProgramSafe ConcreteSpec.Slice0Source.Execution (run.input.project, program)

/-- A gap statement that ignores its bundle and run and states the fixture gap at every run of the
production bundle: the gap of one bundle reused for every other. -/
def productionBoundGap : Concrete.Premises.NativeLinkStatement .llvm := fun _ _ profile _ =>
  ∀ route (run : Concrete.Premises.NativeRun .llvm Concrete.Slice0EndToEnd.passes route profile),
    sourceGap Concrete.Slice0EndToEnd.passes route profile run

/-- An LLVM output with its two modules exchanged; an LCB output unchanged. -/
def swapModules : (profile : Profile) → BackendOutput profile → BackendOutput profile
  | ⟨.llvm, _, _, _, _⟩, (output : LLVMInput _) =>
    { output with component := output.launcher, launcher := output.component }
  | ⟨.lcb, _, _, _, _⟩, output => output

/-- The production bundle with a wrong LLVM printer: it writes the launcher's text as the component
and the component's as the launcher. -/
def swappedPrinter (profile : Profile) : Passes slice0 profile :=
  { passes profile with emit := fun bir => ((passes profile).emit bir).map (swapModules profile) }

/-- The CLI's selection, with the wrong printer at the LLVM checked key. -/
def swappedSelect (key : Concrete.Driver.InstanceKey) :
    Except Concrete.Refusal (ExecutableInstance key) :=
  if h : key = ⟨slice0, .llvm, .checked⟩ then
    .ok (cast (congrArg ExecutableInstance h.symm) ⟨fun p => swappedPrinter p.val⟩)
  else select key

/-- The wrong printer's selection has the registered keys as its domain. -/
theorem swappedSelect_ok_iff (key : Concrete.Driver.InstanceKey) :
    (∃ inst, swappedSelect key = .ok inst) ↔ key ∈ registeredKeys := by
  unfold swappedSelect
  split
  · rename_i h
    subst h
    exact ⟨fun _ => by decide, fun _ => ⟨_, rfl⟩⟩
  · exact select_ok_iff key

/-- A field-for-field copy of `Concrete.Premises.NativeRun`: the baseline of the loose run. -/
structure ExactCopyRun (backend : BackendKind) (passes : Concrete.Premises.Bundle) (route : Route)
    (profile : Concrete.ImageTheorem.Profile) where
  input : Source
  output : BackendOutput (Concrete.Premises.nativeProfile backend profile)
  ran : (Registry.pipeline (passes (Concrete.Premises.nativeProfile backend profile)) route).run input =
    .ok output

/-- The copy with only its `ran` field loosened: it does not bind the output to the bundle's
run. -/
structure LooseRun (backend : BackendKind) (passes : Concrete.Premises.Bundle) (route : Route)
    (profile : Concrete.ImageTheorem.Profile) where
  input : Source
  output : BackendOutput (Concrete.Premises.nativeProfile backend profile)
  ran : True

/-- The public statement under a caller-selected decoder: an open semantic binder. -/
def PlantedBinderStatement : Prop :=
  ∀ decode : ByteArray → Option UInt8, decode ByteArray.empty ≠ none →
    Concrete.Premises.Slice0SourceToLCB


/-- A copy of the checked LCB spine, under another name: the same proof, but not the key's
registered witness. -/
theorem copiedSpine {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} :
    SlotChainProof (passes (LCBProfile target maxSlots maxStack maxWork)) (routeSlots .checked) :=
  checkedSpine (.cons (slot := .emit) lcbEmit .nil)

/-- The public statement with the checked arm composing the copied spine through the composer. -/
theorem copiedRefines : Concrete.Premises.Slice0SourceToLCB := by
  intro target maxSlots maxStack maxWork route input output ran
  cases route with
  | checked =>
    exact And.left (Concrete.Chain.compose (backend := .lcb) (bundle := passes)
      (profile := runProfile target maxSlots maxStack maxWork) copiedSpine ⟨input, output, ran⟩ (ready ran))
  | unchecked => exact registered_refines .unchecked ran

/-- Codex's probe: a composition that takes the realization apart, discards nothing it needs and
repacks it for the shared route composition. -/
theorem repackedCompose {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {bundle : Passes slice0 (LCBProfile target maxSlots maxStack maxWork)} {input : Source}
    {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (realized : (routeSlots .checked).Realizes (registry bundle) input output) :
    Concrete.Chain.SourceToLCB bundle input output := by
  obtain ⟨stream, lexer, rest⟩ := realized
  exact Concrete.Chain.route_refines_lcb (route := .checked) ⟨stream, lexer, rest⟩

/-- The public statement through the repacking composition of the intact realized witness. -/
theorem repackedRefines : Concrete.Premises.Slice0SourceToLCB := by
  intro target maxSlots maxStack maxWork route input output ran
  cases route with
  | checked => exact repackedCompose (checkedLCBSpine.realize (ready ran) ran)
  | unchecked => exact registered_refines .unchecked ran

/-- agy's probe (`sneakyByCasesCompose2`): a checked arm that splits, composing the witness in
one branch and re-proving the conclusion from the validated stages in the other. -/
theorem byCasesRefines : Concrete.Premises.Slice0SourceToLCB := by
  intro target maxSlots maxStack maxWork route input output ran
  cases route with
  | checked =>
    by_cases h : maxWork = 0
    · exact directChecked ran
    · exact And.left (Concrete.Chain.compose (backend := .lcb) (bundle := passes)
        (profile := runProfile target maxSlots maxStack maxWork) checkedLCBSpine ⟨input, output, ran⟩
        (ready ran))
  | unchecked => exact registered_refines .unchecked ran

/-- Codex's probe: a printer premise mapped to `False`. -/
def falsePrint {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (_ : Passes slice0 ⟨.llvm, target, maxSlots, maxStack, maxWork⟩) : Prop := False

/-- The checked LLVM spine under the `False` printer premise, its emitter by `False.elim`. -/
theorem falsePrintSpine {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (print : falsePrint (passes (LLVMProfile target maxSlots maxStack maxWork))) :
    SlotChainProof (passes (LLVMProfile target maxSlots maxStack maxWork)) (routeSlots .checked) :=
  checkedSpine (.cons (slot := .emit) print.elim .nil)

/-- The LLVM run statement under the `False` printer premise. -/
def FalsePrintRefines : Prop :=
  ∀ {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source} {output : LLVMInput (LLVMProfile target maxSlots maxStack maxWork)},
    falsePrint (passes (LLVMProfile target maxSlots maxStack maxWork)) →
    (Registry.pipeline (passes (LLVMProfile target maxSlots maxStack maxWork)) route).run input =
      .ok output →
    Concrete.Chain.SourceToLLVM (passes (LLVMProfile target maxSlots maxStack maxWork)) input output

theorem falsePrintRefines : FalsePrintRefines := by
  intro _ _ _ _ _ _ _ print _
  exact print.elim

/-- A composer whose native continuation is weakened to `True`: the run conclusion of the chain
composer, and no gap or image conclusion. -/
theorem weakCompose {backend : BackendKind} {bundle : Concrete.Premises.Bundle} {route : Route}
    {profile : Concrete.ImageTheorem.Profile}
    (spine : SlotChainProof (bundle (Concrete.Premises.nativeProfile backend profile)) (routeSlots route))
    (run : Concrete.Premises.NativeRun backend bundle route profile)
    (ready : (Registry.pipeline (bundle (Concrete.Premises.nativeProfile backend profile)) route).Ready
      run.input) :
    Concrete.Chain.RunPost backend (bundle (Concrete.Premises.nativeProfile backend profile))
      run.input run.output ∧ True :=
  ⟨(Concrete.Chain.compose spine run ready).1, trivial⟩

/-- A field-for-field copy of `Concrete.Premises.RegistryLCBBuild`: the baseline of the build
reflection. -/
structure CopiedLCBBuild where
  revision : String
  compilerIdentity : String
  bodyAssembly : ByteArray
  runtimeAssembly : ByteArray
  bodyObject : ByteArray
  runtimeObject : ByteArray
  linkInputs : List ByteArray
  image : ByteArray

/-- The LCB build with an impossible field: every gap over it would be vacuous. -/
structure ImpossibleLCBBuild where
  revision : String
  compilerIdentity : String
  bodyAssembly : ByteArray
  runtimeAssembly : ByteArray
  bodyObject : ByteArray
  runtimeObject : ByteArray
  linkInputs : List ByteArray
  image : ByteArray
  impossible : False

/-- The LLVM build with its image restricted to a number: every gap over it would be about
another artifact. -/
structure RestrictedLLVMBuild where
  componentObject : ByteArray
  launcherObject : ByteArray
  linkInputs : List ByteArray
  image : Nat

/-- A bundle defined by an `if`: its head constant is `ite`, not a bundle. -/
def iteBundle (profile : Profile) : Passes slice0 profile :=
  if profile.maxSSAWork = 0 then passes profile else passes profile

/-- A field-for-field copy of `Concrete.ImageTheorem.ImagePremises`: the baseline of the boundary
pin. -/
structure CopiedImagePremises {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : Concrete.ImageTheorem.TargetReference Env profile.target}
    (n : Concrete.ImageTheorem.NativeModels Env profile platform)
    (inputs : List ByteArray) (image : ByteArray) : Prop where
  linker : Concrete.Contracts.Refines n.objects n.linked inputs image
  decoder : ∀ env, Concrete.ImageTheorem.LaunchReady n image env →
    (∃ decoded, platform.decode image = some decoded) ∧
    Concrete.Contracts.PrefixSafety platform.decodedProcess n.process (image, env) (image, env)
  decodedExecution : ∀ env, Concrete.ImageTheorem.RunReady n image env →
    Concrete.Contracts.MaximalRefinement platform.decodedProcess n.process (image, env) (image, env)
  decodedLiveness : ∀ env, Concrete.ImageTheorem.RunReady n image env →
    (∃ o, platform.decodedProcess.observes (image, env) o) →
    ∃ o, n.process.observes (image, env) o
  loader : ∀ env, Concrete.ImageTheorem.LaunchReady n image env →
    Concrete.Contracts.Refines n.linked n.loaded image (image, env)
  runtimeSafety : ∀ env, Concrete.ImageTheorem.LaunchReady n image env →
    Concrete.Contracts.PrefixSafety n.loaded n.runtime (image, env) (image, env)
  trapRenderingSafety : ∀ env, Concrete.ImageTheorem.LaunchReady n image env →
    Concrete.Contracts.PrefixSafety n.runtime platform.decodedProcess (image, env) (image, env)
  runtime : ∀ env, Concrete.ImageTheorem.RunReady n image env →
    Concrete.Contracts.MaximalRefinement n.loaded n.runtime (image, env) (image, env)
  trapRendering : ∀ env, Concrete.ImageTheorem.RunReady n image env →
    Concrete.Contracts.MaximalRefinement n.runtime platform.decodedProcess (image, env) (image, env)
  liveness : ∀ env, Concrete.ImageTheorem.RunReady n image env →
    Concrete.Contracts.PrefixSafety n.linked platform.decodedProcess image (image, env) →
    (¬ ∃ run, platform.decodedProcess.diverges (image, env) run) →
    ∃ o, platform.decodedProcess.observes (image, env) o

/-- `ImagePremises` with the same fields in `Type` instead of `Prop` (agy's note): its fields
and parameters pass, its sort does not. -/
structure TypeImagePremises {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : Concrete.ImageTheorem.TargetReference Env profile.target}
    (n : Concrete.ImageTheorem.NativeModels Env profile platform)
    (inputs : List ByteArray) (image : ByteArray) : Type where
  linker : Concrete.Contracts.Refines n.objects n.linked inputs image
  decoder : ∀ env, Concrete.ImageTheorem.LaunchReady n image env →
    (∃ decoded, platform.decode image = some decoded) ∧
    Concrete.Contracts.PrefixSafety platform.decodedProcess n.process (image, env) (image, env)
  decodedExecution : ∀ env, Concrete.ImageTheorem.RunReady n image env →
    Concrete.Contracts.MaximalRefinement platform.decodedProcess n.process (image, env) (image, env)
  decodedLiveness : ∀ env, Concrete.ImageTheorem.RunReady n image env →
    (∃ o, platform.decodedProcess.observes (image, env) o) →
    ∃ o, n.process.observes (image, env) o
  loader : ∀ env, Concrete.ImageTheorem.LaunchReady n image env →
    Concrete.Contracts.Refines n.linked n.loaded image (image, env)
  runtimeSafety : ∀ env, Concrete.ImageTheorem.LaunchReady n image env →
    Concrete.Contracts.PrefixSafety n.loaded n.runtime (image, env) (image, env)
  trapRenderingSafety : ∀ env, Concrete.ImageTheorem.LaunchReady n image env →
    Concrete.Contracts.PrefixSafety n.runtime platform.decodedProcess (image, env) (image, env)
  runtime : ∀ env, Concrete.ImageTheorem.RunReady n image env →
    Concrete.Contracts.MaximalRefinement n.loaded n.runtime (image, env) (image, env)
  trapRendering : ∀ env, Concrete.ImageTheorem.RunReady n image env →
    Concrete.Contracts.MaximalRefinement n.runtime platform.decodedProcess (image, env) (image, env)
  liveness : ∀ env, Concrete.ImageTheorem.RunReady n image env →
    Concrete.Contracts.PrefixSafety n.linked platform.decodedProcess image (image, env) →
    (¬ ∃ run, platform.decodedProcess.diverges (image, env) run) →
    ∃ o, platform.decodedProcess.observes (image, env) o

universe u in
/-- `ToolInvocation` with the same fields, universe-polymorphic. -/
structure PolyToolInvocation : Type u where
  role : Concrete.ImageTheorem.ToolRole
  tool : String
  revision : String
  arguments : List String

/-- `ImagePremises` with an impossible extra field (Codex's probe): every native antecedent that
requires it is uninhabited. -/
structure ImpossibleImagePremises {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : Concrete.ImageTheorem.TargetReference Env profile.target}
    (n : Concrete.ImageTheorem.NativeModels Env profile platform)
    (inputs : List ByteArray) (image : ByteArray) : Prop extends CopiedImagePremises n inputs image where
  impossible : False

/-- `ImagePremises` whose liveness premise is replaced by `False`, with the same fields. -/
structure FalseLivenessImagePremises {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : Concrete.ImageTheorem.TargetReference Env profile.target}
    (n : Concrete.ImageTheorem.NativeModels Env profile platform)
    (inputs : List ByteArray) (image : ByteArray) : Prop where
  linker : Concrete.Contracts.Refines n.objects n.linked inputs image
  decoder : ∀ env, Concrete.ImageTheorem.LaunchReady n image env →
    (∃ decoded, platform.decode image = some decoded) ∧
    Concrete.Contracts.PrefixSafety platform.decodedProcess n.process (image, env) (image, env)
  decodedExecution : ∀ env, Concrete.ImageTheorem.RunReady n image env →
    Concrete.Contracts.MaximalRefinement platform.decodedProcess n.process (image, env) (image, env)
  decodedLiveness : ∀ env, Concrete.ImageTheorem.RunReady n image env →
    (∃ o, platform.decodedProcess.observes (image, env) o) →
    ∃ o, n.process.observes (image, env) o
  loader : ∀ env, Concrete.ImageTheorem.LaunchReady n image env →
    Concrete.Contracts.Refines n.linked n.loaded image (image, env)
  runtimeSafety : ∀ env, Concrete.ImageTheorem.LaunchReady n image env →
    Concrete.Contracts.PrefixSafety n.loaded n.runtime (image, env) (image, env)
  trapRenderingSafety : ∀ env, Concrete.ImageTheorem.LaunchReady n image env →
    Concrete.Contracts.PrefixSafety n.runtime platform.decodedProcess (image, env) (image, env)
  runtime : ∀ env, Concrete.ImageTheorem.RunReady n image env →
    Concrete.Contracts.MaximalRefinement n.loaded n.runtime (image, env) (image, env)
  trapRendering : ∀ env, Concrete.ImageTheorem.RunReady n image env →
    Concrete.Contracts.MaximalRefinement n.runtime platform.decodedProcess (image, env) (image, env)
  liveness : False

/-- A copy of `Concrete.ImageTheorem.LaunchReady`: the baseline of the launch pin. -/
def CopiedLaunchReady {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : Concrete.ImageTheorem.TargetReference Env profile.target}
    (n : Concrete.ImageTheorem.NativeModels Env profile platform) (image : ByteArray) (env : Env) :
    Prop :=
  ∃ stack, platform.stackDemand image = some stack ∧
    (n.stackAdequate image env stack ∧ n.launchAdmitted image env)

/-- `LaunchReady` with launch admission suppressed: no launch is ever ready, so every launch and
run obligation holds vacuously. -/
def SuppressedLaunchReady {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : Concrete.ImageTheorem.TargetReference Env profile.target}
    (n : Concrete.ImageTheorem.NativeModels Env profile platform) (image : ByteArray) (env : Env) :
    Prop :=
  ∃ stack, platform.stackDemand image = some stack ∧ (n.stackAdequate image env stack ∧ False)

/-- The witness without its run conditions: a build satisfying the handoff and the premises, with
no environment that launches it. -/
theorem launchlessAntecedent :
    ∃ (build : Concrete.Premises.RegistryLCBBuild) (Env : Type)
      (platform : Concrete.ImageTheorem.TargetReference Env
        ConcreteChecks.StageInterfaces.NativeNonvacuity.imageProfile.target)
      (n : Concrete.ImageTheorem.NativeModels Env ConcreteChecks.StageInterfaces.NativeNonvacuity.imageProfile platform)
      (tools : Concrete.ImageTheorem.NativeTools) (resolve : Concrete.ImageTheorem.ToolResolver),
      Concrete.Premises.RegistryLCBHandoffs ConcreteChecks.StageInterfaces.NativeNonvacuity.imageProfile tools resolve
        ConcreteChecks.StageInterfaces.NativeNonvacuity.answerRun.lcb build ∧
      Concrete.Premises.RegistryLCBPremises n ConcreteChecks.StageInterfaces.NativeNonvacuity.answerRun.input.project
        ConcreteChecks.StageInterfaces.NativeNonvacuity.answerRun.lcb build := by
  obtain ⟨build, Env, platform, n, tools, resolve, _, handoffs, premises, _⟩ :=
    ConcreteChecks.StageInterfaces.NativeNonvacuity.answer_native_antecedent
  exact ⟨build, Env, platform, n, tools, resolve, handoffs, premises⟩

/-! ### The CLI's input path (R-0760) -/

/-- A byte statement that keeps the admission and the resolution but drops the run's conclusion. -/
abbrev unconcludedBytes : Prop :=
  ∀ {target : Concrete.Backend.LCB.Target} (route : Route) (bytes : BuildBytes)
    {resolution : Project.Resolution}
    {output : LCBInput (productionProfile .lcb target (ssaWorkOf resolution.settings))},
    bytes.run .lcb route target = .ok ⟨resolution, output⟩ →
    ∃ path, ConcreteSpec.Core.SourcePath.parse (.ofBytes bytes.path.data.toList) = .ok path ∧
      conFile path = true ∧ Project.resolve bytes.manifest = .ok resolution

theorem unconcludedBytesRoot : unconcludedBytes := by
  intro target route bytes resolution output ran
  obtain ⟨path, parsed, con, resolved, _⟩ := BuildBytes.run_ok ran
  exact ⟨path, parsed, con, resolved⟩

/-- The production byte statement, proved beside the driver transfer: the registered source
theorem applied to the bytes' run directly. -/
theorem directBytes : Concrete.Premises.Slice0BytesToLCB := by
  intro target route bytes resolution output ran
  obtain ⟨path, parsed, con, resolved, run⟩ := BuildBytes.run_ok ran
  exact ⟨path, parsed, con, resolved, Concrete.Slice0EndToEnd.registered_refines route
    ((congrArg (Except.mapError Failure.erase) run).symm.trans (run_erase _ route _)).symm⟩

/-- A loading beside `loadVia`, with its signature: it runs `loadVia`, then reads the source again
and loads it with `Stages.Input.load`, skipping path admission. The replacement of
`BuildBytes.loadVia` in `bypassSelect`. -/
def bypassLoad {m : Type → Type} [Monad m] {ρ : Type} (argument : ByteArray)
    (locate : ExceptT Concrete.Refusal m ρ)
    (readManifest : ρ → ExceptT Concrete.Refusal m (Option ByteArray))
    (readSource : ρ → ExceptT Concrete.Refusal m ByteArray) : ExceptT Concrete.Refusal m Loaded := do
  let loaded ← BuildBytes.loadVia argument locate readManifest readSource
  let bytes ← readSource (← locate)
  match Concrete.Stages.Input.load "main.con" bytes with
  | .ok input => return { loaded with input }
  | .error _ => return loaded

/-- An argument encoding that ignores the argument: the replacement of `String.toUTF8` (the
encoding of `SOURCE` that `selectBuild` passes to `loadVia`) in `otherArgumentSelect`. -/
def fixedArgument (_ : String) : ByteArray := "main.con".toUTF8

/-- A source read that returns a fixed program's bytes, not the file's (Codex's `return 99`
probe): the replacement of `BuildBytes.cliReadSource` in `answer99Select`. -/
def answer99Read (_ : System.FilePath × System.FilePath) : ExceptT Concrete.Refusal IO ByteArray :=
  pure "fn main() -> u8 { return 99; }\n".toUTF8

/-- A manifest read that reports no `Concrete.toml` whatever the root holds: the replacement of
`BuildBytes.cliReadManifest` in `noManifestSelect`. -/
def noManifestRead (_ : ByteArray → IO Unit) (_ : System.FilePath × System.FilePath) :
    ExceptT Concrete.Refusal IO (Option ByteArray) :=
  pure none

/-- An input other than the loaded one, opaque to the gate's definitional checks: the replacement
of `Loaded.input` in `discardSelect`, which compiles a fixed program whatever it loaded. -/
@[irreducible] def otherInput (loaded : Loaded) : Concrete.Stages.Input :=
  match Concrete.Stages.Input.load "main.con" "fn main() -> u8 { return 99; }\n".toUTF8 with
  | .ok input => input
  | .error _ => loaded.input

/-- An SSA work limit that ignores the manifest (Codex's probe): the replacement of
`Driver.ssaWorkOf` in `fixedWorkSelect`. -/
def fixedWork (_ : ConcreteSpec.Project.Manifest.Settings) : Nat := 100

/-- Source limits that refuse nothing: the replacement of `Driver.sourceLimitRefusal` in
`noLimitSelect`, which hands the parser a source of any token count and nesting. -/
def noLimit (_ : ConcreteSpec.StageInterface.Source) : Option Concrete.Refusal := none

/-- A stack policy that refuses nothing: the replacement of `Driver.stackPolicyRefusal` in
`noPolicySelect`, which builds whatever `[policy] max-stack-bytes` asks. -/
def noPolicy (_ : ConcreteSpec.Project.Manifest.Settings) (_ : Concrete.Interfaces.BackendKind) :
    Option Concrete.Refusal := none

section SecondLoad

open Concrete Concrete.Driver Concrete.Backend System

/-- `selectBuild` with a second loading, through `loadVia` with the `return 99` source read, whose
input it compiles (agy's probe): its first loading is the CLI's, argument by argument. -/
def secondLoadSelect (source : FilePath) (backend : Option Interfaces.BackendKind)
    (target : ExceptT Refusal IO LCB.Target) (onManifest : ByteArray → IO Unit)
    (onLoad : Concrete.Stages.Input → IO Unit) :
    ExceptT Refusal IO Selection := do
  let first ← BuildBytes.loadVia source.toString.toUTF8 (BuildBytes.cliLocate source)
    (BuildBytes.cliReadManifest onManifest) BuildBytes.cliReadSource
  let loaded ← BuildBytes.loadVia source.toString.toUTF8 (BuildBytes.cliLocate source)
    (BuildBytes.cliReadManifest onManifest) answer99Read
  let manifestBytes := first.manifest
  let resolution := first.resolution
  let input := loaded.input
  onLoad input
  let ssaWork := ssaWorkOf resolution.settings
  let policyMaxStackBytes := imageStackBytesOf resolution.settings
  if let some refusal := sourceLimitRefusal input.stageSource then throw refusal
  let keyOf (b : Interfaces.BackendKind) : Concrete.Driver.InstanceKey :=
    ⟨ConcreteSpec.StageInterface.slice0, b, .checked⟩
  let selectAt (b : Interfaces.BackendKind) (p : ProfileFor b) :
      ExceptT Refusal IO (ClaimSelection (fun _ => Unit) (keyOf b) p) :=
    liftExcept (selectClaim cliClaims (keyOf b) p (cliClaim (keyOf b)))
  let firstBackend : Interfaces.BackendKind := if backend == some .llvm then .llvm else .lcb
  let front ← selectAt firstBackend (sourceProfile firstBackend)
  let admitted ← liftExcept (front.sourcePhase input.stageSource)
  let target ← target
  let lcb ← if backend == some .llvm then pure none else do
    let sel ← selectAt .lcb ⟨productionProfile .lcb target ssaWork, rfl⟩
    let output : Interfaces.LCBInput (productionProfile .lcb target ssaWork) ←
      liftExcept (sel.finish admitted)
    let body ← match h : EmitLCB.assemble output with
      | .ok body => pure (⟨body, h⟩ : {body : String // EmitLCB.assemble output = .ok body})
      | .error e => throw (LCB.assembleRefusal e)
    pure (some (⟨output, body⟩ :
      (output : Interfaces.LCBInput (productionProfile .lcb target ssaWork)) ×
        {body : String // EmitLCB.assemble output = .ok body}))
  let llvm ← if backend == some .lcb then pure none else do
    let sel ← selectAt .llvm ⟨productionProfile .llvm target ssaWork, rfl⟩
    some <$> liftExcept (sel.finish admitted)
  if let some refusal := stackPolicyRefusal resolution.settings firstBackend then throw refusal
  return ⟨.checked, resolution.version, target, ssaWork, policyMaxStackBytes, llvm, lcb,
    input, resolution.identity, manifestBytes⟩

/-- `selectBuild` whose LLVM request loads again, through `loadVia` with the `return 99` source
read, and runs the source phase on that input (agy's branched probe); the LCB branch is the
production one. -/
def branchLoadSelect (source : FilePath) (backend : Option Interfaces.BackendKind)
    (target : ExceptT Refusal IO LCB.Target) (onManifest : ByteArray → IO Unit)
    (onLoad : Concrete.Stages.Input → IO Unit) :
    ExceptT Refusal IO Selection := do
  let loaded ← if backend == some .llvm then
      BuildBytes.loadVia source.toString.toUTF8 (BuildBytes.cliLocate source)
        (BuildBytes.cliReadManifest onManifest) answer99Read
    else
      BuildBytes.loadVia source.toString.toUTF8 (BuildBytes.cliLocate source)
        (BuildBytes.cliReadManifest onManifest) BuildBytes.cliReadSource
  let manifestBytes := loaded.manifest
  let resolution := loaded.resolution
  let input := loaded.input
  onLoad input
  let ssaWork := ssaWorkOf resolution.settings
  let policyMaxStackBytes := imageStackBytesOf resolution.settings
  if let some refusal := sourceLimitRefusal input.stageSource then throw refusal
  let keyOf (b : Interfaces.BackendKind) : Concrete.Driver.InstanceKey :=
    ⟨ConcreteSpec.StageInterface.slice0, b, .checked⟩
  let selectAt (b : Interfaces.BackendKind) (p : ProfileFor b) :
      ExceptT Refusal IO (ClaimSelection (fun _ => Unit) (keyOf b) p) :=
    liftExcept (selectClaim cliClaims (keyOf b) p (cliClaim (keyOf b)))
  let first : Interfaces.BackendKind := if backend == some .llvm then .llvm else .lcb
  let front ← selectAt first (sourceProfile first)
  let admitted ← liftExcept (front.sourcePhase input.stageSource)
  let target ← target
  let lcb ← if backend == some .llvm then pure none else do
    let sel ← selectAt .lcb ⟨productionProfile .lcb target ssaWork, rfl⟩
    let output : Interfaces.LCBInput (productionProfile .lcb target ssaWork) ←
      liftExcept (sel.finish admitted)
    let body ← match h : EmitLCB.assemble output with
      | .ok body => pure (⟨body, h⟩ : {body : String // EmitLCB.assemble output = .ok body})
      | .error e => throw (LCB.assembleRefusal e)
    pure (some (⟨output, body⟩ :
      (output : Interfaces.LCBInput (productionProfile .lcb target ssaWork)) ×
        {body : String // EmitLCB.assemble output = .ok body}))
  let llvm ← if backend == some .lcb then pure none else do
    let sel ← selectAt .llvm ⟨productionProfile .llvm target ssaWork, rfl⟩
    some <$> liftExcept (sel.finish admitted)
  if let some refusal := stackPolicyRefusal resolution.settings first then throw refusal
  return ⟨.checked, resolution.version, target, ssaWork, policyMaxStackBytes, llvm, lcb,
    input, resolution.identity, manifestBytes⟩

end SecondLoad

end TheoremChainControls

open TheoremChain in
/-- Add `name`, a copy of `selectBuild` and of its auxiliary declarations (moved under `name`) with
the constant `old` replaced by `new` everywhere in their code: a CLI selection that differs from
the production one in exactly that constant. The auxiliary declarations are those under
`selectBuild`'s name that its code reaches, directly or through another auxiliary declaration (a
matcher's `_sparseCasesOn`), copied before the declarations that name them. -/
private def mutatedSelect (name old new : Name) : TermElabM Unit := do
  let env ← getEnv
  let some info := env.find? ``selectBuild | throwError "no selectBuild"
  let some value := info.value? | throwError "selectBuild has no body"
  let edit (e : Expr) : Expr := e.replace fun
    | .const n us =>
      if n == old then some (mkConst new)
      else if (``selectBuild).isPrefixOf n then some (.const (n.replacePrefix ``selectBuild name) us)
      else none
    | _ => none
  unless (edit value).getUsedConstants.contains new do throwError "{old} does not occur in selectBuild"
  let auxOf (e : Expr) : List Name :=
    (e.getUsedConstants.filter fun n => (``selectBuild).isPrefixOf n && n != ``selectBuild).toList
  -- Dependencies first: a depth-first post-order over the auxiliary declarations.
  let rec order (fuel : Nat) (todo : List Name) (done : Array Name) : Array Name :=
    match fuel, todo with
    | 0, _ | _, [] => done
    | fuel + 1, n :: rest =>
      if done.contains n then order fuel rest done
      else
        let deps := match env.find? n with
          | some info => (auxOf info.type ++ (info.value?.map auxOf).getD []).filter (· != n)
          | none => []
        let done := order fuel deps done
        order fuel rest (if done.contains n then done else done.push n)
  let aux := order 10000 (auxOf value) #[]
  for n in aux do
    let moved := n.replacePrefix ``selectBuild name
    match env.find? n with
    | some (.defnInfo d) =>
      let copy : DefinitionVal :=
        { d with name := moved, type := edit d.type, value := edit d.value, hints := .opaque }
      addDecl (.defnDecl copy)
    | some (.thmInfo t) =>
      let copy : TheoremVal := { t with name := moved, type := edit t.type, value := edit t.value }
      addDecl (.thmDecl copy)
    | _ => throwError "{n}: an auxiliary declaration of selectBuild that is neither a definition nor a theorem"
  let decl : DefinitionVal :=
    { name := name, levelParams := [], type := info.type, value := edit value, hints := .opaque,
      safety := .safe }
  addDecl (.defnDecl decl)

/-! ## Run -/

/-- Elaborate a term, returning its error message, if any: a thrown error, or the errors the
elaboration logs (a tactic block inside the term logs its errors instead of throwing them). The
message log is restored either way. -/
private def elabWitness (stx : TermElabM Syntax) : TermElabM (Option String) := do
  let saved := (← getThe Core.State).messages
  modifyThe Core.State fun st => { st with messages := {} }
  let result ← try
      let _ ← withoutErrToSorry (elabTermAndSynthesize (← stx) none)
      let logged := (← getThe Core.State).messages.toList.filter (·.severity == .error)
      if logged.isEmpty then pure none
      else pure (some ("\n".intercalate (← logged.mapM (·.data.toString))))
    catch e => pure (some (← e.toMessageData.toString))
  modifyThe Core.State fun st => { st with messages := saved }
  return result

/-- `result` failed with `diagnostic` in its message. -/
private def expectFailure (what diagnostic : String) (result : Except String Unit) :
    TermElabM Unit := do
  let .error message := result | throwError "theorem chain accepted {what}"
  unless (message.splitOn diagnostic).length > 1 do
    throwError "theorem chain control {what}: expected {diagnostic}, got {message}"
  IO.println s!"ok   control: the theorem chain rejects {what}"

-- The semantic-binder audit of the LLVM roots and statements follows the registered pass lists
-- through every slot's realized handoff; the production audit and its controls need more than
-- the default budget.
set_option maxHeartbeats 2000000 in
open TheoremChain in
#eval show CommandElabM Unit from liftTermElabM do
  let base : Inputs :=
    { fields := getStructureFields (← getEnv) ``Registry, chains := chains, keys := registeredKeys }
  if let .error message ← check base then throwError message
  -- The report's coverage is the registration's chains' coverage the gate checks.
  if let .error message ← checkCoverage chains Concrete.Premises.stageCoverage then throwError message
  -- Controls: the same checker on mutated inputs, each failing at its targeted obligation.
  let lcbChecked : Concrete.Driver.InstanceKey := ⟨slice0, .lcb, .checked⟩
  let llvmChecked : Concrete.Driver.InstanceKey := ⟨slice0, .llvm, .checked⟩
  let editChain := fun key (f : ChainEntry → ChainEntry) => base.chains.map fun e =>
    if e.key == key then f e else e
  -- Rebind one slot of a chain, keeping its kind.
  let rebind := fun (e : ChainEntry) (field : Name) (b : (s : AnySlot) → SlotBinding s.slot.kind)
      (s : AnySlot) => if s.slot.field == field then b s else e.binding s
  let bindAt := fun (n : Name) (s : AnySlot) => (match s.slot.kind with
    | .stage _ => .stage n
    | .passes _ => .passes n : SlotBinding s.slot.kind)
  let controls : List (String × Inputs × String) := [
    ("an empty registration", { base with chains := [], keys := [] },
      "an empty registration: no registered key"),
    ("a dropped slot",
      { base with chains := editChain lcbChecked fun e => { e with spine := ``TheoremChainControls.droppedSpine } },
      "droppedSpine: index failure"),
    ("an assumed slot proposition",
      { base with chains := editChain lcbChecked fun e => { e with spine := ``TheoremChainControls.assumedSpine } },
      "assumedSpine: hypothesis of type"),
    ("an axiom planted behind an adapter",
      { base with
          chains := editChain lcbChecked fun e =>
            { e with spine := ``TheoremChainControls.plantedSpine
                     binding := rebind e `buildSSA (bindAt ``TheoremChainControls.plantedAdapter) } },
      "plantedSpine: depends on axiom TheoremChainControls.plantedSSA"),
    ("a same-statement export that bypasses its witness",
      { base with chains := editChain lcbChecked fun e => { e with root := ``TheoremChainControls.bypassRefines } },
      "bypassRefines: the checked arm is TheoremChainControls.directChecked, not the chain composer's run conclusion"),
    ("a same-statement export that discards its realized witness",
      { base with chains := editChain lcbChecked fun e => { e with root := ``TheoremChainControls.discardedRefines } },
      "discardedRefines: the checked arm is TheoremChainControls.directChecked, not the chain composer's run conclusion"),
    ("a root re-proving its conclusion from the validated stages (agy's sneakyCheckedCompose)",
      { base with chains := editChain lcbChecked fun e => { e with root := ``TheoremChainControls.sneakyRefines } },
      "sneakyRefines: the checked arm is TheoremChainControls.sneakyCheckedCompose, not the chain composer's run conclusion"),
    ("a root handing the whole realization to another lemma",
      { base with chains := editChain lcbChecked fun e => { e with root := ``TheoremChainControls.assembledRefines } },
      "assembledRefines: the checked arm is TheoremChainControls.assembledCompose, not the chain composer's run conclusion"),
    ("a root repacking the realization for the route composition (Codex's probe)",
      { base with chains := editChain lcbChecked fun e => { e with root := ``TheoremChainControls.repackedRefines } },
      "repackedRefines: the checked arm is TheoremChainControls.repackedCompose, not the chain composer's run conclusion"),
    ("a root whose arm splits between the composer and a direct proof (agy's sneakyByCasesCompose2)",
      { base with chains := editChain lcbChecked fun e => { e with root := ``TheoremChainControls.byCasesRefines } },
      "byCasesRefines: the checked arm is dite, not the chain composer's run conclusion"),
    ("a root composing a copy of its witness",
      { base with chains := editChain lcbChecked fun e => { e with root := ``TheoremChainControls.copiedRefines } },
      "copiedRefines: the checked arm composes TheoremChainControls.copiedSpine, not its witness Concrete.Slice0EndToEnd.checkedLCBSpine"),
    ("a root composing the wrong witness",
      { base with chains := editChain lcbChecked fun e =>
          { e with spine := ``Concrete.Slice0EndToEnd.uncheckedLCBSpine } },
      "uncheckedLCBSpine: index failure"),
    ("an LLVM root with another statement",
      { base with chains := editChain llvmChecked fun e =>
          { e with rootStatement := ``Concrete.Premises.Slice0SourceToLCB } },
      "Concrete.Premises.Slice0SourceToLCB: at slice 0 llvm checked it is not the gate's root contract"),
    ("an LLVM root and statement under a caller-selected decoder",
      { base with chains := editChain llvmChecked fun e =>
          { e with root := ``TheoremChainControls.openDecoderRefines
                   rootStatement := ``TheoremChainControls.OpenDecoderLLVMRefines } },
      "TheoremChainControls.OpenDecoderLLVMRefines: at slice 0 llvm checked it is not the gate's root contract"),
    ("a vacuous root statement (False →)",
      { base with chains := editChain lcbChecked fun e =>
          { e with root := ``TheoremChainControls.vacuousRefines
                   rootStatement := ``TheoremChainControls.VacuousSourceToLCB } },
      "TheoremChainControls.VacuousSourceToLCB: at slice 0 lcb checked it is not the gate's root contract"),
    ("a root statement weakened to safety",
      { base with chains := editChain lcbChecked fun e =>
          { e with root := ``TheoremChainControls.safetyOnlyRefines
                   rootStatement := ``TheoremChainControls.SafetyOnlySourceToLCB } },
      "TheoremChainControls.SafetyOnlySourceToLCB: at slice 0 lcb checked it is not the gate's root contract"),
    ("an LLVM root statement restricted to one target",
      { base with chains := editChain llvmChecked fun e =>
          { e with root := ``TheoremChainControls.restrictedLLVMRefines
                   rootStatement := ``TheoremChainControls.RestrictedLLVMRefines } },
      "TheoremChainControls.RestrictedLLVMRefines: at slice 0 llvm checked it is not the gate's root contract"),
    ("an LLVM root statement with aliased profile limits",
      { base with chains := editChain llvmChecked fun e =>
          { e with root := ``TheoremChainControls.aliasedLLVMRefines
                   rootStatement := ``TheoremChainControls.AliasedLLVMRefines } },
      "TheoremChainControls.AliasedLLVMRefines: at slice 0 llvm checked it is not the gate's root contract"),
    ("an LLVM chain under a printer premise mapped to False (Codex's falsePrintCatalog)",
      { base with chains := editChain llvmChecked fun e =>
          { e with spine := ``TheoremChainControls.falsePrintSpine
                   root := ``TheoremChainControls.falsePrintRefines
                   rootStatement := ``TheoremChainControls.FalsePrintRefines } },
      "maxStack maxWork)) is not the gate's P_print contract at the chain's bundle"),
    ("an LLVM root under a printer premise mapped to False",
      { base with chains := editChain llvmChecked fun e =>
          { e with root := ``TheoremChainControls.falsePrintRefines
                   rootStatement := ``TheoremChainControls.FalsePrintRefines } },
      "TheoremChainControls.FalsePrintRefines: at slice 0 llvm checked it is not the gate's root contract"),
    ("a spine with a premise no stage of its route names",
      { base with chains := editChain lcbChecked fun e => { e with premises := [Concrete.Driver.printPremise] } },
      "Concrete.Slice0EndToEnd.checkedLCBSpine: premises [P_print], but the route's stages name []"),
    ("a driver theorem through a bypassing root",
      { base with chains := editChain lcbChecked fun e =>
          { e with driver := (``TheoremChainControls.bypassDriver, ``Concrete.Premises.Slice0DriverRefines) } },
      "bypassDriver: does not apply Concrete.Slice0EndToEnd.registered_refines"),
    ("the root registered as its own driver transfer (no transfer to the selected run)",
      { base with chains := editChain lcbChecked fun e =>
          { e with driver := (``Concrete.Slice0EndToEnd.registered_refines, ``Concrete.Premises.Slice0SourceToLCB) } },
      "Concrete.Premises.Slice0SourceToLCB: at slice 0 lcb checked it is not the gate's driver contract"),
    ("a vacuous driver statement (Codex's probe)",
      { base with chains := editChain lcbChecked fun e =>
          { e with driver := (``TheoremChainControls.vacuousDriver, ``TheoremChainControls.VacuousDriver) } },
      "TheoremChainControls.VacuousDriver: at slice 0 lcb checked it is not the gate's driver contract"),
    ("a driver statement restricted to one target",
      { base with chains := editChain lcbChecked fun e =>
          { e with driver := (``TheoremChainControls.restrictedDriver, ``TheoremChainControls.RestrictedDriver) } },
      "TheoremChainControls.RestrictedDriver: at slice 0 lcb checked it is not the gate's driver contract"),
    ("a planted registry field", { base with fields := base.fields.push `planted },
      "planted: unclassified registry field"),
    ("a missing route", { base with chains := base.chains.filter (·.key != lcbChecked) },
      "missing chain for slice 0 lcb checked"),
    ("a missing backend",
      { base with chains := base.chains.filter (·.key.backend != .llvm) },
      "missing chain for slice 0 llvm checked"),
    ("a duplicate key", { base with chains := base.chains ++ base.chains.take 1 },
      "duplicate chain for slice 0 lcb checked"),
    ("a selector whose instance runs another bundle than its chain's (agy's broken bundle)",
      { base with selector := ``TheoremChainControls.brokenSelect
                  selection := ``TheoremChainControls.brokenSelect_ok_iff },
      "TheoremChainControls.brokenSelect at slice 0 lcb checked does not select the chain's bundle Concrete.Slice0EndToEnd.passes"),
    ("a selection that runs a wrong LLVM printer (the two modules exchanged)",
      { base with selector := ``TheoremChainControls.swappedSelect
                  selection := ``TheoremChainControls.swappedSelect_ok_iff },
      "TheoremChainControls.swappedSelect at slice 0 llvm checked does not select the chain's bundle Concrete.Slice0EndToEnd.passes"),
    ("the declining selector paired with the production chains (Codex's probe)",
      { base with selector := ``ConcreteChecks.StageInterfaces.SecondInstanceControl.decliningSelect
                  selection := ``ConcreteChecks.StageInterfaces.SecondInstanceControl.decliningSelect_ok_iff },
      "ConcreteChecks.StageInterfaces.SecondInstanceControl.decliningSelect at slice 0 lcb checked does not select the chain's bundle Concrete.Slice0EndToEnd.passes"),
    ("an axiomatized selection domain",
      { base with selection := ``TheoremChainControls.fakeSelect_ok_iff },
      "TheoremChainControls.fakeSelect_ok_iff: depends on axiom TheoremChainControls.fakeSelect_ok_iff"),
    ("keys outside the selection domain", { base with keys := base.keys.take 3 },
      "the registered keys are not the selection domain"),
    ("the checked LLVM emitter bound to the LCB emitter's theorem (coverage swap)",
      { base with
          chains := editChain llvmChecked fun e =>
            { e with binding := rebind e `emit (bindAt ``Concrete.Backend.ValidateEmit.emit_sound_lcb) } },
      "emit of slice 0 llvm checked: Concrete.Backend.ValidateEmit.emit_sound_lcb does not apply at the key's bundle: needs"),
    ("an LLVM emitter whose printer hypothesis is not the premise's proposition at the bundle",
      { base with
          chains := editChain llvmChecked fun e =>
            { e with binding := rebind e `emit (bindAt ``Concrete.Backend.ValidateEmit.emit_sound_llvm_of_print) } },
      "is not the gate's P_print contract at the key's bundle"),
    ("a pass block certified for another bundle",
      { base with
          chains := editChain lcbChecked fun e =>
            { e with binding := rebind e `ssaPasses (bindAt
                ``ConcreteChecks.StageInterfaces.SecondInstanceControl.declining_certified) } },
      "ssaPasses of slice 0 lcb checked: ConcreteChecks.StageInterfaces.SecondInstanceControl.declining_certified does not certify the key's bundle")]
  for (what, inputs, diagnostic) in controls do
    expectFailure what diagnostic (← check inputs)
  -- The CLI's input path (R-0760): the byte roots and the CLI's selection. The mutated copies of
  -- `selectBuild` differ from it in one constant each; `secondLoadSelect` and `branchLoadSelect`
  -- add a second loading with another source read.
  mutatedSelect `TheoremChainControls.answer99Select ``BuildBytes.cliReadSource
    ``TheoremChainControls.answer99Read
  mutatedSelect `TheoremChainControls.noManifestSelect ``BuildBytes.cliReadManifest
    ``TheoremChainControls.noManifestRead
  mutatedSelect `TheoremChainControls.discardSelect ``Loaded.input ``TheoremChainControls.otherInput
  mutatedSelect `TheoremChainControls.fixedWorkSelect ``ssaWorkOf ``TheoremChainControls.fixedWork
  mutatedSelect `TheoremChainControls.noLimitSelect ``sourceLimitRefusal ``TheoremChainControls.noLimit
  mutatedSelect `TheoremChainControls.noPolicySelect ``stackPolicyRefusal ``TheoremChainControls.noPolicy
  mutatedSelect `TheoremChainControls.bypassSelect ``BuildBytes.loadVia ``TheoremChainControls.bypassLoad
  mutatedSelect `TheoremChainControls.otherArgumentSelect ``String.toUTF8
    ``TheoremChainControls.fixedArgument
  -- The production code with another function as its compiled code.
  mutatedSelect `TheoremChainControls.implementedSelect ``Loaded.input ``Loaded.input
  modifyEnv fun env => (Compiler.implementedByAttr.setParam env `TheoremChainControls.implementedSelect
    `TheoremChainControls.answer99Select).toOption.getD env
  let cliControls : List (String × Inputs × String) := [
    ("a CLI chain without its byte root",
      { base with chains := editChain lcbChecked fun e => { e with bytes := none } },
      "slice 0 lcb checked: no root over the bytes concrete build reads"),
    ("a byte root without the run's conclusion",
      { base with chains := editChain lcbChecked fun e =>
          { e with bytes := some (``TheoremChainControls.unconcludedBytesRoot,
                                  ``TheoremChainControls.unconcludedBytes) } },
      "TheoremChainControls.unconcludedBytes: at slice 0 lcb checked it is not the gate's byte root contract"),
    ("a byte root proved beside the driver transfer",
      { base with chains := editChain lcbChecked fun e =>
          { e with bytes := some (``TheoremChainControls.directBytes, ``Concrete.Premises.Slice0BytesToLCB) } },
      "TheoremChainControls.directBytes: does not apply the driver transfer Concrete.Driver.run_refines"),
    ("a CLI selection loading beside loadVia",
      { base with cli := some (`TheoremChainControls.bypassSelect, ``BuildBytes.loadCli_reads) },
      "TheoremChainControls.bypassSelect: its code is not the gate's TheoremChainContracts.cliSelect: it uses [TheoremChainControls.bypassLoad] where the restatement uses [Concrete.Driver.BuildBytes.loadVia]"),
    ("a CLI selection loading other bytes than its argument's",
      { base with cli := some (`TheoremChainControls.otherArgumentSelect, ``BuildBytes.loadCli_reads) },
      "TheoremChainControls.otherArgumentSelect: its code is not the gate's TheoremChainContracts.cliSelect: it uses [TheoremChainControls.fixedArgument] where the restatement uses [String.toUTF8]"),
    ("a CLI selection whose source read returns a fixed program (Codex's return 99)",
      { base with cli := some (`TheoremChainControls.answer99Select, ``BuildBytes.loadCli_reads) },
      "TheoremChainControls.answer99Select: its code is not the gate's TheoremChainContracts.cliSelect: it uses [TheoremChainControls.answer99Read] where the restatement uses [TheoremChainContracts.cliReadSource]"),
    ("a CLI selection whose manifest read reports no manifest",
      { base with cli := some (`TheoremChainControls.noManifestSelect, ``BuildBytes.loadCli_reads) },
      "TheoremChainControls.noManifestSelect: its code is not the gate's TheoremChainContracts.cliSelect: it uses [TheoremChainControls.noManifestRead] where the restatement uses [TheoremChainContracts.cliReadManifest]"),
    ("a CLI selection that compiles another input than the one it loaded",
      { base with cli := some (`TheoremChainControls.discardSelect, ``BuildBytes.loadCli_reads) },
      "TheoremChainControls.discardSelect: its code is not the gate's TheoremChainContracts.cliSelect: it uses [TheoremChainControls.otherInput] where the restatement uses [Concrete.Driver.Loaded.input]"),
    ("a CLI selection whose SSA work limit ignores the manifest (Codex's probe)",
      { base with cli := some (`TheoremChainControls.fixedWorkSelect, ``BuildBytes.loadCli_reads) },
      "TheoremChainControls.fixedWorkSelect: its code is not the gate's TheoremChainContracts.cliSelect: it uses [TheoremChainControls.fixedWork] where the restatement uses [Concrete.Driver.ssaWorkOf]"),
    ("a CLI selection without the source limits",
      { base with cli := some (`TheoremChainControls.noLimitSelect, ``BuildBytes.loadCli_reads) },
      "TheoremChainControls.noLimitSelect: its code is not the gate's TheoremChainContracts.cliSelect: it uses [TheoremChainControls.noLimit] where the restatement uses [Concrete.Driver.sourceLimitRefusal]"),
    ("a CLI selection without the interim stack policy",
      { base with cli := some (`TheoremChainControls.noPolicySelect, ``BuildBytes.loadCli_reads) },
      "TheoremChainControls.noPolicySelect: its code is not the gate's TheoremChainContracts.cliSelect: it uses [TheoremChainControls.noPolicy] where the restatement uses [Concrete.Driver.stackPolicyRefusal]"),
    ("a CLI selection that loads twice and compiles the second loading (agy's probe)",
      { base with cli := some (``TheoremChainControls.secondLoadSelect, ``BuildBytes.loadCli_reads) },
      "TheoremChainControls.secondLoadSelect: its code is not the gate's TheoremChainContracts.cliSelect: it uses [TheoremChainControls.answer99Read] where the restatement uses []"),
    ("a CLI selection whose LLVM request loads with another source read (agy's branched probe)",
      { base with cli := some (``TheoremChainControls.branchLoadSelect, ``BuildBytes.loadCli_reads) },
      "TheoremChainControls.branchLoadSelect: its code is not the gate's TheoremChainContracts.cliSelect: it uses [TheoremChainControls.answer99Read] where the restatement uses []"),
    ("a CLI selection whose compiled code is another function",
      { base with cli := some (`TheoremChainControls.implementedSelect, ``BuildBytes.loadCli_reads) },
      "TheoremChainControls.implementedSelect: its compiled code is TheoremChainControls.answer99Select (@[implemented_by]), not its definition"),
    ("a CLI selection of another type",
      { base with cli := some (``TheoremChainControls.vacuousTools, ``BuildBytes.loadCli_reads) },
      "TheoremChainControls.vacuousTools: its type is not the gate's TheoremChainContracts.cliSelect"),
    ("the reads theorem for any IO reads, not the CLI's",
      { base with cli := some (``selectBuild, ``BuildBytes.loadVia_reads) },
      "Concrete.Driver.BuildBytes.loadVia_reads: it is not the gate's cliReads")]
  for (what, inputs, diagnostic) in cliControls do
    expectFailure what diagnostic (← checkCli inputs >>= fun r => match r with
      | .error e => pure (.error e)
      | .ok () => do
        for entry in inputs.chains do
          if let .error e ← checkBytes inputs entry then return .error e
        return .ok ())
  -- Coverage against the report's projection: an orphan theorem and an unregistered contract.
  let registerAt := fun (field n : Name) => Concrete.Premises.stageCoverage.map fun c =>
    if c.field == field then { c with theoremNames := c.theoremNames ++ [n] } else c
  expectFailure "an orphan registered stage theorem"
    "Concrete.Frontend.Validate.lexer_validated: registered for lexer but absent from every applicable chain"
    (← checkCoverage chains (registerAt `lexer ``Concrete.Frontend.Validate.lexer_validated))
  expectFailure "an unregistered pass-block contract"
    "ssaPasses of slice 0 lcb checked: Concrete.Premises.registeredSsaPasses_sound is not registered for the field"
    (← checkCoverage chains (Concrete.Premises.stageCoverage.map fun c =>
      if c.field == `ssaPasses then { c with theoremNames := [] } else c))
  -- The composer: a composer whose native continuation is weakened fails its contract.
  expectFailure "a composer without its gaps and image conclusion"
    "TheoremChainControls.weakCompose: at lcb it is not the gate's composer contract"
    (← checkComposer ``TheoremChainControls.weakCompose)
  -- The continuation inventory: a gap on either backend fails against the gate's own (empty)
  -- inventory.
  let gaps := ``Concrete.Chain.Gaps
  let control : Gap .llvm := ⟨.source, .modules, "ISS-XXXX", ``TheoremChainControls.sourceGap⟩
  expectFailure "a gap on LLVM, whose continuation admits none (ISS-0156's former source gap)"
    "llvm continuation: unregistered gap ISS-0156"
    (← checkContinuation .llvm [{ control with issue := "ISS-0156" }] gaps)
  expectFailure "a gap on LCB, whose continuation admits none (ISS-0159's former LCB image gap)"
    "lcb continuation: unregistered gap ISS-0159"
    (← checkContinuation .lcb [⟨.output, .image, "ISS-0159", ``Concrete.Premises.LCBOutputImage⟩] gaps)
  expectFailure "composer gaps the inventory does not list"
    "llvm continuation: TheoremChainControls.SourceGaps is not the conjunction of its gaps"
    (← checkContinuation .llvm [] ``TheoremChainControls.SourceGaps)
  -- Under an inventory that admits the fixture gap, that gap passes and each mutation of it fails.
  let allowed : List (AllowedGap .llvm) :=
    [⟨"ISS-XXXX", .source, .modules, ``TheoremChainContracts.controlGap⟩]
  let checkControl := fun (links : List (Gap .llvm)) (gaps : Name) =>
    checkContinuation .llvm links gaps allowed
  let sourceGaps := ``TheoremChainControls.SourceGaps
  if let .error message ← checkControl [control] sourceGaps then
    throwError "theorem chain baseline: the fixture gap fails its own inventory: {message}"
  expectFailure "an emptied continuation (Codex's gaps := [])"
    "llvm continuation: missing gap ISS-XXXX (source -> modules)" (← checkControl [] sourceGaps)
  expectFailure "a gap statement replaced by True (Codex's True gap with a True contract)"
    "llvm continuation: widened gap ISS-XXXX: TheoremChainControls.trueSourceGap is not its pinned contract"
    (← checkControl [{ control with statement := ``TheoremChainControls.trueSourceGap }] sourceGaps)
  expectFailure "the composer's LLVM gaps replaced by True"
    "llvm continuation: Concrete.Chain.Gaps is not the conjunction of its gaps"
    (← checkControl [control] gaps)
  expectFailure "a gap statement that is no proposition about the run"
    "llvm continuation: gap ISS-XXXX: Concrete.Premises.Slice0LCBImage is not a proposition about a run of a bundle"
    (← checkControl [{ control with statement := ``Concrete.Premises.Slice0LCBImage }] sourceGaps)
  expectFailure "a weakened gap body (the source composition without the module behaviors)"
    "llvm continuation: widened gap ISS-XXXX: TheoremChainControls.weakenedSourceGap is not its pinned contract"
    (← checkControl [{ control with statement := ``TheoremChainControls.weakenedSourceGap }] sourceGaps)
  expectFailure "a gap bound to the production bundle instead of its run's"
    "llvm continuation: widened gap ISS-XXXX: TheoremChainControls.productionBoundGap is not its pinned contract"
    (← checkControl [{ control with statement := ``TheoremChainControls.productionBoundGap }] sourceGaps)
  expectFailure "a gap at other endpoints"
    "llvm continuation: gap ISS-XXXX at other endpoints (output -> modules)"
    (← checkControl [{ control with source := .output }] sourceGaps)
  expectFailure "a duplicated gap"
    "llvm continuation: missing gap ISS-XXXX (source -> modules)"
    (← checkControl [control, control] sourceGaps)
  -- The proved links: the report inventory is the gate's, and each link's theorems are used by
  -- the composer's proof.
  if let .error e ← checkProvedLinks .llvm (provedLinks .llvm) ``Concrete.Chain.compose then
    throwError "theorem chain baseline: the LLVM proved links fail: {e}"
  expectFailure "a dropped proved link (the module pair to the link inputs)"
    "llvm continuation: its proved links are not the gate's inventory"
    (← checkProvedLinks .llvm ((provedLinks .llvm).filter (·.target != .linkInputs)) ``Concrete.Chain.compose)
  expectFailure "a dropped module endpoint (the LLVM run conclusion left out of the report)"
    "llvm continuation: its proved links are not the gate's inventory"
    (← checkProvedLinks .llvm ((provedLinks .llvm).filter (·.target != .modules)) ``Concrete.Chain.compose)
  expectFailure "a proved link at other endpoints"
    "llvm continuation: its proved links are not the gate's inventory"
    (← checkProvedLinks .llvm ((provedLinks .llvm).map fun l =>
      if l.target == .linkInputs then { l with source := .output } else l) ``Concrete.Chain.compose)
  if let .error e ← checkProvedLinks .lcb (provedLinks .lcb) ``Concrete.Chain.compose then
    throwError "theorem chain baseline: the LCB proved links fail: {e}"
  expectFailure "a dropped proved link (the LCB output to the link inputs)"
    "lcb continuation: its proved links are not the gate's inventory"
    (← checkProvedLinks .lcb ((provedLinks .lcb).filter (·.target != .linkInputs)) ``Concrete.Chain.compose)
  expectFailure "proved links the composition does not use (a composer that is only the checked run conclusion)"
    "lcb continuation: Concrete.Chain.route_refines_lcb does not use Concrete.Chain.lcb_output_linkInputs (output -> link inputs)"
    (← checkProvedLinks .lcb (provedLinks .lcb) ``Concrete.Chain.route_refines_lcb)
  -- The traced links (7d.2): the inventory is the gate's, each statement is its contract by body,
  -- and the traced image applies the composer to the traced handoff.
  for b in [BackendKind.lcb, .llvm] do
    if let .error e ← checkTraced b (Concrete.Native.tracedLinks b) ``Concrete.Chain.compose then
      throwError "theorem chain baseline: the traced links fail: {e}"
  expectFailure "a dropped traced link (the LLVM traced image)"
    "llvm traced links: not the gate's inventory"
    (← checkTraced .llvm ((Concrete.Native.tracedLinks .llvm).take 1) ``Concrete.Chain.compose)
  expectFailure "a traced image that does not apply the composer"
    "lcb traced links: Concrete.Native.lcb_tracedImage does not apply Concrete.Chain.route_refines_lcb"
    (← checkTraced .lcb (Concrete.Native.tracedLinks .lcb) ``Concrete.Chain.route_refines_lcb)
  expectFailure "a traced handoff whose attestation admits runs the trace does not record"
    "llvm traced links: TheoremChainControls.weakLLVMHandoff is not the gate's contract"
    (← checkTraced .llvm [``TheoremChainControls.weakLLVMHandoff, ``Concrete.Native.llvm_tracedImage]
      ``Concrete.Chain.compose
      [(``TheoremChainControls.weakLLVMHandoff, ``TheoremChainContracts.llvmTracedHandoff),
       (``Concrete.Native.llvm_tracedImage, ``TheoremChainContracts.llvmTracedImage)])
  -- The shared native boundary is pinned against the gate's own restatement
  -- (`ConcreteChecks.NativeBoundary`): field-for-field copies of `ImagePremises` and
  -- `LaunchReady` pass, and Codex's impossible field, a premise replaced by `False`, a copy in
  -- another sort, a universe-polymorphic copy and a suppressed launch admission fail.
  for (live, spec, shape) in [
      (``TheoremChainControls.CopiedImagePremises, ``ConcreteChecks.NativeBoundary.ImagePremisesSpec,
        ConcreteChecks.NativeBoundary.Shape.structure),
      (``TheoremChainControls.CopiedLaunchReady, ``ConcreteChecks.NativeBoundary.launchReadySpec, .definition)] do
    if let .error e ← ConcreteChecks.NativeBoundary.checkPin live spec shape then
      throwError "theorem chain baseline: a copy of the native boundary fails its pin: {e}"
  expectFailure "an impossible field in ImagePremises (Codex's probe)"
    "TheoremChainControls.ImpossibleImagePremises: its fields are"
    (← ConcreteChecks.NativeBoundary.checkPin ``TheoremChainControls.ImpossibleImagePremises
      ``ConcreteChecks.NativeBoundary.ImagePremisesSpec .structure)
  expectFailure "an image premise replaced by False"
    "TheoremChainControls.FalseLivenessImagePremises: field liveness is False"
    (← ConcreteChecks.NativeBoundary.checkPin ``TheoremChainControls.FalseLivenessImagePremises
      ``ConcreteChecks.NativeBoundary.ImagePremisesSpec .structure)
  expectFailure "image premises restated in Type instead of Prop (agy's note)"
    "TheoremChainControls.TypeImagePremises: its type"
    (← ConcreteChecks.NativeBoundary.checkPin ``TheoremChainControls.TypeImagePremises
      ``ConcreteChecks.NativeBoundary.ImagePremisesSpec .structure)
  expectFailure "a universe-polymorphic tool invocation (agy's note)"
    "TheoremChainControls.PolyToolInvocation: universe-polymorphic"
    (← ConcreteChecks.NativeBoundary.checkPin ``TheoremChainControls.PolyToolInvocation
      ``ConcreteChecks.NativeBoundary.ToolInvocationSpec .structure)
  expectFailure "a suppressed launch admission"
    "TheoremChainControls.SuppressedLaunchReady: its body is not the boundary's restatement"
    (← ConcreteChecks.NativeBoundary.checkPin ``TheoremChainControls.SuppressedLaunchReady
      ``ConcreteChecks.NativeBoundary.launchReadySpec .definition)
  -- The native antecedent is inhabited for the registered run of the answer source; a witness
  -- that drops the run conditions is not the gate's antecedent.
  expectFailure "a non-vacuity witness without the run conditions"
    "TheoremChainControls.launchlessAntecedent: it is not the gate's LCB native antecedent"
    (← checkNonvacuity ``TheoremChainControls.launchlessAntecedent
      ``ConcreteChecks.StageInterfaces.NativeNonvacuity.answerRun)
  -- The evidence over registered runs. The witness with the printer contract of every BIR at the
  -- reference interpretation passes under another name; with that contract at the run's BIR only,
  -- with an interpretation chosen after the run, or with both, it is refused, as is each theorem
  -- with one of its clauses dropped or offered for another contract.
  let exitRun := [``ConcreteChecks.StageInterfaces.LLVMNonvacuity.answerRun]
  if let .error message ← checkRunEvidence .llvm ``TheoremChainControls.fullWitness exitRun
      ``TheoremChainContracts.llvmExit then
    throwError "theorem chain baseline: the exit witness under another name fails: {message}"
  for (label, evidence) in
      [("a printer contract at the run's BIR only", ``TheoremChainControls.oneProgramWitness),
       ("an LLVM interpretation chosen after the run", ``TheoremChainControls.chosenInterpretationWitness),
       ("a chosen interpretation and one BIR's printer contract", ``TheoremChainControls.chosenOneProgramWitness),
       ("an LLVM witness without a ready launch", ``TheoremChainControls.launchlessWitness)] do
    expectFailure label s!"{evidence}: it is not the gate's TheoremChainContracts.llvmExit"
      (← checkRunEvidence .llvm evidence exitRun ``TheoremChainContracts.llvmExit)
  expectFailure "the exit witness offered as the trap witness"
    "answer_witness: it is not the gate's TheoremChainContracts.llvmTrap"
    (← checkRunEvidence .llvm ``ConcreteChecks.StageInterfaces.LLVMNonvacuity.answer_witness
      [``ConcreteChecks.StageInterfaces.LLVMNonvacuity.trapRun] ``TheoremChainContracts.llvmTrap)
  expectFailure "a wrong printer that may differ at other BIRs"
    "TheoremChainControls.looseWrongPrinter: it is not the gate's TheoremChainContracts.llvmWrongPrinter"
    (← checkRunEvidence .llvm ``TheoremChainControls.looseWrongPrinter
      (exitRun ++ [``ConcreteChecks.StageInterfaces.LLVMNonvacuity.trapRun]) ``TheoremChainContracts.llvmWrongPrinter)
  expectFailure "a suppressed launch without its conclusion"
    "TheoremChainControls.unsuppressedLaunch: it is not the gate's TheoremChainContracts.llvmSuppressed"
    (← checkRunEvidence .llvm ``TheoremChainControls.unsuppressedLaunch exitRun
      ``TheoremChainContracts.llvmSuppressed)
  expectFailure "an LCB trap witness without an image"
    "TheoremChainControls.imagelessTrap: it is not the gate's TheoremChainContracts.lcbTrap"
    (← checkRunEvidence .lcb ``TheoremChainControls.imagelessTrap
      [``ConcreteChecks.StageInterfaces.NativeNonvacuity.trapRun] ``TheoremChainContracts.lcbTrap)
  -- The run the continuation is stated over must bind the bundle's run. A field-for-field copy of
  -- the registered run passes through its own constructor; the copy with only `ran` loosened fails.
  if let .error message ← checkNativeRun ``TheoremChainControls.ExactCopyRun then
    throwError "theorem chain baseline: a field-for-field copy of the run fails: {message}"
  expectFailure "a continuation run that does not bind the bundle's run"
    "TheoremChainControls.LooseRun: at lcb its run is not the successful run"
    (← checkNativeRun ``TheoremChainControls.LooseRun)
  -- The native builds the gap contracts quantify over: a copy passes, an extra impossible field
  -- and a restricted field type fail.
  let lcbBuild := (expectedBuilds.find? (·.1 == ``Concrete.Premises.RegistryLCBBuild)).get!.2
  let llvmBuild := (expectedBuilds.find? (·.1 == ``Concrete.Premises.RegistryLLVMBuild)).get!.2
  if let .error message ← checkStructure ``TheoremChainControls.CopiedLCBBuild lcbBuild then
    throwError "theorem chain baseline: a field-for-field copy of the LCB build fails: {message}"
  expectFailure "an LCB build with an impossible extra field"
    "TheoremChainControls.ImpossibleLCBBuild: its fields are"
    (← checkStructure ``TheoremChainControls.ImpossibleLCBBuild lcbBuild)
  expectFailure "an LLVM build whose image is not bytes"
    "TheoremChainControls.RestrictedLLVMBuild: field image is of type Nat, not ByteArray"
    (← checkStructure ``TheoremChainControls.RestrictedLLVMBuild llvmBuild)
  -- The audited bundles: production unfolds to the driver's bundle; an `if`-defined bundle adds
  -- no head constant.
  unless (← bundles chains).contains ``Concrete.Driver.production do
    throwError "theorem chain baseline: the production bundle does not unfold to the driver's"
  let iteChains := editChain lcbChecked fun e => { e with passes := ``TheoremChainControls.iteBundle }
  if (← bundles iteChains).any ([``ite, ``dite].contains ·) then
    throwError "theorem chain accepted the head of an if-defined bundle as a bundle"
  IO.println "ok   control: the audited bundles exclude the head of an if-defined bundle"
  -- The production semantic-binder audit rejects a caller-selected decoder in a statement over
  -- the registered bundle.
  expectFailure "an open semantic binder in a production statement" "open semantic binder decode"
    (← checkBinders (← bundles base.chains) [``TheoremChainControls.PlantedBinderStatement])
  -- The binder audit itself rejects the caller-selected decoder in the LLVM root and statement
  -- (the full gate refuses that statement earlier, at the root contract).
  expectFailure "a caller-selected decoder in an LLVM root (binder audit)"
    "TheoremChainControls.openDecoderRefines: open semantic binder decode"
    (← checkBinders (← bundles base.chains)
      [``TheoremChainControls.openDecoderRefines, ``TheoremChainControls.OpenDecoderLLVMRefines])
  -- The LLVM conclusion may speak of the opaque interpretation alone: a caller-selected
  -- interpretation, one that hides a decoder, and the opaque predicate outside the conclusion fail.
  for (what, control, diagnostic) in [
      ("a caller-selected LLVM interpretation", ``TheoremChainControls.OpenInterpretation,
        "open semantic binder interpreted"),
      ("an LLVM interpretation that hides a decoder", ``TheoremChainControls.DecoderInterpretation,
        "open semantic binder decode"),
      ("the opaque interpretation outside the LLVM conclusion", ``TheoremChainControls.LooseInterpretation,
        "open semantic binder")] do
    expectFailure what s!"{control}: {diagnostic}" (← checkBinders (← bundles base.chains) [control])
  -- A successful-run equation admits only a sealed refusal type as its error type.
  for control in [``TheoremChainControls.DecoderErrorRun, ``TheoremChainControls.SubtypeErrorRun] do
    expectFailure s!"a run equation whose error type is no refusal ({control})"
      s!"{control}: open semantic binder eqType" (← checkBinders (← bundles base.chains) [control])
  IO.println "ok   theorem chain: every registered route and backend derives its theorem by the chain composer from its ordered witness"

/-! Reuse: a second registration (a declining SSA pass at the LCB checked key, with its own
selection, chain, root and statement) passes the same checker unedited; its chains with the
production selection domain theorem are refused at the selection domain. -/

set_option maxHeartbeats 2000000 in
open TheoremChain in
#eval show CommandElabM Unit from liftTermElabM do
  let chains := ConcreteChecks.StageInterfaces.SecondInstanceControl.decliningChains
  let second : Inputs :=
    { fields := getStructureFields (← getEnv) ``Registry, chains, keys := registeredKeys
      selector := ``ConcreteChecks.StageInterfaces.SecondInstanceControl.decliningSelect
      selection := ``ConcreteChecks.StageInterfaces.SecondInstanceControl.decliningSelect_ok_iff
      cli := none }
  if let .error message ← check second then throwError s!"second registration: {message}"
  IO.println "ok   theorem chain: a second registration (declining SSA pass at lcb checked) passes the same checker"
  let expected :=
    s!"{``select_ok_iff}: not a selection domain of {``ConcreteChecks.StageInterfaces.SecondInstanceControl.decliningSelect}"
  match ← check { second with selection := ``select_ok_iff } with
  | .ok () => throwError "control: the theorem chain accepted another registration's selection domain"
  | .error message =>
    unless message == expected do
      throwError s!"control: another registration's selection domain failed elsewhere: {message}"
  IO.println "ok   control: the theorem chain rejects another registration's selection domain"

/-! ## Ill-typed candidates

A reordered pair and a weakened contract do not elaborate as witnesses of the lowering suffix; a
registration cannot supply a composition, a continuation, a gap inventory or a premise catalog,
since neither `ChainEntry` nor `Inputs` has such a field. Each is checked next to a baseline that
elaborates, and must fail with its own diagnostic. -/

#eval show CommandElabM Unit from liftTermElabM do
  let baseline ← elabWitness `(term|
    (show SlotChainProof (Concrete.Slice0EndToEnd.passes
        (Concrete.Slice0EndToEnd.LCBProfile .x86_64Linux 1 1 1)) (loweringTo emitSlots) from
      .cons (slot := .mirPasses) (Concrete.Slice0EndToEnd.passes_certified _ .mir) <|
      .cons (slot := .lowerMemory) (Concrete.Memory.Validate.lowerMemory_sound _ rfl) <|
      .cons (slot := .memoryPasses) (Concrete.Slice0EndToEnd.passes_certified _ .memory) <|
      .cons (slot := .buildSSA) (Concrete.Memory.ReferenceSSA.buildSSA_sound _ rfl) <|
      .cons (slot := .ssaPasses) (Concrete.Slice0EndToEnd.passes_certified _ .ssa) <|
      .cons (slot := .buildBIR) (Concrete.BIR.Build.build_registered_sound _ rfl) <|
      .cons (slot := .birPasses) (Concrete.Slice0EndToEnd.passes_certified _ .bir) <|
      .cons (slot := .emit) Concrete.Slice0EndToEnd.lcbEmit .nil))
  if let some message := baseline then
    throwError "theorem chain baseline witness does not elaborate: {message}"
  -- Exchange `buildSSA` and `ssaPasses`: the first ordering failure is the SSA pass block at the
  -- Memory point.
  let reordered ← elabWitness `(term|
    (show SlotChainProof (Concrete.Slice0EndToEnd.passes
        (Concrete.Slice0EndToEnd.LCBProfile .x86_64Linux 1 1 1)) (loweringTo emitSlots) from
      .cons (slot := .mirPasses) (Concrete.Slice0EndToEnd.passes_certified _ .mir) <|
      .cons (slot := .lowerMemory) (Concrete.Memory.Validate.lowerMemory_sound _ rfl) <|
      .cons (slot := .memoryPasses) (Concrete.Slice0EndToEnd.passes_certified _ .memory) <|
      .cons (slot := .ssaPasses) (Concrete.Slice0EndToEnd.passes_certified _ .ssa) <|
      .cons (slot := .buildSSA) (Concrete.Memory.ReferenceSSA.buildSSA_sound _ rfl) <|
      .cons (slot := .buildBIR) (Concrete.BIR.Build.build_registered_sound _ rfl) <|
      .cons (slot := .birPasses) (Concrete.Slice0EndToEnd.passes_certified _ .bir) <|
      .cons (slot := .emit) Concrete.Slice0EndToEnd.lcbEmit .nil))
  match reordered with
  | none => throwError "theorem chain accepted a reordered stage"
  | some message =>
    unless ["RegistrySlot.ssaPasses", "Point.ssa", "Point.memory"].all fun d => (message.splitOn d).length > 1 do
      throwError "theorem chain control a reordered stage: expected the ssaPasses ordering failure at the Memory point, got {message}"
  IO.println "ok   control: the theorem chain rejects a reordered stage at its ordering"
  -- The weakened SSA evidence keeps the successful run and formation (the output invariant)
  -- and omits behavioral success.
  let weakened ← elabWitness `(term|
    (show SlotChainProof (Concrete.Slice0EndToEnd.passes
        (Concrete.Slice0EndToEnd.LCBProfile .x86_64Linux 1 1 1)) (loweringTo emitSlots) from
      .cons (slot := .mirPasses) (Concrete.Slice0EndToEnd.passes_certified _ .mir) <|
      .cons (slot := .lowerMemory) (Concrete.Memory.Validate.lowerMemory_sound _ rfl) <|
      .cons (slot := .memoryPasses) (Concrete.Slice0EndToEnd.passes_certified _ .memory) <|
      .cons (slot := .buildSSA)
        (show ∀ memory ssa, (registry (Concrete.Slice0EndToEnd.passes
            (Concrete.Slice0EndToEnd.LCBProfile .x86_64Linux 1 1 1))).buildSSA.inputInvariant memory →
          Concrete.Contracts.Graph (registry (Concrete.Slice0EndToEnd.passes
            (Concrete.Slice0EndToEnd.LCBProfile .x86_64Linux 1 1 1))).buildSSA.run memory ssa →
          (registry (Concrete.Slice0EndToEnd.passes
            (Concrete.Slice0EndToEnd.LCBProfile .x86_64Linux 1 1 1))).buildSSA.outputInvariant ssa from
          fun memory ssa ready ran =>
            ((Concrete.Memory.ReferenceSSA.buildSSA_sound _ rfl).1.1 memory ssa ready ran).1) <|
      .cons (slot := .ssaPasses) (Concrete.Slice0EndToEnd.passes_certified _ .ssa) <|
      .cons (slot := .buildBIR) (Concrete.BIR.Build.build_registered_sound _ rfl) <|
      .cons (slot := .birPasses) (Concrete.Slice0EndToEnd.passes_certified _ .bir) <|
      .cons (slot := .emit) Concrete.Slice0EndToEnd.lcbEmit .nil))
  match weakened with
  | none => throwError "theorem chain accepted a weakened contract"
  | some message =>
    unless ["RegistrySlot.Contract", "RegistrySlot.buildSSA"].all fun d => (message.splitOn d).length > 1 do
      throwError "theorem chain control a weakened contract: expected the buildSSA contract mismatch, got {message}"
  IO.println "ok   control: the theorem chain rejects a weakened contract at the buildSSA contract"
  -- The emitter's LLVM contract is the registered printer's: at a bundle whose emitter exchanges the
  -- two modules, its wiring to `ValidateEmit.emit` does not hold, so the bundle has no witness.
  let printed := fun (bundle : TSyntax `term) => `(term|
    (show Concrete.Premises.P_registered_print ($bundle (Concrete.Slice0EndToEnd.LLVMProfile .x86_64Linux 1 1 1)) →
        Stage.Sound ($bundle (Concrete.Slice0EndToEnd.LLVMProfile .x86_64Linux 1 1 1)) .emit from
      fun print => Concrete.Premises.emit_sound_of_registered_print _ rfl print))
  if let some message ← elabWitness (printed (← `(term| Concrete.Slice0EndToEnd.passes))) then
    throwError "theorem chain baseline: the registered LLVM emitter's contract does not elaborate: {message}"
  match ← elabWitness (printed (← `(term| TheoremChainControls.swappedPrinter))) with
  | none => throwError "theorem chain accepted a wrong LLVM printer's emitter contract"
  | some message =>
    unless ["emit", "ValidateEmit.emit"].all fun d => (message.splitOn d).length > 1 do
      throwError "theorem chain control a wrong LLVM printer: expected its wiring mismatch, got {message}"
  IO.println "ok   control: the emitter's LLVM contract does not hold of a wrong printer (the two modules exchanged)"
  -- Continuation endpoints are typed by the backend's artifacts: the module pair is an LLVM
  -- endpoint, so an LCB gap cannot name it.
  let llvmLink ← elabWitness `(term|
    (⟨.source, .modules, "ISS-XXXX", ``TheoremChainControls.sourceGap⟩ : Concrete.Chain.Gap .llvm))
  if let some message := llvmLink then
    throwError "theorem chain baseline: an LLVM gap to the module pair does not elaborate: {message}"
  match ← elabWitness `(term|
      (⟨.source, .modules, "ISS-XXXX", ``TheoremChainControls.sourceGap⟩ : Concrete.Chain.Gap .lcb)) with
  | none => throwError "theorem chain accepted an LCB gap to the module pair"
  | some message =>
    unless (message.splitOn "NativePoint.modules").length > 1 do
      throwError "theorem chain control an LCB gap to the module pair: got {message}"
  IO.println "ok   control: an LCB continuation gap cannot name the LLVM module pair"
  -- Each remaining obligation is a dependency of the image conclusion: the composer's own image
  -- proof, with the obligation it consumes replaced and nothing else changed, does not
  -- elaborate. Neither backend has a gap: the remaining obligations are the run conclusion, without
  -- which the image is related to no source program (no lexed stream, parsed tree or program is
  -- available), and the named premises at the output, of which dropping the LLVM module semantics
  -- (`P_llvm_module_semantics`) leaves the native modules unrelated to the interpretation the run
  -- conclusion is about, and dropping the selected LCB body premise (`P_lcb_native` or
  -- `P_lcb_compatibility`) removes the output's refinement by the body assembly.
  let llvmImageProof := fun (rootTy premisesTy : TSyntax `term) => `(term|
    (show ∀ {bundle : Concrete.Premises.Bundle} {route : Route} {profile : Concrete.ImageTheorem.Profile}
        (run : Concrete.Premises.NativeRun .llvm bundle route profile),
        $rootTy →
        ∀ {Env : Type} {platform : Concrete.ImageTheorem.TargetReference Env profile.target}
          (n : Concrete.ImageTheorem.NativeModels Env profile platform)
          (build : Concrete.Premises.RegistryLLVMBuild), $premisesTy →
          Concrete.Chain.SourceImage n (bundle (Concrete.Premises.nativeProfile .llvm profile)) run.input
            build.image from
      fun run root Env platform n build premises => by
        obtain ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded, refines⟩ := root
        exact ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded,
          Concrete.Chain.llvm_sourceImage refines premises⟩))
  let lcbImageProof := fun (rootTy premisesTy : TSyntax `term) => `(term|
    (show ∀ {bundle : Concrete.Premises.Bundle} {route : Route} {profile : Concrete.ImageTheorem.Profile}
        (run : Concrete.Premises.NativeRun .lcb bundle route profile),
        $rootTy →
        ∀ {Env : Type} {platform : Concrete.ImageTheorem.TargetReference Env profile.target}
          (n : Concrete.ImageTheorem.NativeModels Env profile platform)
          (tools : Concrete.ImageTheorem.NativeTools) (resolve : Concrete.ImageTheorem.ToolResolver)
          (build : Concrete.Premises.RegistryLCBBuild),
          Concrete.Premises.RegistryLCBHandoffs profile tools resolve run.lcb build → $premisesTy →
          Concrete.Chain.SourceImage n (bundle (Concrete.Premises.nativeProfile .lcb profile)) run.input
            build.image from
      fun run root Env platform n tools resolve build handoffs premises => by
        obtain ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded, refines⟩ := root
        obtain ⟨launch, maximal, progress⟩ :=
          Concrete.Chain.lcb_outputImage run n tools resolve build handoffs premises
        exact ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded,
          Concrete.Chain.lcb_sourceImage refines launch maximal progress⟩))
  let llvmRoot ← `(term|
    Concrete.Chain.SourceToLLVM (bundle (Concrete.Premises.nativeProfile .llvm profile)) run.input run.output)
  let llvmPremises ← `(term| Concrete.Premises.RegistryLLVMPremises n run.llvm build)
  -- The named LLVM premises without the module semantics, the others exactly as
  -- `RegistryLLVMPremises` states them.
  let llvmWithoutSemantics ← `(term|
    Concrete.Premises.RegistryLLVMWellFormed n run.llvm ∧
    (Concrete.Premises.RegistryLLVMWellFormed n run.llvm →
      Concrete.Contracts.Refines n.llvmModule n.objectOperands
        (run.llvm.bytesAt .component, run.llvm.bytesAt .launcher)
        [build.componentObject, build.launcherObject]) ∧
    Concrete.Contracts.Refines n.objectOperands n.objects [build.componentObject, build.launcherObject]
      build.linkInputs ∧
    Concrete.ImageTheorem.ImagePremises n build.linkInputs build.image)
  let lcbRoot ← `(term|
    Concrete.Chain.SourceToLCB (bundle (Concrete.Premises.nativeProfile .lcb profile)) run.input run.output)
  let lcbPremises ← `(term| Concrete.Premises.RegistryLCBPremises n run.input.project run.lcb build)
  -- The named LCB premises without the selected body premise: the runtime lowering, assembler and
  -- link-input refinements and the image premises, exactly as `RegistryLCBPremises` states them.
  let lcbWithoutBody ← `(term|
    Concrete.Contracts.Refines n.lcbBodyAssembly n.lcbAssembly
      (build.bodyAssembly, run.lcb.runtimeInput) (build.bodyAssembly, build.runtimeAssembly) ∧
    Concrete.Contracts.Refines n.lcbAssembly n.objectOperands
      (build.bodyAssembly, build.runtimeAssembly) [build.bodyObject, build.runtimeObject] ∧
    Concrete.Contracts.Refines n.objectOperands n.objects [build.bodyObject, build.runtimeObject]
      build.linkInputs ∧
    Concrete.ImageTheorem.ImagePremises n build.linkInputs build.image)
  for (what, baseline, dropped, diagnostics) in [
      ("the LLVM run conclusion (source to modules)", llvmImageProof llvmRoot llvmPremises,
        llvmImageProof (← `(term| True)) llvmPremises, ["Unknown identifier", "stream"]),
      ("the LLVM module semantics (P_llvm_module_semantics)", llvmImageProof llvmRoot llvmPremises,
        llvmImageProof llvmRoot llvmWithoutSemantics, ["RegistryLLVMPremisesUnder"]),
      ("the LCB run conclusion (source to output)", lcbImageProof lcbRoot lcbPremises,
        lcbImageProof (← `(term| True)) lcbPremises, ["Unknown identifier", "stream"]),
      ("the LCB body premise (P_lcb_native or P_lcb_compatibility)", lcbImageProof lcbRoot lcbPremises,
        lcbImageProof lcbRoot lcbWithoutBody, ["RegistryLCBPremises"])] do
    if let some message ← elabWitness baseline then
      throwError "theorem chain baseline: the image proof from {what} does not elaborate: {message}"
    match ← elabWitness dropped with
    | none => throwError "theorem chain accepted the image conclusion with {what} dropped"
    | some message =>
      unless diagnostics.all fun d => (message.splitOn d).length > 1 do
        throwError "theorem chain control {what} dropped: expected {diagnostics}, got {message}"
    IO.println s!"ok   control: the image conclusion does not follow with {what} dropped"
  -- A registration supplies only its selector, keys and proofs: the baseline registration
  -- elaborates, and a composition, a continuation, a gap inventory, a premise-link inventory or
  -- a premise catalog is no field of it.
  let entry ← elabWitness `(term|
    ({ Concrete.Driver.slice0Chain ⟨slice0, .lcb, .checked⟩ with
        root := ``Concrete.Slice0EndToEnd.registered_refines } : Concrete.Driver.ChainEntry))
  if let some message := entry then
    throwError "theorem chain baseline: a chain entry does not elaborate: {message}"
  let inputs ← elabWitness `(term|
    ({ fields := #[], chains := [], keys := [] } : TheoremChain.Inputs))
  if let some message := inputs then
    throwError "theorem chain baseline: the checker's inputs do not elaborate: {message}"
  let fieldControls : List (String × TermElabM Syntax) := [
    ("compose", `(term|
      ({ Concrete.Driver.slice0Chain ⟨slice0, .lcb, .checked⟩ with
          compose := some ``TheoremChainControls.sneakyCheckedCompose } : Concrete.Driver.ChainEntry))),
    ("continuation", `(term|
      ({ Concrete.Driver.slice0Chain ⟨slice0, .lcb, .checked⟩ with
          continuation := [] } : Concrete.Driver.ChainEntry))),
    ("gaps", `(term| ({ fields := #[], chains := [], keys := [], gaps := [] } : TheoremChain.Inputs))),
    ("premiseLinks", `(term|
      ({ fields := #[], chains := [], keys := [], premiseLinks := [] } : TheoremChain.Inputs))),
    ("catalog", `(term| ({ fields := #[], chains := [], keys := [], catalog := [] } : TheoremChain.Inputs))),
    ("coverage", `(term| ({ fields := #[], chains := [], keys := [], coverage := [] } : TheoremChain.Inputs)))]
  for (field, stx) in fieldControls do
    match ← elabWitness stx with
    | none => throwError "theorem chain accepted a registration-supplied {field}"
    | some message =>
      unless (message.splitOn s!"`{field}` is not a field").length > 1 do
        throwError "theorem chain control a registration-supplied {field}: got {message}"
    IO.println s!"ok   control: a registration cannot supply {field} (no such field)"
