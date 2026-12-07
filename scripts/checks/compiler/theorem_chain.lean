import Lean.Elab.Command
import Concrete.Premises
import ConcreteChecks.SemanticBinders
import ConcreteChecks.StageInterfaces.SecondInstanceControl

/-!
Theorem-chain gate (R-0743 step 7d.1). For every registered chain (`Concrete.Driver.chains`) it
checks, against the live proof terms, that the chain's theorem is derived from a witness that
applies each slot's registered theorem exactly once, in the descriptor's pipeline order. The
gate reads the registration as data and names no slice, key count or instance of its own.

1. Registry fields: every field of the sealed `Registry` is exactly one descriptor slot and
   every descriptor slot is a field (reflected from the structure).
2. Route order: each route's descriptor sequence equals both an inventory written here and the
   ordered projections extracted from the sealed route construction (`Registry.pipeline` at an
   abstract bundle, through `pipelineAppend` boundaries).
3. Keys: the registered keys are exactly the selection domain of the registration's instance
   selector (`Driver.select_ok_iff` for the CLI's `Driver.select`), unique, and complete over the
   reflected backends and routes of every registered slice; every key has exactly one chain, and
   at every full profile of the key's backend the instance the selector returns at the key runs
   exactly the chain's bundle (`checkSelected`).
4. Witness: each spine's statement is exactly a `SlotChainProof` of the chain's bundle over the
   route's slot sequence at a profile of the key's backend whose other fields are universally
   quantified, with exactly the registered catalog premises (each the catalog's proposition
   applied to that bundle) as hypotheses; the registered premises are exactly the catalog
   premises the registry's stages on the route name (`routePremises`), in pipeline order.
   Unfolding only the chain's designated adapters, its slots are the route's slots, in order,
   each proved by the slot's registered theorem; a premise enters a slot's proof only where the
   registry stage at that slot is that named premise.
5. Derivation, against contracts the gate writes (the registration never supplies both sides of
   a comparison): each root statement, at the key's route, is by body (`isDefEq`) the gate's root
   contract: every run of the chain's bundle at the route on a profile of the key's backend with
   four independent variables, under exactly the route's named premises, has the backend's
   conclusion (`TheoremChainContracts.sourceToLCB` on LCB; the route's realization on LLVM,
   whose source composition is ISS-0156's gap). Every chain has a driver transfer whose
   statement is by body the gate's driver contract: the same conclusion for every typed run
   (`Driver.runFor`) of the instance the registration's selector returns at the key. In the
   root's arm for the key's route, the proof is the registered composition applied to `rfl`
   wiring and to the realization of exactly the key's spine (applied to the root's own variables
   and premises) on the root's own run, or the realization itself; the driver's proof applies
   the root to its own route and run. The composition's statement is the gate's composition
   contract, quantified over every bundle on the key's backend (so no theorem about a particular
   bundle, such as a stage's `*_validated`, applies), and its proof consumes each slot's realized
   handoff, in the route's order, without handing the realization to any other lemma
   (`checkConsumes`).
6. Coverage, per key: every slot's binding is one value from which both its witness theorem and
   its coverage are derived (`SlotBinding`). For every key and every slot of its route, the
   coverage is in the registry coverage of that field, and the binding proves that key's own
   contract, written here (`expectedKind`): a stage theorem concludes the soundness of the
   field's edge at the key's bundle on the key's backend; a pass block's certification certifies
   the key's bundle at the field's IR point and its coverage is the block's soundness from that
   certification. Every theorem in the coverage of a field is bound at that field by some key
   whose route contains it.
7. Gaps: every continuation link is typed by the key's backend's artifacts (`NativePoint`; the
   module pair is an LLVM point). A premise link names a catalog premise the catalog applies on
   the key's backend, on the closed premise-link allow-list at its backend and endpoints, with
   its pinned contract (no Slice 0 premise is registered as a link). Otherwise it is a gap on
   the closed allow-list below at exactly its endpoints. A gap's statement is a proposition about
   one run of a bundle at a route (`Concrete.Premises.NativeRun`, whose fields the gate checks
   are the run's input, output and successful run), so its endpoints are that run's artifacts and
   bytes; instantiated at the chain's own bundle and route, its body is the gap's contract written
   here (`TheoremChainContracts`). Every allowed gap of the key's backend appears exactly once.
8. Axioms: everything the gate trusts (`trustedDeclarations`: the selector and its selection
   domain theorem, every chain's bundle, slot theorems and pass-block contracts, premises, spine,
   root and statement, composition, driver transfer and statement, continuation statements, the
   gate's own contracts and every `Concrete.Chain` declaration) depends only on propext,
   Quot.sound and Classical.choice.
9. Semantic binders: the shared engine of the frozen audit (`ConcreteChecks.SemanticBinders`)
   finds no open semantic binder in the spines, compositions, driver theorems, every root and
   its statement (the LLVM roots included), the realization and the pass-block contract, with
   the registered bundles audited as data whose registered pass lists the audit follows
   (`auditedDeclarations`, `checkBinders`). A successful run equation is a carrier only at a
   sealed refusal type.

Controls run the same checker on mutated inputs and require the targeted diagnostic. A second
registration (`ConcreteChecks.StageInterfaces.SecondInstanceControl`: its own selector, chains,
root and statement) runs through the same checker unedited.
-/

/-! ## Independent contracts of the registered gaps

Each allowed gap's statement is checked by its body against the contract below, written here
independently of `Concrete.Premises.Statements` (as `premise_catalog.lean` does for the image
step): the handoffs, the named native premises, the source refinement and the source-to-image
correspondence are restated, so a statement replaced by `True`, a dropped conjunct or hypothesis,
or a handoff consuming other bytes than the run's fails. Each contract is a proposition about one
run of the chain's own bundle at the chain's own route (`Concrete.Premises.NativeRun`, whose
shape the gate checks separately), so the gate instantiates it at the chain's bundle and route. -/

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

def lcbLaunchSafe {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (output : LCBInput (checkerProfile .lcb profile)) (image : ByteArray) : Prop :=
  ∀ env, LaunchReady n image env →
    Concrete.Contracts.PrefixSafety (LCBInput.Execution Empty project) n.process output (image, env)

def lcbRunRefines {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (output : LCBInput (checkerProfile .lcb profile)) (image : ByteArray) : Prop :=
  ∀ env, RunReady n image env →
    Concrete.Contracts.MaximalRefinement (LCBInput.Execution Empty project) n.process output (image, env)

def lcbProgress {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (output : LCBInput (checkerProfile .lcb profile)) (image : ByteArray) : Prop :=
  (∃ o, (LCBInput.Execution Empty project).observes output o) →
    ∀ env, RunReady n image env → ∃ o, n.process.observes (image, env) o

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

def llvmModuleBehaviors {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (output : LLVMInput (checkerProfile .llvm profile)) : Prop :=
  (∀ q, n.llvmModule.finite (llvmModules output) q →
    n.llvmModule.safe (llvmModules output) q ∧
    (∀ e ∈ n.llvmModule.trace (llvmModules output) q, n.llvmModule.permitted (llvmModules output) e) ∧
    ∃ behavior, llvmBehaviors (E := Empty) output.packageBytes behavior ∧
      match behavior with
      | .terminates _ trace => Concrete.Contracts.TracePrefix (n.llvmModule.trace (llvmModules output) q) trace
      | .diverges trace => ∃ i, Concrete.Contracts.TracePrefix (n.llvmModule.trace (llvmModules output) q) (trace i)
      | .wrong => True) ∧
  (∀ q o, n.llvmModule.finite (llvmModules output) q → n.llvmModule.result (llvmModules output) q o →
    llvmBehaviors (E := Empty) output.packageBytes (.terminates o (n.llvmModule.trace (llvmModules output) q))) ∧
  (∀ run, n.llvmModule.diverges (llvmModules output) run → ∃ trace,
    llvmBehaviors (E := Empty) output.packageBytes (.diverges trace) ∧
    Concrete.Contracts.SameInfiniteTrace (fun i => n.llvmModule.trace (llvmModules output) (run i)) trace) ∧
  (∀ q, n.llvmModule.stuck (llvmModules output) q → llvmBehaviors (E := Empty) output.packageBytes .wrong)

def llvmPremises {Env : Type} {profile : Concrete.ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (output : LLVMInput (checkerProfile .llvm profile)) (build : Concrete.Premises.RegistryLLVMBuild) :
    Prop :=
  n.llvmWellFormed (llvmModules output) ∧
  llvmModuleBehaviors n output ∧
  (n.llvmWellFormed (llvmModules output) →
    Concrete.Contracts.Refines n.llvmModule n.objectOperands (llvmModules output)
      [build.componentObject, build.launcherObject]) ∧
  Concrete.Contracts.Refines n.objectOperands n.objects [build.componentObject, build.launcherObject]
    build.linkInputs ∧
  ImagePremises n build.linkInputs build.image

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
    ParsesWith (sliceParser slice0) stream.parserView ast ∧
    cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
    Concrete.Elab.surfaceProgram tree = some program ∧
    sourceRefines input.project program output

/-- ISS-0159, LCB image obligation (output → image). -/
def lcbImage (_passes : CheckerBundle) (_route : Route) (profile : Concrete.ImageTheorem.Profile)
    (run : CheckerRun .lcb _passes _route profile) : Prop :=
  ∀ {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
    (build : Concrete.Premises.RegistryLCBBuild),
    lcbHandoff profile tools resolve (lcbOut run) build →
    lcbPremises n run.input.project (lcbOut run) build →
    lcbLaunchSafe n run.input.project (lcbOut run) build.image ∧
    lcbRunRefines n run.input.project (lcbOut run) build.image ∧
    lcbProgress n run.input.project (lcbOut run) build.image

/-- ISS-0159, LCB bridge (source → image). -/
def lcbBridge (passes : CheckerBundle) (_route : Route) (profile : Concrete.ImageTheorem.Profile)
    (run : CheckerRun .lcb passes _route profile) : Prop :=
  ∀ {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
    (build : Concrete.Premises.RegistryLCBBuild),
    lcbHandoff profile tools resolve (lcbOut run) build →
    lcbPremises n run.input.project (lcbOut run) build →
    ∀ stream ast tree program,
      (registry (passes (checkerProfile .lcb profile))).lexer.run run.input = .ok stream →
      (registry (passes (checkerProfile .lcb profile))).parser.run stream = .ok ast →
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree →
      Concrete.Elab.surfaceProgram tree = some program →
      sourceRefines run.input.project program (lcbOut run) →
      lcbLaunchSafe n run.input.project (lcbOut run) build.image →
      lcbRunRefines n run.input.project (lcbOut run) build.image →
      lcbProgress n run.input.project (lcbOut run) build.image →
      sourceImage n run.input.project program build.image

/-- ISS-0156, LLVM source composition (source → modules). -/
def llvmSourceModules (passes : CheckerBundle) (_route : Route)
    (profile : Concrete.ImageTheorem.Profile) (run : CheckerRun .llvm passes _route profile) : Prop :=
  Concrete.Premises.P_registered_print (passes (checkerProfile .llvm profile)) →
  ∃ stream ast tree program,
    (registry (passes (checkerProfile .llvm profile))).lexer.run run.input = .ok stream ∧
    Lexes run.input stream ∧
    (registry (passes (checkerProfile .llvm profile))).parser.run stream = .ok ast ∧
    ParsesWith (sliceParser slice0) stream.parserView ast ∧
    cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
    Concrete.Elab.surfaceProgram tree = some program ∧
    ProgramSafe ConcreteSpec.Slice0Source.Execution (run.input.project, program) ∧
    ∀ behavior : Behavior (sliceLanguage slice0).operands.Event,
      llvmBehaviors (llvmOut run).packageBytes behavior →
      match behavior with
      | .terminates o trace => ∃ p,
          ConcreteSpec.Slice0Source.Execution.finite (run.input.project, program) p ∧
          ConcreteSpec.Slice0Source.Execution.safe (run.input.project, program) p ∧
          (∀ e ∈ trace, ConcreteSpec.Slice0Source.Execution.permitted (run.input.project, program) e) ∧
          ConcreteSpec.Slice0Source.Execution.result (run.input.project, program) p o ∧
          ConcreteSpec.Slice0Source.Execution.trace (run.input.project, program) p = trace
      | .diverges trace => ∃ source,
          ConcreteSpec.Slice0Source.Execution.diverges (run.input.project, program) source ∧
          Concrete.Contracts.SameInfiniteTrace
            (fun i => ConcreteSpec.Slice0Source.Execution.trace (run.input.project, program) (source i)) trace
      | .wrong => False

/-- ISS-0157, LLVM module-to-image tool handoff (modules → image). -/
def llvmHandoffImage (_passes : CheckerBundle) (_route : Route)
    (profile : Concrete.ImageTheorem.Profile) (run : CheckerRun .llvm _passes _route profile) : Prop :=
  ∀ {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
    (build : Concrete.Premises.RegistryLLVMBuild),
    llvmHandoff profile tools resolve (llvmOut run) build →
    llvmPremises n (llvmOut run) build →
    (∀ env, LaunchReady n build.image env →
      Concrete.Contracts.PrefixSafety n.llvmModule n.process (llvmModules (llvmOut run)) (build.image, env)) ∧
    (∀ env, RunReady n build.image env →
      Concrete.Contracts.MaximalRefinement n.llvmModule n.process (llvmModules (llvmOut run))
        (build.image, env))

/-- ISS-0159, LLVM image obligation (source → image). -/
def llvmImage (passes : CheckerBundle) (_route : Route) (profile : Concrete.ImageTheorem.Profile)
    (run : CheckerRun .llvm passes _route profile) : Prop :=
  Concrete.Premises.P_registered_print (passes (checkerProfile .llvm profile)) →
  ∀ {Env : Type} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (tools : NativeTools) (resolve : ToolResolver)
    (build : Concrete.Premises.RegistryLLVMBuild),
    llvmHandoff profile tools resolve (llvmOut run) build →
    llvmPremises n (llvmOut run) build →
    ∃ stream ast tree program,
      (registry (passes (checkerProfile .llvm profile))).lexer.run run.input = .ok stream ∧
      Lexes run.input stream ∧
      (registry (passes (checkerProfile .llvm profile))).parser.run stream = .ok ast ∧
      ParsesWith (sliceParser slice0) stream.parserView ast ∧
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      sourceImage n run.input.project program build.image

end TheoremChainContracts

open Lean Meta Elab Command Term
open Concrete.Interfaces Concrete.Chain Concrete.Driver ConcreteSpec.StageInterface

namespace TheoremChain

/-! ## Independent inventory -/

private def lowering : List Name :=
  [`mirPasses, `lowerMemory, `memoryPasses, `buildSSA, `ssaPasses, `buildBIR, `birPasses, `emit]

/-- The expected field order of each route, written independently of the descriptor. -/
private def expectedRoute : Route → List Name
  | .checked => [`lexer, `parser, `elaborator, `admission, `lowerCore] ++ lowering
  | .unchecked => [`lexer, `parser, `elaborator, `eligibility, `typing, `lowerUnchecked] ++ lowering

private def standardAxioms : List Name := [``propext, ``Quot.sound, ``Classical.choice]

/-- A gap the closed allow-list admits: the backend whose chains carry it, its issue, its
endpoints and its pinned contract, a proposition about one run of a bundle at a route
(`TheoremChainContracts`) that the gate instantiates at each chain's own bundle and route
(docs/decisions.md, step 7d.1). -/
structure AllowedGap where
  backend : BackendKind
  issue : String
  source : NativePoint backend
  target : NativePoint backend
  contract : Name

/-- The closed allow-list of registered gaps. -/
def allowedGaps : List AllowedGap :=
  [⟨.lcb, "ISS-0159", .output, .image, ``TheoremChainContracts.lcbImage⟩,
   ⟨.lcb, "ISS-0159", .source, .image, ``TheoremChainContracts.lcbBridge⟩,
   ⟨.llvm, "ISS-0156", .source, .modules, ``TheoremChainContracts.llvmSourceModules⟩,
   ⟨.llvm, "ISS-0157", .modules, .image, ``TheoremChainContracts.llvmHandoffImage⟩,
   ⟨.llvm, "ISS-0159", .source, .image, ``TheoremChainContracts.llvmImage⟩]

/-- A catalog premise the closed allow-list admits as a native continuation link: the backend
whose chains carry it, its catalog id, its endpoints and its pinned contract, a proposition about
one run of a bundle at a route (as for gaps). -/
structure AllowedPremiseLink where
  backend : BackendKind
  id : String
  source : NativePoint backend
  target : NativePoint backend
  contract : Name

/-- The closed allow-list of premise links. No catalog premise is registered as a native link of
a Slice 0 chain: the native premises of each backend enter through the hypotheses of the gaps'
pinned statements (`RegistryLCBPremises`, `RegistryLLVMPremises`), and `P_print` is the LLVM
emitter stage's named premise, assumed by the spine. -/
def allowedPremiseLinks : List AllowedPremiseLink := []

/-- The lowering paths of the premise catalog (`Concrete.ImageTheorem.LoweringPath`) a backend's
builds take. -/
def backendPaths : BackendKind → List Concrete.ImageTheorem.LoweringPath
  | .lcb => [.lcbVerified, .lcbCompatibility]
  | .llvm => [.llvm]

/-- The catalog applies premise `id` on `backend`: some catalog image premise with that id lists
one of the backend's lowering paths. -/
def premiseAppliesOn (id : String) (backend : BackendKind) : Bool :=
  Concrete.Premises.external.any fun e =>
    let entry := Concrete.Premises.image e
    entry.premise.id == id && entry.paths.any (backendPaths backend).contains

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

private def isProofArg (e : Expr) : MetaM Bool := do
  try isProof e catch _ => return false

/-! ## The checker -/

/-- The checker's inputs; controls mutate them. -/
structure Inputs where
  fields : Array Name
  chains : List ChainEntry
  keys : List Concrete.Driver.InstanceKey
  selector : Name := ``select
  selection : Name := ``select_ok_iff
  gaps : List AllowedGap := allowedGaps
  premiseLinks : List AllowedPremiseLink := allowedPremiseLinks
  coverage : List Concrete.Premises.StageCoverage := Concrete.Premises.stageCoverage
  catalog : List Concrete.Premises.Premise := Concrete.Premises.all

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

/-- The catalog premises the registry's stages on the key's route name at `registryExpr`, in
pipeline order, each with its catalog proposition: the only premises a chain may assume. -/
private def routePremises (inputs : Inputs) (entry : ChainEntry) (registryExpr : Expr) :
    MetaM (Except String (List (String × Name))) := do
  let mut found : List (String × Name) := []
  for s in (routeSlots entry.key.route).slots do
    let some kind ← stageKind? registryExpr s.slot.field | continue
    unless kind.isAppOfArity ``Concrete.Contracts.EvidenceKind.namedPremise 1 do continue
    let .lit (.strVal id) := kind.appArg! | return .error s!"{s.slot.field}: a named premise without a literal id"
    let [{ stageProposition := some proposition, .. }] := inputs.catalog.filter (·.id == id)
      | return .error s!"{s.slot.field}: {id} is not a unique catalog premise with a proposition"
    unless found.any (·.1 == id) do found := found ++ [(id, proposition)]
  return .ok found

/-- Check one witness: its statement, then its slots and their proofs. -/
private def checkSpine (inputs : Inputs) (entry : ChainEntry) : MetaM (Except String Unit) := do
  let some info := (← getEnv).find? entry.spine | fail s!"{entry.spine}: no such witness"
  let some value := info.value? (allowOpaque := true) | fail s!"{entry.spine}: no proof term"
  for p in entry.premises do
    let [catalogEntry] := inputs.catalog.filter (·.id == p.id)
      | return .error s!"{entry.spine}: {p.id} is not a unique catalog premise"
    unless catalogEntry.stageProposition == some p.proposition do
      return .error s!"{entry.spine}: {p.id} is bound to {p.proposition}, not its catalog proposition"
  -- The registered premises are exactly the catalog premises the registry's stages on the route
  -- name, in pipeline order.
  let named ← withKeyBundle entry fun bundle => do routePremises inputs entry (← mkAppM ``registry #[bundle])
  let .ok named := named | return .error s!"{entry.spine}: the route's named premises are not catalog propositions"
  unless entry.premises.map (·.id) == named.map (·.1) do
    return .error s!"{entry.spine}: premises {entry.premises.map (·.id)}, but the route's stages name {named.map (·.1)}"
  -- The statement: the profile's fields after the backend, then exactly the registered premises.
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
    unless hypotheses.size == entry.premises.length do
      match hypotheses[entry.premises.length]? with
      | some extra => return .error s!"{entry.spine}: hypothesis of type {← ppExpr (← inferType extra)}"
      | none => return .error s!"{entry.spine}: {hypotheses.size} hypotheses for {entry.premises.length} registered premises"
    for (h, p) in hypotheses.toList.zip entry.premises do
      let ty ← inferType h
      unless ty.getAppFn.isConstOf p.proposition && ty.appArg! == passes do
        return .error s!"{entry.spine}: hypothesis of type {← ppExpr ty}, expected {p.proposition} of the chain's bundle"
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
        let some p := entry.premises[i - 4]? | return .error s!"{entry.spine}: {field}'s proof uses a hypothesis"
        unless (← stageKind? registryExpr field) == some (namedPremiseKind p.id) do
          return .error s!"{entry.spine}: {field}'s proof uses {p.id}, which is not that stage's named premise"
    return .ok ()

/-! ## Independent contracts of the roots, driver transfers and compositions

The gate writes the proposition every root, driver transfer and composition must state, from the
key, the chain's bundle, the key's selected instance and the registry; the registration names
only the theorems and the statements it claims, and each statement is compared by body with the
gate's contract (`isDefEq`). A route-quantified statement is compared at the key's route. -/

/-- The conclusion the gate requires of a chain on `backend` about one run from `input` to
`output` of `bundle` at `route`: source-to-LCB refinement on LCB (`sourceToLCB`); on LLVM, whose
source composition is ISS-0156's open gap, the slot-by-slot realization of the route. -/
private def runPost (backend : BackendKind) (route bundle input output : Expr) : MetaM Expr :=
  match backend with
  | .lcb => mkAppM ``TheoremChainContracts.sourceToLCB #[bundle, input, output]
  | .llvm => do
    mkAppM ``SlotSeq.Realizes
      #[← mkAppM ``registry #[bundle], mkApp (mkConst ``routeSlots) route, input, output]

/-- `∀ target slots stack work input output, premises → ran → post` at a profile of the key's
backend whose other fields are the bound variables: `bundleOf profile` is the bundle the premises
and the conclusion are about, and `ranOf profile input output` the run hypothesis. The premises
are the registry's named premises on the key's route (`routePremises`). -/
private def runContract (inputs : Inputs) (entry : ChainEntry) (bundleOf : Expr → MetaM Expr)
    (ranOf : Expr → Expr → Expr → MetaM Expr) : MetaM (Except String Expr) :=
  withLocalDeclD `target (mkConst ``Concrete.Backend.LCB.Target) fun target =>
  withLocalDeclD `slots (mkConst ``Nat) fun slots =>
  withLocalDeclD `stack (mkConst ``Nat) fun stack =>
  withLocalDeclD `work (mkConst ``Nat) fun work => do
    let profile := mkAppN (mkConst ``Profile.mk)
      #[mkConst (backendCtor entry.key.backend), target, slots, stack, work]
    let bundle ← bundleOf profile
    let .ok premises ← routePremises inputs entry (← mkAppM ``registry #[bundle])
      | return .error s!"{entry.spine}: the route's named premises are not catalog propositions"
    withLocalDeclD `input (mkConst ``Source) fun input =>
    withLocalDeclD `output (mkApp (mkConst ``BackendOutput) profile) fun output => do
      let premiseTys := premises.toArray.map fun (id, p) => (Name.mkSimple id, fun _ => mkAppM p #[bundle])
      withLocalDeclsD premiseTys fun hs => do
        withLocalDeclD `ran (← ranOf profile input output) fun ran => do
          let post ← runPost entry.key.backend (mkConst (routeCtor entry.key.route)) bundle input output
          return .ok (← mkForallFVars (#[target, slots, stack, work, input, output] ++ hs ++ #[ran]) post)

/-- `lhs = .ok output` at the error and value types of `lhs`. -/
private def okEq (lhs output : Expr) : MetaM Expr := do
  let ty ← whnf (← inferType lhs)
  unless ty.isAppOfArity ``Except 2 do throwError "not a run: {← ppExpr ty}"
  mkEq lhs (← mkAppOptM ``Except.ok #[some ty.appFn!.appArg!, some ty.appArg!, some output])

/-- The registered pipeline's run of `bundle` at the key's route. -/
private def registryRan (entry : ChainEntry) (bundle input output : Expr) : MetaM Expr := do
  okEq (← mkAppM ``RoutePipeline.run
    #[← mkAppM ``Registry.pipeline #[bundle, mkConst (routeCtor entry.key.route)], input]) output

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
private def rootContract (inputs : Inputs) (entry : ChainEntry) : MetaM (Except String Expr) :=
  runContract inputs entry (fun profile => pure (mkApp (mkConst entry.passes) profile))
    fun profile input output => registryRan entry (mkApp (mkConst entry.passes) profile) input output

/-- The contract of the chain's driver transfer: every typed run of the key's selected instance at
a full profile (`Driver.runFor`, the run `concrete build` executes), under the route's named
premises of the instance's bundle, has the backend's conclusion about that bundle. -/
private def driverContract (inputs : Inputs) (entry : ChainEntry) : MetaM (Except String Expr) := do
  let .ok inst ← selectedInstance inputs entry | return .error s!"{inputs.selector}: no instance at {keyName entry.key}"
  let bundleOf := fun profile => do
    mkAppM ``Concrete.Driver.ExecutableInstance.passes #[inst, ← profileFor entry profile]
  runContract inputs entry bundleOf fun profile input output => do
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

/-! ## Consumption of a realized chain

The composition's proof, applied to an abstract realization of the route, must take each slot's
realized handoff (its stage run and accepted contract, `Pipeline.Corresponds`) out of that
realization, in the route's order, and use it. The walk follows the proof through `let`, `have`,
β-redexes, `casesOn` of the realization and its parts, match auxiliaries and the composition's
own helpers in `Concrete.Chain` when a part of the realization still holding slots is handed to
them. A handoff that is never used, or a realization handed whole to any other lemma, fails. -/

/-- A position inside a realization `∃ y, handoff ∧ rest`: the constructor fields from the root. -/
abbrev RealizedPath := List Nat

/-- The position of slot `i`'s handoff. -/
private def slotPath : Nat → RealizedPath
  | 0 => [1, 0]
  | i + 1 => [1, 1] ++ slotPath i

structure ConsumeState where
  tracked : Std.HashMap FVarId RealizedPath := {}
  leaves : List RealizedPath := []
  used : Array (RealizedPath × Name) := #[]
  fuel : Nat := 64

abbrev ConsumeM := StateRefT ConsumeState MetaM

/-- The position of a part of the realization: a tracked local or a projection of one. -/
private partial def trackedPath? (e : Expr) : ConsumeM (Option RealizedPath) := do
  match e with
  | .mdata _ b => trackedPath? b
  | .fvar id => return (← get).tracked[id]?
  | .proj _ i s => return (← trackedPath? s).map (· ++ [i])
  | _ =>
    if e.isAppOfArity ``And.left 3 then return (← trackedPath? e.appArg!).map (· ++ [0])
    if e.isAppOfArity ``And.right 3 then return (← trackedPath? e.appArg!).map (· ++ [1])
    return none

/-- A part of the realization that still holds slots: a proper prefix of a slot's position. -/
private def holdsSlots (p : RealizedPath) : ConsumeM Bool :=
  return (← get).leaves.any fun leaf => p.isPrefixOf leaf && p != leaf

/-- The helpers a part holding slots may be handed to and followed into. -/
private def followable (c : Name) : MetaM Bool := do
  if Lean.Meta.isMatcherCore (← getEnv) c then return true
  if [``Exists.elim, ``And.elim].contains c then return true
  return (`Concrete.Chain).isPrefixOf ((privateToUserName? c).getD c)

private partial def consume (e : Expr) (head : Name) : ConsumeM Unit := do
  if let some p ← trackedPath? e then
    modify fun s => { s with used := s.used.push (p, head) }
    return
  match e with
  | .mdata _ b => consume b head
  | .proj _ _ s => consume s head
  | .letE _ _ v b _ => consume (b.instantiate1 v) head
  | .lam .. => lambdaTelescope e fun _ b => consume b head
  | .app .. =>
    let fn := e.getAppFn
    let args := e.getAppArgs
    if fn.isLambda then return ← consume e.headBeta head
    let .const c us := fn | do consume fn head; for a in args do consume a head
    if c == ``letFun && args.size ≥ 4 then
      return ← consume (mkAppN (args[3]!.beta #[args[2]!]) (args.extract 4 args.size)) head
    let env ← getEnv
    if isCasesOnRecursor env c then
      let ind ← getConstInfoInduct c.getPrefix
      let major := ind.numParams + 1 + ind.numIndices
      let majorPath ← match args[major]? with
        | some m => trackedPath? m
        | none => pure none
      if let some p := majorPath then
        for (ctor, j) in ind.ctors.zipIdx do
          let some minor := args[major + 1 + j]? | continue
          let fields := (← getConstInfoCtor ctor).numFields
          forallBoundedTelescope (← inferType minor) fields fun xs _ => do
            for (x, i) in xs.zipIdx do
              modify fun s => { s with tracked := s.tracked.insert x.fvarId! (p ++ [i]) }
            consume (minor.beta xs) head
        for a in args.extract (major + 1 + ind.ctors.length) args.size do consume a head
        return
    let handsSlots ← args.anyM fun a => do
      match ← trackedPath? a with
      | some p => holdsSlots p
      | none => pure false
    if handsSlots && (← followable c) && (← get).fuel > 0 then
      let info ← getConstInfo c
      if let some v := info.value? (allowOpaque := true) then
        modify fun s => { s with fuel := s.fuel - 1 }
        return ← consume ((v.instantiateLevelParams info.levelParams us).beta args) head
    for a in args do consume a c
  | _ => pure ()

/-- The composition consumes each slot's handoff of the realization, in the route's order. -/
private def checkConsumes (entry : ChainEntry) (compose : Name) (info : ConstantInfo) (value : Expr) :
    MetaM (Except String Unit) :=
  forallTelescope info.type fun xs _ => do
    let some realized := xs.back? | return .error s!"{compose}: takes no realization"
    let fields := (routeSlots entry.key.route).fields
    let leaves := (List.range fields.length).map slotPath
    let ((), s) ← (consume (value.beta xs) compose).run
      { tracked := Std.HashMap.emptyWithCapacity.insert realized.fvarId! [], leaves }
    for (p, head) in s.used do
      if leaves.any fun leaf => p.isPrefixOf leaf && p != leaf then
        return .error s!"{compose}: hands the realization (at {p}) to {head} instead of consuming its slots"
    for (field, leaf) in fields.zip leaves do
      unless s.used.any fun (p, _) => leaf.isPrefixOf p do
        return .error s!"{compose}: does not consume the {field} handoff of the realization"
    return .ok ()

/-- The composition's statement is the gate's: for every bundle on a profile of the key's backend
(so no theorem about a particular bundle applies), the route's realization from a run's input to
its output has the backend's conclusion; and its proof consumes each slot's handoff, in order. -/
private def checkComposition (entry : ChainEntry) : MetaM (Except String Unit) := do
  let some name := entry.compose | return .ok ()
  let some info := (← getEnv).find? name | return .error s!"{name}: no such theorem"
  let some value := info.value? (allowOpaque := true) | return .error s!"{name}: no proof term"
  let contract ← withLocalDeclD `target (mkConst ``Concrete.Backend.LCB.Target) fun target =>
    withLocalDeclD `slots (mkConst ``Nat) fun slots =>
    withLocalDeclD `stack (mkConst ``Nat) fun stack =>
    withLocalDeclD `work (mkConst ``Nat) fun work => do
      let profile := mkAppN (mkConst ``Profile.mk)
        #[mkConst (backendCtor entry.key.backend), target, slots, stack, work]
      withLocalDeclD `passes (mkApp2 (mkConst ``Passes) (keyExpr entry.key).appFn!.appFn!.appArg! profile) fun passes =>
      withLocalDeclD `input (mkConst ``Source) fun input =>
      withLocalDeclD `output (mkApp (mkConst ``BackendOutput) profile) fun output => do
        let route := Lean.mkConst (routeCtor entry.key.route)
        let realizedTy ← mkAppM ``SlotSeq.Realizes
          #[← mkAppM ``registry #[passes], mkApp (mkConst ``routeSlots) route, input, output]
        withLocalDeclD `realized realizedTy fun realized => do
          mkForallFVars #[target, slots, stack, work, passes, input, output, realized]
            (← runPost entry.key.backend route passes input output)
  unless ← isDefEq info.type contract do
    return .error s!"{name}: at {keyName entry.key} it is not the gate's composition contract over every bundle"
  checkConsumes entry name info value

/-- The realization the root hands to composition: `SlotChainProof.realize` of exactly the key's
spine, applied to the root's own profile variables and premises, on the root's own run. -/
private def checkRealized (entry : ChainEntry) (xs : Array Expr) (r : Expr) :
    MetaM (Except String Unit) := do
  let r := peel r
  unless r.isAppOfArity ``SlotChainProof.realize 9 do
    return .error s!"{entry.root}: the {routeName entry.key.route} arm does not realize its witness: {← headName r}"
  let args := r.getAppArgs
  let proof := peel args[4]!
  unless proof.getAppFn.isConstOf entry.spine do
    return .error s!"{entry.root}: the {routeName entry.key.route} arm realizes {proof.getAppFn}, not its witness {entry.spine}"
  for a in proof.getAppArgs do
    unless a.isFVar && xs.contains a do
      return .error s!"{entry.root}: its witness {entry.spine} is applied to {← ppExpr a}, not the root's own variables"
  let ran := peel args[8]!
  unless ran.isFVar && xs.contains ran do
    return .error s!"{entry.root}: the {routeName entry.key.route} arm realizes {← ppExpr ran}, not the root's run"
  let ready := peel args[7]!
  unless ready.getAppFn.isConstOf entry.ready && ready.getAppArgs.back? == some ran do
    return .error s!"{entry.root}: the entry invariant is {← headName ready}, not {entry.ready} of the run"
  return .ok ()

/-- Check one root: its statement against the gate's root contract, and its arm for the key's
route: the registered composition of the realization of the key's spine on the root's own run. -/
private def checkRoot (inputs : Inputs) (entry : ChainEntry) : MetaM (Except String Unit) := do
  let some info := (← getEnv).find? entry.root | fail s!"{entry.root}: no such theorem"
  let some value := info.value? (allowOpaque := true) | fail s!"{entry.root}: no proof term"
  if let .error e ← matchesContract entry entry.rootStatement (← rootContract inputs entry) "root" then
    return .error e
  unless ← isDefEq info.type (mkConst entry.rootStatement) do
    return .error s!"{entry.root}: its statement is not {entry.rootStatement}"
  lambdaTelescope value fun xs body => do
    let routeVar ← xs.findM? fun x => return (← inferType x).isConstOf ``Route
    let arm ← match routeVar with
      | some v => whnfR ((body.abstract #[v]).instantiate1 (mkConst (routeCtor entry.key.route)))
      | none => whnfR body
    let arm := peel arm
    match entry.compose with
    | none => checkRealized entry xs arm
    | some compose =>
      unless arm.getAppFn.isConstOf compose do
        return .error s!"{entry.root}: the {routeName entry.key.route} arm is {← headName arm}, not the composition {compose} of its witness"
      let args := arm.getAppArgs
      let some realized := args.back? | return .error s!"{entry.root}: {compose} has no argument"
      for a in args.pop do
        if ← isProofArg a then
          let a := peel a
          unless a.isAppOf ``rfl || a.isAppOf ``Eq.refl do
            return .error s!"{entry.root}: {compose} receives {← ppExpr a}, not rfl wiring"
      checkRealized entry xs realized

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
bundle, one of the `granted` propositions, or a proposition at a slot whose registry stage is one
of the key's named premises. -/
private def appliesAt (entry : ChainEntry) (registryExpr : Expr) (field thm : Name)
    (expected : Expr) (granted : List Expr := []) : MetaM (Except String Unit) := do
  let some info := (← getEnv).find? thm | return .error s!"{thm}: no such theorem"
  let ty ← instantiateTypeLevelParams info.toConstantVal (← mkFreshLevelMVars info.levelParams.length)
  let (mvars, _, concl) ← forallMetaTelescope ty
  unless ← isDefEq concl expected do
    return .error s!"does not conclude {← ppExpr expected}"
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
      let kind ← stageKind? registryExpr field
      unless entry.premises.any fun p => kind == some (namedPremiseKind p.id) do
        return .error s!"needs {← ppExpr hTy}, which is no named premise of the key at that stage"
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
private def checkCoverage (inputs : Inputs) : MetaM (Except String Unit) := do
  for entry in inputs.chains do
    for s in (routeSlots entry.key.route).slots do
      let field := s.slot.field
      let at_ := s!"{field} of {keyName entry.key}"
      let some cov := inputs.coverage.find? (·.field == field)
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
          return (← appliesAt entry registryExpr field t expected).mapError
            fun e => s!"{at_}: {t} does not apply at the key's bundle: {e}"
        | .inr k, .inr certified =>
          let certifiedTy ← mkAppM ``PassesCertified #[bundle, mkConst k]
          if let .error e ← appliesAt entry registryExpr field certified certifiedTy then
            return .error s!"{at_}: {certified} does not certify the key's bundle: {e}"
          let contract := binding.coverage
          let sound ← mkAppM ``Pipeline.Sound
            #[← mkAppM (`Concrete.Interfaces.Registry ++ field) #[registryExpr]]
          return (← appliesAt entry registryExpr field contract sound [certifiedTy]).mapError
            fun e => s!"{at_}: {contract} is not the block's soundness from its certification: {e}"
        | _, _ => return Except.error s!"{at_}: the binding's kind is not the field's"
      if let .error e := result then return .error e
  for cov in inputs.coverage do
    for name in cov.theoremNames do
      let used := inputs.chains.any fun c =>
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
          let lhs ← mkAppM ``RoutePipeline.run
            #[← mkAppM ``Registry.pipeline #[mkApp passes iprofile, route], input]
          let lhsTy ← whnf (← inferType lhs)
          let rhs ← mkAppOptM ``Except.ok #[some lhsTy.appFn!.appArg!, some outTy, some output]
          let ranTy ← mkEq lhs rhs
          let mk := mkAppN (mkConst ctor)
            #[mkConst (backendCtor b), passes, route, profile, input, output]
          let typed ← try isTypeCorrect mk catch _ => pure false
          unless typed do return false
          let expected ← mkArrow ranTy (mkAppN (Lean.mkConst run) #[mkConst (backendCtor b), passes, route, profile])
          isDefEq (← inferType mk) expected
    unless ok do
      return .error s!"{run}: at {backendName b} its run is not the successful run of the bundle at the route from its input to its output"
  return .ok ()

/-- A link's statement is a proposition about one run of a bundle on the chain's backend at a
route, and, instantiated at the chain's own bundle and route, its body is the link's pinned
contract. `what` names the link in diagnostics. -/
private def checkLinkBody (entry : ChainEntry) (what : String) (contract statement : Name) :
    MetaM (Except String Unit) := do
  let some info := (← getEnv).find? statement
    | return .error s!"{entry.spine}: {what}: no statement {statement}"
  let backend := Lean.mkConst (backendCtor entry.key.backend)
  let expectedTy ← withLocalDeclD `passes (Lean.mkConst ``TheoremChainContracts.CheckerBundle) fun passes =>
    withLocalDeclD `route (Lean.mkConst ``Route) fun route =>
    withLocalDeclD `profile (Lean.mkConst ``Concrete.ImageTheorem.Profile) fun profile => do
      let runTy := mkAppN (Lean.mkConst ``TheoremChainContracts.CheckerRun) #[backend, passes, route, profile]
      mkForallFVars #[passes, route, profile] (← mkArrow runTy (mkSort .zero))
  unless ← isDefEq info.type expectedTy do
    return .error s!"{entry.spine}: {what}: {statement} is not a proposition about a run of a bundle"
  let pinned ← try
      withLocalDeclD `profile (Lean.mkConst ``Concrete.ImageTheorem.Profile) fun profile => do
        let bundle := Lean.mkConst entry.passes
        let route := Lean.mkConst (routeCtor entry.key.route)
        let runTy := mkAppN (Lean.mkConst ``TheoremChainContracts.CheckerRun) #[backend, bundle, route, profile]
        withLocalDeclD `run runTy fun run => do
          let args := #[bundle, route, profile, run]
          withDefault <| isDefEq (mkAppN (Lean.mkConst statement) args) (mkAppN (Lean.mkConst contract) args)
    catch _ => pure false
  unless pinned do
    return .error s!"{entry.spine}: widened {what}: {statement} at {keyName entry.key} is not its pinned contract"
  return .ok ()

/-- Every continuation link is typed by the key's backend's artifacts (`NativePoint`). A premise
link names a unique catalog premise that the catalog applies on the key's backend
(`premiseAppliesOn`), on the premise-link allow-list at exactly its backend and endpoints, whose
statement, at the chain's bundle and route, is its pinned contract. A gap link is an allowed gap
of the key's backend at its endpoints whose statement is its pinned contract; every allowed gap of
the key's backend appears exactly once. -/
private def checkGaps (inputs : Inputs) (entry : ChainEntry) : MetaM (Except String Unit) := do
  let backend := entry.key.backend
  let allowed := inputs.gaps.filter (·.backend == backend)
  for link in entry.continuation do
    let ends := s!"{NativePoint.name link.source} -> {NativePoint.name link.target}"
    match link.link with
    | .premise id statement =>
      let [_] := inputs.catalog.filter (·.id == id)
        | return .error s!"{entry.spine}: {id} is not a unique catalog premise"
      unless premiseAppliesOn id backend do
        return .error s!"{entry.spine}: premise link {id}: the catalog does not apply it on {backendName backend}"
      let some p := inputs.premiseLinks.find? fun p =>
          p.backend == backend && p.id == id &&
            p.source.name == link.source.name && p.target.name == link.target.name
        | return .error s!"{entry.spine}: premise link {id} at {backendName backend} {ends} is no allowed native premise link"
      if let .error e ← checkLinkBody entry s!"premise link {id}" p.contract statement then return .error e
    | .gap issue statement =>
      unless allowed.any (·.issue == issue) do
        return .error s!"{entry.spine}: unregistered gap {issue}"
      let some g := allowed.find? fun g =>
          g.issue == issue && g.source.name == link.source.name && g.target.name == link.target.name
        | return .error s!"{entry.spine}: gap {issue} at other endpoints ({ends})"
      if let .error e ← checkLinkBody entry s!"gap {issue}" g.contract statement then return .error e
  for g in allowed do
    let present := entry.continuation.filter fun l =>
      (l.gap?.map (·.1)) == some g.issue && l.source.name == g.source.name && l.target.name == g.target.name
    unless present.length == 1 do
      return .error s!"{entry.spine}: missing gap {g.issue} ({g.source.name} -> {g.target.name})"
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
domain theorem; every chain's bundle, entry invariant, adapters, slot witnesses and coverage
(stage theorems, pass-block certifications and pass-block contracts), premise propositions, root,
root statement, composition, driver transfer and its statement, and continuation statements; the
gate's own contracts of the allowed gaps; and every `Concrete.Chain` declaration. -/
def trustedDeclarations (inputs : Inputs) : MetaM (List Name) := do
  let perChain := inputs.chains.flatMap fun c =>
    [c.passes, c.ready, c.root, c.rootStatement] ++ c.adapters ++
      c.premises.map (·.proposition) ++ c.compose.toList ++
      [c.driver.1, c.driver.2] ++
      ((routeSlots c.key.route).slots.flatMap fun s => [(c.binding s).witness, (c.binding s).coverage]) ++
      c.continuation.map fun l => match l.link with
        | .premise _ statement => statement
        | .gap _ statement => statement
  return (inputs.chains.map (·.spine) ++ [inputs.selector, inputs.selection] ++ perChain ++
    inputs.gaps.map (·.contract) ++ inputs.premiseLinks.map (·.contract) ++
    (← chainDeclarations)).eraseDups

/-- The registered executable bundles: each chain's bundle and the executable bundle it
unfolds to (`fun profile => bundle profile`). -/
def bundles (inputs : Inputs) : MetaM (List Name) := do
  let mut names := []
  for c in inputs.chains do
    names := names ++ [c.passes]
    if let some value := (← getConstInfo c.passes).value? then
      let body ← lambdaTelescope value fun _ b => pure b
      if let some head := body.getAppFn.constName? then names := names ++ [head]
  return names.eraseDups

/-- The declarations whose statements the semantic-binder audit inspects: every spine, root,
shared composition and driver theorem with its statement; the realization every root goes
through and the pass-block contract; and every slot theorem of the `Concrete.Chain` namespace.
A root without a composition (the LLVM roots) concludes the structural realization of its run
(`SlotSeq.Realizes`), audited through the registered bundle's actual pass lists
(`EndToEndAudit.checkDecl`). The native gap statements quantify over native models by design and
are checked against their pinned contracts instead. -/
def auditedDeclarations (inputs : Inputs) : List Name :=
  (inputs.chains.flatMap (fun c =>
    [c.spine, c.root, c.rootStatement] ++ c.compose.toList ++
      [c.driver.1, c.driver.2] ++
      ((routeSlots c.key.route).slots.map (c.binding · |>.witness)).filter (`Concrete.Chain).isPrefixOf) ++
    [``SlotChainProof.realize, ``PassesCertified]).eraseDups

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

/-- The whole gate. -/
def check (inputs : Inputs) : MetaM (Except String Unit) := do
  let steps : List (MetaM (Except String Unit)) :=
    [checkFields inputs.fields, checkRoutes, checkKeys inputs, checkNativeRun ``Concrete.Premises.NativeRun] ++
    inputs.chains.map (checkSelected inputs) ++ [checkCoverage inputs] ++
    inputs.chains.map (checkGaps inputs) ++
    inputs.chains.map (checkSpine inputs) ++ [do checkAxioms (← trustedDeclarations inputs)] ++
    inputs.chains.map checkComposition ++
    inputs.chains.map (checkRoot inputs) ++ inputs.chains.map (checkDriver inputs) ++
    [do checkBinders (← bundles inputs) (auditedDeclarations inputs)]
  for step in steps do
    if let .error message ← step then return .error message
  return .ok ()

end TheoremChain

/-! ## Control declarations -/

namespace TheoremChainControls

open Concrete.Slice0EndToEnd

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
  exact Concrete.Chain.checked_refines ((SlotSeq.corresponds_iff _ _ _ _).mp corresponds)

/-- The public statement, with the checked arm composed directly from the stage theorems
through a helper: a same-statement export that bypasses its intact witness. -/
theorem bypassRefines : Concrete.Premises.Slice0SourceToLCB := by
  intro target maxSlots maxStack maxWork route input output ran
  cases route with
  | checked => exact directChecked ran
  | unchecked => exact Concrete.Chain.unchecked_refines (uncheckedLCBSpine.realize (ready ran) ran)

/-- The public statement, with the checked arm realizing its intact witness, binding the
realization to an unused local, and returning the direct composition through a helper. -/
theorem discardedRefines : Concrete.Premises.Slice0SourceToLCB := by
  intro target maxSlots maxStack maxWork route input output ran
  cases route with
  | checked =>
    have _unused := checkedLCBSpine.realize (ready ran) ran
    exact directChecked ran
  | unchecked => exact Concrete.Chain.unchecked_refines (uncheckedLCBSpine.realize (ready ran) ran)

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
  | unchecked => exact Concrete.Chain.unchecked_refines (uncheckedLCBSpine.realize (ready ran) ran)

/-- A composition over every bundle that hands the whole realization to another lemma (it
reassembles the pipeline) instead of consuming its slots. -/
theorem assembledCompose {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {bundle : Passes slice0 (LCBProfile target maxSlots maxStack maxWork)} {input : Source}
    {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (realized : (routeSlots .checked).Realizes (registry bundle) input output) :
    Concrete.Chain.SourceToLCB bundle input output :=
  Concrete.Chain.checked_refines
    ((SlotSeq.corresponds_iff _ _ _ _).mp ((SlotSeq.corresponds_iff _ _ _ _).mpr realized))

/-- The public statement through the reassembling composition. -/
theorem assembledRefines : Concrete.Premises.Slice0SourceToLCB := by
  intro target maxSlots maxStack maxWork route input output ran
  cases route with
  | checked => exact assembledCompose (checkedLCBSpine.realize (ready ran) ran)
  | unchecked => exact Concrete.Chain.unchecked_refines (uncheckedLCBSpine.realize (ready ran) ran)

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
def RestrictedLLVMRealizes : Prop :=
  ∀ {target : Concrete.Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} (route : Route)
    {input : Source} {output : LLVMInput (LLVMProfile target maxSlots maxStack maxWork)},
    target = .x86_64Linux →
    Concrete.Premises.P_registered_print (passes (LLVMProfile target maxSlots maxStack maxWork)) →
    (Registry.pipeline (passes (LLVMProfile target maxSlots maxStack maxWork)) route).run input =
      .ok output →
    (routeSlots route).Realizes (registry (passes (LLVMProfile target maxSlots maxStack maxWork))) input output

theorem restrictedRealizes : RestrictedLLVMRealizes := by
  intro target maxSlots maxStack maxWork route input output _ print ran
  exact registered_realizes_llvm route print ran

/-- The LLVM run statement with the profile's three limits aliased to one. -/
def AliasedLLVMRealizes : Prop :=
  ∀ {target : Concrete.Backend.LCB.Target} {n : Nat} (route : Route)
    {input : Source} {output : LLVMInput (LLVMProfile target n n n)},
    Concrete.Premises.P_registered_print (passes (LLVMProfile target n n n)) →
    (Registry.pipeline (passes (LLVMProfile target n n n)) route).run input = .ok output →
    (routeSlots route).Realizes (registry (passes (LLVMProfile target n n n))) input output

theorem aliasedRealizes : AliasedLLVMRealizes := by
  intro target n route input output print ran
  exact registered_realizes_llvm route print ran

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

/-- The LLVM run statement under a caller-selected decoder: an open semantic binder in a root
without a composition. -/
def OpenDecoderLLVMRealizes : Prop :=
  ∀ decode : ByteArray → Option UInt8, decode ByteArray.empty = none →
    Concrete.Premises.RegistryLLVMRealizes

/-- The LLVM root under that decoder: the same realization of the route's witness. -/
theorem openDecoderRealizes : OpenDecoderLLVMRealizes := by
  intro _ _ target maxSlots maxStack maxWork route input output print ran
  cases route with
  | checked => exact (checkedLLVMSpine print).realize (ready ran) ran
  | unchecked => exact (uncheckedLLVMSpine print).realize (ready ran) ran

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

/-- The LCB image obligation replaced by `True`. -/
def trueLCBImageGap : Concrete.Premises.NativeLinkStatement .lcb := fun _ _ _ _ => True

/-- The LLVM tool handoff widened: maximal refinement dropped. -/
def widenedHandoffGap : Concrete.Premises.NativeLinkStatement .llvm := fun _ _ profile run =>
  ∀ {Env : Type} {platform : Concrete.ImageTheorem.TargetReference Env profile.target}
    (n : Concrete.ImageTheorem.NativeModels Env profile platform)
    (tools : Concrete.ImageTheorem.NativeTools) (resolve : Concrete.ImageTheorem.ToolResolver)
    (build : Concrete.Premises.RegistryLLVMBuild),
    Concrete.Premises.RegistryLLVMHandoffs profile tools resolve run.llvm build →
    Concrete.Premises.RegistryLLVMPremises n run.llvm build →
    ∀ env, Concrete.ImageTheorem.LaunchReady n build.image env →
      Concrete.Contracts.PrefixSafety n.llvmModule n.process
        (run.llvm.bytesAt .component, run.llvm.bytesAt .launcher) (build.image, env)

/-- The LCB image obligation with a handoff that consumes another output than the run's. -/
def foreignHandoffGap : Concrete.Premises.NativeLinkStatement .lcb := fun _ _ profile run =>
  ∀ {Env : Type} {platform : Concrete.ImageTheorem.TargetReference Env profile.target}
    (n : Concrete.ImageTheorem.NativeModels Env profile platform)
    (tools : Concrete.ImageTheorem.NativeTools) (resolve : Concrete.ImageTheorem.ToolResolver)
    (build : Concrete.Premises.RegistryLCBBuild)
    (other : LCBInput (Concrete.Premises.RegistryLCBProfile profile)),
    Concrete.Premises.RegistryLCBHandoffs profile tools resolve other build →
    Concrete.Premises.RegistryLCBPremises n run.input.project run.lcb build →
    let source := LCBInput.Execution Empty run.input.project
    (∀ env, Concrete.ImageTheorem.LaunchReady n build.image env →
      Concrete.Contracts.PrefixSafety source n.process run.lcb (build.image, env)) ∧
    (∀ env, Concrete.ImageTheorem.RunReady n build.image env →
      Concrete.Contracts.MaximalRefinement source n.process run.lcb (build.image, env)) ∧
    ((∃ o, source.observes run.lcb o) →
      ∀ env, Concrete.ImageTheorem.RunReady n build.image env → ∃ o, n.process.observes (build.image, env) o)

/-- A gap statement that ignores its chain's bundle and run and states the production bundle's
image obligation: a reuse of the production gap by another registration. -/
def productionBoundGap : Concrete.Premises.NativeLinkStatement .lcb := fun _ _ _ _ =>
  Concrete.Premises.Slice0LCBImageGap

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

end TheoremChainControls

/-! ## Run -/

-- The semantic-binder audit of the LLVM roots and statements follows the registered pass lists
-- through every slot's realized handoff; the production audit and its controls need more than
-- the default budget.
set_option maxHeartbeats 2000000 in
open TheoremChain in
#eval show CommandElabM Unit from liftTermElabM do
  let base : Inputs :=
    { fields := getStructureFields (← getEnv) ``Registry, chains := chains, keys := registeredKeys }
  if let .error message ← check base then throwError message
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
  let registerAt := fun (field n : Name) => base.coverage.map fun c =>
    if c.field == field then { c with theoremNames := c.theoremNames ++ [n] } else c
  let controls : List (String × Inputs × String) := [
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
                     binding := rebind e `buildSSA (bindAt ``TheoremChainControls.plantedAdapter) }
          coverage := registerAt `buildSSA ``TheoremChainControls.plantedAdapter },
      "plantedSpine: depends on axiom TheoremChainControls.plantedSSA"),
    ("a same-statement export that bypasses its witness",
      { base with chains := editChain lcbChecked fun e => { e with root := ``TheoremChainControls.bypassRefines } },
      "bypassRefines: the checked arm is TheoremChainControls.directChecked, not the composition"),
    ("a same-statement export that discards its realized witness",
      { base with chains := editChain lcbChecked fun e => { e with root := ``TheoremChainControls.discardedRefines } },
      "discardedRefines: the checked arm is TheoremChainControls.directChecked, not the composition"),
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
          { e with root := ``TheoremChainControls.openDecoderRealizes
                   rootStatement := ``TheoremChainControls.OpenDecoderLLVMRealizes } },
      "TheoremChainControls.OpenDecoderLLVMRealizes: at slice 0 llvm checked it is not the gate's root contract"),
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
          { e with root := ``TheoremChainControls.restrictedRealizes
                   rootStatement := ``TheoremChainControls.RestrictedLLVMRealizes } },
      "TheoremChainControls.RestrictedLLVMRealizes: at slice 0 llvm checked it is not the gate's root contract"),
    ("an LLVM root statement with aliased profile limits",
      { base with chains := editChain llvmChecked fun e =>
          { e with root := ``TheoremChainControls.aliasedRealizes
                   rootStatement := ``TheoremChainControls.AliasedLLVMRealizes } },
      "TheoremChainControls.AliasedLLVMRealizes: at slice 0 llvm checked it is not the gate's root contract"),
    ("a composition at the production bundle re-proved from the validated stages (agy's sneakyCheckedCompose)",
      { base with chains := editChain lcbChecked fun e =>
          { e with compose := some ``TheoremChainControls.sneakyCheckedCompose
                   root := ``TheoremChainControls.sneakyRefines } },
      "TheoremChainControls.sneakyCheckedCompose: at slice 0 lcb checked it is not the gate's composition contract over every bundle"),
    ("a composition over every bundle that hands the whole realization to another lemma",
      { base with chains := editChain lcbChecked fun e =>
          { e with compose := some ``TheoremChainControls.assembledCompose
                   root := ``TheoremChainControls.assembledRefines } },
      "TheoremChainControls.assembledCompose: hands the realization (at []) to Iff.mpr instead of consuming its slots"),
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
    ("a premise bound to another proposition",
      { base with chains := editChain llvmChecked fun e =>
          { e with premises := [⟨"P_print", ``Concrete.Premises.RegistryLLVMWellFormed⟩] } },
      "P_print is bound to Concrete.Premises.RegistryLLVMWellFormed, not its catalog proposition"),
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
    ("the declining selector paired with the production chains (Codex's probe)",
      { base with selector := ``ConcreteChecks.StageInterfaces.SecondInstanceControl.decliningSelect
                  selection := ``ConcreteChecks.StageInterfaces.SecondInstanceControl.decliningSelect_ok_iff },
      "ConcreteChecks.StageInterfaces.SecondInstanceControl.decliningSelect at slice 0 lcb checked does not select the chain's bundle Concrete.Slice0EndToEnd.passes"),
    ("an axiomatized selection domain",
      { base with selection := ``TheoremChainControls.fakeSelect_ok_iff },
      "TheoremChainControls.fakeSelect_ok_iff: depends on axiom TheoremChainControls.fakeSelect_ok_iff"),
    ("keys outside the selection domain", { base with keys := base.keys.take 3 },
      "the registered keys are not the selection domain"),
    ("an orphan registered stage theorem",
      { base with coverage := base.coverage.map fun e =>
          if e.field == `lexer then { e with theoremNames := e.theoremNames ++
            [``Concrete.Frontend.Validate.lexer_validated] } else e },
      "Concrete.Frontend.Validate.lexer_validated: registered for lexer but absent from every applicable chain"),
    ("an unregistered pass-block contract",
      { base with coverage := base.coverage.map fun c =>
          if c.field == `ssaPasses then { c with theoremNames := [] } else c },
      "ssaPasses of slice 0 lcb checked: Concrete.Premises.registeredSsaPasses_sound is not registered for the field"),
    ("the checked LLVM emitter bound to the LCB emitter's theorem (coverage swap)",
      { base with
          chains := editChain llvmChecked fun e =>
            { e with binding := rebind e `emit (bindAt ``Concrete.Backend.ValidateEmit.emit_sound_lcb) } },
      "emit of slice 0 llvm checked: Concrete.Backend.ValidateEmit.emit_sound_lcb does not apply at the key's bundle: needs"),
    ("a pass block certified for another bundle",
      { base with
          chains := editChain lcbChecked fun e =>
            { e with binding := rebind e `ssaPasses (bindAt
                ``ConcreteChecks.StageInterfaces.SecondInstanceControl.declining_certified) } },
      "ssaPasses of slice 0 lcb checked: ConcreteChecks.StageInterfaces.SecondInstanceControl.declining_certified does not certify the key's bundle"),
    ("an unregistered gap",
      { base with chains := editChain lcbChecked fun e =>
          { e with continuation := e.continuation ++
            [⟨.output, .image, .gap "ISS-XXXX" ``Concrete.Premises.LCBImageGap⟩] } },
      "Concrete.Slice0EndToEnd.checkedLCBSpine: unregistered gap ISS-XXXX"),
    ("a gap statement that is no proposition about the run",
      { base with chains := editChain lcbChecked fun e =>
          { e with continuation := e.continuation.map fun l =>
            if l.gap? == some ("ISS-0159", ``Concrete.Premises.LCBImageBridge) then
              l.restate ``Concrete.Premises.Slice0LCBImageGap else l } },
      "Concrete.Slice0EndToEnd.checkedLCBSpine: gap ISS-0159: Concrete.Premises.Slice0LCBImageGap is not a proposition about a run of a bundle"),
    ("a gap statement replaced by True",
      { base with chains := editChain lcbChecked fun e =>
          { e with continuation := e.continuation.map fun l =>
            if l.gap? == some ("ISS-0159", ``Concrete.Premises.LCBImageGap) then
              l.restate ``TheoremChainControls.trueLCBImageGap else l } },
      "Concrete.Slice0EndToEnd.checkedLCBSpine: widened gap ISS-0159: TheoremChainControls.trueLCBImageGap at slice 0 lcb checked is not its pinned contract"),
    ("a widened gap body (the tool handoff without maximal refinement)",
      { base with chains := editChain llvmChecked fun e =>
          { e with continuation := e.continuation.map fun l =>
            if l.gap?.map (·.1) == some "ISS-0157" then
              l.restate ``TheoremChainControls.widenedHandoffGap else l } },
      "Concrete.Slice0EndToEnd.checkedLLVMSpine: widened gap ISS-0157: TheoremChainControls.widenedHandoffGap at slice 0 llvm checked is not its pinned contract"),
    ("a gap whose handoff consumes another output than the run's",
      { base with chains := editChain lcbChecked fun e =>
          { e with continuation := e.continuation.map fun l =>
            if l.gap? == some ("ISS-0159", ``Concrete.Premises.LCBImageGap) then
              l.restate ``TheoremChainControls.foreignHandoffGap else l } },
      "Concrete.Slice0EndToEnd.checkedLCBSpine: widened gap ISS-0159: TheoremChainControls.foreignHandoffGap at slice 0 lcb checked is not its pinned contract"),
    ("a gap at other endpoints",
      { base with chains := editChain llvmChecked fun e =>
          { e with continuation := e.continuation.map fun l =>
            if l.gap?.map (·.1) == some "ISS-0157" then
              ⟨.output, .image, .gap "ISS-0157" ``Concrete.Premises.LLVMImageHandoffGap⟩ else l } },
      "Concrete.Slice0EndToEnd.checkedLLVMSpine: gap ISS-0157 at other endpoints (output -> image)"),
    ("a missing gap",
      { base with chains := editChain llvmChecked fun e =>
          { e with continuation := e.continuation.filter fun l => l.gap?.map (·.1) != some "ISS-0156" } },
      "Concrete.Slice0EndToEnd.checkedLLVMSpine: missing gap ISS-0156 (source -> modules)"),
    ("another backend's gap",
      { base with chains := editChain lcbChecked fun e =>
          { e with continuation := e.continuation ++
            [⟨.source, .image, .gap "ISS-0156" ``Concrete.Premises.LLVMSourceToModules⟩] } },
      "Concrete.Slice0EndToEnd.checkedLCBSpine: unregistered gap ISS-0156"),
    ("P_print as an image-to-source premise link on an LCB chain (Codex's probe)",
      { base with chains := editChain lcbChecked fun e =>
          { e with continuation := e.continuation ++
            [⟨.image, .source, .premise "P_print" ``Concrete.Premises.P_registered_print⟩] } },
      "Concrete.Slice0EndToEnd.checkedLCBSpine: premise link P_print: the catalog does not apply it on lcb"),
    ("P_print as an image-to-source premise link on an LLVM chain, where the catalog applies it",
      { base with chains := editChain llvmChecked fun e =>
          { e with continuation := e.continuation ++
            [⟨.image, .source, .premise "P_print" ``Concrete.Premises.P_registered_print⟩] } },
      "Concrete.Slice0EndToEnd.checkedLLVMSpine: premise link P_print at llvm image -> source is no allowed native premise link")]
  for (what, inputs, diagnostic) in controls do
    let .error message ← check inputs
      | throwError "theorem chain accepted {what}"
    unless (message.splitOn diagnostic).length > 1 do
      throwError "theorem chain control {what}: expected {diagnostic}, got {message}"
    IO.println s!"ok   control: the theorem chain rejects {what}"
  -- The run the continuation is stated over must bind the bundle's run. A field-for-field copy of
  -- the registered run passes through its own constructor; the copy with only `ran` loosened fails.
  if let .error message ← checkNativeRun ``TheoremChainControls.ExactCopyRun then
    throwError "theorem chain baseline: a field-for-field copy of the run fails: {message}"
  let .error message ← checkNativeRun ``TheoremChainControls.LooseRun
    | throwError "theorem chain accepted a continuation run that does not bind the bundle's run"
  unless (message.splitOn "TheoremChainControls.LooseRun: at lcb its run is not the successful run").length > 1 do
    throwError "theorem chain control a loose run: got {message}"
  IO.println "ok   control: the theorem chain rejects a continuation run that does not bind the bundle's run"
  -- The production semantic-binder audit rejects a caller-selected decoder in a statement over
  -- the registered bundle.
  let .error message ← checkBinders (← bundles base) [``TheoremChainControls.PlantedBinderStatement]
    | throwError "theorem chain accepted an open semantic binder"
  unless (message.splitOn "open semantic binder decode").length > 1 do
    throwError "theorem chain control an open semantic binder: got {message}"
  IO.println "ok   control: the theorem chain rejects an open semantic binder in a production statement"
  -- The binder audit itself rejects the caller-selected decoder in the LLVM root and statement
  -- (the full gate refuses that statement earlier, at the root contract).
  let .error message ← checkBinders (← bundles base)
      [``TheoremChainControls.openDecoderRealizes, ``TheoremChainControls.OpenDecoderLLVMRealizes]
    | throwError "theorem chain accepted an open decoder in an LLVM root"
  unless (message.splitOn "TheoremChainControls.openDecoderRealizes: open semantic binder decode").length > 1 do
    throwError "theorem chain control an open decoder in an LLVM root: got {message}"
  IO.println "ok   control: the theorem chain's binder audit rejects a caller-selected decoder in an LLVM root"
  -- A successful-run equation admits only a sealed refusal type as its error type.
  for control in [``TheoremChainControls.DecoderErrorRun, ``TheoremChainControls.SubtypeErrorRun] do
    let .error message ← checkBinders (← bundles base) [control]
      | throwError "theorem chain accepted a run equation over {control}'s error type"
    unless (message.splitOn s!"{control}: open semantic binder eqType").length > 1 do
      throwError "theorem chain control {control}: got {message}"
    IO.println s!"ok   control: the theorem chain rejects a run equation whose error type is no refusal ({control})"
  IO.println "ok   theorem chain: every registered route and backend derives its theorem from its ordered witness"

/-! ## Ill-typed witnesses

A reordered pair and a weakened contract do not elaborate as witnesses of the lowering suffix.
Each is checked against the unmutated suffix in the same harness, which must elaborate, and
must fail with its own diagnostic. -/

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
      coverage := Concrete.Premises.coverageOf chains }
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
  -- The second registration's gaps are instantiated at its own bundle and run: a gap statement
  -- bound to the production bundle is refused there.
  let decliningKey : Concrete.Driver.InstanceKey := ⟨slice0, .lcb, .checked⟩
  let reused := second.chains.map fun e => if e.key != decliningKey then e else
    { e with continuation := e.continuation.map fun l =>
        if l.gap? == some ("ISS-0159", ``Concrete.Premises.LCBImageGap) then
          l.restate ``TheoremChainControls.productionBoundGap else l }
  let expectedReuse := s!"{``ConcreteChecks.StageInterfaces.SecondInstanceControl.decliningSpine}: widened gap ISS-0159: TheoremChainControls.productionBoundGap at slice 0 lcb checked is not its pinned contract"
  match ← check { second with chains := reused } with
  | .ok () => throwError "control: the theorem chain accepted a second registration's gap bound to the production bundle"
  | .error message =>
    unless message == expectedReuse do
      throwError s!"control: the production-bound gap failed elsewhere: {message}"
  IO.println "ok   control: the theorem chain rejects a second registration's gap bound to the production bundle"

/-- Elaborate a witness of the lowering suffix, returning its error message, if any. -/
private def elabWitness (stx : TermElabM Syntax) : TermElabM (Option String) := do
  try
    let _ ← withoutErrToSorry (elabTermAndSynthesize (← stx) none)
    return none
  catch e => return some (← e.toMessageData.toString)

#eval show CommandElabM Unit from liftTermElabM do
  let baseline ← elabWitness `(term|
    (show SlotChainProof (Concrete.Slice0EndToEnd.passes
        (Concrete.Slice0EndToEnd.LCBProfile .x86_64Linux 1 1 1)) loweringSlots from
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
        (Concrete.Slice0EndToEnd.LCBProfile .x86_64Linux 1 1 1)) loweringSlots from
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
        (Concrete.Slice0EndToEnd.LCBProfile .x86_64Linux 1 1 1)) loweringSlots from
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
  -- Continuation endpoints are typed by the backend's artifacts: the module pair is an LLVM
  -- endpoint, so an LCB link cannot name it.
  let llvmLink ← elabWitness `(term|
    (⟨.source, .modules, .gap "ISS-0156" ``Concrete.Premises.LLVMSourceToModules⟩ :
      Concrete.Driver.AnyLink .llvm))
  if let some message := llvmLink then
    throwError "theorem chain baseline: an LLVM link to the module pair does not elaborate: {message}"
  match ← elabWitness `(term|
      (⟨.source, .modules, .gap "ISS-0156" ``Concrete.Premises.LLVMSourceToModules⟩ :
        Concrete.Driver.AnyLink .lcb)) with
  | none => throwError "theorem chain accepted an LCB link to the module pair"
  | some message =>
    unless (message.splitOn "NativePoint.modules").length > 1 do
      throwError "theorem chain control an LCB link to the module pair: got {message}"
  IO.println "ok   control: an LCB continuation link cannot name the LLVM module pair"
