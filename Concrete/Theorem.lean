import Concrete.PremiseCatalog
import Concrete.Stages
import Concrete.Backend.ProvisionalRuntime
import Concrete.Backend.ProvisionalObservation
import LeanCompilerBackend.Verified.BuildIdentity

namespace Concrete.ImageTheorem

open Contracts ConcreteSpec.Transition Backend
open ConcreteSpec.StageInterface.SurfacePreparation (Purpose Scope)
open LeanCompilerBackend.Verified
open ConcreteSpec.Surface0 (Token Derives Lexes Program Expr Span Binding BinderLegal checkBody)

/-- Conformance uses the same static checker as the registered Core entry. -/
def ConformanceStatic (core : Elab.Output) : Prop :=
  (ConcreteSpec.checkProgramWith .runtime (Core.toCore core.program)).isOk = true

/-- The overflow's Core site is the position of the trapping statement. Its lexical operation is
found by binder, and the selected residual layout determines its runtime index. The
empty-evidence Core execution uses every origin in the layout. -/
private def coreEvaluationWith (layout : List Elab.SourceSite)
    (input : String × Elab.Output) (fuel : Nat) : Evaluation :=
  let (path, core) := input
  let program := Core.toCore core.program
  match Core.run program fuel with
  | .done (.returned status) => .finished (.returned (UInt8.ofNat status.val) ByteArray.empty)
  | .outOfFuel => .running
  | .done (.trapped .overflow ⟨index⟩) => Id.run do
    let some stmt := core.program.body[index]? | return .stuck
    let some (id, origin) := layout.zipIdx.findSome? (fun (site, id) =>
      if site.binding == stmt.x then some (id, site.operator) else none) | return .stuck
    return .finished (trapObservation ⟨.arithmeticOverflow, ⟨id⟩,
      ⟨origin.start, origin.stop⟩, ⟨path, origin.line, origin.column⟩⟩)
  | .done (.trapped _ _) | .stuck _ => .stuck

private def coreEvaluation (input : String × Elab.Output) (fuel : Nat) : Evaluation :=
  coreEvaluationWith input.2.sites input fuel

def coreSemantics : Semantics (String × Elab.Output) :=
  evaluatorSemantics coreEvaluation

/-- The unchecked Core observation looks up precisely the first source operator that traps: the
Core outcome carries its statement's position, and the prepared addition's binding identity
selects its layout entry. -/
theorem sourceTrap_coreObservation {ast : Program} {core : Elab.Output} {operator : Span}
    (path : String) (prepared : Admission.prepareParsed .eligibility ast = .ok core)
    (trapped : ConcreteSpec.Slice0Source.run ast =
      .error (.trap .arithmeticOverflow operator)) :
    ∃ id, coreSemantics.observes (path, core)
      (trapObservation ⟨.arithmeticOverflow, ⟨id⟩, ⟨operator.start, operator.stop⟩,
        ⟨path, operator.line, operator.column⟩⟩) := by
  have ⟨fresh, origins⟩ := (Admission.prepareParsed_elaborates prepared).originWellFormed
  obtain ⟨p, prep, rfl⟩ := Admission.prepareParsed_payload prepared
  obtain ⟨index, binding, row, span, ⟨lhs, rhs, addition⟩, first, earlier⟩ :=
    ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface0_firstTrap ast .eligibility prep trapped
  let out := Elab.LocatedOutput.erase p
  let program := Core.toCore out.program
  have bodyRow : out.program.body[index]? = some binding.statement := by
    change (p.bindings.map (·.statement))[index]? = _
    rw [List.getElem?_map, row]
    rfl
  let getSite (p : Elab.SourceSite × Nat) : Option (Nat × Span) :=
    if p.1.binding == binding.statement.x then some (p.2, p.1.operator) else none
  let site : Elab.SourceSite := ⟨binding.statement.x, binding.operationSpan⟩
  have present : site ∈ out.sites := by
    unfold out Elab.LocatedOutput.erase
    exact List.mem_filterMap.mpr ⟨binding, List.mem_of_getElem? row, by simp [addition, site]⟩
  have unique : (out.sites.map (·.binding)).Nodup := by
    rw [origins]
    unfold additionBinders
    -- The addition binders form a sublist of all the fresh binders.
    apply List.Nodup.sublist _ fresh
    induction out.program.body with
    | nil => exact .slnil
    | cons b bs ih =>
      cases h : b.e with
      | atom => simpa only [List.filterMap_cons, h, List.map_cons] using List.Sublist.cons b.x ih
      | add => simpa only [List.filterMap_cons, h, List.map_cons] using List.Sublist.cons_cons b.x ih
  obtain ⟨id, siteIndex⟩ := List.mem_iff_getElem?.mp present
  have atIndex : (site, id) ∈ out.sites.zipIdx := List.mk_mem_zipIdx_iff_getElem?.mpr siteIndex
  have found : ∃ found, out.sites.zipIdx.findSome? getSite = some found := by
    cases h : out.sites.zipIdx.findSome? getSite with
    | some found => exact ⟨found, rfl⟩
    | none =>
      have impossible := List.findSome?_eq_none_iff.mp h _ atIndex
      simp [getSite, site] at impossible
  obtain ⟨⟨j, located⟩, picked⟩ := found
  obtain ⟨⟨candidate, k⟩, member, result⟩ := List.exists_of_findSome?_eq_some picked
  have selects : candidate.binding = binding.statement.x ∧ k = j ∧ candidate.operator = located := by
    simpa [getSite, beq_iff_eq, ite_eq_left_iff] using result
  obtain ⟨binder, rfl, rfl⟩ := selects
  have sameIndex : k = id := by
    have atK := List.mk_mem_zipIdx_iff_getElem?.mp member
    apply unique.eq_of_getElem?_eq (by simpa using (List.getElem?_eq_some_iff.mp atK).1)
    simp only [List.getElem?_map, atK, siteIndex, Option.map_some, binder]
    rfl
  have sameSite : candidate = site :=
    Option.some.inj ((List.mk_mem_zipIdx_iff_getElem?.mp member).symm.trans
      (by simpa only [sameIndex] using siteIndex))
  have steps : ∀ fuel ≤ index + 1,
      Steps (coreSemantics.step (path, out)) (0 : Nat) fuel := by
    intro fuel
    induction fuel with
    | zero => intro _; exact .nil _
    | succ fuel ih =>
      intro le
      refine (ih (Nat.le_of_succ_le le)).append (.cons ⟨?_, rfl⟩ (.nil _))
      change coreEvaluation (path, out) fuel = .running
      unfold coreEvaluation coreEvaluationWith
      dsimp only
      have running : Core.run program fuel = .outOfFuel := earlier fuel (Nat.le_of_succ_le_succ le)
      rw [running]
  refine ⟨k, index + 1, ⟨(0 : Nat), rfl, steps _ (Nat.le_refl _)⟩, ?_⟩
  change coreEvaluation (path, out) (index + 1) = .finished _
  unfold coreEvaluation coreEvaluationWith
  dsimp only
  rw [show Core.run program (index + 1) = .done (.trapped .overflow ⟨index⟩) from first]
  change out.sites.zipIdx.findSome? (fun pair =>
    if pair.1.binding == binding.statement.x then some (pair.2, pair.1.operator) else none) =
      _ at picked
  simp only [bodyRow, picked, sameSite, show site.operator = operator from span]
  rfl

/-- The source at `a` observes something and never diverges. -/
def SourceTerminates {A : Type} (source : Semantics A) (a : A) : Prop :=
  (∃ o, source.observes a o) ∧ (∀ run, ¬ source.diverges a run)

def LexerContract : EdgeContract
    (Graph fun (input : ByteArray × ConcreteSpec.Core.FileId) => Lex.lex input.1 input.2) where
  kind := .directProof
  inputInvariant := fun _ => True
  outputInvariant := fun tokens => ∃ bytes fileId, Lexes bytes tokens fileId
  correspondence := fun (bytes, fileId) tokens => Lexes bytes tokens fileId

def ParserContract : EdgeContract
    (fun tokens ast => ∃ stream : ConcreteSpec.StageInterface.TokenStream,
      stream.source.slice = ConcreteSpec.StageInterface.slice0 ∧
      Parse.surfaceTokens stream = tokens ∧
      Graph Parse.parseStream stream ast) where
  kind := .directProof
  inputInvariant := LexerContract.outputInvariant
  outputInvariant := fun ast => ∃ tokens, Derives tokens ast
  correspondence := Derives


def ElaborationContract (purpose : Purpose) : EdgeContract (Graph (Admission.prepareParsed purpose)) where
  kind := .directProof
  inputInvariant := ParserContract.outputInvariant
  outputInvariant := OriginWellFormed
  correspondence := fun ast out =>
    Elaborates purpose ast out ∧
      ConcreteSpec.Slice0Source.run ast =
        ConcreteSpec.StageInterface.SurfacePreparation.runLocated out.located

theorem ElaborationContract.sound (purpose : Purpose) : (ElaborationContract purpose).sound := by
  intro ast out prepared _
  have shape := Admission.prepareParsed_elaborates prepared
  exact ⟨shape.originWellFormed, shape, Admission.prepareParsed_preservesLocated prepared⟩

/-- The in-process LCB dispatcher selects its lowering path by target. -/
def lcbPath : LCB.Target → LoweringPath
  | .aarch64Macos => .lcbVerified
  | .x86_64Linux | .aarch64Linux => .lcbCompatibility

/-- Tool slots distinguish invocations even when the same binary serves several roles. -/
inductive ToolRole where
  | llvmComponentObject | llvmLauncherObject | runtimeLowering | bodyAssembler | runtimeAssembler | linker
  deriving DecidableEq, Repr

structure ToolInvocation where
  role : ToolRole
  tool : String
  revision : String
  arguments : List String
  deriving DecidableEq, Repr

/-- The versioned profile a certificate records: the target, the BIR frame-slot and image stack
bounds, the effective SSA work limit in checker ticks (`budgets.ssa-work-ticks` in
`Concrete.toml`, or its default when absent), and the tool invocations. -/
structure Profile where
  target : LCB.Target
  maxBIRSlots : Nat
  maxImageStackBytes : Nat
  maxSSAWork : Nat
  tools : List ToolInvocation
  deriving DecidableEq, Repr

/-- The build identity check compares this kernel-reducible pin to Lake's declared
and resolved revisions. Handoffs also check the imported backend compiler identity. -/
def pinnedLCBRevision : Option String :=
  some "add88486a8582c48ee64f6e4a5814da4b6bc72d6"

def Profile.invocation (profile : Profile) (role : ToolRole) (pin : ToolInvocation) : Prop :=
  profile.tools.filter (·.role == role) = [pin]

/-- The resolver identifies the exact executable bytes for a tool invocation. -/
abbrev ToolResolver := ToolInvocation → Option ByteArray

/-- Each handoff attests an invocation of the resolved executable on the given inputs. -/
structure NativeTools where
  llvmObject : ToolInvocation → ByteArray → ByteArray → ByteArray → Prop
  runtimeLowering : ToolInvocation → ByteArray → ByteArray → ByteArray → Prop
  assemble : ToolInvocation → ByteArray → ByteArray → ByteArray → Prop
  link : ToolInvocation → ByteArray → List ByteArray → List ByteArray → ByteArray → Prop

/-- Resource and environment predicates for a verifier's selected profile. -/
structure ExecutionPolicy (Env : Type) where
  stackAdequate : Profile → ByteArray → Env → Nat → Prop
  launchAdmitted : Profile → ByteArray → Env → Prop
  osLive : Profile → ByteArray → Env → Prop
  stderrAndExitAvailable : Profile → ByteArray → Env → Prop

/-- Independently specified platform image semantics. The decoder is indexed by the
target and consumes the exact final image, including entry and relocation information.
The machine starts from the decoded image and the actual launch environment. The stack demand is
the number of bytes below the entry stack pointer the image's executions may use, determined from
the exact image bytes by the target's image checker (for aarch64-linux `Arm64Check.stackDemand`,
the window of the certificate the checker computes from the bytes, when `Arm64Check.check` accepts
it), never chosen by a claim's
witness; `none` when the checker establishes no demand for the bytes. -/
structure TargetReference (Env : Type) (_target : LCB.Target) where
  process : Semantics (ByteArray × Env)
  Image : Type
  decode : ByteArray → Option Image
  /-- The target's machine model; catalog premise `P_isa` states that it agrees with the ISA and
  the hardware. For aarch64-linux the ISA part is the dedicated premise `P_isa_aarch64`, stated at
  the vendored model it qualifies (`Concrete.NativeImage.Arm64Fidelity`). `nativeReference`
  registers a machine for aarch64-linux only (`Concrete.NativeImage.Arm64ProcessLink.machine`, over
  `Arm64Svc.Step`); the other targets register none. -/
  machine : Semantics (Option Image × Env)
  stackDemand : ByteArray → Option Nat

def TargetReference.decodedProcess {Env : Type} {target : LCB.Target} (platform : TargetReference Env target) :
    Semantics (ByteArray × Env) :=
  platform.machine.onInput fun (image, env) => (platform.decode image, env)

/-- The verifier's registration for one target: its launch environment type, its reference
(process semantics, decoder, decoded machine and stack demand) and the execution policy whose
resource and environment judgments the target's image claims are stated under. -/
structure RegisteredReference (target : LCB.Target) where
  Env : Type
  reference : TargetReference Env target
  policy : ExecutionPolicy Env

abbrev NativeReferenceRegistry :=
  (target : LCB.Target) → Option (RegisteredReference target)

/-- Native semantic interfaces indexed by the exact image, target and environment. The
intermediate views let linker, loader, runtime and trap rendering discharge distinct claims.
Each view projects to the common observation at its boundary. -/
structure NativeModels (Env : Type) (profile : Profile)
    (platform : TargetReference Env profile.target) where
  llvmModule : Semantics (ByteArray × ByteArray)
  llvmWellFormed : ByteArray × ByteArray → Prop
  lcbBodyAssembly : Semantics (ByteArray × ByteArray)
  lcbAssembly : Semantics (ByteArray × ByteArray)
  objectOperands : Semantics (List ByteArray)
  objects : Semantics (List ByteArray)
  linked : Semantics ByteArray
  loaded : Semantics (ByteArray × Env)
  runtime : Semantics (ByteArray × Env)
  stackAdequate : ByteArray → Env → Nat → Prop
  launchAdmitted : ByteArray → Env → Prop
  osLive : ByteArray → Env → Prop
  /-- The launch environment permits all required stderr writes and exit, including progress
  through short writes. The rendering edge specifies which bytes the run observes. -/
  stderrAndExitAvailable : ByteArray → Env → Prop

def NativeModels.process {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target} (_n : NativeModels Env profile platform) : Semantics (ByteArray × Env) :=
  platform.process

/-- The native boundary uses the verifier’s resource and environment judgments. -/
def ExecutionPolicy.Anchors {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target}
    (policy : ExecutionPolicy Env) (n : NativeModels Env profile platform) : Prop :=
  n.stackAdequate = policy.stackAdequate profile ∧
  n.launchAdmitted = policy.launchAdmitted profile ∧ n.osLive = policy.osLive profile ∧
  n.stderrAndExitAvailable = policy.stderrAndExitAvailable profile

/-- Stack adequacy for a stack demand of `stack` bytes (startup and runtime frames included)
and launch admission: the finite-prefix safety conditions at that demand. -/
def LaunchReadyAt {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (image : ByteArray) (env : Env) (stack : Nat) : Prop :=
  n.stackAdequate image env stack ∧ n.launchAdmitted image env

/-- The launch conditions: the launch provides the image's stack demand
(`TargetReference.stackDemand`, determined from the exact image bytes by the target's checker) and
is admitted. An image without a demand has no ready launch. The profile's byte bound is not a
readiness condition: it bounds the demand separately (`ImageStackAdequate`,
`Certificate.ImageClaim.proposition`). -/
def LaunchReady {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (image : ByteArray) (env : Env) : Prop :=
  ∃ stack, platform.stackDemand image = some stack ∧ LaunchReadyAt n image env stack

/-- The proposition of catalog premise `P_image_stack`: the image's stack demand
(`TargetReference.stackDemand`, determined from the exact image bytes by the target's checker) is
within the profile's byte bound, and every launch environment the OS admits for the exact image
provides it. It is false for an image with no demand, and for an image whose demand is positive
when some admitted launch provisions no stack (`ConcreteChecks.NativeImage.ImageClaims`). -/
def ImageStackAdequate {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (image : ByteArray) : Prop :=
  ∃ stack, platform.stackDemand image = some stack ∧ stack ≤ profile.maxImageStackBytes ∧
    ∀ env, n.launchAdmitted image env → n.stackAdequate image env stack

/-- Maximal execution at a stack demand also requires OS liveness and progress through stderr
writes and exit. -/
def RunReadyAt {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (image : ByteArray) (env : Env) (stack : Nat) : Prop :=
  LaunchReadyAt n image env stack ∧ n.osLive image env ∧ n.stderrAndExitAvailable image env

/-- The run conditions: the launch conditions at the image's stack demand, OS liveness, and
progress through stderr writes and exit. -/
def RunReady {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (image : ByteArray) (env : Env) : Prop :=
  LaunchReady n image env ∧ n.osLive image env ∧ n.stderrAndExitAvailable image env

/-- At the image's demand, the run conditions are those at that demand. -/
theorem runReady_iff {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target}
    {n : NativeModels Env profile platform} {image : ByteArray} {env : Env} {stack : Nat}
    (demand : platform.stackDemand image = some stack) :
    RunReady n image env ↔ RunReadyAt n image env stack := by
  constructor
  · rintro ⟨⟨stack', demand', ready⟩, live, available⟩
    cases demand.symm.trans demand'
    exact ⟨ready, live, available⟩
  · rintro ⟨ready, live, available⟩
    exact ⟨⟨stack, demand, ready⟩, live, available⟩

/-- At the image's demand, the launch conditions are those at that demand. -/
theorem launchReady_iff {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target}
    {n : NativeModels Env profile platform} {image : ByteArray} {env : Env} {stack : Nat}
    (demand : platform.stackDemand image = some stack) :
    LaunchReady n image env ↔ LaunchReadyAt n image env stack := by
  constructor
  · rintro ⟨stack', demand', ready⟩
    cases demand.symm.trans demand'
    exact ready
  · exact fun ready => ⟨stack, demand, ready⟩

/-- Native models whose resource and environment judgments are the policy's, with the intermediate
views of `views`. -/
def ExecutionPolicy.models {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target}
    (policy : ExecutionPolicy Env) (views : NativeModels Env profile platform) :
    NativeModels Env profile platform :=
  { views with
    stackAdequate := policy.stackAdequate profile
    launchAdmitted := policy.launchAdmitted profile
    osLive := policy.osLive profile
    stderrAndExitAvailable := policy.stderrAndExitAvailable profile }

theorem ExecutionPolicy.models_anchored {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (policy : ExecutionPolicy Env)
    (views : NativeModels Env profile platform) : policy.Anchors (policy.models views) :=
  ⟨rfl, rfl, rfl, rfl⟩

/-- Shared shape of the residual image premises. These premises apply separately to each backend
and each artifact, with exact linker inputs and image bytes. Liveness supplies an observation
when finite-prefix safety and absence of target divergence have been established. -/
structure ImagePremises {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (inputs : List ByteArray) (image : ByteArray) : Prop where
  linker : Refines n.objects n.linked inputs image
  decoder : ∀ env, LaunchReady n image env →
    (∃ decoded, platform.decode image = some decoded) ∧
    PrefixSafety platform.decodedProcess n.process (image, env) (image, env)
  decodedExecution : ∀ env, RunReady n image env →
    MaximalRefinement platform.decodedProcess n.process (image, env) (image, env)
  decodedLiveness : ∀ env, RunReady n image env →
    (∃ o, platform.decodedProcess.observes (image, env) o) →
    ∃ o, n.process.observes (image, env) o
  loader : ∀ env, LaunchReady n image env → Refines n.linked n.loaded image (image, env)
  runtimeSafety : ∀ env, LaunchReady n image env →
    PrefixSafety n.loaded n.runtime (image, env) (image, env)
  trapRenderingSafety : ∀ env, LaunchReady n image env →
    PrefixSafety n.runtime platform.decodedProcess (image, env) (image, env)
  runtime : ∀ env, RunReady n image env →
    MaximalRefinement n.loaded n.runtime (image, env) (image, env)
  trapRendering : ∀ env, RunReady n image env →
    MaximalRefinement n.runtime platform.decodedProcess (image, env) (image, env)
  liveness : ∀ env, RunReady n image env → PrefixSafety n.linked platform.decodedProcess image (image, env) →
    (¬ ∃ run, platform.decodedProcess.diverges (image, env) run) →
    ∃ o, platform.decodedProcess.observes (image, env) o

/-- The permitted image behaviors are anchored to the source semantics `source` at `a`, for
launches that provide a stack demand of `stack` bytes. Environment premises control progress
through short writes and exit. -/
def ImageCorrect {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) {A : Type} (source : Semantics A) (a : A)
    (image : ByteArray) (stack : Nat) : Prop :=
  (∀ env, LaunchReadyAt n image env stack → PrefixSafety source n.process a (image, env)) ∧
  (∀ env, RunReadyAt n image env stack → MaximalRefinement source n.process a (image, env)) ∧
  (SourceTerminates source a → ∀ env, RunReadyAt n image env stack →
    ∃ o, n.process.observes (image, env) o)

namespace Sanity

def answerInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/answer.con"
    r#"fn main() -> u8 { return 20 + 22; }"#.toUTF8).toOption.get (by rfl)

private def answerStream : ConcreteSpec.StageInterface.TokenStream :=
  (Lex.lexStream answerInput.stageSource).toOption.get (by rfl)

private def answerAst : Program :=
  ⟨"main", ⟨3, 7, 1, 4, ⟨0⟩⟩,
    [.ret (.add (.integer 20 none ⟨25, 27, 1, 26, ⟨0⟩⟩)
                (.integer 22 none ⟨30, 32, 1, 31, ⟨0⟩⟩)
                ⟨28, 29, 1, 29, ⟨0⟩⟩)
          ⟨18, 33, 1, 19, ⟨0⟩⟩],
    ⟨34, 35, 1, 35, ⟨0⟩⟩⟩

private theorem answerParse : Parse.parseStream answerStream = .ok answerAst :=
  Parse.KernelEval.parseStream_eq_ok_of_sparse (by decide +kernel)

private def answerCoreVal : Elab.Output :=
  (Admission.prepareParsed .admission answerAst).toOption.get (by rfl)

private def answerAdmitted : Admission.Output :=
  (Admission.check answerCoreVal).toOption.get (by rfl)

private def bindingSpan : Span := ⟨0, 1, 1, 1, ⟨0⟩⟩

private def parseBinderExample (source : String) : Except Refusal Program :=
  Parse.parseBytes source.toUTF8

private theorem refusesFirstBinderName (name : String) {ast : Program}
    (hhead : ((checkBody ast.body).toOption.bind fun p => p.1.head?.map Binding.name) = some name)
    (illegal : ¬ BinderLegal [] name) (core : Elab.Output) : ¬ Elaborates .admission ast core := by
  intro h
  obtain ⟨_, _, bindings, _, _, _, _, _, _, checked, lowered, _⟩ := h
  rw [checked] at hhead
  cases lowered with
  | nil => cases hhead
  | atom hlegal _ _ => cases Option.some.inj hhead; exact illegal hlegal
  | operation hlegal _ _ _ => cases Option.some.inj hhead; exact illegal hlegal

private theorem refusesDuplicatePair (name : String) {ast : Program}
    (hpair : ((checkBody ast.body).toOption.map fun p => p.1.map Binding.name) = some [name, name])
    (core : Elab.Output) : ¬ Elaborates .admission ast core := by
  intro h
  obtain ⟨_, _, bindings, _, _, _, _, _, _, checked, lowered, _⟩ := h
  rw [checked] at hpair
  have hnames : bindings.map Binding.name = [name, name] := Option.some.inj hpair
  cases bindings with
  | nil => cases hnames
  | cons first rest =>
    cases rest with
    | nil => cases (List.cons.inj hnames).2
    | cons second tail =>
      cases tail with
      | cons _ _ => cases (List.cons.inj (List.cons.inj hnames).2).2
      | nil =>
        have h1 : first.name = name := (List.cons.inj hnames).1
        have h2 : second.name = name := (List.cons.inj (List.cons.inj hnames).2).1
        have member : second.name ∈ [first.name] := by rw [h1, h2]; exact List.Mem.head _
        cases lowered with
        | atom _ _ restLowered => exact restLowered.headLegal.2.2 member
        | operation _ _ _ restLowered => exact restLowered.headLegal.2.2 member

private def wildcardParse :=
  parseBinderExample r#"fn main() -> u8 { let _: u8 = 42; return 1; }"#

private def mainBinderParse :=
  parseBinderExample r#"fn main() -> u8 { let main: u8 = 0; return main; }"#

private def intrinsicBinderParse :=
  parseBinderExample r#"fn main() -> u8 { let discard: u8 = 42; return discard; }"#

private def builtinTypeBinderParse :=
  parseBinderExample r#"fn main() -> u8 { let Option: u8 = 42; return Option; }"#

private def duplicateBinderParse :=
  parseBinderExample r#"fn main() -> u8 { let x: u8 = 1; let x: u8 = 20 + 22; return x; }"#

private def keywordBinderParse :=
  parseBinderExample r#"fn main() -> u8 { let i8: u8 = 42; return i8; }"#

private def cites (result : Except Refusal Program) (rule : ConcreteSpec.Core.RuleId) : Bool :=
  match result with
  | .error e => (e.diagnosticAt rule).isSome
  | .ok _ => false

open ConcreteSpec.Core in
example : keywordBinderParse = .error (.source (.parser .unexpectedToken ⟨22, 24, 1, 23, ⟨0⟩⟩)) ∧
    cites keywordBinderParse ⟨``Slice0Rules.Parsed, 1⟩ = true ∧
    cites keywordBinderParse ⟨``Slice0Rules.Lexed, 2⟩ = false := by
  have hk : keywordBinderParse = .error (.source (.parser .unexpectedToken ⟨22, 24, 1, 23, ⟨0⟩⟩)) :=
    Parse.KernelEval.parseBytes_eq_error_of_sparse (by decide +kernel)
  refine ⟨hk, ?_, ?_⟩ <;> (rw [hk]; decide)

open ConcreteSpec.Core in
example : wildcardParse = .error (.source (.parser .outsideProduction ⟨22, 23, 1, 23, ⟨0⟩⟩)) ∧
    cites wildcardParse ⟨``Slice0Rules.AdmittedProduction, 3⟩ = true ∧
    cites wildcardParse ⟨``Slice0Rules.EntryName, 1⟩ = false := by
  have hw : wildcardParse = .error (.source (.parser .outsideProduction ⟨22, 23, 1, 23, ⟨0⟩⟩)) :=
    Parse.KernelEval.parseBytes_eq_error_of_sparse (by decide +kernel)
  refine ⟨hw, ?_, ?_⟩ <;> (rw [hw]; decide)

-- The shared classification requires a complete parse.
example : parseBinderExample r#"fn main() -> u8 { let _: u8 = 42; return _; }"# =
    .error (.source (.parser .unexpectedToken ⟨41, 42, 1, 42, ⟨0⟩⟩)) :=
  Parse.KernelEval.parseBytes_eq_error_of_sparse (by decide +kernel)

open ConcreteSpec.Core in
example :
    let result := parseBinderExample r#"fn main() -> u8 { return 0xff; }"#
    result = .error (.source (.parser .nonDecimal ⟨25, 29, 1, 26, ⟨0⟩⟩)) ∧
      cites result ⟨``Slice0Rules.DecimalLiteral, 1⟩ = true ∧
      cites result ⟨``Slice0Rules.AdmittedProduction, 3⟩ = false := by
  have hr : parseBinderExample r#"fn main() -> u8 { return 0xff; }"# =
      .error (.source (.parser .nonDecimal ⟨25, 29, 1, 26, ⟨0⟩⟩)) :=
    Parse.KernelEval.parseBytes_eq_error_of_sparse (by decide +kernel)
  refine ⟨hr, ?_, ?_⟩ <;> (rw [hr]; decide)

-- The complete refusal parse selects the first violation when both rules apply.
example : parseBinderExample r#"fn main() -> u8 { return 0xff * 1; }"# =
    .error (.source (.parser .nonDecimal ⟨25, 29, 1, 26, ⟨0⟩⟩)) ∧
    parseBinderExample r#"fn main() -> u8 { return 1 * 0xff; }"# =
    .error (.source (.parser .outsideProduction ⟨27, 28, 1, 28, ⟨0⟩⟩)) :=
  ⟨Parse.KernelEval.parseBytes_eq_error_of_sparse (by decide +kernel),
   Parse.KernelEval.parseBytes_eq_error_of_sparse (by decide +kernel)⟩

example : parseBinderExample r#"fn main() -> u8 { return 42; } 42"# =
    .error (.source (.parser .trailingTokens ⟨31, 33, 1, 32, ⟨0⟩⟩)) :=
  Parse.KernelEval.parseBytes_eq_error_of_sparse (by decide +kernel)

example : parseBinderExample (r"fn main() -> u8 {" ++ "\r\n  ") =
    .error (.source (.parser .unexpectedEnd ⟨21, 21, 2, 3, ⟨0⟩⟩)) :=
  Parse.KernelEval.parseBytes_eq_error_of_sparse (by decide +kernel)

-- A parser token advertising either payload-bearing terminal must supply its value.
example (t : ConcreteSpec.Surface0.TokenValue) (ident : t.kind = .ident) : ∃ name, t = .name name := by
  cases t with
  | fixed k plain => exact False.elim (plain.1 ident)
  | name n => exact ⟨n, rfl⟩
  | integer => cases ident

example (t : ConcreteSpec.Surface0.TokenValue) (integer : t.kind = .integer) : ∃ n r suff, t = .integer n r suff := by
  cases t with
  | fixed k plain => exact False.elim (plain.2 integer)
  | name => cases integer
  | integer => exact ⟨_, _, _, rfl⟩

-- The certified `sliceParser slice0` never exhausts fuel (`sliceParser_nonExhausted`)
-- and every accepted Slice 0 CST decodes (`earlyParser_slice0_decodes`), so the driver's
-- `.error none` fallback branch in `Parse.parseStreamFor` is unreachable on every Slice 0 stream.
open ConcreteSpec.StageGrammar ConcreteSpec.StageInterface in
example (stream : TokenStream) (hslice : stream.source.slice = slice0) :
    Parse.parseStreamWithRefusal stream ≠ .error none ∧
    ((∃ prog, Parse.parseStream stream = .ok prog ∧ Derives (Parse.surfaceTokens stream) prog) ∨
     (∃ refusal, ((sliceParser slice0).run stream.parserView).2 = some (.error refusal) ∧
       Parse.parseStream stream = .error (Refusal.ofParseRefusal refusal))) :=
  ⟨Parse.parseStreamWithRefusal_ne_error_none stream hslice,
   Parse.parseStream_exhaustive stream hslice⟩

example : ∃ ast, mainBinderParse = .ok ast ∧
    Admission.prepareParsed .admission ast = .error (.source (.surface (.reservedBinder "main" ⟨22, 26, 1, 23, ⟨0⟩⟩))) ∧
    ∀ core, ¬ Elaborates .admission ast core := by
  have hok := (Parse.KernelEval.parseBytes_eq_sparse
    r#"fn main() -> u8 { let main: u8 = 0; return main; }"#.toUTF8).trans
    (Parse.KernelEval.ok_of_isOk (by decide +kernel))
  refine ⟨_, hok, Parse.KernelEval.eq_error_of_exceptError (by decide +kernel),
    refusesFirstBinderName "main" (by decide +kernel) (by decide)⟩

example : ∃ ast, intrinsicBinderParse = .ok ast ∧
    Admission.prepareParsed .admission ast = .error (.source (.surface (.reservedBinder "discard" ⟨22, 29, 1, 23, ⟨0⟩⟩))) ∧
    ∀ core, ¬ Elaborates .admission ast core := by
  have hok := (Parse.KernelEval.parseBytes_eq_sparse
    r#"fn main() -> u8 { let discard: u8 = 42; return discard; }"#.toUTF8).trans
    (Parse.KernelEval.ok_of_isOk (by decide +kernel))
  refine ⟨_, hok, Parse.KernelEval.eq_error_of_exceptError (by decide +kernel),
    refusesFirstBinderName "discard" (by decide +kernel) (by decide)⟩

example : ∃ ast, builtinTypeBinderParse = .ok ast ∧
    Admission.prepareParsed .admission ast = .error (.source (.surface (.reservedBinder "Option" ⟨22, 28, 1, 23, ⟨0⟩⟩))) ∧
    ∀ core, ¬ Elaborates .admission ast core := by
  have hok := (Parse.KernelEval.parseBytes_eq_sparse
    r#"fn main() -> u8 { let Option: u8 = 42; return Option; }"#.toUTF8).trans
    (Parse.KernelEval.ok_of_isOk (by decide +kernel))
  refine ⟨_, hok, Parse.KernelEval.eq_error_of_exceptError (by decide +kernel),
    refusesFirstBinderName "Option" (by decide +kernel) (by decide)⟩

example : ∃ ast, duplicateBinderParse = .ok ast ∧
    Admission.prepareParsed .admission ast = .error (.source (.surface (.duplicateBinder "x" ⟨37, 38, 1, 38, ⟨0⟩⟩))) ∧
    ∀ core, ¬ Elaborates .admission ast core := by
  have hok := (Parse.KernelEval.parseBytes_eq_sparse
    r#"fn main() -> u8 { let x: u8 = 1; let x: u8 = 20 + 22; return x; }"#.toUTF8).trans
    (Parse.KernelEval.ok_of_isOk (by decide +kernel))
  refine ⟨_, hok, Parse.KernelEval.eq_error_of_exceptError (by decide +kernel),
    refusesDuplicatePair "x" (by decide +kernel)⟩

example :
    ElaboratesBindings .admission [] [⟨"x", bindingSpan, .integer 1 none bindingSpan⟩]
      [("x", ⟨0⟩)] [⟨⟨0⟩, .atom (.lit 1)⟩] [] :=
  .atom (show BinderLegal [] "x" by decide) (.integer 1 _ rfl) (.nil _)

def exit42 : Observation := .returned 42 ByteArray.empty

/-- An exact terminal observation supplies a safe prefix and admits its identity extension. -/
theorem returnAtTwo {A : Type} {evaluate : A → Nat → Evaluation}
    {a : A} {o : Observation} (h0 : evaluate a 0 = .running) (h1 : evaluate a 1 = .running)
    (h2 : evaluate a 2 = .finished o) : (evaluatorSemantics evaluate).observes a o :=
  ⟨(2 : Nat), ⟨(0 : Nat), rfl, .cons ⟨h0, rfl⟩ (.cons ⟨h1, rfl⟩ (.nil (2 : Nat)))⟩, h2⟩

private theorem returnAtOne {A : Type} {evaluate : A → Nat → Evaluation}
    {a : A} {o : Observation} (h0 : evaluate a 0 = .running)
    (h1 : evaluate a 1 = .finished o) : (evaluatorSemantics evaluate).observes a o :=
  ⟨(1 : Nat), ⟨(0 : Nat), rfl, .cons ⟨h0, rfl⟩ (.nil (1 : Nat))⟩, h1⟩

example : coreSemantics.observes (answerInput.path, answerCoreVal) exit42 := by
  with_unfolding_all exact returnAtTwo rfl rfl rfl

example : ¬ ConformanceStatic ⟨⟨[], .lit 256, bindingSpan, bindingSpan⟩, []⟩ := by
  exact Bool.noConfusion

private def overflowInput (comment : String) : Stages.Input :=
  (Stages.Input.load "src/a.con"
    (comment ++ "\n" ++ r#"fn main() -> u8 { return 200 + 56; }"#).toUTF8).toOption.get (by rfl)

private def overflowObservation (path : String) : Observation :=
  .trapped 134 .overflow ⟨⟨0⟩, ⟨path, 2, 30⟩⟩
    (s!"concrete: trap: overflow at {path}:2:30 (site 0)\n".toUTF8)

private def trapInput := overflowInput "// x"

private def trapStream : ConcreteSpec.StageInterface.TokenStream :=
  (Lex.lexStream trapInput.stageSource).toOption.get (by rfl)

private def trapAst : Program :=
  ⟨"main", ⟨8, 12, 2, 4, ⟨0⟩⟩,
    [.ret (.add (.integer 200 none ⟨30, 33, 2, 26, ⟨0⟩⟩)
                (.integer 56 none ⟨36, 38, 2, 32, ⟨0⟩⟩)
                ⟨34, 35, 2, 30, ⟨0⟩⟩)
          ⟨23, 39, 2, 19, ⟨0⟩⟩],
    ⟨40, 41, 2, 36, ⟨0⟩⟩⟩

private theorem trapParse : Parse.parseStream trapStream = .ok trapAst :=
  Parse.KernelEval.parseStream_eq_ok_of_sparse (by decide +kernel)

private def trapCore : Elab.Output :=
  (Admission.prepareParsed .eligibility trapAst).toOption.get (by rfl)

example : Lex.lexStream trapInput.stageSource = .ok trapStream ∧
    Parse.parseStream trapStream = .ok trapAst ∧ ConformanceStatic trapCore ∧
    coreSemantics.observes ("src/a.con", trapCore) (overflowObservation "src/a.con") ∧
    coreSemantics.observes ("src/b.con", trapCore) (overflowObservation "src/b.con") := by
  refine ⟨rfl, trapParse, ?_, ?_, ?_⟩
  · with_unfolding_all rfl
  · with_unfolding_all exact returnAtOne rfl rfl
  · with_unfolding_all exact returnAtOne rfl rfl

example : (Observation.returned 134 ByteArray.empty) ≠ overflowObservation "src/a.con" := by
  with_unfolding_all
    intro h
    cases h

example : ¬ SameInfiniteTrace (E := Event) (fun _ => []) (fun _ => [ProcessEvent.stderr 65]) := by
  with_unfolding_all
    intro same
    obtain ⟨_, suffix, impossible⟩ := (same [ProcessEvent.stderr 65]).mpr ⟨0, [], rfl⟩
    cases impossible

private def samplePin : ToolInvocation :=
  ⟨.llvmComponentObject, "test-clang", "pinned", ["-c", "component.ll", "-o", "component.o"]⟩

private def launcherPin : ToolInvocation :=
  ⟨.llvmLauncherObject, "test-clang", "pinned", ["-c", "launcher.ll", "-o", "launcher.o"]⟩

private def runtimePin : ToolInvocation :=
  ⟨.runtimeLowering, "test-qbe", "pinned", ["-o", "rt.s", "rt.ssa"]⟩

private def bodyAssemblerPin : ToolInvocation :=
  ⟨.bodyAssembler, "test-as", "pinned", ["-c", "body.s", "-o", "body.o"]⟩

private def runtimeAssemblerPin : ToolInvocation :=
  ⟨.runtimeAssembler, "test-as", "pinned", ["-c", "rt.s", "-o", "rt.o"]⟩

private def linkerPin : ToolInvocation :=
  ⟨.linker, "test-ld", "pinned", ["-o", "image"]⟩

def sampleProfile : Profile :=
  ⟨.aarch64Macos, 64, 8388608, 64000000, [samplePin, launcherPin, runtimePin, bodyAssemblerPin, runtimeAssemblerPin, linkerPin]⟩

example : sampleProfile.invocation .llvmComponentObject samplePin := by rfl

example : ¬ sampleProfile.invocation .llvmComponentObject { samplePin with arguments := ["-S"] } := by
  unfold Profile.invocation
  decide

def testResolve : ToolResolver := fun pin => some pin.tool.toUTF8

def testTools : NativeTools where
  llvmObject p binary _ _ := binary = p.tool.toUTF8 ∧ (p = samplePin ∨ p = launcherPin)
  runtimeLowering p binary input output :=
    binary = p.tool.toUTF8 ∧ p = runtimePin ∧ output = input
  assemble p binary _ output := binary = p.tool.toUTF8 ∧
    (p = bodyAssemblerPin ∨ (p = runtimeAssemblerPin ∧ output = ⟨#[4]⟩))
  link p binary inputs resolved output :=
    binary = p.tool.toUTF8 ∧ p = linkerPin ∧ inputs = resolved ∧ inputs.head? = some output

def instant {A : Type} (observe : A → Observation) : Semantics A where
  State := Unit
  initial _ _ := True
  initialized _ := ⟨(), trivial⟩
  step _ _ _ := False
  result a _ o := observe a = o
  terminal _ _ _ _ _ h := h
  safe _ _ := True
  trace a _ := (observe a).events
  permitted _ := runtimePermitted
  resultTrace _ _ _ h := h ▸ Observation.stderr_events _
  traceGrows _ _ _ h := h.elim

theorem instantObserves {A : Type} (f : A → Observation) (a : A) :
    (instant f).observes a (f a) :=
  ⟨(), ⟨(), trivial, .nil ()⟩, rfl⟩

theorem refinementsToInstant {A B : Type} (source : Semantics A) (a : A)
    (f : B → Observation) (b : B)
    (permit : ∀ e ∈ (f b).events, source.permitted a e) (h : ∃ q, source.finite a q ∧ source.safe a q ∧
      source.result a q (f b) ∧ source.trace a q = (f b).events) :
    Refines source (instant f) a b := by
  with_unfolding_all
    obtain ⟨q, hr, hs, ho, ht⟩ := h
    refine ⟨?_, ?_, ?_, ?_⟩
    · intro _ _
      exact ⟨trivial, fun e he => ⟨permit e he, runtimePermitted_all e⟩, q, hr, hs, [], by simpa [instant] using ht.symm⟩
    · intro _ o _ e
      exact ⟨q, hr, e ▸ ho, ht⟩
    · intro run r
      exact (r.2 0).elim
    · intro _ stuck
      exact stuck.2.2 (f b) rfl

theorem instantRefines {A B : Type} (f : A → Observation) (g : B → Observation)
    (a : A) (b : B) (h : f a = g b) : Refines (instant f) (instant g) a b := by
  with_unfolding_all
    apply refinementsToInstant
    · exact fun e _ => runtimePermitted_all e
    · exact ⟨(), ⟨(), trivial, .nil ()⟩, trivial, h, congrArg Observation.events h⟩

def bytecodeObservation (bytes : ByteArray) : Observation :=
  .returned (bytes.data[0]?.getD 0) ByteArray.empty

/-- A test platform with identity loading, immediate, byte-indexed exits and a zero stack demand. -/
def testPlatform (target : LCB.Target) (observe : ByteArray → Observation) :
    TargetReference Unit target where
  process := instant fun (bytes, _) => observe bytes
  Image := ByteArray
  decode := some
  machine := instant fun (bytes, _) => observe (bytes.getD ByteArray.empty)
  stackDemand _ := some 0

def answerImage : ByteArray := ⟨#[42]⟩

private def trapImage : ByteArray := ⟨#[134]⟩

private def trapBytecodeObservation (bytes : ByteArray) : Observation :=
  if bytes.data[0]? == some (134 : UInt8) then overflowObservation "src/a.con"
  else bytecodeObservation bytes

def testReference : TargetReference Unit sampleProfile.target :=
  testPlatform sampleProfile.target trapBytecodeObservation

def testExecutionPolicy : ExecutionPolicy Unit where
  stackAdequate _ _ _ _ := True
  launchAdmitted _ _ _ := True
  osLive _ _ _ := True
  stderrAndExitAvailable _ _ _ := True

/-- Regression tests select their reference by target just as production does. -/
def testRegistry : NativeReferenceRegistry :=
  fun target =>
    if h : target = sampleProfile.target then
      some ⟨Unit, h.symm ▸ testReference, testExecutionPolicy⟩
    else none

/-- The fixture routes the two emitted payloads by a byte where they differ. The
proofs below check those bytes against the actual printer and runtime inputs. -/
def testNative : NativeModels Unit sampleProfile testReference where
  llvmModule := instant fun bytes =>
    trapBytecodeObservation (if bytes.1.data[0]? = some 10 then answerImage else trapImage)
  llvmWellFormed _ := True
  lcbBodyAssembly := instant fun (_, runtime) =>
    trapBytecodeObservation (if runtime.data[6]? = some 98 then answerImage else trapImage)
  lcbAssembly := instant fun (_, runtime) =>
    trapBytecodeObservation (if runtime.data[6]? = some 98 then answerImage else trapImage)
  objectOperands := instant fun inputs => trapBytecodeObservation (inputs.headD ByteArray.empty)
  objects := instant fun inputs => trapBytecodeObservation (inputs.headD ByteArray.empty)
  linked := instant trapBytecodeObservation
  loaded := instant fun (bytes, _) => trapBytecodeObservation bytes
  runtime := instant fun (bytes, _) => trapBytecodeObservation bytes
  stackAdequate _ _ _ := True
  launchAdmitted _ _ := True
  osLive _ _ := True
  stderrAndExitAvailable _ _ := True

theorem testAnchor :
    testExecutionPolicy.Anchors testNative :=
  ⟨rfl, rfl, rfl, rfl⟩

private theorem testImagePremises (image : ByteArray) (rest : List ByteArray) :
    ImagePremises testNative (image :: rest) image where
  linker := instantRefines _ _ _ _ rfl
  decoder env _ := ⟨⟨image, rfl⟩, (instantRefines _ _ (image, env) (image, env) rfl).1⟩
  decodedExecution env _ := (instantRefines _ _ (image, env) (image, env) rfl).2
  decodedLiveness _ _ h := h
  loader env _ := instantRefines _ _ image (image, env) rfl
  runtimeSafety env _ := (instantRefines _ _ (image, env) (image, env) rfl).1
  trapRenderingSafety env _ := (instantRefines _ _ (image, env) (image, env) rfl).1
  runtime env _ := (instantRefines _ _ (image, env) (image, env) rfl).2
  trapRendering env _ := (instantRefines _ _ (image, env) (image, env) rfl).2
  liveness env _ _ _ := ⟨_, instantObserves _ (image, env)⟩

private def declaredRevision := "add88486a8582c48ee64f6e4a5814da4b6bc72d6"

theorem pinnedRevision : pinnedLCBRevision = some declaredRevision := by
  with_unfolding_all rfl

private theorem coreTerminates (path : String) (core : Elab.Output) (o : Observation) (fuel : Nat)
    (h : coreEvaluation (path, core) fuel = .finished o)
    (obs : coreSemantics.observes (path, core) o) : SourceTerminates coreSemantics (path, core) := by
  refine ⟨⟨o, obs⟩, fun run infinite => ?_⟩
  have running := evaluatorDiverges (evaluate := coreEvaluation) infinite fuel
  rw [h] at running
  cases running

private theorem trapStatic : ConformanceStatic trapCore := by
  with_unfolding_all
    rfl

private theorem trapTerminates : SourceTerminates coreSemantics (trapInput.path, trapCore) :=
  coreTerminates _ _ (overflowObservation trapInput.path) 1 rfl (returnAtOne rfl rfl)

example : EvaluatorAdequacy birSemantics birEvaluation := evaluatorAdequacy _

/-- This is the planted collision: successful lowering alone does not validate an origin list. -/
example :
    let planted : Elab.Output := { trapCore with sites := ⟨⟨99⟩, bindingSpan⟩ :: trapCore.sites }
    OriginWellFormed trapCore ∧ ConformanceStatic planted ∧
      MIR.lowerUnchecked planted = MIR.lowerUnchecked trapCore ∧ ¬ OriginWellFormed planted := by
  with_unfolding_all
    exact ⟨⟨by decide, rfl⟩, trapStatic, rfl, fun h => by
      have wrong := congrArg (fun xs : List ConcreteSpec.Var => ((xs[0]?).map (fun v : ConcreteSpec.Var => v.id)).getD 0) h.2
      change (99 : Nat) = 0 at wrong
      contradiction⟩

private def firstOrigin : Elab.SourceSite := ⟨⟨0⟩, ⟨3, 4, 1, 4, ⟨0⟩⟩⟩
private def secondOrigin : Elab.SourceSite := ⟨⟨1⟩, ⟨9, 10, 1, 10, ⟨0⟩⟩⟩
private def locatedAdd (x left right : Nat) (site : Elab.SourceSite) : ConcreteSpec.StageInterface.LocatedBinding :=
  ⟨⟨⟨x⟩, .add (.lit left) (.lit right)⟩, site.operator, site.operator, (site.operator, site.operator), .unnamed none⟩

private def mixedCore : Elab.Output :=
  ⟨⟨[locatedAdd 0 1 2 firstOrigin, locatedAdd 1 200 56 secondOrigin], .var ⟨1⟩, bindingSpan, bindingSpan⟩,
    [firstOrigin, secondOrigin]⟩

example : ¬ OriginWellFormed { mixedCore with sites := [secondOrigin, firstOrigin] } :=
  fun h => by
    have wrong := congrArg (fun xs : List ConcreteSpec.Var => ((xs[0]?).map (fun v : ConcreteSpec.Var => v.id)).getD 0) h.2
    change (1 : Nat) = 0 at wrong
    contradiction

example : ¬ OriginWellFormed
    ⟨⟨[locatedAdd 0 1 2 firstOrigin, locatedAdd 0 200 56 firstOrigin],
      .var ⟨0⟩, bindingSpan, bindingSpan⟩, [firstOrigin, firstOrigin]⟩ := by
  intro h
  exact (by decide : ¬ ([⟨0⟩, ⟨0⟩] : List ConcreteSpec.Var).Nodup) h.1

/-- A process cannot report an empty stderr after recording a visible byte. -/
example {A : Type} (s : Semantics A) (a : A) (q : s.State)
    (h : s.trace a q = [.stderr 65]) :
    ¬ s.result a q (.returned 0 ByteArray.empty) := by
  intro bogus
  have eq := s.resultTrace a q _ bogus
  rw [h] at eq
  cases eq

/-- The extensible event alphabet can distinguish a missing grant from an authorized trace. -/
private def effectModel (grant : Bool) : Semantics Unit Unit where
  State := Unit
  initial _ _ := True
  initialized _ := ⟨(), trivial⟩
  step _ _ _ := False
  result _ _ o := o = .returned 0 ByteArray.empty
  terminal _ _ _ _ _ h := h
  safe _ _ := True
  trace _ _ := [.effect ()]
  permitted _ _ := grant = true
  resultTrace _ _ _ h := h.symm ▸ rfl
  traceGrows _ _ _ h := h.elim

example : PrefixSafety (effectModel true) (effectModel true) () () := by
  intro q _
  exact ⟨trivial, fun _ _ => ⟨rfl, rfl⟩, q, ⟨(), trivial, .nil ()⟩, trivial, [], rfl⟩

example : ¬ PrefixSafety (effectModel false) (effectModel true) () () := by
  intro h
  exact Bool.noConfusion ((h () ⟨(), trivial, .nil ()⟩).2.1 (.effect ()) (List.Mem.head _)).1

end Sanity

end Concrete.ImageTheorem

-- Realize equation lemmas here so importers share the definer’s realization.
#guard_msgs (drop info) in #print axioms Concrete.ImageTheorem.lcbPath.eq_1
#guard_msgs (drop info) in #print axioms Concrete.ImageTheorem.lcbPath.eq_2
#guard_msgs (drop info) in #print axioms Concrete.ImageTheorem.lcbPath.eq_3
