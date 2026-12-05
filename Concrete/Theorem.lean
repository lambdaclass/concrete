import Concrete.Stages
import Concrete.Driver.Launcher
import Concrete.Backend.ProvisionalRuntime
import Concrete.Backend.ProvisionalObservation
import LeanCompilerBackend.Verified.BuildIdentity

namespace Concrete.ImageTheorem

open Contracts Backend
open ConcreteSpec.StageInterface.SurfacePreparation (Purpose Scope)
open LeanCompilerBackend.Verified
open ConcreteSpec.Surface0 (Token Derives Lexes Program Expr Span Binding BinderLegal checkBody)

/-- Conformance uses the same static checker as the registered Core entry. -/
def ConformanceStatic (core : Elab.Output) : Prop :=
  (ConcreteSpec.checkProgramWith .runtime (Core.toCore core.program)).isOk = true

/-- A lexical operation is found by binder. The selected residual layout determines its
runtime index. The empty-evidence Core execution uses every origin in the layout. -/
private def coreEvaluationWith (layout : List Elab.SourceSite)
    (input : String × Elab.Output) (fuel : Nat) : Evaluation :=
  let (path, core) := input
  let program := Core.toCore core.program
  match Core.run program fuel with
  | .exit status => .finished (.returned (UInt8.ofNat status) ByteArray.empty)
  | .outOfFuel => .running
  | .stuck _ | .aborted _ => .stuck
  | .trap .arithmeticOverflow => Id.run do
    let some index := (List.range core.program.body.length).find? (fun i =>
      match Core.run program (i + 1) with | .trap _ => true | _ => false) | return .stuck
    let some stmt := core.program.body[index]? | return .stuck
    let some (id, origin) := layout.zipIdx.findSome? (fun (site, id) =>
      if site.binding == stmt.x then some (id, site.operator) else none) | return .stuck
    return .finished (trapObservation ⟨.arithmeticOverflow, ⟨id⟩,
      ⟨origin.start, origin.stop⟩, ⟨path, origin.line, origin.column⟩⟩)

private def coreEvaluation (input : String × Elab.Output) (fuel : Nat) : Evaluation :=
  coreEvaluationWith input.2.sites input fuel

def coreSemantics : Semantics (String × Elab.Output) :=
  evaluatorSemantics coreEvaluation

/-- The unchecked Core observation looks up precisely the first source
operator that traps, using the prepared addition's binding identity. -/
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
  have bound : index < out.program.body.length := List.getElem?_eq_some_iff.mp bodyRow |>.1
  let isTrap (i : Nat) : Bool := match Core.run program (i + 1) with
    | .trap _ => true
    | _ => false
  have firstIndex : (List.range out.program.body.length).find? isTrap = some index := by
    refine List.find?_eq_some_iff_getElem.mpr ⟨?_, index, by simpa only [List.length_range] using bound,
      List.getElem_range _, ?_⟩
    · change (match Core.run program (index + 1) with | .trap _ => true | _ => false) = true
      rw [show Core.run program (index + 1) = _ from first]
    · intro j hj
      rw [List.getElem_range]
      have notYet := earlier (j + 1) (Nat.succ_le_of_lt hj)
      change (!(match Core.run program (j + 1) with | .trap _ => true | _ => false)) = true
      rw [show Core.run program (j + 1) = _ from notYet]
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
  rw [show Core.run program (index + 1) = _ from first]
  change (List.range out.program.body.length).find? (fun i =>
    match Core.run (Core.toCore out.program) (i + 1) with
    | .trap _ => true
    | _ => false) = _ at firstIndex
  change out.sites.zipIdx.findSome? (fun pair =>
    if pair.1.binding == binding.statement.x then some (pair.2, pair.1.operator) else none) =
      _ at picked
  simp only [firstIndex, bodyRow, picked, sameSite, show site.operator = operator from span]
  rfl

/-- Admission evidence selects the residual operations. This fixes their runtime indices
on the source side from exact Core alone, independently of the emitted table. -/
def admittedDiagnosticOrigins (core : Elab.Output) : List Elab.SourceSite :=
  let evidence := Admission.evidence core.program
  core.sites.filter fun site => !evidence.any (·.binding == site.binding)

private def admittedEvaluation (input : String × Elab.Output) (fuel : Nat) : Evaluation :=
  coreEvaluationWith (admittedDiagnosticOrigins input.2) input fuel

def admittedCoreSemantics : Semantics (String × Elab.Output) :=
  evaluatorSemantics admittedEvaluation

def SourceTerminates (path : String) (core : Elab.Output)
    (source : Semantics (String × Elab.Output) := coreSemantics) : Prop :=
  (∃ o, source.observes (path, core) o) ∧
  (∀ run, ¬ source.diverges (path, core) run)

/-- Independent, path-indexed semantics are required for the remaining lowering stages.
Memory is also selected by the theorem's target profile. -/
structure SharedModels (_target : LCB.Target) where
  mir : Semantics (String × MIR.Program)
  memory : Semantics (String × Memory.Program)
  evalMIR : (String × MIR.Program) → Nat → Evaluation
  evalMemory : (String × Memory.Program) → Nat → Evaluation
  mirInvariant : MIR.Program → Prop
  memoryInvariant : Memory.Program → Prop

private def slice0Outcome : Observation → Option ConcreteSpec.Outcome
  | .returned status _ => some (.exit status.toNat)
  | .trapped _ .overflow _ _ => some (.trap .arithmeticOverflow)
  | _ => none

/-- Current MIR and Memory evaluators erase diagnostic details. Their independently defined
transition models must agree on the outcome, with full diagnostics checked by the simulations. -/
def Slice0OutcomeAgrees {A : Type} (s : Semantics A) (input : A)
    (expected : ConcreteSpec.Outcome) : Prop :=
  (∀ o, s.observes input o → slice0Outcome o = some expected) ∧
  ((∃ o, s.observes input o) ↔
    (∃ status, expected = .exit status) ∨ (∃ trap, expected = .trap trap)) ∧
  ((∃ q, s.stuck input q) ↔ ∃ reason, expected = .stuck reason) ∧
  ((∃ run, s.diverges input run) ↔ expected = .outOfFuel)

private def residualOrigins (memory : Memory.Program) : List Elab.SourceSite :=
  memory.stores.filterMap fun store =>
    match store.value with
    | .add _ _ origin none => some origin
    | _ => none

/-- The slice-0 table has one entry per residual origin, in emission order. Its index
is the runtime lookup key. The origin retains the operation's binder and exact span. -/
def SiteOrigins (path : String) (core : Elab.Output) (memory : Memory.Program)
    (bir : BIR.Program) : Prop :=
  let origins := residualOrigins memory
  origins.Sublist core.sites ∧
  bir.sites = origins.zipIdx.map fun (origin, id) =>
    let span := origin.operator
    ⟨.arithmeticOverflow, ⟨id⟩, ⟨span.start, span.stop⟩, ⟨path, span.line, span.column⟩⟩

/-- MIR carries every addition origin, including discharged ones, in Core order. -/
def mirOrigins (mir : MIR.Program) : List Elab.SourceSite :=
  mir.body.filterMap fun assignment => match assignment.op with
    | .copy _ => none
    | .add _ _ origin _ => some origin

def residualMIROrigins (mir : MIR.Program) : List Elab.SourceSite :=
  mir.body.filterMap fun assignment => match assignment.op with
    | .add _ _ origin none => some origin
    | _ => none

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

def AdmissionContract : EdgeContract (Graph Admission.check) where
  kind := .directProof
  inputInvariant := OriginWellFormed
  outputInvariant := fun admitted =>
    OriginWellFormed admitted.core ∧ Core.Checked (Core.toCore admitted.core.program) ∧
      ConformanceStatic admitted.core ∧
      admitted.tokens = Admission.evidence admitted.core.program ∧
      ∀ path, SourceTerminates path admitted.core admittedCoreSemantics
  correspondence := fun core admitted =>
    admitted.core = core ∧ admitted.tokens = Admission.evidence core.program

/-- Path indices are retained on both sides of each lowering, including SSA's actual path argument. -/
def AdmittedMIRContract {target : LCB.Target} (m : SharedModels target) :
    LoweringContract (fun (a : String × Admission.Output) (b : String × MIR.Program) =>
      a.1 = b.1 ∧ Graph MIR.lower a.2 b.2)
      (admittedCoreSemantics.onInput fun (path, admitted) => (path, admitted.core)) m.mir where
  kind := .directProof
  inputInvariant := fun a => AdmissionContract.outputInvariant a.2
  outputInvariant := fun b => m.mirInvariant b.2

def UncheckedMIRContract {target : LCB.Target} (m : SharedModels target) :
    LoweringContract (fun (a : String × Elab.Output) (b : String × MIR.Program) =>
      a.1 = b.1 ∧ Graph MIR.lowerUnchecked a.2 b.2) coreSemantics m.mir where
  kind := .directProof
  inputInvariant := fun a => OriginWellFormed a.2 ∧ ConformanceStatic a.2
  outputInvariant := fun b => m.mirInvariant b.2

def MemoryContract {target : LCB.Target} (m : SharedModels target) :
    LoweringContract (TotalGraph fun (a : String × MIR.Program) => (a.1, Memory.lower a.2))
      m.mir m.memory where
  kind := .directProof
  inputInvariant := fun a => m.mirInvariant a.2
  outputInvariant := fun b => m.memoryInvariant b.2

def SSAContract {target : LCB.Target} (m : SharedModels target) :
    LoweringContract (fun (a : String × Memory.Program) => Graph (SSA.lower a.1) a.2)
      m.memory birSemantics where
  kind := .provedValidator
  inputInvariant := fun a => m.memoryInvariant a.2
  outputInvariant := BIR.WF

/-- Registry soundness includes the edge invariants, their compatibility and exact origin
preservation. Evaluator adequacy also compares finite prefixes and arbitrary fuel exhaustion. -/
structure SharedSound {target : LCB.Target} (m : SharedModels target) : Prop where
  lexer : LexerContract.sound
  parser : ParserContract.sound
  admission : AdmissionContract.sound
  admittedMIR : (AdmittedMIRContract m).sound
  uncheckedMIR : (UncheckedMIRContract m).sound
  memory : (MemoryContract m).sound
  ssa : (SSAContract m).sound
  lexParse : Compatible LexerContract ParserContract
  parseElab : ∀ purpose, Compatible ParserContract (ElaborationContract purpose)
  elabAdmit : Compatible (ElaborationContract .admission) AdmissionContract
  elabUnchecked : ∀ core, (ElaborationContract .eligibility).outputInvariant core → ConformanceStatic core →
    ∀ path, (UncheckedMIRContract m).inputInvariant (path, core)
  admitMIR : ∀ admitted, AdmissionContract.outputInvariant admitted →
    ∀ path, (AdmittedMIRContract m).inputInvariant (path, admitted)
  admittedMemory : Compatible (AdmittedMIRContract m).edge (MemoryContract m).edge
  uncheckedMemory : Compatible (UncheckedMIRContract m).edge (MemoryContract m).edge
  memorySSA : Compatible (MemoryContract m).edge (SSAContract m).edge
  admittedOrigins : ∀ path admitted mir, (AdmittedMIRContract m).inputInvariant (path, admitted) →
    Graph MIR.lower admitted mir → mirOrigins mir = admitted.core.sites ∧
      residualMIROrigins mir = admittedDiagnosticOrigins admitted.core
  uncheckedOrigins : ∀ path core mir, (UncheckedMIRContract m).inputInvariant (path, core) →
    Graph MIR.lowerUnchecked core mir → residualMIROrigins mir = core.sites
  memoryOrigins : ∀ mir, m.mirInvariant mir → residualOrigins (Memory.lower mir) = residualMIROrigins mir
  ssaOrigins : ∀ path core mem bir, (SSAContract m).inputInvariant (path, mem) →
    Graph (SSA.lower path) mem bir → (residualOrigins mem).Sublist core.sites →
    SiteOrigins path core mem bir
  mirAdequacy : ∀ path mir, m.mirInvariant mir →
    EvaluatorAdequacyAt m.mir m.evalMIR (path, mir) ∧
    Slice0OutcomeAgrees m.mir (path, mir) (MIR.run mir)
  memoryAdequacy : ∀ path mem, m.memoryInvariant mem →
    EvaluatorAdequacyAt m.memory m.evalMemory (path, mem) ∧
    Slice0OutcomeAgrees m.memory (path, mem) (Memory.run mem)
  birAdequacy : EvaluatorAdequacy birSemantics birEvaluation

/-- Exact source-to-admitted-Core derivation recorded in the production output. -/
def Frontend (input : Stages.Input) (out : Stages.Output) : Prop :=
  Lexes input.source out.tokens input.fileId ∧ Derives out.tokens out.ast ∧
  (ElaborationContract .admission).correspondence out.ast out.core ∧
  ∃ admitted, Admission.check out.core = .ok admitted ∧ admitted.core = out.core ∧
    admitted.tokens = out.evidence ∧ Core.Checked (Core.toCore out.core.program)

/-- Successful production exposes the exact intermediate results of the functions it invokes. -/
def SharedHandoffs (input : Stages.Input) (out : Stages.Output) : Prop :=
  (∃ stream, Lex.lexStream input.stageSource = .ok stream ∧
    Parse.surfaceTokens stream = out.tokens ∧ Parse.parseStream stream = .ok out.ast) ∧
  Lex.lex input.source input.fileId = .ok out.tokens ∧
  Admission.prepareParsed .admission out.ast = .ok out.core ∧
  (∃ admitted, Admission.check out.core = .ok admitted ∧ admitted.tokens = out.evidence ∧
    MIR.lower admitted = .ok out.mir) ∧
  Memory.lower out.mir = out.memory ∧ SSA.lower input.path out.memory = .ok out.bir

/-- Native lowering paths, with the LLVM fast path and both LCB path classes visible. -/
inductive LoweringPath where
  | llvm
  | lcbVerified
  | lcbCompatibility

/-- The residual assumptions of the image claim. Keep their planned dispositions
with the statement until step 4(a) derives the inventory from the composed proof. -/
inductive ExternalPremise where
  | llvmPrinter | llvmObject | lcbNative | lcbCompatibility | runtimeLowering
  | assembler | linkInputs | linker | decoder | loader | runtime | trapRendering
  | imageStack | launch | osLiveness | stderrProgress
  deriving DecidableEq, Repr

def ExternalPremise.name : ExternalPremise → String
  | .llvmPrinter => "LLVM printer"
  | .llvmObject => "LLVM object compilation"
  | .lcbNative => "LCB verified native lowering"
  | .lcbCompatibility => "LCB Linux compatibility lowering"
  | .runtimeLowering => "LCB runtime lowering"
  | .assembler => "assembler"
  | .linkInputs => "driver-resolved linker inputs"
  | .linker => "linker"
  | .decoder => "exact image decoding"
  | .loader => "loader"
  | .runtime => "runtime"
  | .trapRendering => "trap rendering"
  | .imageStack => "image stack budget"
  | .launch => "launch admission"
  | .osLiveness => "OS liveness"
  | .stderrProgress => "stderr and exit progress"

def ExternalPremise.disposition : ExternalPremise → String
  | .llvmPrinter | .llvmObject => "LLVM fast-path premise"
  | .lcbNative => "LP0"
  | .lcbCompatibility => "Linux compatibility premise"
  | .runtimeLowering | .runtime | .trapRendering => "R-0621"
  | .assembler | .linkInputs | .linker => "R-0517 / R-0505"
  | .decoder | .loader => "R-0505"
  | .imageStack => "B0a LLVM / B0b LCB measurement; R-0505 proof"
  | .launch | .osLiveness | .stderrProgress => "continuing environment premise"

def LoweringPath.premises (path : LoweringPath) : List ExternalPremise :=
  (match path with
    | .llvm => [.llvmPrinter, .llvmObject]
    | .lcbVerified => [.lcbNative, .runtimeLowering, .assembler]
    | .lcbCompatibility => [.lcbCompatibility, .runtimeLowering, .assembler]) ++
  [.linkInputs, .linker, .decoder, .loader, .runtime, .trapRendering,
    .imageStack, .launch, .osLiveness, .stderrProgress]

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

structure Profile where
  target : LCB.Target
  maxBIRSlots : Nat
  maxImageStackBytes : Nat
  tools : List ToolInvocation
  deriving Repr

/-- The build identity check compares this kernel-reducible pin to Lake's declared
and resolved revisions. Handoffs also check the imported backend compiler identity. -/
def pinnedLCBRevision : Option String :=
  some "add88486a8582c48ee64f6e4a5814da4b6bc72d6"

def Profile.invocation (profile : Profile) (role : ToolRole) (pin : ToolInvocation) : Prop :=
  profile.tools.filter (·.role == role) = [pin]

/-- Actual LLVM artifacts, in component then launcher order. -/
structure LLVMBuild where
  modules : ByteArray × ByteArray
  componentObject : ByteArray
  launcherObject : ByteArray
  linkInputs : List ByteArray
  image : ByteArray

/-- Actual LCB artifacts, including the exact value passed in-process, the runtime reification
input, both assembly inputs, and the ordered linker inputs. -/
structure LCBBuild where
  revision : String
  compilerIdentity : String
  source : Source.Function
  sites : BIR.SiteTable
  runtimeInput : ByteArray
  bodyAssembly : ByteArray
  runtimeAssembly : ByteArray
  bodyObject : ByteArray
  runtimeObject : ByteArray
  linkInputs : List ByteArray
  image : ByteArray

/-- The resolver identifies the exact executable bytes for a tool invocation. -/
abbrev ToolResolver := ToolInvocation → Option ByteArray

/-- Each handoff attests an invocation of the resolved executable on the given inputs. -/
structure NativeTools where
  llvmObject : ToolInvocation → ByteArray → ByteArray → ByteArray → Prop
  runtimeLowering : ToolInvocation → ByteArray → ByteArray → ByteArray → Prop
  assemble : ToolInvocation → ByteArray → ByteArray → ByteArray → Prop
  link : ToolInvocation → ByteArray → List ByteArray → List ByteArray → ByteArray → Prop

def LLVMHandoffs (profile : Profile) (tools : NativeTools) (resolve : ToolResolver)
    (bir : BIR.Program)
    (build : LLVMBuild) : Prop :=
  build.modules = Driver.Launcher.renderedBytes bir ∧
  (∃ pin binary, profile.invocation .llvmComponentObject pin ∧ resolve pin = some binary ∧
    tools.llvmObject pin binary build.modules.1 build.componentObject) ∧
  (∃ pin binary, profile.invocation .llvmLauncherObject pin ∧ resolve pin = some binary ∧
    tools.llvmObject pin binary build.modules.2 build.launcherObject) ∧
  (∃ pin binary, profile.invocation .linker pin ∧ resolve pin = some binary ∧
    tools.link pin binary [build.componentObject, build.launcherObject] build.linkInputs build.image)

def LCBHandoffs (profile : Profile) (tools : NativeTools) (resolve : ToolResolver)
    (bir : BIR.Program)
    (build : LCBBuild) : Prop :=
  pinnedLCBRevision = some build.revision ∧
  build.compilerIdentity = compilerBuildIdentity ∧
  LCB.emit bir = .ok (build.source, build.sites) ∧
  validateJob (LCB.job build.source) = .ok () ∧
  Stages.prepareLCB bir = .ok build.source ∧
  build.sites = bir.sites ∧ build.runtimeInput = (Runtime.qbe build.sites).toUTF8 ∧
  (∃ assembly, LCB.assemble profile.target build.source = .ok assembly ∧
    build.bodyAssembly = assembly.toUTF8) ∧
  (∃ pin binary, profile.invocation .runtimeLowering pin ∧ resolve pin = some binary ∧
    tools.runtimeLowering pin binary build.runtimeInput build.runtimeAssembly) ∧
  (∃ pin binary, profile.invocation .bodyAssembler pin ∧ resolve pin = some binary ∧
    tools.assemble pin binary build.bodyAssembly build.bodyObject) ∧
  (∃ pin binary, profile.invocation .runtimeAssembler pin ∧ resolve pin = some binary ∧
    tools.assemble pin binary build.runtimeAssembly build.runtimeObject) ∧
  (∃ pin binary, profile.invocation .linker pin ∧ resolve pin = some binary ∧
    tools.link pin binary [build.bodyObject, build.runtimeObject] build.linkInputs build.image)

/-- Resource and environment predicates for a verifier's selected profile. -/
structure ExecutionPolicy (Env : Type) where
  stackAdequate : Profile → ByteArray → Env → Nat → Prop
  launchAdmitted : Profile → ByteArray → Env → Prop
  osLive : Profile → ByteArray → Env → Prop
  stderrAndExitAvailable : Profile → ByteArray → Env → Prop

/-- Independently specified platform image semantics. The decoder is indexed by the
target and consumes the exact final image, including entry and relocation information.
The machine starts from the decoded image and the actual launch environment. -/
structure TargetReference (Env : Type) (_target : LCB.Target) where
  process : Semantics (ByteArray × Env)
  Image : Type
  decode : ByteArray → Option Image
  machine : Semantics (Option Image × Env)

def TargetReference.decodedProcess {Env : Type} {target : LCB.Target} (platform : TargetReference Env target) :
    Semantics (ByteArray × Env) :=
  platform.machine.onInput fun (image, env) => (platform.decode image, env)

abbrev NativeReferenceRegistry :=
  (target : LCB.Target) → Option (Σ env : Type, TargetReference env target)

/-- Verifier-owned native references. R-0505 supplies the decoded final-image
reference for the first production target. Until then, native image claims are
unavailable even on targets supported by the assembly emitter. -/
def nativeReference : NativeReferenceRegistry :=
  fun target => match target with
  | .x86_64Linux => none
  | .aarch64Linux => none
  | .aarch64Macos => none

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

/-- Image-level stack adequacy and launch admission are the finite-prefix safety conditions.
The stack budget is expressed in bytes and includes startup and runtime frames. -/
def LaunchReady {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (image : ByteArray) (env : Env) : Prop :=
  n.stackAdequate image env profile.maxImageStackBytes ∧ n.launchAdmitted image env

/-- Maximal execution also requires OS liveness and progress through stderr writes and exit. -/
def RunReady {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (image : ByteArray) (env : Env) : Prop :=
  LaunchReady n image env ∧ n.osLive image env ∧ n.stderrAndExitAvailable image env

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
  loader : ∀ env, n.stackAdequate image env profile.maxImageStackBytes →
    n.launchAdmitted image env → Refines n.linked n.loaded image (image, env)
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

/-- The LLVM printer edge targets the exact component and launcher inputs. -/
def LLVMEmissionContract {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform) :
    EdgeContract (TotalGraph Driver.Launcher.renderedBytes) where
  kind := .namedPremise "LLVM printer"
  inputInvariant := BIR.WF
  outputInvariant := n.llvmWellFormed
  correspondence := Refines birSemantics n.llvmModule

/-- LLVM's unverified printer and toolchain premises for this exact artifact. -/
structure LLVMPremises {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform) (bir : BIR.Program) (build : LLVMBuild) : Prop where
  printer : (LLVMEmissionContract n).outputInvariant build.modules ∧
    (LLVMEmissionContract n).correspondence bir build.modules
  toolchain : n.llvmWellFormed build.modules →
    Refines n.llvmModule n.objectOperands build.modules [build.componentObject, build.launcherObject]
  resolveLinkInputs : Refines n.objectOperands n.objects [build.componentObject, build.launcherObject] build.linkInputs
  image : ImagePremises n build.linkInputs build.image

/-- LCB's residual native premises for this exact artifact. The adapter has its own proof
obligation. Native lowering is indexed by the profile-selected path, including Linux reification. -/
structure LCBPremises {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (build : LCBBuild) : Prop where
  nativeLowering : validateJob (LCB.job build.source) = .ok () →
    lcbPath profile.target = .lcbVerified →
    Refines lcbSemantics n.lcbBodyAssembly (build.source, build.sites, build.runtimeInput)
      (build.bodyAssembly, build.runtimeInput)
  compatibilityLowering : validateJob (LCB.job build.source) = .ok () →
    lcbPath profile.target = .lcbCompatibility →
    Refines lcbSemantics n.lcbBodyAssembly (build.source, build.sites, build.runtimeInput)
      (build.bodyAssembly, build.runtimeInput)
  runtimeLowering : Refines n.lcbBodyAssembly n.lcbAssembly
    (build.bodyAssembly, build.runtimeInput) (build.bodyAssembly, build.runtimeAssembly)
  assembler : Refines n.lcbAssembly n.objectOperands (build.bodyAssembly, build.runtimeAssembly)
    [build.bodyObject, build.runtimeObject]
  resolveLinkInputs : Refines n.objectOperands n.objects [build.bodyObject, build.runtimeObject]
    build.linkInputs
  image : ImagePremises n build.linkInputs build.image

/-- The directly proved LCB emission edge retains the exact site table and refines BIR
against the imported source semantics and the runtime projection. -/
def LCBAdapterContract : EdgeContract (Graph LCB.emit) where
  kind := .directProof
  inputInvariant := BIR.WF
  outputInvariant := fun (_, sites) => ∀ entry ∈ sites, entry.loc.wf = true
  correspondence := fun bir (f, sites) =>
    sites = bir.sites ∧ Refines birSemantics lcbSemantics bir (f, sites, (Runtime.qbe sites).toUTF8)

/-- Profile validation leaves the source function and site table intact on success. -/
def LCBProfileGraph (before after : Source.Function × BIR.SiteTable) : Prop :=
  validateJob (LCB.job before.1) = .ok () ∧ after = before

/-- The job validator establishes profile acceptance for the same value consumed by native lowering. -/
def LCBProfileContract : EdgeContract LCBProfileGraph where
  kind := .provedValidator
  inputInvariant := fun (_, sites) => ∀ entry ∈ sites, entry.loc.wf = true
  outputInvariant := fun (f, sites) =>
    validateJob (LCB.job f) = .ok () ∧ ∀ entry ∈ sites, entry.loc.wf = true
  correspondence := Eq

/-- The adapter proof and job validator discharge the production preparation obligations
independently of the residual LCB native premises. -/
def LCBAdapterSound : Prop :=
  LCBAdapterContract.sound ∧ LCBProfileContract.sound ∧
  Compatible LCBAdapterContract LCBProfileContract

/-- The admission-independent dimensional limit applies to BIR before the driver emits a backend
artifact. It is separate from the stack adequacy obligation for its linked image. -/
def BIRSlotsFit (profile : Profile) (bir : BIR.Program) : Prop :=
  bir.frameSlots ≤ profile.maxBIRSlots

/-- The permitted image behaviors are anchored to the spec evaluator on the exact,
path-indexed Core. Environment premises control progress through short writes and exit. -/
def ImageCorrect {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (source : Semantics (String × Elab.Output)) (path : String) (core : Elab.Output) (image : ByteArray) : Prop :=
  (∀ env, LaunchReady n image env →
    PrefixSafety source n.process (path, core) (image, env)) ∧
  (∀ env, RunReady n image env →
    MaximalRefinement source n.process (path, core) (image, env)) ∧
  (SourceTerminates path core source → ∀ env, RunReady n image env →
    ∃ o, n.process.observes (image, env) o)

def Compiled (input : Stages.Input) (out : Stages.Output) : Prop :=
  SharedHandoffs input out ∧ Frontend input out ∧ BIR.WF out.bir ∧
  SiteOrigins input.path out.core out.memory out.bir ∧
  Refines admittedCoreSemantics birSemantics (input.path, out.core) out.bir ∧
  SourceTerminates input.path out.core admittedCoreSemantics

def SharedCorrect : Prop :=
  ∀ input out, Stages.compile input = .ok out → Compiled input out

def LLVMCorrect {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform) (tools : NativeTools) : Prop :=
  ∀ input out resolve build, Stages.compile input = .ok out → BIRSlotsFit profile out.bir →
    LLVMHandoffs profile tools resolve out.bir build → LLVMPremises n out.bir build →
    Compiled input out ∧ ImageCorrect n admittedCoreSemantics input.path out.core build.image

def LCBCorrect {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform) (tools : NativeTools) : Prop :=
  ∀ input out resolve build, Stages.compile input = .ok out → BIRSlotsFit profile out.bir →
    LCBHandoffs profile tools resolve out.bir build → LCBPremises n build →
    Compiled input out ∧ ImageCorrect n admittedCoreSemantics input.path out.core build.image

def UncheckedHandoffs (input : Stages.Input) (core : Elab.Output) : Prop :=
  ∃ stream ast, Lex.lexStream input.stageSource = .ok stream ∧ Parse.parseStream stream = .ok ast ∧
    Admission.prepareParsed .eligibility ast = .ok core

/-- Every successful unchecked run exposes the frontend handoff used by the
correctness obligation, including operations guarded at runtime. -/
theorem unchecked_handoffs_of_run {input : Stages.Input} {bir : BIR.Program}
    (ran : Stages.unchecked input = .ok bir) : ∃ core, UncheckedHandoffs input core := by
  obtain ⟨stream, ast, core, hlex, hparse, hprep⟩ := Stages.unchecked_frontend ran
  exact ⟨core, stream, ast, hlex, hparse, hprep⟩

def UncheckedFrontend (input : Stages.Input) (core : Elab.Output) : Prop :=
  ∃ stream ast, Lex.lexStream input.stageSource = .ok stream ∧ Parse.parseStream stream = .ok ast ∧
    Admission.prepareParsed .eligibility ast = .ok core ∧
    Lexes input.source (Parse.surfaceTokens stream) input.fileId ∧
    Derives (Parse.surfaceTokens stream) ast ∧
    (ElaborationContract .eligibility).correspondence ast core

def UncheckedOrigins (input : Stages.Input) (core : Elab.Output) (bir : BIR.Program) : Prop :=
  ∃ mir, MIR.lowerUnchecked core = .ok mir ∧
    SSA.lower input.path (Memory.lower mir) = .ok bir ∧
    SiteOrigins input.path core (Memory.lower mir) bir

def ExactTrap {Env : Type} {profile : Profile} {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (input : Stages.Input) (core : Elab.Output) (image : ByteArray) : Prop :=
  ∀ status kind site stderr, coreSemantics.observes (input.path, core)
    (.trapped status kind site stderr) → ∀ env, RunReady n image env →
      n.process.observes (image, env) (.trapped status kind site stderr)

def UncheckedCompiled (input : Stages.Input) (core : Elab.Output) (bir : BIR.Program) : Prop :=
  UncheckedFrontend input core ∧ BIR.WF bir ∧ UncheckedOrigins input core bir ∧
  SourceTerminates input.path core ∧ Refines coreSemantics birSemantics (input.path, core) bir

def UncheckedSharedCorrect : Prop :=
  ∀ input core bir, UncheckedHandoffs input core → ConformanceStatic core →
    Stages.unchecked input = .ok bir → UncheckedCompiled input core bir

def UncheckedCorrect {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform) (tools : NativeTools) : Prop :=
  ∀ input core bir, UncheckedHandoffs input core → ConformanceStatic core →
    Stages.unchecked input = .ok bir → BIRSlotsFit profile bir →
    UncheckedCompiled input core bir ∧
    (∀ resolve build, LLVMHandoffs profile tools resolve bir build → LLVMPremises n bir build →
      ImageCorrect n coreSemantics input.path core build.image ∧ ExactTrap n input core build.image) ∧
    (∀ resolve build, LCBHandoffs profile tools resolve bir build → LCBPremises n build →
      ImageCorrect n coreSemantics input.path core build.image ∧ ExactTrap n input core build.image)

def LLVMNonvacuous {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (policy : ExecutionPolicy Env) (n : NativeModels Env profile platform) (tools : NativeTools) : Prop :=
  policy.Anchors n ∧
  ∃ input out resolve build env o,
    Stages.compile input = .ok out ∧ BIRSlotsFit profile out.bir ∧
    LLVMHandoffs profile tools resolve out.bir build ∧ LLVMPremises n out.bir build ∧
    RunReady n build.image env ∧ SourceTerminates input.path out.core admittedCoreSemantics ∧
    admittedCoreSemantics.observes (input.path, out.core) o ∧ n.process.observes (build.image, env) o

def LCBNonvacuous {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (policy : ExecutionPolicy Env) (n : NativeModels Env profile platform) (tools : NativeTools) : Prop :=
  policy.Anchors n ∧
  ∃ input out resolve build env o,
    Stages.compile input = .ok out ∧ BIRSlotsFit profile out.bir ∧
    LCBHandoffs profile tools resolve out.bir build ∧ LCBPremises n build ∧
    RunReady n build.image env ∧ SourceTerminates input.path out.core admittedCoreSemantics ∧
    admittedCoreSemantics.observes (input.path, out.core) o ∧ n.process.observes (build.image, env) o

def UncheckedNonvacuous {Env : Type} {profile : Profile} {Build : Type}
    {platform : TargetReference Env profile.target} (policy : ExecutionPolicy Env) (n : NativeModels Env profile platform) (image : Build → ByteArray)
    (premises : ToolResolver → BIR.Program → Build → Prop) : Prop :=
  policy.Anchors n ∧
  ∃ input core bir resolve build env status kind site stderr,
    UncheckedHandoffs input core ∧ ConformanceStatic core ∧
    Stages.unchecked input = .ok bir ∧ BIRSlotsFit profile bir ∧ premises resolve bir build ∧
    RunReady n (image build) env ∧ SourceTerminates input.path core ∧
    coreSemantics.observes (input.path, core) (.trapped status kind site stderr) ∧
    n.process.observes (image build, env) (.trapped status kind site stderr)

def LLVMUncheckedNonvacuous {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (policy : ExecutionPolicy Env) (n : NativeModels Env profile platform) (tools : NativeTools) : Prop :=
  UncheckedNonvacuous policy n LLVMBuild.image fun resolve bir build =>
    LLVMHandoffs profile tools resolve bir build ∧ LLVMPremises n bir build

def LCBUncheckedNonvacuous {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (policy : ExecutionPolicy Env) (n : NativeModels Env profile platform) (tools : NativeTools) : Prop :=
  UncheckedNonvacuous policy n LCBBuild.image fun resolve bir build =>
    LCBHandoffs profile tools resolve bir build ∧ LCBPremises n build

/-- Qualification and correctness use the same reference, profile, tools and native models. -/
def NativeNonvacuous {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} (policy : ExecutionPolicy Env)
    (n : NativeModels Env profile reference) (tools : NativeTools) : Prop :=
  LLVMNonvacuous policy n tools ∧ LCBNonvacuous policy n tools ∧
    LLVMUncheckedNonvacuous policy n tools ∧ LCBUncheckedNonvacuous policy n tools

/-- Conditional composition contract for a specified platform reference. The
same reference indexes the policy and native models throughout the proof. -/
def CompileCorrectUnderReference {Env : Type} {profile : Profile} (m : SharedModels profile.target)
    (reference : TargetReference Env profile.target) (policy : ExecutionPolicy Env)
    (n : NativeModels Env profile reference) (tools : NativeTools) : Prop :=
  SharedSound m ∧ SharedCorrect ∧ UncheckedSharedCorrect ∧ LCBAdapterSound ∧
    NativeNonvacuous policy n tools ∧ LLVMCorrect n tools ∧ LCBCorrect n tools ∧
    UncheckedCorrect n tools

private def CompileCorrectWith {Env : Type} {profile : Profile}
    (registry : NativeReferenceRegistry) (m : SharedModels profile.target)
    (reference : TargetReference Env profile.target) (policy : ExecutionPolicy Env)
    (n : NativeModels Env profile reference) (tools : NativeTools) : Prop :=
  registry profile.target = some ⟨Env, reference⟩ →
    CompileCorrectUnderReference m reference policy n tools

/-- Production correctness is conditional on the verifier's registered reference
for this profile's target. Its conclusion uses that same reference throughout. -/
def compile_correct {Env : Type} {profile : Profile} (m : SharedModels profile.target)
    (reference : TargetReference Env profile.target) (policy : ExecutionPolicy Env)
    (n : NativeModels Env profile reference) (tools : NativeTools) : Prop :=
  CompileCorrectWith nativeReference m reference policy n tools

/-- An empty registry leaves a conditional statement. A caller cannot use
its conclusion without separately providing a registration. -/
example {Env : Type} {profile : Profile} (m : SharedModels profile.target)
    (reference : TargetReference Env profile.target) (policy : ExecutionPolicy Env)
    (n : NativeModels Env profile reference) (tools : NativeTools)
    (missing : nativeReference profile.target = none) :
    compile_correct m reference policy n tools := by
  intro registered
  rw [missing] at registered
  cases registered

/-- Evidence required to inventory a production profile as discharged. A
conditional proof alone can be vacuous while the registry is empty. -/
structure ProductionDischarge (profile : Profile) : Prop where
  witnessed : ∃ (Env : Type) (reference : TargetReference Env profile.target)
    (m : SharedModels profile.target) (policy : ExecutionPolicy Env)
    (n : NativeModels Env profile reference) (tools : NativeTools),
    nativeReference profile.target = some ⟨Env, reference⟩ ∧
      compile_correct m reference policy n tools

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

private def answerMir : MIR.Program :=
  (MIR.lower answerAdmitted).toOption.get (by rfl)

private def answerMem : Memory.Program :=
  Memory.lower answerMir

private def answerBirVal : BIR.Program :=
  ⟨[⟨[], [.bin .add .u8 0 (.imm .u8 20) (.imm .u8 22)], .ret (.reg 0)⟩], []⟩

def answerOutput : Stages.Output :=
  Stages.Output.ofEdges answerInput answerStream answerAst answerCoreVal answerAdmitted
    answerMir answerMem answerBirVal rfl answerParse rfl

theorem answerCompiles : Stages.compile answerInput = .ok answerOutput :=
  Stages.compile_of_edges answerInput answerStream answerAst answerCoreVal answerAdmitted
    answerMir answerMem answerBirVal rfl answerParse rfl rfl rfl rfl (by decide +kernel)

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

/-- Check the actual driver result against a fixed source location and every candidate citation. -/
private def ExactRefusal (text : String) (rule : ConcreteSpec.Core.RuleId)
    (span : ConcreteSpec.Surface0.Span) : Prop :=
  ∃ cause, ((Stages.Input.load "main.con" text.toUTF8).bind Stages.compile) = .error (.source cause) ∧
    cause.primary = ConcreteSpec.StageInterface.surfaceFileSpan span ∧
    ∀ candidate, ((Refusal.source cause).diagnosticAt candidate).isSome = true ↔ candidate = rule

private def loadCompileExactRefusal (text : String) (rule : ConcreteSpec.Core.RuleId)
    (span : ConcreteSpec.Surface0.Span) : Bool :=
  match Stages.KernelEval.loadCompileErrorSparse "main.con" text.toUTF8 with
  | some (.source cause) =>
    cause.primary == ConcreteSpec.StageInterface.surfaceFileSpan span &&
    cause.rule == rule
  | _ => false

private theorem exactRefusal_of_sparse {text : String} {rule : ConcreteSpec.Core.RuleId}
    {span : ConcreteSpec.Surface0.Span}
    (h : loadCompileExactRefusal text rule span = true) :
    ExactRefusal text rule span := by
  unfold loadCompileExactRefusal at h
  cases herr : Stages.KernelEval.loadCompileErrorSparse "main.con" text.toUTF8 with
  | none => rw [herr] at h; cases h
  | some r =>
    rw [herr] at h
    cases r with
    | source cause =>
      simp only [Bool.and_eq_true, beq_iff_eq] at h
      refine ⟨cause, Stages.KernelEval.load_compile_eq_error_of_sparse herr, h.1, ?_⟩
      intro candidate
      rw [Refusal.source_diagnosticAt_iff, h.2]
    | path _ | missingLocation _ | backendResource _ _ _ _ | backendProfile _ _
    | toolFailure _ | manifest _ | usageError _ | internal _ => cases h

open ConcreteSpec.Core in
example : ExactRefusal r"fn main() -> u8 { let _: u8 = 1; abort(); }"
    ⟨``Slice0Rules.AdmittedProduction, 3⟩ ⟨22, 23, 1, 23, ⟨0⟩⟩ :=
  exactRefusal_of_sparse (by decide +kernel)

open ConcreteSpec.Core in
example : ExactRefusal r"fn main() -> u8 { let Option: u8 = 1; return Option; }"
    ⟨``Slice0Rules.UnreservedLocal, 2⟩ ⟨22, 28, 1, 23, ⟨0⟩⟩ :=
  exactRefusal_of_sparse (by decide +kernel)

open ConcreteSpec.Core in
example : ExactRefusal r"fn main() -> u8 { let x: u8 = 1; let x: u8 = 2; return x; }"
    ⟨``Slice0Rules.FreshLocal, 1⟩ ⟨37, 38, 1, 38, ⟨0⟩⟩ :=
  exactRefusal_of_sparse (by decide +kernel)

-- Stage-order surface preparation checks surface rules left-to-right before Core runs.
open ConcreteSpec.Core in
example : ExactRefusal r"fn main() -> u8 { let x: u8 = 256; let Option: u8 = 1; return x; }"
    ⟨``Slice0Rules.UnreservedLocal, 2⟩ ⟨39, 45, 1, 40, ⟨0⟩⟩ :=
  exactRefusal_of_sparse (by decide +kernel)

open ConcreteSpec.Core in
example : ExactRefusal r"fn main() -> u8 { return (256 + missing); }"
    ⟨``Slice0Rules.LocalBound, 1⟩ ⟨32, 39, 1, 33, ⟨0⟩⟩ :=
  exactRefusal_of_sparse (by decide +kernel)

open ConcreteSpec.Core in
example : ExactRefusal r"fn main() -> u8 { return 256 + (255 + 1); }"
    ⟨``Slice0Rules.LiteralTyped, 1⟩ ⟨25, 28, 1, 26, ⟨0⟩⟩ :=
  exactRefusal_of_sparse (by decide +kernel)

/-- Pin transport through both compiler entries and the parser entry that owns
the boundary between lexical and syntactic recognition. -/
private def bothEntriesRefuse (text : String) (cause : ConcreteSpec.StageInterface.RefusalCause)
    (rule : ConcreteSpec.Core.RuleId) : Prop :=
  let bytes := text.toUTF8
  let parsed := Parse.parseBytes bytes
  parsed = .error (.source cause) ∧
    ((Stages.Input.load "main.con" bytes).bind Stages.compile) = .error (.source cause) ∧
    ((Stages.Input.load "main.con" bytes).bind Stages.unchecked) = .error (.source cause) ∧
    cause.rule = rule

private theorem bothEntriesRefuse_of_sparse {text : String}
    {cause : ConcreteSpec.StageInterface.RefusalCause} {rule : ConcreteSpec.Core.RuleId}
    (hp : Parse.KernelEval.exceptError
      (Parse.KernelEval.parseForDriverSparse (Parse.sourceOfBytes text.toUTF8)) = some (.source cause))
    (hc : Stages.KernelEval.loadCompileErrorSparse "main.con" text.toUTF8 = some (.source cause))
    (hu : Stages.KernelEval.loadUncheckedErrorSparse "main.con" text.toUTF8 = some (.source cause))
    (hr : cause.rule = rule) :
    bothEntriesRefuse text cause rule :=
  ⟨Parse.KernelEval.parseBytes_eq_error_of_sparse hp,
   Stages.KernelEval.load_compile_eq_error_of_sparse hc,
   Stages.KernelEval.load_unchecked_eq_error_of_sparse hu, hr⟩

open ConcreteSpec.Core in
example : bothEntriesRefuse r"fn main() -> u8 { let x: u8 = 1; let x {} = x; return 0; }"
    (.parser .outsideProduction ⟨39, 40, 1, 40, ⟨0⟩⟩) ⟨``Slice0Rules.AdmittedProduction, 3⟩ :=
  bothEntriesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl

open ConcreteSpec.Core in
example : bothEntriesRefuse r"fn main() -> u8 { let Option {} = 1; return 0; }"
    (.parser .outsideProduction ⟨29, 30, 1, 30, ⟨0⟩⟩) ⟨``Slice0Rules.AdmittedProduction, 3⟩ :=
  bothEntriesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl

-- Stage order (docs/decisions.md#decided-2026-11-28-refusal-precedence):
-- parser runs before Core checking on both routes, so both checked and unchecked
-- report AdmittedProduction@3 on abort() rather than checked arithmetic overflow.
open ConcreteSpec.Core in
example : bothEntriesRefuse r"fn main() -> u8 { let x: u8 = 255 + 1; abort(); }"
    (.parser .outsideProduction ⟨39, 44, 1, 40, ⟨0⟩⟩) ⟨``Slice0Rules.AdmittedProduction, 3⟩ :=
  bothEntriesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl

-- Stage-order refusal precedence controls across lexer, parser, surface preparation and Core.
open ConcreteSpec.Core in
example :
    bothEntriesRefuse r"fn main() -> u8 { return ; @ }"
      (.lexical .character ⟨27, 28, 1, 28, ⟨0⟩⟩) ⟨``Slice0Rules.Lexed, 2⟩ ∧
    bothEntriesRefuse r"fn main() -> u8 { return ; }"
      (.parser .unexpectedToken ⟨25, 26, 1, 26, ⟨0⟩⟩) ⟨``Slice0Rules.Parsed, 1⟩ ∧
    bothEntriesRefuse r"fn main() -> u8 { return missing }"
      (.parser .unexpectedToken ⟨33, 34, 1, 34, ⟨0⟩⟩) ⟨``Slice0Rules.Parsed, 1⟩ ∧
    bothEntriesRefuse r"fn main() -> u8 { return 255 + 1 @ }"
      (.lexical .character ⟨33, 34, 1, 34, ⟨0⟩⟩) ⟨``Slice0Rules.Lexed, 2⟩ ∧
    bothEntriesRefuse r"fn main() -> u8 { return 255 + 1 }"
      (.parser .unexpectedToken ⟨33, 34, 1, 34, ⟨0⟩⟩) ⟨``Slice0Rules.Parsed, 1⟩ ∧
    bothEntriesRefuse r"fn main() -> u8 { let Option {} = 1 }"
      (.parser .unexpectedToken ⟨36, 37, 1, 37, ⟨0⟩⟩) ⟨``Slice0Rules.Parsed, 1⟩ ∧
    bothEntriesRefuse r"fn main() -> u8 { let Option {} = 1"
      (.parser .unexpectedEnd ⟨35, 35, 1, 36, ⟨0⟩⟩) ⟨``Slice0Rules.Parsed, 1⟩ ∧
    bothEntriesRefuse r"let Option {} = 1"
      (.parser .unexpectedToken ⟨0, 3, 1, 1, ⟨0⟩⟩) ⟨``Slice0Rules.Parsed, 1⟩ :=
  ⟨bothEntriesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl,
   bothEntriesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl,
   bothEntriesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl,
   bothEntriesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl,
   bothEntriesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl,
   bothEntriesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl,
   bothEntriesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl,
   bothEntriesRefuse_of_sparse (by decide +kernel) (by decide +kernel) (by decide +kernel) rfl⟩

-- Complete neighbors advance past lexing and parsing to surface preparation or Core checking.
open ConcreteSpec.Core in
example :
    let missingBytes := r"fn main() -> u8 { return missing; }".toUTF8
    let missingCause : ConcreteSpec.StageInterface.RefusalCause :=
      .surface (.unknownLocal "missing" ⟨25, 32, 1, 26, ⟨0⟩⟩)
    ((Stages.Input.load "main.con" missingBytes).bind Stages.compile) = .error (.source missingCause) ∧
    ((Stages.Input.load "main.con" missingBytes).bind Stages.unchecked) = .error (.source missingCause) ∧
    missingCause.rule = ⟨``Slice0Rules.LocalBound, 1⟩ ∧
    ExactRefusal r"fn main() -> u8 { return 255 + 1; }"
      ⟨``Slice0Rules.AdditionFits, 1⟩ ⟨29, 30, 1, 30, ⟨0⟩⟩ ∧
    ((Stages.Input.load "main.con" r"fn main() -> u8 { return 255 + 1; }".toUTF8).bind Stages.unchecked).isOk = true ∧
    ((Stages.Input.load "main.con" r"fn main() -> u8 { return (42); }".toUTF8).bind Stages.compile).isOk = true ∧
    ((Stages.Input.load "main.con" r"fn main() -> u8 { return (42); }".toUTF8).bind Stages.unchecked).isOk = true := by
  refine ⟨Stages.KernelEval.load_compile_eq_error_of_sparse (by decide +kernel),
    Stages.KernelEval.load_unchecked_eq_error_of_sparse (by decide +kernel), rfl,
    exactRefusal_of_sparse (by decide +kernel),
    ?_,
    Stages.KernelEval.load_compile_isOk_of_sparse (by decide +kernel),
    ?_⟩
  · rw [Stages.KernelEval.load_unchecked_eq_sparse]; decide +kernel
  · rw [Stages.KernelEval.load_unchecked_eq_sparse]; decide +kernel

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

example : ∃ out, Stages.compile answerInput = .ok out ∧
    coreSemantics.observes (answerInput.path, out.core) exit42 := by
  refine ⟨answerOutput, answerCompiles, ?_⟩
  with_unfolding_all exact returnAtTwo rfl rfl rfl

example : ¬ ConformanceStatic ⟨⟨[], .lit 256, bindingSpan, bindingSpan⟩, []⟩ := by
  exact Bool.noConfusion

-- Source binder rules must be enforced before the spelling disappears from Core.
example :
    let input := (Stages.Input.load "main.con"
      r"fn main() -> u8 { let main: u8 = 42; return main; }".toUTF8).toOption.get (by rfl)
    Stages.unchecked input = .error (.source (.surface (.reservedBinder "main" ⟨22, 26, 1, 23, ⟨0⟩⟩))) :=
  Stages.KernelEval.unchecked_eq_error_of_sparse (by decide +kernel)

example :
    let input := (Stages.Input.load "main.con"
      r"fn main() -> u8 { let x: u8 = 42; return 0; }".toUTF8).toOption.get (by rfl)
    Stages.unchecked input = .error (.source (.core .slice0
      ⟨⟨0⟩, 34, 43, 1, 35⟩ [(⟨"binding"⟩, ⟨⟨0⟩, 22, 23, 1, 23⟩)] (.atPosition 1 (.unusedBinding ⟨0⟩)))) :=
  Stages.KernelEval.unchecked_eq_error_of_sparse (by decide +kernel)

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

private def trapBIR : BIR.Program :=
  ⟨[⟨[], [.binOvf .add .u8 0 1 (.imm .u8 200) (.imm .u8 56)], .condbr 1 1 [] 2 [.reg 0]⟩,
    ⟨[], [], .trap 0⟩, ⟨[(2, .int .u8)], [], .ret (.reg 2)⟩],
    [⟨.arithmeticOverflow, ⟨0⟩, ⟨34, 35⟩, ⟨"src/a.con", 2, 30⟩⟩]⟩

private theorem trapUnchecked : Stages.unchecked trapInput = .ok trapBIR := by
  rw [Stages.KernelEval.unchecked_eq_sparse]
  decide +kernel

example : ∃ core bir,
    UncheckedHandoffs (overflowInput "// x") core ∧ ConformanceStatic core ∧
    Stages.unchecked (overflowInput "// x") = .ok bir ∧
    coreSemantics.observes ("src/a.con", core) (overflowObservation "src/a.con") ∧
    coreSemantics.observes ("src/b.con", core) (overflowObservation "src/b.con") := by
  refine ⟨trapCore, trapBIR, ⟨trapStream, trapAst, rfl, trapParse, rfl⟩, ?_, trapUnchecked, ?_, ?_⟩
  · with_unfolding_all rfl
  · with_unfolding_all exact returnAtOne rfl rfl
  · with_unfolding_all exact returnAtOne rfl rfl

private def trapBIRLonger : BIR.Program :=
  { trapBIR with sites := [⟨.arithmeticOverflow, ⟨0⟩, ⟨39, 40⟩, ⟨"src/a.con", 2, 30⟩⟩] }

private theorem trapLongerUnchecked : Stages.unchecked (overflowInput "// longer") = .ok trapBIRLonger := by
  rw [Stages.KernelEval.unchecked_eq_sparse]
  decide +kernel

/-- Changing the comment changes the origin byte offsets. Both LLVM artifacts, and the
process observations projected from the two BIR runs, still agree. -/
example : ∃ a b,
    Stages.unchecked (overflowInput "// x") = .ok a ∧
    Stages.unchecked (overflowInput "// longer") = .ok b ∧
    a.sites ≠ b.sites ∧ Driver.Launcher.renderedBytes a = Driver.Launcher.renderedBytes b ∧
    birObservation a.sites (BIR.run a 2) = some (overflowObservation "src/a.con") ∧
    birObservation b.sites (BIR.run b 2) = some (overflowObservation "src/a.con") :=
  ⟨trapBIR, trapBIRLonger, trapUnchecked, trapLongerUnchecked, by decide, rfl, rfl, rfl⟩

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
  ⟨.aarch64Macos, 64, 4096, [samplePin, launcherPin, runtimePin, bodyAssemblerPin, runtimeAssemblerPin, linkerPin]⟩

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

def answerCore : Elab.Output :=
  answerOutput.core

theorem answerImageRefines : Refines admittedCoreSemantics (instant bytecodeObservation)
    (answerInput.path, answerCore) ⟨#[42]⟩ := by
  with_unfolding_all
    have obs : admittedCoreSemantics.observes (answerInput.path, answerCore) exit42 :=
      returnAtTwo rfl rfl rfl
    obtain ⟨q, reach, terminal⟩ := obs
    apply refinementsToInstant
    · exact fun e _ => runtimePermitted_all e
    · exact ⟨q, reach, (fun h => by rw [terminal] at h; cases h), terminal,
      show (admittedEvaluation _ q).events = _ by rw [terminal]; rfl⟩

theorem answerDoesNotReturn43 : ¬ admittedCoreSemantics.observes
    (answerInput.path, answerCore) (.returned 43 ByteArray.empty) := by
  with_unfolding_all
    intro bad
    obtain ⟨q, _, terminal⟩ := bad
    change Nat at q
    change admittedEvaluation (answerInput.path, answerCore) q = .finished
      (bytecodeObservation ⟨#[43]⟩) at terminal
    cases q with
    | zero => exact Evaluation.noConfusion (show Evaluation.running = _ from terminal)
    | succ q =>
      cases q with
      | zero => exact Evaluation.noConfusion (show Evaluation.running = _ from terminal)
      | succ q =>
        have conflict : exit42 = bytecodeObservation ⟨#[43]⟩ :=
          Evaluation.finished.inj (show Evaluation.finished exit42 = _ from terminal)
        have h : UInt8.ofNat 42 = UInt8.ofNat 43 := (Observation.returned.inj conflict).1
        exact (by decide : UInt8.ofNat 42 ≠ UInt8.ofNat 43) h

/-- A test platform with identity loading and immediate, byte-indexed exits. -/
def testPlatform (target : LCB.Target) (observe : ByteArray → Observation) :
    TargetReference Unit target where
  process := instant fun (bytes, _) => observe bytes
  Image := ByteArray
  decode := some
  machine := instant fun (bytes, _) => observe (bytes.getD ByteArray.empty)

def answerBIR : BIR.Program :=
  ⟨[⟨[], [.bin .add .u8 0 (.imm .u8 20) (.imm .u8 22)], .ret (.reg 0)⟩], []⟩

def answerImage : ByteArray := ⟨#[42]⟩

private def trapImage : ByteArray := ⟨#[134]⟩

private def trapBytecodeObservation (bytes : ByteArray) : Observation :=
  if bytes.data[0]? == some (134 : UInt8) then overflowObservation "src/a.con"
  else bytecodeObservation bytes

def testReference : TargetReference Unit sampleProfile.target :=
  testPlatform sampleProfile.target trapBytecodeObservation

/-- Regression tests select their reference by target just as production does. -/
def testRegistry : NativeReferenceRegistry :=
  fun target =>
    if h : target = sampleProfile.target then some ⟨Unit, h.symm ▸ testReference⟩ else none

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

def testExecutionPolicy : ExecutionPolicy Unit where
  stackAdequate _ _ _ _ := True
  launchAdmitted _ _ _ := True
  osLive _ _ _ := True
  stderrAndExitAvailable _ _ _ := True

theorem testAnchor :
    testExecutionPolicy.Anchors testNative :=
  ⟨rfl, rfl, rfl, rfl⟩

private theorem testImagePremises (image : ByteArray) (rest : List ByteArray) :
    ImagePremises testNative (image :: rest) image where
  linker := instantRefines _ _ _ _ rfl
  decoder env _ := ⟨⟨image, rfl⟩, (instantRefines _ _ (image, env) (image, env) rfl).1⟩
  decodedExecution env _ := (instantRefines _ _ (image, env) (image, env) rfl).2
  decodedLiveness _ _ h := h
  loader env _ _ := instantRefines _ _ image (image, env) rfl
  runtimeSafety env _ := (instantRefines _ _ (image, env) (image, env) rfl).1
  trapRenderingSafety env _ := (instantRefines _ _ (image, env) (image, env) rfl).1
  runtime env _ := (instantRefines _ _ (image, env) (image, env) rfl).2
  trapRendering env _ := (instantRefines _ _ (image, env) (image, env) rfl).2
  liveness env _ _ _ := ⟨_, instantObserves _ (image, env)⟩

def testLLVMBuild (bir : BIR.Program) (image : ByteArray) : LLVMBuild :=
  ⟨Driver.Launcher.renderedBytes bir, image, ByteArray.empty, [image, ByteArray.empty], image⟩

private theorem testLLVMPremises (bir : BIR.Program) (image : ByteArray)
    (route : trapBytecodeObservation
      (if (LLVM.print bir).toUTF8.data[0]? = some 10 then answerImage else trapImage) =
      trapBytecodeObservation image)
    (h : birSemantics.observes bir (trapBytecodeObservation image)) :
    LLVMPremises testNative bir (testLLVMBuild bir image) where
  printer := by
    obtain ⟨q, reach, terminal⟩ := h
    exact ⟨trivial, refinementsToInstant _ _ _ _ (fun e _ => runtimePermitted_all e)
      ⟨q, reach, (fun e => by rw [terminal] at e; cases e), terminal.trans (congrArg Evaluation.finished route.symm),
        show (birEvaluation bir q).events = _ by rw [terminal, ← route]; rfl⟩⟩
  toolchain _ := instantRefines _ _ _ _ route
  resolveLinkInputs := instantRefines _ _ _ _ rfl
  image := testImagePremises _ _

private theorem lcbSteps {i : LCBInput} {s t : Source.State} {fuel : Nat}
    (h : Source.Steps i.1 fuel s t) : Steps (lcbSemantics.step i) (some s) (some t) := by
  with_unfolding_all
    induction h with
    | zero _ => exact .nil _
    | succ h _ ih => exact .cons ⟨_, _, rfl, rfl, h⟩ ih

private theorem lcbToInstant {i : LCBInput} {value : Source.Value}
    (ret : Source.HasBehavior i.1 #[] (.returned value)) {B : Type}
    {f : B → Observation} {b : B} (project : lcbResult i.2.1 value = some (f b)) :
    Refines lcbSemantics (instant f) i b := by
  with_unfolding_all
    obtain ⟨s, init, _, q, steps, terminal⟩ := ret
    have result : lcbTerminal i (some q) = some (f b) := by simpa [lcbTerminal, terminal]
    apply refinementsToInstant
    · exact fun e _ => runtimePermitted_all e
    · exact ⟨some q, ⟨some s, by simp [lcbSemantics, init]; rfl, lcbSteps steps⟩,
      Or.inr (by rw [result]; rfl), result, by simp [lcbSemantics, result]⟩

theorem answerFrontend : Frontend answerInput answerOutput := by
  with_unfolding_all
    refine ⟨Stages.compile_lexes answerCompiles, Stages.compile_parses answerCompiles, ?_, ?_⟩
    · exact ((ElaborationContract.sound .admission) answerOutput.ast answerOutput.core rfl
        ⟨_, Stages.compile_parses answerCompiles⟩).2
    · have admitted : ∃ a, Admission.check answerOutput.core = .ok a := ⟨_, rfl⟩
      obtain ⟨a, h⟩ := admitted
      obtain ⟨same, tokens⟩ := Admission.check_evidence h
      have checked := Admission.admit_checked h
      rw [same] at checked
      exact ⟨a, h, same, tokens.trans rfl, checked⟩

theorem answerHandoffs : SharedHandoffs answerInput answerOutput := by
  refine ⟨⟨answerStream, rfl, rfl, answerParse⟩,
    Parse.lexStream_surfaceTokens_eq answerInput.loaded
      (show Lex.lexStream answerInput.stageSource = .ok answerStream from rfl),
    rfl, ⟨answerAdmitted, rfl, rfl, rfl⟩, rfl, by decide +kernel⟩

theorem answerOrigins : SiteOrigins answerInput.path answerOutput.core answerOutput.memory
    answerOutput.bir := by
  with_unfolding_all
    exact ⟨List.nil_sublist _, rfl⟩

private def declaredRevision := "add88486a8582c48ee64f6e4a5814da4b6bc72d6"

theorem pinnedRevision : pinnedLCBRevision = some declaredRevision := by
  with_unfolding_all rfl

private def testLCBBuild (bir : BIR.Program) (image : ByteArray) (assembly : String) : LCBBuild :=
  let (body, sites) := (LCB.emit bir).toOption.getD (⟨.word, #[], #[], #[]⟩, [])
  ⟨declaredRevision, compilerBuildIdentity, body, sites, (Runtime.qbe sites).toUTF8,
    assembly.toUTF8, (Runtime.qbe sites).toUTF8, image, ⟨#[4]⟩, [image, ⟨#[4]⟩], image⟩

private theorem testLCBPremises (bir : BIR.Program) (image : ByteArray) (assembly : String)
    (route : trapBytecodeObservation
      (if (testLCBBuild bir image assembly).runtimeInput.data[6]? = some 98
        then answerImage else trapImage) = trapBytecodeObservation image)
    (h : Refines lcbSemantics testNative.lcbBodyAssembly
      ((testLCBBuild bir image assembly).source, (testLCBBuild bir image assembly).sites,
        (testLCBBuild bir image assembly).runtimeInput)
      ((testLCBBuild bir image assembly).bodyAssembly, (testLCBBuild bir image assembly).runtimeInput)) :
    LCBPremises testNative (testLCBBuild bir image assembly) where
  nativeLowering _ _ := h
  compatibilityLowering _ _ := h
  runtimeLowering := instantRefines _ _ _ _ rfl
  assembler := instantRefines _ _ _ _ route
  resolveLinkInputs := instantRefines _ _ _ _ rfl
  image := testImagePremises _ _

theorem testLLVMHandoffs (bir : BIR.Program) (image : ByteArray) :
    LLVMHandoffs sampleProfile testTools testResolve bir (testLLVMBuild bir image) :=
  ⟨rfl, ⟨samplePin, _, rfl, rfl, rfl, .inl rfl⟩,
    ⟨launcherPin, _, rfl, rfl, rfl, .inr rfl⟩, ⟨linkerPin, _, rfl, rfl, rfl, rfl, rfl, rfl⟩⟩

private theorem assembleMacOS {f : Source.Function} {stack : StackMIR.Function}
    {asm : TypedA64.Function} (jobOK : validateJob (LCB.job f) = .ok ())
    (lower : StackMIR.lower f (planFrame f) = .ok stack)
    (stackOK : StackMIR.validate stack = .ok ())
    (select : TypedA64.select stack = .ok asm)
    (asmOK : TypedA64.validate asm = .ok ()) :
    ∃ text, LCB.assemble .aarch64Macos f = .ok text := by
  have render : ∃ text lines, TypedA64.renderWithWork asm LCB.bodySymbol = .ok (text, lines) := by
    simp only [TypedA64.renderWithWork, asmOK, bind, Except.bind]
    exact ⟨_, _, rfl⟩
  obtain ⟨text, lines, render⟩ := render
  have checked : ∃ work, validateJobWithWork (LCB.job f) = .ok work := by
    rw [← validateJobWithWork_result] at jobOK
    cases h : validateJobWithWork (LCB.job f) with
    | ok work => exact ⟨work, rfl⟩
    | error err =>
      rw [h] at jobOK
      cases jobOK
  obtain ⟨work, checked⟩ := checked
  refine ⟨".text\n" ++ text ++ ".subsections_via_symbols\n", ?_⟩
  have requested : ((LCB.job f).requested != EvidenceRequest.none) = false := rfl
  have body : (LCB.job f).code.body = f := rfl
  have layout : (LCB.job f).code.layout = planFrame f := rfl
  have symbol : (LCB.job f).code.symbol = LCB.bodySymbol := rfl
  simp only [LCB.assemble, Backend.EmitLCB.assembleFunction, compileFunction, compileFunctionWithWork,
    checked, bind, Except.bind, Except.mapError, requested, Bool.false_eq_true, ite_false, body,
    layout, lower, stackOK, select, asmOK, symbol, render]
  rfl


private theorem testLCBHandoffs (bir : BIR.Program) (image : ByteArray) (assembly : String)
    (emit : LCB.emit bir = .ok ((testLCBBuild bir image assembly).source, bir.sites))
    (sites : (testLCBBuild bir image assembly).sites = bir.sites)
    (job : validateJob (LCB.job (testLCBBuild bir image assembly).source) = .ok ())
    (assembled : LCB.assemble sampleProfile.target (testLCBBuild bir image assembly).source =
      .ok assembly) :
    LCBHandoffs sampleProfile testTools testResolve bir (testLCBBuild bir image assembly) := by
  exact ⟨pinnedRevision, rfl, sites.symm ▸ emit, job, Stages.prepareLCB_of_edges _ _ emit job, sites,
    rfl, ⟨assembly, assembled, rfl⟩, ⟨runtimePin, _, rfl, rfl, rfl, rfl, rfl⟩, ⟨bodyAssemblerPin, _, rfl, rfl, rfl, Or.inl rfl⟩,
    ⟨runtimeAssemblerPin, _, rfl, rfl, rfl, Or.inr ⟨rfl, rfl⟩⟩, ⟨linkerPin, _, rfl, rfl, rfl, rfl, rfl, rfl⟩⟩

private theorem coreTerminates (path : String) (core : Elab.Output) (o : Observation) (fuel : Nat)
    (h : coreEvaluation (path, core) fuel = .finished o)
    (obs : coreSemantics.observes (path, core) o) : SourceTerminates path core := by
  refine ⟨⟨o, obs⟩, fun run infinite => ?_⟩
  have running := evaluatorDiverges (evaluate := coreEvaluation) infinite fuel
  rw [h] at running
  cases running

theorem answerTerminates : SourceTerminates answerInput.path answerOutput.core admittedCoreSemantics := by
  with_unfolding_all
    refine ⟨⟨exit42, returnAtTwo rfl rfl rfl⟩, fun _ infinite => ?_⟩
    have running := evaluatorDiverges (evaluate := admittedEvaluation) infinite 2
    have terminal : admittedEvaluation (answerInput.path, answerOutput.core) 2 = .finished exit42 := rfl
    rw [terminal] at running
    cases running

private theorem trapStatic : ConformanceStatic trapCore := by
  with_unfolding_all
    rfl

private theorem trapTerminates : SourceTerminates trapInput.path trapCore :=
  coreTerminates _ _ (overflowObservation trapInput.path) 1 rfl (returnAtOne rfl rfl)

-- Check each closed stage in the kernel, then compose its result with
-- assembleMacOS. This avoids elaborator reduction through the indexed checks
-- and keeps their equation lemmas out of this module's environment.
private theorem answerBIRJob : validateJob (LCB.job (testLCBBuild answerBIR answerImage "").source) = .ok () := by
  decide +kernel

private theorem answerBIRAssembly : ∃ text, LCB.assemble .aarch64Macos (testLCBBuild answerBIR answerImage "").source = .ok text := by
  let f := (testLCBBuild answerBIR answerImage "").source
  let stack := (StackMIR.lower f (planFrame f)).toOption.getD ⟨#[], .word, #[], planFrame f, #[]⟩
  let asm := (TypedA64.select stack).toOption.getD ⟨#[], .word, 0, #[]⟩
  apply assembleMacOS answerBIRJob (stack := stack) (asm := asm)
  · dsimp only [f, stack]
    decide +kernel
  · dsimp only [f, stack]
    decide +kernel
  · dsimp only [f, stack, asm]
    decide +kernel
  · dsimp only [f, stack, asm]
    decide +kernel

private theorem trapBIRJob : validateJob (LCB.job (testLCBBuild trapBIR trapImage "").source) = .ok () := by
  decide +kernel

private theorem trapBIRAssembly : ∃ text, LCB.assemble .aarch64Macos (testLCBBuild trapBIR trapImage "").source = .ok text := by
  let f := (testLCBBuild trapBIR trapImage "").source
  let stack := (StackMIR.lower f (planFrame f)).toOption.getD ⟨#[], .word, #[], planFrame f, #[]⟩
  let asm := (TypedA64.select stack).toOption.getD ⟨#[], .word, 0, #[]⟩
  apply assembleMacOS trapBIRJob (stack := stack) (asm := asm)
  · dsimp only [f, stack]
    decide +kernel
  · dsimp only [f, stack]
    decide +kernel
  · dsimp only [f, stack, asm]
    decide +kernel
  · dsimp only [f, stack, asm]
    decide +kernel

private theorem firstLLVMByte (bir : BIR.Program) (first : String) (rest : List String)
    (pieces : ((LLVM.body bir).flatMap LLVM.Item.pieces).map LLVM.Piece.render = first :: rest)
    (nonempty : 0 < first.toUTF8.data.size) :
    (LLVM.print bir).toUTF8.data[0]? = first.toUTF8.data[0]? := by
  unfold LLVM.print LLVM.render LLVM.renderPieces
  rw [pieces, String.join_cons]
  change (first.toUTF8 ++ (String.join rest).toUTF8).data[0]? = _
  rw [ByteArray.data_append, Array.getElem?_append_left nonempty]

private theorem testLLVMAnswerMarker :
    (LLVM.print answerBIR).toUTF8.data[0]? = some 10 :=
  firstLLVMByte answerBIR "\n" _ rfl (by decide)

private theorem testLLVMTrapMarker :
    (LLVM.print trapBIR).toUTF8.data[0]? ≠ some 10 := by
  have byte : (LLVM.print trapBIR).toUTF8.data[0]? = some 100 :=
    firstLLVMByte trapBIR "declare " _ rfl (by decide)
  exact fun h => (by decide : (some 100 : Option UInt8) ≠ some 10) (byte.symm.trans h)

private theorem testLCBAnswerMarker : (Runtime.qbe []).toUTF8.data[6]? = some 98 := rfl

private theorem testLCBTrapMarker :
    (Runtime.qbe trapBIR.sites).toUTF8.data[6]? ≠ some 98 := by
  have byte : (Runtime.qbe trapBIR.sites).toUTF8.data[6]? = some 115 := rfl
  exact fun h => (by decide : (some 115 : Option UInt8) ≠ some 98) (byte.symm.trans h)

private theorem llvmWitness : LLVMNonvacuous testExecutionPolicy testNative
    testTools := by
  with_unfolding_all
    refine ⟨testAnchor, ?_⟩
    exact ⟨answerInput, answerOutput, testResolve, testLLVMBuild answerBIR answerImage, (), exit42,
      answerCompiles, by unfold BIRSlotsFit; decide, testLLVMHandoffs _ _,
      testLLVMPremises answerBIR answerImage (by
        exact congrArg trapBytecodeObservation (ite_eq_left testLLVMAnswerMarker))
        (returnAtOne rfl rfl),
      ⟨⟨trivial, trivial⟩, trivial, trivial⟩, answerTerminates, returnAtTwo rfl rfl rfl, instantObserves _ _⟩

private theorem lcbWitness : LCBNonvacuous testExecutionPolicy testNative
    testTools := by
  with_unfolding_all
    refine ⟨testAnchor, ?_⟩
    obtain ⟨assembly, assembled⟩ := answerBIRAssembly
    have jobOK := answerBIRJob
    let build := testLCBBuild answerBIR answerImage assembly
    have emit : LCB.emit answerBIR = .ok (build.source, build.sites) := rfl
    have adapter := (LCB.Proof.adapter_correct_run (p := answerBIR) rfl (LCB.Proof.emit_ok emit).1).1
    refine ⟨answerInput, answerOutput, testResolve, build, (), exit42, answerCompiles, by unfold BIRSlotsFit; decide,
      testLCBHandoffs _ _ assembly rfl rfl jobOK assembled,
      testLCBPremises answerBIR answerImage assembly (by
        exact congrArg trapBytecodeObservation (ite_eq_left testLCBAnswerMarker))
        (lcbToInstant (adapter 1 42 rfl) (by
          change lcbResult build.sites (LCB.word 42) = some (trapBytecodeObservation
            (if build.runtimeInput.data[6]? = some 98 then answerImage else trapImage))
          exact (show lcbResult build.sites (LCB.word 42) = some (trapBytecodeObservation answerImage)
            from rfl).trans (congrArg (some ∘ trapBytecodeObservation) (ite_eq_left testLCBAnswerMarker).symm))),
      ⟨⟨trivial, trivial⟩, trivial, trivial⟩, answerTerminates, returnAtTwo rfl rfl rfl, instantObserves _ _⟩

private theorem llvmUncheckedWitness : LLVMUncheckedNonvacuous testExecutionPolicy testNative
    testTools := by
  with_unfolding_all
    refine ⟨testAnchor, ?_⟩
    exact ⟨trapInput, trapCore, trapBIR, testResolve, testLLVMBuild trapBIR trapImage, (), 134, .overflow,
      ⟨⟨0⟩, ⟨"src/a.con", 2, 30⟩⟩, (overflowObservation "src/a.con").stderr,
      ⟨trapStream, trapAst, rfl, trapParse, rfl⟩, trapStatic, trapUnchecked, by unfold BIRSlotsFit; decide,
      ⟨testLLVMHandoffs _ _, testLLVMPremises trapBIR trapImage (by rw [ite_eq_right testLLVMTrapMarker]) (returnAtTwo rfl rfl rfl)⟩,
      ⟨⟨trivial, trivial⟩, trivial, trivial⟩, trapTerminates, returnAtOne rfl rfl, instantObserves _ _⟩

private theorem lcbUncheckedWitness : LCBUncheckedNonvacuous testExecutionPolicy testNative
    testTools := by
  with_unfolding_all
    refine ⟨testAnchor, ?_⟩
    obtain ⟨assembly, assembled⟩ := trapBIRAssembly
    have jobOK := trapBIRJob
    let build := testLCBBuild trapBIR trapImage assembly
    have emit : LCB.emit trapBIR = .ok (build.source, build.sites) := rfl
    have adapter := (LCB.Proof.adapter_correct_run (p := trapBIR) rfl (LCB.Proof.emit_ok emit).1).2.1
    have hRun : BIR.run trapBIR 2 = .trapped 0 := rfl
    have projection : lcbResult build.sites (LCB.word 256) =
        some (trapBytecodeObservation trapImage) := rfl
    exact ⟨trapInput, trapCore, trapBIR, testResolve, build, (), 134, .overflow,
      ⟨⟨0⟩, ⟨"src/a.con", 2, 30⟩⟩, (overflowObservation "src/a.con").stderr,
      ⟨trapStream, trapAst, rfl, trapParse, rfl⟩, trapStatic, trapUnchecked, by unfold BIRSlotsFit; decide,
      ⟨testLCBHandoffs _ _ assembly rfl rfl jobOK assembled,
        testLCBPremises trapBIR trapImage assembly (by
          rw [ite_eq_right (show build.runtimeInput.data[6]? ≠ _ from testLCBTrapMarker)])
          (lcbToInstant (i := (build.source, build.sites, build.runtimeInput))
          (adapter 2 0 hRun) (by
            change lcbResult build.sites (LCB.word 256) = some (trapBytecodeObservation
              (if build.runtimeInput.data[6]? = some 98 then answerImage else trapImage))
            rw [ite_eq_right (show build.runtimeInput.data[6]? ≠ _ from testLCBTrapMarker)]
            exact projection))⟩,
      ⟨⟨trivial, trivial⟩, trivial, trivial⟩, trapTerminates, returnAtOne rfl rfl, instantObserves _ _⟩

example : testRegistry sampleProfile.target = some ⟨Unit, testReference⟩ ∧
    NativeNonvacuous testExecutionPolicy testNative testTools :=
  ⟨rfl, llvmWitness, lcbWitness, llvmUncheckedWitness, lcbUncheckedWitness⟩

/-- The conditional composition contract cannot claim correctness by suppressing
all admitted environments, even for a registered test reference. -/
example (m : SharedModels sampleProfile.target) :
    ¬ CompileCorrectWith testRegistry m testReference
      {testExecutionPolicy with launchAdmitted := fun _ _ _ => False} testNative testTools := by
  intro conditional
  have correct := conditional rfl
  obtain ⟨anchor, _, _, _, build, env, _, _, _, _, _, ready, _⟩ := correct.2.2.2.2.1.1
  have impossible : testNative.launchAdmitted build.image env = False :=
    congrFun (congrFun anchor.2.1 build.image) env
  exact impossible ▸ ready.1.2

private def trapMIR : MIR.Program :=
  ⟨[⟨⟨0⟩, .add (.lit 200) (.lit 56) ⟨⟨0⟩, ⟨34, 35, 2, 30, trapInput.fileId⟩⟩ none⟩], .var ⟨0⟩⟩

private def evalTrapMIR (input : String × MIR.Program) : Nat → Evaluation
  | 0 => .running
  | _ + 1 =>
    match MIR.run input.2, residualMIROrigins input.2 with
    | .trap .arithmeticOverflow, [site] => .finished (trapObservation
        ⟨.arithmeticOverflow, ⟨0⟩, ⟨site.operator.start, site.operator.stop⟩,
         ⟨input.1, site.operator.line, site.operator.column⟩⟩)
    | _, _ => .stuck

/-- The formerly contradictory unchecked edge has a successful execution with full
diagnostics on both sides, using MIR.run for the target outcome. -/
example : OriginWellFormed trapCore ∧ ConformanceStatic trapCore ∧
    Graph MIR.lowerUnchecked trapCore trapMIR ∧ residualMIROrigins trapMIR = trapCore.sites ∧
    Nonempty (Simulates coreSemantics (evaluatorSemantics evalTrapMIR)
      (trapInput.path, trapCore) (trapInput.path, trapMIR)) := by
  with_unfolding_all
    refine ⟨⟨by decide, rfl⟩, trapStatic, rfl, rfl, ⟨?_⟩⟩
    exact evaluatorSimulation (left := coreEvaluation) (right := evalTrapMIR)
      id (fun _ => 0) rfl (fun n => by cases n <;> rfl) (fun _ => .inl rfl)
      (fun n => ⟨n, Nat.le_refl n⟩) (fun n => by cases n <;> intro h <;> cases h)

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

private def mixedMemory : Memory.Program := Memory.lower
  ⟨[⟨⟨0⟩, .add (.lit 1) (.lit 2) firstOrigin (some 3)⟩,
    ⟨⟨1⟩, .add (.lit 200) (.lit 56) secondOrigin none⟩], .var ⟨1⟩⟩

/-- The later operation remains lexical column 10 and occupies residual index zero. -/
example : ∃ bir o, OriginWellFormed mixedCore ∧ SSA.lower "mix.con" mixedMemory = .ok bir ∧
    SiteOrigins "mix.con" mixedCore mixedMemory bir ∧
    admittedDiagnosticOrigins mixedCore = residualOrigins mixedMemory ∧
    admittedEvaluation ("mix.con", mixedCore) 2 = .finished o ∧
    birObservation bir.sites (BIR.run bir 2) = some o ∧
    o = trapObservation ⟨.arithmeticOverflow, ⟨0⟩, ⟨9, 10⟩, ⟨"mix.con", 1, 10⟩⟩ := by
  let bir : BIR.Program :=
    ⟨[⟨[], [.bin .add .u8 0 (.imm .u8 1) (.imm .u8 2),
          .binOvf .add .u8 1 2 (.imm .u8 200) (.imm .u8 56)], .condbr 2 1 [] 2 [.reg 1, .reg 0]⟩,
      ⟨[], [], .trap 0⟩, ⟨[(3, .int .u8), (4, .int .u8)], [], .ret (.reg 3)⟩],
      [⟨.arithmeticOverflow, ⟨0⟩, ⟨9, 10⟩, ⟨"mix.con", 1, 10⟩⟩]⟩
  with_unfolding_all
    refine ⟨bir, _, ⟨by decide, rfl⟩, ?_, ⟨.cons _ (List.Sublist.refl _), rfl⟩, rfl, rfl, rfl, rfl⟩
    dsimp only [bir]
    cbv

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
