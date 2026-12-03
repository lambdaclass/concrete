import Concrete.ListLemmas
import Concrete.Interfaces.Formation
import Concrete.Lex
import Concrete.Interfaces.Behavior
import Concrete.Backend.Observation
import Concrete.Backend.Runtime
import Concrete.Backend.LCBJob
import Concrete.Interfaces.SurfaceElaboration
import ConcreteSpec.StageGrammar

namespace Concrete.Interfaces

open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Contracts (ProcessEvent Semantics EvidenceKind Graph)

inductive Observation where
  | returned (status : UInt8) (stderr : ByteArray)
  | trapped (status : UInt8) (kind : TrapKind) (site : FileSpan) (stderr : ByteArray)
  | startupRefused (status : UInt8) (stderr : ByteArray)
  | resourceExhausted

def Observation.stderr : Observation → ByteArray
  | .returned _ bytes | .trapped _ _ _ bytes | .startupRefused _ bytes => bytes
  | .resourceExhausted => ByteArray.empty

open Concrete.Contracts (Steps)

/-- Match representation checkpoints along target executions. The source
can choose a path that follows the target's allocation and control decisions.
A target step that takes no source steps strictly decreases the rank. -/
structure CheckpointSimulation {A B E O : Type} (s : Semantics A E) (t : Semantics B E)
    (sourceResult : A → s.State → O → Prop) (targetResult : B → t.State → O → Prop)
    (a : A) (b : B) where
  related : s.State → t.State → Prop
  rank : s.State → t.State → Nat
  targetInitial : ∀ q, t.initial b q → ∃ p, s.initial a p ∧ related p q
  targetAdvance : ∀ p q q', s.finite a p → t.finite b q → related p q → t.step b q q' →
    let atOld := fun x y => s.step a x y ∧ related y q
    (∃ before after, Steps atOld p before ∧ s.step a before after ∧ related after q') ∨
    (related p q' ∧ rank p q' < rank p q)
  targetFinish : ∀ p q o, s.finite a p → t.finite b q → related p q → targetResult b q o →
    ∃ p', Steps (fun x y => s.step a x y ∧ related y q) p p' ∧
      sourceResult a p' o ∧ s.trace a p' = t.trace b q

/-- The registry owns the function value and uses it for both execution and the proof graph. -/
structure Stage (Input Failure Output : Type) where
  run : Input → Except Failure Output
  kind : EvidenceKind
  inputInvariant : Input → Prop
  outputInvariant : Output → Prop
  success : Input → Output → Prop
  refusal : Input → Failure → Prop
  trust : Input → Output → Prop := fun _ _ => True

def Stage.Trusted {A R B : Type} (edge : Stage A R B) : Prop :=
  ∀ a b, edge.inputInvariant a → Graph edge.run a b → edge.trust a b

def Stage.Validated {A R B : Type} (edge : Stage A R B) : Prop :=
  (∀ a b, edge.inputInvariant a → Graph edge.run a b →
    edge.outputInvariant b ∧ edge.success a b) ∧
  (∀ a r, edge.inputInvariant a → edge.run a = .error r → edge.refusal a r)

/-- Completeness of a stage: the registered run returns an output satisfying its full
success contract for every input in its domain. -/
def Stage.TotalSuccess {A R B : Type} (edge : Stage A R B) : Prop :=
  ∀ a, edge.inputInvariant a →
    ∃ b, edge.run a = .ok b ∧ edge.outputInvariant b ∧ edge.success a b

theorem Stage.totalSuccess_iff_validated {A R B : Type} (edge : Stage A R B)
    (noRefusal : ∀ a r, edge.inputInvariant a → ¬ edge.refusal a r) :
    edge.TotalSuccess ↔ edge.Validated := by
  constructor
  · intro total
    constructor
    · intro a b ha ran
      obtain ⟨out, ok, post⟩ := total a ha
      exact Except.ok.inj (ok.symm.trans ran) ▸ post
    · intro a r ha refused
      obtain ⟨_, ok, _⟩ := total a ha
      cases ok.symm.trans refused
  · intro valid a ha
    cases ran : edge.run a with
    | ok b => exact ⟨b, rfl, valid.1 a b ha ran⟩
    | error r => exact (noRefusal a r ha (valid.2 a r ha ran)).elim

def Stage.Checks {A R B : Type} (edge : Stage A R B) : Prop :=
  edge.Validated ∧ edge.Trusted

def Stage.Compatible {A R B S C : Type} (left : Stage A R B) (right : Stage B S C) : Prop :=
  ∀ b, left.outputInvariant b → right.inputInvariant b

/-- Composition uses heterogeneous stage entries directly, including their refusal channels. -/
inductive Pipeline : Type → Type → Type 1 where
  | done {A : Type} : Pipeline A A
  | next {A R B C : Type} (edge : Stage A R B)
      (rest : Pipeline B C) : Pipeline A C

def Pipeline.run {A C : Type} (pipeline : Pipeline A C) (input : A) :
    Except (Σ R : Type, R) C :=
  match pipeline with
  | .done => .ok input
  | .next stage rest =>
    match stage.run input with
    | .error failure => .error ⟨_, failure⟩
    | .ok output => rest.run output

inductive Pipeline.Validated : {A B : Type} → Pipeline A B → Prop where
  | done {A : Type} : Validated (.done : Pipeline A A)
  | last {A R B : Type} {edge : Stage A R B} : edge.Validated → Validated (.next edge .done)
  | next {A R B S C D : Type} {edge : Stage A R B} {after : Stage B S C}
      {rest : Pipeline C D} : edge.Validated → edge.Compatible after →
      Validated (.next after rest) → Validated (.next edge (.next after rest))

def Pipeline.Trusted {A B : Type} : Pipeline A B → Prop
  | .done => True
  | .next edge rest => edge.Trusted ∧ rest.Trusted

def Pipeline.Sound {A B : Type} (pipeline : Pipeline A B) : Prop :=
  pipeline.Validated ∧ pipeline.Trusted

def Pipeline.Ready {A B : Type} (pipeline : Pipeline A B) (input : A) : Prop :=
  match pipeline with
  | .done => True
  | .next edge _ => edge.inputInvariant input

/-- Obligations on a candidate, independent of the registered producer. -/
def Stage.Accepts {A R B : Type} (edge : Stage A R B) (input : A) (output : B) : Prop :=
  edge.outputInvariant output ∧ edge.success input output ∧ edge.trust input output

/-- A chain of intermediate candidates satisfying the obligations of each stage. -/
def Pipeline.Certified {A B : Type} (pipeline : Pipeline A B) (input : A) (output : B) : Prop :=
  match pipeline with
  | .done => input = output
  | .next edge rest => ∃ middle, edge.Accepts input middle ∧ rest.Certified middle output

/-- A successful run retains the exact intermediate values, their invariants,
and the verified and trusted correspondence obligations at each edge. -/
def Pipeline.Corresponds {A B : Type} (pipeline : Pipeline A B) (input : A) (output : B) : Prop :=
  match pipeline with
  | .done => input = output
  | .next edge rest =>
    ∃ middle, Graph edge.run input middle ∧ edge.Accepts input middle ∧ rest.Corresponds middle output

theorem Pipeline.Corresponds.certified {A B : Type} {pipeline : Pipeline A B}
    {input : A} {output : B} (h : pipeline.Corresponds input output) :
    pipeline.Certified input output := by
  induction pipeline with
  | done => exact h
  | next edge rest ih =>
    obtain ⟨middle, _, accepts, tail⟩ := h
    exact ⟨middle, accepts, ih tail⟩

/-- Checker evidence for a proposed chain. Each checker establishes its stage's obligations
given the input invariant. Adjacent stages supply those invariants by compatibility. -/
inductive Pipeline.ChecksAccept : {A B : Type} → Pipeline A B → A → B → Prop where
  | done {A : Type} (input : A) : ChecksAccept Pipeline.done input input
  | next {A R B C : Type} {edge : Stage A R B} {rest : Pipeline B C}
      {input : A} {middle : B} {output : C} :
      (edge.inputInvariant input → edge.Accepts input middle) →
      (∀ b, edge.outputInvariant b → rest.Ready b) →
      ChecksAccept rest middle output → ChecksAccept (.next edge rest) input output

theorem Pipeline.certified_of_accepts {A B : Type} {pipeline : Pipeline A B}
    {input : A} {output : B} (ready : pipeline.Ready input)
    (checks : pipeline.ChecksAccept input output) : pipeline.Certified input output := by
  induction checks with
  | done => rfl
  | next check compatible _ ih =>
    have accepts := check ready
    exact ⟨_, accepts, ih (compatible _ accepts.1)⟩

theorem Pipeline.compose {A B : Type} {pipeline : Pipeline A B}
    (validated : pipeline.Validated) (trusted : pipeline.Trusted)
    {input : A} {output : B} (ready : pipeline.Ready input)
    (ran : pipeline.run input = .ok output) : pipeline.Corresponds input output := by
  induction validated with
  | done => exact Except.ok.inj ran
  | @last _ _ _ edge proof =>
    change (match edge.run input with
      | .error failure => Except.error (⟨_, failure⟩ : Σ R : Type, R)
      | .ok middle => Except.ok middle) = Except.ok output at ran
    cases h : edge.run input with
    | error failure => rw [h] at ran; cases ran
    | ok middle =>
      have same : middle = output := by rw [h] at ran; exact Except.ok.inj ran
      subst output
      have checked := proof.1 _ _ ready h
      exact ⟨middle, h, ⟨checked.1, checked.2, trusted.1 _ _ ready h⟩, rfl⟩
  | @next _ _ _ _ _ _ edge after rest proof compatible _ ih =>
    change (match edge.run input with
      | .error failure => Except.error (⟨_, failure⟩ : Σ R : Type, R)
      | .ok middle => (Pipeline.next after rest).run middle) = .ok output at ran
    cases h : edge.run input with
    | error failure => rw [h] at ran; cases ran
    | ok middle =>
      rw [h] at ran
      have checked := proof.1 _ _ ready h
      exact ⟨middle, h, ⟨checked.1, checked.2, trusted.1 _ _ ready h⟩,
        ih trusted.2 (compatible middle checked.1) ran⟩

/-- Boundary compatibility between two sequentially composed pipelines: when both are
non-empty, the final stage of `left` establishes the input invariant of the first stage
of `right`. An empty pipeline (`.done`) imposes no extra boundary obligation. -/
def Pipeline.Compatible {A B C : Type} : Pipeline A B → Pipeline B C → Prop
  | .done, _ => True
  | _, .done => True
  | .next edge .done, .next after _ => edge.Compatible after
  | .next _ (.next nextEdge rest), right => Pipeline.Compatible (.next nextEdge rest) right

/-- Sequential composition of two heterogeneous stage pipelines. -/
def pipelineAppend {A B C : Type} : Pipeline A B → Pipeline B C → Pipeline A C
  | .done, right => right
  | .next edge rest, right => .next edge (pipelineAppend rest right)

theorem pipelineAppend_done_left {A B : Type} (right : Pipeline A B) :
    pipelineAppend .done right = right := rfl

theorem pipelineAppend_done_right {A B : Type} (left : Pipeline A B) :
    pipelineAppend left .done = left := by
  induction left with
  | done => rfl
  | next edge rest ih => simp only [pipelineAppend, ih]

theorem pipelineAppend_assoc {A B C D : Type}
    (first : Pipeline A B) (second : Pipeline B C) (third : Pipeline C D) :
    pipelineAppend (pipelineAppend first second) third =
      pipelineAppend first (pipelineAppend second third) := by
  induction first with
  | done => rfl
  | next edge rest ih => simp only [pipelineAppend, ih]

/-- Executing `pipelineAppend left right` is exact sequential monadic bind of `left.run`
followed by `right.run`. -/
theorem pipelineAppend_run {A B C : Type}
    (left : Pipeline A B) (right : Pipeline B C) (input : A) :
    (pipelineAppend left right).run input = (left.run input).bind right.run := by
  induction left with
  | done => rfl
  | next edge rest ih =>
    simp only [pipelineAppend, Pipeline.run]
    cases edge.run input with
    | error failure => rfl
    | ok output => exact ih right output

theorem pipelineAppend_run_ok_iff {A B C : Type}
    (left : Pipeline A B) (right : Pipeline B C) (input : A) (output : C) :
    (pipelineAppend left right).run input = .ok output ↔
      ∃ middle, left.run input = .ok middle ∧ right.run middle = .ok output := by
  rw [pipelineAppend_run]
  cases hLeft : left.run input with
  | error failure => simp [Except.bind]
  | ok middle => simp [Except.bind]

theorem Pipeline.corresponds_run {A B : Type} {pipeline : Pipeline A B} {input : A} {output : B}
    (corr : pipeline.Corresponds input output) : pipeline.run input = .ok output := by
  induction pipeline with
  | done => exact congrArg Except.ok corr
  | next edge rest ih =>
    obtain ⟨middle, hGraph, _, hRest⟩ := corr
    unfold Graph at hGraph
    simp only [Pipeline.run, hGraph]
    exact ih hRest

theorem pipelineAppend_validated {A B C : Type} {left : Pipeline A B} {right : Pipeline B C}
    (hLeft : left.Validated) (hRight : right.Validated) (hCompat : left.Compatible right) :
    (pipelineAppend left right).Validated := by
  induction hLeft with
  | done => exact hRight
  | @last _ _ _ edge hEdge =>
    cases right with
    | done => exact .last hEdge
    | next after rest => exact .next hEdge hCompat hRight
  | @next _ _ _ _ _ _ edge after rest hEdge hEdgeCompat _ ih =>
    cases right with
    | done =>
      have hRest := ih .done trivial
      exact .next hEdge hEdgeCompat hRest
    | next rEdge rRest =>
      exact .next hEdge hEdgeCompat (ih hRight hCompat)

theorem pipelineAppend_trusted {A B C : Type} (left : Pipeline A B) (right : Pipeline B C) :
    (pipelineAppend left right).Trusted ↔ left.Trusted ∧ right.Trusted := by
  induction left with
  | done => simp [pipelineAppend, Pipeline.Trusted]
  | next edge rest ih =>
    simp only [pipelineAppend, Pipeline.Trusted, ih, and_assoc]

theorem pipelineAppend_sound {A B C : Type} {left : Pipeline A B} {right : Pipeline B C}
    (hLeft : left.Sound) (hRight : right.Sound) (hCompat : left.Compatible right) :
    (pipelineAppend left right).Sound :=
  ⟨pipelineAppend_validated hLeft.1 hRight.1 hCompat,
    (pipelineAppend_trusted left right).mpr ⟨hLeft.2, hRight.2⟩⟩

/-- Correspondence across `pipelineAppend left right` decomposes at the exact intermediate
value `middle : B` handed from `left` to `right`. -/
theorem pipelineAppend_corresponds {A B C : Type}
    (left : Pipeline A B) (right : Pipeline B C) (input : A) (output : C) :
    (pipelineAppend left right).Corresponds input output ↔
      ∃ middle, left.Corresponds input middle ∧ right.Corresponds middle output := by
  induction left with
  | done =>
    simp only [pipelineAppend, Pipeline.Corresponds]
    constructor
    · intro h; exact ⟨input, rfl, h⟩
    · rintro ⟨middle, rfl, h⟩; exact h
  | next edge rest ih =>
    simp only [pipelineAppend, Pipeline.Corresponds]
    constructor
    · rintro ⟨stepOut, hGraph, hAccept, hRest⟩
      obtain ⟨middle, hLeft, hRight⟩ := (ih right stepOut).mp hRest
      exact ⟨middle, ⟨stepOut, hGraph, hAccept, hLeft⟩, hRight⟩
    · rintro ⟨middle, ⟨stepOut, hGraph, hAccept, hLeft⟩, hRight⟩
      exact ⟨stepOut, hGraph, hAccept, (ih right stepOut).mpr ⟨middle, hLeft, hRight⟩⟩

theorem pipelineAppend_corresponds_of_run {A B C : Type}
    {left : Pipeline A B} {right : Pipeline B C}
    (hLeft : left.Sound) (hRight : right.Sound) (hCompat : left.Compatible right)
    {input : A} {output : C}
    (ready : (pipelineAppend left right).Ready input)
    (ran : (pipelineAppend left right).run input = .ok output) :
    ∃ middle, left.run input = .ok middle ∧ right.run middle = .ok output ∧
      left.Corresponds input middle ∧ right.Corresponds middle output := by
  have hSound := pipelineAppend_sound hLeft hRight hCompat
  have hCorr := Pipeline.compose hSound.1 hSound.2 ready ran
  obtain ⟨middle, hL, hR⟩ := (pipelineAppend_corresponds left right input output).mp hCorr
  exact ⟨middle, Pipeline.corresponds_run hL, Pipeline.corresponds_run hR, hL, hR⟩

theorem Pipeline.compatible_append_right_of_next {A B R C D : Type}
    (first : Pipeline A B) (edge : Stage B R C) (rest : Pipeline C D) :
    first.Compatible (pipelineAppend (.next edge .done) rest) ↔
      first.Compatible (.next edge .done) := by
  induction first with
  | done => rfl
  | next _ tail ih =>
    cases tail with
    | done => rfl
    | next _ _ => exact ih edge

theorem Pipeline.compatible_append_left_of_next {A B R C D E : Type}
    (first : Pipeline A B) (edge : Stage B R C) (rest : Pipeline C D) (after : Pipeline D E) :
    (pipelineAppend first (.next edge rest)).Compatible after ↔
      (Pipeline.next edge rest).Compatible after := by
  induction first with
  | done => rfl
  | next _ tail ih =>
    cases tail with
    | done => cases after <;> rfl
    | next _ _ => cases after <;> exact ih edge

private def fileSpan (span : ConcreteSpec.Surface0.Span) : FileSpan :=
  ⟨span.fileId, span.start, span.stop, span.line, span.column⟩

private def decodedValue : Concrete.Lex.LosslessValue → Option TokenValue
  | .parsed (.fixed kind _) => if h : Terminal.HasPayload kind = false then some (.fixed kind h) else none
  | .parsed (.name name) => some (.name name)
  | .parsed (.integer value radix suffix) => some (.integer value radix suffix)
  | .stringLiteral text => some (.stringLiteral text.toUTF8.data.toList)
  | .byteLiteral byte => some (.byteLiteral byte)
  | .label name => some (.label ⟨name⟩)

private def referencePiece : Concrete.Lex.Piece → Option (FileSpan × Option TokenValue)
  | .token value span => (decodedValue value).map fun token => (fileSpan span, some token)
  | .whitespace span | .lineComment span => some (fileSpan span, none)

private def retainedPieces (stream : TokenStream) : List (FileSpan × Option TokenValue) :=
  (stream.tokens.toList.zipIdx.flatMap fun (token, index) =>
    (stream.trivia[index]?.getD #[]).toList.map (fun piece => (piece.span, none)) ++
      [(token.decoded.span, some token.decoded.value)]) ++
    (stream.trivia[stream.tokens.size]?.getD #[]).toList.map (fun piece => (piece.span, none))

/-- The proved lossless lexer gives the fixed lexical meaning of the retained bytes,
including token boundaries, trivia and the full decoded payloads. -/
def Lexes (source : Source) (stream : TokenStream) : Prop :=
  stream.source = source ∧ stream.parserView.WF ∧
  ∃ file, source.project.files[source.entryFile.index]? = some file ∧
    ∃ bytes, reconstruct source.entryFile stream.tokens stream.trivia = some bytes ∧
      bytes.data.toList = file.source.toBytes ∧
      ∃ reference, Concrete.Lex.lexLossless bytes source.entryFile = .ok reference ∧
        reference.pieces.mapM referencePiece = some (retainedPieces stream)

def LexRefuses (source : Source) (failure : LexRefusal) : Prop :=
  match source.project.fileAt source.entryFile with
  | none => failure = .missingFile source.entryFile
  | some file =>
    let bytes : ByteArray := ⟨file.source.toBytes.toArray⟩
    match failure with
    | .missingFile _ => False
    | .source cause => Concrete.Lex.lexLossless bytes source.entryFile = .error (.source cause)

/-- Each slice contributes a repository rule over that member of the AST and Core
families. Slice 0 uses the canonical injections of the shared carriers. -/
def SliceElaboration (slice : Slice) (project : Project)
    (ast : SurfaceAST ConcreteSpec.StageGrammar.sliceASTExtra slice)
    (result : Except ElabRefusal (AdmissionInput (sliceLanguage slice))) : Prop :=
  if h : slice = slice0 then
    match ast with
    | .inl tree => ∃ program, Concrete.Elab.surfaceProgram tree = some program ∧
        .ok (.pending project (.zero program) (congrArg sliceLanguage h)) = result
    | .inr _ => False
  else result = .error (.unsupportedSlice slice)

/-- Origin maps enumerate emitted copies as well as discharged and residual operations. -/
def PreservesOrigins (source target : List Origin) : Prop :=
  (∀ o ∈ target, o ∈ source) ∧ (∀ o ∈ source, o ∈ target)

def CFG.origins {P I T : Type} (graph : CFG P (LocatedOp I) T)
    (termOrigins : T → List Origin) : List Origin :=
  graph.blocks.toList.flatMap fun block =>
    block.body.map LocatedOp.origin ++ block.boundaryOrigins ++ termOrigins block.ending

def Terminator.origins {A C : Type} : Terminator A C → List Origin
  | .trap _ origin => [origin]
  | _ => []

def Read.identity {Ty : Type} {ty : Ty} : Read Ty (Literal Ty) ty → OperandRead
  | .literal value => .literal value.encoding
  | .copy place => .copy place.root place.path
  | .move place => .move place.root place.path

def Args.identities {Ty : Type} {types : List Ty} :
    Args (Read Ty (Literal Ty)) types → List (Ty × OperandRead)
  | .nil => []
  | @Args.cons _ _ ty _ read rest => (ty, read.identity) :: rest.identities

structure MIR.Occurrence (Ty : Type) where
  fn : FnId
  block : BlockId
  index : Nat
  origin : Origin
  opcode : Opcode
  operands : List (Ty × OperandRead)
  checks : List OperationCheck

def MIR.operations {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (mir : MIR lang profile) : List (MIR.Occurrence Ty) :=
  mir.functions.flatMap fun (fn, _, graph) =>
    graph.blocks.toList.flatMap fun block =>
      block.body.zipIdx.filterMap fun (inst, index) => match inst.instruction with
        | @MIRInst.op _ _ opcode _ _ _ _ args checks addresses =>
          some ⟨fn, block.id, index, inst.origin, .operator opcode,
            args.identities ++ addresses.map (fun p => (p.1, .address p.2.root p.2.path)), checks⟩
        | .call callee _ args checks =>
          some ⟨fn, block.id, index, inst.origin, .call callee,
            args.map (fun arg => (arg.1, arg.2.identity)), checks⟩
        | _ => none

def MIR.Occurrence.Justifies {language : CoreLanguage}
    (op : MIR.Occurrence language.operands.Ty) (check : OperationCheck)
    (d : Discharge language) : Prop :=
  check.disposition = .discharged ∧ op.origin.operation = d.operation ∧
  op.origin.evidenceKey = d.key ∧ check.discriminator = d.obligation.discriminator ∧
  check.trap = d.trap ∧ op.operands = d.operands

/-- Enumerate actual emitted operations. Each Core condition is handled at that occurrence,
and every discharge is consumed once at an occurrence with exactly the same typed reads. -/
def ConsumesEvidence {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (core : CoreInput language) (discharges : Discharges language)
    (mir : MIR lang profile) : Prop :=
  ((mir.operations.map fun op => (op.fn, op.block, op.index)).Nodup) ∧
  (∀ site opcode conditions, core.machineProgram.ConditionsAt site opcode conditions → conditions ≠ [] →
    ∃ op ∈ mir.operations, op.origin.operation = site ∧ op.opcode = opcode) ∧
  (∀ op ∈ mir.operations,
    ∃ conditions, core.machineProgram.ConditionsAt op.origin.operation op.opcode conditions ∧
      (op.checks.map OperationCheck.discriminator).Nodup ∧
      conditions = op.checks.map (fun check => ⟨check.discriminator, check.trap, op.operands⟩) ∧
      (∀ callee, op.opcode = .call callee →
        ∃ args, (op.origin.operation, .call callee args) ∈ core.machineProgram.operations ∧
          args.mapM language.argumentRead = some op.operands) ∧
      ∀ check ∈ op.checks, check.disposition = .discharged →
        ∃ d, discharges.Contains op.origin.operation d ∧ op.Justifies check d) ∧
  (∀ site d, discharges.Contains site d →
    ∃ op ∈ mir.operations, ∃ check ∈ op.checks, op.Justifies check d ∧
      ∀ other ∈ mir.operations, ∀ c ∈ other.checks, other.Justifies c d →
        other = op ∧ c = check) ∧ core.ArgumentsWF

def MIR.origins {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (mir : MIR lang profile) : List Origin :=
  mir.functions.flatMap fun fn => fn.2.2.origins Terminator.origins

def Memory.origins {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (memory : Memory lang profile) : List Origin :=
  memory.functions.flatMap fun fn => fn.2.2.origins Terminator.origins

def CFG.registerOrigins {P I S T : Type} (graph : CFG P (RegOp I S) T)
    (termOrigins : T → List Origin) : List Origin :=
  graph.blocks.toList.flatMap fun block =>
    (block.body.filterMap fun
      | .located origin _ => some origin
      | .synthetic .. => none) ++ block.boundaryOrigins ++ termOrigins block.ending

def SSA.origins {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (ssa : SSA lang profile) : List Origin :=
  ssa.functions.flatMap fun fn => fn.2.2.registerOrigins Terminator.origins

def BIR.origins {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : BIR lang profile) : List Origin :=
  bir.functions.flatMap fun fn => fn.2.2.registerOrigins fun
    | .trap slot => (bir.sites[slot.index]?.map TrapEntry.origin).toList
    | _ => []

def BIR.TrapSlotsWF {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : BIR lang profile) : Prop :=
  ∀ fn ∈ bir.functions, ∀ block ∈ fn.2.2.blocks.toList, ∀ slot,
    block.ending = .trap slot → ∃ entry, bir.sites[slot.index]? = some entry

def LegacySSA.origins {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (ssa : LegacySSA lang profile) : List Origin :=
  ssa.functions.flatMap fun fn => fn.2.2.origins Terminator.origins

def LegacyBIR.origins {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : LegacyBIR lang profile) : List Origin :=
  bir.functions.flatMap fun fn => fn.2.2.origins fun
    | .trap slot => (bir.sites[slot.index]?.map TrapEntry.origin).toList
    | _ => []

def LegacyBIR.TrapSlotsWF {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : LegacyBIR lang profile) : Prop :=
  ∀ fn ∈ bir.functions, ∀ block ∈ fn.2.2.blocks.toList, ∀ slot,
    block.ending = .trap slot → ∃ entry, bir.sites[slot.index]? = some entry

/-- Mutable roots that survive promotion to SSA locals, in source table order. -/
def Memory.materializedMutableLocals {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (memory : Memory lang profile) : AList FnId (List PlaceId) :=
  List.map (fun (fn, roots) =>
    let classes := (AList.lookup memory.storage fn).getD []
    (fn, roots.filter fun root => AList.lookup classes root == some .materialized)) memory.mutableLocals

/-- Every materialized root gets the spec layout. Virtual roots need no byte allocation. -/
def LayoutsMatch {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (layout : LayoutOf Ty) (memory : Memory lang profile) : Prop :=
  (∀ fn locals graph, (fn, locals, graph) ∈ memory.functions →
    ∀ place ty, (place, ty) ∈ locals →
      ∃ classes, AList.lookup memory.storage fn = some classes ∧
        (AList.lookup classes place = some .virtual ∨
          (AList.lookup classes place = some .materialized ∧
            ∃ slots description, AList.lookup memory.layouts fn = some slots ∧
              AList.lookup slots place = some description ∧
              layout memory.declarations profile.memoryTarget ty = some description))) ∧
  ∀ fn slots place description, (fn, slots) ∈ memory.layouts → (place, description) ∈ slots →
    ∃ locals graph ty classes, (fn, locals, graph) ∈ memory.functions ∧ (place, ty) ∈ locals ∧
      AList.lookup memory.storage fn = some classes ∧
      AList.lookup classes place = some .materialized ∧ layout memory.declarations profile.memoryTarget ty = some description

def MIR.Escapes {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (mir : MIR lang profile) (fn : FnId) (place : PlaceId) : Prop :=
  ∃ op ∈ mir.operations, op.fn = fn ∧
    ∃ ty path, (ty, .address place path) ∈ op.operands

def Memory.SignatureMatches {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (memory : Memory lang profile) (fn : FnId) (graph : MemoryGraph lang) : Prop :=
  ∃ signature, AList.lookup memory.signatures fn = some signature ∧
    (∃ entry ∈ graph.blocks.toList, entry.id = graph.entry ∧
      entry.params.map Sigma.fst = signature.parameters) ∧
    ∀ block ∈ graph.blocks.toList,
      (match block.ending with
      | .ret operand => operand.map Sigma.fst = signature.result
      | .invalid => False
      | _ => True) ∧
      ∀ op ∈ block.body, match op.instruction with
        | .call callee destination args _ =>
          ∃ target, AList.lookup memory.signatures callee = some target ∧
            args.map Sigma.fst = target.parameters ∧ destination.map Sigma.fst = target.result
        | _ => True

def Memory.LayoutsWF {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (memory : Memory lang profile) : Prop :=
  ∀ table ∈ memory.layouts, ∀ slot ∈ table.2, slot.2.WellFormed profile.memoryTarget

def Memory.TablesWF {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (memory : Memory lang profile) : Prop :=
  (List.map Prod.fst memory.functions).Nodup ∧ (List.map Prod.fst memory.signatures).Nodup ∧
  (List.map Prod.fst memory.storage).Nodup ∧ (List.map Prod.fst memory.layouts).Nodup ∧
  (∀ fn classes, (fn, classes) ∈ memory.storage → (List.map Prod.fst classes).Nodup) ∧
  (∀ fn layouts, (fn, layouts) ∈ memory.layouts → (List.map Prod.fst layouts).Nodup) ∧
  ∀ fn locals graph, (fn, locals, graph) ∈ memory.functions →
    (List.map Prod.fst locals).Nodup ∧ graph.WF Terminator.successors Sigma.fst Sigma.fst ∧
    memory.SignatureMatches fn graph

def PromotionSound {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (mir : MIR lang profile) (memory : Memory lang profile) : Prop :=
  (∀ fn locals graph, (fn, locals, graph) ∈ mir.functions →
    ∀ place ty, (place, ty) ∈ locals →
      ∃ classes storage, AList.lookup memory.storage fn = some classes ∧
        AList.lookup classes place = some storage ∧
        (storage = .virtual ↔ (language.scalarType ty).isSome ∧ ¬ mir.Escapes fn place)) ∧
  ∀ fn classes place, (fn, classes) ∈ memory.storage → (place, .virtual) ∈ classes →
    ∃ ty source sourceGraph target targetGraph,
      (fn, source, sourceGraph) ∈ mir.functions ∧ (place, ty) ∈ source ∧
      (fn, target, targetGraph) ∈ memory.functions ∧ (place, ty) ∈ target ∧
      (language.scalarType ty).isSome ∧ ¬ mir.Escapes fn place

/-- Every root in `mir` that must be materialized on `profile` (either non-scalar or
address-taken) admits a well-formed physical layout in `mir.declarations` under the
single geometry authority `Layout.WellFormed`. -/
def Materializable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (mir : MIR lang profile) : Prop :=
  ∀ fn locals graph, (fn, locals, graph) ∈ mir.functions →
    ∀ place ty, (place, ty) ∈ locals →
      ((language.scalarType ty).isNone ∨ mir.Escapes fn place) →
        ∃ d, language.layout mir.declarations profile.memoryTarget ty = some d ∧
          d.WellFormed profile.memoryTarget = true

private theorem alist_lookup_mem_local {κ α : Type} [DecidableEq κ] {l : AList κ α} {k : κ} {v : α}
    (h : AList.lookup l k = some v) : (k, v) ∈ l := by
  induction l with
  | nil => cases h
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    simp only [AList.lookup] at h
    split at h
    · rename_i heq
      subst heq
      cases Option.some.inj h
      exact List.mem_cons_self
    · exact List.mem_cons_of_mem _ (ih h)

private theorem alist_lookup_of_mem_local {κ α : Type} [DecidableEq κ] {l : AList κ α}
    (hNodup : (List.map Prod.fst l).Nodup) {k : κ} {v : α} (hMem : (k, v) ∈ l) :
    AList.lookup l k = some v := by
  induction l with
  | nil => cases hMem
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    rw [List.map_cons, List.nodup_cons] at hNodup
    simp only [AList.lookup]
    cases hMem with
    | head =>
      simp only [↓reduceIte]
    | tail _ hTail =>
      split
      · rename_i heq
        subst heq
        exact absurd (List.mem_map.mpr ⟨(k', v), hTail, rfl⟩) hNodup.1
      · exact ih hNodup.2 hTail

/-- Function-keyed typed root lookup in `mir` (polymorphic in the type carrier). -/
def MIR.rootTypeAt {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (mir : MIR lang profile) (fn : FnId) (place : PlaceId) : Option Ty :=
  (AList.lookup mir.functions fn).bind fun entry => AList.lookup entry.1 place

/-- Function-keyed typed root lookup in `memory` (polymorphic in the type carrier). -/
def Memory.rootTypeAt {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (memory : Memory lang profile) (fn : FnId) (place : PlaceId) : Option Ty :=
  (AList.lookup memory.functions fn).bind fun entry => AList.lookup entry.1 place

/-- Function-keyed typed root inventory equality in both directions under unique keys on
both sides: `mir` and `memory` have duplicate-free function keys and duplicate-free
per-function local root keys, declare the exact same set of functions, and declare the
exact same typed local roots for every function (so lowering cannot drop, add, or retype
any function or root). -/
def RetainsTypedRoots {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (mir : MIR lang profile) (memory : Memory lang profile) : Prop :=
  (List.map Prod.fst mir.functions).Nodup ∧
  (List.map Prod.fst memory.functions).Nodup ∧
  (∀ fn locals graph, (fn, locals, graph) ∈ mir.functions → (List.map Prod.fst locals).Nodup) ∧
  (∀ fn locals graph, (fn, locals, graph) ∈ memory.functions → (List.map Prod.fst locals).Nodup) ∧
  (∀ fn srcLocals srcGraph, (fn, srcLocals, srcGraph) ∈ mir.functions →
    ∃ dstLocals dstGraph, (fn, dstLocals, dstGraph) ∈ memory.functions ∧
      ∀ place ty, (place, ty) ∈ srcLocals ↔ (place, ty) ∈ dstLocals) ∧
  (∀ fn dstLocals dstGraph, (fn, dstLocals, dstGraph) ∈ memory.functions →
    ∃ srcLocals srcGraph, (fn, srcLocals, srcGraph) ∈ mir.functions ∧
      ∀ place ty, (place, ty) ∈ dstLocals ↔ (place, ty) ∈ srcLocals)

theorem RetainsTypedRoots.mir_fns_nodup {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {mir : MIR lang profile} {memory : Memory lang profile}
    (h : RetainsTypedRoots mir memory) :
    (List.map Prod.fst mir.functions).Nodup :=
  h.1

theorem RetainsTypedRoots.memory_fns_nodup {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {mir : MIR lang profile} {memory : Memory lang profile}
    (h : RetainsTypedRoots mir memory) :
    (List.map Prod.fst memory.functions).Nodup :=
  h.2.1

theorem RetainsTypedRoots.mir_locals_nodup {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {mir : MIR lang profile} {memory : Memory lang profile}
    (h : RetainsTypedRoots mir memory) {fn srcLocals srcGraph}
    (hMem : (fn, srcLocals, srcGraph) ∈ mir.functions) :
    (List.map Prod.fst srcLocals).Nodup :=
  h.2.2.1 fn srcLocals srcGraph hMem

theorem RetainsTypedRoots.memory_locals_nodup {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {mir : MIR lang profile} {memory : Memory lang profile}
    (h : RetainsTypedRoots mir memory) {fn dstLocals dstGraph}
    (hMem : (fn, dstLocals, dstGraph) ∈ memory.functions) :
    (List.map Prod.fst dstLocals).Nodup :=
  h.2.2.2.1 fn dstLocals dstGraph hMem

theorem RetainsTypedRoots.forward {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {mir : MIR lang profile} {memory : Memory lang profile}
    (h : RetainsTypedRoots mir memory) {fn srcLocals srcGraph}
    (hMem : (fn, srcLocals, srcGraph) ∈ mir.functions) :
    ∃ dstLocals dstGraph, (fn, dstLocals, dstGraph) ∈ memory.functions ∧
      ∀ place ty, (place, ty) ∈ srcLocals ↔ (place, ty) ∈ dstLocals :=
  h.2.2.2.2.1 fn srcLocals srcGraph hMem

theorem RetainsTypedRoots.backward {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {mir : MIR lang profile} {memory : Memory lang profile}
    (h : RetainsTypedRoots mir memory) {fn dstLocals dstGraph}
    (hMem : (fn, dstLocals, dstGraph) ∈ memory.functions) :
    ∃ srcLocals srcGraph, (fn, srcLocals, srcGraph) ∈ mir.functions ∧
      ∀ place ty, (place, ty) ∈ dstLocals ↔ (place, ty) ∈ srcLocals :=
  h.2.2.2.2.2 fn dstLocals dstGraph hMem

theorem RetainsTypedRoots.fn_mem_iff {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {mir : MIR lang profile} {memory : Memory lang profile}
    (h : RetainsTypedRoots mir memory) (fn : FnId) :
    fn ∈ List.map Prod.fst mir.functions ↔ fn ∈ List.map Prod.fst memory.functions := by
  constructor
  · intro hIn
    obtain ⟨⟨fn', srcLocals, srcGraph⟩, hMem, hEq⟩ := List.mem_map.mp hIn
    dsimp only at hEq
    subst hEq
    obtain ⟨dstLocals, dstGraph, hDst, _⟩ := h.forward hMem
    exact List.mem_map.mpr ⟨(fn', dstLocals, dstGraph), hDst, rfl⟩
  · intro hIn
    obtain ⟨⟨fn', dstLocals, dstGraph⟩, hMem, hEq⟩ := List.mem_map.mp hIn
    dsimp only at hEq
    subst hEq
    obtain ⟨srcLocals, srcGraph, hSrc, _⟩ := h.backward hMem
    exact List.mem_map.mpr ⟨(fn', srcLocals, srcGraph), hSrc, rfl⟩

theorem RetainsTypedRoots.lookup_isSome_iff {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {mir : MIR lang profile} {memory : Memory lang profile}
    (h : RetainsTypedRoots mir memory) (fn : FnId) :
    (AList.lookup mir.functions fn).isSome ↔ (AList.lookup memory.functions fn).isSome := by
  constructor
  · intro hSome
    cases hLk : AList.lookup mir.functions fn with
    | none => rw [hLk] at hSome; cases hSome
    | some entry =>
      obtain ⟨srcLocals, srcGraph⟩ := entry
      have hMem := alist_lookup_mem_local hLk
      obtain ⟨dstLocals, dstGraph, hDst, _⟩ := h.forward hMem
      rw [alist_lookup_of_mem_local h.memory_fns_nodup hDst]
      rfl
  · intro hSome
    cases hLk : AList.lookup memory.functions fn with
    | none => rw [hLk] at hSome; cases hSome
    | some entry =>
      obtain ⟨dstLocals, dstGraph⟩ := entry
      have hMem := alist_lookup_mem_local hLk
      obtain ⟨srcLocals, srcGraph, hSrc, _⟩ := h.backward hMem
      rw [alist_lookup_of_mem_local h.mir_fns_nodup hSrc]
      rfl

theorem RetainsTypedRoots.rootTypeAt_eq {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {mir : MIR lang profile} {memory : Memory lang profile}
    (h : RetainsTypedRoots mir memory) (fn : FnId) (place : PlaceId) :
    mir.rootTypeAt fn place = memory.rootTypeAt fn place := by
  unfold MIR.rootTypeAt Memory.rootTypeAt
  cases hMir : AList.lookup mir.functions fn with
  | none =>
    cases hMem : AList.lookup memory.functions fn with
    | none => rfl
    | some dstEntry =>
      have hSome : (AList.lookup mir.functions fn).isSome :=
        (h.lookup_isSome_iff fn).mpr (by rw [hMem]; rfl)
      rw [hMir] at hSome
      cases hSome
  | some srcEntry =>
    obtain ⟨srcLocals, srcGraph⟩ := srcEntry
    have hSrcMem := alist_lookup_mem_local hMir
    obtain ⟨dstLocals, dstGraph, hDstMem, hEquiv⟩ := h.forward hSrcMem
    rw [alist_lookup_of_mem_local h.memory_fns_nodup hDstMem]
    simp only [Option.bind_some]
    cases hSrcLk : AList.lookup srcLocals place with
    | none =>
      cases hDstLk : AList.lookup dstLocals place with
      | none => rfl
      | some ty =>
        have hInSrc : (place, ty) ∈ srcLocals := (hEquiv place ty).mpr (alist_lookup_mem_local hDstLk)
        have hEq := alist_lookup_of_mem_local (h.mir_locals_nodup hSrcMem) hInSrc
        rw [hSrcLk] at hEq
        cases hEq
    | some ty =>
      have hInDst : (place, ty) ∈ dstLocals := (hEquiv place ty).mp (alist_lookup_mem_local hSrcLk)
      exact (alist_lookup_of_mem_local (h.memory_locals_nodup hDstMem) hInDst).symm

/-- Constructive equivalence between `RetainsTypedRoots` and exact equality of function
domains and function-keyed typed root lookups under unique keys on both sides. -/
theorem RetainsTypedRoots.iff_lookup {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (mir : MIR lang profile) (memory : Memory lang profile) :
    RetainsTypedRoots mir memory ↔
      (List.map Prod.fst mir.functions).Nodup ∧
      (List.map Prod.fst memory.functions).Nodup ∧
      (∀ fn locals graph, (fn, locals, graph) ∈ mir.functions → (List.map Prod.fst locals).Nodup) ∧
      (∀ fn locals graph, (fn, locals, graph) ∈ memory.functions → (List.map Prod.fst locals).Nodup) ∧
      (∀ fn, (AList.lookup mir.functions fn).isSome ↔ (AList.lookup memory.functions fn).isSome) ∧
      (∀ fn place, mir.rootTypeAt fn place = memory.rootTypeAt fn place) := by
  constructor
  · intro h
    exact ⟨h.mir_fns_nodup, h.memory_fns_nodup,
      fun fn locals graph hm => h.mir_locals_nodup hm,
      fun fn locals graph hm => h.memory_locals_nodup hm,
      h.lookup_isSome_iff, h.rootTypeAt_eq⟩
  · rintro ⟨hMirFns, hMemFns, hMirLocals, hMemLocals, hDom, hRootEq⟩
    refine ⟨hMirFns, hMemFns, hMirLocals, hMemLocals, ?_, ?_⟩
    · intro fn srcLocals srcGraph hSrcMem
      have hSrcLk := alist_lookup_of_mem_local hMirFns hSrcMem
      have hMemSome : (AList.lookup memory.functions fn).isSome :=
        (hDom fn).mp (by rw [hSrcLk]; rfl)
      cases hMemLk : AList.lookup memory.functions fn with
      | none => rw [hMemLk] at hMemSome; cases hMemSome
      | some dstEntry =>
        obtain ⟨dstLocals, dstGraph⟩ := dstEntry
        have hDstMem := alist_lookup_mem_local hMemLk
        refine ⟨dstLocals, dstGraph, hDstMem, fun place ty => ?_⟩
        have hEq := hRootEq fn place
        unfold MIR.rootTypeAt Memory.rootTypeAt at hEq
        rw [hSrcLk, hMemLk] at hEq
        simp only [Option.bind_some] at hEq
        constructor
        · intro hIn
          have hSL := alist_lookup_of_mem_local (hMirLocals fn srcLocals srcGraph hSrcMem) hIn
          rw [hSL] at hEq
          exact alist_lookup_mem_local hEq.symm
        · intro hIn
          have hDL := alist_lookup_of_mem_local (hMemLocals fn dstLocals dstGraph hDstMem) hIn
          rw [hDL] at hEq
          exact alist_lookup_mem_local hEq
    · intro fn dstLocals dstGraph hDstMem
      have hMemLk := alist_lookup_of_mem_local hMemFns hDstMem
      have hMirSome : (AList.lookup mir.functions fn).isSome :=
        (hDom fn).mpr (by rw [hMemLk]; rfl)
      cases hSrcLk : AList.lookup mir.functions fn with
      | none => rw [hSrcLk] at hMirSome; cases hMirSome
      | some srcEntry =>
        obtain ⟨srcLocals, srcGraph⟩ := srcEntry
        have hSrcMem := alist_lookup_mem_local hSrcLk
        refine ⟨srcLocals, srcGraph, hSrcMem, fun place ty => ?_⟩
        have hEq := hRootEq fn place
        unfold MIR.rootTypeAt Memory.rootTypeAt at hEq
        rw [hSrcLk, hMemLk] at hEq
        simp only [Option.bind_some] at hEq
        constructor
        · intro hIn
          have hDL := alist_lookup_of_mem_local (hMemLocals fn dstLocals dstGraph hDstMem) hIn
          rw [hDL] at hEq
          exact alist_lookup_mem_local hEq
        · intro hIn
          have hSL := alist_lookup_of_mem_local (hMirLocals fn srcLocals srcGraph hSrcMem) hIn
          rw [hSL] at hEq
          exact alist_lookup_mem_local hEq.symm

/-- Any lowering preserving the ordered `(fn, locals)` inventory (as production `prepareGraph`
and `lowerGraph` do) satisfies `RetainsTypedRoots` under unique source keys. -/
theorem RetainsTypedRoots.of_inventories_eq {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {mir : MIR lang profile} {memory : Memory lang profile}
    (hInv : List.map (fun e => (e.1, e.2.1)) memory.functions =
      List.map (fun e => (e.1, e.2.1)) mir.functions)
    (hSrcFns : (List.map Prod.fst mir.functions).Nodup)
    (hSrcLocals : ∀ fn locals graph, (fn, locals, graph) ∈ mir.functions →
      (List.map Prod.fst locals).Nodup) :
    RetainsTypedRoots mir memory := by
  have hMemFnsEq : List.map Prod.fst memory.functions = List.map Prod.fst mir.functions := by
    have h := congrArg (List.map Prod.fst) hInv
    simpa only [List.map_map, Function.comp_def] using h
  refine ⟨hSrcFns, hMemFnsEq ▸ hSrcFns, hSrcLocals, ?_, ?_, ?_⟩
  · intro fn dstLocals dstGraph hDstMem
    have hPair : (fn, dstLocals) ∈ List.map (fun e => (e.1, e.2.1)) mir.functions := by
      rw [← hInv]
      exact List.mem_map.mpr ⟨(fn, dstLocals, dstGraph), hDstMem, rfl⟩
    obtain ⟨⟨srcFn, srcLocals, srcGraph⟩, hSrcMem, hEq⟩ := List.mem_map.mp hPair
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj hEq
    exact hSrcLocals srcFn srcLocals srcGraph hSrcMem
  · intro fn srcLocals srcGraph hSrcMem
    have hPair : (fn, srcLocals) ∈ List.map (fun e => (e.1, e.2.1)) memory.functions := by
      rw [hInv]
      exact List.mem_map.mpr ⟨(fn, srcLocals, srcGraph), hSrcMem, rfl⟩
    obtain ⟨⟨dstFn, dstLocals, dstGraph⟩, hDstMem, hEq⟩ := List.mem_map.mp hPair
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj hEq
    exact ⟨dstLocals, dstGraph, hDstMem, fun _ _ => Iff.rfl⟩
  · intro fn dstLocals dstGraph hDstMem
    have hPair : (fn, dstLocals) ∈ List.map (fun e => (e.1, e.2.1)) mir.functions := by
      rw [← hInv]
      exact List.mem_map.mpr ⟨(fn, dstLocals, dstGraph), hDstMem, rfl⟩
    obtain ⟨⟨srcFn, srcLocals, srcGraph⟩, hSrcMem, hEq⟩ := List.mem_map.mp hPair
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj hEq
    exact ⟨srcLocals, srcGraph, hSrcMem, fun _ _ => Iff.rfl⟩

/-- Direct corollary for any pass (such as `prepareGraph` composed with `placeFunction` in
production `lowerGraph`) that maps each function's CFG while retaining `(fn, locals)`. -/
theorem RetainsTypedRoots.of_map_functions {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {mir : MIR lang profile} {memory : Memory lang profile}
    (lowerBody : FnId → LocalTypes Ty → MIRGraph lang → MemoryGraph lang)
    (hFns : memory.functions = List.map (fun e =>
      (e.1, e.2.1, lowerBody e.1 e.2.1 e.2.2)) mir.functions)
    (hSrcFns : (List.map Prod.fst mir.functions).Nodup)
    (hSrcLocals : ∀ fn locals graph, (fn, locals, graph) ∈ mir.functions →
      (List.map Prod.fst locals).Nodup) :
    RetainsTypedRoots mir memory := by
  apply RetainsTypedRoots.of_inventories_eq _ hSrcFns hSrcLocals
  rw [hFns, List.map_map]
  rfl

/-- The logical MIR frame used to verify Memory's representation of live places. -/
structure LogicalFrame (Value : Type) where
  fn : FnId
  live : List PlaceId
  values : AList PlaceId Value
  movedFields : List (PlaceId × List FieldId) := []

abbrev MemoryRegisters (language : CoreLanguage) (profile : Profile) :=
  MemoryState language.operands.Ty language.operands.Val language.operands.Event profile

def MemoryRegisters.advance {language : CoreLanguage} {profile : Profile}
    (state : MemoryRegisters language profile) : MemoryRegisters language profile :=
  {state with instruction := state.instruction + 1}

theorem MemoryRegisters.advance_toMemoryFrame {language : CoreLanguage} {profile : Profile}
    (s : MemoryRegisters language profile) :
    s.advance.toMemoryFrame = {s.toMemoryFrame with instruction := s.instruction + 1} := rfl
theorem MemoryRegisters.advance_bytes {language : CoreLanguage} {profile : Profile}
    (s : MemoryRegisters language profile) : s.advance.bytes = s.bytes := rfl
theorem MemoryRegisters.advance_callers {language : CoreLanguage} {profile : Profile}
    (s : MemoryRegisters language profile) : s.advance.callers = s.callers := rfl
theorem MemoryRegisters.advance_effects {language : CoreLanguage} {profile : Profile}
    (s : MemoryRegisters language profile) : s.advance.effects = s.effects := rfl
theorem MemoryRegisters.advance_ownership {language : CoreLanguage} {profile : Profile}
    (s : MemoryRegisters language profile) : s.advance.ownership = s.ownership := rfl
theorem MemoryRegisters.advance_nextAddressId {language : CoreLanguage} {profile : Profile}
    (s : MemoryRegisters language profile) :
    s.advance.nextAddressId = s.nextAddressId := rfl
theorem MemoryRegisters.advance_resourceExhausted {language : CoreLanguage} {profile : Profile}
    (s : MemoryRegisters language profile) :
    s.advance.resourceExhausted = s.resourceExhausted := rfl

namespace Memory

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
  {profile : Profile}

def graphAt (memory : Memory lang profile) (fn : FnId) : Option (MemoryGraph lang) :=
  (AList.lookup memory.functions fn).map Prod.snd

def blockAt (memory : Memory lang profile) (state : MemoryRegisters language profile) :
    Option (MemoryBlock lang) := do
  let graph ← memory.graphAt state.frame
  graph.blocks.find? (·.id == state.block)

def classAt (memory : Memory lang profile) (fn : FnId) (place : PlaceId) :
    Option StorageClass := do
  let classes ← AList.lookup memory.storage fn
  AList.lookup classes place

def layoutAt (memory : Memory lang profile) (fn : FnId) (place : PlaceId) : Option Layout := do
  let layouts ← AList.lookup memory.layouts fn
  AList.lookup layouts place

/-- A materialized handle covers the live block of its provenance in full. -/
abbrev CoversBlock (range : Hybrid.Range) (block : Mem.Block) : Prop :=
  block.live = true ∧ block.space = range.ptr.space ∧ block.base = range.ptr.addr ∧
    block.size = range.extent ∧ block.align = range.align

def rootRange (memory : Memory lang profile) (state : MemoryRegisters language profile)
    (place : PlaceId) (range : Hybrid.Range) : Prop :=
  ∃ layout blockId block,
    memory.layoutAt state.frame place = some layout ∧ range.extent = layout.size ∧
    range.align = layout.align ∧ range.ptr.prov = some blockId ∧
    state.bytes.block blockId = some block ∧ CoversBlock range block

def rootType (memory : Memory lang profile) (fn : FnId) (place : PlaceId) :
    Option language.operands.Ty := do
  let (locals, _) ← AList.lookup memory.functions fn
  AList.lookup locals place

def validPlace (memory : Memory lang profile) (state : MemoryRegisters language profile)
    {ty : language.operands.Ty} (place : MemoryPlace _ ty) : Bool :=
  letI := language.typeDecidableEq
  decide (memory.classAt state.frame place.logical.root = some place.storage ∧
    (do
      let rootType ← memory.rootType state.frame place.logical.root
      place.logical.path.foldlM language.fieldType rootType) = some ty)

def atOffset (ptr : Mem.Ptr) (off : Nat) : Mem.Ptr :=
  {ptr with addr := ptr.addr + off}

def fieldRange (r : Hybrid.Range) (off : Nat) (leaf : Layout) : Hybrid.Range :=
  ⟨atOffset r.ptr off, leaf.size, leaf.align⟩

def rangeAt (memory : Memory lang profile)
    (state : MemoryRegisters language profile) {ty : language.operands.Ty} (place : Place _ ty) :
    Option Hybrid.Range := do
  let root ← AList.lookup state.materialized place.root
  if place.path.isEmpty then return root
  let layout ← memory.layoutAt state.frame place.root
  let (offset, field) ← layout.project place.path
  if offset + field.size ≤ root.extent then
    some (fieldRange root offset field)
  else none

def zeroRoot (memory : Memory lang profile) (frame : FnId) (root : PlaceId) : Bool :=
  (memory.layoutAt frame root).any (fun layout => layout.size == 0)

def initializedAt (state : MemoryRegisters language profile) (root : PlaceId)
    (path : List FieldId) : Bool :=
  state.initialized.contains root &&
    !(state.movedFields.any fun (owner, moved) => owner == root && pathsOverlap path moved)

/-- Select the owner whose permission is needed. Storage tracks initialization at
field granularity while the spec tracks loan exclusion at the root. The slot view
uses the selected field's Copy/status information without changing the loan root.
Unaddressed owners use the next unused identity for the permission check. -/
def ownerView (memory : Memory lang profile) (state : MemoryRegisters language profile)
    (root : PlaceId) (ty : language.operands.Ty) (status : Own.Status) :
    Own.State × Hybrid.Place :=
  let id := (AList.lookup state.addressIds root).getD
    ⟨max state.nextAddressId state.ownership.nextPlace⟩
  let slot := Own.slot state.ownership id
  let mutable := (slot.map (·.desc.mutable)).getD
    (((AList.lookup memory.mutableLocals state.frame).getD []).contains root)
  let desc : Own.Descriptor :=
    ⟨(language.scalarType ty).getD .unit, language.operands.isCopy ty, mutable⟩
  let activation := (slot.map (·.activation)).getD 0
  let status := if (slot.map (·.status)).getD .owned == .moved then .moved else status
  ({state.ownership with slots := ⟨id, activation, desc, status⟩ ::
    state.ownership.slots.filter (·.place != id)}, id)

/-- Commit the root status from the spec transition to an existing instrumented
slot. A field transition only changes the interpreter's field liveness. -/
private def commitOwner (state : MemoryRegisters language profile) (root : PlaceId)
    (owners : Own.State) : Own.State :=
  match AList.lookup state.addressIds root with
  | none => state.ownership
  | some id =>
    {state.ownership with slots := state.ownership.slots.map fun slot =>
      if slot.place == id then {slot with status := ((Own.slot owners id).map (·.status)).getD slot.status}
      else slot}

/-- Read the projected byte range of a nonempty materialized place at the
resolved target. This also covers spec targets without a hosted backend. -/
def loadMaterialized (memory : Memory lang profile) (state : MemoryRegisters language profile)
    {ty : language.operands.Ty} (place : MemoryPlace _ ty) (target : Target)
    (ceiling : Nat := target.addressCeiling) :
    Option language.operands.Val := do
  let bytes ← (memory.rangeAt state place.logical).bind fun range =>
    state.bytes.load target range.ptr range.extent range.align ceiling
  match language.scalarType ty with
  | some scalar =>
    let value ← Hybrid.decode target scalar bytes
    return language.valueShape.symm ▸ CoreValue.scalar value
  | none =>
    let value ← language.decodeOther target ty bytes
    return language.valueShape.symm ▸ CoreValue.other value

def loadBacking (memory : Memory lang profile)
    (state : MemoryRegisters language profile) {ty : language.operands.Ty}
    (place : MemoryPlace _ ty) (ceiling : Nat := profile.memoryTarget.addressCeiling) : Option language.operands.Val := do
  if !(memory.validPlace state place) then none else
  if !state.live.contains place.logical.root then none else
  match place.storage with
  | .virtual =>
    let root ← AList.lookup state.virtualValues place.logical.root
    if place.logical.path.isEmpty then some root else language.field root place.logical.path
  | .materialized =>
    if memory.zeroRoot state.frame place.logical.root then do
      let root ← AList.lookup state.zeroValues place.logical.root
      if place.logical.path.isEmpty then some root else language.field root place.logical.path
    else do
      memory.loadMaterialized state place profile.memoryTarget ceiling

def loadValue (memory : Memory lang profile)
    (state : MemoryRegisters language profile) {ty : language.operands.Ty}
    (place : MemoryPlace _ ty) (ceiling : Nat := profile.memoryTarget.addressCeiling) : Option language.operands.Val :=
  if initializedAt state place.logical.root place.logical.path then memory.loadBacking state place ceiling
  else none

def byteRuns
    (target : Target) (ty : language.operands.Ty) (value : language.operands.Val) :
    Option (List (Nat × List Mem.MByte)) :=
  match language.valueShape ▸ value with
  | .scalar scalar => (Hybrid.encode target scalar).map fun bytes => [(0, bytes)]
  | .other other => language.encodeOther target ty other

def StoresValue (memory : Memory lang profile)
    (state : MemoryRegisters language profile) {ty : language.operands.Ty}
    (place : MemoryPlace _ ty) (value : language.operands.Val) (ceiling : Nat := profile.memoryTarget.addressCeiling) : Prop :=
  memory.loadValue state place ceiling = some value ∧
  (place.storage = .materialized →
    memory.zeroRoot state.frame place.logical.root = true ∨
    ∃ range runs, memory.rangeAt state place.logical = some range ∧
      byteRuns profile.memoryTarget ty value = some runs ∧
      (0 < range.extent → ∃ offset bytes, (offset, bytes) ∈ runs ∧ bytes ≠ []) ∧
      ∀ offset bytes, (offset, bytes) ∈ runs →
        offset + bytes.length ≤ range.extent ∧ (∀ byte ∈ bytes, byte ≠ .uninit) ∧
        state.bytes.load profile.memoryTarget (atOffset range.ptr offset)
          bytes.length 1 ceiling = some bytes)

/-- Ignore moved subtrees when checking for live linear fields at lifetime end or replacement. -/
private def canDiscard (language : CoreLanguage) (env : Declarations) (allowCopy : Bool := true) :
    Nat → language.operands.Ty → language.operands.Val → List (List FieldId) → Bool
  | fuel, ty, value, moved =>
    if moved.contains [] then true
    else if moved.isEmpty then allowCopy && language.operands.isCopy ty
    else match fuel with
      | 0 => false
      | n + 1 =>
        (language.activeFields env ty value).any fun fields =>
          fields.all fun field =>
            let below := moved.filterMap fun path =>
              match path with
              | first :: rest => if first == field then some rest else none
              | [] => none
            match language.fieldType ty field, language.field value [field] with
            | some fieldTy, some fieldValue => canDiscard language env allowCopy n fieldTy fieldValue below
            | _, _ => false

private def movedBelow (state : MemoryRegisters language profile)
    (root : PlaceId) (path : List FieldId) : List (List FieldId) :=
  state.movedFields.filterMap fun (owner, moved) =>
    if owner == root && path.isPrefixOf moved then some (moved.drop path.length) else none

def discardRemainder (memory : Memory lang profile)
    (state : MemoryRegisters language profile) {ty : language.operands.Ty}
    (place : MemoryPlace _ ty) (allowCopy : Bool) (ceiling : Nat := profile.memoryTarget.addressCeiling) : Bool :=
  let moved := movedBelow state place.logical.root place.logical.path
  !moved.isEmpty && (memory.loadBacking state place ceiling).any fun value =>
    canDiscard language memory.declarations allowCopy (moved.foldl (fun depth suffix => max depth suffix.length) 0)
      ty value moved

theorem discardRemainder_of_noMoved {memory : Memory lang profile}
    {state : MemoryRegisters language profile} {ty : language.operands.Ty}
    {place : MemoryPlace _ ty} {allowCopy : Bool} {ceiling : Nat}
    (h : state.movedFields = []) : memory.discardRemainder state place allowCopy ceiling = false := by
  obtain ⟨⟨_, _, _, _, _, _, _, _, _, _⟩, _, _, _, _, _, _⟩ := state
  cases h
  rfl

def mayInitialize (memory : Memory lang profile)
    (state : MemoryRegisters language profile) {ty : language.operands.Ty}
    (place : MemoryPlace _ ty) (ceiling : Nat := profile.memoryTarget.addressCeiling) : Bool :=
  let root := place.logical.root
  let path := place.logical.path
  if !state.initialized.contains root then path.isEmpty
  else if initializedAt state root path then true
  else if state.movedFields.any (fun (owner, moved) =>
      owner == root && moved != path && moved.isPrefixOf path) then false
  else if state.movedFields.contains (root, path) then true
  else memory.discardRemainder state place true ceiling

/-- A write's owner view records whether any active part of the destination
still holds a value. A partially moved destination can have a discardable
remainder, but replacing that remainder requires mutable owner access. -/
def writeOwnerView (memory : Memory lang profile)
    (state : MemoryRegisters language profile) {ty : language.operands.Ty}
    (place : MemoryPlace _ ty) (ceiling : Nat := profile.memoryTarget.addressCeiling) : Own.State × Hybrid.Place :=
  let root := place.logical.root
  let path := place.logical.path
  let empty := !state.initialized.contains root ||
    state.movedFields.any (fun (owner, moved) => owner == root && moved.isPrefixOf path) ||
    memory.discardRemainder state place false ceiling
  memory.ownerView state root ty (if empty then .moved else .owned)

/-- A normal reinitialization uses the selected slot directly. Replacing a
live remainder requires both fieldwise discharge and mutable owner access. -/
def authorizeWrite (memory : Memory lang profile)
    (state : MemoryRegisters language profile) {ty : language.operands.Ty}
    (place : MemoryPlace _ ty) (ceiling : Nat := profile.memoryTarget.addressCeiling) : Option Own.State :=
  let (owners, id) := memory.writeOwnerView state place ceiling
  if memory.discardRemainder state place true ceiling && Own.ownerAccess owners id .mutable then
    some owners
  else Own.reinitialize owners id

def markWritten (state : MemoryRegisters language profile) {ty : language.operands.Ty}
    (place : MemoryPlace _ ty) (owners : Own.State) : MemoryRegisters language profile :=
  {state with
    ownership := if place.logical.path.isEmpty then commitOwner state place.logical.root owners else state.ownership
    initialized := if state.initialized.contains place.logical.root then state.initialized else place.logical.root :: state.initialized
    movedFields := state.movedFields.filter (fun (owner, moved) =>
      owner != place.logical.root || !place.logical.path.isPrefixOf moved)}

/-- **A write to an unaddressed state keeps its owners**: the owner commit of `Memory.markWritten`
looks the root up among the address ids, and there are none. -/
theorem markWritten_ownership_of_unaddressed {state : MemoryRegisters language profile}
    {ty : language.operands.Ty} {place : MemoryPlace _ ty} {owners : Own.State}
    (h : state.addressIds = []) : (Memory.markWritten state place owners).ownership = state.ownership := by
  obtain ⟨⟨_, _, _, _, _, _, _, _, _, _⟩, _, _, _, _, _, _⟩ := state
  cases h
  show (if place.logical.path.isEmpty then _ else _) = _
  split
  · exact rfl
  · rfl

def storeRuns (target : Target) (ceiling : Nat) (range : Hybrid.Range)
    (runs : List (Nat × List Mem.MByte)) (heap : Mem.Memory) : Option Mem.Memory :=
  runs.foldlM (fun mem (offset, bytes) =>
    if offset + bytes.length ≤ range.extent then
      mem.store target (atOffset range.ptr offset) bytes 1 ceiling
    else none) heap

def replaceLocal (table : AList PlaceId language.operands.Val) {ty : language.operands.Ty}
    (place : Place _ ty) (value : language.operands.Val) : Option (AList PlaceId language.operands.Val) := do
  let stored ← if place.path.isEmpty then some value else do
    let before ← AList.lookup table place.root
    language.replaceField before place.path value
  return (place.root, stored) :: AList.erase table place.root

def writeValue (memory : Memory lang profile)
    (state : MemoryRegisters language profile) {ty : language.operands.Ty}
    (place : MemoryPlace _ ty) (value : language.operands.Val) (ceiling : Nat := profile.memoryTarget.addressCeiling) :
    Option (MemoryRegisters language profile) := do
  let root := place.logical.root
  if !state.live.contains root || !memory.mayInitialize state place ceiling then none else
  let owners ← memory.authorizeWrite state place ceiling
  let state := markWritten state place owners
  match place.storage with
  | .virtual =>
    let table ← replaceLocal (language := language) state.virtualValues place.logical value
    return {state with virtualValues := table}
  | .materialized =>
    if memory.zeroRoot state.frame root then do
      let table ← replaceLocal (language := language) state.zeroValues place.logical value
      return {state with zeroValues := table}
    else do
      let range ← memory.rangeAt state place.logical
      let runs ← byteRuns profile.memoryTarget ty value
      let bytes ← storeRuns profile.memoryTarget ceiling range runs state.bytes
      return {state with bytes := bytes}

def readValue (memory : Memory lang profile)
    (state : MemoryRegisters language profile) {ty : language.operands.Ty}
    (read : MemoryRead _ lang.literal ty) :
    Option (language.operands.Val × MemoryRegisters language profile) := do
  match read with
  | .literal value => do
    let decoded ← language.literal ty value.encoding
    return (decoded, state)
  | .copy place => do
    let root := place.logical.root
    let (owners, id) := memory.ownerView state root ty .owned
    if !(language.operands.isCopy ty && Own.ownerAccess owners id .shared) then none else
    return (← memory.loadValue state place, state)
  | .move place => do
    let root := place.logical.root
    let (owners, id) := memory.ownerView state root ty .owned
    let owners ← Own.move owners id
    let value ← memory.loadValue state place
    if !place.logical.path.isEmpty then
      return (value, {state with movedFields := (root, place.logical.path) :: state.movedFields})
    let moved := {state with
      ownership := commitOwner state root owners
      initialized := state.initialized.erase root
      virtualValues := AList.erase state.virtualValues root
      zeroValues := AList.erase state.zeroValues root}
    return (value, moved)

/-- Literal operands always use the Core value codec, including in physical
execution. Only a load from live backing storage interprets target byte order. -/
theorem readLiteral_eq (memory : Memory lang profile) (state : MemoryRegisters language profile)
    {ty : language.operands.Ty} (value : lang.literal ty) :
    memory.readValue state (.literal value) =
      (language.literal ty value.encoding).map (fun decoded => (decoded, state)) := by
  cases h : language.literal ty value.encoding <;> simp [readValue, h]

theorem copyRead_iff (memory : Memory lang profile) (state : MemoryRegisters language profile)
    {ty : language.operands.Ty} (place : MemoryPlace _ ty) (value : language.operands.Val)
    (next : MemoryRegisters language profile) :
    memory.readValue state (.copy place) = some (value, next) ↔
      let view := memory.ownerView state place.logical.root ty .owned
      language.operands.isCopy ty = true ∧ Own.ownerAccess view.1 view.2 .shared = true ∧
        memory.loadValue state place = some value ∧ next = state := by
  simp only [readValue]
  generalize (memory.ownerView state place.logical.root ty .owned) = view
  cases language.operands.isCopy ty <;>
    cases Own.ownerAccess view.1 view.2 .shared <;>
    cases memory.loadValue state place <;> simp [eq_comm]

theorem moveRead_iff (memory : Memory lang profile) (state : MemoryRegisters language profile)
    {ty : language.operands.Ty} (place : MemoryPlace _ ty) :
    (memory.readValue state (.move place)).isSome = true ↔
      let view := memory.ownerView state place.logical.root ty .owned
      (Own.move view.1 view.2).isSome = true ∧ (memory.loadValue state place).isSome = true := by
  simp only [readValue]
  generalize (memory.ownerView state place.logical.root ty .owned) = view
  cases Own.move view.1 view.2 <;> cases memory.loadValue state place <;> simp
  split <;> rfl

theorem write_authorized (memory : Memory lang profile) (state : MemoryRegisters language profile)
    {ty : language.operands.Ty} (place : MemoryPlace _ ty) (value : language.operands.Val) {next} {ceiling : optParam Nat profile.memoryTarget.addressCeiling} :
    memory.writeValue state place value ceiling = some next →
      let (owners, id) := memory.writeOwnerView state place ceiling
      (Own.reinitialize owners id).isSome = true ∨
        (memory.discardRemainder state place true ceiling = true ∧ Own.ownerAccess owners id .mutable = true) := by
  simp only [writeValue]
  split
  · simp
  · simp only [authorizeWrite]
    generalize memory.writeOwnerView state place ceiling = view
    obtain ⟨owners, id⟩ := view
    dsimp only
    split
    · rename_i permitted
      exact fun _ => Or.inr (Bool.and_eq_true_iff.mp permitted)
    · cases Own.reinitialize owners id <;> simp

def Writes (memory : Memory lang profile)
    (state : MemoryRegisters language profile) {ty : language.operands.Ty}
    (place : MemoryPlace _ ty) (value : language.operands.Val)
    (next : MemoryRegisters language profile) (ceiling : Nat := profile.memoryTarget.addressCeiling) : Prop :=
  (memory.validPlace state place = true ∧
    (initializedAt state place.logical.root place.logical.path = true →
      language.operands.isCopy ty = true)) ∧
  (place.storage = .materialized → ∃ layout,
    memory.layoutAt state.frame place.logical.root = some layout ∧
    (layout.size = 0 ↔ (AList.lookup state.materialized place.logical.root).isNone)) ∧
  memory.writeValue state place value ceiling = some next ∧
  memory.StoresValue next place value ceiling

def Represents (memory : Memory lang profile)
    (logical : LogicalFrame language.operands.Val) (state : MemoryRegisters language profile)
    (ranges : AList Hybrid.Place (Option Hybrid.Range) := []) : Prop :=
  (state.BytesWF ∧ logical.movedFields = state.movedFields) ∧ logical.fn = state.frame ∧ (∀ place ∈ logical.live, place ∈ state.live) ∧
  (List.map Prod.fst logical.values).Nodup ∧ (List.map Prod.fst state.materialized).Nodup ∧
  (List.map Prod.fst state.virtualValues).Nodup ∧
  (List.map Prod.fst state.zeroValues).Nodup ∧
  (∀ place value, (place, value) ∈ state.zeroValues →
    place ∈ state.initialized ∧ memory.classAt state.frame place = some .materialized ∧
    ∃ layout, memory.layoutAt state.frame place = some layout ∧ layout.size = 0) ∧
  (∀ place, place ∈ state.initialized ↔ (AList.lookup logical.values place).isSome) ∧
  (∀ place value, (place, value) ∈ logical.values → place ∈ logical.live) ∧
  (∀ place value, (place, value) ∈ state.virtualValues →
    place ∈ state.initialized ∧ memory.classAt state.frame place = some .virtual) ∧
  (∀ place range, (place, range) ∈ state.materialized →
    place ∈ state.live ∧ memory.classAt state.frame place = some .materialized ∧
    memory.rootRange state place range) ∧
  ∀ place ∈ state.live, ∃ locals graph ty storage,
    (state.frame, locals, graph) ∈ memory.functions ∧
    AList.lookup locals place = some ty ∧ memory.classAt state.frame place = some storage ∧
    (storage = .materialized → ∃ layout,
      memory.layoutAt state.frame place = some layout ∧
      (layout.size = 0 ↔ (AList.lookup state.materialized place).isNone)) ∧
    ∀ value, AList.lookup logical.values place = some value →
      if initializedAt state place [] then
        ∃ physical, language.representsValue profile.memoryTarget ranges ty value physical ∧
          memory.StoresValue state (ty := ty) ⟨⟨place, []⟩, storage⟩ physical
      else
        ∀ path fieldTy field, initializedAt state place path = true →
          path.foldlM language.fieldType ty = some fieldTy →
          language.field value path = some field →
          ∃ physical, language.representsValue profile.memoryTarget ranges fieldTy field physical ∧
            memory.StoresValue state (ty := fieldTy) ⟨⟨place, path⟩, storage⟩ physical

end Memory

namespace Memory
variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
  {profile : Profile}

def readArgs (memory : Memory lang profile) :
    {types : List language.operands.Ty} → Args (MemoryRead _ lang.literal) types →
    MemoryRegisters language profile →
    Option (List language.operands.Val × MemoryRegisters language profile)
  | _, .nil, state => some ([], state)
  | _, .cons read rest, state => do
    let (value, state) ← memory.readValue state read
    let (tail, state) ← memory.readArgs rest state
    return (value :: tail, state)

/-- Walk in allocation order. A root enters the live set at its first use,
including virtual and zero-byte roots. -/
def freshLayoutsFrom (memory : Memory lang profile) (fn : FnId) (live : List PlaceId) :
    List PlaceId → List Layout
  | [] => []
  | root :: rest =>
    if root ∈ live then memory.freshLayoutsFrom fn live rest
    else
      let tail := memory.freshLayoutsFrom fn (root :: live) rest
      if memory.classAt fn root = some .materialized then
        match memory.layoutAt fn root with
        | some layout => if layout.size = 0 then tail else layout :: tail
        | none => tail
      else tail

def freshLayouts (memory : Memory lang profile) (state : MemoryRegisters language profile)
    (roots : List PlaceId) : List Layout :=
  memory.freshLayoutsFrom state.frame state.live roots

/-- Start at the first address beyond the physical space. Each fresh root needs
at most align - 1 bytes of padding and size bytes of payload. The final + 1
includes the last one-past address under the exclusive ceiling. -/
def transferCeiling (memory : Memory lang profile) (state : MemoryRegisters language profile)
    (roots : List PlaceId) : Nat :=
  profile.memoryTarget.addressCeiling + 1 +
    ((memory.freshLayouts state roots).map fun l => (l.align - 1) + l.size).sum

/-- Can the allocator reserve all the bytes needed by this transfer? Each fresh
materialized root consumes its nonempty layout once. Class and layout come from
the frame tables, regardless of the destination annotation or value to write. -/
def ReservationsFit (target : Target) (ceiling : Nat) (layouts : List Layout) (heap : Mem.Memory) : Prop :=
  layouts.foldr (fun layout fits bytes =>
    ∃ space base block reserved,
      bytes.alloc target space base layout.size layout.align ceiling = .ok (block, reserved) ∧
      fits reserved) (fun _ : Mem.Memory => True) heap

def ParamSpaceFits (memory : Memory lang profile)
    (params : List (Sigma (MemoryPlace language.operands.Ty)))
    (state : MemoryRegisters language profile) (ceiling : Nat := profile.memoryTarget.addressCeiling) : Prop :=
  ReservationsFit profile.memoryTarget ceiling
    (memory.freshLayouts state (params.map fun p => p.2.logical.root)) state.bytes

def Begins (memory : Memory lang profile) (state : MemoryRegisters language profile)
    (place : PlaceId) (next : MemoryRegisters language profile) (ceiling : Nat := profile.memoryTarget.addressCeiling) : Prop :=
  place ∉ state.live ∧
  let live := {state with live := place :: state.live}
  (memory.classAt state.frame place = some .virtual ∧ next = live) ∨
  (memory.classAt state.frame place = some .materialized ∧
    ∃ layout, memory.layoutAt state.frame place = some layout ∧
    ((layout.size = 0 ∧ next = live) ∨
    (0 < layout.size ∧ ∃ space base block bytes,
      state.bytes.alloc profile.memoryTarget space base layout.size layout.align ceiling = .ok (block, bytes) ∧
      next = {live with bytes := bytes, materialized :=
        (place, ⟨⟨space, base, some block⟩, layout.size, layout.align⟩) :: state.materialized})))

/-- Test the same begin with space for this one fresh layout. -/
def BeginValid (memory : Memory lang profile) (state : MemoryRegisters language profile)
    (place : PlaceId) : Prop :=
  ∃ next, memory.Begins state place next (memory.transferCeiling state [place])

structure BeginExhausted (memory : Memory lang profile) (state : MemoryRegisters language profile)
    (place : PlaceId) : Prop where
  valid : memory.BeginValid state place
  unavailable : ¬ ∃ next, memory.Begins state place next

theorem BeginExhausted.fresh {memory : Memory lang profile} {q : MemoryRegisters language profile}
    {root} (h : memory.BeginExhausted q root) : root ∉ q.live := by
  obtain ⟨_, fresh, _⟩ := h.valid
  exact fresh

/-- A virtual begin in a widened execution is already possible on the
actual target. Only a materialized root can therefore exhaust. -/
theorem BeginExhausted.materialized {memory : Memory lang profile} {q : MemoryRegisters language profile}
    {root} (h : memory.BeginExhausted q root) : memory.classAt q.frame root = some .materialized := by
  obtain ⟨_, fresh, ⟨virtual, _⟩ | ⟨cls, _⟩⟩ := h.valid
  · exact (h.unavailable ⟨_, fresh, .inl ⟨virtual, rfl⟩⟩).elim
  · exact cls

theorem BeginExhausted.nonemptyLayout {memory : Memory lang profile} {q : MemoryRegisters language profile}
    {root} (h : memory.BeginExhausted q root) : ∃ layout, memory.layoutAt q.frame root = some layout ∧ 0 < layout.size := by
  obtain ⟨_, fresh, ⟨virtual, _⟩ | ⟨cls, layout, found, zero | placed⟩⟩ := h.valid
  · exact (h.unavailable ⟨_, fresh, .inl ⟨virtual, rfl⟩⟩).elim
  · exact (h.unavailable ⟨_, fresh, .inr ⟨cls, layout, found, .inl ⟨zero.1, rfl⟩⟩⟩).elim
  · exact ⟨layout, found, placed.1⟩

def endOwnerView (memory : Memory lang profile) (state : MemoryRegisters language profile)
    (place : PlaceId) : Option (Own.State × Hybrid.Place) :=
  (memory.rootType state.frame place).map fun ty =>
    let moved := state.movedFields.filterMap fun (owner, path) =>
      if owner == place then some path else none
    let discharged := !state.initialized.contains place ||
      (!moved.isEmpty &&
        (memory.classAt state.frame place).any fun storage =>
          (memory.loadBacking state (ty := ty) ⟨⟨place, []⟩, storage⟩).any fun value =>
            canDiscard language memory.declarations true (moved.foldl (fun depth path => max depth path.length) 0) ty value moved)
    memory.ownerView state place ty (if discharged then .moved else .owned)

def canEnd (memory : Memory lang profile) (state : MemoryRegisters language profile)
    (place : PlaceId) : Bool :=
  (memory.endOwnerView state place).any fun (owners, id) => Own.canDropPlaces owners [id]

theorem canEnd_iff (memory : Memory lang profile) (state : MemoryRegisters language profile)
    (place : PlaceId) :
    memory.canEnd state place = true ↔
      ∃ view, memory.endOwnerView state place = some view ∧ Own.canDropPlaces view.1 [view.2] = true := by
  simp only [canEnd]
  cases found : memory.endOwnerView state place
  · simp
  · rename_i view
    cases view
    simp

def Ends (memory : Memory lang profile) (state : MemoryRegisters language profile)
    (place : PlaceId) (next : MemoryRegisters language profile) : Prop :=
  (place ∈ state.live ∧ memory.canEnd state place) ∧
  let ownership := match AList.lookup state.addressIds place with
    | none => state.ownership
    | some id => Own.erasePlaces state.ownership [id]
  let dead := {state with
    ownership
    live := state.live.erase place
    initialized := state.initialized.erase place
    zeroValues := AList.erase state.zeroValues place
    virtualValues := AList.erase state.virtualValues place
    materialized := AList.erase state.materialized place
    addressIds := AList.erase state.addressIds place
    movedFields := state.movedFields.filter (fun (owner, _) => owner != place)}
  (memory.classAt state.frame place = some .virtual ∧ next = dead) ∨
  (memory.classAt state.frame place = some .materialized ∧
    ((∃ layout, memory.layoutAt state.frame place = some layout ∧ layout.size = 0 ∧ next = dead) ∨
    (∃ range block bytes, AList.lookup state.materialized place = some range ∧ range.ptr.prov = some block ∧
      state.bytes.free block = some bytes ∧ next = {dead with bytes := bytes})))

def readOperands (memory : Memory lang profile) :
    List (Sigma (MemoryRead _ lang.literal)) → MemoryRegisters language profile →
    Option (List language.operands.Val × MemoryRegisters language profile)
  | [], state => some ([], state)
  | ⟨_, operand⟩ :: rest, state => do
    let (value, afterRead) ← memory.readValue state operand
    let (values, next) ← memory.readOperands rest afterRead
    return (value :: values, next)

/-- One placement sequence for a parameter list. The flag records whether this
sequence encountered an infeasible joint reservation. The allocator may
check the remaining batch at any prefix, including before its first write. -/
inductive WriteParams (memory : Memory lang profile) :
    List (Sigma (MemoryPlace language.operands.Ty)) → List language.operands.Val →
      MemoryRegisters language profile → MemoryRegisters language profile → (exhausting : optParam Bool false) →
      (ceiling : optParam Nat profile.memoryTarget.addressCeiling) → Prop
  | nil (state) {ceiling} : WriteParams memory [] [] state state false ceiling
  | cons {ty} {place : MemoryPlace _ ty} {params value values state started stored next exhausting ceiling} :
      (if state.live.contains place.logical.root then started = state
        else memory.Begins state place.logical.root started ceiling) →
      memory.Writes started place value stored ceiling →
      WriteParams memory params values stored next exhausting ceiling →
      WriteParams memory (⟨ty, place⟩ :: params) (value :: values) state next exhausting ceiling
  | exhausted {ty} {place : MemoryPlace _ ty} {params value values state} :
      (¬ memory.ParamSpaceFits (⟨ty, place⟩ :: params) state) →
      WriteParams memory (⟨ty, place⟩ :: params) (value :: values) state state true

/-- Materialized handles at the checkpoint name existing live allocations.
A hypothetical transfer changes the address budget for fresh reservations.
Its incoming handles and occupied intervals must already be physical. -/
def resident (memory : Memory lang profile) (q : MemoryRegisters language profile)
    (key : PlaceId) (r : Hybrid.Range) : Bool := (do
  let l ← memory.layoutAt q.frame key
  let id ← r.ptr.prov
  let b ← q.bytes.block id
  return decide (CoversBlock r b ∧ r.extent = l.size ∧ r.align = l.align ∧
    l.align ∣ r.ptr.addr ∧ profile.memoryTarget.null < r.ptr.addr ∧
    r.ptr.space ∈ profile.memoryTarget.spaces ∧ id.id < q.bytes.next)).getD false

def Inside (heap : Mem.Memory) (ceiling : Nat) : Prop :=
  ∀ e ∈ heap.blocks, e.2.live = true → e.2.base + e.2.size < ceiling

def TransferCheckpoint (memory : Memory lang profile) (q : MemoryRegisters language profile) (ceiling : Nat) : Prop :=
  (∀ e ∈ q.materialized, memory.resident q e.1 e.2 = true) ∧
    Inside q.bytes (min profile.memoryTarget.addressCeiling ceiling)

instance (memory : Memory lang profile) (q : MemoryRegisters language profile) (ceiling : Nat) :
    Decidable (memory.TransferCheckpoint q ceiling) := by
  unfold TransferCheckpoint Inside
  infer_instance

/-- The checkpoint and every write fit the given ceiling. The default budgets
for the complete transfer. Codecs and layout limits always use the physical target. -/
def ParamsValid (memory : Memory lang profile)
    (params : List (Sigma (MemoryPlace language.operands.Ty))) (values : List language.operands.Val)
    (state : MemoryRegisters language profile)
    (ceiling : Nat := memory.transferCeiling (language := language) state (params.map fun p => p.2.logical.root)) : Prop :=
  memory.TransferCheckpoint state ceiling ∧ ∃ next, memory.WriteParams params values state next false ceiling

/-- A failed physical prefix rolls back only when the complete transfer is
valid and no joint placement was available at the original checkpoint. -/
def ParamOutcome (memory : Memory lang profile)
    (params : List (Sigma (MemoryPlace language.operands.Ty))) (values : List language.operands.Val)
    (state next : MemoryRegisters language profile) (exhausting : Bool) : Prop :=
  if exhausting then
    memory.WriteParams params values state next true ∧
      memory.ParamsValid params values state ∧ ¬ memory.ParamSpaceFits params state
  else memory.WriteParams params values state next false

theorem ParamOutcome.valid_of_exhausted {memory : Memory lang profile} {params values}
    {state next : MemoryRegisters language profile} (h : memory.ParamOutcome params values state next true) :
    memory.ParamsValid params values state := h.2.1

/-- Joint space alone excludes exhaustion, in particular for every valid transfer. -/
theorem ParamSpaceFits.not_exhausted {memory : Memory lang profile} {params values}
    {state next : MemoryRegisters language profile} (fits : memory.ParamSpaceFits params state) :
    ¬ memory.ParamOutcome params values state next true := fun h => h.2.2 fits

/-- A valid transfer without a physical joint placement can abort atomically
at the checkpoint, before committing any of its writes. -/
theorem ParamsValid.exhausted_of_no_space {memory : Memory lang profile} {params values}
    {state : MemoryRegisters language profile} (valid : memory.ParamsValid params values state)
    (unavailable : ¬ memory.ParamSpaceFits params state) :
    memory.ParamOutcome params values state state true := by
  refine ⟨?_, valid, unavailable⟩
  obtain ⟨_, path⟩ := valid.2
  cases path with
  | nil => exact (unavailable trivial).elim
  | cons => exact .exhausted unavailable

inductive EndLocals (memory : Memory lang profile) :
    List PlaceId → MemoryRegisters language profile → MemoryRegisters language profile → Prop
  | nil (state) : EndLocals memory [] state state
  | cons {place rest state ended next} :
      memory.Ends state place ended → EndLocals memory rest ended next →
      EndLocals memory (place :: rest) state next

def Call (memory : Memory lang profile) (callee : FnId)
    (dst : Option (Sigma (MemoryPlace language.operands.Ty)))
    (args : List (Sigma (MemoryRead _ lang.literal)))
    (state next : MemoryRegisters language profile) (exhausting : Bool := false) : Prop :=
  ∃ values afterRead graph entry,
    memory.readOperands args state = some (values, afterRead) ∧
    memory.graphAt callee = some graph ∧ graph.blocks.find? (·.id == graph.entry) = some entry ∧
    args.map Sigma.fst = entry.params.map Sigma.fst ∧
    memory.ParamOutcome entry.params values
      { toMemoryFrame := ⟨callee, graph.entry, 0, [], [], [], [], [], [], []⟩
        bytes := afterRead.bytes
        ownership := afterRead.ownership
        nextAddressId := afterRead.nextAddressId
        effects := afterRead.effects
        callers := ⟨afterRead.advance.toMemoryFrame, dst⟩ :: afterRead.callers } next exhausting

def Return (memory : Memory lang profile) (operand : Option (Sigma (MemoryRead _ lang.literal)))
    (state next : MemoryRegisters language profile) (exhausting : Bool := false) : Prop :=
  ∃ caller rest values afterRead ended,
    state.callers = caller :: rest ∧
    memory.readOperands operand.toList state = some (values, afterRead) ∧
    memory.EndLocals afterRead.live afterRead ended ∧
    operand.toList.map Sigma.fst = caller.destination.toList.map Sigma.fst ∧
    memory.ParamOutcome caller.destination.toList values
      { toMemoryFrame := caller.caller, bytes := ended.bytes, callers := rest, effects := ended.effects, ownership := ended.ownership, nextAddressId := ended.nextAddressId } next exhausting

def Transfer (memory : Memory lang profile) (edge : CFGEdge (Sigma (MemoryRead _ lang.literal)))
    (state next : MemoryRegisters language profile) (exhausting : Bool := false) : Prop :=
  ∃ values afterRead block,
    memory.readOperands edge.arguments state = some (values, afterRead) ∧
    memory.blockAt {state with block := edge.target} = some block ∧
    edge.arguments.map Sigma.fst = block.params.map Sigma.fst ∧
    memory.ParamOutcome block.params values {afterRead with block := edge.target, instruction := 0} next exhausting

/-- Splitting a value transfers each bound field once. An omitted active field
must be Copy, and every destination has the declared type of its field. -/
def DestructureFields (language : CoreLanguage) (env : Declarations) (ty : language.operands.Ty)
    (value : language.operands.Val) (bindings : List (FieldId × language.operands.Ty)) : Prop :=
  (bindings.map Prod.fst).Nodup ∧
  ∃ fields, language.activeFields env ty value = some fields ∧
    (∀ binding ∈ bindings,
      binding.1 ∈ fields ∧ language.fieldType ty binding.1 = some binding.2) ∧
    ∀ field ∈ fields, field ∉ bindings.map Prod.fst →
      ∃ fieldTy, language.fieldType ty field = some fieldTy ∧
        language.operands.isCopy fieldTy = true

def firstTrap (opcode : Opcode) (values : List language.operands.Val)
    (checks : List OperationCheck) : Option TrapKind :=
  (checks.find? fun check => check.disposition == .residual &&
    language.checkTrap opcode check.discriminator values).map OperationCheck.trap

def instructionTrap (memory : Memory lang profile) (state : MemoryRegisters language profile) :
    MemoryInst lang → Option TrapKind
  | @MemoryInst.op _ _ opcode _ _ _ _ args checks _ => do
    let (values, _) ← memory.readArgs args state
    firstTrap (.operator opcode) values checks
  | .call callee _ args checks => do
    let (values, _) ← memory.readOperands args state
    firstTrap (.call callee) values checks
  | _ => none

/-- Taking an address assigns a fresh identity to the current lifetime on first use.
The identity is independent of the numeric placement and survives suspension. -/
def prepareAddresses (state : MemoryRegisters language profile)
    (operands : List (Sigma (MemoryPlace language.operands.Ty))) :
    MemoryRegisters language profile :=
  operands.foldl (fun state operand =>
    let root := operand.2.logical.root
    if (AList.lookup state.addressIds root).isSome then state
    else {state with
      addressIds := (root, ⟨state.nextAddressId⟩) :: state.addressIds
      nextAddressId := state.nextAddressId + 1}) state

/-- Preparing no operand addresses is the identity. -/
@[simp] theorem prepareAddresses_nil (s : MemoryRegisters language profile) : prepareAddresses s [] = s := rfl

def resolveAddress (memory : Memory lang profile)
    (state : MemoryRegisters language profile) (logical : Bool)
    (operand : Sigma (MemoryPlace language.operands.Ty)) :
    Option (OperationAddress language.operands.Ty) := do
  let place := operand.2
  if !memory.validPlace state place || !state.live.contains place.logical.root ||
      !initializedAt state place.logical.root place.logical.path then none else
  let provenance ← AList.lookup state.addressIds place.logical.root
  if logical then
    return ⟨operand.1, place.logical.root, place.logical.path, none, provenance, .logical⟩
  else
    if place.storage != .materialized then none else
    if memory.zeroRoot state.frame place.logical.root then
      if !place.logical.path.isEmpty then
        let layout ← memory.layoutAt state.frame place.logical.root
        let (offset, field) ← layout.project place.logical.path
        if offset + field.size != 0 then none else
          some ⟨operand.1, place.logical.root, place.logical.path, none, provenance, .zero⟩
      else some ⟨operand.1, place.logical.root, place.logical.path, none, provenance, .zero⟩
    else
      let range ← memory.rangeAt state place.logical
      let _ ← state.bytes.access profile.memoryTarget range.ptr range.extent range.align
      return ⟨operand.1, place.logical.root, place.logical.path, some range, provenance, .bytes⟩

private def addressedValues (logical : Bool) (frame : MemoryFrame language.operands.Val) :
    AList Hybrid.Place language.operands.Val :=
  let values := if logical then frame.virtualValues else frame.zeroValues
  frame.addressIds.filterMap fun (root, id) =>
    (AList.lookup values root).map fun value => (id, value)

def operationStore (state : MemoryRegisters language profile) (logical : Bool) :
    OperationStore language.operands.Val :=
  ⟨state.bytes, state.ownership,
    addressedValues logical state.toMemoryFrame ++
      state.callers.flatMap fun continuation => addressedValues logical continuation.caller⟩

private def updateAddressed (logical : Bool) (values : AList Hybrid.Place language.operands.Val)
    (frame : MemoryFrame language.operands.Val) : MemoryFrame language.operands.Val :=
  let update := List.map fun (root, value) =>
    let changed := (AList.lookup frame.addressIds root).bind (AList.lookup values)
    (root, changed.getD value)
  if logical then {frame with virtualValues := update frame.virtualValues}
    else {frame with zeroValues := update frame.zeroValues}

/-- Install logical writes through references in the owning frame. The operation can
only update addressed values that were present before the step. Physical bytes remain
the authority for nonempty roots. -/
def applyOperation (state : MemoryRegisters language profile) (logical : Bool)
    (store : OperationStore language.operands.Val) : MemoryRegisters language profile :=
  {state with
    toMemoryFrame := updateAddressed logical store.addressedValues state.toMemoryFrame
    callers := state.callers.map fun continuation =>
      {continuation with caller := updateAddressed logical store.addressedValues continuation.caller}
    bytes := store.bytes
    ownership := store.ownership}

/-- Updating values through no address ids changes nothing: a lookup that never finds leaves every
entry at its default. -/
private theorem map_getD_none {V : Type} {f : PlaceId → Option V} (hf : ∀ r, f r = none)
    (xs : AList PlaceId V) :
    List.map (fun (e : PlaceId × V) => (e.1, (f e.1).getD e.2)) xs = xs := by
  conv => rhs; rw [← List.map_id xs]
  exact List.map_congr_left fun e _ => by rw [hf]; rfl

/-- **An operation that addresses nothing leaves the state unchanged**: installing the state's own
store (`operationStore`) with no addressed values gives back the state.

The proof uses the frame update through definitional unfolding. -/
theorem applyOperation_id {s : MemoryRegisters language profile} {logical : Bool}
    (h : (operationStore s logical).addressedValues = []) :
    applyOperation s logical (operationStore s logical) = s := by
  have hstore : operationStore s logical = ⟨s.bytes, s.ownership, []⟩ := by
    rw [← h]; rfl
  rw [hstore]
  have hbind : ∀ (ids : AList PlaceId Hybrid.Place) r,
      (AList.lookup ids r).bind (AList.lookup ([] : AList Hybrid.Place language.operands.Val)) = none :=
    fun ids r => by cases AList.lookup ids r <;> rfl
  have hframe : ∀ f, (applyOperation (profile := profile) {s with toMemoryFrame := f} logical
      ⟨s.bytes, s.ownership, []⟩).toMemoryFrame = f := fun f => by
    cases logical
    · exact congrArg (fun z => {f with zeroValues := z}) (map_getD_none (hbind f.addressIds) f.zeroValues)
    · exact congrArg (fun z => {f with virtualValues := z}) (map_getD_none (hbind f.addressIds) f.virtualValues)
  calc applyOperation s logical ⟨s.bytes, s.ownership, []⟩
      = {s with
          toMemoryFrame := (applyOperation (profile := profile) {s with toMemoryFrame := s.toMemoryFrame} logical
            ⟨s.bytes, s.ownership, []⟩).toMemoryFrame
          callers := s.callers.map fun c => {c with caller := (applyOperation (profile := profile) {s with toMemoryFrame := c.caller}
            logical ⟨s.bytes, s.ownership, []⟩).toMemoryFrame}} := rfl
    _ = s := by simp only [hframe, List.map_id']

/-- A state whose frames hold no address ids addresses nothing. Each frame's addressed values are
reached by unfolding the public `operationStore`; the private per-frame helper is matched by `show`. -/
theorem operationStore_addressed_nil {s : MemoryRegisters language profile} {logical : Bool}
    (hact : s.addressIds = []) (hcall : ∀ c ∈ s.callers, c.caller.addressIds = []) :
    (operationStore s logical).addressedValues = [] := by
  unfold operationStore
  rw [List.append_eq_nil_iff, List.flatMap_eq_nil_iff]
  refine ⟨?_, fun c hc => ?_⟩
  · show List.filterMap _ s.addressIds = []
    rw [hact]; rfl
  · show List.filterMap _ c.caller.addressIds = []
    rw [hcall c hc]; rfl

/-- A state whose frames hold no values of the operation's kind addresses nothing (unfolded as in
`operationStore_addressed_nil`). -/
theorem operationStore_addressed_nil_of_values {s : MemoryRegisters language profile} {logical : Bool}
    (hact : (if logical then s.virtualValues else s.zeroValues) = [])
    (hcall : ∀ c ∈ s.callers, (if logical then c.caller.virtualValues else c.caller.zeroValues) = []) :
    (operationStore s logical).addressedValues = [] := by
  unfold operationStore
  rw [List.append_eq_nil_iff, List.flatMap_eq_nil_iff]
  refine ⟨?_, fun c hc => ?_⟩
  · show List.filterMap _ s.addressIds = []
    simp only [hact]; exact List.filterMap_eq_nil_iff.mpr fun _ _ => rfl
  · show List.filterMap _ c.caller.addressIds = []
    simp only [hcall c hc]; exact List.filterMap_eq_nil_iff.mpr fun _ _ => rfl

def InstructionStepWith (memory : Memory lang profile)
    (state next : MemoryRegisters language profile) (logical startDefinitions : Bool) (instruction : MemoryInst lang)
    (exhausting : Bool := false) : Prop := match instruction with
  | .bind dst src =>
    ∃ value afterRead stored, memory.readValue state src = some (value, afterRead) ∧
      (if logical || startDefinitions then memory.ParamOutcome [⟨_, dst⟩] [value] afterRead stored exhausting
        else if exhausting then False else memory.Writes afterRead dst value stored) ∧ next = stored.advance
  | .assign dst src => if exhausting then False else
    ∃ value afterRead stored, memory.readValue state src = some (value, afterRead) ∧
      memory.Writes afterRead dst value stored ∧ next = stored.advance
  | @MemoryInst.op _ _ opcode types ty dst _ args checks addresses =>
    ∃ values afterReads operands result effects changed stored, memory.readArgs args state = some (values, afterReads) ∧
      firstTrap (.operator opcode) values checks = none ∧
      addresses.mapM (memory.resolveAddress (prepareAddresses afterReads addresses) logical) = some operands ∧
      let ready := prepareAddresses afterReads addresses
      let before := operationStore ready logical
      language.operation memory.declarations opcode types ty values profile.memoryTarget operands before result effects changed ∧
      List.map Prod.fst changed.addressedValues = List.map Prod.fst before.addressedValues ∧
      let afterOperation := applyOperation ready logical changed
      (if logical || startDefinitions then memory.ParamOutcome [⟨_, dst⟩] [result] afterOperation stored exhausting
        else if exhausting then False else memory.Writes afterOperation dst result stored) ∧
      next = {stored.advance with effects := stored.effects ++ effects}
  | @MemoryInst.addWithOverflow _ _ t dst flag lhs rhs =>
    language.scalarType (lang.intTy t) = some (.int t) ∧
    language.scalarType lang.bool = some .bool ∧
    placesDisjoint dst.logical flag.logical ∧
    ∃ lv afterLhs rv afterReads x y stored,
      memory.readValue state lhs = some (lv, afterLhs) ∧
      memory.readValue afterLhs rhs = some (rv, afterReads) ∧
      language.valueShape ▸ lv = CoreValue.scalar (.int t x) ∧
      language.valueShape ▸ rv = CoreValue.scalar (.int t y) ∧
      let sum : language.operands.Val :=
        language.valueShape.symm ▸ CoreValue.scalar (.int t (wrapping t .add x y))
      let overflowed : language.operands.Val :=
        language.valueShape.symm ▸ CoreValue.scalar (.bool (decide (checked t .add x y = .error .overflow)))
      (if logical || startDefinitions then
        memory.ParamOutcome [⟨_, dst⟩, ⟨_, flag⟩] [sum, overflowed] afterReads stored exhausting
      else if exhausting then False
      else ∃ mid, memory.Writes afterReads dst sum mid ∧ memory.Writes mid flag overflowed stored) ∧
      next = stored.advance
  | .beginLifetime place => if exhausting then memory.BeginExhausted state place else
    ∃ started, memory.Begins state place started ∧ next = started.advance
  | .endLifetime place => if exhausting then False else
    ∃ ended, memory.Ends state place ended ∧ next = ended.advance
  | @MemoryInst.destructure _ _ ty src bindings =>
    ∃ value afterRead fields stored,
      memory.readValue state (if language.operands.isCopy ty then .copy src else .move src) =
        some (value, afterRead) ∧
      DestructureFields language memory.declarations ty value (bindings.map fun (field, dst) => (field, dst.1)) ∧
      bindings.mapM (fun binding => language.field value [binding.1]) = some fields ∧
      memory.ParamOutcome (bindings.map Prod.snd) fields afterRead stored exhausting ∧ next = stored.advance
  | .call callee dst args checks =>
    memory.instructionTrap state (.call callee dst args checks) = none ∧
      memory.Call callee dst args state next exhausting

/-! ### `addWithOverflow` step lemmas -/

theorem addWithOverflow_no_trap (memory : Memory lang profile)
    (state : MemoryRegisters language profile) (t : IntTy)
    (dst : MemoryPlace _ (lang.intTy t)) (flag : MemoryPlace _ lang.bool)
    (lhs rhs : MemoryRead _ lang.literal (lang.intTy t)) :
    memory.instructionTrap state (.addWithOverflow t dst flag lhs rhs) = none :=
  rfl

theorem addWithOverflow_cannot_exhaust {memory : Memory lang profile}
    {state next : MemoryRegisters language profile} {t : IntTy}
    {dst : MemoryPlace _ (lang.intTy t)} {flag : MemoryPlace _ lang.bool}
    {lhs rhs : MemoryRead _ lang.literal (lang.intTy t)} :
    ¬ memory.InstructionStepWith state next false false (.addWithOverflow t dst flag lhs rhs) true := by
  rintro ⟨_, _, _, _, _, _, _, _, _, _, _, _, _, _, hFail, _⟩
  exact hFail

theorem addWithOverflow_distinct {memory : Memory lang profile}
    {state next : MemoryRegisters language profile} {logical startDefinitions exhausting : Bool}
    {t : IntTy} {dst : MemoryPlace _ (lang.intTy t)} {flag : MemoryPlace _ lang.bool}
    {lhs rhs : MemoryRead _ lang.literal (lang.intTy t)}
    (step : memory.InstructionStepWith state next logical startDefinitions
      (.addWithOverflow t dst flag lhs rhs) exhausting) :
    placesDisjoint dst.logical flag.logical :=
  step.2.2.1

theorem addWithOverflow_aliased_stuck {memory : Memory lang profile}
    {state next : MemoryRegisters language profile} {logical startDefinitions exhausting : Bool}
    {t : IntTy} {dst : MemoryPlace _ (lang.intTy t)} {flag : MemoryPlace _ lang.bool}
    {lhs rhs : MemoryRead _ lang.literal (lang.intTy t)}
    (hRoot : dst.logical.root = flag.logical.root)
    (hDstPath : dst.logical.path = []) (hFlagPath : flag.logical.path = []) :
    ¬ memory.InstructionStepWith state next logical startDefinitions
      (.addWithOverflow t dst flag lhs rhs) exhausting := by
  intro step
  rcases addWithOverflow_distinct step with hNe | hNoOverlap
  · exact hNe hRoot
  · simp [pathsOverlap, hDstPath, hFlagPath] at hNoOverlap

private theorem readValue_instruction_eq {memory : Memory lang profile}
    {state next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {read : MemoryRead _ lang.literal ty} {v : language.operands.Val}
    (h : memory.readValue state read = some (v, next)) :
    next.instruction = state.instruction ∧ next.effects = state.effects := by
  cases read with
  | literal lit =>
    simp only [readValue] at h
    obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp h
    cases eq
    exact ⟨rfl, rfl⟩
  | copy place =>
    obtain rfl := ((copyRead_iff memory state place v next).mp h).2.2.2
    exact ⟨rfl, rfl⟩
  | move place =>
    simp only [readValue, bind, Option.bind] at h
    cases ho : Own.move (memory.ownerView state place.logical.root ty .owned).1
        (memory.ownerView state place.logical.root ty .owned).2 <;>
      cases hv : memory.loadValue state place <;> simp only [ho, hv] at h <;> try contradiction
    split at h <;> obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj h) <;> exact ⟨rfl, rfl⟩

private theorem writeValue_instruction_eq {memory : Memory lang profile}
    {state next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {place : MemoryPlace _ ty} {v : language.operands.Val} {ceiling : Nat}
    (h : memory.writeValue state place v ceiling = some next) :
    next.instruction = state.instruction ∧ next.effects = state.effects := by
  simp only [writeValue] at h
  split at h
  · cases h
  · simp only [bind, Option.bind] at h
    cases ha : memory.authorizeWrite state place ceiling with
    | none => simp [ha] at h
    | some owners =>
      simp only [ha] at h
      cases hst : place.storage with
      | virtual =>
        simp only [hst] at h
        cases hr : replaceLocal (language := language) (markWritten state place owners).virtualValues place.logical v with
        | none => simp [hr] at h
        | some tbl =>
          simp only [hr, pure, Option.some.injEq] at h
          subst h; exact ⟨rfl, rfl⟩
      | materialized =>
        simp only [hst] at h
        split at h
        · cases hr : replaceLocal (language := language) (markWritten state place owners).zeroValues place.logical v with
          | none => simp [hr] at h
          | some tbl =>
            simp only [hr, pure, Option.some.injEq] at h
            subst h; exact ⟨rfl, rfl⟩
        · cases hrg : memory.rangeAt (markWritten state place owners) place.logical with
          | none => simp [hrg] at h
          | some rg =>
            simp only [hrg] at h
            cases hbr : byteRuns profile.memoryTarget ty v with
            | none => simp [hbr] at h
            | some runs =>
              simp only [hbr] at h
              cases hsr : storeRuns profile.memoryTarget ceiling rg runs (markWritten state place owners).bytes with
              | none => simp [hsr] at h
              | some bs =>
                simp only [hsr, pure, Option.some.injEq] at h
                subst h; exact ⟨rfl, rfl⟩

private theorem begins_instruction_eq {memory : Memory lang profile}
    {state next : MemoryRegisters language profile} {place : PlaceId} {ceiling : Nat}
    (h : memory.Begins state place next ceiling) :
    next.instruction = state.instruction ∧ next.effects = state.effects := by
  rcases h.2 with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;> exact ⟨rfl, rfl⟩

private theorem writeParams_instruction_eq {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {state next : MemoryRegisters language profile} {exhausting : Bool} {ceiling : Nat}
    (h : memory.WriteParams ps vs state next exhausting ceiling) :
    next.instruction = state.instruction ∧ next.effects = state.effects := by
  induction h with
  | nil _ => exact ⟨rfl, rfl⟩
  | @cons _ _ _ _ _ state' started' stored' _ _ _ hStart hWrite _ ih =>
    have hs : started'.instruction = state'.instruction ∧ started'.effects = state'.effects := by
      split at hStart
      · subst hStart; exact ⟨rfl, rfl⟩
      · exact begins_instruction_eq hStart
    have hw := writeValue_instruction_eq hWrite.2.2.1
    exact ⟨ih.1.trans (hw.1.trans hs.1), ih.2.trans (hw.2.trans hs.2)⟩
  | exhausted _ => exact ⟨rfl, rfl⟩

/-- A normal `addWithOverflow` step advances the program counter by exactly one and
emits no side effects. -/
theorem addWithOverflow_step_advances {memory : Memory lang profile}
    {state next : MemoryRegisters language profile} {logical startDefinitions : Bool}
    {t : IntTy} {dst : MemoryPlace _ (lang.intTy t)} {flag : MemoryPlace _ lang.bool}
    {lhs rhs : MemoryRead _ lang.literal (lang.intTy t)}
    (step : memory.InstructionStepWith state next logical startDefinitions
      (.addWithOverflow t dst flag lhs rhs) false) :
    next.instruction = state.instruction + 1 ∧ next.effects = state.effects := by
  obtain ⟨_, _, _, lv, afterLhs, rv, afterReads, x, y, stored, hLhs, hRhs, _, _, hStore, rfl⟩ := step
  have h1 := readValue_instruction_eq hLhs
  have h2 := readValue_instruction_eq hRhs
  have h3 : stored.instruction = afterReads.instruction ∧ stored.effects = afterReads.effects := by
    cases hMode : (logical || startDefinitions)
    · simp only [hMode, Bool.false_eq_true, ↓reduceIte] at hStore
      obtain ⟨mid, hW1, hW2⟩ := hStore
      have hw1 := writeValue_instruction_eq hW1.2.2.1
      have hw2 := writeValue_instruction_eq hW2.2.2.1
      exact ⟨hw2.1.trans hw1.1, hw2.2.trans hw1.2⟩
    · simp only [hMode, ↓reduceIte, ParamOutcome, Bool.false_eq_true] at hStore
      exact writeParams_instruction_eq hStore
  exact ⟨by simp only [MemoryRegisters.advance, h3.1, h2.1, h1.1],
    by simp only [MemoryRegisters.advance, h3.2, h2.2, h1.2]⟩

/-- Virtual two-result `addWithOverflow` (as decoded from SSA/BIR registers) can never
exhaust physical allocation space. -/
theorem addWithOverflow_virtual_cannot_exhaust {memory : Memory lang profile}
    {state next : MemoryRegisters language profile} {logical startDefinitions : Bool}
    {t : IntTy} {dst : MemoryPlace _ (lang.intTy t)} {flag : MemoryPlace _ lang.bool}
    {lhs rhs : MemoryRead _ lang.literal (lang.intTy t)}
    (hDst : memory.classAt state.frame dst.logical.root = some .virtual)
    (hFlag : memory.classAt state.frame flag.logical.root = some .virtual) :
    ¬ memory.InstructionStepWith state next logical startDefinitions
      (.addWithOverflow t dst flag lhs rhs) true := by
  rintro ⟨_, _, _, lv, afterLhs, rv, afterReads, x, y, stored, hLhs, hRhs, _, _, hStore, _⟩
  cases hMode : (logical || startDefinitions)
  · simp only [hMode, Bool.false_eq_true, ↓reduceIte] at hStore
  · simp only [hMode, ↓reduceIte, ParamOutcome] at hStore
    have hFrame1 : afterLhs.frame = state.frame := by
      cases lhs with
      | literal _ =>
        simp only [readValue] at hLhs
        obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp hLhs
        cases eq; rfl
      | copy place => exact congrArg (fun s => s.frame) (((copyRead_iff ..).mp hLhs).2.2.2)
      | move place =>
        simp only [readValue, bind, Option.bind] at hLhs
        cases ho : Own.move (memory.ownerView state place.logical.root (lang.intTy t) .owned).1
            (memory.ownerView state place.logical.root (lang.intTy t) .owned).2 <;>
          cases hv : memory.loadValue state place <;> simp only [ho, hv] at hLhs <;> try contradiction
        split at hLhs <;> obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj hLhs) <;> rfl
    have hFrame2 : afterReads.frame = afterLhs.frame := by
      cases rhs with
      | literal _ =>
        simp only [readValue] at hRhs
        obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp hRhs
        cases eq; rfl
      | copy place => exact congrArg (fun s => s.frame) (((copyRead_iff ..).mp hRhs).2.2.2)
      | move place =>
        simp only [readValue, bind, Option.bind] at hRhs
        cases ho : Own.move (memory.ownerView afterLhs place.logical.root (lang.intTy t) .owned).1
            (memory.ownerView afterLhs place.logical.root (lang.intTy t) .owned).2 <;>
          cases hv : memory.loadValue afterLhs place <;> simp only [ho, hv] at hRhs <;> try contradiction
        split at hRhs <;> obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj hRhs) <;> rfl
    have hFrame : afterReads.frame = state.frame := hFrame2.trans hFrame1
    have hEmpty : memory.freshLayouts afterReads [dst.logical.root, flag.logical.root] = [] := by
      have hSingle (live : List PlaceId) :
          memory.freshLayoutsFrom state.frame live [flag.logical.root] = [] := by
        unfold freshLayoutsFrom
        split
        · rfl
        · simp [freshLayoutsFrom, hFlag]
      unfold freshLayouts freshLayoutsFrom
      rw [hFrame]
      split
      · exact hSingle afterReads.live
      · simp [hDst, hSingle]
    have hFits : memory.ParamSpaceFits [⟨_, dst⟩, ⟨_, flag⟩] afterReads := by
      unfold ParamSpaceFits ReservationsFit
      simp only [List.map_cons, List.map_nil, hEmpty, List.foldr_nil]
    exact hStore.2.2 hFits

def InstructionStep (memory : Memory lang profile)
    (state next : MemoryRegisters language profile) (logical : Bool := false) (op : MemoryInst lang)
    (exhausting : Bool := false) : Prop :=
  memory.InstructionStepWith state next logical false op exhausting

def ControlStep (memory : Memory lang profile)
    (state next : MemoryRegisters language profile)
    (ending : MemoryTerm lang) (exhausting : Bool := false) : Prop := match ending with
  | .jump edge => memory.Transfer edge state next exhausting
  | .branch test yes no =>
    ∃ value afterRead flag, memory.readValue state test = some (value, afterRead) ∧
      language.operands.test value = some flag ∧
      memory.Transfer (if flag then yes else no) afterRead next exhausting
  | .ret value => memory.Return value state next exhausting
  | .trap .. | .invalid => False

/-- Both outcomes share instruction fetch and all guards preceding a reservation.
Only a normal outcome supplies the successor registers to commit. -/
def StepOutcome (memory : Memory lang profile)
    (state next : MemoryRegisters language profile) (exhausting : Bool) (startDefinitions : Bool := false) : Prop :=
  ∃ block, memory.blockAt state = some block ∧
    match block.body[state.instruction]? with
    | some op => memory.InstructionStepWith state next false startDefinitions op.instruction exhausting
    | none => state.instruction = block.body.length ∧ memory.ControlStep state next block.ending exhausting

theorem StepOutcome.instructionAtWith {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {startDefinitions exhausting block op} (tick : memory.StepOutcome q next exhausting startDefinitions)
    (found : memory.blockAt q = some block) (pc : block.body[q.instruction]? = some op) :
    memory.InstructionStepWith q next false startDefinitions op.instruction exhausting := by
  obtain ⟨_, lookup, body⟩ := tick
  cases Option.some.inj (lookup.symm.trans found)
  rw [pc] at body
  exact body

theorem StepOutcome.instructionAt {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {exhausting block op} (tick : memory.StepOutcome q next exhausting)
    (found : memory.blockAt q = some block) (pc : block.body[q.instruction]? = some op) :
    memory.InstructionStep q next false op.instruction exhausting :=
  tick.instructionAtWith found pc

theorem StepOutcome.terminatorAt {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {startDefinitions exhausting block} (tick : memory.StepOutcome q next exhausting startDefinitions)
    (found : memory.blockAt q = some block) (pc : block.body[q.instruction]? = none) :
    memory.ControlStep q next block.ending exhausting := by
  obtain ⟨_, lookup, body⟩ := tick
  cases Option.some.inj (lookup.symm.trans found)
  rw [pc] at body
  exact body.2

/-- An instruction commits its ordinary successor or aborts at its original PC.
A failed reservation inside a compound transfer commits no partial writes or effects. -/
def Step (memory : Memory lang profile) (state next : MemoryRegisters language profile)
    (startDefinitions : Bool := false) : Prop :=
  if state.resourceExhausted then False else if next.resourceExhausted then
    next = {state with resourceExhausted := true} ∧
      ∃ partialState, memory.StepOutcome state partialState true startDefinitions
  else memory.StepOutcome state next false startDefinitions

def Initial (memory : Memory lang profile) (state : MemoryRegisters language profile) : Prop :=
  state.frame = memory.entry ∧ state.callers = [] ∧
  (∃ graph, memory.graphAt state.frame = some graph ∧ graph.entry = state.block) ∧
  (∃ block, memory.blockAt state = some block ∧ block.params = []) ∧
  state.instruction = 0 ∧ state.virtualValues = [] ∧
  state.materialized = [] ∧ state.live = [] ∧ state.initialized = [] ∧ state.zeroValues = [] ∧
  state.bytes = Mem.Memory.empty ∧ state.effects = [] ∧ state.ownership = {} ∧
  state.addressIds = [] ∧ state.nextAddressId = 0 ∧ state.movedFields = [] ∧ state.resourceExhausted = false

end Memory

/-! ### `addWithOverflow` arithmetic pair lemmas -/

theorem checked_add_overflow_iff (t : IntTy) (x y : Int) :
    decide (checked t .add x y = .error .overflow) = true ↔ ¬ t.InRange (x + y) := by
  simp only [checked, inRangeOr]
  split
  · rename_i hIn
    constructor
    · intro h; cases (of_decide_eq_true h)
    · intro hNot; exact absurd hIn hNot
  · rename_i hNot
    exact ⟨fun _ => hNot, fun _ => rfl⟩

theorem checked_add_no_overflow_iff (t : IntTy) (x y : Int) :
    decide (checked t .add x y = .error .overflow) = false ↔ t.InRange (x + y) := by
  simp only [checked, inRangeOr]
  split
  · rename_i hIn
    exact ⟨fun _ => hIn, fun _ => decide_eq_false (fun h => by cases h)⟩
  · rename_i hNot
    exact ⟨fun h => absurd rfl (of_decide_eq_false h), fun hIn => absurd hIn hNot⟩

private theorem toBitsAtWidth_lt (width : Nat) (n : Int) :
    toBitsAtWidth width n < 2 ^ width := by
  unfold toBitsAtWidth
  have hPos : (0 : Int) < (2 : Int) ^ width := Int.pow_pos (by decide)
  have hModNonneg : 0 ≤ n % (2 : Int) ^ width := Int.emod_nonneg n (Int.ne_of_gt hPos)
  have hModLt : n % (2 : Int) ^ width < (2 : Int) ^ width := Int.emod_lt_of_pos n hPos
  have hCast : ((n % (2 : Int) ^ width).toNat : Int) = n % (2 : Int) ^ width :=
    Int.toNat_of_nonneg hModNonneg
  have hPow : (((2 ^ width : Nat) : Int)) = (2 : Int) ^ width := by
    exact Int.natCast_pow 2 width
  omega

private theorem wrap_inRange_local (t : IntTy) (n : Int) : t.InRange (wrap t n) := by
  have hLt : toBits t n < 2 ^ t.bits := toBitsAtWidth_lt t.bits n
  unfold wrap ofBits IntTy.InRange
  split
  · rename_i hCond
    obtain ⟨hSigned, hGe⟩ := hCond
    cases t with
    | i8 | i16 | i32 | i64 =>
      simp only [IntTy.min, IntTy.max, IntTy.signed, IntTy.bits, ↓reduceIte, Nat.reduceSub,
        Nat.reducePow, Int.reducePow] at hLt hGe ⊢
      exact ⟨by omega, by omega⟩
    | u8 | u16 | u32 | u64 => cases hSigned
  · rename_i hNot
    have hSignedLt (hs : t.signed = true) : toBits t n < 2 ^ (t.bits - 1) := by
      cases Nat.lt_or_ge (toBits t n) (2 ^ (t.bits - 1)) with
      | inl h => exact h
      | inr h => exact absurd ⟨hs, h⟩ hNot
    cases t with
    | i8 | i16 | i32 | i64 =>
      have hLtHalf := hSignedLt rfl
      simp only [IntTy.min, IntTy.max, IntTy.signed, IntTy.bits, ↓reduceIte, Nat.reduceSub,
        Nat.reducePow, Int.reducePow] at hLt hLtHalf ⊢
      exact ⟨by omega, by omega⟩
    | u8 | u16 | u32 | u64 =>
      simp only [IntTy.min, IntTy.max, IntTy.signed, IntTy.bits, Bool.false_eq_true, ↓reduceIte,
        Nat.reducePow, Int.reducePow] at hLt ⊢
      exact ⟨by omega, by omega⟩

private theorem wrap_of_inRange_local (t : IntTy) (n : Int) (h : t.InRange n) : wrap t n = n := by
  cases t <;>
    simp [IntTy.InRange, IntTy.min, IntTy.max, IntTy.signed, IntTy.bits] at h <;>
    simp [wrap, ofBits, toBits, toBitsAtWidth, IntTy.signed, IntTy.bits] <;>
    (try split) <;> omega

theorem wrapping_add_inRange (t : IntTy) (x y : Int) :
    t.InRange (wrapping t .add x y) :=
  wrap_inRange_local t (x + y)

theorem wrapping_add_eq_of_no_overflow (t : IntTy) (x y : Int)
    (h : decide (checked t .add x y = .error .overflow) = false) :
    wrapping t .add x y = x + y :=
  wrap_of_inRange_local t (x + y) ((checked_add_no_overflow_iff t x y).mp h)

theorem plain_add_eq_ok_of_no_overflow (t : IntTy) (x y : Int)
    (h : decide (checked t .add x y = .error .overflow) = false) :
    plain t .add x y = .ok (wrapping t .add x y) := by
  have hIn : t.InRange (x + y) := (checked_add_no_overflow_iff t x y).mp h
  rw [wrapping_add_eq_of_no_overflow t x y h]
  unfold plain checked inRangeOr
  simp [hIn]

theorem plain_add_eq_trap_of_overflow (t : IntTy) (x y : Int)
    (h : decide (checked t .add x y = .error .overflow) = true) :
    plain t .add x y = .trap .overflow := by
  have hErr : checked t .add x y = .error .overflow := of_decide_eq_true h
  unfold plain
  rw [hErr]
  rfl

/-- Combined arithmetic specification of the `(wrapping, overflow)` pair computed by
`addWithOverflow`: the wrapped sum is always in `t.InRange`, equals `x + y` and the plain
result when `overflow = false`, and coincides with `plain t .add x y = .trap .overflow`
when `overflow = true`. -/
theorem addWithOverflow_pair_spec (t : IntTy) (x y : Int) :
    let sum := wrapping t .add x y
    let ovf := decide (checked t .add x y = .error .overflow)
    t.InRange sum ∧
      (ovf = false → plain t .add x y = .ok sum ∧ sum = x + y) ∧
      (ovf = true → plain t .add x y = .trap .overflow) := by
  refine ⟨wrapping_add_inRange t x y,
    fun h => ⟨plain_add_eq_ok_of_no_overflow t x y h, wrapping_add_eq_of_no_overflow t x y h⟩,
    fun h => plain_add_eq_trap_of_overflow t x y h⟩

/-- Render the hosted trap diagnostic from the originating source location using the
single canonical format `Carriers.renderTrapLine`. -/
def trapDiagnostic (project : Project) (kind : TrapKind) (site : SiteId)
    (span : FileSpan) : ByteArray :=
  ((project.fileAt span.file).map fun file =>
    (renderTrapLine kind ⟨site, ⟨file.path.render.text, span.line, span.col⟩⟩).toUTF8)
    |>.getD ByteArray.empty

theorem trapDiagnostic_origin (project : Project) (kind : TrapKind) (origin : Origin) :
    trapDiagnostic project kind origin.operation origin.lexical =
      ((runtimeSite project origin).map fun site =>
        (renderTrapLine kind site).toUTF8).getD ByteArray.empty := by
  unfold trapDiagnostic runtimeSite
  cases project.fileAt origin.lexical.file <;> rfl

def coreTrapDiagnostic {language : CoreLanguage} (core : CoreInput language)
    (kind : TrapKind) (site : SiteId) : ByteArray :=
  match AList.lookup core.machineProgram.origins site with
  | some origin =>
    ((runtimeSite core.project {origin with operation := site}).map fun resolved =>
      (renderTrapLine kind resolved).toUTF8).getD ByteArray.empty
  | none => ByteArray.empty

theorem coreTrapDiagnostic_of_origin {language : CoreLanguage} {core : CoreInput language}
    {kind : TrapKind} {site : SiteId} {origin : Origin}
    {resolved : Concrete.Contracts.DiagnosticSite}
    (hOrigin : AList.lookup core.machineProgram.origins site = some origin)
    (hSite : runtimeSite core.project {origin with operation := site} = some resolved) :
    coreTrapDiagnostic core kind site = (renderTrapLine kind resolved).toUTF8 := by
  simp [coreTrapDiagnostic, hOrigin, hSite]

/-- A hosted observation comes from the terminator at the current PC. Return
operands use the same target-indexed reads as instructions. A callee return
instead steps back to its caller. -/
def Memory.terminalObservation {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (memory : Memory lang profile)
    (state : MemoryRegisters language profile) : Option Observation := do
  if state.resourceExhausted then return .resourceExhausted
  let block ← memory.blockAt state
  if let some op := block.body[state.instruction]? then
    let kind ← memory.instructionTrap state op.instruction
    let .trapped status kind _ ← language.hostedResult (.trapped kind op.origin.operation) | none
    return .trapped status kind op.origin.lexical
      (trapDiagnostic memory.project kind op.origin.operation op.origin.lexical)
  else if state.instruction != block.body.length then none else
  match block.ending with
  | .ret (some ⟨_, operand⟩) => do
    if !state.callers.isEmpty || state.frame != memory.entry then none else
    let (value, afterRead) ← memory.readValue state operand
    if !(afterRead.live.all (memory.canEnd afterRead)) then none else
    let .returned status ← language.hostedResult (.returned value) | none
    return .returned status ByteArray.empty
  | .trap kind origin => do
    let .trapped status kind _ ← language.hostedResult (.trapped kind origin.operation) | none
    return .trapped status kind origin.lexical (trapDiagnostic memory.project kind origin.operation origin.lexical)
  | _ => none

namespace MIR

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
  {profile : Profile}

private def logicalPlace {ty : language.operands.Ty} (place : Place _ ty) :
    MemoryPlace _ ty := ⟨place, .virtual⟩

private def logicalRead {ty : language.operands.Ty} :
    Read _ lang.literal ty → MemoryRead _ lang.literal ty
  | .literal literal => .literal literal
  | .copy place => .copy (logicalPlace place)
  | .move place => .move (logicalPlace place)

private def logicalOperand (operand : Sigma (Read language.operands.Ty lang.literal)) :
    Sigma (MemoryRead _ lang.literal) := ⟨operand.1, logicalRead operand.2⟩

private def logicalParam (param : Sigma (Place language.operands.Ty)) :
    Sigma (MemoryPlace language.operands.Ty) := ⟨param.1, logicalPlace param.2⟩

private def logicalArgs : {types : List language.operands.Ty} →
    Args (Read _ lang.literal) types → Args (MemoryRead _ lang.literal) types
  | _, .nil => .nil
  | _, .cons read rest => .cons (logicalRead read) (logicalArgs rest)

/-- Project a MIR instruction into the all-virtual logical Memory view. -/
def logicalInstruction : MIRInst lang → MemoryInst lang
  | .bind dst src => .bind (logicalPlace dst) (logicalRead src)
  | .assign dst src => .assign (logicalPlace dst) (logicalRead src)
  | .op dst op args checks addresses =>
    .op (logicalPlace dst) op (logicalArgs args) checks (addresses.map logicalParam)
  | .endLifetime place => .endLifetime place
  | .destructure src bindings => .destructure (logicalPlace src)
      (bindings.map fun (field, place) => (field, logicalParam place))
  | .call callee dst args checks => .call callee (dst.map logicalParam) (args.map logicalOperand) checks

private def logicalTerminator : Terminator (Sigma (Read _ lang.literal)) (Read _ lang.literal lang.bool) →
    MemoryTerm lang
  | .ret value => .ret (value.map logicalOperand)
  | .trap kind origin => .trap kind origin
  | .invalid => .invalid
  | .jump edge => .jump ⟨edge.target, edge.arguments.map logicalOperand⟩
  | .branch test yes no => .branch (logicalRead test)
      ⟨yes.target, yes.arguments.map logicalOperand⟩ ⟨no.target, no.arguments.map logicalOperand⟩

/-- The logical evaluator shares CFG and operand rules with Memory. All MIR
roots hold logical values, even when their physical representation needs bytes. -/
def logicalView (mir : MIR lang profile) : Memory lang profile where
  declarations := mir.declarations
  project := mir.project
  entry := mir.entry
  signatures := mir.signatures
  functions := mir.functions.map fun (locals, graph) =>
    let body : MemoryGraph lang := {
      entry := graph.entry
      blocks := graph.blocks.map fun block => {
        id := block.id
        params := block.params.map logicalParam
        body := block.body.map fun inst => ⟨inst.origin, logicalInstruction inst.instruction⟩
        ending := logicalTerminator block.ending
        boundaryOrigins := block.boundaryOrigins } }
    (locals, body)
  layouts := []
  mutableLocals := mir.mutableLocals
  storage := mir.functions.map fun (locals, _) =>
    locals.map fun _ => .virtual

/-- Logical evaluation classifies every declared root as virtual. -/
theorem logicalView_layoutsMatch (mir : MIR lang profile)
    (tables : (mir.logicalView (language := language)).TablesWF) :
    LayoutsMatch language.layout (mir.logicalView (language := language)) := by
  refine ⟨?_, fun _ _ _ _ h => nomatch h⟩
  intro fn locals graph member place ty localMem
  obtain ⟨⟨key, ls, g⟩, src, eq⟩ := List.mem_map.mp member
  cases eq
  let classes := locals.map fun _ => StorageClass.virtual
  have row : (key, classes) ∈ mir.logicalView.storage :=
    List.mem_map_of_mem (f := fun e => (e.1, List.map (fun l => (l.1, StorageClass.virtual)) e.2.1)) src
  refine ⟨classes, alist_lookup_of_mem_local tables.2.2.1 row, Or.inl ?_⟩
  apply alist_lookup_of_mem_local
  · exact tables.2.2.2.2.1 _ _ row
  · exact List.mem_map_of_mem (f := fun l => (l.1, StorageClass.virtual)) localMem

private def instructionAt (mir : MIR lang profile) (state : MemoryRegisters language profile) :
    Option (LocatedOp (MIRInst lang)) := do
  let (_, graph) ← AList.lookup mir.functions state.frame
  let block ← graph.blocks.find? (·.id == state.block)
  block.body[state.instruction]?

def Step (mir : MIR lang profile) (state next : MemoryRegisters language profile) : Prop :=
  let view := mir.logicalView
  match mir.instructionAt state with
  | some op => view.instructionTrap state (logicalInstruction op.instruction) = none ∧
    view.InstructionStep state next true (logicalInstruction op.instruction)
  | none => ∃ block, view.blockAt state = some block ∧ state.instruction = block.body.length ∧
    view.ControlStep state next block.ending

def terminalObservation (mir : MIR lang profile) (state : MemoryRegisters language profile) :
    Option Observation :=
  mir.logicalView.terminalObservation state

end MIR

end Concrete.Interfaces

namespace Concrete.Memory

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

/-- Inspect the operand inventory of typed MIR. An address of any projection
requires materializing its entire root. -/
def takesAddress {Ty : Type} (operands : List (Ty × OperandRead)) (root : PlaceId) : Bool :=
  operands.any fun (_, read) => match read with
    | .address place _ => place == root
    | _ => false

private theorem takesAddress_iff {Ty : Type} (operands : List (Ty × OperandRead)) (root : PlaceId) :
    takesAddress operands root = true ↔
      ∃ ty path, (ty, .address root path) ∈ operands := by
  rw [takesAddress, List.any_eq_true]
  constructor
  · rintro ⟨⟨ty, read⟩, member, found⟩
    cases read <;> simp_all
    case address place path => exact ⟨ty, path, member⟩
  · rintro ⟨ty, path, member⟩
    exact ⟨(ty, .address root path), member, by simp⟩

def escapes {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (mir : MIR lang profile) (fn : FnId) (root : PlaceId) : Bool :=
  mir.operations.any fun op => op.fn == fn && takesAddress op.operands root

theorem escapes_iff {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (mir : MIR lang profile) (fn : FnId) (root : PlaceId) :
    escapes (language := language) mir fn root = true ↔ mir.Escapes fn root := by
  simp [escapes, MIR.Escapes, List.any_eq_true, Bool.and_eq_true, takesAddress_iff]

/-- A virtual local is scalar and has no address uses in its function. -/
def storageClass {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (mir : MIR lang profile) (fn : FnId) (root : PlaceId)
    (ty : language.operands.Ty) : StorageClass :=
  if (language.scalarType ty).isSome && !escapes (language := language) mir fn root then .virtual
  else .materialized

theorem storageClass_virtual_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (mir : MIR lang profile) (fn : FnId) (root : PlaceId) (ty : language.operands.Ty) :
    storageClass (language := language) mir fn root ty = .virtual ↔
      (language.scalarType ty).isSome ∧ ¬ mir.Escapes fn root := by
  unfold storageClass
  cases hsc : (language.scalarType ty).isSome <;> cases hesc : escapes (language := language) mir fn root
  · exact ⟨fun h => StorageClass.noConfusion h, fun h => Bool.noConfusion h.1⟩
  · exact ⟨fun h => StorageClass.noConfusion h, fun h => Bool.noConfusion h.1⟩
  · exact ⟨fun _ => ⟨rfl, fun h => Bool.noConfusion (hesc.symm.trans ((escapes_iff mir fn root).mpr h))⟩,
      fun _ => rfl⟩
  · exact ⟨fun h => StorageClass.noConfusion h, fun h => (h.2 ((escapes_iff mir fn root).mp hesc)).elim⟩

section
variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

def classifyPlace (classify : PlaceId → StorageClass) {ty : language.operands.Ty}
    (place : MemoryPlace _ ty) : MemoryPlace _ ty :=
  {place with storage := classify place.logical.root}

def classifyRead (classify : PlaceId → StorageClass) {ty : language.operands.Ty} :
    MemoryRead _ lang.literal ty → MemoryRead _ lang.literal ty
  | .literal value => .literal value
  | .copy place => .copy (classifyPlace classify place)
  | .move place => .move (classifyPlace classify place)

def classifyArg (classify : PlaceId → StorageClass)
    (arg : Sigma (MemoryRead language.operands.Ty lang.literal)) :
    Sigma (MemoryRead _ lang.literal) :=
  ⟨arg.1, classifyRead classify arg.2⟩

def classifyParam (classify : PlaceId → StorageClass)
    (param : Sigma (MemoryPlace language.operands.Ty)) : Sigma (MemoryPlace language.operands.Ty) :=
  ⟨param.1, classifyPlace classify param.2⟩

def classifyArgs (classify : PlaceId → StorageClass) : {types : List language.operands.Ty} →
    Args (MemoryRead _ lang.literal) types → Args (MemoryRead _ lang.literal) types
  | _, .nil => .nil
  | _, .cons arg rest => .cons (classifyRead classify arg) (classifyArgs classify rest)

def classifyInst (classify : PlaceId → StorageClass) : MemoryInst lang → MemoryInst lang
  | .bind dst src => .bind (classifyPlace classify dst) (classifyRead classify src)
  | .assign dst src => .assign (classifyPlace classify dst) (classifyRead classify src)
  | .op dst op args checks addresses =>
    .op (classifyPlace classify dst) op (classifyArgs classify args) checks
      (addresses.map (classifyParam classify))
  | .addWithOverflow t dst flag lhs rhs =>
    .addWithOverflow t (classifyPlace classify dst) (classifyPlace classify flag)
      (classifyRead classify lhs) (classifyRead classify rhs)
  | .beginLifetime place => .beginLifetime place
  | .endLifetime place => .endLifetime place
  | .destructure src bindings =>
    .destructure (classifyPlace classify src)
      (bindings.map fun (field, dst) => (field, classifyParam classify dst))
  | .call callee dst args checks =>
    .call callee (dst.map (classifyParam classify)) (args.map (classifyArg classify)) checks

def classifyEdge (classify : PlaceId → StorageClass)
    (edge : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))) :
    CFGEdge (Sigma (MemoryRead _ lang.literal)) :=
  {edge with arguments := edge.arguments.map (classifyArg classify)}

def classifyTerm (classify : PlaceId → StorageClass) : MemoryTerm lang → MemoryTerm lang
  | .jump next => .jump (classifyEdge classify next)
  | .branch test yes no =>
    .branch (classifyRead classify test) (classifyEdge classify yes) (classifyEdge classify no)
  | .ret result => .ret (result.map (classifyArg classify))
  | .trap kind origin => .trap kind origin
  | .invalid => .invalid

def classifyGraph (classes : AList PlaceId StorageClass) (graph : MemoryGraph lang) :
    MemoryGraph lang :=
  let classify := fun root => (AList.lookup classes root).getD .materialized
  {graph with blocks := graph.blocks.map fun block =>
    {block with
      params := block.params.map (classifyParam classify)
      body := block.body.map fun op => {op with instruction := classifyInst classify op.instruction}
      ending := classifyTerm classify block.ending}}

def classifyLocals (mir : MIR lang profile) (fn : FnId)
    (locals : LocalTypes language.operands.Ty) : AList PlaceId StorageClass :=
  List.map (fun (root, ty) => (root, storageClass (language := language) mir fn root ty)) locals

end

end Concrete.Memory

namespace Concrete.Interfaces

open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Contracts (ProcessEvent Semantics EvidenceKind Graph Steps)

/-- The logical graph classified exactly as it is in Memory before lifetime placement.
This projection is total even for a MIR whose physical layout cannot be computed. -/
def MIR.promotionView {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (mir : MIR lang profile) : Memory lang profile :=
  let view := mir.logicalView (language := language)
  let classes := Concrete.Memory.classifyLocals (language := language) mir
  {view with
    functions := List.map (fun (fn, locals, graph) =>
      (fn, locals, Concrete.Memory.classifyGraph (classes fn locals) graph)) view.functions
    storage := List.map (fun (fn, locals, _) => (fn, classes fn locals)) view.functions}

theorem MIR.promotionView_virtualParamsWF_iff {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (mir : MIR lang profile) :
    (mir.promotionView (language := language)).VirtualParamsWF ↔
      ∀ fn ∈ mir.functions, ∀ b ∈ fn.2.2.blocks.toList,
        VirtualParamDestinations (b.params.map fun p => ⟨p.1, ⟨p.2,
          (AList.lookup (Concrete.Memory.classifyLocals (language := language) mir fn.1 fn.2.1)
            p.2.root).getD .materialized⟩⟩) := by
  simp only [Memory.VirtualParamsWF, MIR.promotionView, MIR.logicalView, AList.map,
    List.forall_mem_map, Concrete.Memory.classifyGraph, Array.toList_map, List.map_map, Function.comp_apply] <;> rfl

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

def Memory.entryState (memory : Memory lang profile) (arity : Nat := 0) :
    MemoryRegisters language profile :=
  let graph := memory.graphAt memory.entry
  let id := (graph.map CFG.entry).getD ⟨0⟩
  let block := graph.bind (·.blocks.find? (·.id == id))
  let pc := (block.map fun block =>
    if block.params.length = arity then 0 else block.body.length + 1).getD 0
  ⟨⟨memory.entry, id, pc, [], [], [], [], [], [], []⟩, Mem.Memory.empty, [], [], {}, 0, false⟩

def Memory.hostedResult (memory : Memory lang profile) (state : MemoryRegisters language profile) :
    Option Concrete.Contracts.Observation := do
  match ← memory.terminalObservation state with
  | .returned status bytes => return .returned status bytes
  | .trapped status kind _ bytes =>
    let block ← memory.blockAt state
    let origin ← match block.body[state.instruction]? with
      | some op => some op.origin
      | none => match block.ending with
        | .trap _ origin => some origin
        | _ => none
    let site ← runtimeSite memory.project origin
    return .trapped status kind site bytes
  | .startupRefused status bytes => return .startupRefused status bytes
  | .resourceExhausted => return .resourceExhausted

private def traceFor {A S E : Type}
    (effects : S → List E)
    (result : A → S → Option Concrete.Contracts.Observation)
    (a : A) (state : S) :
    List (ProcessEvent E) :=
  (effects state).map .effect ++
    ((result a state).map fun o => o.stderr.data.toList.map .stderr).getD []

/-- Interpret an invocation of the supplied graph from the selected activation. -/
private def hostedExecution {A S E : Type} (effects : S → List E)
    (step : A → S → S → Prop)
    (start : A → S)
    (observe : A → S → Option Concrete.Contracts.Observation) :
    Semantics A E where
  State := S
  initial a state := state = start a
  initialized _ := ⟨_, rfl⟩
  step a state next :=
    observe a state = none ∧ step a state next ∧
      Concrete.Contracts.TracePrefix (traceFor effects observe a state) (traceFor effects observe a next)
  result a state result := observe a state = some result
  terminal _ _ _ h _ tick := by
    have impossible := h.symm.trans tick.1
    contradiction
  safe a state :=
    (observe a state).isSome = true ∨
    ∃ next, observe a state = none ∧ step a state next ∧
      Concrete.Contracts.TracePrefix (traceFor effects observe a state) (traceFor effects observe a next)
  trace := traceFor effects observe
  permitted _ _ := True
  resultTrace := by
    intro input state result h
    unfold traceFor
    rw [h]
    simp only [Option.map_some, Option.getD_some]
    have stderrExact : ∀ effects : List E, ∀ bytes : List UInt8,
        Concrete.Contracts.stderrBytes (effects.map ProcessEvent.effect ++ bytes.map ProcessEvent.stderr) = bytes := by
      intro effects bytes
      induction effects with
      | nil => induction bytes with
        | nil => rfl
        | cons b rest ih => exact congrArg (b :: ·) ih
      | cons _ _ ih => exact ih
    exact stderrExact _ _
  traceGrows _ _ _ tick := tick.2.2

private def graphExecution {A : Type}
    (step : A → MemoryRegisters language profile → MemoryRegisters language profile → Prop)
    (start : A → MemoryRegisters language profile)
    (observe : A → MemoryRegisters language profile → Option Concrete.Contracts.Observation) :
    Semantics A language.operands.Event :=
  hostedExecution (fun state => state.effects) step start observe

private abbrev CoreState (language : CoreLanguage) :=
  (Σ env : AList ConcreteSpec.Var Own.Descriptor × Declarations, Exec.Config (language.instrumented env.1 env.2)) ×
    List language.operands.Event

/-- Render a Core result using the single runtime diagnostic site resolution on the executing input. -/
def CoreInput.observeHosted (core : CoreInput language) : HostedResult → Option Concrete.Contracts.Observation
  | .returned status => some <| .returned status ByteArray.empty
  | .trapped status kind site => do
    let origin ← AList.lookup core.machineProgram.origins site
    let resolved ← runtimeSite core.project {origin with operation := site}
    return .trapped status kind resolved (coreTrapDiagnostic core kind site)

theorem CoreInput.observeHosted_trapped_eq {core : CoreInput language}
    {status : UInt8} {kind : TrapKind} {site : SiteId} {origin : Origin}
    {resolved : Concrete.Contracts.DiagnosticSite}
    (hOrigin : AList.lookup core.machineProgram.origins site = some origin)
    (hSite : runtimeSite core.project {origin with operation := site} = some resolved) :
    CoreInput.observeHosted core (.trapped status kind site) =
      some (.trapped status kind resolved (renderTrapLine kind resolved).toUTF8) := by
  simp [CoreInput.observeHosted, hOrigin, hSite, coreTrapDiagnostic_of_origin hOrigin hSite]

private def coreHostedResult (core : CoreInput language) (state : CoreState language) :
    Option Concrete.Contracts.Observation := do
  let outcome ← state.1.2.final?
  CoreInput.observeHosted core (← language.hostedResult outcome)

private def coreStep (core : CoreInput language) (state next : CoreState language) : Prop :=
  ∃ p q label, state.1 = ⟨(core.machineProgram.ownership, core.machineProgram.declarations), p⟩ ∧
    next.1 = ⟨(core.machineProgram.ownership, core.machineProgram.declarations), q⟩ ∧ Exec.Step core.machineProgram.body p label q ∧
    next.2 = state.2 ++ label.events

def CoreInput.Execution : Semantics (CoreInput language) language.operands.Event :=
  { hostedExecution Prod.snd coreStep
      (fun core => (⟨(core.machineProgram.ownership, core.machineProgram.declarations), core.machineProgram.initial⟩, [])) coreHostedResult with
    permitted := fun core event =>
      ∃ state events, Exec.Steps core.machineProgram.body core.machineProgram.initial events state ∧
        (event ∈ ((coreHostedResult core (⟨(core.machineProgram.ownership, core.machineProgram.declarations), state⟩, events)).map
          fun result => result.stderr.data.toList.map ProcessEvent.stderr).getD [] ∨
        ∃ label next, Exec.Step core.machineProgram.body state label next ∧
          event ∈ label.events.map ProcessEvent.effect) }

private abbrev coreStateAt (core : CoreInput language) (q : Exec.Config core.machineProgram.machine) :
    CoreState language := (⟨(core.machineProgram.ownership, core.machineProgram.declarations), q⟩, [])

private theorem silent_progress {core : CoreInput language} {p q : Exec.Config core.machineProgram.machine}
    (tick : Exec.step core.machineProgram.body p = some (.next q)) :
    CoreInput.Execution.step core (coreStateAt core p) (coreStateAt core q) ∧
    ∀ r, CoreInput.Execution.step core (coreStateAt core p) r → r = coreStateAt core q := by
  have unfinished : p.final? = none := by
    unfold Exec.Config.final?
    split <;> first | rfl | contradiction | (simp [Exec.step, Exec.stepExit] at tick)
  have unseen : coreHostedResult core (coreStateAt core p) = none := by simp [coreHostedResult, unfinished, coreStateAt]
  constructor
  · exact ⟨unseen, ⟨p, q, .silent, rfl, rfl, .silent tick, rfl⟩,
      by simp [Concrete.Contracts.TracePrefix, traceFor, unseen, coreStateAt]⟩
  · rintro r ⟨_, ⟨before, after, label, start, stop, step, effects⟩, _⟩
    have eq : p = before := by simpa using start
    subst before
    cases step with
    | silent h =>
      rw [tick] at h
      cases Exec.Out.next.inj (Option.some.inj h)
      exact Prod.ext stop effects
    | prim h => rw [tick] at h; cases h

/-- A finite path of deterministic dispatcher steps to a hosted result supplies
progress at every reachable state and fixes the unique process observation. -/
theorem CoreInput.safe_of_silent_path {core : CoreInput language} {q : Exec.Config core.machineProgram.machine}
    (path : Steps (fun p q => Exec.step core.machineProgram.body p = some (.next q)) core.machineProgram.initial q)
    {f hosted result} (final : q.final? = some f) (host : language.hostedResult f = some hosted)
    (render : CoreInput.observeHosted core hosted = some result) :
    ProgramSafe CoreInput.Execution core ∧
    ∀ o, CoreInput.Execution.observes core o ↔ o = result := by
  let S := CoreInput.Execution (language := language)
  have last : S.result core (coreStateAt core q) result := by
    change coreHostedResult _ _ = _
    simp [coreHostedResult, coreStateAt, final, host, render]
  have lift {p r} (h : Steps (fun p r => Exec.step core.machineProgram.body p = some (.next r)) p r) :
      Steps (S.step core) (coreStateAt core p) (coreStateAt core r) := by
    induction h with
    | nil => exact .nil _
    | cons tick _ ih => exact .cons (silent_progress tick).1 ih
  have progress {p r} (h : Steps (fun p r => Exec.step core.machineProgram.body p = some (.next r)) p r)
      (done : S.result core (coreStateAt core r) result) {s}
      (reached : Steps (S.step core) (coreStateAt core p) s) :
      S.result core s result ∨ ∃ next, S.step core s next := by
    induction h generalizing s with
    | nil =>
      cases reached with
      | nil => exact .inl done
      | cons tick _ => exact (S.terminal _ _ _ done _ tick).elim
    | cons tick _ ih =>
      obtain ⟨go, unique⟩ := silent_progress tick
      cases reached with
      | nil => exact .inr ⟨_, go⟩
      | cons first rest => exact ih done ((unique _ first) ▸ rest)
  have allStates {s} (finite : S.finite core s) :
      S.result core s result ∨ ∃ next, S.step core s next := by
    obtain ⟨start, init, steps⟩ := finite
    change start = coreStateAt core core.machineProgram.initial at init
    rw [init] at steps
    exact progress path last steps
  constructor
  · rintro s ⟨finite, noStep, noResult⟩
    rcases allStates finite with observed | ⟨next, tick⟩
    · exact noResult _ observed
    · exact noStep _ tick
  · intro o
    constructor
    · rintro ⟨s, finite, observed⟩
      rcases allStates finite with same | ⟨next, tick⟩
      · exact Option.some.inj (observed.symm.trans same)
      · exact (S.terminal _ _ _ observed _ tick).elim
    · rintro rfl
      exact ⟨_, ⟨_, rfl, lift path⟩, last⟩

/-- Companion to `CoreInput.safe_of_silent_path`: a finite path of deterministic silent
dispatcher steps to a hosted result rules out every infinite execution from the Core entry. -/
theorem CoreInput.noDivergesOfSilentPath {core : CoreInput language}
    {q : Exec.Config core.machineProgram.machine}
    (path : Steps (fun p q => Exec.step core.machineProgram.body p = some (.next q))
      core.machineProgram.initial q)
    {f hosted result} (final : q.final? = some f) (host : language.hostedResult f = some hosted)
    (render : CoreInput.observeHosted core hosted = some result) :
    ¬ ∃ run, CoreInput.Execution.diverges core run := by
  let S := CoreInput.Execution (language := language)
  have last : S.result core (coreStateAt core q) result := by
    change coreHostedResult _ _ = _
    simp [coreHostedResult, coreStateAt, final, host, render]
  rintro ⟨run, init, steps⟩
  change run 0 = coreStateAt core core.machineProgram.initial at init
  have follow {p r}
      (h : Steps (fun a b => Exec.step core.machineProgram.body a = some (.next b)) p r) :
      ∀ k, run k = coreStateAt core p → ∃ n, run n = coreStateAt core r := by
    induction h with
    | nil => intro k hk; exact ⟨k, hk⟩
    | cons tick _ ih =>
      intro k hk
      obtain ⟨_, unique⟩ := silent_progress tick
      exact ih (k + 1) (unique _ (hk ▸ steps k))
  obtain ⟨n, hn⟩ := follow path 0 init
  exact S.terminal core (coreStateAt core q) result last (run (n + 1)) (hn ▸ steps n)

def MIR.Execution : Semantics (MIR lang profile) language.operands.Event :=
  graphExecution MIR.Step (fun mir => Memory.entryState mir.logicalView)
    (fun mir => Memory.hostedResult mir.logicalView)

def Memory.Execution : Semantics (Memory lang profile) language.operands.Event :=
  graphExecution (fun memory state next => memory.Step state next) (fun memory => Memory.entryState memory) Memory.hostedResult

/-- Ordinary hosted results carry the MIR matching obligation. A failed physical
reservation has its own typed observation in Execution. -/
def Memory.MatchingResult (memory : Memory lang profile) (q : MemoryRegisters language profile)
    (o : Concrete.Contracts.Observation) : Prop :=
  if q.resourceExhausted then False else Memory.Execution.result memory q o

theorem Memory.silent_step {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    (ready : memory.terminalObservation q = none) (tick : memory.Step q next)
    (effects : next.effects = q.effects) : Memory.Execution.step memory q next := by
  have absent : Memory.hostedResult memory q = none := by simp [Memory.hostedResult, ready]
  refine ⟨absent, tick, ?_⟩
  change Concrete.Contracts.TracePrefix (traceFor _ _ memory q) (traceFor _ _ memory next)
  unfold traceFor
  rw [absent]
  simp only [Option.map_none, Option.getD_none, List.append_nil]
  exact ⟨_, by rw [effects]⟩

theorem Memory.exhausted_result (memory : Memory lang profile) {q : MemoryRegisters language profile}
    (h : q.resourceExhausted = true) : Memory.Execution.result memory q .resourceExhausted := by
  change Memory.hostedResult memory q = _
  simp [Memory.hostedResult, Memory.terminalObservation, h]

private def bindsOwner {O : Exec.Operands} (owner : ConcreteSpec.Var) : Exec.Stmt O → Bool
  | .bind var .. => var == owner
  | .call dst .. | .prim dst .. => dst == some owner
  | .seq first second | .cond _ first second _ | .loop _ first _ second _ =>
    bindsOwner owner first || bindsOwner owner second
  | .block _ body => bindsOwner owner body
  | _ => false

private def sourceMutable (core : CoreInput language) (fn : FnId) (root : PlaceId) : Bool :=
  let owner : ConcreteSpec.Var := ⟨root.id⟩
  ((AList.lookup core.machineProgram.ownership owner).any (·.mutable)) &&
    (AList.lookup core.machineProgram.body.fns fn).any (fun function =>
      function.params.any (fun parameter => parameter.1 == owner) || bindsOwner owner function.body)

/-- Retained bindings keep their fresh Core identity as the MIR root number.
Every mutable root must be declared locally and backed by a mutable binding
in the corresponding Core function. Synthetic roots are immutable here. -/
def PreservesOwnerMutability (core : CoreInput language) (mir : MIR lang profile) : Prop :=
  (∀ fn locals graph, (fn, locals, graph) ∈ mir.functions →
    ∀ root ty, (root, ty) ∈ locals →
      ((AList.lookup mir.mutableLocals fn).getD []).contains root = sourceMutable core fn root) ∧
  ∀ fn roots root, (fn, roots) ∈ mir.mutableLocals → root ∈ roots →
    sourceMutable core fn root = true ∧
    ∃ locals graph ty, (fn, locals, graph) ∈ mir.functions ∧ (root, ty) ∈ locals

def LowersCore
    (input : Admitted language) (mir : MIR lang profile) : Prop :=
  mir.project = input.core.project ∧ mir.entry = input.core.machineProgram.entry ∧
  PreservesOrigins (List.map Prod.snd input.core.machineProgram.origins) mir.origins ∧
  ConsumesEvidence input.core input.discharges mir ∧
  (PreservesOwnerMutability input.core mir ∧ mir.declarations = input.core.machineProgram.declarations) ∧
  BehaviorRefinement CoreInput.Execution (MIR.Execution (language := language))
    CoreInput.Execution.result (MIR.Execution (language := language)).result input.core mir

def LowersUnchecked
    (input : CoreInput language) (mir : MIR lang profile) : Prop :=
  input.UncheckedWF ∧ LowersCore (language := language) ⟨input, []⟩ mir

def Memory.RepresentsActivation (memory : Memory lang profile)
    (logical physical : MemoryFrame language.operands.Val) (bytes : Mem.Memory)
    (ranges : AList Hybrid.Place (Option Hybrid.Range) := []) : Prop :=
  memory.Represents ⟨logical.frame, logical.live, logical.virtualValues, logical.movedFields⟩
    ⟨physical, bytes, [], [], {}, 0, false⟩ ranges

def MemoryFrame.backingRanges (frame : MemoryFrame language.operands.Val) :
    AList Hybrid.Place (Option Hybrid.Range) :=
  List.map (fun (place, provenance) => (provenance, AList.lookup frame.materialized place)) frame.addressIds

private def addressIdsMatch (memory : Memory lang profile)
    (source target : MemoryFrame language.operands.Val) : Prop :=
  source.addressIds = target.addressIds ∧
  ∀ place id, (place, id) ∈ source.addressIds →
    place ∈ source.live ∧
    (memory.zeroRoot target.frame place = true ∨ (AList.lookup target.materialized place).isSome)

def Memory.RepresentsCheckpoint (memory : Memory lang profile)
    (source target : MemoryRegisters language profile) : Prop :=
  let ranges := target.toMemoryFrame.backingRanges ++
    target.callers.flatMap (·.caller.backingRanges)
  memory.RepresentsActivation source.toMemoryFrame target.toMemoryFrame target.bytes ranges ∧
  source.callers.length = target.callers.length ∧
  (∀ pair ∈ source.callers.zip target.callers,
    memory.RepresentsActivation pair.1.caller pair.2.caller target.bytes ranges ∧
      addressIdsMatch memory pair.1.caller pair.2.caller) ∧
  addressIdsMatch memory source.toMemoryFrame target.toMemoryFrame ∧
  (List.map Prod.fst ranges).Nodup ∧ source.nextAddressId = target.nextAddressId ∧
  source.ownership = target.ownership

/-- Execute the two exact graphs and relate their reachable representations. -/
def LowersMemory (mir : MIR lang profile) (memory : Memory lang profile) : Prop :=
  memory.project = mir.project ∧ memory.entry = mir.entry ∧
  PreservesOrigins mir.origins memory.origins ∧ LayoutsMatch language.layout memory ∧
  (memory.signatures = mir.signatures ∧ memory.declarations = mir.declarations) ∧
  PromotionSound (language := language) mir memory ∧
  RetainsTypedRoots mir memory ∧ memory.LayoutsWF ∧
  memory.TablesWF ∧ mir.logicalView.TablesWF ∧
  let source := MIR.Execution (language := language)
  let target := Memory.Execution (language := language)
  BehaviorRefinement source target source.result (Memory.MatchingResult (language := language)) mir memory ∧
  (ProgramSafe source mir →
    ∃ sim : CheckpointSimulation source target source.result (Memory.MatchingResult (language := language)) mir memory,
      ∀ p q, source.finite mir p → target.finite memory q → sim.related p q →
        memory.RepresentsCheckpoint p q ∧ p.effects = q.effects)

theorem LowersMemory.retainsTypedRoots {mir : MIR lang profile} {memory : Memory lang profile}
    (lowered : LowersMemory (language := language) mir memory) :
    RetainsTypedRoots mir memory :=
  lowered.2.2.2.2.2.2.1

theorem LowersMemory.layoutsWF {mir : MIR lang profile} {memory : Memory lang profile}
    (lowered : LowersMemory (language := language) mir memory) :
    memory.LayoutsWF :=
  lowered.2.2.2.2.2.2.2.1

theorem MIR.logicalView_inventories_eq (mir : MIR lang profile) :
    List.map (fun e => (e.1, e.2.1)) (mir.logicalView (language := language)).functions =
      List.map (fun e => (e.1, e.2.1)) mir.functions := by
  simp only [MIR.logicalView, AList.map, List.map_map]
  rfl

/-- Bridge theorem for production `prepareGraph` / `lowerGraph`: any lowering whose
`(fn, locals)` inventory matches `mir.logicalView.functions` under `mir.logicalView.TablesWF`
satisfies bidirectional `RetainsTypedRoots mir memory`. -/
theorem RetainsTypedRoots.of_logicalView_inventories_eq
    {mir : MIR lang profile} {memory : Memory lang profile}
    (hInv : List.map (fun e => (e.1, e.2.1)) memory.functions =
      List.map (fun e => (e.1, e.2.1)) (mir.logicalView (language := language)).functions)
    (hSrc : (mir.logicalView (language := language)).TablesWF) :
    RetainsTypedRoots mir memory := by
  have hInvMir : List.map (fun e => (e.1, e.2.1)) memory.functions =
      List.map (fun e => (e.1, e.2.1)) mir.functions :=
    hInv.trans (MIR.logicalView_inventories_eq (language := language) mir)
  have hSrcFns : (List.map Prod.fst mir.functions).Nodup := by
    have hKeys : List.map Prod.fst (mir.logicalView (language := language)).functions =
        List.map Prod.fst mir.functions := by
      have h := congrArg (List.map Prod.fst) (MIR.logicalView_inventories_eq (language := language) mir)
      simpa only [List.map_map, Function.comp_def] using h
    exact hKeys ▸ hSrc.1
  have hSrcLocals : ∀ fn locals graph, (fn, locals, graph) ∈ mir.functions →
      (List.map Prod.fst locals).Nodup := by
    intro fn locals graph hMem
    have hPair : (fn, locals) ∈ List.map (fun e => (e.1, e.2.1)) (mir.logicalView (language := language)).functions := by
      rw [MIR.logicalView_inventories_eq (language := language) mir]
      exact List.mem_map.mpr ⟨(fn, locals, graph), hMem, rfl⟩
    obtain ⟨⟨logFn, logLocals, logicalGraph⟩, hLogMem, hEq⟩ := List.mem_map.mp hPair
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj hEq
    exact (hSrc.2.2.2.2.2.2 logFn logLocals logicalGraph hLogMem).1
  exact RetainsTypedRoots.of_inventories_eq hInvMir hSrcFns hSrcLocals

theorem RetainsTypedRoots.logicalView {mir : MIR lang profile}
    (hSrc : (mir.logicalView (language := language)).TablesWF) :
    RetainsTypedRoots mir (mir.logicalView (language := language)) :=
  RetainsTypedRoots.of_logicalView_inventories_eq rfl hSrc

/-- Any MIR that lowers validly to `Memory` is `Materializable` on `profile`: retaining
the exact function-keyed typed root inventory in both directions, matching layouts, and
enforcing `Layout.WellFormed` guarantees every non-scalar or escaping root admits a
well-formed target layout in `mir.declarations`. -/
theorem LowersMemory.materializable {mir : MIR lang profile} {memory : Memory lang profile}
    (lowered : LowersMemory (language := language) mir memory) :
    Materializable (language := language) mir := by
  intro fn srcLocals srcGraph hFn place ty hLocal hNeed
  obtain ⟨dstLocals, dstGraph, hDstFn, hRetained⟩ := lowered.retainsTypedRoots.forward hFn
  obtain ⟨classes, storage, hStorageFn, hStoragePlace, hVirtualIff⟩ :=
    lowered.2.2.2.2.2.1.1 fn srcLocals srcGraph hFn place ty hLocal
  have hMat : storage = .materialized := by
    cases storage with
    | materialized => rfl
    | virtual =>
      obtain ⟨hScalar, hNoEsc⟩ := hVirtualIff.mp rfl
      rcases hNeed with hNone | hEsc
      · cases hs : language.scalarType ty <;> simp [hs] at hScalar hNone
      · exact absurd hEsc hNoEsc
  obtain ⟨classes', hStorageFn', hCase⟩ :=
    lowered.2.2.2.1.1 fn dstLocals dstGraph hDstFn place ty ((hRetained place ty).mp hLocal)
  rw [hStorageFn] at hStorageFn'
  cases Option.some.inj hStorageFn'
  rcases hCase with hVirt | ⟨_, slots, d, hSlots, hDesc, hLayout⟩
  · rw [hStoragePlace, hMat] at hVirt
    cases hVirt
  · refine ⟨d, lowered.2.2.2.2.1.2 ▸ hLayout, ?_⟩
    exact lowered.layoutsWF (fn, slots) (alist_lookup_mem_local hSlots)
      (place, d) (alist_lookup_mem_local hDesc)

/-- Backward root accountability of `LowersMemory`: every function and typed local root
present in `memory` was declared with the exact same type in `mir`. -/
theorem LowersMemory.memoryRoot_declared {mir : MIR lang profile} {memory : Memory lang profile}
    (lowered : LowersMemory (language := language) mir memory)
    {fn dstLocals dstGraph} (hDstFn : (fn, dstLocals, dstGraph) ∈ memory.functions)
    {place ty} (hLocal : (place, ty) ∈ dstLocals) :
    ∃ srcLocals srcGraph, (fn, srcLocals, srcGraph) ∈ mir.functions ∧ (place, ty) ∈ srcLocals := by
  obtain ⟨srcLocals, srcGraph, hSrcFn, hEquiv⟩ := lowered.retainsTypedRoots.backward hDstFn
  exact ⟨srcLocals, srcGraph, hSrcFn, (hEquiv place ty).mp hLocal⟩

def LegacyBIR.TrapsMatch {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (ssa : LegacySSA lang profile) (bir : LegacyBIR lang profile) : Prop :=
  ∀ fn ∈ ssa.functions, ∀ block ∈ fn.2.2.blocks.toList, ∀ kind origin,
    block.ending = .trap kind origin →
    ∃ after ∈ bir.functions, after.1 = fn.1 ∧
      ∃ next ∈ after.2.2.blocks.toList, next.id = block.id ∧
        ∃ slot, next.ending = .trap slot ∧
          ∃ entry, bir.sites[slot.index]? = some entry ∧ entry.kind = kind ∧ entry.origin = origin

def LCBInput.RuntimeMatches (output : LCBInput profile) (project : Project) : Prop :=
  ∃ diagnostics,
    output.sites.toList.mapM (fun entry => entry.diagnosticLine project) = some diagnostics ∧
    output.runtimeInput = (Backend.Runtime.qbeDiagnostics diagnostics).toUTF8

private def LCBInput.runtimeResult (project : Project) (output : LCBInput profile) :
    LeanCompilerBackend.Verified.Source.Value → Option Concrete.Contracts.Observation
  | .word word => do
    if word.toNat < 256 then
      return .returned (UInt8.ofNat word.toNat) ByteArray.empty
    else
      let entry ← output.sites[word.toNat - 256]?
      let site ← runtimeSite project entry.origin
      return .trapped 134 entry.kind site (renderTrapLine entry.kind site).toUTF8
  | _ => none

def LCBInput.Execution (E : Type) (project : Project) : Semantics (LCBInput profile) E :=
  Backend.lcbSemanticsFor LCBInput.body (LCBInput.runtimeResult project)

def Memory.TablesFormed (memory : Memory lang profile) : Prop :=
  Interfaces.TablesFormed language memory.declarations profile.memoryTarget memory.signatures
    (List.map Prod.fst memory.functions) (List.map Prod.fst memory.layouts)

/-- Check an operation at its indexed operand and result types. Storage tags do
not change the logical addresses supplied to register formation. -/
def MemoryInst.opSignatureOk (decls : Declarations) (target : Target) : MemoryInst lang → Bool
  | @MemoryInst.op _ _ code tys ty _ _ _ _ addresses =>
    opcodeSignatureOk language decls target code tys ty (addresses.map fun p => ⟨p.1, p.2.logical⟩)
  | _ => true

/-- Opcode signatures hold throughout the stored CFG, including unreachable blocks. -/
def Memory.OpSignaturesWF (memory : Memory lang profile) : Prop :=
  ∀ fn ∈ memory.functions, ∀ block ∈ fn.2.2.blocks.toList, ∀ op ∈ block.body,
    op.instruction.opSignatureOk (language := language) memory.declarations profile.memoryTarget = true

/-- The shared instruction check entails the opcode-only obligation for every stored operation. -/
theorem Memory.InstructionsFormed.opSignaturesWF {memory : Memory lang profile}
    (formed : memory.InstructionsFormed language) : memory.OpSignaturesWF (language := language) := by
  intro fn hf block hb op ho
  have localOk := (formed fn hf block hb).2.1 op ho
  cases eqn : op.instruction with
  | op =>
    rw [eqn] at localOk
    exact (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp localOk).2).1
  | _ => rfl

namespace BIR

def register (base : Nat) {ty : language.operands.Ty}
    (value : SSAValue _ ty) : MemoryPlace _ ty :=
  ⟨⟨⟨base + value.id⟩, []⟩, .virtual⟩

def registerRead (base : Nat) {ty : language.operands.Ty} :
    SSARead _ lang.literal ty → MemoryRead _ lang.literal ty
  | .literal literal => .literal literal
  | .value value =>
    if language.operands.isCopy ty then .copy (register base value) else .move (register base value)

def operand (base : Nat) (arg : Sigma (SSARead _ lang.literal)) :
    Sigma (MemoryRead language.operands.Ty lang.literal) :=
  ⟨arg.1, registerRead base arg.2⟩

end BIR

/-- Decoded synthetic operations in the register view.
`transfer` targets only materialized `Place`s by type. -/
inductive DecodedSynthetic {Ty : Type} (lang : LoweringLanguage Ty) where
  | transfer (dests : List (Sigma (Place Ty)))
      (args : List (Sigma (MemoryRead Ty lang.literal)))
  | load (mode : ReadMode) {ty : Ty} (dst : MemoryPlace Ty ty) (src : MemoryPlace Ty ty)

abbrev MemoryViewOp {Ty : Type} (lang : LoweringLanguage Ty) :=
  RegOp (MemoryInst lang) (DecodedSynthetic lang)

/-- Local wrapper pairing the decoded `Memory` metadata (locals, storage, layouts,
mutableLocals, signatures, declarations — reusing the exact sealed `Memory` operations)
with `MemoryViewOp` block bodies. -/
structure RegView {Ty : Type} (lang : LoweringLanguage Ty) (profile : Profile) where
  metaView : Memory lang profile
  bodies : AList FnId (AList BlockId (List (MemoryViewOp lang)))

/-! ## Decoding lowered ops -/

/-- Decode lowered argument reads into register-view reads at `base`. -/
def decodeArgs (base : Nat) :
    {types : List language.operands.Ty} →
    Args (SSARead language.operands.Ty lang.literal) types →
    Args (MemoryRead language.operands.Ty lang.literal) types
  | _, .nil => .nil
  | _, .cons r rest => .cons (BIR.registerRead base r) (decodeArgs base rest)


def decodeDest (base : Nat) {ty : language.operands.Ty} :
    SSADest language.operands.Ty ty → MemoryPlace language.operands.Ty ty
  | .reg v => BIR.register base v
  | .place p => ⟨p, .materialized⟩

def decodeInst (base : Nat) : SSAInst lang → MemoryInst lang
  | .op dst f args checks addrs =>
    .op (decodeDest base dst) f (decodeArgs base args) checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)
  | .addWithOverflow t dst flag lhs rhs =>
    .addWithOverflow t (decodeDest base dst) (decodeDest base flag)
      (BIR.registerRead base lhs) (BIR.registerRead base rhs)
  | .destructure src bindings =>
    .destructure (match src with
      | .register v => BIR.register base v
      | .materialized p => ⟨p, .materialized⟩)
      (bindings.map fun b => (b.1, ⟨b.2.1, decodeDest base b.2.2⟩))
  | .assign dst src => .assign ⟨dst, .materialized⟩ (BIR.registerRead base src)
  | .beginLifetime p => .beginLifetime p
  | .endLifetime p => .endLifetime p
  | .call callee dst args checks =>
    .call callee (dst.map fun d => ⟨d.1, decodeDest base d.2⟩) (args.map (BIR.operand base)) checks

/-- Decode one lowered op into the register view at `base`. -/
def decodeRegOp (base : Nat) : SSAOp lang → MemoryViewOp lang
  | .located o i => .located o (decodeInst base i)
  | .synthetic site (.transfer dests args) =>
    .synthetic site (.transfer dests (args.map (BIR.operand base)))
  | .synthetic site (.load mode dst src) =>
    .synthetic site (.load mode (BIR.register base dst) ⟨src, .materialized⟩)

/-- The lowered body of block `b` of function `fn`. -/
def RegView.bodyAt (rv : RegView lang profile) (fn : FnId) (b : BlockId) :
    Option (List (MemoryViewOp lang)) :=
  (AList.lookup rv.bodies fn).bind fun bs => AList.lookup bs b

/-- The declaration of a register at `base`: its root in the register namespace and its type. -/
def regDecl (base : Nat) (d : Sigma (SSAValue language.operands.Ty)) : PlaceId × language.operands.Ty :=
  ((BIR.register base d.2).logical.root, d.1)

/-- The register declarations of a function at `base`. -/
def registerDecls (base : Nat) {T : Type} (g : CFG (Sigma (SSAValue language.operands.Ty)) (SSAOp lang) T) : LocalTypes language.operands.Ty :=
  (graphDefs g).map (regDecl base)

/-- One declaration per defined register (the length tie between the view's declarations and
formation's definition list). -/
theorem registerDecls_length (base : Nat) {T : Type} (g : CFG (Sigma (SSAValue language.operands.Ty)) (SSAOp lang) T) :
    (registerDecls base g).length = (graphDefs g).length := List.length_map _

/-! ## The register base -/

/-- The largest element of a list of naturals (`0` when empty). -/
def maxOf (l : List Nat) : Nat := l.foldr max 0

theorem le_maxOf {l : List Nat} {x : Nat} (h : x ∈ l) : x ≤ maxOf l := by
  induction l with
  | nil => cases h
  | cons a rest ih =>
    rcases List.mem_cons.mp h with rfl | hr
    · exact Nat.le_max_left _ _
    · exact Nat.le_trans (ih hr) (Nat.le_max_right _ _)

/-- The root a located `beginLifetime`/`endLifetime` names. -/
def opLifetimeRoots : SSAOp lang → List PlaceId
  | .located _ (.beginLifetime r) => [r]
  | .located _ (.endLifetime r) => [r]
  | _ => []

/-- **The register base of a function**: above every declared local and every root a located
lifetime op names (even an undeclared one), so registers and byte-backed roots occupy disjoint
namespaces. -/
def graphBase (locals : LocalTypes language.operands.Ty) {T : Type} (g : CFG (Sigma (SSAValue language.operands.Ty)) (SSAOp lang) T) : Nat :=
  maxOf (List.map (fun e => e.1.id + 1) locals ++
    (g.blocks.toList.flatMap fun b => b.body.flatMap opLifetimeRoots).map (·.id + 1))

theorem local_lt_graphBase {T : Type} {locals : LocalTypes language.operands.Ty} {g : CFG (Sigma (SSAValue language.operands.Ty)) (SSAOp lang) T}
    {e : PlaceId × language.operands.Ty} (h : e ∈ locals) : e.1.id < graphBase locals g :=
  le_maxOf (List.mem_append_left _ (List.mem_map_of_mem h))

/-! ## The construction -/

/-- Lower an edge: arguments read registers at `base`. -/
def lowerEdge (base : Nat) (e : CFGEdge (Sigma (SSARead language.operands.Ty lang.literal))) :
    CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal)) :=
  ⟨e.target, e.arguments.map (BIR.operand (lang := lang) base)⟩

/-- Lower a terminator: every SSA read reads its register at `base`. -/
def lowerSSATerm (base : Nat) : Terminator (Sigma (SSARead language.operands.Ty lang.literal)) (SSARead language.operands.Ty lang.literal lang.bool) → MemoryTerm lang
  | .jump e => .jump (lowerEdge base e)
  | .branch test yes no =>
    .branch (BIR.registerRead (lang := lang) base test) (lowerEdge base yes) (lowerEdge base no)
  | .ret value => .ret (value.map (BIR.operand (lang := lang) base))
  | .trap kind origin => .trap kind origin
  | .invalid => .invalid

/-- Only the decoded bodies carry instructions. Metadata blocks carry parameters,
terminators and boundary origins. -/
def registerView {T : Type}
    (project : Project) (entry : FnId)
    (signatures : AList FnId (FunctionSignature language.operands.Ty))
    (functions : AList FnId (LocalTypes language.operands.Ty ×
      CFG (Sigma (SSAValue language.operands.Ty)) (SSAOp lang) T))
    (layouts : AList FnId (AList PlaceId Layout))
    (mutableLocals : AList FnId (List PlaceId)) (declarations : Declarations)
    (lowerTerm : Nat → T → MemoryTerm lang) : RegView lang profile :=
  let entries := List.map (fun (fn, locals, graph) =>
    let base := graphBase locals graph
    (fn, locals, graph, base, registerDecls base graph)) functions
  { metaView :=
      { project, entry, signatures, layouts, declarations
        functions := List.map (fun (fn, locals, graph, base, registers) =>
          (fn, locals ++ registers, ⟨graph.entry, graph.blocks.map fun b =>
            ⟨b.id, b.params.map (fun p => ⟨p.1, BIR.register base p.2⟩), [],
              lowerTerm base b.ending, b.boundaryOrigins⟩⟩)) entries
        storage := List.map (fun (fn, locals, _, _, registers) =>
          (fn, List.map (fun l => (l.1, StorageClass.materialized)) locals ++ List.map (fun r => (r.1, StorageClass.virtual)) registers)) entries
        mutableLocals := entries.foldl (fun table (fn, _, _, _, registers) =>
          if registers.isEmpty then table
          else (fn, List.map Prod.fst registers ++ (AList.lookup table fn).getD []) ::
            AList.erase table fn) mutableLocals }
    bodies := List.map (fun (fn, _, graph, base, _) =>
      (fn, graph.blocks.toList.map fun b => (b.id, b.body.map (decodeRegOp base)))) entries }

def SSA.regView (ssa : SSA lang profile) : RegView lang profile :=
  registerView ssa.project ssa.entry ssa.signatures ssa.functions ssa.layouts
    ssa.mutableLocals ssa.declarations lowerSSATerm

def BIR.regView (bir : BIR lang profile) : RegView lang profile :=
  registerView bir.project bir.entry bir.signatures bir.functions bir.layouts
    bir.mutableLocals bir.declarations fun base term =>
      match term with
      | .jump e => .jump (lowerEdge base e)
      | .branch test yes no => .branch (BIR.registerRead base test) (lowerEdge base yes) (lowerEdge base no)
      | .ret value => .ret (value.map (BIR.operand base))
      | .trap slot =>
        match bir.sites[slot.index]? with
        | some site => .trap site.kind site.origin
        | none => .invalid

/-- Dedicated step rule for `MemoryViewOp`: `.located` delegates directly to
`Memory.InstructionStepWith` with `startDefinitions = true`, while `.synthetic` steps
materialized-only `.transfer` and explicit-mode `.load` directly via `readOperands`/`readValue`
+ `ParamOutcome`. -/
def RegView.opStep (rv : RegView lang profile)
    (state next : MemoryRegisters language profile)
    (op : MemoryViewOp lang) (exhausting : Bool := false) : Prop :=
  match op with
  | .located _ inst =>
    rv.metaView.InstructionStepWith state next false true inst exhausting
  | .synthetic _ (.transfer dests args) =>
    let mDests : List (Sigma (MemoryPlace language.operands.Ty)) :=
      dests.map fun d => ⟨d.1, ⟨d.2, .materialized⟩⟩
    ∃ values afterRead stored,
      rv.metaView.readOperands args state = some (values, afterRead) ∧
      args.map Sigma.fst = dests.map Sigma.fst ∧
      rv.metaView.ParamOutcome mDests values afterRead stored exhausting ∧
      next = stored.advance
  | .synthetic _ (.load mode dst src) =>
    ∃ value afterRead stored,
      rv.metaView.readValue state (mode.toMemoryRead src) = some (value, afterRead) ∧
      rv.metaView.ParamOutcome [⟨_, dst⟩] [value] afterRead stored exhausting ∧
      next = stored.advance

/-- Only located operations can trap, at their source origin. -/
def RegView.opTrap (rv : RegView lang profile)
    (state : MemoryRegisters language profile) : MemoryViewOp lang → Option (TrapKind × Origin)
  | .located origin inst => (rv.metaView.instructionTrap state inst).map (·, origin)
  | .synthetic _ _ => none

/-- Instruction fetch from `bodies`, terminators from the metadata's block. -/
def RegView.StepOutcome (rv : RegView lang profile)
    (s n : MemoryRegisters language profile) (exhausting : Bool) : Prop :=
  ∃ body blk, rv.bodyAt s.frame s.block = some body ∧ rv.metaView.blockAt s = some blk ∧
    match body[s.instruction]? with
    | some op => rv.opStep s n op exhausting
    | none => s.instruction = body.length ∧ rv.metaView.ControlStep s n blk.ending exhausting

/-- **The program-level register-view step**, with `Memory.Step`'s exhaustion rule. -/
def RegView.Step (rv : RegView lang profile) (s n : MemoryRegisters language profile) : Prop :=
  if s.resourceExhausted then False else if n.resourceExhausted then
    n = {s with resourceExhausted := true} ∧ ∃ p, rv.StepOutcome s p true
  else rv.StepOutcome s n false

/-! ## The initial state, read against `bodies`

The metadata's blocks carry no body (`SSA.regView`): instructions are fetched only from
`bodies`. So the register view's initial states and its hosted entry state are read against the
lowered body, never against a metadata body length. -/

/-- **The register view's initial states**: the metadata's `Memory.Initial` facts (entry function
and entry block, no entry parameters, PC 0, an empty state) and the entry block's lowered body is
present in `bodies`, so the first fetch reads it. -/
def RegView.Initial (rv : RegView lang profile) (q : MemoryRegisters language profile) : Prop :=
  rv.metaView.Initial q ∧ ∃ body, rv.bodyAt q.frame q.block = some body

/-- **The register view's hosted entry state**: `Memory.entryState` shape, with the PC of a
parameterized entry block read from `bodies`: PC 0 when the entry block has no parameters,
otherwise one past the end of its lowered body, a stuck state
(`RegView.entryState_initial_or_stuck`). -/
def RegView.entryState (rv : RegView lang profile) : MemoryRegisters language profile :=
  let graph := rv.metaView.graphAt rv.metaView.entry
  let id := (graph.map CFG.entry).getD ⟨0⟩
  let block := graph.bind (·.blocks.find? (·.id == id))
  let pc := (block.map fun block =>
    if block.params.length = 0 then 0
    else ((rv.bodyAt rv.metaView.entry id).map List.length).getD 0 + 1).getD 0
  ⟨⟨rv.metaView.entry, id, pc, [], [], [], [], [], [], []⟩, Mem.Memory.empty, [], [], {}, 0, false⟩

/-- **The register view's terminal observation**: `Memory.terminalObservation` with instructions
fetched from `bodies` (as `RegView.StepOutcome` fetches them) and terminators, reads, ends and
diagnostics from `metaView`. A synthetic op at the PC observes nothing: it never traps
 and is never a terminator. -/
def RegView.terminalObservation (rv : RegView lang profile)
    (state : MemoryRegisters language profile) : Option Observation := do
  if state.resourceExhausted then return .resourceExhausted
  let body ← rv.bodyAt state.frame state.block
  let block ← rv.metaView.blockAt state
  match body[state.instruction]? with
  | some op =>
    let (kind, origin) ← rv.opTrap state op
    let .trapped status kind _ ← language.hostedResult (.trapped kind origin.operation) | none
    return .trapped status kind origin.lexical
      (trapDiagnostic rv.metaView.project kind origin.operation origin.lexical)
  | none =>
    if state.instruction != body.length then none else
    match block.ending with
    | .ret (some ⟨_, operand⟩) => do
      if !state.callers.isEmpty || state.frame != rv.metaView.entry then none else
      let (value, afterRead) ← rv.metaView.readValue state operand
      if !(afterRead.live.all (rv.metaView.canEnd afterRead)) then none else
      let .returned status ← language.hostedResult (.returned value) | none
      return .returned status ByteArray.empty
    | .trap kind origin => do
      let .trapped status kind _ ← language.hostedResult (.trapped kind origin.operation) | none
      return .trapped status kind origin.lexical
        (trapDiagnostic rv.metaView.project kind origin.operation origin.lexical)
    | .ret none | .jump _ | .branch .. | .invalid => none

/-- **The trap origin of the register view**, read from the lowered body at
the register view's PC: a located op carries its source origin, so the lowered call (at a PC
shifted by its synthetic loads) reads the source call's origin. A synthetic op has none (it never
traps). -/
def RegView.trapOrigin (rv : RegView lang profile) (state : MemoryRegisters language profile) :
    Option Origin := do
  let body ← rv.bodyAt state.frame state.block
  let block ← rv.metaView.blockAt state
  match body[state.instruction]? with
  | some (.located origin _) => some origin
  | some (.synthetic _ _) => none
  | none => match block.ending with
    | .trap _ origin => some origin
    | _ => none

/-- The hosted result of a terminal observation, with the trap origin read only for a trap. -/
def hostedOf (project : SourcePathSpan.Project) (obs : Option Observation) (origin : Option Origin) :
    Option Concrete.Contracts.Observation := do
  match ← obs with
  | .returned status bytes => return .returned status bytes
  | .trapped status kind _ bytes =>
    let origin ← origin
    let site ← runtimeSite project origin
    return .trapped status kind site bytes
  | .startupRefused status bytes => return .startupRefused status bytes
  | .resourceExhausted => return .resourceExhausted

/-- **The register view's hosted result**: `hostedOf` its terminal observation and its trap
origin, read from the lowered body at its own PC. -/
def RegView.hostedResult (rv : RegView lang profile) (q : MemoryRegisters language profile) :
    Option Concrete.Contracts.Observation :=
  hostedOf rv.metaView.project (rv.terminalObservation q) (rv.trapOrigin q)

def registerExecution : Semantics (RegView lang profile) language.operands.Event :=
  hostedExecution (·.effects) (·.Step) (·.entryState) (·.hostedResult)

def SSA.Execution : Semantics (SSA lang profile) language.operands.Event :=
  registerExecution.onInput SSA.regView

def BIR.Execution : Semantics (BIR lang profile) language.operands.Event :=
  registerExecution.onInput BIR.regView

private theorem Memory.readValue_effects {memory : Memory lang profile} {q read : MemoryRegisters language profile}
    {ty} {op : MemoryRead _ lang.literal ty} {v} (args : memory.readValue q op = some (v, read)) :
    read.effects = q.effects := by
  cases op with
  | literal =>
    simp only [readValue] at args
    obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp args
    cases eq
    rfl
  | copy p =>
    obtain rfl := ((memory.copyRead_iff q p v read).mp args).2.2.2
    rfl
  | move p =>
    simp only [readValue] at args
    generalize memory.ownerView q p.logical.root ty .owned = view at args
    obtain ⟨owners, id⟩ := view
    obtain ⟨_, _, body⟩ := Option.bind_eq_some_iff.mp args
    obtain ⟨_, _, body⟩ := Option.bind_eq_some_iff.mp body
    split at body <;> cases body <;> rfl

private theorem Memory.writeValue_effects {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {ty : language.operands.Ty} {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {c : Nat} (h : memory.writeValue s p v c = some n) :
    n.effects = s.effects := by
  unfold Concrete.Interfaces.Memory.writeValue at h
  dsimp only at h
  split at h
  · cases h
  cases hA : memory.authorizeWrite s p c with
  | none => rw [hA] at h; cases h
  | some owners =>
    rw [hA] at h
    simp only [bind, Option.bind] at h
    split at h
    · split at h
      · cases h
      · cases h; rfl
    · split at h
      · split at h
        · cases h
        · cases h; rfl
      · split at h
        · cases h
        · cases hb : byteRuns profile.memoryTarget ty v with
          | none => simp only [hb] at h; cases h
          | some runs =>
            simp only [hb] at h
            split at h
            · cases h
            · cases h; rfl

private theorem readOperands_effects {memory : Memory lang profile}
    {ops vs} {s s1 : MemoryRegisters language profile}
    (h : memory.readOperands ops s = some (vs, s1)) : s1.effects = s.effects := by
  induction ops generalizing s vs with
  | nil => cases h; rfl
  | cons op rest ih =>
    obtain ⟨⟨_, after⟩, head, tail⟩ := Option.bind_eq_some_iff.mp h
    obtain ⟨⟨_, final⟩, more, eq⟩ := Option.bind_eq_some_iff.mp tail
    cases eq
    exact (ih more).trans (Memory.readValue_effects head)

private theorem Memory.Ends.effects {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {place} (h : memory.Ends q place next) : next.effects = q.effects := by
  rcases h.2 with ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;> rfl

private theorem Memory.EndLocals.effects {memory : Memory lang profile} {places}
    {q next : MemoryRegisters language profile} (h : memory.EndLocals places q next) :
    next.effects = q.effects := by
  induction h with
  | nil => rfl
  | cons step _ ih => exact ih.trans (Memory.Ends.effects step)

private theorem Memory.Begins.effects {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {place : PlaceId} {ceiling : Nat} (h : memory.Begins s place n ceiling) : n.effects = s.effects := by
  obtain ⟨-, hCase⟩ := h
  rcases hCase with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;> rfl

private theorem Memory.WriteParams.effects {memory : Memory lang profile} {ceiling : Nat} :
    ∀ {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
      {s n : MemoryRegisters language profile} {ex : Bool},
      memory.WriteParams ps vs s n ex ceiling → n.effects = s.effects := by
  intro ps vs s n ex h
  induction h with
  | nil => rfl
  | @cons _ _ _ _ _ st started stored _ _ _ hBeg hW _ ih =>
    have h1 : started.effects = st.effects := by
      split at hBeg
      · subst hBeg; rfl
      · exact Memory.Begins.effects hBeg
    exact ih.trans ((Memory.writeValue_effects hW.2.2.1).trans h1)
  | exhausted => rfl

private theorem Memory.ParamOutcome.effects {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s n : MemoryRegisters language profile} {ex : Bool} (h : memory.ParamOutcome ps vs s n ex) :
    n.effects = s.effects := by
  unfold Memory.ParamOutcome at h
  split at h
  · exact Memory.WriteParams.effects h.1
  · exact Memory.WriteParams.effects h

private theorem Memory.Transfer.effects {memory : Memory lang profile}
    {e : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool} (h : memory.Transfer e s n ex) :
    n.effects = s.effects := by
  obtain ⟨vs, a, b, hr, -, -, hp⟩ := h
  exact (Memory.ParamOutcome.effects hp).trans (readOperands_effects (s1 := a) hr :)

/-- Reading arguments keeps the effects. -/
theorem readArgs_effects {memory : Memory lang profile}
    {types : List language.operands.Ty} {args : Args (MemoryRead language.operands.Ty lang.literal) types}
    {s s' : MemoryRegisters language profile} {vs : List language.operands.Val}
    (hR : memory.readArgs args s = some (vs, s')) : s'.effects = s.effects := by
  induction args generalizing s vs with
  | nil => cases hR; rfl
  | cons rd rest ih =>
    obtain ⟨⟨_, mid⟩, h1, h2⟩ := Option.bind_eq_some_iff.mp hR
    obtain ⟨⟨_, fin⟩, h3, eq⟩ := Option.bind_eq_some_iff.mp h2
    cases eq
    exact (ih h3).trans (Memory.readValue_effects h1)

/-- Preparing addresses keeps the effects. -/
theorem prepareAddresses_effects (s : MemoryRegisters language profile)
    (addrs : List (Sigma (MemoryPlace language.operands.Ty))) :
    (Memory.prepareAddresses s addrs).effects = s.effects := by
  unfold Memory.prepareAddresses
  induction addrs generalizing s with
  | nil => rfl
  | cons a rest ih =>
    simp only [List.foldl_cons]
    refine (ih _).trans ?_
    split <;> rfl

/-- A destination write (a parameter outcome under `startDefinitions`, a plain write otherwise)
keeps the effects. -/
theorem dst_effects {memory : Memory lang profile} {sd : Bool}
    {ty : language.operands.Ty} {dst : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {s s' : MemoryRegisters language profile}
    (hW : if (false || sd) = true then memory.ParamOutcome [⟨ty, dst⟩] [v] s s' false
      else if false = true then False else memory.Writes s dst v s') : s'.effects = s.effects := by
  cases sd with
  | true => simp only [Bool.false_or, ↓reduceIte] at hW; exact Memory.ParamOutcome.effects hW
  | false =>
    simp only [Bool.false_or, Bool.false_eq_true, ↓reduceIte] at hW
    exact Memory.writeValue_effects hW.2.2.1

theorem call_effects {memory : Memory lang profile} {callee : FnId}
    {dst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {args : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (hC : memory.Call callee dst args s n ex) : n.effects = s.effects := by
  obtain ⟨values, afterRead, graph, entry, hR, _, _, _, hP⟩ := hC
  exact (Memory.ParamOutcome.effects hP).trans (readOperands_effects (s1 := afterRead) hR :)

theorem return_effects {memory : Memory lang profile}
    {operand : Option (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (hRet : memory.Return operand s n ex) : n.effects = s.effects := by
  obtain ⟨caller, rest, values, afterRead, ended, _, hR, hE, _, hP⟩ := hRet
  exact (Memory.ParamOutcome.effects hP).trans (hE.effects.trans (readOperands_effects hR))

/-- **A physical instruction step only appends effects** (`logical = false`, either
`startDefinitions`): every instruction keeps them except an `.op`, which appends its operation's
effects. -/
theorem instStep_effects {memory : Memory lang profile} {sd : Bool}
    {inst : MemoryInst lang} {s n : MemoryRegisters language profile}
    (hS : memory.InstructionStepWith s n false sd inst false) : ∃ l, n.effects = s.effects ++ l := by
  cases inst with
  | bind dst src =>
    obtain ⟨value, afterRead, stored, hR, hW, rfl⟩ := hS
    exact ⟨[], by simp [MemoryRegisters.advance, dst_effects hW, Memory.readValue_effects hR]⟩
  | assign dst src =>
    simp only [Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at hS
    obtain ⟨value, afterRead, stored, hR, hW, rfl⟩ := hS
    exact ⟨[], by simp [MemoryRegisters.advance, Memory.writeValue_effects hW.2.2.1,
      Memory.readValue_effects hR]⟩
  | op dst f args checks addrs =>
    obtain ⟨values, afterReads, operands, result, effects, changed, stored, hA, _, _, _, _, hW, rfl⟩ := hS
    refine ⟨effects, ?_⟩
    have h1 : stored.effects = s.effects :=
      (dst_effects hW).trans ((prepareAddresses_effects afterReads addrs).trans (readArgs_effects hA))
    simp [h1]
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, lv, afterLhs, rv, afterReads, x, y, stored, hL, hR, _, _, hW, rfl⟩ := hS
    have h1 : afterReads.effects = s.effects := (Memory.readValue_effects hR).trans (Memory.readValue_effects hL)
    refine ⟨[], ?_⟩
    cases sd with
    | true =>
      simp only [Bool.false_or, ↓reduceIte] at hW
      simp [MemoryRegisters.advance, Memory.ParamOutcome.effects hW, h1]
    | false =>
      simp only [Bool.false_or, Bool.false_eq_true, ↓reduceIte] at hW
      obtain ⟨mid, hw1, hw2⟩ := hW
      simp [MemoryRegisters.advance, Memory.writeValue_effects hw2.2.2.1,
        Memory.writeValue_effects hw1.2.2.1, h1]
  | beginLifetime place =>
    simp only [Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at hS
    obtain ⟨started, hB, rfl⟩ := hS
    exact ⟨[], by simp [MemoryRegisters.advance, Memory.Begins.effects hB]⟩
  | endLifetime place =>
    simp only [Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at hS
    obtain ⟨ended, hE, rfl⟩ := hS
    exact ⟨[], by simp [MemoryRegisters.advance, hE.effects]⟩
  | destructure src bindings =>
    obtain ⟨value, afterRead, fields, stored, hR, _, _, hP, rfl⟩ := hS
    exact ⟨[], by simp [MemoryRegisters.advance, Memory.ParamOutcome.effects hP, Memory.readValue_effects hR]⟩
  | call callee dst args checks => exact ⟨[], by simp [call_effects hS.2]⟩

/-- **A control step keeps the effects.** -/
theorem controlStep_effects {memory : Memory lang profile} {ending : MemoryTerm lang}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (hS : memory.ControlStep s n ending ex) : n.effects = s.effects := by
  cases ending with
  | jump edge => exact Memory.Transfer.effects hS
  | branch test yes no =>
    obtain ⟨value, afterRead, flag, hR, _, hT⟩ := hS
    exact (Memory.Transfer.effects hT).trans (Memory.readValue_effects hR)
  | ret value => exact return_effects hS
  | trap => exact hS.elim
  | invalid => exact hS.elim

/-- **A `Memory` step only appends effects**, for either `startDefinitions`. An exhausting step keeps
them (it commits no partial effects). -/
theorem Memory.step_effects {memory : Memory lang profile} {sd : Bool}
    {q n : MemoryRegisters language profile} (hS : memory.Step q n sd) :
    ∃ l, n.effects = q.effects ++ l := by
  unfold Memory.Step at hS
  split at hS
  · exact hS.elim
  · split at hS
    · obtain ⟨rfl, -⟩ := hS
      exact ⟨[], by simp⟩
    · obtain ⟨block, _, hB⟩ := hS
      split at hB
      · exact instStep_effects hB
      · exact ⟨[], by simp [controlStep_effects hB.2]⟩

/-- **A register-view step only appends effects.** A located op is the metadata's instruction step;
a synthetic load or transfer reads and writes parameters, which keep the effects. -/
theorem RegView.step_effects {rv : RegView lang profile}
    {q n : MemoryRegisters language profile} (hS : rv.Step q n) :
    ∃ l, n.effects = q.effects ++ l := by
  unfold RegView.Step at hS
  split at hS
  · exact hS.elim
  · split at hS
    · obtain ⟨rfl, -⟩ := hS
      exact ⟨[], by simp⟩
    · obtain ⟨body, blk, _, _, hB⟩ := hS
      split at hB
      · rename_i op _
        cases op with
        | located orig inst => exact instStep_effects hB
        | synthetic site synth =>
          cases synth with
          | transfer dests args =>
            obtain ⟨values, afterRead, stored, hR, _, hP, rfl⟩ := hB
            exact ⟨[], by simp [MemoryRegisters.advance, Memory.ParamOutcome.effects hP, readOperands_effects hR]⟩
          | load mode dst src =>
            obtain ⟨value, afterRead, stored, hR, hP, rfl⟩ := hB
            exact ⟨[], by simp [MemoryRegisters.advance, Memory.ParamOutcome.effects hP,
              Memory.readValue_effects hR]⟩
      · exact ⟨[], by simp [controlStep_effects hB.2]⟩

/-- A successful instruction step has no instruction trap: an `.op` read its arguments and found
no residual trap, and a `.call` checks it explicitly. -/
theorem instructionTrap_none_of_step {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {logical sd ex : Bool} {inst : MemoryInst lang}
    (h : memory.InstructionStepWith s n logical sd inst ex) : memory.instructionTrap s inst = none := by
  cases inst with
  | op _ _ _ _ _ =>
    obtain ⟨values, afterReads, -, -, -, -, -, hRead, hTrap, -⟩ := h
    simp only [Memory.instructionTrap, hRead, bind, Option.bind]
    exact hTrap
  | call callee dst args checks => exact h.1
  | _ => rfl

/-- A terminator that steps observes nothing: a jump or branch never observes, a return that steps
has a caller (`Memory.Return`), so it is not a top-level return, and a trap or `.invalid` does not
step. -/
theorem controlStep_no_observation {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {ending : MemoryTerm lang} {ex : Bool} (h : memory.ControlStep s n ending ex) :
    s.callers ≠ [] ∨ (∀ v, ending ≠ .ret v) ∧ (∀ k o, ending ≠ .trap k o) := by
  cases ending with
  | ret v =>
    obtain ⟨c, rest, -, -, -, hcs, -⟩ := h
    exact Or.inl (by rw [hcs]; exact List.cons_ne_nil _ _)
  | trap _ _ => exact h.elim
  | invalid => exact h.elim
  | jump _ => exact Or.inr ⟨fun _ h => (nomatch h), fun _ _ h => (nomatch h)⟩
  | branch _ _ _ => exact Or.inr ⟨fun _ h => (nomatch h), fun _ _ h => (nomatch h)⟩

/-- **A register-view step observes nothing.** An exhausted state does not step; a synthetic op
never observes; a located instruction that steps has no instruction trap; a terminator that steps
is a jump, a branch, or a return with a caller. -/
theorem RegView.terminalObservation_none_of_step {rv : RegView lang profile}
    {s n : MemoryRegisters language profile} (h : rv.Step s n) : rv.terminalObservation s = none := by
  have key : ∀ {ex : Bool} {p : MemoryRegisters language profile}, s.resourceExhausted = false →
      rv.StepOutcome s p ex → rv.terminalObservation s = none := by
    intro ex p hEx ⟨body, blk, hBody, hBlk, hM⟩
    unfold RegView.terminalObservation
    simp only [hEx, hBody, hBlk, Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
    cases hOp : body[s.instruction]? with
    | some op =>
      rw [hOp] at hM
      cases op with
      | located o inst =>
        simp only [RegView.opTrap, instructionTrap_none_of_step (show rv.metaView.InstructionStepWith s p false true inst ex from hM), Option.map_none]
      | synthetic _ _ => rfl
    | none =>
      rw [hOp] at hM
      obtain ⟨hLen, hCtl⟩ := hM
      simp only [hLen, bne_self_eq_false, Bool.false_eq_true, ↓reduceIte]
      rcases controlStep_no_observation hCtl with hC | ⟨hR, hT⟩
      · cases hE : blk.ending with
        | ret v =>
          cases v with
          | none => rfl
          | some x =>
            have : s.callers.isEmpty = false := by
              cases hcs : s.callers with
              | nil => exact absurd hcs hC
              | cons _ _ => rfl
            simp [this]
        | trap k o => rw [hE] at hCtl; exact hCtl.elim
        | _ => rfl
      · cases hE : blk.ending with
        | ret v => exact absurd hE (hR v)
        | trap k o => exact absurd hE (hT k o)
        | _ => rfl
  unfold RegView.Step at h
  split at h
  · exact h.elim
  rename_i hEx
  have hEx' : s.resourceExhausted = false := by simpa using hEx
  split at h
  · obtain ⟨-, p, hP⟩ := h
    exact key hEx' hP
  · exact key hEx' h

/-- The register view's hosted result is `none` at a state that steps. -/
theorem RegView.hostedResult_none_of_step {rv : RegView lang profile}
    {s n : MemoryRegisters language profile} (h : rv.Step s n) : rv.hostedResult s = none := by
  simp [RegView.hostedResult, hostedOf, RegView.terminalObservation_none_of_step h]

/-- The register view's hosted result is `none` where it observes nothing. -/
theorem RegView.hostedResult_none_of_observation {rv : RegView lang profile}
    {s : MemoryRegisters language profile} (h : rv.terminalObservation s = none) :
    rv.hostedResult s = none := by
  simp [RegView.hostedResult, hostedOf, h]

/-- **A `Memory` step observes nothing**, as for the register view
(`RegView.terminalObservation_none_of_step`): an exhausted state does not step, an instruction
that steps has no instruction trap, and a terminator that steps is a jump, a branch, or a return
with a caller. -/
theorem Memory.terminalObservation_none_of_step {memory : Memory lang profile}
    {s n : MemoryRegisters language profile} (h : memory.Step s n) : memory.terminalObservation s = none := by
  have key : ∀ {ex : Bool} {p : MemoryRegisters language profile}, s.resourceExhausted = false →
      memory.StepOutcome s p ex → memory.terminalObservation s = none := by
    intro ex p hEx ⟨blk, hBlk, hM⟩
    unfold Memory.terminalObservation
    simp only [hEx, hBlk, Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
    cases hOp : blk.body[s.instruction]? with
    | some op =>
      rw [hOp] at hM
      simp only [instructionTrap_none_of_step hM]
    | none =>
      rw [hOp] at hM
      obtain ⟨hLen, hCtl⟩ := hM
      simp only [hLen, bne_self_eq_false, Bool.false_eq_true, ↓reduceIte]
      rcases controlStep_no_observation hCtl with hC | ⟨hR, hT⟩
      · cases hE : blk.ending with
        | ret v =>
          cases v with
          | none => rfl
          | some x =>
            have : s.callers.isEmpty = false := by
              cases hcs : s.callers with
              | nil => exact absurd hcs hC
              | cons _ _ => rfl
            simp [this]
        | trap k o => rw [hE] at hCtl; exact hCtl.elim
        | _ => rfl
      · cases hE : blk.ending with
        | ret v => exact absurd hE (hR v)
        | trap k o => exact absurd hE (hT k o)
        | _ => rfl
  unfold Memory.Step at h
  split at h
  · exact h.elim
  rename_i hEx
  have hEx' : s.resourceExhausted = false := by simpa using hEx
  split at h
  · obtain ⟨-, p, hP⟩ := h
    exact key hEx' hP
  · exact key hEx' h

theorem Memory.hostedResult_none_of_step {memory : Memory lang profile}
    {s n : MemoryRegisters language profile} (h : memory.Step s n) : memory.hostedResult s = none := by
  simp [Memory.hostedResult, Memory.terminalObservation_none_of_step h]

private theorem hostedExecution_step_iff {A S E : Type} {effects : S → List E}
    {step : A → S → S → Prop} {start : A → S}
    {observe : A → S → Option Concrete.Contracts.Observation}
    (hGrow : ∀ a s n, step a s n → ∃ l, effects n = effects s ++ l)
    (hNone : ∀ a s n, step a s n → observe a s = none) {a : A} {s n : S} :
    (hostedExecution effects step start observe).step a s n ↔ step a s n := by
  refine ⟨fun h => h.2.1, fun h => ⟨hNone _ _ _ h, h, ?_⟩⟩
  obtain ⟨l, hl⟩ := hGrow _ _ _ h
  show Concrete.Contracts.TracePrefix (traceFor effects observe a s) (traceFor effects observe a n)
  unfold traceFor
  rw [hNone _ _ _ h, hl]
  exact ⟨l.map ProcessEvent.effect ++ ((observe a n).map fun o =>
    o.stderr.data.toList.map ProcessEvent.stderr).getD [], by simp⟩

/-- **The lowered program's hosted step is the register view's step.** -/
theorem SSA.execution_step_iff {ssa : SSA lang profile} {q q' : MemoryRegisters language profile} :
    (SSA.Execution (language := language)).step ssa q q' ↔ ssa.regView.Step q q' := by
  show (hostedExecution (fun s : MemoryRegisters language profile => s.effects) (fun rv s n => rv.Step s n)
    (fun rv => rv.entryState) (fun rv q => rv.hostedResult q)).step ssa.regView q q' ↔ _
  refine hostedExecution_step_iff ?_ ?_
  · intro _ _ _ h; exact RegView.step_effects h
  · intro _ _ _ h; exact RegView.hostedResult_none_of_step h

/-- **`Memory`'s hosted step is its step**, through `memory_execution_eq` (the `show` is that pin's
`rfl`; a `rw` with it cannot type its motive, as the state type depends on the semantics). -/
theorem Memory.execution_step_iff {mem : Memory lang profile} {p n : MemoryRegisters language profile} :
    (Memory.Execution (language := language)).step mem p n ↔ mem.Step p n := by
  show (hostedExecution (fun s : MemoryRegisters language profile => s.effects)
    (fun memory state next => memory.Step state next) (fun mem => Memory.entryState mem) Memory.hostedResult).step mem p n ↔ _
  refine hostedExecution_step_iff ?_ ?_
  · intro _ _ _ h; exact Memory.step_effects h
  · intro _ _ _ h; exact Memory.hostedResult_none_of_step h

theorem SSA.execution_result_iff {ssa : SSA lang profile} {q : MemoryRegisters language profile}
    {o : Concrete.Contracts.Observation} :
    (SSA.Execution (language := language)).result ssa q o ↔ ssa.regView.hostedResult q = some o :=
  Iff.rfl

/-- **`Memory`'s hosted result is the public mirror of its result** (through
`memory_execution_eq`). -/
theorem Memory.execution_result_iff {mem : Memory lang profile} {q : MemoryRegisters language profile}
    {o : Concrete.Contracts.Observation} :
    (Memory.Execution (language := language)).result mem q o ↔ Memory.hostedResult mem q = some o :=
  Iff.rfl

/-- **Traces agree** where the effects and the hosted results agree. -/
theorem trace_agree {mem : Memory lang profile} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} (hEff : q.effects = p.effects)
    (hRes : ssa.regView.hostedResult q = Memory.hostedResult mem p) :
    (Memory.Execution (language := language)).trace mem p =
      (SSA.Execution (language := language)).trace ssa q := by
  show traceFor (fun s : MemoryRegisters language profile => s.effects) Memory.hostedResult mem p =
    traceFor (fun s : MemoryRegisters language profile => s.effects) (fun rv q => rv.hostedResult q)
      ssa.regView q
  simp only [traceFor, hEff, hRes]

theorem Memory.execution_initial_iff {memory : Memory lang profile} {state : MemoryRegisters language profile} :
    (Memory.Execution (language := language)).initial memory state ↔ state = memory.entryState :=
  Iff.rfl

theorem Memory.execution_trace_eq (memory : Memory lang profile) (state : MemoryRegisters language profile) :
    (Memory.Execution (language := language)).trace memory state =
      state.effects.map .effect ++
      ((memory.hostedResult state).map fun result => result.stderr.data.toList.map .stderr).getD [] :=
  rfl

theorem SSA.execution_initial_iff {ssa : SSA lang profile} {state : MemoryRegisters language profile} :
    (SSA.Execution (language := language)).initial ssa state ↔ state = (ssa.regView (language := language)).entryState :=
  Iff.rfl

theorem SSA.execution_trace_eq (ssa : SSA lang profile) (state : MemoryRegisters language profile) :
    (SSA.Execution (language := language)).trace ssa state =
      state.effects.map .effect ++
      (((ssa.regView (language := language)).hostedResult state).map fun result => result.stderr.data.toList.map .stderr).getD [] :=
  rfl

theorem BIR.execution_initial_iff {bir : BIR lang profile} {state : MemoryRegisters language profile} :
    (BIR.Execution (language := language)).initial bir state ↔ state = (bir.regView (language := language)).entryState :=
  Iff.rfl

theorem BIR.execution_trace_eq (bir : BIR lang profile) (state : MemoryRegisters language profile) :
    (BIR.Execution (language := language)).trace bir state =
      state.effects.map .effect ++
      (((bir.regView (language := language)).hostedResult state).map fun result => result.stderr.data.toList.map .stderr).getD [] :=
  rfl

/-- **The lowered program's hosted step is the register view's step.** -/
theorem BIR.execution_step_iff {bir : BIR lang profile} {q q' : MemoryRegisters language profile} :
    (BIR.Execution (language := language)).step bir q q' ↔ bir.regView.Step q q' := by
  show (hostedExecution (fun s : MemoryRegisters language profile => s.effects) (fun rv s n => rv.Step s n)
    (fun rv => rv.entryState) (fun rv q => rv.hostedResult q)).step bir.regView q q' ↔ _
  refine hostedExecution_step_iff ?_ ?_
  · intro _ _ _ h; exact RegView.step_effects h
  · intro _ _ _ h; exact RegView.hostedResult_none_of_step h

theorem BIR.execution_result_iff {bir : BIR lang profile} {state : MemoryRegisters language profile}
    {result : Concrete.Contracts.Observation} :
    (BIR.Execution (language := language)).result bir state result ↔
      bir.regView.hostedResult state = some result :=
  Iff.rfl

namespace LegacyBIR

def register (base : Nat) {ty : language.operands.Ty}
    (value : LegacySSAValue _ ty) : MemoryPlace _ ty :=
  ⟨⟨⟨base + value.id⟩, []⟩, .virtual⟩

private def materialized {ty : language.operands.Ty} (place : Place _ ty) : MemoryPlace _ ty :=
  ⟨place, .materialized⟩

def registerRead (base : Nat) {ty : language.operands.Ty} :
    LegacySSARead _ lang.literal ty → MemoryRead _ lang.literal ty
  | .literal literal => .literal literal
  | .value value =>
    if language.operands.isCopy ty then .copy (register base value) else .move (register base value)

def operand (base : Nat) (arg : Sigma (LegacySSARead _ lang.literal)) :
    Sigma (MemoryRead language.operands.Ty lang.literal) :=
  ⟨arg.1, registerRead base arg.2⟩

def arguments (base : Nat) : {types : List language.operands.Ty} →
    Args (LegacySSARead _ lang.literal) types → Args (MemoryRead _ lang.literal) types
  | _, .nil => .nil
  | _, .cons arg rest => .cons (registerRead base arg) (arguments base rest)

def instruction (base : Nat) : LegacySSAInst lang → MemoryInst lang
  | .op dst op args addresses =>
    .op (register base dst) op (arguments base args) [] (addresses.map fun p => ⟨p.1, materialized p.2⟩)
  | .addWithOverflow t dst flag lhs rhs =>
    .addWithOverflow t (register base dst) (register base flag)
      (registerRead base lhs) (registerRead base rhs)
  | .load (ty := ty) dst src =>
    .bind (register base dst) (if language.operands.isCopy ty then .copy (materialized src)
      else .move (materialized src))
  | .destructure src bindings =>
    .destructure (match src with
      | .register src => register base src
      | .materialized src => materialized src)
      (bindings.map fun (field, dst) => (field, ⟨dst.1, register base dst.2⟩))
  | .store dst src => .assign (materialized dst) (registerRead base src)
  | .beginLifetime place => .beginLifetime place
  | .endLifetime place => .endLifetime place
  | .call fn dst args => .call fn (dst.map fun p => ⟨p.1, register base p.2⟩)
      (args.map (operand base)) []

def registerDeclarations (base : Nat) : LegacySSAInst lang → LocalTypes language.operands.Ty
  | .op (ty := ty) dst .. | .load (ty := ty) dst .. => [((register base dst).logical.root, ty)]
  | .addWithOverflow t dst flag .. =>
    [((register base dst).logical.root, lang.intTy t),
     ((register base flag).logical.root, lang.bool)]
  | .destructure _ bindings =>
    bindings.map fun (_, dst) => ((register base dst.2).logical.root, dst.1)
  | .call _ (some ⟨ty, dst⟩) _ => [((register base dst).logical.root, ty)]
  | _ => []

private theorem registerDeclarations_length_eq_slotCount (base : Nat) (inst : LegacySSAInst lang) :
    (registerDeclarations (language := language) (lang := lang) base inst).length = inst.slotCount := by
  cases inst with
  | op _ _ _ _ => rfl
  | addWithOverflow _ _ _ _ _ => rfl
  | load _ _ => rfl
  | destructure _ bindings => simp [registerDeclarations, LegacySSAInst.slotCount]
  | store _ _ => rfl
  | beginLifetime _ => rfl
  | endLifetime _ => rfl
  | call _ dst _ => cases dst <;> rfl

private theorem nodup_of_append_right {α : Type} {xs ys : List α} (h : (xs ++ ys).Nodup) :
    ys.Nodup := by
  induction xs with
  | nil => exact h
  | cons _ rest ih => exact ih (List.nodup_cons.mp h).2

private theorem nodup_of_flatMap_mem {α β : Type} {xs : List α} {f : α → List β}
    (h : (xs.flatMap f).Nodup) {x : α} (hx : x ∈ xs) : (f x).Nodup := by
  induction xs with
  | nil => cases hx
  | cons a rest ih =>
    rw [List.flatMap_cons] at h
    rcases List.mem_cons.mp hx with rfl | hrest
    · exact (List.nodup_append.mp h).1
    · exact ih (List.nodup_append.mp h).2.1 hrest

def terminator (bir : LegacyBIR lang profile) (base : Nat) :
    LegacyBIRTerm (Sigma (LegacySSARead _ lang.literal)) (LegacySSARead _ lang.literal lang.bool) → MemoryTerm lang
  | .ret value => .ret (value.map (operand base))
  | .jump edge => .jump ⟨edge.target, edge.arguments.map (operand base)⟩
  | .branch test yes no => .branch (registerRead base test)
      ⟨yes.target, yes.arguments.map (operand base)⟩ ⟨no.target, no.arguments.map (operand base)⟩
  | .trap slot => match bir.sites[slot.index]? with
    | some entry => .trap entry.kind entry.origin
    | none => .invalid

/-- The legacy virtual-register namespace starts above every local and lifetime root. -/
def registerBase {T : Type} (locals : LocalTypes language.operands.Ty)
    (graph : CFG (Sigma (LegacySSAValue language.operands.Ty)) (LocatedOp (LegacySSAInst lang)) T) : Nat :=
  let declaredLimit := List.foldl (fun limit (root, _) => max limit (root.id + 1)) 0 locals
  graph.blocks.foldl (fun limit block =>
    block.body.foldl (fun limit op =>
      match op.instruction with
      | .beginLifetime root | .endLifetime root => max limit (root.id + 1)
      | _ => limit) limit) declaredLimit

/-- Interpret the exact BIR graph with the shared CFG rules. Register IDs and
byte-backed roots occupy disjoint namespaces. Trap slots resolve in this graph's table. -/
def registerView {T : Type} (project : Project) (entry : FnId)
    (signatures : AList FnId (FunctionSignature language.operands.Ty))
    (functions : AList FnId (LocalTypes language.operands.Ty ×
      CFG (Sigma (LegacySSAValue language.operands.Ty)) (LocatedOp (LegacySSAInst lang)) T))
    (layouts : AList FnId (AList PlaceId Layout)) (mutableLocals : AList FnId (List PlaceId))
    (declarations : Declarations) (lowerTerm : Nat → T → MemoryTerm lang) :
    Memory lang profile :=
  let views := List.map (fun (fn, locals, graph) =>
    let base := registerBase locals graph
    let registers := graph.blocks.toList.flatMap fun block =>
      (block.params.map fun p => ((register base p.2).logical.root, p.1)) ++
      (block.body.flatMap fun op => registerDeclarations base op.instruction)
    let body : MemoryGraph lang := ⟨graph.entry, graph.blocks.map fun block =>
      ⟨block.id, block.params.map (fun p => ⟨p.1, register base p.2⟩),
        block.body.map (fun op => ⟨op.origin, instruction base op.instruction⟩),
        lowerTerm base block.ending, block.boundaryOrigins⟩⟩
    ((fn, locals ++ registers, body),
      (fn, List.map (fun p => (p.1, StorageClass.materialized)) locals ++
        List.map (fun p => (p.1, StorageClass.virtual)) registers),
      (fn, List.map Prod.fst registers))) functions
  -- Register definitions recur on loop iterations. Their synthetic backing
  -- slots permit replacement of Copy values without granting source mutation.
  let mutableLocals := views.foldl (fun table (_, _, fn, registers) =>
    if registers.isEmpty then table
    else (fn, registers ++ (AList.lookup table fn).getD []) :: AList.erase table fn) mutableLocals
  ⟨project, entry, signatures, views.map Prod.fst, layouts, views.map (·.2.1), mutableLocals, declarations⟩

private theorem registerView_opSignatures {T : Type} {project entry signatures functions layouts mutableLocals
    declarations} {lowerTerm : Nat → T → MemoryTerm lang}
    (formed : ∀ fn ∈ functions, ∀ b ∈ fn.2.2.blocks.toList, ∀ op ∈ b.body,
      legacyInstLocalOk language declarations profile.memoryTarget signatures fn.2.1 op.instruction = true) :
    (registerView project entry signatures functions layouts mutableLocals declarations lowerTerm).OpSignaturesWF
      (language := language) (profile := profile) := by
  intro fn hf b hb op hop
  unfold registerView at hf
  simp only [List.map_map, List.mem_map] at hf
  obtain ⟨⟨key, ls, g⟩, hg, rfl⟩ := hf
  change b ∈ (g.blocks.map _).toList at hb
  simp only [Array.toList_map, List.mem_map] at hb
  obtain ⟨block, hblock, rfl⟩ := hb
  obtain ⟨old, hold, rfl⟩ := List.mem_map.mp hop
  have ok := formed _ hg _ hblock _ hold
  cases hi : old.instruction <;> first | rfl | skip
  simp only [legacyInstLocalOk_eq, hi, Bool.and_eq_true] at ok
  have projectAddresses (xs : List (Sigma (Place language.operands.Ty))) :
      xs.map (fun p => ⟨p.1, p.2⟩) = xs := by
    induction xs with
    | nil => rfl
    | cons p rest ih => cases p; simp only [List.map_cons, ih]
  simpa only [instruction, hi, MemoryInst.opSignatureOk, List.map_map, Function.comp_def,
    materialized, projectAddresses, registerView] using ok.2.1

private theorem registerView_addWithOverflow_aliased_not_tablesWF {T : Type}
    {project : Project} {entry : FnId}
    {signatures : AList FnId (FunctionSignature language.operands.Ty)}
    {functions : AList FnId (LocalTypes language.operands.Ty ×
      CFG (Sigma (LegacySSAValue language.operands.Ty)) (LocatedOp (LegacySSAInst lang)) T)}
    {layouts : AList FnId (AList PlaceId Layout)} {mutableLocals : AList FnId (List PlaceId)}
    {declarations : Declarations} {lowerTerm : Nat → T → MemoryTerm lang}
    {fn : FnId} {locals : LocalTypes language.operands.Ty}
    {graph : CFG (Sigma (LegacySSAValue language.operands.Ty)) (LocatedOp (LegacySSAInst lang)) T}
    {block : Block (Sigma (LegacySSAValue language.operands.Ty)) (LocatedOp (LegacySSAInst lang)) T}
    {origin : Origin} {t : IntTy} {dst : LegacySSAValue _ (lang.intTy t)}
    {flag : LegacySSAValue _ lang.bool} {lhs rhs : LegacySSARead _ lang.literal (lang.intTy t)}
    (hFn : (fn, locals, graph) ∈ functions)
    (hBlock : block ∈ graph.blocks.toList)
    (hOp : ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ ∈ block.body)
    (hAlias : dst.id = flag.id) :
    ¬ (registerView (language := language) (lang := lang) (profile := profile)
        project entry signatures functions layouts mutableLocals declarations lowerTerm).TablesWF := by
  intro wf
  have hMemFn : ∃ regs body, (fn, locals ++ regs, body) ∈
      (registerView (language := language) (lang := lang) (profile := profile)
        project entry signatures functions layouts mutableLocals declarations lowerTerm).functions ∧
      ∃ base, regs = graph.blocks.toList.flatMap fun b =>
        (b.params.map fun p => ((register base p.2).logical.root, p.1)) ++
        (b.body.flatMap fun op => registerDeclarations (language := language) (lang := lang) base op.instruction) := by
    unfold registerView
    dsimp only
    rw [List.map_map]
    refine ⟨_, _, List.mem_map.mpr ⟨(fn, locals, graph), hFn, rfl⟩, _, rfl⟩
  obtain ⟨regs, body, hViewFn, base, hRegs⟩ := hMemFn
  have hLocalsNodup : (List.map Prod.fst (locals ++ regs)).Nodup :=
    (wf.2.2.2.2.2.2 fn (locals ++ regs) body hViewFn).1
  rw [List.map_append] at hLocalsNodup
  have hRegsNodup : (List.map Prod.fst regs).Nodup := nodup_of_append_right hLocalsNodup
  rw [hRegs, List.map_flatMap] at hRegsNodup
  have hBlockNodup := nodup_of_flatMap_mem hRegsNodup hBlock
  rw [List.map_append] at hBlockNodup
  have hBodyNodup := nodup_of_append_right hBlockNodup
  rw [List.map_flatMap] at hBodyNodup
  have hOpNodup := nodup_of_flatMap_mem hBodyNodup hOp
  simp only [registerDeclarations, register, hAlias, List.map_cons, List.map_nil,
    List.nodup_cons, List.mem_singleton] at hOpNodup
  exact hOpNodup.1 trivial


def memoryView (bir : LegacyBIR lang profile) : Memory lang profile :=
  registerView bir.project bir.entry bir.signatures bir.functions bir.layouts bir.mutableLocals bir.declarations (terminator bir)

def entryState (bir : LegacyBIR lang profile) : MemoryRegisters language profile :=
  Memory.entryState (bir.memoryView (language := language))

private def stepFor (memory : Memory lang profile) (state next : MemoryRegisters language profile) : Prop :=
  memory.Step state next (startDefinitions := true)

def step (bir : LegacyBIR lang profile) (state next : MemoryRegisters language profile) : Prop :=
  stepFor (bir.memoryView (language := language)) state next

def hostedResult (bir : LegacyBIR lang profile) (state : MemoryRegisters language profile) :
    Option Concrete.Contracts.Observation :=
  Memory.hostedResult (bir.memoryView (language := language)) state

private def registerExecution : Semantics (Memory lang profile) language.operands.Event :=
  graphExecution stepFor (fun memory => Memory.entryState memory) Memory.hostedResult

def Execution : Semantics (LegacyBIR lang profile) language.operands.Event :=
  registerExecution.onInput (memoryView (language := language))

/-- An aliased two-result `addWithOverflow` (`dst.id = flag.id`) breaks `TablesWF` in
the decoded `LegacyBIR.memoryView`. -/
theorem memoryView_addWithOverflow_aliased_not_tablesWF {bir : LegacyBIR lang profile}
    {fn : FnId} {locals : LocalTypes language.operands.Ty} {graph : LegacyBIRGraph lang}
    {block : Block (Sigma (LegacySSAValue language.operands.Ty)) (LocatedOp (LegacySSAInst lang))
      (LegacyBIRTerm (Sigma (LegacySSARead _ lang.literal)) (LegacySSARead _ lang.literal lang.bool))}
    {origin : Origin} {t : IntTy} {dst : LegacySSAValue _ (lang.intTy t)}
    {flag : LegacySSAValue _ lang.bool} {lhs rhs : LegacySSARead _ lang.literal (lang.intTy t)}
    (hFn : (fn, locals, graph) ∈ bir.functions)
    (hBlock : block ∈ graph.blocks.toList)
    (hOp : ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ ∈ block.body)
    (hAlias : dst.id = flag.id) :
    ¬ (bir.memoryView (language := language)).TablesWF :=
  registerView_addWithOverflow_aliased_not_tablesWF hFn hBlock hOp hAlias

end LegacyBIR

/-- Canonical LLVM return type of the hosted entry body (`i32`), matching the call
`call i32 @concrete_body()` inside `Backend.Runtime.llvmDiagnostics`. -/
def llvmBodyReturnType : Backend.LLVM.TypeCode := .integer .u32

/-- Canonical LLVM global symbol of the hosted entry body (`@concrete_body`), matching
the call inside `Backend.Runtime.llvmDiagnostics`. -/
def llvmBodyGlobal : Backend.LLVM.Global := .body

/-- Canonical LLVM parameter list of the hosted entry body (`()`), matching the
0-argument call inside `Backend.Runtime.llvmDiagnostics`. -/
def llvmBodyParams : List (Backend.LLVM.TypeCode × Backend.LLVM.Local) := []

/-- External LLVM definition header of `@concrete_body` required in the component module. -/
def llvmBodyDefinition : Backend.LLVM.Item :=
  .define false llvmBodyReturnType llvmBodyGlobal llvmBodyParams

/-- Matching LLVM `declare` item for `@concrete_body` prepended to the standalone
launcher module, using the exact same return type, global symbol, and parameter types as
`llvmBodyDefinition`. -/
def llvmBodyDeclaration : Backend.LLVM.Item :=
  .declare llvmBodyReturnType llvmBodyGlobal (llvmBodyParams.map Prod.fst)

/-- The top-level global symbol declared, defined, or bound as a constant by an LLVM item, if any. -/
def llvmItemGlobal : Backend.LLVM.Item → Option Backend.LLVM.Global
  | .declare _ fn _ => some fn
  | .define _ _ fn _ => some fn
  | .constant name _ => some name
  | .label _ | .instruction _ | .terminator _ | .endFunction | .blank => none

/-- The global symbol defined (as a function or constant) by an LLVM item, if any. -/
def llvmItemDefines : Backend.LLVM.Item → Option Backend.LLVM.Global
  | .define _ _ fn _ => some fn
  | .constant name _ => some name
  | .declare _ _ _ | .label _ | .instruction _ | .terminator _ | .endFunction | .blank => none

/-- All top-level global symbols declared or defined by an LLVM item list. -/
def llvmModuleGlobals (items : List Backend.LLVM.Item) : List Backend.LLVM.Global :=
  items.filterMap llvmItemGlobal

/-- All global symbols defined (by `define` or `constant`) by an LLVM item list. -/
def llvmModuleDefines (items : List Backend.LLVM.Item) : List Backend.LLVM.Global :=
  items.filterMap llvmItemDefines

/-- Whether an LLVM item introduces (declares, defines, or binds as a constant) the hosted entry
body symbol `@concrete_body`. -/
def isLLVMBodyHeader (item : Backend.LLVM.Item) : Bool :=
  llvmItemGlobal item == some llvmBodyGlobal

theorem isLLVMBodyHeader_eq_true_iff (item : Backend.LLVM.Item) :
    isLLVMBodyHeader item = true ↔ llvmItemGlobal item = some llvmBodyGlobal := by
  unfold isLLVMBodyHeader
  cases h : llvmItemGlobal item with
  | none => simp
  | some g => cases g <;> simp [llvmBodyGlobal] <;> rfl

theorem llvmItemGlobal_of_defines {item : Backend.LLVM.Item} {g : Backend.LLVM.Global}
    (h : llvmItemDefines item = some g) : llvmItemGlobal item = some g := by
  cases item <;> first | exact h | cases h

theorem mem_llvmModuleGlobals_of_defines {items : List Backend.LLVM.Item} {g : Backend.LLVM.Global}
    (h : g ∈ llvmModuleDefines items) : g ∈ llvmModuleGlobals items := by
  obtain ⟨item, hMem, hDef⟩ := List.mem_filterMap.mp h
  exact List.mem_filterMap.mpr ⟨item, hMem, llvmItemGlobal_of_defines hDef⟩

/-- Exact LLVM assembly items of a standalone two-module launcher: the matching external
body declaration (`llvmBodyDeclaration`) followed by
`Backend.Runtime.llvmDiagnostics diagnostics`. Used by both `LauncherMatches` and
`EmitLLVM.launcherModule` as a single source of truth. -/
def launcherItems (diagnostics : List String) : List Backend.LLVM.Item :=
  llvmBodyDeclaration :: Backend.Runtime.llvmDiagnostics diagnostics

private theorem filterMap_map_some {α β γ : Type} {g : α → β} {f : β → Option γ} (h : α → γ)
    (hfg : ∀ x, f (g x) = some (h x)) (xs : List α) :
    (xs.map g).filterMap f = xs.map h := by
  induction xs with
  | nil => rfl
  | cons a rest ih => simp only [List.map_cons, List.filterMap_cons, hfg, ih]

private theorem filterMap_flatMap_nil {α β γ : Type} {g : α → List β} {f : β → Option γ}
    (hNil : ∀ x, (g x).filterMap f = []) (xs : List α) :
    (xs.flatMap g).filterMap f = [] := by
  induction xs with
  | nil => rfl
  | cons a rest ih => simp only [List.flatMap_cons, List.filterMap_append, hNil, List.nil_append, ih]

/-- Exact top-level global symbols declared or defined by `launcherItems diagnostics`. -/
theorem llvmModuleGlobals_launcherItems (diagnostics : List String) :
    llvmModuleGlobals (launcherItems diagnostics) =
      llvmBodyGlobal :: ((Backend.Runtime.indexed diagnostics).map (fun p => Backend.LLVM.Global.site p.1) ++
        [.bad, .write, .exit, .abort, .writeAll, .main]) := by
  unfold llvmModuleGlobals launcherItems Backend.Runtime.llvmDiagnostics
  simp only [List.filterMap_cons, llvmBodyDeclaration, llvmItemGlobal, List.filterMap_append]
  rw [filterMap_map_some (f := llvmItemGlobal) (fun p => Backend.LLVM.Global.site p.1) (fun _ => rfl)]
  rw [filterMap_flatMap_nil (f := llvmItemGlobal) (fun _ => rfl)]
  simp only [List.filterMap, List.append_nil]

/-- Exact global symbols defined (by `define` or `constant`) by `launcherItems diagnostics`. -/
theorem llvmModuleDefines_launcherItems (diagnostics : List String) :
    llvmModuleDefines (launcherItems diagnostics) =
      (Backend.Runtime.indexed diagnostics).map (fun p => Backend.LLVM.Global.site p.1) ++
        [.bad, .writeAll, .main] := by
  unfold llvmModuleDefines launcherItems Backend.Runtime.llvmDiagnostics
  simp only [List.filterMap_cons, llvmBodyDeclaration, llvmItemDefines, List.filterMap_append]
  rw [filterMap_map_some (f := llvmItemDefines) (fun p => Backend.LLVM.Global.site p.1) (fun _ => rfl)]
  rw [filterMap_flatMap_nil (f := llvmItemDefines) (fun _ => rfl)]
  simp only [List.filterMap, List.append_nil]

/-- Symbol-ownership split between the component and launcher modules:
1. Every global the component defines is disjoint from every global the launcher defines.
2. Any top-level global introduced (declared, defined, or bound as a constant) by both modules
   is `llvmBodyGlobal` (`@concrete_body`), which the component defines uniquely as
   `llvmBodyDefinition` and the launcher declares as `llvmBodyDeclaration`. -/
def ComponentOwnsSymbols (component launcher : List Backend.LLVM.Item) : Prop :=
  (∀ g, g ∈ llvmModuleDefines component → g ∉ llvmModuleDefines launcher) ∧
  (∀ g, g ∈ llvmModuleGlobals component → g ∈ llvmModuleGlobals launcher → g = llvmBodyGlobal)

/-- Sufficient condition for `ComponentOwnsSymbols` against `launcherItems diagnostics`:
the component defines only `llvmBodyGlobal` and its only other top-level globals are LLVM
overflow intrinsics. -/
theorem ComponentOwnsSymbols.of_component_globals
    {component : List Backend.LLVM.Item} (diagnostics : List String)
    (hDefines : ∀ g ∈ llvmModuleDefines component, g = llvmBodyGlobal)
    (hGlobals : ∀ g ∈ llvmModuleGlobals component,
      g = llvmBodyGlobal ∨ ∃ op ty, g = .overflow op ty) :
    ComponentOwnsSymbols component (launcherItems diagnostics) := by
  constructor
  · intro g hCompDef hLaunchDef
    have hBody := hDefines g hCompDef
    subst hBody
    rw [llvmModuleDefines_launcherItems] at hLaunchDef
    rcases List.mem_append.mp hLaunchDef with hSite | hFixed
    · obtain ⟨_, _, hEq⟩ := List.mem_map.mp hSite
      cases hEq
    · simp only [List.mem_cons, List.not_mem_nil, or_false] at hFixed
      rcases hFixed with h | h | h <;> cases h
  · intro g hCompGlob hLaunchGlob
    rcases hGlobals g hCompGlob with rfl | ⟨op, ty, rfl⟩
    · rfl
    · rw [llvmModuleGlobals_launcherItems] at hLaunchGlob
      rcases List.mem_cons.mp hLaunchGlob with hBody | hTail
      · cases hBody
      · rcases List.mem_append.mp hTail with hSite | hFixed
        · obtain ⟨_, _, hEq⟩ := List.mem_map.mp hSite
          cases hEq
        · simp only [List.mem_cons, List.not_mem_nil, or_false] at hFixed
          rcases hFixed with h | h | h | h | h | h <;> cases h

/-- The two-module LLVM launcher contract:
1. `bir.sites` resolves in `bir.project` via `TrapEntry.diagnosticLine` to `diagnostics`;
2. `output.component.items` has `llvmBodyDefinition` (`define i32 @concrete_body()`) as its
   unique `@concrete_body` top-level item (non-internal, matching symbol, return type, and
   parameters; no `.declare` or `.constant` for `.body`);
3. `output.launcher.items` equals `launcherItems diagnostics` — the matching declaration
   `llvmBodyDeclaration` (`declare i32 @concrete_body()`) followed by
   `Backend.Runtime.llvmDiagnostics diagnostics`;
4. `ComponentOwnsSymbols output.component.items output.launcher.items` — the component's defined
   globals are disjoint from the launcher's defined globals, and no top-level global other than
   `llvmBodyGlobal` appears in both modules (forbidding the component from defining or colliding
   with `.main`, `.writeAll`, `.bad`, `.site _`, `.write`, `.exit`, or `.abort`). -/
def LauncherMatches {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : LegacyBIR lang profile) (output : LLVMInput profile) : Prop :=
  ∃ diagnostics,
    bir.sites.toList.mapM (fun entry => entry.diagnosticLine bir.project) = some diagnostics ∧
    output.component.items.filter isLLVMBodyHeader = [llvmBodyDefinition] ∧
    output.launcher.items = launcherItems diagnostics ∧
    ComponentOwnsSymbols output.component.items output.launcher.items

theorem LauncherMatches.launcher_unique {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {left right : LLVMInput profile}
    (hLeft : LauncherMatches bir left) (hRight : LauncherMatches bir right) :
    left.launcher = right.launcher := by
  obtain ⟨d₁, hMap₁, _, hItems₁, _⟩ := hLeft
  obtain ⟨d₂, hMap₂, _, hItems₂, _⟩ := hRight
  have hDiag : d₁ = d₂ := Option.some.inj (hMap₁.symm.trans hMap₂)
  subst hDiag
  cases left; cases right
  simp only at hItems₁ hItems₂
  exact congrArg LLVMModule.mk (hItems₁.trans hItems₂.symm)

theorem LauncherMatches.launcher_items_eq {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {output : LLVMInput profile} {diagnostics : List String}
    (hMatch : LauncherMatches bir output)
    (hDiag : bir.sites.toList.mapM (fun entry => entry.diagnosticLine bir.project) = some diagnostics) :
    output.launcher.items = launcherItems diagnostics := by
  obtain ⟨d, hMap, _, hItems, _⟩ := hMatch
  have hEq : d = diagnostics := Option.some.inj (hMap.symm.trans hDiag)
  subst hEq
  exact hItems

/-- Every `LauncherMatches` handoff has `llvmBodyDefinition` as the unique `@concrete_body`
top-level item in `output.component.items`. -/
theorem LauncherMatches.component_body_header_eq {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {output : LLVMInput profile}
    (hMatch : LauncherMatches bir output) :
    output.component.items.filter isLLVMBodyHeader = [llvmBodyDefinition] :=
  let ⟨_, _, hComp, _, _⟩ := hMatch
  hComp

/-- Every `LauncherMatches` handoff externally defines `@concrete_body` in `output.component`. -/
theorem LauncherMatches.component_defines_body {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {output : LLVMInput profile}
    (hMatch : LauncherMatches bir output) :
    llvmBodyDefinition ∈ output.component.items := by
  obtain ⟨_, _, hComp, _, _⟩ := hMatch
  have hMem : llvmBodyDefinition ∈ output.component.items.filter isLLVMBodyHeader := by
    rw [hComp]; exact List.mem_cons_self
  exact (List.mem_filter.mp hMem).1

/-- Every `LauncherMatches` handoff enforces the component/launcher symbol-ownership split. -/
theorem LauncherMatches.component_owns_symbols {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {output : LLVMInput profile}
    (hMatch : LauncherMatches bir output) :
    ComponentOwnsSymbols output.component.items output.launcher.items :=
  let ⟨_, _, _, _, hOwn⟩ := hMatch
  hOwn

/-- Every global defined by the component is disjoint from every global defined by the launcher. -/
theorem LauncherMatches.defines_disjoint {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {output : LLVMInput profile}
    (hMatch : LauncherMatches bir output) :
    ∀ g, g ∈ llvmModuleDefines output.component.items →
      g ∉ llvmModuleDefines output.launcher.items :=
  hMatch.component_owns_symbols.1

/-- Any top-level global present in both component and launcher is `llvmBodyGlobal`. -/
theorem LauncherMatches.shared_global_eq_body {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {output : LLVMInput profile}
    (hMatch : LauncherMatches bir output) :
    ∀ g, g ∈ llvmModuleGlobals output.component.items →
      g ∈ llvmModuleGlobals output.launcher.items → g = llvmBodyGlobal :=
  hMatch.component_owns_symbols.2

/-- The component cannot bind `@concrete_body` as a constant global. -/
theorem LauncherMatches.no_component_constant_body {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {output : LLVMInput profile}
    (hMatch : LauncherMatches bir output) (bytes : ByteArray) :
    Backend.LLVM.Item.constant llvmBodyGlobal bytes ∉ output.component.items := by
  intro hMem
  have hIn : Backend.LLVM.Item.constant llvmBodyGlobal bytes ∈
      output.component.items.filter isLLVMBodyHeader :=
    List.mem_filter.mpr ⟨hMem, rfl⟩
  rw [hMatch.component_body_header_eq] at hIn
  cases List.mem_singleton.mp hIn

/-- The declaration at the head of `output.launcher.items` matches `output.component`'s
unique external body definition in return type, global symbol, and parameter types. -/
theorem LauncherMatches.body_decl_matches_define {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {bir : LegacyBIR lang profile} {output : LLVMInput profile}
    (hMatch : LauncherMatches bir output) :
    ∃ result fn params rest,
      output.component.items.filter isLLVMBodyHeader = [.define false result fn params] ∧
      output.launcher.items = .declare result fn (params.map Prod.fst) :: rest := by
  obtain ⟨diagnostics, _, hComp, hLaunch, _⟩ := hMatch
  exact ⟨llvmBodyReturnType, llvmBodyGlobal, llvmBodyParams,
    Backend.Runtime.llvmDiagnostics diagnostics, hComp, hLaunch⟩

/-- Structural obligations of the two-module LLVM handoff. The target datalayout and
triple headers are rendered unconditionally from `profile` inside `LLVMInput.bytesAt`,
and semantic correctness of the exact rendered component and launcher bytes is the
trusted-base assumption `P_print`. -/
def LLVMMetadataMatches {Ty : Type} {lang : LoweringLanguage Ty}
    (bir : LegacyBIR lang profile) (output : LLVMInput profile) : Prop :=
  profile.backend = .llvm ∧ output.sites = bir.sites ∧ LauncherMatches bir output

theorem LLVMMetadataMatches.launcherMatches {Ty : Type} {lang : LoweringLanguage Ty}
    {bir : LegacyBIR lang profile} {output : LLVMInput profile}
    (h : LLVMMetadataMatches bir output) : LauncherMatches bir output :=
  h.2.2

def LegacySSA.viewTerm (base : Nat)
    (ending : Terminator (Sigma (LegacySSARead _ lang.literal)) (LegacySSARead _ lang.literal lang.bool)) : MemoryTerm lang :=
  match ending with
  | .ret value => .ret (value.map (LegacyBIR.operand base))
  | .jump edge => .jump ⟨edge.target, edge.arguments.map (LegacyBIR.operand base)⟩
  | .branch test yes no => .branch (LegacyBIR.registerRead base test)
        ⟨yes.target, yes.arguments.map (LegacyBIR.operand base)⟩
        ⟨no.target, no.arguments.map (LegacyBIR.operand base)⟩
  | .trap kind origin => .trap kind origin
  | .invalid => .invalid

def LegacySSA.memoryView (ssa : LegacySSA lang profile) : Memory lang profile :=
  LegacyBIR.registerView ssa.project ssa.entry ssa.signatures ssa.functions ssa.layouts ssa.mutableLocals ssa.declarations LegacySSA.viewTerm

private theorem formed_instLocalOk {ir : LegacyRegisterIR lang profile}
    (formed : LegacyRegisterFormation (language := language) ir)
    {fn ls g} (hf : (fn, ls, g) ∈ ir.normalize.functions)
    {b} (hb : b ∈ g.blocks) {op} (ho : op ∈ b.body) :
    legacyInstLocalOk language ir.normalize.declarations profile.memoryTarget ir.normalize.signatures ls op.instruction = true := by
  obtain ⟨_, _, _, _, _, blocks⟩ := (formed.2.2.2.2.2.2.2.2.2.2 _ hf).2.2.2
  obtain ⟨i, hi⟩ := List.mem_iff_getElem?.mp ho
  exact ((blocks _ hb).2.2.2.2 (op, i) (List.mem_zipIdx_iff_getElem?.mpr hi)).1

theorem LegacySSA.RegisterFormation.memoryView_tablesFormed {ir : LegacySSA lang profile}
    (formed : ir.RegisterFormation (language := language)) :
    (ir.memoryView (language := language)).TablesFormed (language := language) := by
  have tables := formed.2.2.2.2.2.2.1
  simpa only [Memory.TablesFormed, LegacySSA.memoryView, LegacyBIR.registerView, LegacyRegisterIR.normalize,
    List.map_map, Function.comp_def] using tables

theorem LegacySSA.RegisterFormation.memoryView_opSignatures {ir : LegacySSA lang profile}
    (formed : ir.RegisterFormation (language := language)) :
    (ir.memoryView (language := language)).OpSignaturesWF (language := language) := by
  apply LegacyBIR.registerView_opSignatures
  intro ⟨fn, ls, g⟩ hf block hb op ho
  apply formed_instLocalOk formed (List.mem_map_of_mem hf) (List.mem_map_of_mem hb) ho

theorem LegacyBIR.RegisterFormation.memoryView_tablesFormed {ir : LegacyBIR lang profile}
    (formed : ir.RegisterFormation (language := language)) :
    (ir.memoryView (language := language)).TablesFormed (language := language) := by
  have tables := formed.2.2.2.2.2.2.1
  simpa only [Memory.TablesFormed, LegacyBIR.memoryView, LegacyBIR.registerView, LegacyRegisterIR.normalize,
    List.map_map, Function.comp_def] using tables

theorem LegacyBIR.RegisterFormation.memoryView_opSignatures {ir : LegacyBIR lang profile}
    (formed : ir.RegisterFormation (language := language)) :
    (ir.memoryView (language := language)).OpSignaturesWF (language := language) := by
  apply LegacyBIR.registerView_opSignatures
  intro ⟨fn, ls, g⟩ hf block hb op ho
  apply formed_instLocalOk formed (List.mem_map_of_mem hf) (List.mem_map_of_mem hb) ho

/-- An aliased two-result `addWithOverflow` (`dst.id = flag.id`) breaks `TablesWF` in
the decoded `LegacySSA.memoryView`. -/
theorem LegacySSA.memoryView_addWithOverflow_aliased_not_tablesWF {ssa : LegacySSA lang profile}
    {fn : FnId} {locals : LocalTypes language.operands.Ty} {graph : LegacySSAGraph lang}
    {block : Block (Sigma (LegacySSAValue language.operands.Ty)) (LocatedOp (LegacySSAInst lang))
      (Terminator (Sigma (LegacySSARead _ lang.literal)) (LegacySSARead _ lang.literal lang.bool))}
    {origin : Origin} {t : IntTy} {dst : LegacySSAValue _ (lang.intTy t)}
    {flag : LegacySSAValue _ lang.bool} {lhs rhs : LegacySSARead _ lang.literal (lang.intTy t)}
    (hFn : (fn, locals, graph) ∈ ssa.functions)
    (hBlock : block ∈ graph.blocks.toList)
    (hOp : ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ ∈ block.body)
    (hAlias : dst.id = flag.id) :
    ¬ (ssa.memoryView (language := language)).TablesWF :=
  LegacyBIR.registerView_addWithOverflow_aliased_not_tablesWF hFn hBlock hOp hAlias

def LegacySSA.Execution : Semantics (LegacySSA lang profile) language.operands.Event :=
  LegacyBIR.registerExecution.onInput (LegacySSA.memoryView (language := language))

/-- Abbreviation for an SSA CFG block. -/
abbrev LegacySSABlock {Ty : Type} (lang : LoweringLanguage Ty) :=
  Block (Sigma (LegacySSAValue Ty)) (LocatedOp (LegacySSAInst lang))
    (Terminator (Sigma (LegacySSARead Ty lang.literal)) (LegacySSARead Ty lang.literal lang.bool))

/-- A Memory instruction is a residual plain addition of width `t` writing `dst` from
operands `lhs` and `rhs` when it performs `.arithmetic (.plain .add)` on
`[lang.intTy t, lang.intTy t] → lang.intTy t` with at least one residual `.overflow` check. -/
inductive MemoryInst.ResidualPlainAdd {Ty : Type} {lang : LoweringLanguage Ty}
    (t : IntTy) (dst : MemoryPlace Ty (lang.intTy t))
    (lhs rhs : MemoryRead Ty lang.literal (lang.intTy t)) : MemoryInst lang → Prop where
  | mk {op : lang.operation (.arithmetic (.plain .add)) [lang.intTy t, lang.intTy t] (lang.intTy t)}
      {checks : List OperationCheck} {addresses : List (Sigma (MemoryPlace Ty))}
      (hRes : ∃ c ∈ checks, c.disposition = .residual ∧ c.trap = .overflow) :
      MemoryInst.ResidualPlainAdd t dst lhs rhs
        (.op (opcode := .arithmetic (.plain .add))
          (types := [lang.intTy t, lang.intTy t]) (ty := lang.intTy t)
          dst op (.cons lhs (.cons rhs .nil)) checks addresses)

/-- A Memory instruction is a residual plain addition of width `t`. -/
def MemoryInst.IsResidualPlainAdd {Ty : Type} {lang : LoweringLanguage Ty}
    (t : IntTy) (inst : MemoryInst lang) : Prop :=
  ∃ dst lhs rhs, inst.ResidualPlainAdd t dst lhs rhs

/-- A Memory instruction is a residual plain addition at any width. -/
def MemoryInst.HasResidualAdd {Ty : Type} {lang : LoweringLanguage Ty} :
    MemoryInst lang → Prop
  | @MemoryInst.op _ _ (.arithmetic (.plain .add)) _ _ _ _ _ checks _ =>
    ∃ c ∈ checks, c.disposition = .residual ∧ c.trap = .overflow
  | _ => False

theorem MemoryInst.ResidualPlainAdd.hasResidualAdd {Ty : Type} {lang : LoweringLanguage Ty}
    {t : IntTy} {dst : MemoryPlace Ty (lang.intTy t)}
    {lhs rhs : MemoryRead Ty lang.literal (lang.intTy t)} {inst : MemoryInst lang}
    (h : inst.ResidualPlainAdd t dst lhs rhs) : inst.HasResidualAdd := by
  cases h with
  | mk hRes => exact hRes

theorem MemoryInst.ResidualPlainAdd.isResidualPlainAdd {Ty : Type} {lang : LoweringLanguage Ty}
    {t : IntTy} {dst : MemoryPlace Ty (lang.intTy t)}
    {lhs rhs : MemoryRead Ty lang.literal (lang.intTy t)} {inst : MemoryInst lang}
    (h : inst.ResidualPlainAdd t dst lhs rhs) : inst.IsResidualPlainAdd t :=
  ⟨dst, lhs, rhs, h⟩

/-- A Memory CFG contains at least one residual plain addition. -/
def MemoryGraph.HasResidualAdd {Ty : Type} {lang : LoweringLanguage Ty}
    (graph : MemoryGraph lang) : Prop :=
  ∃ block ∈ graph.blocks.toList, ∃ op ∈ block.body, op.instruction.HasResidualAdd

/-- A block in a certificate assumes a typed virtual root on entry, before parameter binding.
Implications run backwards along CFG edges, from a successor's demand to its predecessor. -/
inductive BindingRequirement where
  | need (block : BlockId)
  | implies (demand supplier : BlockId)
  | forbid (block : BlockId)
  | impossible

def BindingRequirement.Holds (incoming : List BlockId) : BindingRequirement → Prop
  | .need b => b ∈ incoming
  | .implies b p => b ∈ incoming → p ∈ incoming
  | .forbid b => b ∉ incoming
  | .impossible => False

private inductive BindingNode where
  | start | block (id : BlockId) | failure
  deriving DecidableEq

private def BindingRequirement.edge : BindingRequirement → BindingNode × BindingNode
  | .need b => (.start, .block b)
  | .implies b p => (.block b, .block p)
  | .forbid b => (.block b, .failure)
  | .impossible => (.start, .failure)

private def BindingNode.accepts (incoming : List BlockId) : BindingNode → Prop
  | .start => True
  | .block b => b ∈ incoming
  | .failure => False

private theorem BindingRequirement.holds_iff (req : BindingRequirement) (incoming : List BlockId) :
    req.Holds incoming ↔ (req.edge.1.accepts incoming → req.edge.2.accepts incoming) := by
  cases req <;> simp [Holds, edge, BindingNode.accepts]

/-- Compute all assumptions forced by the body's reads and by successor requirements.
A path to failure witnesses either an unavailable value or an ungrounded entry assumption. -/
private def bindingClosure (reqs : List BindingRequirement) : List BindingNode :=
  let edges := reqs.map BindingRequirement.edge
  let nodes := (.start :: .failure :: edges.flatMap fun e => [e.1, e.2]).eraseDups
  reachGraph nodes edges none .start

private def bindingBlocks (reqs : List BindingRequirement) : List BlockId :=
  (bindingClosure reqs).filterMap fun
    | .block b => some b
    | _ => none

private theorem bindingBlocks_mem {reqs : List BindingRequirement} {b : BlockId} :
    b ∈ bindingBlocks reqs ↔ .block b ∈ bindingClosure reqs := by
  constructor
  · intro member
    obtain ⟨x, hx, eq⟩ := List.mem_filterMap.mp member
    cases x <;> cases eq
    exact hx
  · intro h
    exact List.mem_filterMap.mpr ⟨.block b, h, rfl⟩

private theorem bindingBlocks_holds (reqs : List BindingRequirement) (h : BindingNode.failure ∉ bindingClosure reqs) :
    ∀ r ∈ reqs, r.Holds (bindingBlocks reqs) := by
  let edges := reqs.map BindingRequirement.edge
  let nodes : List BindingNode := (.start :: .failure :: edges.flatMap fun e => [e.1, e.2]).eraseDups
  have reachable (b : BindingNode) :
      b ∈ bindingClosure reqs ↔ GraphPath nodes edges none .start b :=
    mem_reachGraph_iff nodes edges none .start b
  let incoming := bindingBlocks reqs
  intro r hr
  apply (r.holds_iff incoming).mpr
  have accepts (n : BindingNode) : n.accepts incoming ↔ n ∈ bindingClosure reqs := by
    cases n with
    | failure => exact ⟨False.elim, h⟩
    | start => exact ⟨fun _ => (reachable _).mpr (.refl (by simp [nodes]) nofun), fun _ => trivial⟩
    | block b => exact bindingBlocks_mem
  intro demand
  have edge : r.edge ∈ edges := List.mem_map.mpr ⟨r, hr, rfl⟩
  have target : r.edge.2 ∈ nodes := by
    apply List.mem_eraseDups.mpr
    exact .tail _ (.tail _ (List.mem_flatMap.mpr ⟨_, edge, .tail _ (.head _)⟩))
  exact (accepts _).mpr ((reachable _).mpr (.snoc ((reachable _).mp ((accepts _).mp demand)) edge target nofun))

private theorem bindingClosure_iff (reqs : List BindingRequirement) :
    BindingNode.failure ∉ bindingClosure reqs ↔
      ∃ incoming : List BlockId, ∀ r ∈ reqs, r.Holds incoming := by
  let edges := reqs.map BindingRequirement.edge
  let nodes : List BindingNode := (.start :: .failure :: edges.flatMap fun e => [e.1, e.2]).eraseDups
  have reachable (b : BindingNode) :
      b ∈ bindingClosure reqs ↔ GraphPath nodes edges none .start b :=
    mem_reachGraph_iff nodes edges none .start b
  constructor
  · exact fun h => ⟨bindingBlocks reqs, bindingBlocks_holds reqs h⟩
  · rintro ⟨incoming, good⟩ bad
    have closed {n : BindingNode} (p : GraphPath nodes edges none .start n) : n.accepts incoming := by
      induction p with
      | refl => trivial
      | snoc _ edge _ _ ih =>
        obtain ⟨r, hr, eq⟩ := List.mem_map.mp edge
        exact (congrArg (fun pair : BindingNode × BindingNode =>
          pair.1.accepts incoming → pair.2.accepts incoming) eq ▸ (r.holds_iff incoming).mp (good _ hr)) ih
    exact closed ((reachable _).mp bad)

inductive BindingEvent (Ty : Type) where
  | read (root : PlaceId) (ty : Ty)
  | write (root : PlaceId) (ty : Ty)
  | forget (root : PlaceId)

private def virtualEvents {Ty : Type} {ty : Ty} (place : MemoryPlace Ty ty)
    (events : List (BindingEvent Ty)) : List (BindingEvent Ty) :=
  match place.storage with | .virtual => events | .materialized => []

def MemoryRead.bindingEvents {Ty : Type} {Lit : Ty → Type} {ty : Ty} :
    MemoryRead Ty Lit ty → List (BindingEvent Ty)
  | .literal _ => []
  | .copy p => virtualEvents p [.read p.logical.root ty]
  | .move p => virtualEvents p [.read p.logical.root ty, .forget p.logical.root]

def MemoryPlace.bindingWrites {Ty : Type} {ty : Ty} (p : MemoryPlace Ty ty) : List (BindingEvent Ty) :=
  virtualEvents p [.write p.logical.root ty]

private def Args.bindingEvents {Ty : Type} {Lit : Ty → Type} :
    {types : List Ty} → Args (MemoryRead Ty Lit) types → List (BindingEvent Ty)
  | _, .nil => []
  | _, .cons r rs => r.bindingEvents ++ rs.bindingEvents

def MemoryInst.bindingEvents {Ty : Type} {lang : LoweringLanguage Ty} (isCopy : Ty → Bool) : MemoryInst lang → List (BindingEvent Ty)
  | .bind dst src | .assign dst src => src.bindingEvents ++ MemoryPlace.bindingWrites dst
  | .op dst _ args _ _ => args.bindingEvents ++ MemoryPlace.bindingWrites dst
  | .addWithOverflow _ dst flag lhs rhs =>
    lhs.bindingEvents ++ rhs.bindingEvents ++ MemoryPlace.bindingWrites dst ++ MemoryPlace.bindingWrites flag
  | .call _ dst args _ => args.flatMap (fun p => p.2.bindingEvents) ++ dst.toList.flatMap (fun d => MemoryPlace.bindingWrites d.2)
  | .beginLifetime _ => []
  | .endLifetime root => [.forget root]
  | .destructure (ty := ty) src bindings =>
    (if isCopy ty then MemoryRead.copy src else (MemoryRead.move src : MemoryRead Ty lang.literal ty)).bindingEvents ++
      bindings.flatMap fun binding => MemoryPlace.bindingWrites binding.2.2

private inductive BindingSource where
  | inherited | present | absent

private def BindingSource.demand (atBlock : BlockId) : BindingSource → List BindingRequirement
  | .inherited => [.need atBlock]
  | .present => []
  | .absent => [.impossible]

private def BindingSource.transfer (pred target : BlockId) : BindingSource → List BindingRequirement
  | .inherited => [.implies target pred]
  | .present => []
  | .absent => [.forbid target]

private def scanBindings {Ty : Type} [DecidableEq Ty] (id : BlockId) (root : PlaceId) (ty : Ty) :
    List (BindingEvent Ty) → BindingSource → BindingSource × List BindingRequirement
  | [], state => (state, [])
  | event :: rest, state =>
    match event with
    | .read place t =>
      let (out, demands) := scanBindings id root ty rest state
      (out, (if place = root ∧ t = ty then state.demand id else []) ++ demands)
    | .write place t => scanBindings id root ty rest
        (if place = root then (if t = ty then .present else .absent) else state)
    | .forget place => scanBindings id root ty rest (if place = root then .absent else state)

private def MemoryBlock.requirements {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (isCopy : Ty → Bool) (block : MemoryBlock lang) (root : PlaceId) (ty : Ty) : List BindingRequirement :=
  let scan := scanBindings block.id root ty
  let (bodyOut, bodyNeeds) := scan (block.params.reverse.flatMap (fun p => MemoryPlace.bindingWrites p.2) ++
    block.body.flatMap (fun op => op.instruction.bindingEvents isCopy)) .inherited
  let edgeNeeds := fun (out : BindingSource) (e : CFGEdge (Sigma (MemoryRead Ty lang.literal))) =>
    let (argOut, needs) := scan (e.arguments.flatMap fun p => p.2.bindingEvents) out
    needs ++ argOut.transfer block.id e.target
  bodyNeeds ++ match block.ending with
    | .ret arg => (scan (arg.toList.flatMap fun p => p.2.bindingEvents) bodyOut).2
    | .jump edge => edgeNeeds bodyOut edge
    | .branch test yes no =>
      let (out, testNeeds) := scan test.bindingEvents bodyOut
      testNeeds ++ edgeNeeds out yes ++ edgeNeeds out no
    | .trap .. | .invalid => []

/-- In every component with no incoming path from another component, use one block as
an empty starting environment. The function entry is always a start. For a disconnected
cycle the least block id makes the choice independent of storage order. -/
def cfgBindingStarts (nodes : List BlockId) (edges : List (BlockId × BlockId))
    (entry : BlockId) : List BlockId :=
  let fromEntry := reachGraph nodes edges none entry
  if nodes.all fromEntry.contains then [entry] else
  let reach := nodes.map fun id => (id, reachGraph nodes edges none id)
  let successors := fun id => (AList.lookup reach id).getD []
  nodes.filter fun id => id == entry ||
    (!fromEntry.contains id && reach.all fun (other, seen) =>
      !seen.contains id || ((successors id).contains other && decide (id.id ≤ other.id)))

def MemoryGraph.bindingStarts {Ty : Type} {lang : LoweringLanguage Ty}
    (graph : MemoryGraph lang) : List BlockId :=
  let blocks := graph.blocks.toList
  cfgBindingStarts (blocks.map Block.id)
    (blocks.flatMap fun b => b.ending.successors.map fun e => (b.id, e.target)) graph.entry

private def MemoryBlock.observedEvents {Ty : Type} {lang : LoweringLanguage Ty}
    (b : MemoryBlock lang) (isCopy : Ty → Bool) : List (BindingEvent Ty) :=
  b.body.flatMap (fun op => op.instruction.bindingEvents isCopy) ++
    (match b.ending with
     | .ret arg => arg.toList.flatMap (fun p => p.2.bindingEvents)
     | .branch test _ _ => test.bindingEvents
     | _ => []) ++
    b.ending.successors.flatMap (fun e => e.arguments.flatMap (fun p => p.2.bindingEvents))

private def MemoryGraph.readFacts {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (graph : MemoryGraph lang) (isCopy : Ty → Bool) : List (PlaceId × Ty) :=
  let events := graph.blocks.toList.flatMap fun b => MemoryBlock.observedEvents b isCopy
  (events.filterMap fun
    | .read root ty => some (root, ty)
    | _ => none).eraseDups

private def MemoryGraph.bindingRequirements {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (graph : MemoryGraph lang) (isCopy : Ty → Bool) (starts : List BlockId) (root : PlaceId) (ty : Ty) : List BindingRequirement :=
  starts.map BindingRequirement.forbid ++ graph.blocks.toList.flatMap fun b => MemoryBlock.requirements isCopy b root ty

/-- A finite certificate gives each typed local the list of blocks in which it is already
bound on arrival. Parameters are installed before the first instruction. The scan installs
virtual parameters in reverse order, and `VirtualParamsWF` makes their destination roots
distinct, so this order agrees with the writes in `WriteParams`. Each edge checks its own
argument reads and supplies every assumption of its target. -/
def MemoryGraph.DefinitelyBound {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (graph : MemoryGraph lang) (isCopy : Ty → Bool) : Prop :=
  ∀ fact ∈ graph.readFacts isCopy, ∃ incoming : List BlockId,
    ∀ r ∈ graph.bindingRequirements isCopy graph.bindingStarts fact.1 fact.2, r.Holds incoming

/-- Execute the binding events of a straight-line prefix. Reads check the most recent
write's type; a move or lifetime end removes exactly its root. -/
inductive BindingEvent.Run {Ty : Type} :
    (PlaceId → Option Ty) → List (BindingEvent Ty) → (PlaceId → Option Ty) → Prop where
  | nil (env) : Run env [] env
  | read {env out root ty rest} : env root = some ty → Run env rest out →
      Run env (.read root ty :: rest) out
  | write {env out root ty rest} :
      Run (fun r => if r = root then some ty else env r) rest out →
      Run env (.write root ty :: rest) out
  | forget {env out root rest} :
      Run (fun r => if r = root then none else env r) rest out →
      Run env (.forget root :: rest) out

theorem BindingEvent.Run.append {Ty : Type} {a b c : PlaceId → Option Ty} {xs ys}
    (left : Run a xs b) (right : Run b ys c) : Run a (xs ++ ys) c := by
  induction left with
  | nil => exact right
  | read bound _ ih => exact .read bound (ih right)
  | write _ ih => exact .write (ih right)
  | forget _ ih => exact .forget (ih right)

private theorem BindingEvent.Run.scan {Ty : Type} [DecidableEq Ty]
    {env out : PlaceId → Option Ty} {events} (run : Run env events out)
    (id : BlockId) (root : PlaceId) (ty : Ty) (source : BindingSource)
    (input : env root = some ty → source = .present) :
    (scanBindings id root ty events source).2 = [] ∧
      (out root = some ty → (scanBindings id root ty events source).1 = .present) := by
  induction run generalizing source with
  | nil => exact ⟨rfl, input⟩
  | @read env out r t rest found _ ih =>
    obtain ⟨empty, post⟩ := ih source input
    by_cases eq : r = root ∧ t = ty
    · obtain ⟨rfl, rfl⟩ := eq
      specialize input found
      subst source
      simpa [scanBindings, empty, BindingSource.demand] using post
    · simpa [scanBindings, eq, empty] using post
  | @write env out r t rest _ ih =>
    apply ih
    by_cases hr : r = root
    · subst r
      simp +contextual
    · simpa [hr, Ne.symm hr] using input
  | @forget env out r rest _ ih =>
    apply ih
    by_cases hr : r = root
    · subst r; simp
    · simpa [hr, Ne.symm hr] using input

/-- A single-block function with no block parameters can discharge all incoming
requirements with the empty certificate when its prefix and terminal reads run. -/
theorem MemoryGraph.definitelyBound_of_run {Ty : Type} [DecidableEq Ty]
    {lang : LoweringLanguage Ty} (isCopy : Ty → Bool) {block : MemoryBlock lang}
    (params : block.params = []) {env : PlaceId → Option Ty}
    (body : BindingEvent.Run (fun _ => none)
      (block.body.flatMap fun op => op.instruction.bindingEvents isCopy) env)
    (ending : match block.ending with
      | .ret value => ∃ out, BindingEvent.Run env (value.toList.flatMap fun a => a.2.bindingEvents) out
      | .trap .. | .invalid => True
      | _ => False) :
    MemoryGraph.DefinitelyBound (⟨block.id, #[block]⟩ : MemoryGraph lang) isCopy := by
  intro fact _
  refine ⟨[], ?_⟩
  intro r hr
  simp only [MemoryGraph.bindingRequirements, List.mem_append, List.mem_map,
    List.flatMap_cons, List.flatMap_nil, List.append_nil] at hr
  rcases hr with ⟨b, _, rfl⟩ | member
  · simp [BindingRequirement.Holds]
  · unfold MemoryBlock.requirements at member
    simp only [params, List.reverse_nil, List.flatMap_nil, List.nil_append] at member
    obtain ⟨empty, post⟩ := body.scan block.id fact.1 fact.2 .inherited (by simp)
    simp only [empty, List.nil_append] at member
    cases h : block.ending with
    | ret arg =>
      rw [h] at ending member
      obtain ⟨_, run⟩ := ending
      have := (run.scan block.id fact.1 fact.2 _ post).1
      dsimp only at member
      rw [this] at member; cases member
    | trap | invalid => rw [h] at member; cases member
    | jump | branch => rw [h] at ending; exact ending.elim

def MemoryGraph.checkDefinitelyBound {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (graph : MemoryGraph lang) (isCopy : Ty → Bool) : Bool :=
  let starts := graph.bindingStarts
  (graph.readFacts isCopy).all fun fact => !(bindingClosure (graph.bindingRequirements isCopy starts fact.1 fact.2)).contains .failure

theorem MemoryGraph.checkDefinitelyBound_iff {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (graph : MemoryGraph lang) (isCopy : Ty → Bool) :
    graph.checkDefinitelyBound isCopy = true ↔ graph.DefinitelyBound isCopy := by
  simp only [checkDefinitelyBound, DefinitelyBound, List.all_eq_true, Bool.not_eq_true',
    List.contains_eq_mem, decide_eq_false_iff_not, bindingClosure_iff]

/-- Redirect control-flow edges without changing any operand of a terminator. -/
def Terminator.redirect {A C : Type} (f : BlockId → BlockId) : Terminator A C → Terminator A C
  | .jump e => .jump {e with target := f e.target}
  | .branch t l r => .branch t {l with target := f l.target} {r with target := f r.target}
  | .ret r => .ret r
  | .trap k o => .trap k o
  | .invalid => .invalid

/-- The least set of typed incoming demands at a block, before its parameters are bound. -/
def MemoryGraph.incomingBindings {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (graph : MemoryGraph lang) (isCopy : Ty → Bool) (block : BlockId) : List (PlaceId × Ty) :=
  (graph.readFacts isCopy).filter fun fact =>
    (bindingClosure (graph.bindingRequirements isCopy graph.bindingStarts fact.1 fact.2)).contains (.block block)

/-- The availability of one typed root after a prefix, and the justification of
every read of that fact in the prefix. -/
def BindingEvent.scanFact {Ty : Type} [DecidableEq Ty] (root : PlaceId) (ty : Ty) :
    List (BindingEvent Ty) → Prop → Prop × Prop
  | [], available => (available, True)
  | .read r t :: rest, available =>
    let (out, ready) := scanFact root ty rest available
    (out, ((r = root ∧ t = ty) → available) ∧ ready)
  | .write r t :: rest, available =>
    scanFact root ty rest (if r = root then t = ty else available)
  | .forget r :: rest, available =>
    scanFact root ty rest (if r = root then False else available)

/-- Abstract execution of a binding prefix. The abstract environment records only
whether a particular root is bound at a particular type. -/
def BindingEvent.after {Ty : Type} [DecidableEq Ty] (incoming : PlaceId → Ty → Prop)
    (events : List (BindingEvent Ty)) (root : PlaceId) (ty : Ty) : Prop :=
  (scanFact root ty events (incoming root ty)).1

def BindingEvent.Ready {Ty : Type} [DecidableEq Ty] (incoming : PlaceId → Ty → Prop)
    (events : List (BindingEvent Ty)) : Prop :=
  ∀ root ty, (scanFact root ty events (incoming root ty)).2

/-- One binding event sequence for each possible ending, with its optional CFG
successor. Opposite arms of a branch have independent edge argument evaluations. -/
def MemoryBlock.bindingRoutes {Ty : Type} {lang : LoweringLanguage Ty}
    (block : MemoryBlock lang) (isCopy : Ty → Bool) : List (List (BindingEvent Ty) × Option BlockId) :=
  let body := block.params.reverse.flatMap (fun p => MemoryPlace.bindingWrites p.2) ++
    block.body.flatMap (fun op => op.instruction.bindingEvents isCopy)
  let args := fun (e : CFGEdge (Sigma (MemoryRead Ty lang.literal))) =>
    e.arguments.flatMap fun p => p.2.bindingEvents
  match block.ending with
  | .ret arg => [(body ++ arg.toList.flatMap (fun p => p.2.bindingEvents), none)]
  | .jump e => [(body ++ args e, some e.target)]
  | .branch test yes no =>
    [((body ++ test.bindingEvents) ++ args yes, some yes.target),
     ((body ++ test.bindingEvents) ++ args no, some no.target)]
  | .trap .. | .invalid => [(body, none)]

theorem BindingEvent.scanFact_append {Ty : Type} [DecidableEq Ty] (root : PlaceId) (ty : Ty)
    (xs ys : List (BindingEvent Ty)) (incoming : Prop) :
    scanFact root ty (xs ++ ys) incoming =
      let a := scanFact root ty xs incoming
      let b := scanFact root ty ys a.1
      (b.1, a.2 ∧ b.2) := by
  induction xs generalizing incoming with
  | nil => simp [scanFact]
  | cons x xs ih =>
    cases x <;> simp [scanFact, ih, and_assoc]

theorem BindingEvent.ready_append {Ty : Type} [DecidableEq Ty] (incoming : PlaceId → Ty → Prop)
    (xs ys : List (BindingEvent Ty)) :
    Ready incoming (xs ++ ys) ↔ Ready incoming xs ∧ Ready (after incoming xs) ys := by
  simp only [Ready, after, scanFact_append, forall_and]

theorem BindingEvent.after_append {Ty : Type} [DecidableEq Ty] (incoming : PlaceId → Ty → Prop)
    (xs ys : List (BindingEvent Ty)) : after incoming (xs ++ ys) = after (after incoming xs) ys := by
  funext r ty
  simp only [after, scanFact_append]

private def BindingSource.available (bs : List BlockId) (id : BlockId) : BindingSource → Prop
  | .inherited => id ∈ bs
  | .absent => False
  | .present => True

private theorem BindingSource.demand_holds (s : BindingSource) (bs : List BlockId) (id : BlockId) :
    (∀ r ∈ s.demand id, r.Holds bs) ↔ s.available bs id := by
  cases s <;> simp [BindingSource.demand, BindingRequirement.Holds, BindingSource.available]

private theorem BindingSource.transfer_holds (s : BindingSource) (bs : List BlockId) (id to : BlockId) :
    (∀ r ∈ s.transfer id to, r.Holds bs) ↔ (to ∈ bs → s.available bs id) := by
  cases s <;> simp [BindingSource.transfer, BindingRequirement.Holds, BindingSource.available]

private theorem scanFact_requirements {Ty : Type} [DecidableEq Ty] (bs : List BlockId) (id root ty)
    (es : List (BindingEvent Ty)) (src : BindingSource) :
    BindingEvent.scanFact root ty es (src.available bs id) =
      let out := scanBindings id root ty es src
      (out.1.available bs id, ∀ req ∈ out.2, req.Holds bs) := by
  induction es generalizing src with
  | nil => simp [BindingEvent.scanFact, scanBindings]
  | cons event es ih =>
    cases event with
    | read r t =>
      by_cases matchFact : r = root ∧ t = ty <;>
        simp [BindingEvent.scanFact, scanBindings, ih, matchFact, -List.mem_append, List.forall_mem_append, BindingSource.demand_holds]
    | write r t =>
      by_cases hr : r = root <;> by_cases ht : t = ty <;>
        simpa [BindingEvent.scanFact, scanBindings, hr, ht, BindingSource.available] using
          ih (if r = root then (if t = ty then .present else .absent) else src)
    | forget r =>
      by_cases hr : r = root <;>
        simpa [BindingEvent.scanFact, scanBindings, hr, BindingSource.available] using
          ih (if r = root then .absent else src)

theorem BindingEvent.ready_of_no_read {Ty : Type} [DecidableEq Ty] (root : PlaceId) (ty : Ty)
    {es : List (BindingEvent Ty)} (h : BindingEvent.read root ty ∉ es) (incoming : Prop) :
    (scanFact root ty es incoming).2 := by
  induction es generalizing incoming with
  | nil => trivial
  | cons e es ih =>
    simp only [List.mem_cons, not_or] at h
    cases e with
    | read r t =>
      exact ⟨fun ⟨hr, ht⟩ => False.elim (h.1 (hr ▸ ht ▸ rfl)), ih h.2 incoming⟩
    | write | forget => exact ih h.2 _

private theorem blockRules_route {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (b : MemoryBlock lang) (isCopy : Ty → Bool) (bs : List BlockId) (root : PlaceId) (ty : Ty)
    (ok : ∀ r ∈ MemoryBlock.requirements isCopy b root ty, r.Holds bs)
    {es target} (route : (es, target) ∈ MemoryBlock.bindingRoutes b isCopy) :
    let scan := BindingEvent.scanFact root ty es (b.id ∈ bs)
    scan.2 ∧ ∀ dst, target = some dst → dst ∈ bs → scan.1 := by
  let body := b.params.reverse.flatMap (fun p => MemoryPlace.bindingWrites p.2) ++
    b.body.flatMap (fun op => op.instruction.bindingEvents isCopy)
  let bodyScan := scanBindings b.id root ty body .inherited
  have scanned : BindingEvent.scanFact root ty body (b.id ∈ bs) =
      (bodyScan.1.available bs b.id, ∀ req ∈ bodyScan.2, req.Holds bs) :=
    scanFact_requirements bs b.id root ty body .inherited
  let result (scan : Prop × Prop) (target : Option BlockId) := scan.2 ∧ ∀ dst, target = some dst → dst ∈ bs → scan.1
  unfold MemoryBlock.requirements at ok
  dsimp only at ok
  cases e : b.ending <;>
    simp only [MemoryBlock.bindingRoutes, e, List.mem_cons, List.not_mem_nil, or_false] at route <;>
    rw [e] at ok
  case ret arg =>
    cases route
    change result (BindingEvent.scanFact root ty (body ++ _) (b.id ∈ bs)) _
    simp only [result, BindingEvent.scanFact_append, scanned, scanFact_requirements, List.forall_mem_append] at *
    exact ⟨ok, fun _ => nofun⟩
  case jump edge =>
    cases route
    change result (BindingEvent.scanFact root ty (body ++ _) (b.id ∈ bs)) _
    simp only [result, BindingEvent.scanFact_append, scanned, scanFact_requirements, List.forall_mem_append,
      BindingSource.transfer_holds] at *
    exact ⟨⟨ok.1, ok.2.1⟩, fun _ eq => (Option.some.inj eq) ▸ ok.2.2⟩
  case branch test yes no =>
    rcases route with eq | eq <;> cases eq <;>
      change result (BindingEvent.scanFact root ty ((body ++ test.bindingEvents) ++ _) (b.id ∈ bs)) _ <;>
      simp only [result, BindingEvent.scanFact_append, scanned, scanFact_requirements, List.forall_mem_append,
        BindingSource.transfer_holds] at *
    · exact ⟨⟨⟨ok.1, ok.2.1.1⟩, ok.2.1.2.1⟩, fun _ eq => (Option.some.inj eq) ▸ ok.2.1.2.2⟩
    · exact ⟨⟨⟨ok.1, ok.2.1.1⟩, ok.2.2.1⟩, fun _ eq => (Option.some.inj eq) ▸ ok.2.2.2⟩
  case trap | invalid =>
    cases route
    exact ⟨(scanned ▸ show ∀ req ∈ bodyScan.2, req.Holds bs from fun req h => ok req (List.mem_append_left _ h)), fun _ => nofun⟩

private theorem observed_read_of_route {Ty : Type} {lang : LoweringLanguage Ty}
    (b : MemoryBlock lang) (isCopy : Ty → Bool) {root : PlaceId} {ty : Ty} {es target}
    (route : (es, target) ∈ MemoryBlock.bindingRoutes b isCopy) (event : BindingEvent.read root ty ∈ es) :
    BindingEvent.read root ty ∈ MemoryBlock.observedEvents b isCopy := by
  have noParamRead : BindingEvent.read root ty ∉ b.params.reverse.flatMap (fun p => MemoryPlace.bindingWrites p.2) := by
    intro h
    obtain ⟨⟨_, ⟨p, cls⟩⟩, _, member⟩ := List.mem_flatMap.mp h
    cases cls <;> simp [MemoryPlace.bindingWrites, virtualEvents] at member
  cases e : b.ending <;>
    simp only [MemoryBlock.bindingRoutes, e, List.mem_cons, List.not_mem_nil, or_false] at route
  all_goals first | rcases route with (eq | eq) <;> cases eq | cases route
  all_goals simp only [MemoryBlock.observedEvents, e, Terminator.successors, List.flatMap_cons,
    List.flatMap_nil, List.append_nil, List.mem_append, noParamRead,
    false_or] at *
  all_goals first | exact event | exact event.imp id Or.inl | exact event.imp id Or.inr

theorem MemoryGraph.DefinitelyBound.start_empty {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    {graph : MemoryGraph lang} {isCopy : Ty → Bool} (wf : graph.DefinitelyBound isCopy)
    {b : BlockId} (start : b ∈ graph.bindingStarts) : graph.incomingBindings isCopy b = [] := by
  apply List.eq_nil_iff_forall_not_mem.mpr
  intro fact h
  obtain ⟨factRead, atBlock⟩ := List.mem_filter.mp h
  let reqs := graph.bindingRequirements isCopy graph.bindingStarts fact.1 fact.2
  have canonical := bindingBlocks_holds reqs ((bindingClosure_iff reqs).mpr (wf fact factRead))
  have forbids : BindingRequirement.forbid b ∈ reqs := List.mem_append_left _ (List.mem_map_of_mem start)
  exact canonical _ forbids (bindingBlocks_mem.mpr (List.contains_iff_mem.mp atBlock))

theorem MemoryGraph.DefinitelyBound.route {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    {graph : MemoryGraph lang} {isCopy : Ty → Bool} (h : graph.DefinitelyBound isCopy)
    {b : MemoryBlock lang} (hb : b ∈ graph.blocks.toList) {es target}
    (hr : (es, target) ∈ MemoryBlock.bindingRoutes b isCopy) :
    let incoming := fun r t => (r,t) ∈ graph.incomingBindings isCopy b.id
    BindingEvent.Ready incoming es ∧ ∀ dst, target = some dst → ∀ r t,
      (r,t) ∈ graph.incomingBindings isCopy dst → BindingEvent.after incoming es r t := by
  let incoming := fun r t => (r,t) ∈ graph.incomingBindings isCopy b.id
  have evaluated (r t) (seen : (r,t) ∈ graph.readFacts isCopy) :
      (BindingEvent.scanFact r t es (incoming r t)).2 ∧
        ∀ dst, target = some dst → (r,t) ∈ graph.incomingBindings isCopy dst → BindingEvent.after incoming es r t := by
    let reqs := graph.bindingRequirements isCopy graph.bindingStarts r t
    let cert := bindingBlocks reqs
    have canonical := bindingBlocks_holds reqs ((bindingClosure_iff reqs).mpr (h (r,t) seen))
    have atBlock (id : BlockId) : (r,t) ∈ graph.incomingBindings isCopy id ↔ id ∈ cert := by
      simp [MemoryGraph.incomingBindings, seen, cert, reqs, bindingBlocks_mem, List.contains_eq_mem]
    have fromBlock := blockRules_route b isCopy cert r t (fun req hreq =>
      canonical _ (List.mem_append_right _ (List.mem_flatMap.mpr ⟨b, hb, hreq⟩))) hr
    have eq : incoming r t = (b.id ∈ cert) := propext (atBlock _)
    dsimp only [BindingEvent.after]
    rw [eq]
    exact ⟨fromBlock.1, fun dst next atTarget => fromBlock.2 dst next ((atBlock _).mp atTarget)⟩
  constructor
  · intro r t
    by_cases read : BindingEvent.read r t ∈ es
    · have seen := observed_read_of_route b isCopy hr read
      have obs : BindingEvent.read r t ∈ graph.blocks.toList.flatMap (fun b => MemoryBlock.observedEvents b isCopy) := List.mem_flatMap.mpr ⟨b, hb, seen⟩
      apply (evaluated r t ?_).1
      apply List.mem_eraseDups.mpr
      exact List.mem_filterMap.mpr ⟨.read r t, obs, rfl⟩
    · exact BindingEvent.ready_of_no_read _ _ read _
  · intro dst ht r t atTarget
    exact (evaluated r t (List.mem_filter.mp atTarget).1).2 dst ht atTarget

private abbrev VirtualReadIn {Ty : Type} (r : PlaceId) (t : Ty) (places : List (Sigma (MemoryPlace Ty))) : Prop :=
  ∃ p : MemoryPlace Ty t, ⟨t, p⟩ ∈ places ∧ p.storage = .virtual ∧ p.logical.root = r

private theorem VirtualReadIn.mono {Ty : Type} {r : PlaceId} {t : Ty} {a b : List (Sigma (MemoryPlace Ty))}
    (h : VirtualReadIn r t a) (subset : ∀ p ∈ a, p ∈ b) : VirtualReadIn r t b := by
  obtain ⟨p, hp, cls, eq⟩ := h
  exact ⟨p, subset _ hp, cls, eq⟩

private theorem MemoryRead.virtualReadIn {Ty : Type} {Lit : Ty → Type} {ty} (read : MemoryRead Ty Lit ty)
    {r t} (h : BindingEvent.read r t ∈ read.bindingEvents) : VirtualReadIn r t read.promotionPlaces := by
  cases read with
  | literal => cases h
  | copy p | move p =>
    obtain ⟨logical, cls⟩ := p
    cases cls <;> simp [MemoryRead.bindingEvents, virtualEvents] at h
    obtain ⟨rfl, rfl⟩ := h
    exact ⟨_, .head _, rfl, rfl⟩

private theorem Args.virtualReadIn {Ty : Type} {Lit : Ty → Type} {tys}
    (args : Args (MemoryRead Ty Lit) tys) {r t} (h : BindingEvent.read r t ∈ args.bindingEvents) :
    VirtualReadIn r t args.promotionPlaces := by
  induction args with
  | nil => cases h
  | cons read rest ih =>
    rcases List.mem_append.mp h with first | later
    · exact (read.virtualReadIn first).mono fun _ hm => List.mem_append_left _ hm
    · exact (ih later).mono fun _ hm => List.mem_append_right _ hm

private theorem noRead_MemoryPlace.bindingWrites {Ty : Type} {ty} (p : MemoryPlace Ty ty) (r t) :
    BindingEvent.read r t ∉ MemoryPlace.bindingWrites p := by
  obtain ⟨logical, cls⟩ := p
  cases cls <;> simp [MemoryPlace.bindingWrites, virtualEvents]

private theorem MemoryInst.virtualReadIn {Ty : Type} {lang : LoweringLanguage Ty} (i : MemoryInst lang) (isCopy : Ty → Bool)
    {r t} (h : BindingEvent.read r t ∈ i.bindingEvents isCopy) : VirtualReadIn r t i.promotionPlaces := by
  cases i <;> simp only [MemoryInst.bindingEvents, MemoryInst.promotionPlaces, List.mem_append,
    noRead_MemoryPlace.bindingWrites, or_false, List.mem_flatMap] at *
  case bind d read | assign d read =>
    exact (read.virtualReadIn h).mono fun _ h => .tail _ h
  case op d _ args _ _ =>
    exact (args.virtualReadIn h).mono fun _ h => .tail _ (List.mem_append_left _ h)
  case addWithOverflow _ d f lhs rhs =>
    rcases h with hl | hr
    · exact (lhs.virtualReadIn hl).mono fun _ x => .tail _ (.tail _ (List.mem_append_left _ x))
    · exact (rhs.virtualReadIn hr).mono fun _ x => .tail _ (.tail _ (List.mem_append_right _ x))
  case beginLifetime => cases h
  case endLifetime => simp at h
  case destructure ty src bindings =>
    rcases h with read | ⟨_, _, bad⟩
    · have hh := MemoryRead.virtualReadIn _ read
      split at hh <;> exact hh.mono fun _ x => List.mem_cons.mpr (.inl (List.mem_singleton.mp x))
    · exact bad.elim
  case call fn dst args checks =>
    rcases h with ⟨arg, ha, ev⟩ | ⟨_, _, bad⟩
    · exact (arg.2.virtualReadIn ev).mono fun _ x => List.mem_append_right _ (List.mem_flatMap.mpr ⟨_, ha, x⟩)
    · exact bad.elim

/-- A slot allocated by the binding analysis has a source occurrence at its exact
type. This ties the certificate to the formation check on classified places. -/
theorem MemoryGraph.incomingBindings_source {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    {g : MemoryGraph lang} {isCopy : Ty → Bool} {id r t} (h : (r,t) ∈ g.incomingBindings isCopy id) :
    ∃ b ∈ g.blocks.toList, ∃ p : MemoryPlace Ty t,
      ⟨t,p⟩ ∈ MemoryBlock.promotionPlaces b ∧ p.storage = .virtual ∧ p.logical.root = r := by
  have read := List.mem_eraseDups.mp (List.mem_filter.mp h).1
  obtain ⟨event, he, eq⟩ := List.mem_filterMap.mp read
  cases event <;> cases eq
  obtain ⟨b, hb, he⟩ := List.mem_flatMap.mp he
  refine ⟨b, hb, ?_⟩
  rcases List.mem_append.mp he with inBlock | edge
  · rcases List.mem_append.mp inBlock with body | term
    · obtain ⟨op, hop, hread⟩ := List.mem_flatMap.mp body
      exact (op.instruction.virtualReadIn isCopy hread).mono fun _ hp =>
        List.mem_append_left _ (List.mem_append_right _ (List.mem_flatMap.mpr ⟨op, hop, hp⟩))
    · apply VirtualReadIn.mono (b := MemoryBlock.promotionPlaces b) (a := b.ending.promotionPlaces) (subset := fun _ hm => List.mem_append_right _ hm)
      cases e : b.ending <;> simp only [e] at term
      case ret a =>
        obtain ⟨arg, ha, ev⟩ := List.mem_flatMap.mp term
        exact (arg.2.virtualReadIn ev).mono fun _ hm => List.mem_flatMap.mpr ⟨_, ha, hm⟩
      case branch test yes no => exact (test.virtualReadIn term).mono fun _ hm => List.mem_append_left _ hm
      all_goals cases term
  · obtain ⟨e, he, args⟩ := List.mem_flatMap.mp edge
    obtain ⟨p, hp, ev⟩ := List.mem_flatMap.mp args
    apply (p.2.virtualReadIn ev).mono
    intro _ hm
    apply List.mem_append_right
    cases hEnd : b.ending <;> simp [hEnd, Terminator.successors] at he
    case jump e' =>
      cases he
      exact List.mem_flatMap.mpr ⟨p, hp, hm⟩
    case branch test yes no =>
      apply List.mem_append_right
      rcases he with rfl | rfl
      · exact List.mem_flatMap.mpr ⟨p, List.mem_append_left _ hp, hm⟩
      · exact List.mem_flatMap.mpr ⟨p, List.mem_append_right _ hp, hm⟩

theorem MemoryGraph.incomingBindings_nodup {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (g : MemoryGraph lang) (isCopy : Ty → Bool) (id : BlockId) : (g.incomingBindings isCopy id).Nodup := by
  exact List.filter_sublist.nodup (eraseDups_nodup _)

private def BindingRequirement.rename (f : BlockId → BlockId) : BindingRequirement → BindingRequirement
  | .need b => .need (f b)
  | .forbid b => .forbid (f b)
  | .implies b p => .implies (f b) (f p)
  | .impossible => .impossible

private theorem scanBindings_rename {Ty : Type} [DecidableEq Ty] (f : BlockId → BlockId)
    (id root ty) (es : List (BindingEvent Ty)) (state) :
    scanBindings (f id) root ty es state =
      let (out, needs) := scanBindings id root ty es state
      (out, needs.map (BindingRequirement.rename f)) := by
  induction es generalizing state with
  | nil => rfl
  | cons e es ih =>
    cases e with
    | write | forget => simp only [scanBindings, ih]
    | read place t =>
      simp only [scanBindings, ih]
      generalize scanBindings id root ty es state = result
      rcases result with ⟨out, reqs⟩
      split <;> cases state <;> simp [BindingSource.demand, BindingRequirement.rename]

private theorem transfer_rename (f : BlockId → BlockId) (b e) (s : BindingSource) :
    s.transfer (f b) (f e) = (s.transfer b e).map (BindingRequirement.rename f) := by
  cases s <;> rfl

/-- A block projection transports binding whenever the heads have the same parameter
writes, their bodies induce the same ordered events, and their control edges project.
Lifetime placement may insert instructions whose binding-event list is empty. -/
structure MemoryGraph.BindingProjection {Ty : Type} {lang : LoweringLanguage Ty}
    (isCopy : Ty → Bool) (f : BlockId → BlockId) (src dst : MemoryGraph lang) : Prop where
  starts : ∀ id ∈ dst.bindingStarts, f id ∈ src.bindingStarts
  blocks : ∀ b ∈ dst.blocks.toList, ∃ a ∈ src.blocks.toList,
    a.id = f b.id ∧ a.params = b.params ∧
    a.body.flatMap (fun op => op.instruction.bindingEvents isCopy) =
      b.body.flatMap (fun op => op.instruction.bindingEvents isCopy) ∧
    a.ending = b.ending.redirect f

private theorem block_requirements_rename {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    {a b : MemoryBlock lang} {f : BlockId → BlockId} {isCopy : Ty → Bool}
    (id : a.id = f b.id) (params : a.params = b.params)
    (body : a.body.flatMap (fun op => op.instruction.bindingEvents isCopy) =
      b.body.flatMap (fun op => op.instruction.bindingEvents isCopy))
    (term : a.ending = b.ending.redirect f) (root ty) :
    MemoryBlock.requirements isCopy a root ty =
      (MemoryBlock.requirements isCopy b root ty).map (BindingRequirement.rename f) := by
  unfold MemoryBlock.requirements
  simp only [id, params, body, term, scanBindings_rename]
  generalize scanBindings b.id root ty (b.params.reverse.flatMap _ ++ b.body.flatMap _) .inherited = res
  obtain ⟨out, needs⟩ := res
  cases b.ending <;> simp only [Terminator.redirect, transfer_rename, List.map_append]
  all_goals rfl

private theorem block_observed_eq {Ty : Type} {lang : LoweringLanguage Ty}
    {a b : MemoryBlock lang} {f : BlockId → BlockId} {isCopy : Ty → Bool}
    (body : a.body.flatMap (fun op => op.instruction.bindingEvents isCopy) =
      b.body.flatMap (fun op => op.instruction.bindingEvents isCopy))
    (term : a.ending = b.ending.redirect f) :
    MemoryBlock.observedEvents a isCopy = MemoryBlock.observedEvents b isCopy := by
  simp only [MemoryBlock.observedEvents, body, term]
  cases b.ending <;> rfl

private def BindingRequirement.ids : BindingRequirement → List BlockId
  | .need b | .forbid b => [b]
  | .implies b p => [b,p]
  | .impossible => []

theorem MemoryGraph.BindingProjection.definitelyBound {Ty : Type} [DecidableEq Ty]
    {lang : LoweringLanguage Ty} {src dst : MemoryGraph lang} {f : BlockId → BlockId} {isCopy}
    (cover : BindingProjection isCopy f src dst) (bound : src.DefinitelyBound isCopy) :
    dst.DefinitelyBound isCopy := by
  intro fact observed
  have sourceRead : fact ∈ src.readFacts isCopy := by
    unfold readFacts at observed ⊢
    obtain ⟨ev, events, selected⟩ := List.mem_filterMap.mp (List.mem_eraseDups.mp observed)
    obtain ⟨b, hb, member⟩ := List.mem_flatMap.mp events
    obtain ⟨a, ha, _, _, body, ending⟩ := cover.blocks b hb
    exact List.mem_eraseDups.mpr (List.mem_filterMap.mpr ⟨ev,
      List.mem_flatMap.mpr ⟨a, ha, block_observed_eq body ending ▸ member⟩, selected⟩)
  obtain ⟨incoming, good⟩ := bound fact sourceRead
  let reqs := dst.bindingRequirements isCopy dst.bindingStarts fact.1 fact.2
  let pulled := (reqs.flatMap BindingRequirement.ids).filter (fun b => incoming.contains (f b))
  refine ⟨pulled, fun req hr => ?_⟩
  have transport : req.rename f ∈ src.bindingRequirements isCopy src.bindingStarts fact.1 fact.2 := by
    rcases List.mem_append.mp hr with start | blk
    · obtain ⟨id, hs, rfl⟩ := List.mem_map.mp start
      exact List.mem_append_left _ (List.mem_map_of_mem (f := BindingRequirement.forbid) (cover.starts id hs))
    · obtain ⟨b, hb, r⟩ := List.mem_flatMap.mp blk
      obtain ⟨a, ha, id, params, body, ending⟩ := cover.blocks b hb
      apply List.mem_append_right _ (List.mem_flatMap.mpr ⟨a, ha, ?_⟩)
      rw [block_requirements_rename id params body ending]
      exact List.mem_map_of_mem r
  have holds := good _ transport
  have member {b} (used : b ∈ req.ids) : b ∈ pulled ↔ f b ∈ incoming := by
    simp only [pulled, List.mem_filter, List.contains_iff_mem, List.mem_flatMap]
    exact and_iff_right ⟨req, hr, used⟩
  cases req with
  | need id => exact (member (.head _)).mpr holds
  | forbid id => exact fun h => holds ((member (.head _)).mp h)
  | implies id pred => exact fun h => (member (.tail _ (.head _))).mpr (holds ((member (.head _)).mp h))
  | impossible => exact holds

/-- Definite binding is checked independently in each function, including its dead code. -/
def Memory.DefinitelyBound {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (memory : Memory lang profile) : Prop :=
  letI := language.typeDecidableEq
  ∀ fn ∈ memory.functions, MemoryGraph.DefinitelyBound fn.2.2 language.operands.isCopy

def Memory.checkDefinitelyBound {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (memory : Memory lang profile) : Bool :=
  letI := language.typeDecidableEq
  memory.functions.all fun fn => MemoryGraph.checkDefinitelyBound fn.2.2 language.operands.isCopy

theorem Memory.checkDefinitelyBound_iff {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (memory : Memory lang profile) : memory.checkDefinitelyBound (language := language) = true ↔ memory.DefinitelyBound (language := language) := by
  simp only [checkDefinitelyBound, DefinitelyBound, List.all_eq_true, MemoryGraph.checkDefinitelyBound_iff]

/-- Virtual local renaming map from Memory `PlaceId`s to their current SSA read image. -/
abbrev LegacySSAEnv (Ty : Type) (lang : LoweringLanguage Ty) :=
  PlaceId → Option (Sigma (LegacySSARead Ty lang.literal))

def LegacySSAEnv.empty {Ty : Type} {lang : LoweringLanguage Ty} : LegacySSAEnv Ty lang :=
  fun _ => none

def LegacySSAEnv.set {Ty : Type} {lang : LoweringLanguage Ty}
    (env : LegacySSAEnv Ty lang) (root : PlaceId) (val : Sigma (LegacySSARead Ty lang.literal)) :
    LegacySSAEnv Ty lang :=
  fun p => if p = root then some val else env p

/-- Parallel update of virtual local bindings from Memory block parameters and their
corresponding SSA reads. Materialized parameters do not enter the virtual renaming. -/
def LegacySSAEnv.bindParams {Ty : Type} {lang : LoweringLanguage Ty}
    (base : LegacySSAEnv Ty lang) :
    List (Sigma (MemoryPlace Ty)) → List (Sigma (LegacySSARead Ty lang.literal)) → LegacySSAEnv Ty lang
  | [], _ => base
  | _, [] => base
  | ⟨_, mParam⟩ :: mRest, sArg :: sRest =>
    let rest := LegacySSAEnv.bindParams base mRest sRest
    match mParam.storage with
    | .virtual => rest.set mParam.logical.root sArg
    | .materialized => rest

/-- Every instruction in a read-preparation prefix is an `LegacySSAInst.load`. -/
def LegacyAllLoads {Ty : Type} {lang : LoweringLanguage Ty} :
    List (LocatedOp (LegacySSAInst lang)) → Prop
  | [] => True
  | op :: rest =>
    (∃ (ty : Ty) (dst : LegacySSAValue Ty ty) (src : Place Ty ty), op.instruction = .load dst src) ∧
      LegacyAllLoads rest

/-- `sRead` is the SSA image of Memory operand `mRead` under virtual renaming `env` and
preceding operand loads `opLoads`:
- a literal maps to the exact same literal;
- a virtual read (`path = []`) resolves through `env` at its root with the exact type;
- a materialized read resolves to an SSA value loaded from its exact logical place in `opLoads`. -/
def LegacyReadImage {Ty : Type} {lang : LoweringLanguage Ty}
    (env : LegacySSAEnv Ty lang) (opLoads : List (LocatedOp (LegacySSAInst lang)))
    {ty : Ty} (mRead : MemoryRead Ty lang.literal ty) (sRead : LegacySSARead Ty lang.literal ty) : Prop :=
  match mRead with
  | .literal lit => sRead = .literal lit
  | .copy place | .move place =>
    match place.storage with
    | .virtual => place.logical.path = [] ∧ env place.logical.root = some ⟨ty, sRead⟩
    | .materialized =>
      ∃ v, sRead = .value v ∧ ∃ lo ∈ opLoads, lo.instruction = .load v place.logical

/-- Pointwise lift of `LegacyReadImage` to typed operator argument lists. -/
inductive LegacyArgsImage {Ty : Type} {lang : LoweringLanguage Ty}
    (env : LegacySSAEnv Ty lang) (opLoads : List (LocatedOp (LegacySSAInst lang))) :
    {types : List Ty} → Args (MemoryRead Ty lang.literal) types →
    Args (LegacySSARead Ty lang.literal) types → Prop where
  | nil : LegacyArgsImage env opLoads .nil .nil
  | cons {ty : Ty} {types : List Ty}
      {mArg : MemoryRead Ty lang.literal ty} {sArg : LegacySSARead Ty lang.literal ty}
      {mRest : Args (MemoryRead Ty lang.literal) types}
      {sRest : Args (LegacySSARead Ty lang.literal) types} :
      LegacyReadImage env opLoads mArg sArg →
      LegacyArgsImage env opLoads mRest sRest →
      LegacyArgsImage env opLoads (.cons mArg mRest) (.cons sArg sRest)

/-- Pointwise lift of `LegacyReadImage` to sigma-typed operand lists (calls and CFG edges). -/
inductive LegacyOperandsImage {Ty : Type} {lang : LoweringLanguage Ty}
    (env : LegacySSAEnv Ty lang) (opLoads : List (LocatedOp (LegacySSAInst lang))) :
    List (Sigma (MemoryRead Ty lang.literal)) →
    List (Sigma (LegacySSARead Ty lang.literal)) → Prop where
  | nil : LegacyOperandsImage env opLoads [] []
  | cons {ty : Ty}
      {mArg : MemoryRead Ty lang.literal ty} {sArg : LegacySSARead Ty lang.literal ty}
      {mRest : List (Sigma (MemoryRead Ty lang.literal))}
      {sRest : List (Sigma (LegacySSARead Ty lang.literal))} :
      LegacyReadImage env opLoads mArg sArg →
      LegacyOperandsImage env opLoads mRest sRest →
      LegacyOperandsImage env opLoads (⟨ty, mArg⟩ :: mRest) (⟨ty, sArg⟩ :: sRest)

/-- The materialized source of a read, when the operand needs a load. -/
def MemoryRead.loadSource {Ty : Type} {Lit : Ty → Type} {ty : Ty} :
    MemoryRead Ty Lit ty → Option (Place Ty ty)
  | .literal _ => none
  | .copy p | .move p => if p.storage = .materialized then some p.logical else none

/-- Read preparations consume operands in evaluation order. Each physical occurrence
consumes one load with its exact source and result. Direct reads consume no instructions.
The origin of a preparation is tracked separately by module origin preservation. -/
inductive LegacyOperandLoads {Ty : Type} {lang : LoweringLanguage Ty} (env : LegacySSAEnv Ty lang) :
    List (Sigma (MemoryRead Ty lang.literal)) → List (Sigma (LegacySSARead Ty lang.literal)) →
    List (LocatedOp (LegacySSAInst lang)) → Prop where
  | nil : LegacyOperandLoads env [] [] []
  | direct {ty} {m : MemoryRead Ty lang.literal ty} {s : LegacySSARead Ty lang.literal ty}
      {ms ss loads} : LegacyReadImage env [] m s → LegacyOperandLoads env ms ss loads →
      LegacyOperandLoads env (⟨ty, m⟩ :: ms) (⟨ty, s⟩ :: ss) loads
  | load {ty} {m : MemoryRead Ty lang.literal ty} {p : Place Ty ty} {v : LegacySSAValue Ty ty}
      {origin ms ss loads} : m.loadSource = some p → LegacyOperandLoads env ms ss loads →
      LegacyOperandLoads env (⟨ty, m⟩ :: ms) (⟨ty, .value v⟩ :: ss) (⟨origin, .load v p⟩ :: loads)

def Args.memoryReads {Ty : Type} {Lit : Ty → Type} :
    {tys : List Ty} → Args (MemoryRead Ty Lit) tys → List (Sigma (MemoryRead Ty Lit))
  | _, .nil => []
  | _, .cons read rest => ⟨_, read⟩ :: rest.memoryReads

theorem Args.bindingEvents_eq {Ty : Type} {Lit : Ty → Type} {tys}
    (args : Args (MemoryRead Ty Lit) tys) :
    args.bindingEvents = args.memoryReads.flatMap fun p => p.2.bindingEvents := by
  induction args with
  | nil => rfl
  | cons x xs ih => simp only [bindingEvents, memoryReads, List.flatMap_cons, ih]

theorem LegacyOperandLoads.allLoads {Ty : Type} {lang : LoweringLanguage Ty} {env : LegacySSAEnv Ty lang}
    {ms ss loads} (h : LegacyOperandLoads env ms ss loads) : LegacyAllLoads loads := by
  induction h with
  | nil => trivial
  | direct _ _ ih => exact ih
  | load _ _ ih => exact ⟨⟨_, _, _, rfl⟩, ih⟩

private theorem LegacyReadImage.mono {Ty : Type} {lang : LoweringLanguage Ty} {env : LegacySSAEnv Ty lang}
    {ms ns : List (LocatedOp (LegacySSAInst lang))} {ty} {m : MemoryRead Ty lang.literal ty} {s}
    (h : LegacyReadImage env ms m s) (sub : ∀ op ∈ ms, op ∈ ns) : LegacyReadImage env ns m s := by
  cases m with
  | literal => exact h
  | copy p | move p =>
    cases p with | mk place storage =>
      cases storage with
      | virtual => exact h
      | materialized =>
        obtain ⟨v, rfl, op, ho, eq⟩ := h
        exact ⟨v, rfl, op, sub op ho, eq⟩

private theorem LegacyOperandsImage.mono {Ty : Type} {lang : LoweringLanguage Ty} {env : LegacySSAEnv Ty lang}
    {ms ns : List (LocatedOp (LegacySSAInst lang))} {as bs}
    (h : LegacyOperandsImage env ms as bs) (sub : ∀ op ∈ ms, op ∈ ns) :
    LegacyOperandsImage env ns as bs := by
  induction h with
  | nil => exact .nil
  | cons h _ ih => exact .cons (h.mono sub) ih

theorem LegacyOperandLoads.images {Ty : Type} {lang : LoweringLanguage Ty} {env : LegacySSAEnv Ty lang}
    {ms ss loads} (h : LegacyOperandLoads env ms ss loads) : LegacyOperandsImage env loads ms ss := by
  induction h with
  | nil => exact .nil
  | direct h _ ih => exact .cons (h.mono (by simp)) ih
  | @load ty m p v origin _ _ _ src _ ih =>
    refine .cons ?_ (ih.mono fun _ h => List.mem_cons_of_mem _ h)
    cases m with
    | literal => cases src
    | copy q | move q =>
      cases q with | mk place storage =>
        cases storage <;> simp [MemoryRead.loadSource] at src
        subst p
        exact ⟨v, rfl, _, .head _, rfl⟩

private theorem LegacyOperandLoads.pairImages {Ty : Type} {lang : LoweringLanguage Ty} {env : LegacySSAEnv Ty lang}
    {ty₁ ty₂} {a : MemoryRead Ty lang.literal ty₁} {b : MemoryRead Ty lang.literal ty₂}
    {x y loads} (h : LegacyOperandLoads env [⟨ty₁, a⟩, ⟨ty₂, b⟩] [⟨ty₁, x⟩, ⟨ty₂, y⟩] loads) :
    LegacyReadImage env loads a x ∧ LegacyReadImage env loads b y := by
  cases h.images with
  | cons ha tail => cases tail with | cons hb _ => exact ⟨ha, hb⟩

/-- Lowering a destination write of `sRead` into `mDst` at `origin`:
- a virtual destination (`path = []`) updates `env` with no store;
- a materialized destination emits `⟨origin, .store mDst.logical sRead⟩` and leaves `env` unchanged. -/
def LegacyWriteDest {Ty : Type} {lang : LoweringLanguage Ty}
    (origin : Origin) {ty : Ty} (mDst : MemoryPlace Ty ty) (sRead : LegacySSARead Ty lang.literal ty)
    (env env' : LegacySSAEnv Ty lang) (stores : List (LocatedOp (LegacySSAInst lang))) : Prop :=
  match mDst.storage with
  | .virtual =>
    mDst.logical.path = [] ∧ stores = [] ∧ env' = env.set mDst.logical.root ⟨ty, sRead⟩
  | .materialized =>
    stores = [⟨origin, .store mDst.logical sRead⟩] ∧ env' = env

/-- Lowering destructure field destination bindings in order. -/
inductive LegacyWriteBindings {Ty : Type} {lang : LoweringLanguage Ty} (origin : Origin) :
    List (FieldId × Sigma (MemoryPlace Ty)) →
    List (FieldId × Sigma (LegacySSAValue Ty)) →
    LegacySSAEnv Ty lang → LegacySSAEnv Ty lang → List (LocatedOp (LegacySSAInst lang)) → Prop where
  | nil (env : LegacySSAEnv Ty lang) : LegacyWriteBindings origin [] [] env env []
  | cons {field : FieldId} {ty : Ty} {mDst : MemoryPlace Ty ty} {sVal : LegacySSAValue Ty ty}
      {mRest : List (FieldId × Sigma (MemoryPlace Ty))}
      {sRest : List (FieldId × Sigma (LegacySSAValue Ty))}
      {env envMid env' : LegacySSAEnv Ty lang}
      {s1 s2 : List (LocatedOp (LegacySSAInst lang))} :
      LegacyWriteDest origin mDst (.value sVal) env envMid s1 →
      LegacyWriteBindings origin mRest sRest envMid env' s2 →
      LegacyWriteBindings origin ((field, ⟨ty, mDst⟩) :: mRest) ((field, ⟨ty, sVal⟩) :: sRest)
        env env' (s1 ++ s2)

/-- Lowering parameter writes for materialized block or function parameters. -/
inductive LegacyParamStores {Ty : Type} {lang : LoweringLanguage Ty} :
    List (Sigma (MemoryPlace Ty)) →
    List (Sigma (LegacySSARead Ty lang.literal)) →
    List (LocatedOp (LegacySSAInst lang)) → Prop where
  | nil : LegacyParamStores [] [] []
  | consVirtual {ty : Ty} {mParam : MemoryPlace Ty ty} {sArg : LegacySSARead Ty lang.literal ty}
      {mRest : List (Sigma (MemoryPlace Ty))} {sRest : List (Sigma (LegacySSARead Ty lang.literal))}
      {stores : List (LocatedOp (LegacySSAInst lang))} :
      mParam.storage = .virtual →
      LegacyParamStores mRest sRest stores →
      LegacyParamStores (⟨ty, mParam⟩ :: mRest) (⟨ty, sArg⟩ :: sRest) stores
  | consMaterialized {ty : Ty} {mParam : MemoryPlace Ty ty} {sArg : LegacySSARead Ty lang.literal ty}
      {mRest : List (Sigma (MemoryPlace Ty))} {sRest : List (Sigma (LegacySSARead Ty lang.literal))}
      {origin : Origin} {prefixOps stores : List (LocatedOp (LegacySSAInst lang))} :
      mParam.storage = .materialized →
      (prefixOps = [⟨origin, .store mParam.logical sArg⟩] ∨
       prefixOps = [⟨origin, .beginLifetime mParam.logical.root⟩, ⟨origin, .store mParam.logical sArg⟩]) →
      LegacyParamStores mRest sRest stores →
      LegacyParamStores (⟨ty, mParam⟩ :: mRest) (⟨ty, sArg⟩ :: sRest) (prefixOps ++ stores)

/-- An SSA CFG edge `sEdge` to `sTarget` transfers virtual environment `envAfter` into
`envTarget`: argument types match `sTarget.params`, and every root bound in `envTarget`
comes from a matching `(sEdge.arguments[idx], sTarget.params[idx])` transfer slot
whose edge argument matches `envAfter`. -/
def LegacyEdgeTransfersEnv {Ty : Type} {lang : LoweringLanguage Ty}
    (envAfter : LegacySSAEnv Ty lang)
    (sEdge : CFGEdge (Sigma (LegacySSARead Ty lang.literal)))
    (sTarget : LegacySSABlock lang)
    (envTarget : LegacySSAEnv Ty lang) : Prop :=
  sTarget.id = sEdge.target ∧
  sEdge.arguments.map Sigma.fst = sTarget.params.map Sigma.fst ∧
  ∀ root ty targetRead, envTarget root = some ⟨ty, targetRead⟩ →
    ∃ (idx : Nat) (paramVal : LegacySSAValue Ty ty) (argRead : LegacySSARead Ty lang.literal ty),
      targetRead = .value paramVal ∧
      sTarget.params[idx]? = some (⟨ty, paramVal⟩ : Sigma (LegacySSAValue Ty)) ∧
      sEdge.arguments[idx]? = some (⟨ty, argRead⟩ : Sigma (LegacySSARead Ty lang.literal)) ∧
      envAfter root = some ⟨ty, argRead⟩

/-- Exact work and outgoing transfer of a selected Memory edge. -/
def LegacyEdgeBodyLowers {Ty : Type} {lang : LoweringLanguage Ty}
    (mGraph : MemoryGraph lang) (sGraph : LegacySSAGraph lang)
    (blockMap : BlockId → BlockId) (envAt : BlockId → LegacySSAEnv Ty lang)
    (env : LegacySSAEnv Ty lang) (sPrefix : List (LocatedOp (LegacySSAInst lang)))
    (mEdge : CFGEdge (Sigma (MemoryRead Ty lang.literal)))
    (sEdge : CFGEdge (Sigma (LegacySSARead Ty lang.literal))) : Prop :=
  ∃ mTarget ∈ mGraph.blocks.toList, mTarget.id = mEdge.target ∧
    ∃ opLoads stores sArgReads,
      sPrefix = opLoads ++ stores ∧
      LegacyOperandLoads env mEdge.arguments sArgReads opLoads ∧
      LegacyParamStores mTarget.params sArgReads stores ∧
      ∃ sTarget ∈ sGraph.blocks.toList, sTarget.id = blockMap mEdge.target ∧
        LegacyEdgeTransfersEnv (LegacySSAEnv.bindParams env mTarget.params sArgReads) sEdge sTarget (envAt mEdge.target)

/-- A split edge captures each required predecessor root at most once. Each
incoming argument supplies the parameter that represents that same root locally. -/
def LegacyEdgeCaptures {Ty : Type} {lang : LoweringLanguage Ty} (before after dest : LegacySSAEnv Ty lang)
    (edge : CFGEdge (Sigma (MemoryRead Ty lang.literal))) (incoming : CFGEdge (Sigma (LegacySSARead Ty lang.literal)))
    (b : LegacySSABlock lang) : Prop :=
  ∃ captured : List (PlaceId × Sigma (LegacySSARead Ty lang.literal)),
    (captured.map Prod.fst).Nodup ∧ captured.map Prod.snd = incoming.arguments ∧
    (∀ root, (after root).isSome → root ∈ captured.map Prod.fst) ∧
    ∀ (i : Nat) (root : PlaceId) (ty : Ty) (read : LegacySSARead Ty lang.literal ty), captured[i]? = some (root,⟨ty,read⟩) →
      before root = some ⟨ty,read⟩ ∧
      ((∃ t, BindingEvent.read root t ∈ edge.arguments.flatMap (fun a => a.2.bindingEvents)) ∨ (dest root).isSome) ∧
      ∃ v : LegacySSAValue Ty ty, b.params[i]? = some ⟨ty,v⟩ ∧ after root = some ⟨ty,.value v⟩

/-- Each source successor enters a fresh SSA edge block. Its parameters carry
rooted predecessor values and its entire body evaluates the selected arguments
before writing the destination parameters. Only its jump enters the mapped head. -/
def LegacyEdgeLowers {Ty : Type} {lang : LoweringLanguage Ty}
    (mGraph : MemoryGraph lang) (sGraph : LegacySSAGraph lang)
    (blockMap : BlockId → BlockId) (envAt : BlockId → LegacySSAEnv Ty lang)
    (env : LegacySSAEnv Ty lang) (mEdge : CFGEdge (Sigma (MemoryRead Ty lang.literal)))
    (sEdge : CFGEdge (Sigma (LegacySSARead Ty lang.literal))) : Prop :=
  ∃ b ∈ sGraph.blocks.toList, (∀ m ∈ mGraph.blocks.toList, b.id ≠ blockMap m.id) ∧
    ∃ localEnv outgoing, LegacyEdgeTransfersEnv env sEdge b localEnv ∧
      LegacyEdgeCaptures env localEnv (envAt mEdge.target) mEdge sEdge b ∧
      b.ending = .jump outgoing ∧
      LegacyEdgeBodyLowers mGraph sGraph blockMap envAt localEnv b.body mEdge outgoing

/-- Lowering a Memory block terminator `mEnding` at the end of an SSA block segment. -/
def LegacyTermLowers {Ty : Type} {lang : LoweringLanguage Ty}
    (mGraph : MemoryGraph lang) (sGraph : LegacySSAGraph lang)
    (blockMap : BlockId → BlockId) (envAt : BlockId → LegacySSAEnv Ty lang)
    (env : LegacySSAEnv Ty lang) (sRem : List (LocatedOp (LegacySSAInst lang)))
    (mEnding : MemoryTerm lang)
    (sEnding : Terminator (Sigma (LegacySSARead Ty lang.literal)) (LegacySSARead Ty lang.literal lang.bool)) : Prop :=
  match mEnding with
  | .ret none => sRem = [] ∧ sEnding = .ret none
  | .ret (some ⟨ty, mRead⟩) =>
    ∃ (sRead : LegacySSARead Ty lang.literal ty),
      LegacyOperandLoads env [⟨ty, mRead⟩] [⟨ty, sRead⟩] sRem ∧ sEnding = .ret (some ⟨ty, sRead⟩)
  | .trap kind origin => sRem = [] ∧ sEnding = .trap kind origin
  | .invalid => sRem = [] ∧ sEnding = .invalid
  | .jump mEdge =>
    sRem = [] ∧ ∃ sEdge, sEnding = .jump sEdge ∧
      LegacyEdgeLowers mGraph sGraph blockMap envAt env mEdge sEdge
  | .branch mTest mYes mNo =>
    ∃ sTest sYes sNo,
      LegacyOperandLoads env [⟨lang.bool, mTest⟩] [⟨lang.bool, sTest⟩] sRem ∧
      sEnding = .branch sTest sYes sNo ∧
      LegacyEdgeLowers mGraph sGraph blockMap envAt env mYes sYes ∧
      LegacyEdgeLowers mGraph sGraph blockMap envAt env mNo sNo

/-- A specific SSA block `block` guards an `addWithOverflow` of width `t` at `origin`
producing distinct `(dst, flag)` from operands `(lhs, rhs)`, branching on `flag` to an
empty `.trap .overflow origin` block on `true` and supplying the wrapped value `.value dst`
along `no` to continuation block `contBlock` as parameter `contVal` on `false`. -/
def LegacySSAGraph.BlockGuardsAddWithOverflow {Ty : Type} {lang : LoweringLanguage Ty}
    (graph : LegacySSAGraph lang) (block : LegacySSABlock lang)
    (t : IntTy) (origin : Origin)
    (dst : LegacySSAValue Ty (lang.intTy t)) (flag : LegacySSAValue Ty lang.bool)
    (lhs rhs : LegacySSARead Ty lang.literal (lang.intTy t))
    (no : CFGEdge (Sigma (LegacySSARead Ty lang.literal)))
    (contBlock : LegacySSABlock lang) (contVal : LegacySSAValue Ty (lang.intTy t)) : Prop :=
  dst.id ≠ flag.id ∧
  block.body.getLast? = some ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ ∧
  ∃ yes trapBlock,
    block.ending = .branch (.value flag) yes no ∧
    yes.arguments = [] ∧
    trapBlock ∈ graph.blocks.toList ∧ trapBlock.id = yes.target ∧
    trapBlock.params = [] ∧ trapBlock.body = [] ∧
    trapBlock.ending = .trap .overflow origin ∧
    contBlock ∈ graph.blocks.toList ∧ contBlock.id = no.target ∧
    contBlock.id ≠ trapBlock.id ∧
    no.arguments.map Sigma.fst = contBlock.params.map Sigma.fst ∧
    ∃ idx : Nat,
      no.arguments[idx]? = some (⟨lang.intTy t, .value dst⟩ : Sigma (LegacySSARead Ty lang.literal)) ∧
      contBlock.params[idx]? = some (⟨lang.intTy t, contVal⟩ : Sigma (LegacySSAValue Ty))

/-- Some block in `graph` guards an `addWithOverflow` of width `t` at `origin` on the
given SSA operands `lhs` and `rhs`, supplying the wrapped value along `no` to `contBlock`
as parameter `contVal` and branching to an empty `.overflow` trap block at `origin` on `true`. -/
def LegacySSAGraph.GuardsAddWithOverflow {Ty : Type} {lang : LoweringLanguage Ty}
    (graph : LegacySSAGraph lang) (t : IntTy) (origin : Origin)
    (lhs rhs : LegacySSARead Ty lang.literal (lang.intTy t))
    (no : CFGEdge (Sigma (LegacySSARead Ty lang.literal)))
    (contBlock : LegacySSABlock lang) (contVal : LegacySSAValue Ty (lang.intTy t)) : Prop :=
  ∃ block ∈ graph.blocks.toList, ∃ dst flag,
    graph.BlockGuardsAddWithOverflow block t origin dst flag lhs rhs no contBlock contVal

abbrev LegacyAddOccurrences {Ty : Type} (lang : LoweringLanguage Ty) :=
  List (LegacySSABlock lang × LocatedOp (LegacySSAInst lang))

/-- Structural lowering of a Memory block tail `(mBody, mEnding)` into `sGraph` starting
from SSA block `sBlock`, remaining SSA instructions `sRem`, and virtual renaming `env`,
recording overflow instructions and non-residual plain adds in separate occurrence lists. -/
inductive LegacySSAGraph.InstsLowerTrace {Ty : Type} {lang : LoweringLanguage Ty}
    (mGraph : MemoryGraph lang) (sGraph : LegacySSAGraph lang)
    (blockMap : BlockId → BlockId) (envAt : BlockId → LegacySSAEnv Ty lang) :
    LegacySSABlock lang → LegacySSAEnv Ty lang →
    List (LocatedOp (MemoryInst lang)) → MemoryTerm lang →
    List (LocatedOp (LegacySSAInst lang)) →
    LegacyAddOccurrences lang → LegacyAddOccurrences lang → Prop where
  | nil {sBlock env mEnding sRem} :
      LegacyTermLowers mGraph sGraph blockMap envAt env sRem mEnding sBlock.ending →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env [] mEnding sRem [] []
  | bind {mOrigin ty} {mDst : MemoryPlace Ty ty} {mSrc : MemoryRead Ty lang.literal ty}
      {mPost mEnding sBlock opLoads stores sRest} {sRead : LegacySSARead Ty lang.literal ty}
      {env env' emitted plain} :
      LegacyOperandLoads env [⟨ty, mSrc⟩] [⟨ty, sRead⟩] opLoads →
      LegacyWriteDest mOrigin mDst sRead env env' stores →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env' mPost mEnding sRest emitted plain →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env
        (⟨mOrigin, .bind mDst mSrc⟩ :: mPost) mEnding (opLoads ++ stores ++ sRest) emitted plain
  | assign {mOrigin ty} {mDst : MemoryPlace Ty ty} {mSrc : MemoryRead Ty lang.literal ty}
      {mPost mEnding sBlock opLoads stores sRest} {sRead : LegacySSARead Ty lang.literal ty}
      {env env' emitted plain} :
      LegacyOperandLoads env [⟨ty, mSrc⟩] [⟨ty, sRead⟩] opLoads →
      LegacyWriteDest mOrigin mDst sRead env env' stores →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env' mPost mEnding sRest emitted plain →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env
        (⟨mOrigin, .assign mDst mSrc⟩ :: mPost) mEnding (opLoads ++ stores ++ sRest) emitted plain
  | op {mOrigin opcode types ty} {mDst : MemoryPlace Ty ty}
      {op : lang.operation opcode types ty} {mArgs : Args (MemoryRead Ty lang.literal) types}
      {checks addresses mPost mEnding sBlock opLoads stores sRest}
      {sDst : LegacySSAValue Ty ty} {sArgs : Args (LegacySSARead Ty lang.literal) types}
      {env env' emitted plain} :
      ¬ (MemoryInst.op (opcode := opcode) mDst op mArgs checks addresses).HasResidualAdd →
      LegacyOperandLoads env mArgs.memoryReads sArgs.toReads opLoads →
      LegacyWriteDest mOrigin mDst (.value sDst) env env' stores →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env' mPost mEnding sRest emitted plain →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env
        (⟨mOrigin, .op mDst op mArgs checks addresses⟩ :: mPost) mEnding
        (opLoads ++ [⟨mOrigin, .op sDst op sArgs (addresses.map fun p => ⟨p.1, p.2.logical⟩)⟩] ++
          stores ++ sRest) emitted
        (if opcode = .arithmetic (.plain .add) then
          (sBlock, ⟨mOrigin, .op sDst op sArgs (addresses.map fun p => ⟨p.1, p.2.logical⟩)⟩) :: plain
         else plain)
  | residualAdd {mOrigin t} {mDst : MemoryPlace Ty (lang.intTy t)}
      {mLhs mRhs : MemoryRead Ty lang.literal (lang.intTy t)} {mInst : MemoryInst lang}
      {mPost mEnding sBlock contBlock opLoads contStores restContBody}
      {sDst : LegacySSAValue Ty (lang.intTy t)} {sFlag : LegacySSAValue Ty lang.bool}
      {sLhs sRhs : LegacySSARead Ty lang.literal (lang.intTy t)}
      {no : CFGEdge (Sigma (LegacySSARead Ty lang.literal))}
      {contVal : LegacySSAValue Ty (lang.intTy t)}
      {env envAfter envCont emitted plain} :
      mInst.ResidualPlainAdd t mDst mLhs mRhs →
      LegacyOperandLoads env [⟨_, mLhs⟩, ⟨_, mRhs⟩] [⟨_, sLhs⟩, ⟨_, sRhs⟩] opLoads →
      sGraph.BlockGuardsAddWithOverflow sBlock t mOrigin sDst sFlag sLhs sRhs no contBlock contVal →
      (match mDst.storage with
       | .virtual =>
         mDst.logical.path = [] ∧
         envAfter = env.set mDst.logical.root ⟨lang.intTy t, .value sDst⟩ ∧
         LegacyEdgeTransfersEnv envAfter no contBlock envCont ∧
         envCont mDst.logical.root = some ⟨lang.intTy t, .value contVal⟩ ∧
         contStores = []
       | .materialized =>
         envAfter = env ∧
         LegacyEdgeTransfersEnv envAfter no contBlock envCont ∧
         contStores = [⟨mOrigin, .store mDst.logical (.value contVal)⟩]) →
      contBlock.body = contStores ++ restContBody →
      InstsLowerTrace mGraph sGraph blockMap envAt contBlock envCont mPost mEnding restContBody emitted plain →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env
        (⟨mOrigin, mInst⟩ :: mPost) mEnding
        (opLoads ++ [⟨mOrigin, .addWithOverflow t sDst sFlag sLhs sRhs⟩])
        ((sBlock, ⟨mOrigin, .addWithOverflow t sDst sFlag sLhs sRhs⟩) :: emitted) plain
  | addWithOverflow {mOrigin t} {mDst : MemoryPlace Ty (lang.intTy t)}
      {mFlag : MemoryPlace Ty lang.bool}
      {mLhs mRhs : MemoryRead Ty lang.literal (lang.intTy t)}
      {mPost mEnding sBlock opLoads dstStores flagStores sRest}
      {sDst : LegacySSAValue Ty (lang.intTy t)} {sFlag : LegacySSAValue Ty lang.bool}
      {sLhs sRhs : LegacySSARead Ty lang.literal (lang.intTy t)}
      {env envMid env' emitted plain} :
      sDst.id ≠ sFlag.id →
      LegacyOperandLoads env [⟨_, mLhs⟩, ⟨_, mRhs⟩] [⟨_, sLhs⟩, ⟨_, sRhs⟩] opLoads →
      LegacyWriteDest mOrigin mDst (.value sDst) env envMid dstStores →
      LegacyWriteDest mOrigin mFlag (.value sFlag) envMid env' flagStores →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env' mPost mEnding sRest emitted plain →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env
        (⟨mOrigin, .addWithOverflow t mDst mFlag mLhs mRhs⟩ :: mPost) mEnding
        (opLoads ++ [⟨mOrigin, .addWithOverflow t sDst sFlag sLhs sRhs⟩] ++
          dstStores ++ flagStores ++ sRest)
        ((sBlock, ⟨mOrigin, .addWithOverflow t sDst sFlag sLhs sRhs⟩) :: emitted) plain
  | beginLifetime {mOrigin place mPost mEnding sBlock sPrefix sRest env emitted plain} :
      (sPrefix = [] ∨ sPrefix = [⟨mOrigin, .beginLifetime place⟩]) →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env mPost mEnding sRest emitted plain →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env
        (⟨mOrigin, .beginLifetime place⟩ :: mPost) mEnding (sPrefix ++ sRest) emitted plain
  | endLifetime {mOrigin place mPost mEnding sBlock sPrefix sRest env emitted plain} :
      (sPrefix = [] ∨ sPrefix = [⟨mOrigin, .endLifetime place⟩]) →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock
        (fun p => if p = place then none else env p) mPost mEnding sRest emitted plain →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env
        (⟨mOrigin, .endLifetime place⟩ :: mPost) mEnding (sPrefix ++ sRest) emitted plain
  | destructure {mOrigin ty} {mSrc : MemoryPlace Ty ty}
      {mBindings : List (FieldId × Sigma (MemoryPlace Ty))}
      {sAgg : LegacySSAAggregate Ty ty} {sBindings : List (FieldId × Sigma (LegacySSAValue Ty))}
      {mPost mEnding sBlock stores sRest env env' emitted plain} :
      (match mSrc.storage with
       | .virtual =>
         mSrc.logical.path = [] ∧
         ∃ v, env mSrc.logical.root = some ⟨ty, .value v⟩ ∧ sAgg = .register v
       | .materialized => sAgg = .materialized mSrc.logical) →
      LegacyWriteBindings mOrigin mBindings sBindings env env' stores →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env' mPost mEnding sRest emitted plain →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env
        (⟨mOrigin, .destructure mSrc mBindings⟩ :: mPost) mEnding
        (⟨mOrigin, .destructure sAgg sBindings⟩ :: (stores ++ sRest)) emitted plain
  | call {mOrigin callee mDst mArgs checks mPost mEnding sBlock opLoads stores sRest}
      {sDst : Option (Sigma (LegacySSAValue Ty))} {sArgs : List (Sigma (LegacySSARead Ty lang.literal))}
      {env env' emitted plain} :
      LegacyOperandLoads env mArgs sArgs opLoads →
      (match mDst with
       | none => sDst = none ∧ stores = [] ∧ env' = env
       | some ⟨ty, dstPlace⟩ =>
         ∃ sVal : LegacySSAValue Ty ty, sDst = some ⟨ty, sVal⟩ ∧
           LegacyWriteDest mOrigin dstPlace (.value sVal) env env' stores) →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env' mPost mEnding sRest emitted plain →
      InstsLowerTrace mGraph sGraph blockMap envAt sBlock env
        (⟨mOrigin, .call callee mDst mArgs checks⟩ :: mPost) mEnding
        (opLoads ++ [⟨mOrigin, .call callee sDst sArgs⟩] ++ stores ++ sRest) emitted plain

/-- Instruction lowering with the plain-add occurrence list existentially hidden. -/
def LegacySSAGraph.InstsLower {Ty : Type} {lang : LoweringLanguage Ty}
    (mg : MemoryGraph lang) (sg : LegacySSAGraph lang) (bm : BlockId → BlockId)
    (ea : BlockId → LegacySSAEnv Ty lang) (sb : LegacySSABlock lang) (env : LegacySSAEnv Ty lang)
    (body : List (LocatedOp (MemoryInst lang))) (ending : MemoryTerm lang)
    (rest : List (LocatedOp (LegacySSAInst lang))) (emitted : LegacyAddOccurrences lang) : Prop :=
  ∃ plain, InstsLowerTrace mg sg bm ea sb env body ending rest emitted plain

/-- Every residual plain addition in `mBody` lowered by `InstsLower` produces a matching
guarded `addWithOverflow` block in `sGraph` on the SSA images of its operands, supplying
the wrapped value along `no` to its continuation block `contBlock` as `contVal`, and is
recorded in `emitted`. -/
theorem LegacySSAGraph.InstsLower.residualAdd_guarded {Ty : Type} {lang : LoweringLanguage Ty}
    {mGraph : MemoryGraph lang} {sGraph : LegacySSAGraph lang}
    {blockMap : BlockId → BlockId} {envAt : BlockId → LegacySSAEnv Ty lang}
    {sBlock : LegacySSABlock lang} {env : LegacySSAEnv Ty lang}
    {mBody : List (LocatedOp (MemoryInst lang))} {mEnding : MemoryTerm lang}
    {sRem : List (LocatedOp (LegacySSAInst lang))}
    {emitted : List (LegacySSABlock lang × LocatedOp (LegacySSAInst lang))}
    (hLower : LegacySSAGraph.InstsLower mGraph sGraph blockMap envAt sBlock env mBody mEnding sRem emitted)
    (hSBlock : sBlock ∈ sGraph.blocks.toList)
    {mOp : LocatedOp (MemoryInst lang)} (hMem : mOp ∈ mBody)
    (hRes : mOp.instruction.HasResidualAdd) :
    ∃ t mDst mLhs mRhs guardBlock sDst sFlag sLhs sRhs no contBlock contVal envHere opLoads,
      mOp.instruction.ResidualPlainAdd t mDst mLhs mRhs ∧
      LegacyAllLoads opLoads ∧
      LegacyReadImage envHere opLoads mLhs sLhs ∧
      LegacyReadImage envHere opLoads mRhs sRhs ∧
      guardBlock ∈ sGraph.blocks.toList ∧
      sGraph.BlockGuardsAddWithOverflow guardBlock t mOp.origin sDst sFlag sLhs sRhs no contBlock contVal ∧
      (guardBlock, ⟨mOp.origin, .addWithOverflow t sDst sFlag sLhs sRhs⟩) ∈ emitted := by
  obtain ⟨_, trace⟩ := hLower
  induction trace with
  | nil _ => cases hMem
  | bind _ _ _ ih =>
    cases hMem with
    | head => cases hRes
    | tail _ hTail => exact ih hSBlock hTail
  | assign _ _ _ ih =>
    cases hMem with
    | head => cases hRes
    | tail _ hTail => exact ih hSBlock hTail
  | op hNoRes _ _ _ ih =>
    cases hMem with
    | head => exact absurd hRes hNoRes
    | tail _ hTail => exact ih hSBlock hTail
  | @residualAdd mOrigin t mDst mLhs mRhs mInst mPost mEnding sBlock' contBlock
      opLoads contStores restContBody sDst sFlag sLhs sRhs no contVal env' envAfter envCont
      emitted' _ hPlain hLoads hGuard _ _ _ ih =>
    cases hMem with
    | head =>
      exact ⟨t, mDst, mLhs, mRhs, sBlock', sDst, sFlag, sLhs, sRhs, no, contBlock, contVal,
        env', opLoads, hPlain, hLoads.allLoads, hLoads.pairImages.1, hLoads.pairImages.2, hSBlock, hGuard, List.mem_cons_self⟩
    | tail _ hTail =>
      have hContMem : contBlock ∈ sGraph.blocks.toList := by
        obtain ⟨_, _, _, _, _, _, _, _, _, _, _, hCM, _⟩ := hGuard
        exact hCM
      obtain ⟨t', mDst', mLhs', mRhs', gb, sd, sf, sl, sr, no', cb, cv, eh, ol,
        hp, hl, hli, hri, hgb, hbg, hem⟩ := ih hContMem hTail
      exact ⟨t', mDst', mLhs', mRhs', gb, sd, sf, sl, sr, no', cb, cv, eh, ol,
        hp, hl, hli, hri, hgb, hbg, List.mem_cons_of_mem _ hem⟩
  | addWithOverflow _ _ _ _ _ ih =>
    cases hMem with
    | head => cases hRes
    | tail _ hTail =>
      obtain ⟨t', mDst', mLhs', mRhs', gb, sd, sf, sl, sr, no', cb, cv, eh, ol,
        hp, hl, hli, hri, hgb, hbg, hem⟩ := ih hSBlock hTail
      exact ⟨t', mDst', mLhs', mRhs', gb, sd, sf, sl, sr, no', cb, cv, eh, ol,
        hp, hl, hli, hri, hgb, hbg, List.mem_cons_of_mem _ hem⟩
  | beginLifetime _ _ ih =>
    cases hMem with
    | head => cases hRes
    | tail _ hTail => exact ih hSBlock hTail
  | endLifetime _ _ ih =>
    cases hMem with
    | head => cases hRes
    | tail _ hTail => exact ih hSBlock hTail
  | destructure _ _ _ ih =>
    cases hMem with
    | head => cases hRes
    | tail _ hTail => exact ih hSBlock hTail
  | call _ _ _ ih =>
    cases hMem with
    | head => cases hRes
    | tail _ hTail => exact ih hSBlock hTail

/-- Every `(sBlock, sOp)` recorded in `emitted` by `InstsLower` is a distinct-destination
`LegacySSAInst.addWithOverflow` that traces to either a matching guarded residual plain addition
(with operand images and continuation) or an existing `MemoryInst.addWithOverflow` in `mBody`. -/
theorem LegacySSAGraph.InstsLower.emitted_sound {Ty : Type} {lang : LoweringLanguage Ty}
    {mGraph : MemoryGraph lang} {sGraph : LegacySSAGraph lang}
    {blockMap : BlockId → BlockId} {envAt : BlockId → LegacySSAEnv Ty lang}
    {sBlock : LegacySSABlock lang} {env : LegacySSAEnv Ty lang}
    {mBody : List (LocatedOp (MemoryInst lang))} {mEnding : MemoryTerm lang}
    {sRem : List (LocatedOp (LegacySSAInst lang))}
    {emitted : List (LegacySSABlock lang × LocatedOp (LegacySSAInst lang))}
    (hLower : LegacySSAGraph.InstsLower mGraph sGraph blockMap envAt sBlock env mBody mEnding sRem emitted)
    {emBlock : LegacySSABlock lang} {sOp : LocatedOp (LegacySSAInst lang)}
    (hEm : (emBlock, sOp) ∈ emitted) :
    ∃ t sDst sFlag sLhs sRhs mOp,
      mOp ∈ mBody ∧
      sOp = ⟨mOp.origin, .addWithOverflow t sDst sFlag sLhs sRhs⟩ ∧
      sDst.id ≠ sFlag.id ∧
      ((∃ mDst mLhs mRhs no contBlock contVal envHere opLoads,
          mOp.instruction.ResidualPlainAdd t mDst mLhs mRhs ∧
          LegacyAllLoads opLoads ∧
          LegacyReadImage envHere opLoads mLhs sLhs ∧
          LegacyReadImage envHere opLoads mRhs sRhs ∧
          sGraph.BlockGuardsAddWithOverflow emBlock t mOp.origin sDst sFlag sLhs sRhs no contBlock contVal) ∨
        (∃ mDst mFlag mLhs mRhs envHere opLoads,
          mOp.instruction = .addWithOverflow t mDst mFlag mLhs mRhs ∧
          LegacyAllLoads opLoads ∧
          LegacyReadImage envHere opLoads mLhs sLhs ∧
          LegacyReadImage envHere opLoads mRhs sRhs)) := by
  obtain ⟨_, trace⟩ := hLower
  induction trace with
  | nil _ => cases hEm
  | bind _ _ _ ih =>
    obtain ⟨t, sd, sf, sl, sr, mOp, hM, hEq, hNe, hCase⟩ := ih hEm
    exact ⟨t, sd, sf, sl, sr, mOp, List.mem_cons_of_mem _ hM, hEq, hNe, hCase⟩
  | assign _ _ _ ih =>
    obtain ⟨t, sd, sf, sl, sr, mOp, hM, hEq, hNe, hCase⟩ := ih hEm
    exact ⟨t, sd, sf, sl, sr, mOp, List.mem_cons_of_mem _ hM, hEq, hNe, hCase⟩
  | op _ _ _ _ ih =>
    obtain ⟨t, sd, sf, sl, sr, mOp, hM, hEq, hNe, hCase⟩ := ih hEm
    exact ⟨t, sd, sf, sl, sr, mOp, List.mem_cons_of_mem _ hM, hEq, hNe, hCase⟩
  | @residualAdd mOrigin t mDst mLhs mRhs mInst mPost mEnding sBlock' contBlock
      opLoads contStores restContBody sDst sFlag sLhs sRhs no contVal env' envAfter envCont
      emitted' _ hPlain hLoads hGuard _ _ _ ih =>
    cases hEm with
    | head =>
      exact ⟨t, sDst, sFlag, sLhs, sRhs, ⟨mOrigin, mInst⟩, List.mem_cons_self, rfl, hGuard.1,
        .inl ⟨mDst, mLhs, mRhs, no, contBlock, contVal, env', opLoads,
          hPlain, hLoads.allLoads, hLoads.pairImages.1, hLoads.pairImages.2, hGuard⟩⟩
    | tail _ hTail =>
      obtain ⟨t', sd, sf, sl, sr, mOp, hM, hEq, hNe, hCase⟩ := ih hTail
      exact ⟨t', sd, sf, sl, sr, mOp, List.mem_cons_of_mem _ hM, hEq, hNe, hCase⟩
  | @addWithOverflow mOrigin t mDst mFlag mLhs mRhs mPost mEnding sBlock' opLoads
      dstStores flagStores sRest sDst sFlag sLhs sRhs env' envMid env'' emitted' _
      hNe hLoads _ _ _ ih =>
    cases hEm with
    | head =>
      exact ⟨t, sDst, sFlag, sLhs, sRhs, ⟨mOrigin, .addWithOverflow t mDst mFlag mLhs mRhs⟩,
        List.mem_cons_self, rfl, hNe,
        .inr ⟨mDst, mFlag, mLhs, mRhs, env', opLoads, rfl, hLoads.allLoads, hLoads.pairImages.1, hLoads.pairImages.2⟩⟩
    | tail _ hTail =>
      obtain ⟨t', sd, sf, sl, sr, mOp, hM, hEq, hNe', hCase⟩ := ih hTail
      exact ⟨t', sd, sf, sl, sr, mOp, List.mem_cons_of_mem _ hM, hEq, hNe', hCase⟩
  | beginLifetime _ _ ih =>
    obtain ⟨t, sd, sf, sl, sr, mOp, hM, hEq, hNe, hCase⟩ := ih hEm
    exact ⟨t, sd, sf, sl, sr, mOp, List.mem_cons_of_mem _ hM, hEq, hNe, hCase⟩
  | endLifetime _ _ ih =>
    obtain ⟨t, sd, sf, sl, sr, mOp, hM, hEq, hNe, hCase⟩ := ih hEm
    exact ⟨t, sd, sf, sl, sr, mOp, List.mem_cons_of_mem _ hM, hEq, hNe, hCase⟩
  | destructure _ _ _ ih =>
    obtain ⟨t, sd, sf, sl, sr, mOp, hM, hEq, hNe, hCase⟩ := ih hEm
    exact ⟨t, sd, sf, sl, sr, mOp, List.mem_cons_of_mem _ hM, hEq, hNe, hCase⟩
  | call _ _ _ ih =>
    obtain ⟨t, sd, sf, sl, sr, mOp, hM, hEq, hNe, hCase⟩ := ih hEm
    exact ⟨t, sd, sf, sl, sr, mOp, List.mem_cons_of_mem _ hM, hEq, hNe, hCase⟩

def MemoryInst.IsPlainAdd {Ty : Type} {lang : LoweringLanguage Ty} : MemoryInst lang → Prop
  | .op (opcode := code) .. => code = .arithmetic (.plain .add)
  | _ => False

def LegacySSAInst.IsPlainAdd {Ty : Type} {lang : LoweringLanguage Ty} : LegacySSAInst lang → Prop
  | .op (opcode := code) .. => code = .arithmetic (.plain .add)
  | _ => False

/-- Membership in the plain-add trace identifies a non-residual Memory source. -/
theorem LegacySSAGraph.InstsLowerTrace.plain_sound {Ty : Type} {lang : LoweringLanguage Ty}
    {mg : MemoryGraph lang} {sg : LegacySSAGraph lang} {bm ea sb env body ending rest emitted plain}
    (trace : InstsLowerTrace mg sg bm ea sb env body ending rest emitted plain)
    {block op} (member : (block, op) ∈ plain) :
    ∃ m ∈ body, m.origin = op.origin ∧ m.instruction.IsPlainAdd ∧ ¬ m.instruction.HasResidualAdd := by
  induction trace with
  | nil => cases member
  | op noResidual _ _ _ ih =>
    split at member
    next plainAdd =>
      rcases List.mem_cons.mp member with eq | tail
      · cases eq
        exact ⟨_, .head _, rfl, plainAdd, noResidual⟩
      · obtain ⟨m, hm, source⟩ := ih tail
        exact ⟨m, .tail _ hm, source⟩
    next => obtain ⟨m, hm, source⟩ := ih member; exact ⟨m, .tail _ hm, source⟩
  | bind | assign | residualAdd | addWithOverflow | beginLifetime | endLifetime | destructure | call =>
    rename_i ih
    obtain ⟨m, hm, source⟩ := ih member
    exact ⟨m, .tail _ hm, source⟩

/-- Subdividing a source edge preserves the incoming-edge multiplicity at its
mapped destination and adds one incoming occurrence at each synthetic block.
Occurrences include both arms of a branch even when they share a destination. -/
def LegacySSAGraph.EdgeCoverage {Ty : Type} {lang : LoweringLanguage Ty}
    (mg : MemoryGraph lang) (sg : LegacySSAGraph lang) (blockMap : BlockId → BlockId) : Prop :=
  (sg.entry :: (mg.blocks.toList.map fun b => blockMap b.id) ++
    sg.blocks.toList.flatMap (fun b => b.ending.successors.map CFGEdge.target)).Perm
  (blockMap mg.entry :: (sg.blocks.toList.map Block.id) ++ mg.blocks.toList.flatMap
    (fun b => b.ending.successors.map fun e => blockMap e.target))

/-- Every fresh block has one arrival. The call supplies the prologue's arrival. -/
theorem LegacySSAGraph.EdgeCoverage.fresh_incoming {Ty : Type} {lang : LoweringLanguage Ty}
    {mg : MemoryGraph lang} {sg : LegacySSAGraph lang} {bm : BlockId → BlockId}
    (coverage : sg.EdgeCoverage mg bm)
    (closed : mg.WF Terminator.successors (fun p => p.1) Sigma.fst)
    (unique : (sg.blocks.toList.map Block.id).Nodup)
    {b : LegacySSABlock lang} (stored : b ∈ sg.blocks.toList)
    (fresh : ∀ m ∈ mg.blocks.toList, b.id ≠ bm m.id) :
    (sg.entry :: sg.blocks.toList.flatMap (fun p => p.ending.successors.map CFGEdge.target)).count b.id = 1 := by
  have noHead : b.id ∉ mg.blocks.toList.map (fun p => bm p.id) := by
    rintro h
    obtain ⟨m,hm,eq⟩ := List.mem_map.mp h
    exact fresh m hm eq.symm
  have noTarget : b.id ∉ mg.blocks.toList.flatMap (fun p => p.ending.successors.map (fun e => bm e.target)) := by
    intro h
    obtain ⟨m,hm,h⟩ := List.mem_flatMap.mp h
    obtain ⟨e,he,eq⟩ := List.mem_map.mp h
    obtain ⟨dst,hd,id,_⟩ := closed.2.2 m hm e he
    exact fresh dst hd (id ▸ eq.symm)
  obtain ⟨entry, member, eid⟩ := closed.2.1
  have ne : bm mg.entry ≠ b.id := (eid ▸ fresh entry member).symm
  simpa [List.count_cons,List.count_append, List.count_eq_zero.mpr noHead,List.count_eq_zero.mpr noTarget,
    unique.count_of_mem (List.mem_map_of_mem (f := Block.id) stored),ne] using
    (List.perm_iff_count.mp coverage b.id)

/-- The call initializes the materialized parameters once. Only virtual argument
values continue to the ordinary entry head, in declaration order. -/
def LegacySSAGraph.EntryPrologue {Ty : Type} {lang : LoweringLanguage Ty}
    (mg : MemoryGraph lang) (sg : LegacySSAGraph lang) (bm : BlockId → BlockId)
    (envAt : BlockId → LegacySSAEnv Ty lang) : Prop :=
  ∃ entry ∈ mg.blocks.toList, entry.id = mg.entry ∧
    ∃ pro ∈ sg.blocks.toList, pro.id = sg.entry ∧ (∀ m ∈ mg.blocks.toList, pro.id ≠ bm m.id) ∧
      pro.params.map Sigma.fst = entry.params.map Sigma.fst ∧
      let args := pro.params.map fun p => (⟨p.1,.value p.2⟩ : Sigma (LegacySSARead Ty lang.literal))
      LegacyParamStores entry.params args pro.body ∧
      ∃ head ∈ sg.blocks.toList, head.id = bm mg.entry ∧
        let outgoing := (entry.params.zip args).filterMap fun (p,a) =>
          if p.2.storage == .virtual then some a else none
        let edge := (⟨bm mg.entry, outgoing⟩ : CFGEdge (Sigma (LegacySSARead Ty lang.literal)))
        pro.ending = .jump edge ∧
        LegacyEdgeTransfersEnv (LegacySSAEnv.bindParams LegacySSAEnv.empty entry.params args) edge head (envAt mg.entry)

/-- Full CFG lowering correspondence for a function containing residual plain additions:
every Memory block lowers instruction-by-instruction into `sGraph` under a grounded SSA
renaming `envAt` (initialized from `mGraph.entry`'s parameters and propagated across every
CFG edge via `LegacyEdgeTransfersEnv`), lowering every residual plain addition to a guarded
`addWithOverflow` on the SSA images of its operands whose false edge supplies the wrapped
value to the continuation lowering the remainder of the Memory block, and accounting for
every overflow instruction and every plain SSA add. This contract covers all stored blocks.
Each source successor grounds its fresh edge block through `LegacyEdgeLowers`; these blocks
have incoming transfers and cannot supply bindings to a predecessorless Memory head.
A pass that creates dead blocks must keep them well-bound or delete them and park their origins
in `boundaryOrigins`. -/
def LegacySSAGraph.LowersFrom {Ty : Type} {lang : LoweringLanguage Ty}
    (mGraph : MemoryGraph lang) (sGraph : LegacySSAGraph lang) : Prop :=
  ∃ (blockMap : BlockId → BlockId) (envAt : BlockId → LegacySSAEnv Ty lang)
    (emittedBy plainBy : BlockId → LegacyAddOccurrences lang),
    sGraph.EntryPrologue mGraph blockMap envAt ∧
    (∀ mBlock ∈ mGraph.blocks.toList,
      ∃ sBlock ∈ sGraph.blocks.toList, sBlock.id = blockMap mBlock.id ∧
          (∃ slot : Nat → Nat,
            (∀ i j, i < mBlock.params.length → j < mBlock.params.length → slot i = slot j → i = j) ∧
            ∀ i ty (mParam : MemoryPlace Ty ty),
              mBlock.params[i]? = some ⟨ty, mParam⟩ → mParam.storage = .virtual →
              mParam.logical.path = [] ∧
              ∃ v : LegacySSAValue Ty ty, sBlock.params[slot i]? = some ⟨ty, v⟩ ∧
                envAt mBlock.id mParam.logical.root = some ⟨ty, .value v⟩) ∧
          ((∀ b ∈ mGraph.blocks.toList, ∀ e ∈ b.ending.successors, e.target ≠ mBlock.id) →
            ∀ root val, envAt mBlock.id root = some val →
              ∃ p ∈ mBlock.params, p.2.storage = .virtual ∧ p.2.logical.root = root) ∧
          LegacySSAGraph.InstsLowerTrace mGraph sGraph blockMap envAt sBlock (envAt mBlock.id)
            mBlock.body mBlock.ending sBlock.body (emittedBy mBlock.id) (plainBy mBlock.id)) ∧
    (∀ sBlock ∈ sGraph.blocks.toList, ∀ sOp ∈ sBlock.body,
      match sOp.instruction with
      | .addWithOverflow .. =>
        ∃ mBlock ∈ mGraph.blocks.toList, (sBlock, sOp) ∈ emittedBy mBlock.id
      | _ => True) ∧
    (∀ sBlock ∈ sGraph.blocks.toList, ∀ sOp ∈ sBlock.body, sOp.instruction.IsPlainAdd →
      ∃ mBlock ∈ mGraph.blocks.toList, (sBlock, sOp) ∈ plainBy mBlock.id) ∧
    sGraph.EdgeCoverage mGraph blockMap

theorem LegacySSAGraph.LowersFrom.residualAdd_guarded {Ty : Type} {lang : LoweringLanguage Ty}
    {mGraph : MemoryGraph lang} {sGraph : LegacySSAGraph lang}
    (hLower : sGraph.LowersFrom mGraph)
    {mBlock : MemoryBlock lang} (hMBlock : mBlock ∈ mGraph.blocks.toList)
    {mOp : LocatedOp (MemoryInst lang)} (hMOp : mOp ∈ mBlock.body)
    (hRes : mOp.instruction.HasResidualAdd) :
    ∃ t mDst mLhs mRhs sLhs sRhs no contBlock contVal envHere opLoads,
      mOp.instruction.ResidualPlainAdd t mDst mLhs mRhs ∧
      LegacyAllLoads opLoads ∧
      LegacyReadImage envHere opLoads mLhs sLhs ∧
      LegacyReadImage envHere opLoads mRhs sRhs ∧
      sGraph.GuardsAddWithOverflow t mOp.origin sLhs sRhs no contBlock contVal := by
  obtain ⟨blockMap, envAt, emittedBy, plainBy, _, hBlocks, _⟩ := hLower
  obtain ⟨sBlock, hSBlock, _, _, _, hIL⟩ := hBlocks mBlock hMBlock
  obtain ⟨t, mDst, mLhs, mRhs, guardBlock, sDst, sFlag, sLhs, sRhs, no, contBlock, contVal,
    envHere, opLoads, hPlain, hLoads, hLhsImg, hRhsImg, hGuardMem, hGuard, _⟩ :=
    (show LegacySSAGraph.InstsLower _ _ _ _ _ _ _ _ _ _ from ⟨_,hIL⟩).residualAdd_guarded hSBlock hMOp hRes
  exact ⟨t, mDst, mLhs, mRhs, sLhs, sRhs, no, contBlock, contVal, envHere, opLoads,
    hPlain, hLoads, hLhsImg, hRhsImg, ⟨guardBlock, hGuardMem, sDst, sFlag, hGuard⟩⟩

/-- Every `LegacySSAInst.addWithOverflow` in `sGraph` lowered via `LowersFrom mGraph` has distinct
destinations and traces to either a matching guarded residual plain addition (with operand
images and continuation) or an existing `MemoryInst.addWithOverflow` in `mGraph`. -/
theorem LegacySSAGraph.LowersFrom.addWithOverflow_accounted {Ty : Type} {lang : LoweringLanguage Ty}
    {mGraph : MemoryGraph lang} {sGraph : LegacySSAGraph lang}
    (hLower : sGraph.LowersFrom mGraph)
    {sBlock : LegacySSABlock lang} (hSBlock : sBlock ∈ sGraph.blocks.toList)
    {origin : Origin} {t : IntTy} {dst : LegacySSAValue Ty (lang.intTy t)}
    {flag : LegacySSAValue Ty lang.bool} {lhs rhs : LegacySSARead Ty lang.literal (lang.intTy t)}
    (hSOp : ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ ∈ sBlock.body) :
    dst.id ≠ flag.id ∧
    ∃ mBlock ∈ mGraph.blocks.toList, ∃ mOp ∈ mBlock.body, mOp.origin = origin ∧
      ((∃ mDst mLhs mRhs no contBlock contVal envHere opLoads,
          mOp.instruction.ResidualPlainAdd t mDst mLhs mRhs ∧
          LegacyAllLoads opLoads ∧
          LegacyReadImage envHere opLoads mLhs lhs ∧
          LegacyReadImage envHere opLoads mRhs rhs ∧
          sGraph.BlockGuardsAddWithOverflow sBlock t origin dst flag lhs rhs no contBlock contVal) ∨
        (∃ mDst mFlag mLhs mRhs envHere opLoads,
          mOp.instruction = .addWithOverflow t mDst mFlag mLhs mRhs ∧
          LegacyAllLoads opLoads ∧
          LegacyReadImage envHere opLoads mLhs lhs ∧
          LegacyReadImage envHere opLoads mRhs rhs)) := by
  obtain ⟨blockMap, envAt, emittedBy, plainBy, _, hBlocks, hAccounted, _⟩ := hLower
  obtain ⟨mBlock, hMBlock, hInEm⟩ :=
    hAccounted sBlock hSBlock ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ hSOp
  obtain ⟨sEntry, _, _, _, _, trace⟩ := hBlocks mBlock hMBlock
  have hIL : LegacySSAGraph.InstsLower mGraph sGraph blockMap envAt sEntry (envAt mBlock.id)
      mBlock.body mBlock.ending sEntry.body (emittedBy mBlock.id) := ⟨_,trace⟩
  obtain ⟨t', sDst', sFlag', sLhs', sRhs', mOp, hMOp, hOpEq, hNe, hCase⟩ :=
    hIL.emitted_sound hInEm
  have hParts := LocatedOp.mk.inj hOpEq
  have hOrigEq : origin = mOp.origin := hParts.1
  have hInstEq := hParts.2
  cases hOrigEq
  cases hInstEq
  exact ⟨hNe, mBlock, hMBlock, mOp, hMOp, rfl, hCase⟩

/-- Backward coverage uses the same derivation as forward lowering. -/
theorem LegacySSAGraph.LowersFrom.plainAdd_accounted {Ty : Type} {lang : LoweringLanguage Ty}
    {mg : MemoryGraph lang} {sg : LegacySSAGraph lang} (lower : sg.LowersFrom mg)
    {sb op} (hb : sb ∈ sg.blocks.toList) (ho : op ∈ sb.body) (plain : op.instruction.IsPlainAdd) :
    ∃ mb ∈ mg.blocks.toList, ∃ m ∈ mb.body,
      m.origin = op.origin ∧ m.instruction.IsPlainAdd ∧ ¬ m.instruction.HasResidualAdd := by
  obtain ⟨bm, ea, overflow, plainBy, _, blocks, _, coverage, _⟩ := lower
  obtain ⟨mb, hm, member⟩ := coverage _ hb _ ho plain
  obtain ⟨_, _, _, _, _, trace⟩ := blocks mb hm
  exact ⟨mb, hm, trace.plain_sound member⟩

/-- Every residual plain addition in `memory` lowers in the same function of `ssa` through
a structural SSA correspondence (`LegacySSAGraph.LowersFrom`):
- the guard block's last instruction is an `addWithOverflow` at the exact same origin and
  width with distinct destinations, operating on the SSA images of the Memory op's arguments;
- the true edge branches with no arguments to an empty `.trap .overflow` block at that origin;
- the false edge supplies the wrapped value to the continuation block, which lowers the
  remaining instructions and terminator of the Memory block;
- every plain SSA add in the graph traces to a non-residual Memory add; and
- every `LegacySSAInst.addWithOverflow` in `ssa` has distinct destinations and traces either to
  that guarded lowering of a residual plain addition or to an existing `MemoryInst.addWithOverflow`
  of the same width at the same origin in `memory` (preventing spurious runtime overflow guards
  on discharged plain additions). -/
def LegacyResidualAddsMatch {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (memory : Memory lang profile) (ssa : LegacySSA lang profile) : Prop :=
  (∀ fn mLocals mGraph, (fn, mLocals, mGraph) ∈ memory.functions →
    mGraph.HasResidualAdd →
      ∃ sLocals sGraph, (fn, sLocals, sGraph) ∈ ssa.functions ∧
        sGraph.LowersFrom mGraph) ∧
  ∀ fn sLocals sGraph, (fn, sLocals, sGraph) ∈ ssa.functions →
    ∀ sBlock ∈ sGraph.blocks.toList, ∀ sOp ∈ sBlock.body,
      match sOp.instruction with
      | .addWithOverflow t dst flag _ _ =>
        dst.id ≠ flag.id ∧
        ∃ mLocals mGraph, (fn, mLocals, mGraph) ∈ memory.functions ∧
          ((mGraph.HasResidualAdd ∧ sGraph.LowersFrom mGraph) ∨
            (¬ mGraph.HasResidualAdd ∧
              ∃ mBlock ∈ mGraph.blocks.toList, ∃ mOp ∈ mBlock.body,
                mOp.origin = sOp.origin ∧
                match mOp.instruction with
                | .addWithOverflow mt .. => mt = t
                | _ => False))
      | _ => True

/-- Every residual plain addition in `memory` has a matching SSA guard bound to the SSA
images of its arguments, its overflow trap block, and its continuation receiving the wrapped value. -/
theorem LegacyResidualAddsMatch.guards_of_residualAdd {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {memory : Memory lang profile} {ssa : LegacySSA lang profile}
    (hMatch : LegacyResidualAddsMatch memory ssa)
    {fn mLocals mGraph} (hFn : (fn, mLocals, mGraph) ∈ memory.functions)
    {mBlock : MemoryBlock lang} (hMBlock : mBlock ∈ mGraph.blocks.toList)
    {mOp : LocatedOp (MemoryInst lang)} (hMOp : mOp ∈ mBlock.body)
    (hRes : mOp.instruction.HasResidualAdd) :
    ∃ t mDst mLhs mRhs sLocals sGraph sLhs sRhs no contBlock contVal envHere opLoads,
      mOp.instruction.ResidualPlainAdd t mDst mLhs mRhs ∧
      (fn, sLocals, sGraph) ∈ ssa.functions ∧
      LegacyAllLoads opLoads ∧
      LegacyReadImage envHere opLoads mLhs sLhs ∧
      LegacyReadImage envHere opLoads mRhs sRhs ∧
      sGraph.GuardsAddWithOverflow t mOp.origin sLhs sRhs no contBlock contVal ∧
      ∀ sBlock ∈ sGraph.blocks.toList, ∀ sOp ∈ sBlock.body,
        sOp.instruction.IsPlainAdd →
          ∃ sourceBlock ∈ mGraph.blocks.toList, ∃ source ∈ sourceBlock.body,
            source.origin = sOp.origin ∧ source.instruction.IsPlainAdd ∧
              ¬ source.instruction.HasResidualAdd := by
  obtain ⟨sLocals, sGraph, hSFn, hLower⟩ :=
    hMatch.1 fn mLocals mGraph hFn ⟨mBlock, hMBlock, mOp, hMOp, hRes⟩
  obtain ⟨t, mDst, mLhs, mRhs, sLhs, sRhs, no, contBlock, contVal, envHere, opLoads,
    hPlain, hLoads, hLhsImg, hRhsImg, hGuard⟩ :=
    hLower.residualAdd_guarded hMBlock hMOp hRes
  exact ⟨t, mDst, mLhs, mRhs, sLocals, sGraph, sLhs, sRhs, no, contBlock, contVal,
    envHere, opLoads, hPlain, hSFn, hLoads, hLhsImg, hRhsImg, hGuard,
    fun _ hb _ ho plain => hLower.plainAdd_accounted hb ho plain⟩

/-- Every `LegacySSAInst.addWithOverflow` in an SSA graph satisfying `LegacyResidualAddsMatch` has
distinct result and overflow-flag destinations. -/
theorem LegacyResidualAddsMatch.addWithOverflow_distinct {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {memory : Memory lang profile} {ssa : LegacySSA lang profile}
    (hMatch : LegacyResidualAddsMatch memory ssa)
    {fn sLocals sGraph} (hFn : (fn, sLocals, sGraph) ∈ ssa.functions)
    {sBlock : LegacySSABlock lang} (hBlock : sBlock ∈ sGraph.blocks.toList)
    {origin : Origin} {t : IntTy} {dst : LegacySSAValue Ty (lang.intTy t)}
    {flag : LegacySSAValue Ty lang.bool} {lhs rhs : LegacySSARead Ty lang.literal (lang.intTy t)}
    (hOp : ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ ∈ sBlock.body) :
    dst.id ≠ flag.id :=
  (hMatch.2 fn sLocals sGraph hFn sBlock hBlock ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ hOp).1

/-- Backward accountability of `LegacyResidualAddsMatch`: every `LegacySSAInst.addWithOverflow` in `ssa`
has distinct destinations and traces in the same function of `memory` to either a matching
guarded residual plain addition (with operand images and continuation) or an existing
`MemoryInst.addWithOverflow` of the same width at the same origin. -/
theorem LegacyResidualAddsMatch.addWithOverflow_accounted {Ty : Type} {lang : LoweringLanguage Ty}
    {profile : Profile} {memory : Memory lang profile} {ssa : LegacySSA lang profile}
    (hMatch : LegacyResidualAddsMatch memory ssa)
    {fn sLocals sGraph} (hFn : (fn, sLocals, sGraph) ∈ ssa.functions)
    {sBlock : LegacySSABlock lang} (hBlock : sBlock ∈ sGraph.blocks.toList)
    {origin : Origin} {t : IntTy} {dst : LegacySSAValue Ty (lang.intTy t)}
    {flag : LegacySSAValue Ty lang.bool} {lhs rhs : LegacySSARead Ty lang.literal (lang.intTy t)}
    (hOp : ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ ∈ sBlock.body) :
    dst.id ≠ flag.id ∧
    ∃ mLocals mGraph, (fn, mLocals, mGraph) ∈ memory.functions ∧
      ∃ mBlock ∈ mGraph.blocks.toList, ∃ mOp ∈ mBlock.body, mOp.origin = origin ∧
        ((∃ mDst mLhs mRhs no contBlock contVal envHere opLoads,
            mOp.instruction.ResidualPlainAdd t mDst mLhs mRhs ∧
            LegacyAllLoads opLoads ∧
            LegacyReadImage envHere opLoads mLhs lhs ∧
            LegacyReadImage envHere opLoads mRhs rhs ∧
            sGraph.BlockGuardsAddWithOverflow sBlock t origin dst flag lhs rhs no contBlock contVal) ∨
          match mOp.instruction with
          | .addWithOverflow mt .. => mt = t
          | _ => False) := by
  obtain ⟨hNe, mLocals, mGraph, hMFn, hCases⟩ :=
    hMatch.2 fn sLocals sGraph hFn sBlock hBlock ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ hOp
  refine ⟨hNe, mLocals, mGraph, hMFn, ?_⟩
  rcases hCases with ⟨_, hLower⟩ | ⟨_, mBlock, hMB, mOp, hMO, hOrig, hInst⟩
  · obtain ⟨_, mBlock, hMB, mOp, hMO, hOrig, hCase⟩ :=
      hLower.addWithOverflow_accounted hBlock hOp
    refine ⟨mBlock, hMB, mOp, hMO, hOrig, ?_⟩
    rcases hCase with hRes | ⟨mDst, mFlag, mLhs, mRhs, _, _, hEq, _, _, _⟩
    · exact .inl hRes
    · rw [hEq]; exact .inr rfl
  · exact ⟨mBlock, hMB, mOp, hMO, hOrig, .inr hInst⟩

/-- All obligations on the concrete SSA output. The final proposition is instantiated
with behavioral refinement at registration and with True for structural realizability. -/
def LegacyBuildsSSAWith (memory : Memory lang profile) (ssa : LegacySSA lang profile) (post : Prop) : Prop :=
  ssa.project = memory.project ∧ ssa.entry = memory.entry ∧ ssa.layouts = memory.layouts ∧
  (ssa.signatures = memory.signatures ∧ ssa.declarations = memory.declarations) ∧
  PreservesOrigins memory.origins ssa.origins ∧ LegacyResidualAddsMatch memory ssa ∧ post

abbrev LegacyBuildsSSAStructure (memory : Memory lang profile) (ssa : LegacySSA lang profile) : Prop :=
  LegacyBuildsSSAWith memory ssa True

def LegacyBuildsSSA (memory : Memory lang profile) (ssa : LegacySSA lang profile) : Prop :=
  LegacyBuildsSSAWith memory ssa
    (BehaviorRefinement (Memory.Execution (language := language)) (LegacySSA.Execution (language := language))
      (Memory.Execution (language := language)).result (LegacySSA.Execution (language := language)).result memory ssa)

theorem LegacyBuildsSSA.residualAddsMatch {memory : Memory lang profile} {ssa : LegacySSA lang profile}
    (built : LegacyBuildsSSA (language := language) memory ssa) :
    LegacyResidualAddsMatch memory ssa :=
  built.2.2.2.2.2.1

/-- BIR formation re-encodes the entry graph. Linked behavior is checked
separately, so unreachable helper bodies can differ. -/
def LegacyBIR.PreservesProgram (ssa : LegacySSA lang profile) (bir : LegacyBIR lang profile) : Prop :=
  BehaviorRefinement (LegacySSA.Execution (language := language)) (LegacyBIR.Execution (language := language))
    (LegacySSA.Execution (language := language)).result (LegacyBIR.Execution (language := language)).result ssa bir

def LegacyBIR.EntryMatches (ssa : LegacySSA lang profile) (bir : LegacyBIR lang profile) : Prop :=
  bir.entry = ssa.entry ∧ bir.declarations = ssa.declarations ∧
  (ssa.memoryView (language := language)).graphAt ssa.entry =
    (bir.memoryView (language := language)).graphAt bir.entry

theorem LegacyBIR.refinesOfViewEq {ssa : LegacySSA lang profile} {bir : LegacyBIR lang profile}
    (same : ssa.memoryView (language := language) = bir.memoryView (language := language)) :
    LegacyBIR.PreservesProgram (language := language) ssa bir := by
  let exec := LegacyBIR.registerExecution (language := language) (lang := lang) (profile := profile)
  change BehaviorRefinement exec exec exec.result exec.result
    (ssa.memoryView (language := language)) (bir.memoryView (language := language))
  rw [same]
  intro safe
  exact ⟨fun state _ reached result => ⟨state, reached, result, rfl⟩,
    fun run infinite => ⟨run, infinite, fun _ => Iff.rfl⟩, safe⟩

def LegacyBuildsBIR (ssa : LegacySSA lang profile) (bir : LegacyBIR lang profile) : Prop :=
  bir.project = ssa.project ∧ bir.TrapSlotsWF ∧ bir.TrapsMatch ssa ∧ PreservesOrigins ssa.origins bir.origins ∧
  bir.frameSlots ≤ profile.maxBIRSlots ∧ LegacyBIR.EntryMatches (language := language) ssa bir ∧
  LegacyBIR.PreservesProgram (language := language) ssa bir

theorem LegacyBuildsBIR.refines {ssa : LegacySSA lang profile} {bir : LegacyBIR lang profile}
    (built : LegacyBuildsBIR (language := language) ssa bir) :
    LegacyBIR.PreservesProgram (language := language) ssa bir :=
  built.2.2.2.2.2.2

/-- Visit only CFG successors of the entry. Each distinct block is expanded at
most once. Fuel covers the entry plus at most two queued edges per block. -/
private def isFinalCall {Ty : Type} {low : LoweringLanguage Ty} : SSAOp low → Bool
  | .located _ (.call ..) => true
  | _ => false

private def isLegacyCall {Ty : Type} {low : LoweringLanguage Ty} (op : LocatedOp (LegacySSAInst low)) : Bool :=
  match op.instruction with | .call .. => true | _ => false

private def legacyReachableCall (graph : LegacyBIRGraph lang) :
    Nat → List BlockId → List BlockId → Bool
  | 0, _, _ | _, [], _ => false
  | fuel + 1, id :: pending, visited =>
    if visited.contains id then legacyReachableCall graph fuel pending visited
    else
      match graph.blocks.find? (·.id == id) with
      | none => legacyReachableCall graph fuel pending visited
      | some block =>
        let hasCall := block.body.any isLegacyCall
        let successors := match block.ending with
          | .jump edge => [edge.target]
          | .branch _ yes no => [yes.target, no.target]
          | .ret _ | .trap _ => []
        hasCall || legacyReachableCall graph fuel (successors ++ pending) (id :: visited)

def LegacyBIR.requiresLCBLinking (bir : LegacyBIR lang profile) : Bool :=
  match AList.lookup bir.functions bir.entry with
  | none => false
  | some (_, graph) => legacyReachableCall graph (2 * graph.blocks.size + 1) [graph.entry] []

/-- Abbreviation for an SSA CFG block. -/
abbrev SSABlock {Ty : Type} (lang : LoweringLanguage Ty) :=
  Block (Sigma (SSAValue Ty)) (SSAOp lang)
    (Terminator (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool))

/-- A specific SSA block `block` guards an `addWithOverflow` of width `t` at `origin`
producing distinct `(dst, flag)` from operands `(lhs, rhs)`, branching on `flag` to an
empty `.trap .overflow origin` block on `true` and supplying the wrapped value `.value dst`
along `no` to continuation block `contBlock` as parameter `contVal` on `false`. -/
def SSAGraph.BlockGuardsAddWithOverflow {Ty : Type} {lang : LoweringLanguage Ty}
    (graph : SSAGraph lang) (block : SSABlock lang)
    (t : IntTy) (origin : Origin)
    (dst : SSAValue Ty (lang.intTy t)) (flag : SSAValue Ty lang.bool)
    (lhs rhs : SSARead Ty lang.literal (lang.intTy t))
    (no : CFGEdge (Sigma (SSARead Ty lang.literal)))
    (contBlock : SSABlock lang) (contVal : SSAValue Ty (lang.intTy t)) : Prop :=
  dst.id ≠ flag.id ∧
  block.body.getLast? = some (.located origin (.addWithOverflow t (.reg dst) (.reg flag) lhs rhs)) ∧
  ∃ yes trapBlock,
    block.ending = .branch (.value flag) yes no ∧
    yes.arguments = [] ∧
    trapBlock ∈ graph.blocks.toList ∧ trapBlock.id = yes.target ∧
    trapBlock.params = [] ∧ trapBlock.body = [] ∧
    trapBlock.ending = .trap .overflow origin ∧
    contBlock ∈ graph.blocks.toList ∧ contBlock.id = no.target ∧
    contBlock.id ≠ trapBlock.id ∧
    no.arguments.map Sigma.fst = contBlock.params.map Sigma.fst ∧
    ∃ idx : Nat,
      no.arguments[idx]? = some (⟨lang.intTy t, .value dst⟩ : Sigma (SSARead Ty lang.literal)) ∧
      contBlock.params[idx]? = some (⟨lang.intTy t, contVal⟩ : Sigma (SSAValue Ty))

def BIR.TrapsMatch {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (ssa : SSA lang profile) (bir : BIR lang profile) : Prop :=
  ∀ fn ∈ ssa.functions, ∀ block ∈ fn.2.2.blocks.toList, ∀ kind origin,
    block.ending = .trap kind origin →
    ∃ after ∈ bir.functions, after.1 = fn.1 ∧
      ∃ next ∈ after.2.2.blocks.toList, next.id = block.id ∧
        ∃ slot, next.ending = .trap slot ∧
          ∃ entry, bir.sites[slot.index]? = some entry ∧ entry.kind = kind ∧ entry.origin = origin

def Memory.InstructionAt (memory : Memory lang profile) (occ : Occurrence)
    (op : LocatedOp (MemoryInst lang)) : Prop :=
  ∃ locals graph block idx,
    (occ.fn, locals, graph) ∈ memory.functions ∧ block ∈ graph.blocks.toList ∧
      block.id = occ.block ∧ occ.slot = .instruction idx ∧ block.body[idx]? = some op

def SSA.InstructionAt (ssa : SSA lang profile) (occ : Occurrence)
    (op : SSAOp lang) : Prop :=
  ∃ locals graph block idx,
    (occ.fn, locals, graph) ∈ ssa.functions ∧ block ∈ graph.blocks.toList ∧
      block.id = occ.block ∧ occ.slot = .instruction idx ∧ block.body[idx]? = some op

def MemoryInst.IsNonResidualPlainAddAt (ty : language.operands.Ty) : MemoryInst lang → Prop
  | .op (opcode := opcode) (ty := result) _ _ _ checks _ =>
    opcode = .arithmetic (.plain .add) ∧ result = ty ∧ checks.all (·.disposition != .residual) = true
  | _ => False

def SSAInst.IsPlainAddAt (ty : language.operands.Ty) : SSAInst lang → Prop
  | .op (opcode := opcode) (ty := result) .. => opcode = .arithmetic (.plain .add) ∧ result = ty
  | _ => False

def SSADest.Disjoint {Ty : Type} {a b : Ty} : SSADest Ty a → SSADest Ty b → Prop
  | .reg left, .reg right => left.id ≠ right.id
  | .place left, .place right => placesDisjoint left right
  | _, _ => True

def SSA.GuardAt (ssa : SSA lang profile) (occ : Occurrence) (t : IntTy) (origin : Origin) : Prop :=
  ∃ locals graph block idx dst flag lhs rhs no next param,
    (occ.fn, locals, graph) ∈ ssa.functions ∧ block ∈ graph.blocks.toList ∧
    block.id = occ.block ∧ occ.slot = .instruction idx ∧ idx + 1 = block.body.length ∧
    block.body[idx]? = some (.located origin (.addWithOverflow t (.reg dst) (.reg flag) lhs rhs)) ∧
    graph.BlockGuardsAddWithOverflow block t origin dst flag lhs rhs no next param

def CheckedAddPair (memory : Memory lang profile) (ssa : SSA lang profile)
    (source target : Occurrence) : Prop :=
  source.fn = target.fn ∧ ∃ origin t,
    (∃ inst, memory.InstructionAt source ⟨origin, inst⟩ ∧ inst.IsResidualPlainAdd t ∧
      ssa.GuardAt target t origin) ∨
    (∃ md mf ml mr dst flag lhs rhs,
      memory.InstructionAt source ⟨origin, .addWithOverflow t md mf ml mr⟩ ∧
      ssa.InstructionAt target (.located origin (.addWithOverflow t dst flag lhs rhs)) ∧
      dst.Disjoint flag)

def PlainAddPair (memory : Memory lang profile) (ssa : SSA lang profile)
    (source target : Occurrence) : Prop :=
  source.fn = target.fn ∧ ∃ origin ty mInst sInst,
    memory.InstructionAt source ⟨origin, mInst⟩ ∧
    ssa.InstructionAt target (.located origin sInst) ∧
    mInst.IsNonResidualPlainAddAt ty ∧ sInst.IsPlainAddAt ty

/-- A finite, injective correspondence accounts for residual guards, existing overflow
instructions and remaining plain additions at their stored positions. -/
def ResidualAddsMatch (memory : Memory lang profile) (ssa : SSA lang profile) : Prop :=
  ∃ pairs : List (Occurrence × Occurrence),
    (pairs.map Prod.fst).Nodup ∧ (pairs.map Prod.snd).Nodup ∧
    (∀ pair ∈ pairs, CheckedAddPair memory ssa pair.1 pair.2 ∨ PlainAddPair memory ssa pair.1 pair.2) ∧
    (∀ occ op, memory.InstructionAt occ op → op.instruction.HasResidualAdd →
      ∃ dst, (occ, dst) ∈ pairs ∧ CheckedAddPair memory ssa occ dst) ∧
    (∀ occ origin t dst flag lhs rhs,
      ssa.InstructionAt occ (.located origin (.addWithOverflow t dst flag lhs rhs)) →
      ∃ src, (src, occ) ∈ pairs ∧ CheckedAddPair memory ssa src occ) ∧
    (∀ occ origin inst ty, ssa.InstructionAt occ (.located origin inst) → inst.IsPlainAddAt ty →
      ∃ src, (src, occ) ∈ pairs ∧ PlainAddPair memory ssa src occ)

/-- All obligations on the concrete SSA output. The final proposition is instantiated
with behavioral refinement at registration and with True for structural realizability. -/
def BuildsSSAWith (memory : Memory lang profile) (ssa : SSA lang profile) (post : Prop) : Prop :=
  ssa.project = memory.project ∧ ssa.entry = memory.entry ∧ ssa.layouts = memory.layouts ∧
  (ssa.signatures = memory.signatures ∧ ssa.declarations = memory.declarations) ∧
  PreservesOrigins memory.origins ssa.origins ∧ ResidualAddsMatch memory ssa ∧ post

def BuildsSSA (memory : Memory lang profile) (ssa : SSA lang profile) : Prop :=
  BuildsSSAWith memory ssa
    (BehaviorRefinement (Memory.Execution (language := language)) (SSA.Execution (language := language))
      (Memory.Execution (language := language)).result (SSA.Execution (language := language)).result memory ssa)

theorem BuildsSSA.residualAddsMatch {memory : Memory lang profile} {ssa : SSA lang profile}
    (built : BuildsSSA (language := language) memory ssa) :
    ResidualAddsMatch memory ssa :=
  built.2.2.2.2.2.1

/-- BIR formation re-encodes the entry graph. Linked behavior is checked
separately, so unreachable helper bodies can differ. -/
def BIR.PreservesProgram (ssa : SSA lang profile) (bir : BIR lang profile) : Prop :=
  BehaviorRefinement (SSA.Execution (language := language)) (BIR.Execution (language := language))
    (SSA.Execution (language := language)).result (BIR.Execution (language := language)).result ssa bir

def BIR.EntryMatches (ssa : SSA lang profile) (bir : BIR lang profile) : Prop :=
  bir.entry = ssa.entry ∧ bir.declarations = ssa.declarations ∧
  (ssa.regView (language := language)).metaView.graphAt ssa.entry =
    (bir.regView (language := language)).metaView.graphAt bir.entry ∧
  AList.lookup (ssa.regView (language := language)).bodies ssa.entry =
    AList.lookup (bir.regView (language := language)).bodies bir.entry

theorem BIR.refinesOfViewEq {ssa : SSA lang profile} {bir : BIR lang profile}
    (same : ssa.regView (language := language) = bir.regView (language := language)) :
    BIR.PreservesProgram (language := language) ssa bir := by
  let exec := registerExecution (language := language) (lang := lang) (profile := profile)
  change BehaviorRefinement exec exec exec.result exec.result
    (ssa.regView (language := language)) (bir.regView (language := language))
  rw [same]
  intro safe
  exact ⟨fun state _ reached result => ⟨state, reached, result, rfl⟩,
    fun run infinite => ⟨run, infinite, fun _ => Iff.rfl⟩, safe⟩

def BuildsBIR (ssa : SSA lang profile) (bir : BIR lang profile) : Prop :=
  bir.project = ssa.project ∧ bir.TrapSlotsWF ∧ bir.TrapsMatch ssa ∧ PreservesOrigins ssa.origins bir.origins ∧
  bir.frameSlots ≤ profile.maxBIRSlots ∧ BIR.EntryMatches (language := language) ssa bir ∧
  BIR.PreservesProgram (language := language) ssa bir

theorem BuildsBIR.refines {ssa : SSA lang profile} {bir : BIR lang profile}
    (built : BuildsBIR (language := language) ssa bir) :
    BIR.PreservesProgram (language := language) ssa bir :=
  built.2.2.2.2.2.2

/-- Visit only CFG successors of the entry. Each distinct block is expanded at
most once. Fuel covers the entry plus at most two queued edges per block. -/
private def reachableCall (graph : BIRGraph lang) :
    Nat → List BlockId → List BlockId → Bool
  | 0, _, _ | _, [], _ => false
  | fuel + 1, id :: pending, visited =>
    if visited.contains id then reachableCall graph fuel pending visited
    else
      match graph.blocks.find? (·.id == id) with
      | none => reachableCall graph fuel pending visited
      | some block =>
        let hasCall := block.body.any isFinalCall
        let successors := match block.ending with
          | .jump edge => [edge.target]
          | .branch _ yes no => [yes.target, no.target]
          | .ret _ | .trap _ => []
        hasCall || reachableCall graph fuel (successors ++ pending) (id :: visited)

#guard_msgs (drop info) in #print axioms reachableCall.eq_1

def BIR.requiresLCBLinking (bir : BIR lang profile) : Bool :=
  match AList.lookup bir.functions bir.entry with
  | none => false
  | some (_, graph) => reachableCall graph (2 * graph.blocks.size + 1) [graph.entry] []


private theorem legacy_hasCall {Ty : Type} {low : LoweringLanguage Ty} (body : List (SSAOp low))
    (ready : ∀ op ∈ body, op.collapseStorageForms = []) :
    (body.filterMap BIR.legacyOp).any isLegacyCall =
      body.any isFinalCall := by
  have head (op : SSAOp low) (storage : op.collapseStorageForms = []) :
      ((BIR.legacyOp op).map isLegacyCall).getD false =
        isFinalCall op := by
    obtain ⟨origin, inst, rfl, regs⟩ := SSAOp.located_registers_of_collapseStorageForms storage
    cases inst with
    | op dst => cases dst <;> rfl
    | addWithOverflow _ dst flag => cases dst <;> cases flag <;> rfl
    | call _ dst =>
      rcases dst with _ | ⟨ty, dst⟩
      · rfl
      · have h := regs ⟨ty, dst⟩ List.mem_cons_self
        cases dst <;> first | contradiction | rfl
    | destructure =>
      simp only [BIR.legacyOp, bind, Option.bind]
      split <;> rfl
    | _ => rfl
  induction body with
  | nil => rfl
  | cons op rest ih =>
    have eq := head op (ready op List.mem_cons_self)
    have tail := ih fun x hx => ready x (List.mem_cons_of_mem _ hx)
    simp only [List.filterMap_cons, List.any_cons, ← eq]
    cases BIR.legacyOp op <;> simp only [Option.map_none, Option.map_some, Option.getD_none,
      Option.getD_some, Bool.false_or, List.any_cons, tail]

private theorem legacy_reachableCall_eq {language : CoreLanguage} {low : LoweringLanguage language.operands.Ty} (graph : BIRGraph low)
    (ready : ∀ b ∈ graph.blocks.toList, ∀ op ∈ b.body, op.collapseStorageForms = [])
    (fuel : Nat) (pending visited : List BlockId) :
    legacyReachableCall (BIR.toLegacyGraph graph) fuel pending visited =
      reachableCall (language := language) graph fuel pending visited := by
  induction fuel generalizing pending visited with
  | zero => rfl
  | succ fuel ih =>
    cases pending with
    | nil => rfl
    | cons id pending =>
      simp only [legacyReachableCall, reachableCall, BIR.toLegacyGraph, ← Array.find?_toList,
        Array.toList_map, List.find?_map, Function.comp_def, BIR.toLegacyBlock]
      split
      · exact ih _ _
      · cases found : graph.blocks.toList.find? (·.id == id) with
        | none => exact ih _ _
        | some block =>
          have b := List.mem_of_find?_eq_some found
          have calls := legacy_hasCall block.body (ready block b)
          have successors :
              (match BIR.legacyTerm block.ending with
                | .jump edge => [edge.target]
                | .branch _ yes no => [yes.target, no.target]
                | .ret _ | .trap _ => []) =
              (match block.ending with
                | .jump edge => [edge.target]
                | .branch _ yes no => [yes.target, no.target]
                | .ret _ | .trap _ => []) := by
            cases block.ending <;> rfl
          simp only [Option.map_some]
          simp only [BIR.toLegacyBlock]
          rw [calls]
          congr 1
          calc
            _ = reachableCall graph fuel _ (id :: visited) := ih _ _
            _ = _ := by
              congr 2

theorem BIR.requiresLCBLinking_toLegacy {language : CoreLanguage} {low : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : BIR low profile) (ready : bir.CollapseStorageReady) :
    bir.toLegacy.requiresLCBLinking = bir.requiresLCBLinking := by
  unfold LegacyBIR.requiresLCBLinking BIR.requiresLCBLinking
  rw [show bir.toLegacy.entry = bir.entry from rfl, BIR.lookup_toLegacy_functions]
  cases found : AList.lookup bir.functions bir.entry with
  | none => rfl
  | some pair =>
    obtain ⟨locals, graph⟩ := pair
    have mem := alist_lookup_mem_local found
    simp only [Option.map_some, BIR.toLegacyGraph, Array.size_map]
    exact legacy_reachableCall_eq graph (ready _ mem) _ _ _

def LCBEncoding (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : LegacyBIR lang profile) (output : LCBInput profile) : Prop :=
  ((Backend.LCBJob.lcbFunctionJob output.body :: List.map Prod.snd output.additionalJobs).map
    (fun job => job.code.symbol.name)).Nodup ∧
  output.sites = bir.sites ∧ output.RuntimeMatches bir.project ∧
  BehaviorRefinement (LegacyBIR.Execution (language := language)) (LCBInput.Execution _ bir.project)
    (LegacyBIR.Execution (language := language)).result (LCBInput.Execution _ bir.project).result bir output ∧
  (List.map Prod.fst bir.functions).Nodup ∧
  (bir.entry :: List.map Prod.fst output.additionalJobs).Nodup ∧
  (∀ fn, fn ∈ List.map Prod.fst bir.functions ↔ fn ∈ bir.entry :: List.map Prod.fst output.additionalJobs) ∧
  bir.requiresLCBLinking = false ∧
  bir.TrapSlotsWF

def EmitsLCB (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (bir : LegacyBIR lang profile) (output : LCBInput profile) : Prop :=
  profile.backend = .lcb ∧
  LeanCompilerBackend.Verified.validateJob (Backend.LCBJob.lcbFunctionJob output.body) = .ok () ∧
  (∀ pair ∈ output.additionalJobs, LeanCompilerBackend.Verified.validateJob pair.2 = .ok ()) ∧
  LCBEncoding language bir output

end Concrete.Interfaces

-- Realize equation lemmas here so importers share the definer’s realization.
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacyBIR.entryState.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacyBIR.hostedResult.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacyBIR.operand.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacyBIR.origins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacyBIR.origins._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BindingEvent.Ready.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BindingEvent.after.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.CFG.origins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LayoutsMatch.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LexRefuses.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIR.operations.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIR.operations._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIR.origins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.InstructionStep.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.InstructionStepWith.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.LayoutsWF.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.MatchingResult.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.OpSignaturesWF.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.ParamSpaceFits.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.ReservationsFit.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.SignatureMatches.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.SignatureMatches._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.SignatureMatches._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.Step.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.TablesWF.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.applyOperation.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.atOffset.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.blockAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.byteRuns.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.classAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.endOwnerView.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.fieldRange.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.firstTrap.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.freshLayouts.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.graphAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.initializedAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.instructionTrap.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.layoutAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.loadBacking.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.loadMaterialized.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.loadValue.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.markWritten.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.materializedMutableLocals.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.mayInitialize.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.origins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.ownerView.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.rangeAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.readArgs.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.readOperands.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.replaceLocal.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.resident.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.rootType.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.storeRuns.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.terminalObservation._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.terminalObservation._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.terminalObservation._sparseCasesOn_7.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.validPlace.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.writeOwnerView.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.zeroRoot.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryFrame.backingRanges.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryInst.HasResidualAdd.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.PreservesOrigins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacyReadImage.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacySSA.origins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacySSA.viewTerm.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacySSAEnv.bindParams.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacySSAEnv.empty.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacySSAEnv.set.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacySSAInst.IsPlainAdd.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Terminator.origins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LegacyWriteDest.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.cfgBindingStarts.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.isLLVMBodyHeader.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.launcherItems.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.llvmModuleDefines.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.llvmModuleGlobals.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.trapDiagnostic.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyArg.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyArgs.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyEdge.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyInst.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyLocals.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyParam.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyPlace.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyTerm.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.storageClass.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIR.logicalInstruction.eq_1

/-! Equation owners for the final SSA and BIR API. -/
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.entryState.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.hostedResult.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.register.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.registerRead.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.registerRead.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.operand.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.decodeArgs.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.decodeArgs.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.decodeDest.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.decodeDest.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.decodeInst.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.decodeInst.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.decodeRegOp.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.decodeRegOp.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegView.bodyAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.regDecl.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.registerDecls.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.maxOf.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.opLifetimeRoots.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.opLifetimeRoots.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.graphBase.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.lowerEdge.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.registerView.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSA.origins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.origins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.TrapSlotsWF.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.TrapsMatch.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSA.regView.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.regView.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegView.opStep.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegView.opTrap.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegView.opTrap.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegView.StepOutcome.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegView.Step.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegView.Initial.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegView.entryState.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegView.terminalObservation.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegView.trapOrigin.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegView.hostedResult.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.registerExecution.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSA.Execution.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.Execution.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSA.InstructionAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.InstructionAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSA.GuardAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSADest.Disjoint.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSADest.Disjoint.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAGraph.BlockGuardsAddWithOverflow.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.ResidualAddsMatch.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BuildsSSAWith.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BuildsSSA.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.PreservesProgram.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.EntryMatches.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BuildsBIR.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.requiresLCBLinking.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.CFG.registerOrigins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.ControlStep.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.ControlStep.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.ControlStep.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.ControlStep.eq_4
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.ControlStep.eq_5
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryInst.IsNonResidualPlainAddAt.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryInst.IsNonResidualPlainAddAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.lowerSSATerm.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.lowerSSATerm.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.hostedOf.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.CheckedAddPair.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.PlainAddPair.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAInst.IsPlainAddAt.eq_1
-- Lean shares these sparse matchers with the earlier Memory definitions.
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Terminator.origins._sparseCasesOn_1.else_eq
