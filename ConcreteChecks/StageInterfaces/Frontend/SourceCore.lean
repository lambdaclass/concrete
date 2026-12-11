import Concrete.Parse
import Concrete.Frontend.Validate
import Concrete.SourceCoreRefinement
import ConcreteChecks.StageInterfaces.D5Core
import ConcreteChecks.StageInterfaces.D5Frontend

namespace ConcreteChecks.StageInterfaces.Frontend.SourceCore

open Concrete Concrete.Interfaces ConcreteSpec ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

private def profile : Profile := ⟨.lcb, .x86_64Linux, 8, 4096, 1000000⟩
private abbrev passes := D5Core.corePasses slice0 profile
private abbrev frontend := registry passes

private def pending (project : Project) (ast : Surface0.Program) : AdmissionInput (sliceLanguage slice0) :=
  .pending project (.zero ast) rfl

private theorem parsedSpans {bytes : ByteArray} {ast : Surface0.Program}
    (parsed : Parse.parseBytes bytes = .ok ast) :
    ProgramSpansBind (Parse.sourceOfBytes bytes).project ast := by
  let source := Parse.sourceOfBytes bytes
  let parser : ParserEngine earlySharedGrammar := sliceParser slice0
  change Parse.parseWith Lex.lexStream parser source = .ok ast at parsed
  unfold Parse.parseWith at parsed
  cases lexed : Lex.lexStream source with
  | error => simp [lexed, Except.mapError, Bind.bind, Except.bind] at parsed
  | ok stream =>
    simp only [lexed, Except.mapError, Bind.bind, Except.bind, Parse.parseStreamFor,
      Parse.parseStreamWithRefusalFor] at parsed
    cases hrun : (parser.run stream.parserView).2 with
    | none => rw [hrun] at parsed; cases parsed
    | some outcome =>
      cases outcome with
      | error => rw [hrun] at parsed; cases parsed
      | ok treeOutput =>
        have lexProof := Lex.Bridge.lexStream_lexes lexed
        have streamSource : stream.source = source := Parse.lexStream_source_eq lexed
        have slice : stream.parserView.source.slice = slice0 := by
          change stream.source.slice = slice0
          rw [streamSource]
          rfl
        obtain ⟨_, same, tree, ast', treeEq, decoded, _, spans⟩ :=
          earlyParser_elaborationDomain parser stream.parserView treeOutput
            slice (Lexes.tokensOrdered lexProof) hrun
        change Elab.surfaceProgram tree = some ast' at decoded
        rw [hrun] at parsed
        dsimp only at parsed
        rw [treeEq] at parsed
        dsimp only at parsed
        rw [decoded] at parsed
        cases parsed
        change treeOutput.source = stream.source at same
        rwa [same, streamSource] at spans

private def span (start stop : Nat) : Surface0.Span := ⟨start, stop, 1, start + 1, ⟨0⟩⟩
private def lit (n lo hi : Nat) : Surface0.Expr := .integer n none (span lo hi)
private def singleReturn (expr : Surface0.Expr) (semi close : Nat) : Surface0.Program :=
  ⟨"main", span 3 7, [.ret expr (span 18 (semi + 1))], span close (close + 1)⟩

private def refusalBytes := "fn main() -> u8 { return 256; }".toUTF8
private def refusalAst := singleReturn (lit 256 25 28) 28 30
private def refusalProject := (Parse.sourceOfBytes refusalBytes).project

private def refusalCore : Slice0Core :=
  (frontend.eligibility.run (pending refusalProject refusalAst)).toOption.get (by decide +kernel)

private def isTypingRefusal (result : Except StageFailure Slice0Core) : Bool :=
  match result with
  | .error (.admission (.refused (.core .slice0 _ _ (.atPosition 0 (.operand 0) (.literalOutOfRange .u8 256))))) =>
    true
  | _ => false

theorem outOfRangeReturn_staticRefusal :
    Parse.parseBytes refusalBytes = .ok refusalAst ∧
    frontend.eligibility.run (pending refusalProject refusalAst) = .ok refusalCore ∧
    isTypingRefusal (frontend.typing.run refusalCore) = true := by
  refine ⟨Parse.KernelEval.parseBytes_eq_ok_of_sparse ?_, rfl, rfl⟩
  decide +kernel

private def orderBytes := "fn main() -> u8 { return ((1 + 1) + (255 + 1)) + (254 + 2); }".toUTF8
private def orderProject := (Parse.sourceOfBytes orderBytes).project
private def orderAst := singleReturn
  (.add (.add (.add (lit 1 27 28) (lit 1 31 32) (span 29 30))
              (.add (lit 255 37 40) (lit 1 43 44) (span 41 42)) (span 34 35))
        (.add (lit 254 50 53) (lit 2 56 57) (span 54 55)) (span 47 48)) 58 60

private def overflowBytes := "fn main() -> u8 { return 255 + 1; }".toUTF8
private def overflowProject := (Parse.sourceOfBytes overflowBytes).project
private def overflowAst := singleReturn (.add (lit 255 25 28) (lit 1 31 32) (span 29 30)) 32 34

private theorem orderParsed : Parse.parseBytes orderBytes = .ok orderAst :=
  Parse.KernelEval.parseBytes_eq_ok_of_sparse (by decide +kernel)

private theorem overflowParsed : Parse.parseBytes overflowBytes = .ok overflowAst :=
  Parse.KernelEval.parseBytes_eq_ok_of_sparse (by decide +kernel)

private def mapReturn (f : Surface0.Expr → Surface0.Expr) (ast : Surface0.Program) : Surface0.Program :=
  { ast with body := ast.body.map fun st => match st with
    | .ret expr pos => .ret (f expr) pos
    | .bind .. => st }

private theorem mapReturn_spans {project : Project} {ast : Surface0.Program}
    (f : Surface0.Expr → Surface0.Expr)
    (preserve : ∀ expr, ExprSpansBind project expr → ExprSpansBind project (f expr))
    (spans : ProgramSpansBind project ast) : ProgramSpansBind project (mapReturn f ast) := by
  refine ⟨spans.1, ?_, spans.2.2⟩
  intro st member
  obtain ⟨original, belongs, rfl⟩ := List.mem_map.mp member
  have originalSpans := spans.2.1 original belongs
  cases original with
  | bind => exact originalSpans
  | ret expr pos => exact ⟨preserve expr originalSpans.1, originalSpans.2⟩

/-- Plant the wrong evaluation order before invoking the registered producer.
Both inner additions overflow, and exchanging the outer operands leaves their
sum unchanged whenever both evaluations succeed. -/
private def swapOperands : Surface0.Expr → Surface0.Expr
  | .add lhs rhs pos => .add rhs lhs pos
  | expr => expr

/-- Plant an unchecked u8 addition for literal operands. The unsigned wrapping
sum replaces the checked computation at its original operator span. -/
private def uncheckedLiteralAdd : Surface0.Expr → Surface0.Expr
  | .add (.integer a _ _) (.integer b _ _) pos => .integer ((a + b) % 256) none pos
  | expr => expr

private def swappedAst := mapReturn swapOperands orderAst
private def uncheckedAst := mapReturn uncheckedLiteralAdd overflowAst

private theorem swappedSpans : ProgramSpansBind orderProject swappedAst :=
  mapReturn_spans swapOperands (fun expr valid => by
    cases expr with
    | add => exact ⟨valid.2.1, valid.1, valid.2.2⟩
    | _ => exact valid) (parsedSpans orderParsed)

private theorem uncheckedSpans : ProgramSpansBind overflowProject uncheckedAst :=
  mapReturn_spans uncheckedLiteralAdd (fun expr valid => by
    cases expr with
    | add lhs rhs =>
      cases lhs <;> cases rhs <;> first | exact valid | exact valid.2.2
    | _ => exact valid) (parsedSpans overflowParsed)

private def accepted (project : Project) (ast : Surface0.Program) : Option Slice0Core :=
  ((frontend.eligibility.run (pending project ast)).bind frontend.typing.run).toOption

private theorem accepted_edges {project : Project} {ast : Surface0.Program} {core : Slice0Core}
    (success : accepted project ast = some core) :
    ∃ prepared, frontend.eligibility.run (pending project ast) = .ok prepared ∧
      frontend.typing.run prepared = .ok core := by
  unfold accepted at success
  cases ran : frontend.eligibility.run (pending project ast) with
  | error => rw [ran] at success; cases success
  | ok prepared =>
    refine ⟨prepared, rfl, ?_⟩
    rw [ran] at success
    change (frontend.typing.run prepared).toOption = some core at success
    cases typed : frontend.typing.run prepared <;> rw [typed] at success <;> cases success
    rfl

open D5Frontend (frontendPasses w1Ast w1Input w1Stream w1_parse_ok w1_elab_ok
  w1_edge_contracts mutantE1 w1WrongInput mutantE1_value_corrupt_rejected)

private theorem eligibilityTypingOutputs (bundle : Passes slice0 D5Frontend.d5Profile)
    (input : AdmissionInput (sliceLanguage slice0))
    (ok : (((registry bundle).eligibility.run input).bind (registry bundle).typing.run).isOk = true) :
    ∃ prepared core, (registry bundle).eligibility.run input = .ok prepared ∧
      (registry bundle).typing.run prepared = .ok core := by
  cases eligible : (registry bundle).eligibility.run input with
  | error _ => simp [eligible, Except.bind, Except.isOk, Except.toBool] at ok
  | ok prepared =>
    cases typed : (registry bundle).typing.run prepared with
    | error _ => simp [eligible, typed, Except.bind, Except.isOk, Except.toBool] at ok
    | ok core => exact ⟨prepared, core, rfl, typed⟩

theorem registeredParseRefines :
    (registry frontendPasses).parser.run w1Stream = .ok w1Ast ∧
    ∃ prepared core, (registry frontendPasses).eligibility.run w1Input = .ok prepared ∧
      (registry frontendPasses).typing.run prepared = .ok core ∧
      ∃ tree program,
        cast (sliceGrammarStartShape slice0) w1Ast.tree = .inl tree ∧
        Elab.surfaceProgram tree = some program ∧
        PreparedSlice0Refines w1Ast.source.project program core := by
  obtain ⟨prepared, core, eligible, typed⟩ :=
    eligibilityTypingOutputs frontendPasses w1Input (by decide +kernel)
  exact ⟨w1_parse_ok, prepared, core, eligible, typed,
    registeredSlice0Parsed_refines frontendPasses rfl w1_edge_contracts.2.2.2.2.1
      w1_elab_ok eligible typed⟩

/-- The value-corrupting elaborator passes the run premises of the parse-tree
theorem on the same parser output, but cannot supply its wiring equation. -/
theorem wrongElaboratorRejected :
    (registry mutantE1).parser.run w1Stream = .ok w1Ast ∧
    Parsed.ElaborationDomain slice0 w1Ast ∧
    (registry mutantE1).elaborator.run w1Ast = .ok w1WrongInput ∧
    (∃ prepared core, (registry mutantE1).eligibility.run w1WrongInput = .ok prepared ∧
      (registry mutantE1).typing.run prepared = .ok core) ∧
    mutantE1.elaborate ≠ IntegratedCore.elaborate slice0 :=
  ⟨w1_parse_ok, w1_edge_contracts.2.2.2.2.1, rfl,
    eligibilityTypingOutputs mutantE1 w1WrongInput (by decide +kernel),
    fun wiring => mutantE1_value_corrupt_rejected
      (Concrete.Frontend.Validate.elaborator_sound mutantE1 wiring)⟩

private theorem preparedObservation {project : Project} {ast : Surface0.Program} {core : Slice0Core}
    {o : ConcreteSpec.Transition.Observation} (valid : ProgramSpansBind project ast)
    (acceptedCore : accepted project ast = some core)
    (seen : Slice0Source.observe (project, ast) (.done (Slice0Source.eval ast)) = some o) :
    PreparedSlice0Refines project ast core ∧ CoreInput.Execution.observes core o := by
  have ready := Frontend.Validate.programSpansBind_ready valid
  obtain ⟨prepared, eligible, typed⟩ := accepted_edges acceptedCore
  have refines := registeredSlice0Frontend_refines passes ready eligible typed
  have eligibleWF := (eligibilityEntry_validated (sliceLanguage slice0) slice0).1 _ _ ready eligible
  have typedWF := (IntegratedCore.typingEntry_validated (sliceLanguage slice0) slice0).1 _ _
    eligibleWF.1 typed
  have wf : core.UncheckedWF := typedWF.1.2
  obtain ⟨view, represents, _⟩ := wf.2.2
  obtain ⟨_, actual, _, observes⟩ := IntegratedCore.Agreement.unchecked_agreement wf view represents
  obtain ⟨q, reached, finished⟩ := (observes actual).mpr rfl
  obtain ⟨s, path, result, _⟩ := (refines.2 refines.1).1 q actual reached finished
  have same := Option.some.inj ((Slice0Source.observes_iff.mp ⟨s, path, result⟩).symm.trans seen)
  exact ⟨refines, (observes o).mpr same.symm⟩

private theorem mutatedObservation {project : Project} {ast : Surface0.Program} {core : Slice0Core}
    {o wrong : ConcreteSpec.Transition.Observation}
    (expected : Slice0Source.observe (project, ast) (.done (Slice0Source.eval ast)) = some o)
    (observed : CoreInput.Execution.observes core wrong) (different : o ≠ wrong) :
    ¬ PreparedSlice0Refines project ast core := by
  rintro ⟨safe, refines⟩
  obtain ⟨q, reached, finished⟩ := observed
  obtain ⟨s, path, result, _⟩ := (refines safe).1 q wrong reached finished
  exact different (Option.some.inj (expected.symm.trans (Slice0Source.observes_iff.mp ⟨s, path, result⟩)))

private def trapAt (position column : Nat) : ConcreteSpec.Transition.Observation :=
  let site : ConcreteSpec.Transition.DiagnosticSite := ⟨⟨position⟩, ⟨"main.con", 1, column⟩⟩
  .trapped 134 .overflow site (ConcreteSpec.Transition.renderTrapLine .overflow site).toUTF8

private def orderCore := (accepted orderProject orderAst).get (by decide +kernel)
private def swappedCore := (accepted orderProject swappedAst).get (by decide +kernel)
private def overflowCore := (accepted overflowProject overflowAst).get (by decide +kernel)
private def uncheckedCore := (accepted overflowProject uncheckedAst).get (by decide +kernel)

theorem swappedOperandsRejected :
    PreparedSlice0Refines orderProject orderAst orderCore ∧
    CoreInput.Execution.observes orderCore (trapAt 1 42) ∧
    CoreInput.Execution.observes swappedCore (trapAt 0 55) ∧
    ¬ PreparedSlice0Refines orderProject orderAst swappedCore := by
  have original := preparedObservation (parsedSpans orderParsed) (core := orderCore) (o := trapAt 1 42) rfl rfl
  have mutant := preparedObservation swappedSpans (core := swappedCore) (o := trapAt 0 55) rfl rfl
  exact ⟨original.1, original.2, mutant.2, mutatedObservation (o := trapAt 1 42) rfl mutant.2 (by
    intro same
    have position := congrArg (fun o : ConcreteSpec.Transition.Observation => match o with
      | .trapped _ _ site _ => site.id.id
      | _ => 0) same
    change (1 : Nat) = 0 at position
    omega)⟩

theorem droppedOverflowCheckRejected :
    PreparedSlice0Refines overflowProject overflowAst overflowCore ∧
    CoreInput.Execution.observes overflowCore (trapAt 0 30) ∧
    CoreInput.Execution.observes uncheckedCore (.returned 0 ByteArray.empty) ∧
    ¬ PreparedSlice0Refines overflowProject overflowAst uncheckedCore := by
  have original := preparedObservation (parsedSpans overflowParsed) (core := overflowCore) (o := trapAt 0 30) rfl rfl
  have mutant := preparedObservation uncheckedSpans (core := uncheckedCore) (o := .returned 0 ByteArray.empty) rfl rfl
  exact ⟨original.1, original.2, mutant.2, mutatedObservation (o := trapAt 0 30) rfl mutant.2 (by intro same; cases same)⟩

private def overflowPrepared : Slice0Core :=
  (frontend.eligibility.run (pending overflowProject overflowAst)).toOption.get (by decide +kernel)

/-- Replace the produced checked add with its wrapped value, retaining the
destination, operation span, and return of that destination. -/
private def dropProducedOverflowCheck (core : Slice0Core) : Slice0Core :=
  match core.payload with
  | .straightLine (.zero program) same =>
    match program.bindings with
    | [⟨⟨dest, .add (.lit a) (.lit b)⟩, op, decl, _, name⟩] =>
      let binding : LocatedBinding := ⟨⟨dest, .atom (.lit ((a + b) % 256))⟩, op, decl, (), name⟩
      let view := AdmissionView.zero { program with bindings := [binding] }
      (CoreInput.packRawWithWork core.project core.slice view same).finish
    | _ => core
  | _ => core

private def overflowMutant := dropProducedOverflowCheck overflowPrepared

/-- Compute a silent execution prefix and retain the dispatcher's step equations. -/
private def silentPrefix {O : Exec.Operands} (program : Exec.Program O) (fuel : Nat)
    (start : Exec.Config O) :
    { stop : Exec.Config O //
      ConcreteSpec.Transition.Steps (fun p q => Exec.step program p = some (.next q)) start stop } :=
  match fuel with
  | 0 => ⟨start, .nil _⟩
  | fuel + 1 =>
    match tick : Exec.step program start with
    | some (.next next) =>
      let rest := silentPrefix program fuel next
      ⟨rest.val, .cons tick rest.property⟩
    | _ => ⟨start, .nil _⟩

theorem producedOverflowCheckRejected :
    frontend.eligibility.run (pending overflowProject overflowAst) = .ok overflowPrepared ∧
    frontend.typing.run overflowPrepared = .ok overflowCore ∧
    frontend.typing.run overflowMutant = .ok overflowMutant ∧
    PreparedSlice0Refines overflowProject overflowAst overflowCore ∧
    CoreInput.Execution.observes overflowMutant (.returned 0 ByteArray.empty) ∧
    ¬ PreparedSlice0Refines overflowProject overflowAst overflowMutant := by
  have original := preparedObservation (parsedSpans overflowParsed) (core := overflowCore)
    (o := trapAt 0 30) rfl rfl
  let machine := overflowMutant.machineProgram
  let execution := silentPrefix machine.body 16 machine.initial
  have mutant := (CoreInput.safe_of_silent_path (core := overflowMutant) execution.property
    (f := .returned (.scalar (.int .u8 0))) (hosted := .returned 0)
    (result := .returned 0 ByteArray.empty) rfl rfl rfl).2 _ |>.mpr rfl
  exact ⟨rfl, rfl, rfl, original.1, mutant,
    mutatedObservation (o := trapAt 0 30) rfl mutant (by intro same; cases same)⟩

/-- Start with the registered parser and source handoff and change only the
fresh binder's identity and the matching read. The raw adapter produces the
packed evidence for that sparse Core input. -/
private def sparseCore (width : Nat) :
    Option (ConcreteSpec.WorkM (CoreInput (sliceLanguage slice0))) := do
  let bytes := "fn main() -> u8 { let x: u8 = 1; return x; }".toUTF8
  let project := (Concrete.Parse.sourceOfBytes bytes).project
  let ast ← (Concrete.Parse.parseBytes bytes).toOption
  let prepared ← (frontend.eligibility.run (pending project ast)).toOption
  let .straightLine (.zero view) _ := prepared.payload | none
  let [row] := view.bindings | none
  let x : ConcreteSpec.Var := ⟨2 ^ width - 2⟩
  let row := { row with statement := { row.statement with x := x } }
  let sparse := { view with bindings := [row], ret := .var x }
  return CoreInput.packRawWithWork project slice0 (.zero sparse) rfl

#eval show IO Unit from do
  for width in [16, 64, 256, 1024] do
    let some adapted := sparseCore width | throw (IO.userError "sparse Core producer failed")
    let input := adapted.finish
    let n := input.admissionWorkSize
    let static := input.checkStaticWithWork
    let checked := ConcreteSpec.Admission.checkInputWithWork input
    unless static.result.isOk && checked.result.isOk do
      throw (IO.userError s!"sparse Core refused at identity width {width}")
    unless static.cost ≤ 24 * n && checked.cost ≤ 24 * n do
      throw (IO.userError s!"sparse Core charged {static.cost}/{checked.cost} at input width {n}")
    IO.println s!"sparse Core width={n} raw adapter={adapted.cost} static={static.cost} checked={checked.cost}"

end ConcreteChecks.StageInterfaces.Frontend.SourceCore
