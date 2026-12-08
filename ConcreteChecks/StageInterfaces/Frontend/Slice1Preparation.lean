import ConcreteSpec.StageInterface
import ConcreteSpec.Spec.SliceGrammar
import ConcreteSpec.Surface1
import Concrete.Lex
import Concrete.Parse
import Concrete.IntegratedCore

/-! Controls for registered Slice 1 preparation (brief-v2 step 5).

Every program here comes from bytes through the registered route: the certified lexer
`Lex.lexStream`, the registered `sliceParser sliceOne`, the registered elaborator
`IntegratedCore.elaborate sliceOne` and `AdmissionInput.prepare`. Expected refusals, locations and
prepared programs are written independently: byte offsets, 1-based lines and 1-based byte columns
of the source text, and the Core program the written statements denote. -/

namespace ConcreteChecks.StageInterfaces.Frontend.Slice1Preparation

open Concrete
open ConcreteSpec ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

private def mkSource (bytes : ByteArray) : Source :=
  ⟨Project.singleton mainSourcePath (SourceText.ofBytes bytes.data.toList), ⟨0⟩, sliceOne⟩

/-- What preparation produced: the Core program, each binding's operation and declaration
locations, and the ending location; or the refusal. -/
abbrev Summary := (Decls × List Stmt × Terminator) × List (Surface0.Span × Surface0.Span) × Surface0.Span

/-- A Core program by its components. -/
def parts (prog : Program) : Decls × List Stmt × Terminator := (prog.decls, prog.body, prog.ending)

private def summary (p : StraightProgram) : Summary :=
  (parts (AdmissionView.one p).program,
    p.bindings.map (fun b => (b.operationSpan, b.declarationSpan)), p.endSpan)

private def frontWith (run : ParserView →
    Nat × Option (Except ParseRefusal (Parsed (earlySharedGrammar.value earlySharedGrammar.start))))
    (purpose : SurfacePreparation.Purpose) (bytes : ByteArray) :
    Option (Except RefusalCause StraightProgram) :=
  match Lex.lexStream (mkSource bytes) with
  | .error _ => none
  | .ok stream =>
    match (run stream.parserView).2 with
    | some (.ok out) =>
      match IntegratedCore.elaborate sliceOne out with
      | .error _ => none
      | .ok input =>
        match input.prepare purpose with
        | .error r => some (.error r)
        | .ok core => match core.payload with
          | .straightLine (.one p) _ => some (.ok p)
          | _ => none
    | _ => none

/-- The registered Slice 1 front end through preparation. -/
def prepareFront (purpose : SurfacePreparation.Purpose) (bytes : ByteArray) :
    Option (Except RefusalCause StraightProgram) :=
  frontWith (sliceParser sliceOne).run purpose bytes

private theorem prepareFront_eq_sparse (purpose : SurfacePreparation.Purpose) (bytes : ByteArray) :
    prepareFront purpose bytes = frontWith Parse.KernelEval.runEarlySparse purpose bytes := by
  have hrun : (sliceParser sliceOne).run = Parse.KernelEval.runEarlySparse :=
    funext (Parse.KernelEval.sliceParser_run_eq_sparse_for sliceOne)
  unfold prepareFront
  rw [hrun]

/-- The refusal, if preparation refused. -/
def refusalOf : Option (Except RefusalCause StraightProgram) → Option RefusalCause
  | some (.error r) => some r
  | _ => none

/-- The summary, if preparation succeeded. -/
def summaryOf : Option (Except RefusalCause StraightProgram) → Option Summary
  | some (.ok p) => some (summary p)
  | _ => none

/-- A location on line 1 of a one-line source. -/
private def at_ (start stop : Nat) : Surface0.Span := ⟨start, stop, 1, start + 1, ⟨0⟩⟩

private def file_ (start stop : Nat) : FileSpan := surfaceFileSpan (at_ start stop)

/-- Fallthrough is refused at the closing brace (`Returns@1`), after the earlier statement
prepares. `fn main() -> u8 { let _: u8 = 1; }` -/
theorem fallthrough_at_close :
    refusalOf (prepareFront .admission "fn main() -> u8 { let _: u8 = 1; }".toUTF8) =
      some (.surface (.fallthrough (at_ 33 34))) := by
  rw [prepareFront_eq_sparse]
  decide +kernel

/-- A statement after `return` is refused at that statement's extent (`ReachableBody@1`).
`fn main() -> u8 { return 0; let _: u8 = 1; }` -/
theorem post_terminal_statement :
    refusalOf (prepareFront .admission "fn main() -> u8 { return 0; let _: u8 = 1; }".toUTF8) =
      some (.surface (.unreachable (at_ 28 42))) := by
  rw [prepareFront_eq_sparse]
  decide +kernel

/-- The `unknown-destructure-after-bind` fixture: the pattern's undeclared `T` is refused at
preparation with `Surface1.StructDeclared@1`, at the pattern name (not the constructor) and at
Core position 1, after the one prepared binding, on both purposes.
`fn main() -> u8 { let _: u8 = 0; let T {} = T {}; return 0; }` -/
theorem unknown_destructure_after_bind :
    let bytes := "fn main() -> u8 { let _: u8 = 0; let T {} = T {}; return 0; }".toUTF8
    let expected : RefusalCause :=
      .core .returning (file_ 37 38) [] (.atPosition 1 .binder (.unknownStruct ⟨"T"⟩))
    refusalOf (prepareFront .admission bytes) = some expected ∧
    refusalOf (prepareFront .eligibility bytes) = some expected ∧
    expected.rule = ⟨``ConcreteSpec.Surface1.StructDeclared, 1⟩ := by
  refine ⟨?_, ?_, rfl⟩ <;> (rw [prepareFront_eq_sparse]; decide +kernel)

/-- Negative control: the same refusal located at the constructor's `T` is not what preparation
reports. -/
theorem unknown_destructure_swapped_span_refused :
    refusalOf (prepareFront .admission
        "fn main() -> u8 { let _: u8 = 0; let T {} = T {}; return 0; }".toUTF8) ≠
      some (.core .returning (file_ 44 45) [] (.atPosition 1 .binder (.unknownStruct ⟨"T"⟩))) := by
  rw [prepareFront_eq_sparse]
  decide +kernel

/-- A body ending in `abort()` reports preparation refusals in the aborting context.
`fn main() -> u8 { let T {} = T {}; abort(); }` -/
theorem abort_context :
    refusalOf (prepareFront .admission "fn main() -> u8 { let T {} = T {}; abort(); }".toUTF8) =
      some (.core .aborting (file_ 22 23) [] (.atPosition 0 .binder (.unknownStruct ⟨"T"⟩))) := by
  rw [prepareFront_eq_sparse]
  decide +kernel

/-- Written order within a binding: the binder is checked before the annotation, so the reserved
binder `abort` is refused (`UnreservedLocal@2`) although `S` is undeclared and `y` unbound.
`fn main() -> u8 { let abort: S = y; return 0; }` -/
theorem binder_before_annotation :
    refusalOf (prepareFront .admission "fn main() -> u8 { let abort: S = y; return 0; }".toUTF8) =
      some (.surface (.reservedBinder "abort" (at_ 22 27))) := by
  rw [prepareFront_eq_sparse]
  decide +kernel

/-- The annotation is checked before the right-hand side: undeclared `S` is refused with
`Surface1.StructDeclared@1` before the unbound `y` is resolved.
`fn main() -> u8 { let x: S = y; return 0; }` -/
theorem annotation_before_rhs :
    refusalOf (prepareFront .admission "fn main() -> u8 { let x: S = y; return 0; }".toUTF8) =
      some (.core .returning (file_ 25 26) [] (.atPosition 0 .annotation (.unknownStruct ⟨"S"⟩))) := by
  rw [prepareFront_eq_sparse]
  decide +kernel

/-- Only `abort` is a callable name in Slice 1; another call is an unresolved name.
`fn main() -> u8 { foo(); }` -/
theorem unknown_call :
    refusalOf (prepareFront .admission "fn main() -> u8 { foo(); }".toUTF8) =
      some (.surface (.unknownLocal "foo" (at_ 18 21))) := by
  rw [prepareFront_eq_sparse]
  decide +kernel

/-- A struct may not take a reserved name; the declaration index and name locate it.
`struct Option {}` then `fn main() -> u8 { return 0; }` -/
theorem reserved_struct_name :
    refusalOf (prepareFront .admission "struct Option {}\nfn main() -> u8 { return 0; }".toUTF8) =
      some (.core .returning (file_ 7 13) [] (.reservedStructName 0 ⟨"Option"⟩)) := by
  rw [prepareFront_eq_sparse]
  decide +kernel

/-- Declarations are checked once, in written order, with Core's tie priority at each index
(the repeat, then the reservation): the repeated `S` at declaration 1 is refused before the
reserved `Option` at declaration 2.
`struct S {} struct S {} struct Option {} fn main() -> u8 { return 0; }` -/
theorem declarations_in_written_order :
    refusalOf (prepareFront .admission
        "struct S {} struct S {} struct Option {} fn main() -> u8 { return 0; }".toUTF8) =
      some (.core .returning (file_ 19 20) [] (.duplicateStructName 1 ⟨"S"⟩)) := by
  rw [prepareFront_eq_sparse]
  decide +kernel

/-- Negative control: the later reserved declaration is not the refusal. -/
theorem declarations_later_reserved_not_first :
    refusalOf (prepareFront .admission
        "struct S {} struct S {} struct Option {} fn main() -> u8 { return 0; }".toUTF8) ≠
      some (.core .returning (file_ 31 37) [] (.reservedStructName 2 ⟨"Option"⟩)) := by
  rw [prepareFront_eq_sparse]
  decide +kernel

/-- A repeated declaration precedes the body: the unbound `y` written after it is not reported.
`struct S {} struct S {} fn main() -> u8 { return y; }` -/
theorem declarations_before_body :
    refusalOf (prepareFront .admission
        "struct S {} struct S {} fn main() -> u8 { return y; }".toUTF8) =
      some (.core .returning (file_ 19 20) [] (.duplicateStructName 1 ⟨"S"⟩)) := by
  rw [prepareFront_eq_sparse]
  decide +kernel

/-- Only `abort()` terminates: an unknown call is no terminator, so a declaration refusal is in
the context of the `return` after it.
`struct Option {} fn main() -> u8 { foo(); return 0; }` -/
theorem unknown_call_not_aborting :
    refusalOf (prepareFront .admission
        "struct Option {} fn main() -> u8 { foo(); return 0; }".toUTF8) =
      some (.core .returning (file_ 7 13) [] (.reservedStructName 0 ⟨"Option"⟩)) := by
  rw [prepareFront_eq_sparse]
  decide +kernel

/-- `256 + (257 + 1)`: the atomic left `256` is materialized first (slot 0), the inner addition
takes slot 1 and the outer slot 2, exactly the written slots. Preparation leaves the literal
range to Core, which refuses `256` at position 0.
`fn main() -> u8 { return 256 + (257 + 1); }` -/
theorem atomic_left_prepared :
    let bytes := "fn main() -> u8 { return 256 + (257 + 1); }".toUTF8
    let u8 : Ty := .scalar (.int .u8)
    let prog : Program := ⟨[], [.let_ (.name ⟨0⟩) u8 (.atom (.int .u8 256)),
        .let_ (.name ⟨1⟩) u8 (.add (.int .u8 257) (.int .u8 1)),
        .let_ (.name ⟨2⟩) u8 (.add (.copy ⟨0⟩) (.copy ⟨1⟩))], .ret (.copy ⟨2⟩)⟩
    summaryOf (prepareFront .admission bytes) =
      some (parts prog, [(at_ 25 28, at_ 25 28), (at_ 36 37, at_ 36 37), (at_ 29 30, at_ 29 30)],
        at_ 18 41) ∧
    (match prepareFront .admission bytes with
      | some (.ok p) => some p.trapSites
      | _ => none) = some [(1, at_ 36 37), (2, at_ 29 30)] ∧
    checkProgram prog = .error (.atPosition 0 (.operand 0) (.literalOutOfRange .u8 256)) := by
  refine ⟨?_, ?_, by decide⟩ <;> (rw [prepareFront_eq_sparse]; decide +kernel)

/-- The registered Slice 1 front end through Core admission (`ConcreteSpec.Admission.checkInput`):
the admission refusal, if admission refused. -/
private def admitWith (run : ParserView →
    Nat × Option (Except ParseRefusal (Parsed (earlySharedGrammar.value earlySharedGrammar.start))))
    (bytes : ByteArray) : Option RefusalCause :=
  match Lex.lexStream (mkSource bytes) with
  | .error _ => none
  | .ok stream =>
    match (run stream.parserView).2 with
    | some (.ok out) =>
      match IntegratedCore.elaborate sliceOne out with
      | .error _ => none
      | .ok input =>
        match input.prepare .admission with
        | .error _ => none
        | .ok core => match ConcreteSpec.Admission.checkInput core with
          | .error (.refused cause) => some cause
          | _ => none
    | _ => none

private theorem admit_eq_sparse (bytes : ByteArray) :
    admitWith (sliceParser sliceOne).run bytes = admitWith Parse.KernelEval.runEarlySparse bytes := by
  rw [funext (Parse.KernelEval.sliceParser_run_eq_sparse_for sliceOne)]

/-- Typed selector: a rejected literal is reported at the operand slot that reads it. In
`1 + 256` Core rejects the right operand, and the primary span is the written `256`, not the
operator. `fn main() -> u8 { let x: u8 = 1 + 256; return x; }` -/
theorem rejected_operand_at_its_slot :
    admitWith (sliceParser sliceOne).run "fn main() -> u8 { let x: u8 = 1 + 256; return x; }".toUTF8 =
      some (.core .returning (file_ 34 37) []
        (.atPosition 0 (.operand 1) (.additionOperandType (.int .u8 256) (.atomFailure (.outOfRange .u8 256))))) := by
  rw [admit_eq_sparse]
  decide +kernel

/-- Typed selector with a repeated atom: in `300 + 300` the checker rejects the left read first,
and the selected slot is the left operand. -/
theorem repeated_operand_selects_first_read :
    admitWith (sliceParser sliceOne).run "fn main() -> u8 { let x: u8 = 300 + 300; return x; }".toUTF8 =
      some (.core .returning (file_ 30 33) []
        (.atPosition 0 (.operand 0) (.additionOperandType (.int .u8 300) (.atomFailure (.outOfRange .u8 300))))) := by
  rw [admit_eq_sparse]
  decide +kernel

/-- Negative control: the same refusal at the right operand, or at the operator, is not what
admission reports; only the span differs from the positive control. -/
theorem repeated_operand_swapped_span_refused :
    let reason := Admission.Refusal.atPosition 0 (.operand 0)
      (.additionOperandType (.int .u8 300) (.atomFailure (.outOfRange .u8 300)))
    let reported := admitWith (sliceParser sliceOne).run
      "fn main() -> u8 { let x: u8 = 300 + 300; return x; }".toUTF8
    reported ≠ some (.core .returning (file_ 36 39) [] reason) ∧
      reported ≠ some (.core .returning (file_ 34 35) [] reason) := by
  intro reason reported
  rw [show reported = admitWith Parse.KernelEval.runEarlySparse
    "fn main() -> u8 { let x: u8 = 300 + 300; return x; }".toUTF8 from admit_eq_sparse _]
  constructor <;> decide +kernel

/-- Selected, not searched, for a nonliteral refusal over a repeated atom: in `t + t` with `t : S`
the left read's type is refused, at the left operand's written span. The obligation names the slot;
the renderer projects it. `struct S {} fn main() -> u8 { let t: S = S {}; let y: u8 = t + t; return y; }` -/
theorem repeated_nonliteral_operand_at_its_slot :
    let reason := Admission.Refusal.atPosition 1 (.operand 0)
      (.additionOperandType (.copy ⟨0⟩) (.wrongType (.struct ⟨"S"⟩)))
    let reported := admitWith (sliceParser sliceOne).run
      "struct S {} fn main() -> u8 { let t: S = S {}; let y: u8 = t + t; return y; }".toUTF8
    reported = some (.core .returning (file_ 59 60) [] reason) ∧
      reported ≠ some (.core .returning (file_ 63 64) [] reason) ∧
      reported ≠ some (.core .returning (file_ 61 62) [] reason) := by
  intro reason reported
  rw [show reported = admitWith Parse.KernelEval.runEarlySparse
    "struct S {} fn main() -> u8 { let t: S = S {}; let y: u8 = t + t; return y; }".toUTF8
    from admit_eq_sparse _]
  refine ⟨?_, ?_, ?_⟩ <;> decide +kernel

/-- A returned operand's type is refused at the written operand, not at the `return` statement.
`struct S {} fn main() -> u8 { let t: S = S {}; return t; }` -/
theorem return_operand_at_its_span :
    let reason := Admission.Refusal.atPosition 1 (.operand 0)
      (.expressionType (.scalar (.int .u8)) (.struct ⟨"S"⟩))
    let reported := admitWith (sliceParser sliceOne).run
      "struct S {} fn main() -> u8 { let t: S = S {}; return t; }".toUTF8
    reported = some (.core .returning (file_ 54 55) [] reason) ∧
      reported ≠ some (.core .returning (file_ 47 56) [] reason) := by
  intro reason reported
  rw [show reported = admitWith Parse.KernelEval.runEarlySparse
    "struct S {} fn main() -> u8 { let t: S = S {}; return t; }".toUTF8 from admit_eq_sparse _]
  refine ⟨?_, ?_⟩ <;> decide +kernel

/-- An undeclared constructor is refused at its written struct name, not at the constructor's
extent. `fn main() -> u8 { let x: u8 = T {}; return x; }` -/
theorem unknown_constructor_at_its_name :
    let reason := Admission.Refusal.atPosition 0 .constructorName (.unknownStruct ⟨"T"⟩)
    let reported := admitWith (sliceParser sliceOne).run
      "fn main() -> u8 { let x: u8 = T {}; return x; }".toUTF8
    reported = some (.core .returning (file_ 30 31) [] reason) ∧
      reported ≠ some (.core .returning (file_ 30 34) [] reason) := by
  intro reason reported
  rw [show reported = admitWith Parse.KernelEval.runEarlySparse
    "fn main() -> u8 { let x: u8 = T {}; return x; }".toUTF8 from admit_eq_sparse _]
  refine ⟨?_, ?_⟩ <;> decide +kernel

/-- The registered Slice 1 front end through the unchecked route's `eligibility` and `typing`
edges: `some (some cause)` when either refuses with `.admission (.refused cause)`, `some none`
when both succeed, and `none` otherwise. -/
private def uncheckedWith (run : ParserView →
    Nat × Option (Except ParseRefusal (Parsed (earlySharedGrammar.value earlySharedGrammar.start))))
    (bytes : ByteArray) : Option (Option RefusalCause) :=
  match Lex.lexStream (mkSource bytes) with
  | .error _ => none
  | .ok stream =>
    match (run stream.parserView).2 with
    | some (.ok out) =>
      match IntegratedCore.elaborate sliceOne out with
      | .error _ => none
      | .ok input =>
        match (Interfaces.eligibilityEntry _ sliceOne).run input >>=
            (Interfaces.typingEntry _ sliceOne).run with
        | .error (.admission (.refused cause)) => some (some cause)
        | .error _ => none
        | .ok _ => some none
    | _ => none

private theorem unchecked_eq_sparse (bytes : ByteArray) :
    uncheckedWith (sliceParser sliceOne).run bytes = uncheckedWith Parse.KernelEval.runEarlySparse bytes := by
  rw [funext (Parse.KernelEval.sliceParser_run_eq_sparse_for sliceOne)]

/-- Route agreement (`IntegratedCore.routes_one_agree`), shared refusal: a refusal other than
missing evidence is the same payload on both registered routes. In `1 + 256` both routes refuse
the right operand's literal at its written span.
`fn main() -> u8 { let x: u8 = 1 + 256; return x; }` -/
theorem routes_refuse_with_the_same_payload :
    let cause : RefusalCause := .core .returning (file_ 34 37) []
      (.atPosition 0 (.operand 1) (.additionOperandType (.int .u8 256) (.atomFailure (.outOfRange .u8 256))))
    let bytes := "fn main() -> u8 { let x: u8 = 1 + 256; return x; }".toUTF8
    admitWith (sliceParser sliceOne).run bytes = some cause ∧
      uncheckedWith (sliceParser sliceOne).run bytes = some (some cause) := by
  intro cause bytes
  rw [admit_eq_sparse, unchecked_eq_sparse]
  refine ⟨?_, ?_⟩ <;> decide +kernel

/-- Route agreement, evidence: checked admission stops at position 0 for missing evidence on
`255 + 1`; the unchecked route admits that statement and refuses the out-of-range literal of
position 1, strictly later. -/
theorem unchecked_refuses_strictly_later_after_missing_evidence :
    let bytes := "fn main() -> u8 { let x: u8 = 255 + 1; let _: u8 = 256; return x; }".toUTF8
    admitWith (sliceParser sliceOne).run bytes =
        some (.core .returning (file_ 34 35) [] (.atPosition 0 .operation .additionOverflowUnproven)) ∧
      uncheckedWith (sliceParser sliceOne).run bytes = some (some
        (.core .returning (file_ 51 54) [] (.atPosition 1 (.operand 0) (.literalOutOfRange .u8 256)))) := by
  intro bytes
  rw [admit_eq_sparse, unchecked_eq_sparse]
  refine ⟨?_, ?_⟩ <;> decide +kernel

/-- Changing only the later literal to an in-range value leaves checked admission's evidence
refusal intact and makes unchecked typing succeed. -/
theorem unchecked_later_refusal_is_the_literal :
    let bytes := "fn main() -> u8 { let x: u8 = 255 + 1; let _: u8 = 255; return x; }".toUTF8
    admitWith (sliceParser sliceOne).run bytes =
        some (.core .returning (file_ 34 35) [] (.atPosition 0 .operation .additionOverflowUnproven)) ∧
      uncheckedWith (sliceParser sliceOne).run bytes = some none := by
  intro bytes
  rw [admit_eq_sparse, unchecked_eq_sparse]
  refine ⟨?_, ?_⟩ <;> decide +kernel

/-- The `consume` fixture prepares to the Core program its statements denote, and Core admits it.
`struct S {}` then `fn main() -> u8 { let t: S = S {}; let S {} = move t; return 2; }` -/
theorem consume_prepared_and_admitted :
    let bytes := "struct S {}\nfn main() -> u8 { let t: S = S {}; let S {} = move t; return 2; }".toUTF8
    let prog : Program := ⟨[⟨⟨"S"⟩, false, []⟩],
      [.let_ (.name ⟨0⟩) (.struct ⟨"S"⟩) (.mk ⟨"S"⟩ []),
        .letStruct ⟨"S"⟩ [] (.atom (.move ⟨0⟩))], .ret (.int .u8 2)⟩
    (summaryOf (prepareFront .admission bytes)).map (·.1) = some (parts prog) ∧
      check prog = true := by
  refine ⟨?_, by decide⟩
  rw [prepareFront_eq_sparse]
  decide +kernel

/-- The `use-after-move` fixture: preparation succeeds and Core refuses the second move of `t`
at position 2. -/
theorem use_after_move_left_to_core :
    (summaryOf (prepareFront .admission
        "struct S {}\nfn main() -> u8 { let t: S = S {}; let S {} = move t; let S {} = move t; return 0; }".toUTF8)).map
        (fun s => checkProgram ⟨s.1.1, s.1.2.1, s.1.2.2⟩) =
      some (.error (.atPosition 2 (.operand 0) (.movedBinding ⟨0⟩))) := by
  rw [prepareFront_eq_sparse]
  decide +kernel

/-- The registered Slice 1 front end through the whole admission stage: preparation's refusal,
else Core admission's (`ConcreteSpec.Admission.checkInput`). -/
private def owedWith (run : ParserView →
    Nat × Option (Except ParseRefusal (Parsed (earlySharedGrammar.value earlySharedGrammar.start))))
    (bytes : ByteArray) : Option RefusalCause :=
  match Lex.lexStream (mkSource bytes) with
  | .error _ => none
  | .ok stream =>
    match (run stream.parserView).2 with
    | some (.ok out) =>
      match IntegratedCore.elaborate sliceOne out with
      | .error _ => none
      | .ok input =>
        match input.prepare .admission with
        | .error r => some r
        | .ok core => match ConcreteSpec.Admission.checkInput core with
          | .error (.refused cause) => some cause
          | _ => none
    | _ => none

private theorem owed_eq_sparse (bytes : ByteArray) :
    owedWith (sliceParser sliceOne).run bytes = owedWith Parse.KernelEval.runEarlySparse bytes := by
  rw [funext (Parse.KernelEval.sliceParser_run_eq_sparse_for sliceOne)]

/-- The first failing check of the written-order preparation specification
(`SurfacePreparation.preparationChecks`) of the source the registered front end decodes; `none`
inside when every check holds. -/
private def specWith (run : ParserView →
    Nat × Option (Except ParseRefusal (Parsed (earlySharedGrammar.value earlySharedGrammar.start))))
    (bytes : ByteArray) : Option (Option RefusalCause) :=
  match Lex.lexStream (mkSource bytes) with
  | .error _ => none
  | .ok stream =>
    match (run stream.parserView).2 with
    | some (.ok out) =>
      match IntegratedCore.elaborate sliceOne out with
      | .ok (.pending _ (.one src) _) =>
        some (SurfacePreparation.firstRefusal (SurfacePreparation.preparationChecks src))
      | _ => none
    | _ => none

private theorem spec_eq_sparse (bytes : ByteArray) :
    specWith (sliceParser sliceOne).run bytes = specWith Parse.KernelEval.runEarlySparse bytes := by
  rw [funext (Parse.KernelEval.sliceParser_run_eq_sparse_for sliceOne)]

/-- Stage priority (`FirstApplicableRefusal`): preparation precedes Core. In `256 + y` the unbound
`y` is refused at preparation (`LocalBound@1`) although Core would reject the earlier-written
literal `256`; the written-order specification selects the same check.
`fn main() -> u8 { let x: u8 = 256 + y; return x; }` -/
theorem preparation_before_core :
    let bytes := "fn main() -> u8 { let x: u8 = 256 + y; return x; }".toUTF8
    owedWith (sliceParser sliceOne).run bytes = some (.surface (.unknownLocal "y" (at_ 36 37))) ∧
      specWith (sliceParser sliceOne).run bytes = some (some (.surface (.unknownLocal "y" (at_ 36 37)))) := by
  refine ⟨?_, ?_⟩
  · rw [owed_eq_sparse]; decide +kernel
  · rw [spec_eq_sparse]; decide +kernel

/-- Negative control: the Core refusal of the literal `256` at its operand slot, which `256 + 1`
does receive, is not what admission reports for `256 + y`; the two programs differ only in the
right operand. -/
theorem preparation_before_core_core_refusal_suppressed :
    let reason := Admission.Refusal.atPosition 0 (.operand 0)
      (.additionOperandType (.int .u8 256) (.atomFailure (.outOfRange .u8 256)))
    owedWith (sliceParser sliceOne).run "fn main() -> u8 { let x: u8 = 256 + 1; return x; }".toUTF8 =
        some (.core .returning (file_ 30 33) [] reason) ∧
      owedWith (sliceParser sliceOne).run "fn main() -> u8 { let x: u8 = 256 + y; return x; }".toUTF8 ≠
        some (.core .returning (file_ 30 33) [] reason) := by
  intro reason
  refine ⟨?_, ?_⟩ <;> (rw [owed_eq_sparse]; decide +kernel)

/-- The specification holds on a program that prepares: every written check passes.
`struct S {}` then `fn main() -> u8 { let t: S = S {}; let S {} = move t; return 2; }` -/
theorem consume_every_check_holds :
    specWith (sliceParser sliceOne).run
        "struct S {}\nfn main() -> u8 { let t: S = S {}; let S {} = move t; return 2; }".toUTF8 =
      some none := by
  rw [spec_eq_sparse]; decide +kernel

end ConcreteChecks.StageInterfaces.Frontend.Slice1Preparation
