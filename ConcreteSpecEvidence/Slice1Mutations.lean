import ConcreteSpec.Proofs.Checker
import ConcreteSpec.Proofs.CoreRefusal
import ConcreteSpec.Proofs.Surface1
import ConcreteSpec.Spec.Slice1SourceSemantics
import ConcreteSpec.StageInterface
import ConcreteSpec.Surface1Elaboration

/-!
# Slice 1 rule-breaking mutation controls (R-0499)

R-0499 asks for the checker-judgment correspondence of slice 1 "with positive and rule-breaking
mutation controls". `check_iff` and `checkProgramWith_error_iff_refused` state the correspondence
for every program. This module shows what it covers. Two positive written programs, one ending in
`return` and one in `abort();`, are admitted. Each control applies a single statement edit to a
positive program, breaking one slice 1 rule, and the following hold:

* the registered preparation (`Surface1.elaborateChecked`) still elaborates the mutant, except for
  the `StructDeclared` control, which preparation refuses;
* the Core checker refuses it with exactly the expected refusal: statement position, written
  occurrence and reason;
* the declarative first-refusal relation `CoreRefused` holds with the same refusal
  (`refusedWith_sound`, for all programs);
* the refusal cites the targeted rule and revision through the registered citation
  (`StageInterface.RefusalCause.rule`), with the context that preparation derives from the body
  (`SurfacePreparation.bodyContext`);
* where the rule prevents a runtime fault, the independent source semantics (`Slice1Source.run`)
  and Core's `run` on the elaborated program both reach that fault. Use after move gets stuck on
  a moved slot, a copy of a linear value or a move of a byte gets stuck on the wrong read mode,
  and unproven addition traps. The live-linear-at-return, unused-before-abort and linear-wildcard
  rules are static disciplines: their mutants run to the same terminal as the base, and each
  control records that terminal.

A base and a mutant differ only by their `Edit`, so a refusal can only come from the edited
statement or its effect on later checks. The written programs place every location at one span;
the R-0425 driver checks locations (`scripts/checks/compiler/slice1_driver.lean`).

`OwnershipRule.FreshBinder` and `FreshPattern` have no control here: preparation assigns fresh
Core identities, so no slice 1 source breaks them (docs/proposals/slice1-spec-plan.md, F4).
-/

namespace ConcreteSpecEvidence.Slice1Mutations
open ConcreteSpec
open ConcreteSpec.Surface1 (SourceProgram Statement elaborate SourcePermitted)
open ConcreteSpec.Surface1.Witness (span program int bind typed destructureTail retAst call sTy)
open ConcreteSpec.Admission (Refusal Locus Reason)
open ConcreteSpec.Core (RuleId)

/-! ### The positive programs -/

/-- `let t: S = S {};` -/
def make : Statement := bind "t" (typed sTy) (.construct "S" span span)
/-- `let u: S = move t;` -/
def pass : Statement := bind "u" (typed sTy) (.move "t" span span)
/-- `let S {} = move u;` -/
def take : Statement := bind "S" destructureTail (.move "u" span span)
/-- `let x: u8 = 20;` -/
def byte : Statement := bind "x" (typed Surface1.u8) (int 20)
/-- `return x + 22;` -/
def answer : Statement := retAst (.add (.local "x" span) (int 22) span)

/-- `struct S {} fn main() -> u8 { let t: S = S {}; let u: S = move t; let S {} = move u;
let x: u8 = 20; return x + 22; }` -/
def returning : SourceProgram := program ["S"] [make, pass, take, byte, answer]

/-- `struct S {} fn main() -> u8 { let t: S = S {}; let u: S = move t; let S {} = move u;
abort(); }` -/
def aborting : SourceProgram := program ["S"] [make, pass, take, call "abort"]

theorem returning_permitted : SourcePermitted returning := by decide
theorem aborting_permitted : SourcePermitted aborting := by decide

/-- Both positive programs run to the same terminal in the source semantics and in Core. -/
theorem positives_run :
    Slice1Source.run returning = .done (.returned 42) ∧
      ((elaborate returning).map fun out => run out.core 6) = some (.done (.returned 42)) ∧
      Slice1Source.run aborting = .done (.trapped .abort span) ∧
      ((elaborate aborting).map fun out => run out.core 5) =
        some (.done (.trapped .abort ⟨3⟩)) := by
  decide

/-! ### Edits and the refusal they cause -/

/-- One statement edit of a written body. -/
inductive Edit where
  | replace (index : Nat) (statement : Statement)
  | erase (index : Nat)
  | insert (index : Nat) (statement : Statement)

def Edit.apply : Edit → List Statement → List Statement
  | .replace i s, body => body.set i s
  | .erase i, body => body.eraseIdx i
  | .insert i s, body => body.insertIdx i s

def mutate (base : SourceProgram) (edit : Edit) : SourceProgram :=
  { base with body := edit.apply base.body }

/-- Preparation elaborates the program and the Core checker refuses it with exactly `r`. -/
def refusedWith (src : SourceProgram) (r : Refusal) : Bool :=
  match elaborate src with
  | none => false
  | some out =>
    match checkProgram out.core with
    | .ok _ => false
    | .error found => decide (found = r)

/-- A checker refusal is the declarative first refusal, for every program. -/
theorem refusedWith_sound {src : SourceProgram} {r : Refusal} (h : refusedWith src r = true) :
    ∃ out, elaborate src = some out ∧ checkProgram out.core = .error r ∧
      CoreRefused .static out.core r := by
  unfold refusedWith at h
  split at h
  · cases h
  · rename_i out hout
    split at h
    · cases h
    · rename_i found hfound
      have : found = r := of_decide_eq_true h
      subst this
      exact ⟨out, hout, hfound,
        (checkProgramWith_error_iff_refused .static out.core found).mp hfound⟩

/-- The rule the registered citation names for a Core refusal of `src`, with the context
preparation derives from its body. The primary location does not affect the rule. -/
def citedRule (src : SourceProgram) (r : Refusal) : RuleId :=
  (StageInterface.RefusalCause.core (StageInterface.SurfacePreparation.bodyContext src.body)
    (StageInterface.surfaceFileSpan span) [] r).rule

/-- The terminal a program reaches in both semantics: the source result, and Core's outcome on the
elaborated program with enough fuel. -/
def runsTo (src : SourceProgram) (source : Slice1Source.Result) (core : Outcome) : Bool :=
  decide (Slice1Source.run src = source) &&
    ((elaborate src).map fun out => decide (run out.core (out.core.body.length + 1) = core)).getD false

/-- A mutation control: a single edit to a positive program, the refusal it must cause, the
rule that refusal cites, and the terminal the mutant reaches when it runs anyway. -/
structure Control where
  base : SourceProgram
  edit : Edit
  refusal : Refusal
  rule : RuleId
  source : Slice1Source.Result
  core : Outcome

def Control.mutant (c : Control) : SourceProgram := mutate c.base c.edit

def Control.holds (c : Control) : Bool :=
  decide (SourcePermitted c.base) && refusedWith c.mutant c.refusal &&
    decide (citedRule c.mutant c.refusal = c.rule) && runsTo c.mutant c.source c.core

/-! ### The controls -/

private def readAllowed : RuleId := ⟨``Core.OwnershipRule.ReadAllowed, 1⟩

/-- Use after move: consume `u` twice. The second destructure reads a moved slot. -/
def useAfterMove : Control :=
  ⟨returning, .insert 3 take, .atPosition 3 (.operand 0) (.movedBinding ⟨1⟩), readAllowed,
    .stuck .movedRead, .stuck .movedRead⟩

/-- A linear local read without `move`: `let S {} = u;`. -/
def copyOfLinear : Control :=
  ⟨returning, .replace 2 (bind "S" destructureTail (.local "u" span)),
    .atPosition 2 (.operand 0) (.copyOfLinear ⟨1⟩), readAllowed, .stuck .wrongMode, .stuck .wrongMode⟩

/-- `move` of a byte: `return move x + 22;`. -/
def moveOfCopy : Control :=
  ⟨returning, .replace 4 (retAst (.add (.move "x" span span) (int 22) span)),
    .atPosition 4 (.operand 0) (.moveOfCopy ⟨2⟩), readAllowed, .stuck .wrongMode, .stuck .wrongMode⟩

/-- `u` is never consumed and is still live at `return`. -/
def liveAtReturn : Control :=
  ⟨returning, .erase 2, .atPosition 4 .operation (.liveLinearBinding ⟨1⟩),
    ⟨``Core.OwnershipRule.ReturnDischarged, 1⟩, .done (.returned 42), .done (.returned 42)⟩

/-- `u` is never used before `abort();`. -/
def unusedBeforeAbort : Control :=
  ⟨aborting, .erase 2, .atPosition 2 .operation (.unusedBinding ⟨1⟩), ⟨``AbortReady, 1⟩,
    .done (.trapped .abort span), .done (.trapped .abort ⟨2⟩)⟩

/-- A linear value discarded by a wildcard: `let _: S = move u;`. -/
def linearWildcard : Control :=
  ⟨returning, .replace 2 (bind "_" (typed sTy) (.move "u" span span)),
    .atPosition 2 .binder (.discardLinear sTy), ⟨``WildcardPermitted, 1⟩,
    .done (.returned 42), .done (.returned 42)⟩

/-- Addition without evidence: `return x + 236;`, which overflows `u8`. -/
def unprovenAddition : Control :=
  ⟨returning, .replace 4 (retAst (.add (.local "x" span) (int 236) span)),
    .atPosition 4 .operation .additionOverflowUnproven, ⟨``ProgramPermitted, 1⟩,
    .done (.trapped .overflow span), .done (.trapped .overflow ⟨4⟩)⟩

def controls : List Control :=
  [useAfterMove, copyOfLinear, moveOfCopy, liveAtReturn, unusedBeforeAbort, linearWildcard,
    unprovenAddition]

theorem controls_hold : controls.all Control.holds = true := by decide

/-- Each control refuses its mutant with the declarative first refusal. -/
theorem controls_refused : ∀ c ∈ controls, ∃ out, elaborate c.mutant = some out ∧
    checkProgram out.core = .error c.refusal ∧ CoreRefused .static out.core c.refusal := by
  intro c hc
  have h := List.all_eq_true.mp controls_hold c hc
  simp only [Control.holds, Bool.and_eq_true] at h
  exact refusedWith_sound h.1.1.2

/-- The controls target distinct rule and refusal pairs: no two controls fail the same way. -/
theorem controls_distinct : (controls.map fun c => (c.rule, c.refusal)).Nodup := by decide

/-- `StructDeclared`: destructuring an undeclared struct, `let T {} = move u;`, is refused by
preparation at the pattern's struct name, before Core. Run anyway, the source semantics gets
stuck on the type error. -/
theorem undeclaredStruct :
    SourcePermitted returning ∧
      (match Surface1.elaborateChecked
          (mutate returning (.replace 2 (bind "T" destructureTail (.move "u" span span)))) with
        | .error cause@(.core _ _ _ (.atPosition 2 .binder (.unknownStruct name))) =>
          decide (name = ⟨"T"⟩ ∧ cause.rule = Surface1.structDeclaredRule)
        | _ => false) = true ∧
      Slice1Source.run (mutate returning (.replace 2 (bind "T" destructureTail (.move "u" span span)))) =
        .stuck .typeError := by
  decide

end ConcreteSpecEvidence.Slice1Mutations
