import ConcreteSpec.Conformance.Slice1
import ConcreteChecks.StageInterfaces.Frontend.Slice1FrontEnd
import ConcreteChecks.StageInterfaces.Frontend.Slice1Waiver

/-! Slice 1's rule-breaking mutation controls (R-0499), checked by the kernel.

The programs are the suite's own cases (`ConcreteSpec.Conformance.Slice1.cases`), read from their
bytes through the registered route: the certified lexer `Lex.lexStream`, the registered
`sliceParser sliceOne` and the registered elaborator `IntegratedCore.elaborate sliceOne`, which
yields the source program. The verdict on that program is the registered producer's
(`Conformance.owed`: `SurfacePreparation.prepareSurface1`, the Core checker, and
`AdmissionView.render` at the refusal's typed selectors). For each mutation pair the kernel checks
that the base holds (admitted, with its expected terminal) and the mutant holds (refused with the
expected rule, kind, primary span and labelled related spans, whose line and column are recomputed
from the bytes). `Case.holds_refused` then gives the declarative first refusal
(`FirstApplicableRefusal`) citing the targeted rule.

Isolation: on the producer's Core program of each mutant, waiving exactly the guard occurrence and
failed condition its first refusal reports (for a read: statement, operand slot, binding and
`ReadAllowed` condition) admits the program (`Slice1Waiver.isolated`, through the instrumented
checker that `Slice1Waiver.checkBodyW_none` proves equal to the Core checker when nothing is
waived), so the mutant fails no other obligation. Where the rule prevents a runtime fault, the
independent source semantics run on the mutant reaches it; where it is a static discipline, the
source semantics runs the mutant to its base's terminal. -/

namespace ConcreteChecks.StageInterfaces.Frontend.Slice1Mutations

open Concrete
open ConcreteSpec ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open ConcreteSpec.Conformance
open Slice1Waiver (isolated)
open Slice1FrontEnd (frontEnd frontEnd_eq_sparse)

/-- The suite case with this id. -/
def case! (id : String) : Case :=
  (Slice1.cases.find? (·.id == id)).getD ⟨id, none, "", none, none, .returns 0⟩

/-- The producer's Core program for a source, if the source parses and prepares. -/
def coreProgramOf (parse : String → Option Surface1.SourceProgram) (source : String) :
    Option Program :=
  match parse source with
  | some src =>
    match SurfacePreparation.prepareSurface1 src with
    | .ok p => some (AdmissionView.one p).program
    | .error _ => none
  | none => none

/-- The producer's Core program for a case's source. -/
def coreProgram (parse : String → Option Surface1.SourceProgram) (id : String) : Option Program :=
  coreProgramOf parse (case! id).source

/-- A mutation pair holds: the mutant is a case of the suite whose base is `base`, both hold
through the registered front end, and the mutant's first refusal is isolated on its producer
Core program. -/
def pairHolds (parse : String → Option Surface1.SourceProgram) (base mutant : String) : Bool :=
  (case! mutant).base == some base && (case! base).holds parse && (case! mutant).holds parse &&
    ((coreProgram parse mutant).map isolated) == some true

/-- The independent source semantics' result on a case's program. -/
def sourceRun (parse : String → Option Surface1.SourceProgram) (id : String) :
    Option Slice1Source.Result :=
  (parse (case! id).source).map Slice1Source.run

theorem use_after_move :
    pairHolds frontEnd "consume" "use-after-move" = true ∧
      sourceRun frontEnd "use-after-move" = some (.stuck .movedRead) := by
  rw [frontEnd_eq_sparse]; constructor <;> decide +kernel

theorem copy_of_linear :
    pairHolds frontEnd "consume-abort" "copy-of-linear" = true ∧
      sourceRun frontEnd "copy-of-linear" = some (.stuck .wrongMode) := by
  rw [frontEnd_eq_sparse]; constructor <;> decide +kernel

theorem move_of_copy :
    pairHolds frontEnd "copy-return" "move-of-copy" = true ∧
      sourceRun frontEnd "move-of-copy" = some (.stuck .wrongMode) := by
  rw [frontEnd_eq_sparse]; constructor <;> decide +kernel

/-- Whether the source semantics runs a case's program to a return of `status`. -/
def returnsStatus (parse : String → Option Surface1.SourceProgram) (id : String) (status : Nat) : Bool :=
  match sourceRun parse id with
  | some (.done (.returned value)) => value.val == status
  | _ => false

/-- Whether the source semantics runs a case's program to its explicit abort. -/
def aborts (parse : String → Option Surface1.SourceProgram) (id : String) : Bool :=
  match sourceRun parse id with
  | some (.done (.trapped .abort _)) => true
  | _ => false

/-! Static disciplines: the rule prevents no runtime fault, and the source semantics runs the
mutant to its base's terminal. -/

theorem unused_at_return :
    pairHolds frontEnd "byte-return" "unused-at-return" = true ∧
      returnsStatus frontEnd "unused-at-return" 42 = true := by
  rw [frontEnd_eq_sparse]; constructor <;> decide +kernel

theorem unused_before_abort :
    pairHolds frontEnd "consume-abort" "unused-before-abort" = true ∧
      aborts frontEnd "unused-before-abort" = true := by
  rw [frontEnd_eq_sparse]; constructor <;> decide +kernel

theorem linear_wildcard :
    pairHolds frontEnd "consume" "linear-wildcard" = true ∧
      returnsStatus frontEnd "linear-wildcard" 2 = true := by
  rw [frontEnd_eq_sparse]; constructor <;> decide +kernel

/-- Unproven addition: refused under the static policy, admitted with the evidence of exactly that
operation waived (as under the runtime policy), and the source semantics traps at the operator. -/
theorem overflow :
    pairHolds frontEnd "addition" "overflow" = true ∧
      (match sourceRun frontEnd "overflow" with
       | some (.done (.trapped .overflow _)) => true
       | _ => false) = true := by
  rw [frontEnd_eq_sparse]; constructor <;> decide +kernel

/-! Refused cases no one-line edit isolates (the suite's module header gives the reasons). -/

/-- A linear local live at `return` is also unused: waiving the consumption clause for it leaves
the use clause failing on the same binding. -/
theorem live_at_return_not_isolated :
    (case! "live-at-return").holds frontEnd = true ∧
      (coreProgram frontEnd "live-at-return").map isolated = some false ∧
      ((coreProgram frontEnd "live-at-return").map fun p =>
        match checkCoreBody p.decls [] 0 p.body p.ending with
        | .error (.atPosition k _ (.liveLinearBinding x)) =>
          match Slice1Waiver.checkBodyW (.live x) .static p.decls [] 0 p.body p.ending with
          | .error (.atPosition k' _ (.unusedBinding y)) => k == k' && x == y
          | _ => false
        | _ => false) = some true := by
  rw [frontEnd_eq_sparse]; refine ⟨?_, ?_, ?_⟩ <;> decide +kernel

/-- A read failing two conditions of `ReadAllowed`: `let S {} = t;` copies the linear `t` after it
was moved (the round-3 review's probe). Its first refusal is the moved read, at statement 2,
operand 0; waiving exactly that condition leaves the copy of a linear local refused on the same
operand, so the program is not isolated. A read waiver that named only the statement and the
binding would admit it. -/
def movedCopySource : String := r"struct S {}
fn main() -> u8 {
  let t: S = S {};
  let S {} = move t;
  let S {} = t;
  abort();
}
"

theorem moved_copy_not_isolated :
    (coreProgramOf frontEnd movedCopySource).map (fun p =>
      match Slice1Waiver.firstWaiver p with
      | some (.atPosition 2 (.operand 0) (.movedBinding x), w) =>
        !isolated p &&
          match Slice1Waiver.checkBodyW w .static p.decls [] 0 p.body p.ending with
          | .error (.atPosition 2 (.operand 0) (.copyOfLinear y)) => x == y
          | _ => false
      | _ => false) = some true := by
  rw [frontEnd_eq_sparse]; decide +kernel

/-- Whether waiving a program's first refusal, when it is a read, at the next operand slot with
the same statement, binding and `ReadAllowed` condition leaves that refusal. -/
def wrongSlotKeeps (p : Program) : Bool :=
  match Slice1Waiver.firstWaiver p with
  | some (refusal, .read k s x c) =>
    match Slice1Waiver.checkBodyW (.read k (s + 1) x c) .static p.decls [] 0 p.body p.ending with
    | .error r => decide (r = refusal)
    | .ok _ => false
  | _ => false

/-- The read waiver compares the operand slot: on the producer's Core program of each source
mutant refused at a read (each isolated above), a waiver naming the next operand slot lifts
nothing. -/
theorem read_waiver_compares_slot :
    ["use-after-move", "copy-of-linear", "move-of-copy"].all
      (fun id => (coreProgram frontEnd id).map wrongSlotKeeps == some true) = true := by
  rw [frontEnd_eq_sparse]; decide +kernel

/-- Refused at preparation, citing `StructDeclared` at the pattern's struct name. -/
theorem unknown_destructure : (case! "unknown-destructure").holds frontEnd = true := by
  rw [frontEnd_eq_sparse]; decide +kernel

/-- The suite's source mutants, each controlled above. -/
def sourceMutants : List String :=
  ["overflow", "use-after-move", "copy-of-linear", "move-of-copy", "unused-at-return",
   "unused-before-abort", "linear-wildcard"]

/-- The controls above cover every source mutant of the suite. -/
theorem every_source_mutant_controlled :
    (Slice1.cases.filter fun c => c.base.isSome && c.manifest.isNone).map (·.id) = sourceMutants := by
  decide

private theorem mutant_holds {base id : String} (h : pairHolds frontEnd base id = true) :
    (case! id).holds frontEnd = true := by
  simp only [pairHolds, Bool.and_eq_true] at h
  exact h.1.2

/-- Every source mutant is refused by the refusal admission owes the program its bytes denote,
citing the rule its case names. -/
theorem source_mutants_first_refusal : ∀ id ∈ sourceMutants,
    ∃ src r, frontEnd (case! id).source = some src ∧ FirstApplicableRefusal src r ∧
      (case! id).refusedRule? = some r.rule := by
  intro id hid
  simp only [sourceMutants, List.mem_cons, List.not_mem_nil, or_false] at hid
  rcases hid with rfl | rfl | rfl | rfl | rfl | rfl | rfl
  · exact Case.holds_first_refusal (mutant_holds overflow.1) (by decide) (by decide)
  · exact Case.holds_first_refusal (mutant_holds use_after_move.1) (by decide) (by decide)
  · exact Case.holds_first_refusal (mutant_holds copy_of_linear.1) (by decide) (by decide)
  · exact Case.holds_first_refusal (mutant_holds move_of_copy.1) (by decide) (by decide)
  · exact Case.holds_first_refusal (mutant_holds unused_at_return.1) (by decide) (by decide)
  · exact Case.holds_first_refusal (mutant_holds unused_before_abort.1) (by decide) (by decide)
  · exact Case.holds_first_refusal (mutant_holds linear_wildcard.1) (by decide) (by decide)

end ConcreteChecks.StageInterfaces.Frontend.Slice1Mutations
