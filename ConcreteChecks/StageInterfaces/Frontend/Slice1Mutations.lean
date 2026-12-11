import ConcreteSpec.Conformance.Slice1
import Concrete.Lex
import Concrete.Parse
import Concrete.IntegratedCore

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
(`FirstApplicableRefusal`) citing the targeted rule. Where the rule prevents a runtime fault, the
independent source semantics run on the mutant reaches it. The overflow mutant is admitted under
the runtime arithmetic policy, which waives exactly the missing evidence. -/

namespace ConcreteChecks.StageInterfaces.Frontend.Slice1Mutations

open Concrete
open ConcreteSpec ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open ConcreteSpec.Conformance

private def mkSource (bytes : ByteArray) : Source :=
  ⟨Project.singleton mainSourcePath (SourceText.ofBytes bytes.data.toList), ⟨0⟩, sliceOne⟩

private def decodeWith (run : ParserView →
    Nat × Option (Except ParseRefusal (Parsed (earlySharedGrammar.value earlySharedGrammar.start))))
    (text : String) : Option Surface1.SourceProgram :=
  match Lex.lexStream (mkSource text.toUTF8) with
  | .error _ => none
  | .ok stream =>
    match (run stream.parserView).2 with
    | some (.ok out) =>
      match IntegratedCore.elaborate sliceOne out with
      | .ok (.pending _ (.one src) _) => some src
      | _ => none
    | _ => none

/-- The source program the registered Slice 1 front end reads from a source text. -/
def frontEnd : String → Option Surface1.SourceProgram := decodeWith (sliceParser sliceOne).run

private theorem frontEnd_eq_sparse : frontEnd = decodeWith Parse.KernelEval.runEarlySparse := by
  unfold frontEnd
  rw [funext (Parse.KernelEval.sliceParser_run_eq_sparse_for sliceOne)]

/-- The suite case with this id. -/
def case! (id : String) : Case :=
  (Slice1.cases.find? (·.id == id)).getD ⟨id, none, "", none, .returns 0⟩

/-- A mutation pair holds: the mutant is a case of the suite whose base is `base`, and both hold
through the registered front end. -/
def pairHolds (parse : String → Option Surface1.SourceProgram) (base mutant : String) : Bool :=
  (case! mutant).base == some base && (case! base).holds parse && (case! mutant).holds parse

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
    pairHolds frontEnd "byte-return" "move-of-copy" = true ∧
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

theorem live_at_return :
    pairHolds frontEnd "consume" "live-at-return" = true ∧
      returnsStatus frontEnd "live-at-return" 2 = true := by
  rw [frontEnd_eq_sparse]; constructor <;> decide +kernel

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

/-- Refused at preparation; run anyway, the source semantics gets stuck on the undeclared type. -/
theorem unknown_destructure :
    pairHolds frontEnd "fresh-destructure" "unknown-destructure" = true ∧
      sourceRun frontEnd "unknown-destructure" = some (.stuck .typeError) := by
  rw [frontEnd_eq_sparse]; constructor <;> decide +kernel

/-- Unproven addition: refused under the static policy, admitted under the runtime policy (which
waives exactly the evidence), and the source semantics traps at the operator. -/
theorem overflow :
    pairHolds frontEnd "addition" "overflow" = true ∧
      ((frontEnd (case! "overflow").source).map fun src =>
        match SurfacePreparation.prepareSurface1 src with
        | .ok p => (checkProgramWith .runtime (AdmissionView.one p).program).isOk
        | .error _ => false) = some true ∧
      (match sourceRun frontEnd "overflow" with
       | some (.done (.trapped .overflow _)) => true
       | _ => false) = true := by
  rw [frontEnd_eq_sparse]; refine ⟨?_, ?_, ?_⟩ <;> decide +kernel

/-- The suite's source mutants, each controlled above. -/
def sourceMutants : List String :=
  ["overflow", "use-after-move", "copy-of-linear", "move-of-copy", "live-at-return",
   "unused-at-return", "unused-before-abort", "linear-wildcard", "unknown-destructure"]

/-- The controls above cover every source mutant of the suite. -/
theorem every_source_mutant_controlled :
    (Slice1.cases.filter fun c => c.base.isSome && c.manifest.isNone).map (·.id) = sourceMutants := by
  decide

private theorem mutant_holds {base id : String} (h : pairHolds frontEnd base id = true) :
    (case! id).holds frontEnd = true := by
  simp only [pairHolds, Bool.and_eq_true] at h
  exact h.2

/-- Every source mutant is refused by the refusal admission owes the program its bytes denote,
citing the rule its case names. -/
theorem source_mutants_first_refusal : ∀ id ∈ sourceMutants,
    ∃ src r, frontEnd (case! id).source = some src ∧ FirstApplicableRefusal src r ∧
      (case! id).refusedRule? = some r.rule := by
  intro id hid
  simp only [sourceMutants, List.mem_cons, List.not_mem_nil, or_false] at hid
  rcases hid with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl
  · exact Case.holds_first_refusal (mutant_holds overflow.1) (by decide) (by decide)
  · exact Case.holds_first_refusal (mutant_holds use_after_move.1) (by decide) (by decide)
  · exact Case.holds_first_refusal (mutant_holds copy_of_linear.1) (by decide) (by decide)
  · exact Case.holds_first_refusal (mutant_holds move_of_copy.1) (by decide) (by decide)
  · exact Case.holds_first_refusal (mutant_holds live_at_return.1) (by decide) (by decide)
  · exact Case.holds_first_refusal (mutant_holds unused_at_return.1) (by decide) (by decide)
  · exact Case.holds_first_refusal (mutant_holds unused_before_abort.1) (by decide) (by decide)
  · exact Case.holds_first_refusal (mutant_holds linear_wildcard.1) (by decide) (by decide)
  · exact Case.holds_first_refusal (mutant_holds unknown_destructure.1) (by decide) (by decide)

end ConcreteChecks.StageInterfaces.Frontend.Slice1Mutations
