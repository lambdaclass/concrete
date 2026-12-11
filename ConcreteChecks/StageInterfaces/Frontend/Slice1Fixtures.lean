import ConcreteChecks.StageInterfaces.Frontend.Slice1Mutations
import ConcreteSpec.Proofs.Surface1
import ConcreteSpecEvidence.Slice1Source

/-! Slice 1's byte-level admission fixtures, checked by the kernel through the registered producer.

Each fixture is a suite case (`ConcreteSpec.Conformance.Slice1.cases`). Its bytes are read by the
registered front end (`Slice1FrontEnd.frontEnd`: `Lex.lexStream`, `sliceParser sliceOne`,
`IntegratedCore.elaborate sliceOne`), whose soundness theorem `frontEnd_sound` supplies the lexing
and derivation (`Surface0.Lexes`, `Surface1.Derives`); `Surface1.elaborate` lowers the program, and
the Core checker (`check_iff`) supplies admission. No lexing or parsing derivation is built by
hand. These replace the hand-derived witnesses formerly in `ConcreteSpec/Proofs/Surface1.lean`. -/

namespace ConcreteChecks.StageInterfaces.Frontend.Slice1Fixtures

open ConcreteSpec ConcreteSpec.Core
open ConcreteSpec.Surface1 (Admitted Elaborated processResult)
open Slice1FrontEnd (frontEnd frontEnd_sound frontEnd_eq_sparse)
open Slice1Mutations (case!)

/-- The producer's elaboration of a suite case's bytes. -/
def elaborated (id : String) : Option Elaborated :=
  (frontEnd (case! id).source).bind Surface1.elaborate

/-- A producer elaboration the Core checker admits is an admission of the case's bytes. -/
theorem admitted_of {id : String} {out : Elaborated} (h : elaborated id = some out)
    (checked : check out.core = true) : Admitted (case! id).source.toUTF8 out := by
  unfold elaborated at h
  cases hf : frontEnd (case! id).source with
  | none => simp [hf] at h
  | some src =>
    simp only [hf, Option.bind_some] at h
    obtain ⟨tokens, lexed, derives⟩ := frontEnd_sound hf
    exact ⟨⟨tokens, src, lexed, derives, h⟩, (check_iff _).mp checked⟩

/-- A producer elaboration the Core checker refuses is no admission of the case's bytes. -/
theorem refused_of {id : String} {out : Elaborated} (refused : check out.core = false) :
    ¬ Admitted (case! id).source.toUTF8 out := by
  intro h
  have := (check_iff _).mpr h.2
  simp [refused] at this

/-- `move-chain`: two moves, a destructure and `return 20 + 22;` are admitted and return 42. -/
theorem move_chain_returns_42 :
    ∃ out, elaborated "move-chain" = some out ∧ Admitted (case! "move-chain").source.toUTF8 out ∧
      run out.core (out.core.body.length + 1) = .done (.returned 42) := by
  have h : ((elaborated "move-chain").map fun out =>
      check out.core && decide (run out.core (out.core.body.length + 1) = .done (.returned 42))) =
      some true := by
    rw [elaborated, frontEnd_eq_sparse]; decide +kernel
  cases he : elaborated "move-chain" with
  | none => simp [he] at h
  | some out =>
    simp only [he, Option.map_some, Option.some.injEq, Bool.and_eq_true, decide_eq_true_eq] at h
    exact ⟨out, rfl, admitted_of he h.1, h.2⟩

private def mainPath : SourcePath :=
  ⟨SourceText.ofBytes "src/main.con".toUTF8.data.toList, by decide⟩

/-- `consume-abort`: admitted, and its explicit abort traps at its site, Core position 2 after
the two bindings, with the process result naming the written call (line 5, column 3). -/
theorem consume_abort_observed :
    ∃ out, elaborated "consume-abort" = some out ∧
      Admitted (case! "consume-abort").source.toUTF8 out ∧
      run out.core 3 = .done (.trapped .abort ⟨2⟩) ∧
      ((processResult mainPath out (run out.core 3)).map fun r =>
        (r.status, r.stdout.data, r.stderr.data)) =
        some (134, #[], "concrete: trap: abort at src/main.con:5:3 (site 2)\n".toUTF8.data) := by
  have h : ((elaborated "consume-abort").map fun out =>
      check out.core && decide (run out.core 3 = .done (.trapped .abort ⟨2⟩)) &&
        decide (((processResult mainPath out (run out.core 3)).map fun r =>
          (r.status, r.stdout.data, r.stderr.data)) =
          some (134, #[], "concrete: trap: abort at src/main.con:5:3 (site 2)\n".toUTF8.data))) =
      some true := by
    rw [elaborated, frontEnd_eq_sparse]; decide +kernel
  cases he : elaborated "consume-abort" with
  | none => simp [he] at h
  | some out =>
    simp only [he, Option.map_some, Option.some.injEq, Bool.and_eq_true, decide_eq_true_eq] at h
    exact ⟨out, rfl, admitted_of he h.1.1, h.1.2, h.2⟩

/-- `unused-before-abort`: the bytes elaborate, and the elaboration is not admitted. -/
theorem unused_before_abort_refused :
    ∃ out, elaborated "unused-before-abort" = some out ∧
      ¬ Admitted (case! "unused-before-abort").source.toUTF8 out := by
  have h : ((elaborated "unused-before-abort").map fun out => !check out.core) = some true := by
    rw [elaborated, frontEnd_eq_sparse]; decide +kernel
  cases he : elaborated "unused-before-abort" with
  | none => simp [he] at h
  | some out =>
    simp only [he, Option.map_some, Option.some.injEq, Bool.not_eq_true'] at h
    exact ⟨out, rfl, refused_of h⟩

/-- `ordinary-134`: admitted, and the process exits 134 with no output. -/
theorem ordinary_134_observed :
    ∃ out, elaborated "ordinary-134" = some out ∧
      Admitted (case! "ordinary-134").source.toUTF8 out ∧
      ((processResult mainPath out (run out.core 1)).map fun r =>
        (r.status, r.stdout.data, r.stderr.data)) = some (134, #[], #[]) := by
  have h : ((elaborated "ordinary-134").map fun out =>
      check out.core && decide (((processResult mainPath out (run out.core 1)).map fun r =>
        (r.status, r.stdout.data, r.stderr.data)) = some (134, #[], #[]))) = some true := by
    rw [elaborated, frontEnd_eq_sparse]; decide +kernel
  cases he : elaborated "ordinary-134" with
  | none => simp [he] at h
  | some out =>
    simp only [he, Option.map_some, Option.some.injEq, Bool.and_eq_true, decide_eq_true_eq] at h
    exact ⟨out, rfl, admitted_of he h.1, h.2⟩

/-- On each fixture's producer program, the source semantics and the Core execution of its
elaboration agree (`ConcreteSpecEvidence.Slice1Source.agreement`). -/
theorem fixtures_agree :
    ["move-chain", "consume-abort", "unused-before-abort", "ordinary-134"].all (fun id =>
      (frontEnd (case! id).source).map ConcreteSpecEvidence.Slice1Source.agreement == some true) =
      true := by
  rw [frontEnd_eq_sparse]; decide +kernel

end ConcreteChecks.StageInterfaces.Frontend.Slice1Fixtures
