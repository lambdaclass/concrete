import Concrete.SSA.ZSTErasure.WF
import Concrete.SSA.ZSTErasure.Projection

/-!
# What a release satisfies

`release` (`SSA.ZSTErasure`) checks only the certificate (`checkZST`). `release_sound` derives
the rest from that check and the input's formation: the output is well formed
(`ZSTErasure/WF.erase_wf`) and the returned account accounts for it
(`ZSTErasure/Account.account_accountsFor`). `release_buildBIR` takes a release within the BIR
frame limit to the BIR builder's formed output.
-/

namespace Concrete.SSA.ZSTErasure

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
  {profile : Profile}

/-- What a released projection of a well-formed input satisfies: it is the projection along the
certificate, which is valid, it is well formed, it keeps the project, entry and declarations, it
invents no mutable local, and the witness accounts for every occurrence.
`ZSTErasure/Simulation.release_postLang` adds the execution refinement. -/
theorem release_sound {input output : SSA lang profile} {certificate : List ZSTComponent}
    {witness : Account}
    (released : release language input certificate = some (output, witness))
    (formed : SSA.WF (language := language) input) :
    ZSTValid language input certificate ∧
      output = erase certificate input ∧
      SSA.WF (language := language) output ∧
      output.project = input.project ∧ output.entry = input.entry ∧
      output.declarations = input.declarations ∧
      (∀ fn roots, (fn, roots) ∈ output.mutableLocals →
        ∀ root ∈ roots, ∃ srcRoots, (fn, srcRoots) ∈ input.mutableLocals ∧ root ∈ srcRoots) ∧
      AccountsForLang (language := language) (point := .ssa) input output witness := by
  unfold release at released
  dsimp only at released
  split at released
  · cases released
  · split at released
    · cases released
    · rename_i accounted
      split at released
      · rename_i certified
        cases released
        have valid := checkZST_sound certified
        obtain ⟨returned, returnedEq, accounts⟩ := account_accountsFor formed valid
        rw [accounted, Option.some.injEq] at returnedEq
        subst returnedEq
        refine ⟨valid, rfl, erase_wf formed valid, rfl, rfl, rfl, ?_, accounts⟩
        intro fn roots member root kept
        simp only [erase, List.mem_map] at member
        obtain ⟨⟨fn', srcRoots⟩, source, same⟩ := member
        simp only [Prod.mk.injEq] at same
        obtain ⟨rfl, rfl⟩ := same
        exact ⟨srcRoots, source, (List.mem_filter.mp kept).1⟩
      · cases released

/-- A released projection of a well-formed input within the BIR frame limit reaches the BIR
builder's formed output. The output and its well-formedness are obtained from the two producers. -/
theorem release_buildBIR {input output : SSA lang profile} {certificate : List ZSTComponent}
    {witness : Account}
    (released : release language input certificate = some (output, witness))
    (formed : SSA.WF (language := language) input)
    (within : input.frameSlots ≤ profile.maxBIRSlots) :
    ∃ bir, Concrete.BIR.Build.build output = .ok bir ∧ bir.WF (language := language) := by
  obtain ⟨_, projected, outputFormed, _⟩ := release_sound released formed
  have fits : output.frameSlots ≤ profile.maxBIRSlots := by
    rw [projected]
    exact Nat.le_trans (erase_frameSlots_le _ input) within
  obtain ⟨bir, built⟩ := Concrete.BIR.Build.build_ok_of_wf outputFormed fits
  exact ⟨bir, built, (Concrete.BIR.Build.build_success outputFormed built).1⟩

end Concrete.SSA.ZSTErasure
