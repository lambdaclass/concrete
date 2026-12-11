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

/-- The projection keeps every function name and block id, so they are unique in the input when
they are unique in the projection. -/
theorem keys_unique_of_erase {certificate : List ZSTComponent} {ir : SSA lang profile}
    (fnsUnique : (List.map Prod.fst (erase (language := language) certificate ir).functions).Nodup)
    (blocksUnique : ∀ entry ∈ (erase (language := language) certificate ir).functions,
      (entry.2.2.blocks.toList.map Block.id).Nodup) :
    (List.map Prod.fst ir.functions).Nodup ∧
      ∀ entry ∈ ir.functions, (entry.2.2.blocks.toList.map Block.id).Nodup := by
  refine ⟨by simpa [erase, List.map_map, Function.comp_def] using fnsUnique, ?_⟩
  intro entry member
  have := blocksUnique _ (List.mem_map_of_mem (f := fun
    (x : FnId × LocalTypes language.operands.Ty × SSAGraph lang) =>
      (x.1, x.2.1.filter (fun local_ => !(erasedRoots certificate x.1).contains local_.1),
        { x.2.2 with blocks := x.2.2.blocks.map (eraseBlock (language := language) certificate x.1) }))
    member)
  simpa [eraseBlock, List.map_map, Function.comp_def] using this

/-- **A well-formed release passes the account check, whatever its input.** When `release`
releases a well-formed output, `checkAccountsForLang` accepts the returned account, with no
premise on the input: the account uses formation only through unique function names and block
ids (`account_accountsFor_of_keys`), and the projection keeps both (`keys_unique_of_erase`). So
the former account guard of `release`, restored alone, declines only releases whose output the
former output-formation guard declines too (the fixture `duplicateBlocks` in
`ConcreteChecks/StageInterfaces/ZSTErasure` is one). -/
theorem release_accounted_of_formed {input output : SSA lang profile}
    {certificate : List ZSTComponent} {witness : Account}
    (released : release language input certificate = some (output, witness))
    (outputFormed : SSA.WF (language := language) output) :
    checkAccountsForLang (language := language) (point := .ssa) input output witness = true := by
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
        obtain ⟨fns, blocks⟩ := keys_unique_of_erase (keys_unique_of_formed outputFormed).1
          (keys_unique_of_formed outputFormed).2
        obtain ⟨returned, returnedEq, accounts⟩ :=
          account_accountsFor_of_keys fns blocks (checkZST_sound certified)
        rw [accounted, Option.some.injEq] at returnedEq
        subst returnedEq
        exact (checkAccountsForLang_eq_true_iff _ _ _).mpr accounts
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
