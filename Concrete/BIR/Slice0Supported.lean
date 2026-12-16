import Concrete.BIR.Build
import Concrete.Memory.Slice0Form

/-!
# Both backends support every BIR program slice 0 builds

The features a slice-0 program uses are `u8` values, register-only additions and the checked
addition; it has no call. `firstUnsupported_slice0` and `requiresLCBLinking_slice0` read this off
the shape of the segment its SSA is built from (`Slice0Shape.SegOk`), so the emitter's feature scan
and linking check accept on either backend.
-/

namespace Concrete.BIR.Slice0Supported

open ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces
open Concrete.Memory.Slice0Shape Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
open Concrete.Core.LowerMIR (byteTy)

variable {slice : Slice} {profile : Profile}

private theorem supports_byte : BackendPolicy.supportsFeature profile.policyProfile (.intWidth .u8) = true := by
  obtain ⟨backend, _, _, _, _⟩ := profile
  cases backend <;> rfl

private theorem supports_add : BackendPolicy.supportsFeature profile.policyProfile
    (.operation (.arithmetic (.plain .add))) = true := by
  obtain ⟨backend, _, _, _, _⟩ := profile
  cases backend <;> rfl

private theorem supports_overflow : BackendPolicy.supportsFeature profile.policyProfile
    (.operation .addWithOverflow) = true := by
  obtain ⟨backend, _, _, _, _⟩ := profile
  cases backend <;> rfl

private theorem supports_registers : BackendPolicy.supportsFeature profile.policyProfile
    (.storage .registerOnly) = true := by
  obtain ⟨backend, _, _, _, _⟩ := profile
  cases backend <;> rfl

/-- A scalar `u8` position has one candidate, its width. -/
private theorem byte_width {fn : FnId} {pos : FeaturePosition} {cause : FeatureCause profile}
    (m : cause ∈ [FeatureCause.unsupportedWidth .u8 fn pos]) :
    BackendPolicy.supportsFeature profile.policyProfile cause.feature = true := by
  obtain rfl := List.mem_singleton.mp m
  exact supports_byte

/-- The operations of a slice-0 body: an addition in registers, plain or checked. -/
private theorem body_ops {regs out : Regs} {body : Body slice} (ok : BodyOk regs body out) :
    ∀ op ∈ body, (∃ (o : Origin) (n : Nat) (left right : SSARead EarlyTy (EarlyLowering slice).literal byteTy),
        op = .located o (.op (opcode := .arithmetic (.plain .add))
        (ty := byteTy) (.reg ⟨n⟩) () (.cons left (.cons right .nil)) [⟨0, .overflow, .discharged⟩] [])) ∨
      ∃ (o : Origin) (n m : Nat) (left right : SSARead EarlyTy (EarlyLowering slice).literal byteTy),
        op = .located o (.addWithOverflow .u8 (.reg ⟨n⟩) (.reg ⟨m⟩) left right) := by
  induction ok with
  | nil => exact nofun
  | add _ _ _ ih =>
    intro op m
    rcases List.mem_cons.mp m with rfl | m
    · exact .inl ⟨_, _, _, _, rfl⟩
    · exact ih op m
  | overflow _ _ _ ih =>
    intro op m
    rcases List.mem_cons.mp m with rfl | m
    · exact .inr ⟨_, _, _, _, _, rfl⟩
    · exact ih op m

/-- Every function the build keeps is the program's one function, in blocks of the segment. -/
private theorem built_blocks {ssa : EarlySSA slice profile} {bir : BIR (EarlyLowering slice) profile}
    {origins : List Origin} {last : Origin} {seg : LoweredSegment slice}
    (ok : SegOk [] 0 1 origins seg) (functions : ssa.functions = ssaFunctions seg last)
    (built : Build.build ssa = .ok bir) {fn : FnId} {locals : LocalTypes EarlyTy}
    {graph : BIRGraph (EarlyLowering slice)} (member : (fn, locals, graph) ∈ bir.functions) :
    fn = earlyEntry ∧ locals = [] ∧ ∀ block ∈ graph.blocks.toList,
      (∀ p ∈ block.params, p.1 = byteTy) ∧ ∃ regs out, BodyOk regs block.body out ∧
      match block.ending with
      | .jump edge => edge.arguments = []
      | .branch _ yes no => yes.arguments = [] ∧ ∀ arg ∈ no.arguments, ArgOk out arg
      | .ret value => ∃ arg, value = some arg ∧ ArgOk out arg
      | .trap _ => True := by
  obtain ⟨source, inSource, blocks⟩ := Build.build_blocks built _ member
  rw [functions] at inSource
  cases List.mem_singleton.mp inSource
  refine ⟨rfl, rfl, fun block inBlocks => ?_⟩
  obtain ⟨b, inSegment, params, body, ending⟩ := blocks block inBlocks
  obtain ⟨bytes, out, code, good⟩ := (functionOk_of_seg last ok).each b inSegment
  refine ⟨params ▸ bytes, _, out, body ▸ code, ?_⟩
  cases shape : block.ending with
  | jump edge =>
    rw [shape] at ending
    rw [show b.ending = .jump edge from ending] at good
    cases good
    rfl
  | branch test yes no =>
    rw [shape] at ending
    rw [show b.ending = .branch test yes no from ending] at good
    cases good with
    | branch _ _ _ args => exact ⟨rfl, args⟩
  | ret value =>
    rw [shape] at ending
    rw [show b.ending = .ret value from ending] at good
    cases good with
    | ret read => exact ⟨_, rfl, _, rfl, read⟩
  | trap => trivial

/-- **The feature scan accepts every BIR program slice 0 builds**, on either backend. -/
theorem firstUnsupported_slice0 {ssa : EarlySSA slice profile}
    {bir : BIR (EarlyLowering slice) profile} {origins : List Origin} {last : Origin}
    {seg : LoweredSegment slice} (ok : SegOk [] 0 1 origins seg)
    (functions : ssa.functions = ssaFunctions seg last)
    (signatures : ssa.signatures = [(earlyEntry, ⟨[], some byteTy⟩)])
    (built : Build.build ssa = .ok bir) :
    firstUnsupported (language := sliceLanguage slice) bir = none := by
  have sigs : AList.lookup bir.signatures earlyEntry = some ⟨[], some byteTy⟩ := by
    rw [Build.build_signatures built, signatures]; rfl
  refine List.find?_eq_none.mpr fun cause m refused => ?_
  suffices supported : BackendPolicy.supportsFeature profile.policyProfile cause.feature = true by
    rw [supported] at refused; cases refused
  obtain ⟨⟨fn, locals, graph⟩, member, here⟩ := List.mem_flatMap.mp m
  obtain ⟨rfl, rfl, blocks⟩ := built_blocks ok functions built member
  rcases List.mem_append.mp here with here | here
  · rcases List.mem_append.mp here with here | here
    · dsimp only at here
      split at here
      · cases here
      · rename_i signature found
        cases Option.some.inj (sigs.symm.trans found)
        exact byte_width here
    · cases here
  obtain ⟨block, inBlocks, here⟩ := List.mem_flatMap.mp here
  obtain ⟨params, regs, out, body, ending⟩ := blocks block inBlocks
  rcases List.mem_append.mp here with here | here
  · rcases List.mem_append.mp here with here | here
    · obtain ⟨⟨⟨ty, v⟩, idx⟩, inParams, here⟩ := List.mem_flatMap.mp here
      obtain rfl : ty = byteTy := params _ (List.fst_mem_of_mem_zipIdx inParams)
      exact byte_width here
    · obtain ⟨⟨op, idx⟩, inBody, here⟩ := List.mem_flatMap.mp here
      rcases body_ops body op (List.fst_mem_of_mem_zipIdx inBody) with
        ⟨o, n, left, right, rfl⟩ | ⟨o, n, m, left, right, rfl⟩
      · rcases List.mem_cons.mp here with rfl | here
        · exact supports_registers
        rcases List.mem_cons.mp here with rfl | here
        · exact supports_add
        rcases List.mem_cons.mp here with rfl | here
        · exact supports_byte
        rcases List.mem_cons.mp here with rfl | here
        · exact supports_byte
        · exact byte_width here
      · rcases List.mem_cons.mp here with rfl | here
        · exact supports_overflow
        · exact byte_width here
  · cases shape : block.ending with
    | jump edge =>
      rw [shape] at here ending
      obtain ⟨arg, inArgs, -⟩ := List.mem_flatMap.mp here
      rw [show edge.arguments = [] from ending] at inArgs
      cases inArgs
    | branch test yes no =>
      rw [shape] at here ending
      obtain ⟨arg, inArgs, here⟩ := List.mem_flatMap.mp here
      rw [ending.1] at inArgs
      obtain ⟨read, rfl, -⟩ := ending.2 arg inArgs
      exact byte_width here
    | ret value =>
      rw [shape] at here ending
      obtain ⟨_, rfl, read, rfl, -⟩ := ending
      exact byte_width here
    | trap =>
      rw [shape] at here
      cases here

/-- **No slice-0 program needs linking across LCB jobs**: it has no call. -/
theorem requiresLCBLinking_slice0 {ssa : EarlySSA slice profile}
    {bir : BIR (EarlyLowering slice) profile} {origins : List Origin} {last : Origin}
    {seg : LoweredSegment slice} (ok : SegOk [] 0 1 origins seg)
    (functions : ssa.functions = ssaFunctions seg last)
    (built : Build.build ssa = .ok bir) : bir.requiresLCBLinking = false := by
  unfold BIR.requiresLCBLinking
  split
  · rfl
  rename_i found
  obtain ⟨-, -, blocks⟩ := built_blocks ok functions built (AList.lookup_mem found)
  rename_i locals graph
  generalize 2 * graph.blocks.size + 1 = fuel
  generalize [graph.entry] = pending
  generalize ([] : List BlockId) = visited
  induction fuel generalizing pending visited with
  | zero => rfl
  | succ fuel ih =>
    cases pending with
    | nil => rfl
    | cons id pending =>
      by_cases seen : visited.contains id = true
      · exact (ite_eq_left seen).trans (ih _ _)
      refine (ite_eq_right seen).trans ?_
      split
      · exact ih _ _
      · rename_i block located
        obtain ⟨-, regs, out, body, -⟩ := blocks block (Array.mem_toList_iff.mpr (Array.mem_of_find?_eq_some located))
        refine Bool.or_eq_false_iff.mpr ⟨List.any_eq_false.mpr fun op m => ?_, ih _ _⟩
        rcases body_ops body op m with ⟨_, _, _, _, rfl⟩ | ⟨_, _, _, _, _, rfl⟩ <;> exact nofun

end Concrete.BIR.Slice0Supported
