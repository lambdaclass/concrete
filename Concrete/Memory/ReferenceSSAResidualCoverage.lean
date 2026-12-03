import Concrete.Core.LowerMIR
import Concrete.Memory.Validate
import Concrete.Memory.Lifetimes

namespace Concrete.Core.LowerMIR

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

/-- Every residual check in the registered early path is an overflow check on a
well-typed plain add. In particular, a call cannot carry a residual check. -/
def ResidualChecksCovered {slice : Slice} (inst : MemoryInst (sliceLoweringLanguage slice)) : Prop :=
  match inst with
  | .op _ _ _ checks _ | .call _ _ _ checks =>
    ∀ check ∈ checks, check.disposition = .residual →
      check.trap = .overflow ∧ inst.IsResidualPlainAdd .u8
  | _ => True

private theorem addCheck_trap {slice : Slice} (ds : Discharges (sliceLanguage slice)) (site : SiteId) :
    (addCheck ds site).trap = .overflow := by
  unfold addCheck
  split <;> rfl

private theorem lowerBinding_residualCoverage {slice : Slice} (ds : Discharges (sliceLanguage slice))
    {base pos : Nat} {origin : Origin} {binding : StraightBinding} {row : LowerRow slice}
    (ran : lowerBinding ds base pos origin binding = .ok row) (classes : PlaceId → StorageClass) :
    ∀ op ∈ row.insts,
      ResidualChecksCovered (slice := slice) (Concrete.Memory.classifyInst (language := sliceLanguage slice)
        classes (MIR.logicalInstruction op.instruction)) := by
  unfold lowerBinding at ran
  split at ran <;> (try split at ran) <;> try contradiction
  all_goals
    cases ran
    simp only [List.forall_mem_cons, List.not_mem_nil, false_implies, implies_true, and_true,
      MIR.logicalInstruction, Concrete.Memory.classifyInst, ResidualChecksCovered]
  all_goals
    intro residual
    have trap := addCheck_trap ds ⟨pos⟩
    exact ⟨trap, ⟨_, _, _, .mk ⟨_, List.mem_singleton_self _, residual, trap⟩⟩⟩

private theorem lowerBindings_residualCoverage {slice : Slice} (ds : Discharges (sliceLanguage slice))
    (base : Nat) (classes : PlaceId → StorageClass) (bindings : List LocatedStraightBinding)
    {origins : List (SiteId × Origin)} {pos : Nat} {row : LowerRow slice}
    (ran : lowerBindings ds base bindings origins pos = .ok row) :
    ∀ op ∈ row.insts,
      ResidualChecksCovered (slice := slice) (Concrete.Memory.classifyInst (language := sliceLanguage slice)
        classes (MIR.logicalInstruction op.instruction)) := by
  induction bindings generalizing origins pos row with
  | nil =>
    cases origins <;> cases ran
    simp
  | cons first rest ih =>
    cases origins with
    | nil => cases ran
    | cons loc origins =>
      simp only [lowerBindings, bind, Except.bind, pure, Except.pure] at ran
      split at ran
      · contradiction
      · rename_i head hHead
        split at ran
        · contradiction
        · rename_i tail hTail
          cases ran
          intro op member
          cases List.mem_append.mp member with
          | inl h => exact lowerBinding_residualCoverage ds hHead classes op h
          | inr h => exact ih hTail op h

/-- The common Core lowering, with arbitrary admitted or empty discharges, produces
only MIR instructions whose classified form can expand every residual check. -/
theorem lowerWith_residualCoverage {slice : Slice} {profile : Profile}
    {input : CoreInput (sliceLanguage slice)} {ds : Discharges (sliceLanguage slice)}
    {mir : MIR (sliceLoweringLanguage slice) profile} (ran : lowerWith input ds = .ok mir)
    (classes : PlaceId → StorageClass) :
    ∀ fn ∈ mir.functions, ∀ block ∈ fn.2.2.blocks.toList, ∀ op ∈ block.body,
      ResidualChecksCovered (slice := slice) (Concrete.Memory.classifyInst (language := sliceLanguage slice)
        classes (MIR.logicalInstruction op.instruction)) := by
  unfold lowerWith at ran
  split at ran
  · contradiction
  · unfold lowerProgram at ran
    simp only [bind, Except.bind, pure, Except.pure] at ran
    split at ran
    · contradiction
    · rename_i body hb
      cases ran
      simp only [List.forall_mem_cons, List.not_mem_nil, false_implies, implies_true, and_true]
      exact lowerBindings_residualCoverage ds _ classes _ hb

/-- Both registered Core routes use `lowerWith`. Lifetime placement, including the
specialized path, preserves their residual-check coverage through `lowerMemory`. -/
theorem lowerMemory_residualCoverage {slice : Slice} {profile : Profile}
    {input : CoreInput (sliceLanguage slice)} {ds : Discharges (sliceLanguage slice)}
    {mir : MIR (sliceLoweringLanguage slice) profile}
    {memory : Interfaces.Memory (sliceLoweringLanguage slice) profile}
    (coreRan : lowerWith input ds = .ok mir)
    (memRan : Concrete.Memory.Validate.lowerMemory mir = .ok memory) :
    ∀ fn ∈ memory.functions, ∀ block ∈ fn.2.2.blocks.toList, ∀ op ∈ block.body,
      ResidualChecksCovered (slice := slice) op.instruction := by
  unfold Concrete.Memory.Validate.lowerMemory at memRan
  split at memRan
  · cases memRan
    exact Concrete.Memory.lowerGraph_instruction_cases ‹_› (ResidualChecksCovered (slice := slice))
      (fun _ => trivial) (lowerWith_residualCoverage coreRan)
  · split at memRan
    · cases memRan
      apply Concrete.Memory.lowerGraph_instruction_cases ‹_› (ResidualChecksCovered (slice := slice))
        (fun _ => trivial)
      intro classes
      exact Concrete.Memory.Validate.specializeMIR_instructions
        (fun op => ResidualChecksCovered (slice := slice)
          (Concrete.Memory.classifyInst (language := sliceLanguage slice) classes (MIR.logicalInstruction op)))
        (lowerWith_residualCoverage coreRan classes)
    · contradiction

#guard_msgs (drop info) in #print axioms ResidualChecksCovered.eq_1

end Concrete.Core.LowerMIR
