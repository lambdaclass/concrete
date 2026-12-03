import Concrete.SealedEquations.Interfaces.Pipeline
import Concrete.Core.LowerMIR
import Concrete.Memory.Validate
import Concrete.Memory.Lifetimes

namespace Concrete.Core.LowerMIR

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

private def ResidualChecksCovered {slice : Slice} :
    MemoryInst (sliceLoweringLanguage slice) → Prop
  | .op (opcode := .arithmetic (.plain .add))
      (types := [.scalar (.int .u8), .scalar (.int .u8)]) (ty := .scalar (.int .u8))
      _ _ _ checks [] =>
    ∀ check ∈ checks, check.disposition = .residual →
      check.trap = .overflow ∧ check.discriminator = 0
  | .op _ _ _ checks _ | .call _ _ _ checks =>
    ∀ check ∈ checks, check.disposition ≠ .residual
  | _ => True

private theorem addCheck_metadata {slice : Slice} (ds : Discharges (sliceLanguage slice)) (site : SiteId) :
    (addCheck ds site).trap = .overflow ∧ (addCheck ds site).discriminator = 0 := by
  unfold addCheck
  split <;> exact ⟨rfl, rfl⟩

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
    intro check member _
    obtain rfl := List.mem_singleton.mp member
    exact addCheck_metadata ds ⟨pos⟩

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

/-- The common registered lowering path satisfies the exact promotion preflight. -/
theorem lowerMemory_SSAResidualChecksSupported {slice : Slice} {profile : Profile}
    {input : CoreInput (sliceLanguage slice)} {ds : Discharges (sliceLanguage slice)}
    {mir : MIR (sliceLoweringLanguage slice) profile}
    {memory : Interfaces.Memory (sliceLoweringLanguage slice) profile}
    (coreRan : lowerWith input ds = .ok mir)
    (memRan : Concrete.Memory.Validate.lowerMemory mir = .ok memory) :
    memory.SSAResidualChecksSupported = true := by
  unfold Memory.SSAResidualChecksSupported
  dsimp only
  simp only [List.all_eq_true]
  intro fn hFn block hBlock op hOp
  have covered := lowerMemory_residualCoverage coreRan memRan fn hFn block hBlock op hOp
  generalize op.instruction = inst at *
  unfold ResidualChecksCovered at covered
  split at covered
  · rename_i _ _ _ checks
    rw [Bool.or_eq_true]
    right
    change (checks.all _) = true
    rw [List.all_eq_true]
    intro check member
    by_cases residual : check.disposition = .residual
    · obtain ⟨trap, discriminator⟩ := covered check member residual
      simp [trap, discriminator]
    · simp [residual]
  · rw [Bool.or_eq_true]
    exact .inl (List.all_eq_true.mpr fun check member => bne_iff_ne.mpr (covered check member))
  · exact List.all_eq_true.mpr fun check member => bne_iff_ne.mpr (covered check member)
  · rename_i notOp notCall
    cases inst <;> first | rfl | exact (notOp _ _ _ _ _ _ _ _ rfl).elim | exact (notCall _ _ _ _ rfl).elim

#guard_msgs (drop info) in #print axioms lowerMemory_SSAResidualChecksSupported

end Concrete.Core.LowerMIR
