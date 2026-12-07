import ConcreteChecks.KernelRefl
import Concrete.Memory.ReferenceSSAValidation
import Concrete.Memory.Validate
import Concrete.Memory.Controls
import Concrete.SSA
import ConcreteChecks.StageInterfaces.Refinement
import Concrete.Interfaces.Carriers
import Concrete.Interfaces.Contracts
import Concrete.Interfaces.Formation
import ConcreteSpec.CoreEquations

/-!
# D5 MIR-to-Memory lowering witnesses, ISS-0125/U02 controls, and wrong-compiler mutants

Standalone controls on the fixed Slice 0 instance (`slice0`, `sliceLanguage slice0`,
`sliceLoweringLanguage slice0`) exercising the production `Concrete.Memory.Validate.lowerMemory`
pass through the registered `(registry passes).lowerMemory` stage:
1. universal validation and `Stage.Sound` across LCB and LLVM profiles (and `sliceOne`);
2. reachable whole-program witnesses:
   - `return 42` (`bindReturnControl`: fast-path `lowerGraph`, observes exit 42 in MIR and
     Memory, `RetainsTypedRoots`, `ResidentHandles`, `RepresentsCheckpoint`, `TransferCheckpoint`,
     and `ZeroUnbacked` via `lowerMemory_reachable_represents_resident`),
   - checked addition `20 + 22` and residual overflow `20 + 250` (exit 42 and trap 134 with
     exact `trapDiagnostic` stderr),
   - a signed unary byte read and the escape classifier for its rejected nullary predecessor,
   - zero-byte materialized empty linear nominal (`constructEmpty` + `destructure`, layout
     `.scalar 0 1`),
   - non-empty `mutableLocals` preserved across `lowerMemory`,
   - interprocedural `call`/`ret` connecting `lowerMemory_reachable_return_exhausted_iff`
     (U02 `ReturnAt.exhausted_iff` + suspended caller `ResidentHandles`),
   - ambiguous lifetime join loop (`badJoinMIR`): rejected by raw `lowerGraph`, lowered
     cleanly to `.ok mem` by `lowerMemory` via `specializeMIR` with `Memory.HandoffWF`,
     `LowersMemory`, `RetainsTypedRoots`, and diverging runs in both MIR and Memory,
   - generic `CoreLanguage` operation control exercising `ResidentHandles.of_operation`
     (`ISS-0125` active + suspended-caller residency across a generic spec operation);
3. ten rejected wrong-compiler mutants, each proving `¬ (registry mutant).lowerMemory.Validated`
   on the fixed Slice 0 instance.
-/

namespace StageInterfaceControls.D5Memory

open Concrete Concrete.Memory Concrete.Memory.Validate
open ConcreteSpec.Transition (Steps Semantics)
open Concrete.Interfaces
open ConcreteSpec Core Core.SourcePathSpan StageInterface

private abbrev s0Lang : CoreLanguage := sliceLanguage slice0
private abbrev s0Low : LoweringLanguage s0Lang.operands.Ty := sliceLoweringLanguage slice0
private abbrev u8Ty : s0Lang.operands.Ty := .scalar (.int .u8)
private abbrev boolTy : s0Lang.operands.Ty := .scalar (.bool)

private def lcbProfile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096, 1000000⟩
private def llvmProfile : Profile := ⟨.llvm, .aarch64Macos, 4, 4096, 1000000⟩

private abbrev State := MemoryRegisters s0Lang lcbProfile
private abbrev M := Interfaces.Memory s0Low lcbProfile
private abbrev Src := Interfaces.MIR.Execution (language := s0Lang) (lang := s0Low) (profile := lcbProfile)
private abbrev Dst := Interfaces.Memory.Execution (language := s0Lang) (lang := s0Low) (profile := lcbProfile)
private abbrev MBlock := Block (Sigma (Place s0Lang.operands.Ty)) (LocatedOp (MIRInst s0Low))
  (Terminator (Sigma (Read s0Lang.operands.Ty s0Low.literal))
    (Read s0Lang.operands.Ty s0Low.literal s0Low.bool))

private abbrev base : MIR s0Low lcbProfile := bindReturnControl slice0
private abbrev mainFn : FnId := base.entry
private def helperFn : FnId := ⟨mainFn.module, ⟨"helper"⟩⟩
private def emptyDeclId : DeclId := ⟨mainFn.module, ⟨"Empty"⟩⟩
private def emptyDecls : Declarations := [(emptyDeclId, ⟨emptyDeclId.name, false, []⟩)]
private abbrev emptyTy : s0Lang.operands.Ty := .nominal emptyDeclId

private def orig : Origin := base.functions[0].2.2.blocks[0].body[0].origin
private def p0 : Place s0Lang.operands.Ty u8Ty := ⟨⟨0⟩, []⟩
private def p1 : Place s0Lang.operands.Ty u8Ty := ⟨⟨1⟩, []⟩
private def p2 : Place s0Lang.operands.Ty u8Ty := ⟨⟨2⟩, []⟩
private def pe : Place s0Lang.operands.Ty emptyTy := ⟨⟨0⟩, []⟩
private def val42 : s0Lang.operands.Val := .scalar (.int .u8 42)

private def startState : State :=
  ⟨⟨mainFn, ⟨0⟩, 0, [], [], [], [], [], [], []⟩, .empty, [], [], {}, 0, false⟩

private def overflowTrapObs : ConcreteSpec.Transition.Observation :=
  .trapped 134 .overflow
    ⟨⟨orig.operation.id⟩, ⟨mainSourcePath.render.text, orig.lexical.line, orig.lexical.col⟩⟩
    (trapDiagnostic base.project .overflow orig.operation orig.lexical)

private def otherProject : Project :=
  Project.singleton mainSourcePath (SourceText.ofBytes [97, 9, 99])

private theorem otherProject_ne_base : otherProject ≠ base.project := by
  intro h
  have hb := congrArg (fun p => (p.fileAt ⟨0⟩).map fun f => f.source.bytes[2]?) h
  have hDiff : Option.map (fun f => f.source.bytes[2]?) (otherProject.fileAt ⟨0⟩) ≠
      Option.map (fun f => f.source.bytes[2]?) (base.project.fileAt ⟨0⟩) := by
    with_unfolding_all decide
  exact hDiff hb

private def dummyRule : RuleId := ⟨`StageInterfaceControls.D5Memory.unused, 1⟩

/-- Build a Slice 0 `Passes` bundle whose `lowerMemory` field is `fn`. -/
private def passesWithLowerMemory (profile : Profile)
    (fn : MIR s0Low profile → Except StageFailure (Interfaces.Memory s0Low profile)) :
    Passes slice0 profile where
  lex _ := .error (.missingFile ⟨0⟩)
  elaborate _ := .error (.invalidTree ⟨0⟩)
  checkCore _ := .error (.fragment (.unsupportedSlice slice0))
  lowerCore _ := .error (.invalidInput dummyRule)
  lowerUnchecked _ := .error (.invalidInput dummyRule)
  lowerMemory := fn
  buildSSA _ := .error (.invalidInput dummyRule)
  buildBIR _ := .error (.invalidInput dummyRule)
  emit _ := .error (.invalidInput dummyRule)

private def prodPasses (profile : Profile) : Passes slice0 profile :=
  passesWithLowerMemory profile lowerMemory

private def prodPassesSliceOne (profile : Profile) : Passes sliceOne profile where
  lex _ := .error (.missingFile ⟨0⟩)
  elaborate _ := .error (.invalidTree ⟨0⟩)
  checkCore _ := .error (.fragment (.unsupportedSlice sliceOne))
  lowerCore _ := .error (.invalidInput dummyRule)
  lowerUnchecked _ := .error (.invalidInput dummyRule)
  lowerMemory := lowerMemory
  buildSSA _ := .error (.invalidInput dummyRule)
  buildBIR _ := .error (.invalidInput dummyRule)
  emit _ := .error (.invalidInput dummyRule)

/-! ### 1. Universal registered validation and soundness -/

example : (registry (prodPasses lcbProfile)).lowerMemory.Validated :=
  lowerMemory_validated (prodPasses lcbProfile) rfl

example : Stage.Sound (prodPasses lcbProfile) .lowerMemory :=
  lowerMemory_sound (prodPasses lcbProfile) rfl

example : Stage.Sound (prodPasses llvmProfile) .lowerMemory :=
  lowerMemory_sound (prodPasses llvmProfile) rfl

example : (registry (prodPassesSliceOne llvmProfile)).lowerMemory.Validated :=
  lowerMemory_validated (prodPassesSliceOne llvmProfile) rfl

example : Stage.Sound (prodPassesSliceOne llvmProfile) .lowerMemory :=
  lowerMemory_sound (prodPassesSliceOne llvmProfile) rfl

/-! ### Helpers for discharging `MIR.HandoffWF` on Slice 0 fixtures -/

private theorem u8_layout_ok (decls : Declarations) :
    ∃ d, s0Lang.layout decls lcbProfile.memoryTarget u8Ty = some d ∧
      d.WellFormed lcbProfile.memoryTarget = true :=
  ⟨.scalar 1 1, by with_unfolding_all rfl, by with_unfolding_all decide⟩

private theorem empty_layout_ok :
    ∃ d, s0Lang.layout emptyDecls lcbProfile.memoryTarget emptyTy = some d ∧
      d.WellFormed lcbProfile.memoryTarget = true :=
  ⟨.scalar 0 1, by with_unfolding_all rfl, by with_unfolding_all decide⟩

private theorem materializable_all_u8 {mir : MIR s0Low lcbProfile}
    (hOnly : ∀ fn locals graph, (fn, locals, graph) ∈ mir.functions →
      ∀ r ty, (r, ty) ∈ locals → ty = u8Ty) :
    Materializable (language := s0Lang) mir := by
  intro fn locals graph hMem r ty hLoc _
  rw [hOnly fn locals graph hMem r ty hLoc]
  exact u8_layout_ok mir.declarations

private theorem mir_handoffWF_of_u8 {mir : MIR s0Low lcbProfile}
    (promotion : mir.promotionView.PromotionWF (language := s0Lang))
    (hLog : (mir.logicalView (language := s0Lang)).ViewWF (language := s0Lang))
    (hOnly : ∀ fn locals graph, (fn, locals, graph) ∈ mir.functions →
      ∀ r ty, (r, ty) ∈ locals → ty = u8Ty) :
    mir.HandoffWF (language := s0Lang) :=
  ⟨hLog, materializable_all_u8 hOnly, promotion⟩

private theorem base_wf : base.HandoffWF (language := s0Lang) := by
  letI := s0Lang.typeDecidableEq
  refine mir_handoffWF_of_u8
    ((Concrete.Memory.checkPromotion_iff _).mp (by with_unfolding_all rfl))
    ((checkView_iff (base.logicalView (language := s0Lang))).mp (by with_unfolding_all decide)) ?_
  intro fn locals graph hm r ty hloc
  cases List.mem_singleton.mp hm
  cases List.mem_singleton.mp hloc
  rfl

/-! ### Copied tables at the Memory and SSA boundaries -/

private def spareFn : FnId := ⟨mainFn.module, ⟨"unused"⟩⟩
private def spareSig (ty : EarlyTy) : FunctionSignature EarlyTy := ⟨[ty], none⟩
private def missingTy : EarlyTy := .nominal ⟨mainFn.module, ⟨"Missing"⟩⟩

private def tableMemory (ty : EarlyTy) (owner : FnId) : M :=
  { base.logicalView (language := s0Lang) with
    signatures := (spareFn, spareSig ty) :: base.signatures, layouts := [(owner, [])] }

/-- An unused signature is checked even when no instruction mentions it. -/
theorem invalid_unused_signature_rejected :
    ¬ (tableMemory missingTy mainFn).HandoffWF (language := s0Lang) := by
  intro wf
  have h := (checkHandoffTables_iff _).mpr wf.tablesFormed
  exact Bool.noConfusion (show false = true by with_unfolding_all exact h)

/-- An empty layout row still requires a body. Here its owner even has a valid signature. -/
theorem orphan_layout_row_rejected :
    ¬ (tableMemory u8Ty spareFn).HandoffWF (language := s0Lang) := by
  intro wf
  have h := (checkHandoffTables_iff _).mpr wf.tablesFormed
  exact Bool.noConfusion (show false = true by with_unfolding_all exact h)

/-- The review's row also has no signature. The row itself fails table formation. -/
theorem unknown_layout_row_rejected :
    let memory : M := {base.logicalView (language := s0Lang) with layouts := [(spareFn, [])]}
    ¬ memory.HandoffWF (language := s0Lang) := by
  intro memory wf
  have h := (checkHandoffTables_iff _).mpr wf.tablesFormed
  exact Bool.noConfusion (show false = true by with_unfolding_all exact h)

theorem valid_unused_signature_and_empty_row :
    (tableMemory u8Ty mainFn).HandoffWF (language := s0Lang) := by
  letI := s0Lang.typeDecidableEq
  exact (checkHandoff_iff _).mp (by with_unfolding_all decide)

/-- On identical tables the two boundaries reject the same invalid unused declaration.
Changing just its parameter type gives a formed register program. -/
theorem copied_signature_formation_agrees :
    let ssa (ty : EarlyTy) : SSA s0Low lcbProfile :=
      { project := base.project, entry := mainFn, signatures := (tableMemory ty mainFn).signatures,
        layouts := [(mainFn, [])], functions := [(mainFn, [],
          ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩]⟩)] }
    ¬ (tableMemory missingTy mainFn).HandoffWF (language := s0Lang) ∧
    ¬ (ssa missingTy).RegisterFormation (language := s0Lang) ∧
    (ssa u8Ty).RegisterFormation (language := s0Lang) := by
  intro ssa
  refine ⟨invalid_unused_signature_rejected, ?_,
    (SSA.checkRegisterFormation_eq_true_iff _).mp (by with_unfolding_all decide)⟩
  intro formed
  have h := (SSA.checkRegisterFormation_eq_true_iff _).mpr formed
  exact Bool.noConfusion (show false = true by with_unfolding_all exact h)

/-! ### 2. Reachable whole-program witnesses through `(registry (prodPasses p)).lowerMemory` -/

-- Witness 1: `bindReturnControl` (`return 42`), fast-path `lowerGraph`, exit 42,
-- `RetainsTypedRoots`, and `lowerMemory_reachable_represents_resident` on the terminal state.
example :
    let edge := (registry (prodPasses lcbProfile)).lowerMemory
    ∃ mem q,
      edge.inputInvariant base ∧
      edge.run base = .ok mem ∧
      edge.outputInvariant mem ∧
      edge.success base mem ∧
      RetainsTypedRoots base mem ∧
      Src.observes base (.returned 42 ByteArray.empty) ∧
      Dst.observes mem (.returned 42 ByteArray.empty) ∧
      Dst.finite mem q ∧
      ResidentHandles mem q ∧
      (∀ ceiling, lcbProfile.memoryTarget.addressCeiling ≤ ceiling →
        mem.TransferCheckpoint q ceiling) ∧
      ∃ p, Src.finite base p ∧ mem.RepresentsCheckpoint p q ∧ mem.ZeroUnbacked q := by
  intro edge
  obtain ⟨mem, hGraph, hSafe, _hLow0, hSrcObs, hDstObs⟩ := Concrete.Memory.BindReturn.refines_42
  have hRun : edge.run base = .ok mem := lowerMemory_eq_lowerGraph_of_ok hGraph
  have hVal := lowerMemory_validated (prodPasses lcbProfile) rfl
  obtain ⟨hOutWF, hLow, hMut⟩ := hVal.1 base mem base_wf hRun
  obtain ⟨q, hFinQ, hResQ⟩ := hDstObs
  obtain ⟨hRes, hTC, p, hFinP, hRep, hZero, _⟩ :=
    lowerMemory_reachable_represents_resident base_wf hRun hSafe q hFinQ
  exact ⟨mem, q, base_wf, hRun, hOutWF, ⟨hLow, hMut⟩, hLow.retainsTypedRoots,
    hSrcObs, ⟨q, hFinQ, hResQ⟩, hFinQ, hRes, hTC, p, hFinP, hRep, hZero⟩

-- Witness 2: checked addition `20 + 22` and residual overflow `20 + 250` (trap 134 + exact stderr).
private def checkedAddMIR : MIR s0Low lcbProfile :=
  let b0 : MBlock :=
    ⟨⟨0⟩, [],
      [⟨orig, .bind p0 (.literal ⟨[20]⟩)⟩,
       ⟨orig, .bind p1 (.literal ⟨[22]⟩)⟩,
       ⟨orig, .op (opcode := .arithmetic (.plain .add)) (types := [u8Ty, u8Ty]) p2 ()
         (.cons (.copy p0) (.cons (.copy p1) .nil)) [⟨0, .overflow, .residual⟩] []⟩],
      .ret (some ⟨u8Ty, .copy p2⟩), []⟩
  { base with functions := [(mainFn, [(⟨0⟩, u8Ty), (⟨1⟩, u8Ty), (⟨2⟩, u8Ty)], ⟨⟨0⟩, #[b0]⟩)] }

private def checkedAddTrapMIR : MIR s0Low lcbProfile :=
  let op : MIRInst s0Low :=
    .op (opcode := .arithmetic (.plain .add)) (types := [u8Ty, u8Ty]) p0 ()
      (.cons (.literal ⟨[20]⟩) (.cons (.literal ⟨[250]⟩) .nil)) [⟨0, .overflow, .residual⟩] []
  { base with
    functions := [(mainFn, [(⟨0⟩, u8Ty)], ⟨⟨0⟩, #[⟨⟨0⟩, [], [⟨orig, op⟩], .ret (some ⟨u8Ty, .copy p0⟩), []⟩]⟩)] }

example :
    let edge := (registry (prodPasses lcbProfile)).lowerMemory
    (∃ mem,
      edge.inputInvariant checkedAddMIR ∧
      edge.run checkedAddMIR = .ok mem ∧
      edge.outputInvariant mem ∧
      edge.success checkedAddMIR mem ∧
      RetainsTypedRoots checkedAddMIR mem) ∧
    (∃ mem,
      edge.inputInvariant checkedAddTrapMIR ∧
      edge.run checkedAddTrapMIR = .ok mem ∧
      edge.outputInvariant mem ∧
      edge.success checkedAddTrapMIR mem ∧
      Src.observes checkedAddTrapMIR overflowTrapObs ∧
      Dst.observes mem overflowTrapObs) := by
  intro edge
  letI := s0Lang.typeDecidableEq
  have hVal := lowerMemory_validated (prodPasses lcbProfile) rfl
  have hAddWF : checkedAddMIR.HandoffWF (language := s0Lang) := by
    refine mir_handoffWF_of_u8
      ((Concrete.Memory.checkPromotion_iff _).mp (by with_unfolding_all rfl))
      ((checkView_iff (checkedAddMIR.logicalView (language := s0Lang))).mp (by with_unfolding_all decide)) ?_
    intro fn locals graph hm r ty hloc
    cases List.mem_singleton.mp hm
    simp only [List.mem_cons, List.not_mem_nil, or_false] at hloc
    rcases hloc with h | h | h <;> cases h <;> rfl
  have hTrapWF : checkedAddTrapMIR.HandoffWF (language := s0Lang) := by
    refine mir_handoffWF_of_u8
      ((Concrete.Memory.checkPromotion_iff _).mp (by with_unfolding_all rfl))
      ((checkView_iff (checkedAddTrapMIR.logicalView (language := s0Lang))).mp (by with_unfolding_all decide)) ?_
    intro fn locals graph hm r ty hloc
    cases List.mem_singleton.mp hm
    cases List.mem_singleton.mp hloc
    rfl
  obtain ⟨memAdd, hRunAdd⟩ := lowerMemory_ok_of_wf hAddWF
  obtain ⟨hOutAdd, hLowAdd, hMutAdd⟩ := hVal.1 checkedAddMIR memAdd hAddWF hRunAdd
  obtain ⟨memTrap, hGraphTrap, hInitTrap, hStepTrap, hResTrap⟩ := Concrete.Memory.BindReturn.declared_add_traps
  have hRunTrap : edge.run checkedAddTrapMIR = .ok memTrap := lowerMemory_eq_lowerGraph_of_ok hGraphTrap
  obtain ⟨hOutTrap, hLowTrap, hMutTrap⟩ := hVal.1 checkedAddTrapMIR memTrap hTrapWF hRunTrap
  exact ⟨⟨memAdd, hAddWF, hRunAdd, hOutAdd, ⟨hLowAdd, hMutAdd⟩, hLowAdd.retainsTypedRoots⟩,
    ⟨memTrap, hTrapWF, hRunTrap, hOutTrap, ⟨hLowTrap, hMutTrap⟩,
      ⟨startState, ⟨startState, by with_unfolding_all rfl, .nil _⟩, by with_unfolding_all rfl⟩,
      ⟨_, ⟨startState, hInitTrap, .cons hStepTrap (.nil _)⟩, hResTrap⟩⟩⟩

-- Witness 3: a unary read with two virtual roots, adjacent to the former nullary escape witness.
private def readMIR (read : MIRInst s0Low) (params : List (Sigma (Place s0Lang.operands.Ty)) := []) : MIR s0Low lcbProfile :=
  let b0 : MBlock :=
    ⟨⟨0⟩, [], [⟨orig, .bind p0 (.literal ⟨[42]⟩)⟩], .ret (some ⟨u8Ty, .copy p0⟩), []⟩
  let b1 : MBlock :=
    ⟨⟨1⟩, params, [⟨orig, read⟩],
      .trap .abort orig, []⟩
  { base with functions := [(mainFn, [(⟨0⟩, u8Ty), (⟨1⟩, u8Ty)], ⟨⟨0⟩, #[b0, b1]⟩)] }

private def unaryReadMIR := readMIR (.op (opcode := .read) p1 () (.cons (.copy p0) .nil) [] []) [⟨u8Ty, p0⟩]
private def escapedU8MIR := readMIR (.op (opcode := .read) p1 () .nil [] [⟨u8Ty, p0⟩])

/-- The original disconnected read has no incoming binding for its operand. -/
theorem parameterless_unary_read_rejected :
    let input := readMIR (.op (opcode := .read) p1 () (.cons (.copy p0) .nil) [] [])
    ¬ input.promotionView.DefinitelyBound (language := s0Lang) := by
  intro input bound
  have failed : input.promotionView.checkDefinitelyBound (language := s0Lang) = false := by decide +kernel
  exact Bool.noConfusion (failed.symm.trans ((Interfaces.Memory.checkDefinitelyBound_iff _).mpr bound))

/-- Parameter binding supplies the same operand in the migrated positive control. -/
theorem unary_read_parameter_supplies_operand :
    unaryReadMIR.promotionView.DefinitelyBound (language := s0Lang) :=
  (Interfaces.Memory.checkDefinitelyBound_iff _).mp (by decide +kernel)

/-- The original nullary read still forces physical classification, but fails the handoff. -/
theorem nullary_read_rejected :
    storageClass (language := s0Lang) escapedU8MIR mainFn ⟨0⟩ u8Ty = .materialized ∧
    ¬ escapedU8MIR.HandoffWF (language := s0Lang) := by
  refine ⟨by with_unfolding_all rfl, fun wf => ?_⟩
  exact Bool.noConfusion (show false = true by with_unfolding_all
    exact (checkOpSignatures_iff _).mpr wf.logicalView.opSignaturesWF)

private def physicalReadMemory (read : MemoryInst s0Low) : M :=
  let stored : MemoryPlace _ u8Ty := ⟨p0, .materialized⟩
  let entry : MemoryBlock s0Low := ⟨⟨0⟩, [],
    [⟨orig, .beginLifetime ⟨0⟩⟩, ⟨orig, .bind stored (.literal ⟨[42]⟩)⟩],
    .ret (some ⟨u8Ty, .copy stored⟩), []⟩
  let dead : MemoryBlock s0Low := ⟨⟨1⟩, [], [⟨orig, .beginLifetime ⟨1⟩⟩, ⟨orig, read⟩], .trap .abort orig, []⟩
  { project := base.project, entry := mainFn, signatures := base.signatures
    functions := [(mainFn, [(⟨0⟩, u8Ty), (⟨1⟩, u8Ty)], ⟨⟨0⟩, #[entry, dead]⟩)]
    storage := [(mainFn, [(⟨0⟩, .materialized), (⟨1⟩, .virtual)])]
    layouts := [(mainFn, [(⟨0⟩, .scalar 1 1)])] }

/-- The classifier's physical byte and virtual destination survive unchanged in
a well-signed Memory input. Only the dead read differs from P3's raw output. -/
theorem signed_materialized_read_handoff :
    let stored : MemoryPlace _ u8Ty := ⟨p0, .materialized⟩
    let dst : MemoryPlace _ u8Ty := ⟨p1, .virtual⟩
    let original := physicalReadMemory (.op (opcode := .read) dst () .nil [] [⟨u8Ty, stored⟩])
    let nullary := physicalReadMemory (.op (opcode := .read) dst () .nil [] [])
    let signed := physicalReadMemory (.op (opcode := .read) dst () (.cons (.copy stored) .nil) [] [])
    lowerMemory escapedU8MIR = .ok original ∧
      signed.storage = original.storage ∧ signed.layouts = original.layouts ∧
      ¬ nullary.HandoffWF (language := s0Lang) ∧ signed.HandoffWF (language := s0Lang) := by
  letI := s0Lang.typeDecidableEq
  refine ⟨by with_unfolding_all rfl, rfl, rfl, fun wf => ?_, (checkHandoff_iff _).mp (by with_unfolding_all decide)⟩
  exact Bool.noConfusion (show false = true by with_unfolding_all
    exact (checkOpSignatures_iff _).mpr wf.opSignaturesWF)

private theorem unaryReadMIR_wf : unaryReadMIR.HandoffWF (language := s0Lang) := by
  letI := s0Lang.typeDecidableEq
  refine mir_handoffWF_of_u8
    ((Concrete.Memory.checkPromotion_iff _).mp (by with_unfolding_all rfl))
    ((checkView_iff (unaryReadMIR.logicalView (language := s0Lang))).mp (by with_unfolding_all decide)) ?_
  intro fn locals graph hm r ty hloc
  cases List.mem_singleton.mp hm
  simp only [List.mem_cons, List.not_mem_nil, or_false] at hloc
  rcases hloc with h | h <;> cases h <;> rfl

example :
    let edge := (registry (prodPasses lcbProfile)).lowerMemory
    ∃ mem,
      edge.inputInvariant unaryReadMIR ∧
      edge.run unaryReadMIR = .ok mem ∧
      edge.outputInvariant mem ∧
      edge.success unaryReadMIR mem ∧
      RetainsTypedRoots unaryReadMIR mem ∧
      mem.storage = [(mainFn, [(⟨0⟩, .virtual), (⟨1⟩, .virtual)])] ∧
      mem.layouts = [(mainFn, [])] := by
  intro edge
  have hVal := lowerMemory_validated (prodPasses lcbProfile) rfl
  have hGraphOk : (lowerGraph (language := s0Lang) unaryReadMIR).isOk = true := by
    with_unfolding_all decide
  cases hG : lowerGraph (language := s0Lang) unaryReadMIR with
  | error e => rw [hG] at hGraphOk; cases hGraphOk
  | ok mem =>
    have hRun : edge.run unaryReadMIR = .ok mem := lowerMemory_eq_lowerGraph_of_ok hG
    obtain ⟨hOutWF, hLow, hMut⟩ := hVal.1 unaryReadMIR mem unaryReadMIR_wf hRun
    have hsl : ((lowerGraph (language := s0Lang) unaryReadMIR).toOption.map
        fun x => (x.storage, x.layouts)) =
        some ([(mainFn, [(⟨0⟩, .virtual), (⟨1⟩, .virtual)])],
          [(mainFn, [])]) := by
      with_unfolding_all rfl
    rw [hG] at hsl
    simp only [Except.toOption, Option.map_some, Option.some.injEq, Prod.mk.injEq] at hsl
    exact ⟨mem, unaryReadMIR_wf, hRun, hOutWF, ⟨hLow, hMut⟩, hLow.retainsTypedRoots, hsl.1, hsl.2⟩

-- Witness 4: zero-byte materialized empty linear nominal (`constructEmpty` + `destructure`).
private def emptyNominalMIR : MIR s0Low lcbProfile :=
  let b0 : MBlock :=
    ⟨⟨0⟩, [],
      [⟨orig, .op (opcode := .named ⟨"constructEmpty"⟩) (types := []) pe () .nil [] []⟩,
       ⟨orig, .destructure pe []⟩,
       ⟨orig, .endLifetime ⟨0⟩⟩],
      .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩
  { base with
    declarations := emptyDecls
    functions := [(mainFn, [(⟨0⟩, emptyTy)], ⟨⟨0⟩, #[b0]⟩)] }

private theorem emptyNominalMIR_wf : emptyNominalMIR.HandoffWF (language := s0Lang) := by
  letI := s0Lang.typeDecidableEq
  refine ⟨(checkView_iff (emptyNominalMIR.logicalView (language := s0Lang))).mp (by with_unfolding_all decide), ?_,
    (Concrete.Memory.checkPromotion_iff _).mp (by with_unfolding_all rfl)⟩
  intro fn locals graph hm r ty hloc _
  cases List.mem_singleton.mp hm
  cases List.mem_singleton.mp hloc
  exact empty_layout_ok

example :
    let edge := (registry (prodPasses lcbProfile)).lowerMemory
    ∃ mem,
      edge.inputInvariant emptyNominalMIR ∧
      edge.run emptyNominalMIR = .ok mem ∧
      edge.outputInvariant mem ∧
      edge.success emptyNominalMIR mem ∧
      RetainsTypedRoots emptyNominalMIR mem ∧
      mem.storage = [(mainFn, [(⟨0⟩, .materialized)])] ∧
      mem.layouts = [(mainFn, [(⟨0⟩, .scalar 0 1)])] := by
  intro edge
  letI := s0Lang.typeDecidableEq
  have hWF := emptyNominalMIR_wf
  have hVal := lowerMemory_validated (prodPasses lcbProfile) rfl
  have hGraphOk : (lowerGraph (language := s0Lang) emptyNominalMIR).isOk = true := by
    with_unfolding_all decide
  cases hG : lowerGraph (language := s0Lang) emptyNominalMIR with
  | error e => rw [hG] at hGraphOk; cases hGraphOk
  | ok mem =>
    have hRun : edge.run emptyNominalMIR = .ok mem := lowerMemory_eq_lowerGraph_of_ok hG
    obtain ⟨hOutWF, hLow, hMut⟩ := hVal.1 emptyNominalMIR mem hWF hRun
    have hsl : ((lowerGraph (language := s0Lang) emptyNominalMIR).toOption.map
        fun x => (x.storage, x.layouts)) =
        some ([(mainFn, [(⟨0⟩, .materialized)])], [(mainFn, [(⟨0⟩, .scalar 0 1)])]) := by
      with_unfolding_all rfl
    rw [hG] at hsl
    simp only [Except.toOption, Option.map_some, Option.some.injEq, Prod.mk.injEq] at hsl
    exact ⟨mem, hWF, hRun, hOutWF, ⟨hLow, hMut⟩, hLow.retainsTypedRoots, hsl.1, hsl.2⟩

-- Witness 5: non-empty `mutableLocals` preserved across `lowerMemory`.
private def mutableLocalMIR : MIR s0Low lcbProfile :=
  { base with mutableLocals := [(mainFn, [⟨0⟩])] }

private theorem mutableLocalMIR_wf : mutableLocalMIR.HandoffWF (language := s0Lang) := by
  letI := s0Lang.typeDecidableEq
  refine mir_handoffWF_of_u8
    ((Concrete.Memory.checkPromotion_iff _).mp (by with_unfolding_all rfl))
    ((checkView_iff (mutableLocalMIR.logicalView (language := s0Lang))).mp (by with_unfolding_all decide)) ?_
  intro fn locals graph hm r ty hloc
  cases List.mem_singleton.mp hm
  cases List.mem_singleton.mp hloc
  rfl

example :
    let edge := (registry (prodPasses lcbProfile)).lowerMemory
    ∃ mem,
      edge.inputInvariant mutableLocalMIR ∧
      edge.run mutableLocalMIR = .ok mem ∧
      edge.outputInvariant mem ∧
      edge.success mutableLocalMIR mem ∧
      mem.mutableLocals = [(mainFn, [⟨0⟩])] := by
  intro edge
  have hVal := lowerMemory_validated (prodPasses lcbProfile) rfl
  obtain ⟨mem, hRun⟩ := lowerMemory_ok_of_wf mutableLocalMIR_wf
  obtain ⟨hOutWF, hLow, hMut⟩ := hVal.1 mutableLocalMIR mem mutableLocalMIR_wf hRun
  exact ⟨mem, mutableLocalMIR_wf, hRun, hOutWF, ⟨hLow, hMut⟩, hMut⟩

/-! ### IR1 controls at the Memory-to-SSA boundary -/

private def mutableMemory : M :=
  let root : MemoryPlace _ u8Ty := ⟨p0, .virtual⟩
  { project := base.project, entry := mainFn, signatures := base.signatures
    functions := [(mainFn, [(⟨0⟩, u8Ty)], ⟨⟨0⟩, #[⟨⟨0⟩, [],
      [⟨orig, .beginLifetime ⟨0⟩⟩, ⟨orig, .bind root (.literal ⟨[42]⟩)⟩],
      .ret (some ⟨u8Ty, .copy root⟩), []⟩]⟩)]
    storage := [(mainFn, [(⟨0⟩, .virtual)])], layouts := [(mainFn, [])]
    mutableLocals := [(mainFn, [⟨0⟩])] }

private def promotedRegisterReturn : Interfaces.SSA s0Low lcbProfile :=
  { project := base.project, entry := mainFn, signatures := base.signatures
    functions := [(mainFn, [], ⟨⟨1⟩, #[
      ⟨⟨1⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩,
      ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), [orig, orig]⟩]⟩)]
    layouts := [(mainFn, [])], mutableLocals := [(mainFn, [])] }

/-- The final producer removes the virtual mutable root, preserves the boundary origins,
and retains the function's mutability row. -/
theorem mutable_virtual_register_output :
    Concrete.Memory.ReferenceSSA.buildSSA (slice := slice0) mutableMemory = .ok promotedRegisterReturn ∧
    promotedRegisterReturn.WF (language := s0Lang) ∧
    promotedRegisterReturn.mutableLocals = mutableMemory.materializedMutableLocals ∧
    promotedRegisterReturn.origins = [orig, orig] := by
  have built : Concrete.Memory.ReferenceSSA.buildSSA (slice := slice0) mutableMemory =
      .ok promotedRegisterReturn := by kernel_rfl
  exact ⟨built, Concrete.Memory.ReferenceSSA.buildSSA_wf built,
    by with_unfolding_all rfl, by with_unfolding_all rfl⟩

private def nullaryAddMemory : M :=
  let op : MIRInst s0Low := .op (opcode := .arithmetic (.plain .add)) p0 () .nil [⟨0, .overflow, .residual⟩] []
  let mir : MIR s0Low lcbProfile := {base with functions := [(mainFn, [(⟨0⟩, u8Ty)],
    ⟨⟨0⟩, #[⟨⟨0⟩, [], [⟨orig, op⟩], .ret (some ⟨u8Ty, .copy p0⟩), []⟩]⟩)]}
  (lowerMemory mir).toOption.get (by with_unfolding_all rfl)

theorem nullary_residual_add_rejected : ¬ nullaryAddMemory.HandoffWF (language := s0Lang) := by
  intro wf
  exact Bool.noConfusion (show false = true by with_unfolding_all
    exact (checkOpSignatures_iff _).mpr wf.opSignaturesWF)

theorem materialized_mutable_without_slot_rejected :
    let missing : M := {mutableMemory with storage := [(mainFn, [(⟨0⟩, .materialized)])]}
    missing.materializedMutableLocals = [(mainFn, [⟨0⟩])] ∧ ¬ missing.HandoffWF (language := s0Lang) := by
  refine ⟨by with_unfolding_all rfl, fun wf => ?_⟩
  exact Bool.noConfusion (show false = true by with_unfolding_all
    exact (checkLayoutsMatch_iff _ _).mpr wf.layoutsMatch)

/-- Filtering follows the mutability rows and their root order, even when storage
lists the roots in another order and a function loses every mutable root. -/
example :
    let m : M := {mutableMemory with
      storage := [(mainFn, [(⟨0⟩, .materialized), (⟨1⟩, .virtual), (⟨2⟩, .materialized)]),
        (helperFn, [(⟨0⟩, .virtual)])]
      mutableLocals := [(helperFn, [⟨0⟩]), (mainFn, [⟨2⟩, ⟨1⟩, ⟨0⟩])]}
    m.materializedMutableLocals = [(helperFn, []), (mainFn, [⟨2⟩, ⟨0⟩])] := by
  with_unfolding_all rfl

-- Witness 6: interprocedural `call`/`ret` exercising `lowerMemory_reachable_return_exhausted_iff`
-- (U02 `ReturnAt.exhausted_iff` + suspended caller `ResidentHandles`).
private def callRetSimpleMIR : MIR s0Low lcbProfile :=
  let mainBlk : MBlock :=
    ⟨⟨0⟩, [],
      [⟨orig, .call helperFn (some ⟨u8Ty, p0⟩) [] []⟩],
      .ret (some ⟨u8Ty, .copy p0⟩), []⟩
  let helperBlk : MBlock :=
    ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩
  { base with
    signatures := [(mainFn, ⟨[], some u8Ty⟩), (helperFn, ⟨[], some u8Ty⟩)]
    functions :=
      [(mainFn, [(⟨0⟩, u8Ty)], ⟨⟨0⟩, #[mainBlk]⟩),
       (helperFn, [], ⟨⟨0⟩, #[helperBlk]⟩)] }

private def callRetSimpleMem : M :=
  let vp0 : MemoryPlace _ u8Ty := ⟨p0, .virtual⟩
  let mainBlk : MemoryBlock s0Low :=
    ⟨⟨0⟩, [],
      [⟨orig, .call helperFn (some ⟨u8Ty, vp0⟩) [] []⟩],
      .ret (some ⟨u8Ty, .copy vp0⟩), []⟩
  let helperBlk : MemoryBlock s0Low :=
    ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), []⟩
  { project := base.project
    entry := mainFn
    signatures := [(mainFn, ⟨[], some u8Ty⟩), (helperFn, ⟨[], some u8Ty⟩)]
    functions :=
      [(mainFn, [(⟨0⟩, u8Ty)], ⟨⟨0⟩, #[mainBlk]⟩),
       (helperFn, [], ⟨⟨0⟩, #[helperBlk]⟩)]
    storage := [(mainFn, [(⟨0⟩, .virtual)]), (helperFn, [])]
    layouts := [(mainFn, []), (helperFn, [])] }

private def callRetCaller : MemoryContinuation s0Lang.operands.Ty s0Lang.operands.Val :=
  ⟨startState.advance.toMemoryFrame, some ⟨u8Ty, ⟨p0, .virtual⟩⟩⟩

private def callRetInHelper : State :=
  ⟨⟨helperFn, ⟨0⟩, 0, [], [], [], [], [], [], []⟩, .empty, [callRetCaller], [], {}, 0, false⟩

private def callRetReturned : State :=
  { startState with
    instruction := 1
    live := [⟨0⟩]
    initialized := [⟨0⟩]
    virtualValues := [(⟨0⟩, val42)] }

private theorem callRetSimple_safe : ProgramSafe Src callRetSimpleMIR := by
  have hStep01 : Src.step callRetSimpleMIR startState callRetInHelper := by
    with_unfolding_all
      exact ⟨rfl, ⟨rfl, rfl, [], startState, _, _, rfl, rfl, rfl, rfl, .nil _⟩, [], rfl⟩
  have hStep12 : Src.step callRetSimpleMIR callRetInHelper callRetReturned := by
    with_unfolding_all
      exact ⟨rfl, ⟨_, rfl, rfl, callRetCaller, [], [val42], callRetInHelper, callRetInHelper,
        rfl, rfl, .nil _, rfl,
        .cons ⟨by decide, Or.inl ⟨rfl, rfl⟩⟩ ⟨⟨rfl, nofun⟩, nofun, rfl, ⟨rfl, nofun⟩⟩ (.nil _)⟩, _, rfl⟩
  have hRes2 : Src.result callRetSimpleMIR callRetReturned (.returned 42 ByteArray.empty) := by
    with_unfolding_all rfl
  have hCases : ∀ p, Src.finite callRetSimpleMIR p →
      p = startState ∨ p = callRetInHelper ∨ p = callRetReturned := by
    intro p hp
    apply finite_invariant Src callRetSimpleMIR _
      (fun _ h => .inl (by with_unfolding_all exact h)) _ hp
    rintro _ next (rfl | rfl | rfl) tick
    · have hCall : callRetSimpleMIR.logicalView.Call helperFn (some ⟨u8Ty, ⟨p0, .virtual⟩⟩) []
          startState next false := by
        with_unfolding_all exact tick.2.1.2.2
      obtain ⟨vals, ar, g, eb, hrd, hg, hfind, _, hpo⟩ := hCall
      have e1 : some ([], startState) = some (vals, ar) := by with_unfolding_all exact hrd
      cases e1
      have e2 : some ((callRetSimpleMIR.logicalView.functions[1]'(by with_unfolding_all decide)).2.2) = some g := by
        with_unfolding_all exact hg
      cases Option.some.inj e2
      have e3 : some ((callRetSimpleMIR.logicalView.functions[1]'(by with_unfolding_all decide)).2.2.blocks[0]'(by with_unfolding_all decide)) = some eb := by
        with_unfolding_all exact hfind
      cases Option.some.inj e3
      have hp0 : ((callRetSimpleMIR.logicalView.functions[1]'(by with_unfolding_all decide)).2.2.blocks[0]'(by with_unfolding_all decide)).params = [] := by
        with_unfolding_all rfl
      rw [hp0] at hpo
      cases hpo
      exact .inr (.inl rfl)
    · obtain ⟨blk, hblk, _, hcs⟩ := tick.2.1
      have eb : some ((callRetSimpleMIR.logicalView.functions[1]'(by with_unfolding_all decide)).2.2.blocks[0]'(by with_unfolding_all decide)) = some blk := by
        with_unfolding_all exact hblk
      cases Option.some.inj eb
      have hendEq : ((callRetSimpleMIR.logicalView.functions[1]'(by with_unfolding_all decide)).2.2.blocks[0]'(by with_unfolding_all decide)).ending =
          .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩) := by
        with_unfolding_all rfl
      rw [hendEq] at hcs
      obtain ⟨c, rest, vals, ar, en, hcs', hrd, hend, _, hpo⟩ := hcs
      cases hcs'
      have e1 : some ([val42], callRetInHelper) = some (vals, ar) := by with_unfolding_all exact hrd
      cases e1
      cases hend
      cases hpo with
      | cons hbeg hwr hnil =>
        cases hnil
        rcases hbeg.2 with ⟨_, rfl⟩ | ⟨hmat, _⟩
        · have hst : some callRetReturned = some next := by with_unfolding_all exact hwr.2.2.1
          cases hst
          exact .inr (.inr rfl)
        · have bad : some StorageClass.virtual = some StorageClass.materialized := by with_unfolding_all exact hmat
          cases bad
    · exact (Src.terminal callRetSimpleMIR _ _ hRes2 next tick).elim
  intro p stuck
  rcases hCases p stuck.1 with rfl | rfl | rfl
  · exact stuck.2.1 _ hStep01
  · exact stuck.2.1 _ hStep12
  · exact stuck.2.2 _ hRes2

example :
    let edge := (registry (prodPasses lcbProfile)).lowerMemory
    let resume := Interfaces.Memory.ReturnAt.resume callRetCaller [] callRetInHelper
    edge.inputInvariant callRetSimpleMIR ∧
    edge.run callRetSimpleMIR = .ok callRetSimpleMem ∧
    edge.outputInvariant callRetSimpleMem ∧
    edge.success callRetSimpleMIR callRetSimpleMem ∧
    ResidentHandles callRetSimpleMem resume ∧
    ((Dst.step callRetSimpleMem callRetInHelper { callRetInHelper with resourceExhausted := true } ∧
      Dst.result callRetSimpleMem { callRetInHelper with resourceExhausted := true } .resourceExhausted) ↔
      (∃ ceiling, callRetSimpleMem.ParamsValid callRetCaller.destination.toList [val42] resume ceiling) ∧
        ¬ callRetSimpleMem.ParamSpaceFits callRetCaller.destination.toList resume) := by
  intro edge resume
  letI := s0Lang.typeDecidableEq
  have hWF : callRetSimpleMIR.HandoffWF (language := s0Lang) := by
    refine mir_handoffWF_of_u8
      ((Concrete.Memory.checkPromotion_iff _).mp (by with_unfolding_all rfl))
      ((checkView_iff (callRetSimpleMIR.logicalView (language := s0Lang))).mp (by with_unfolding_all decide)) ?_
    intro fn locals graph hm r ty hloc
    simp only [callRetSimpleMIR, List.mem_cons, List.not_mem_nil, or_false] at hm
    rcases hm with h | h
    · cases h; cases List.mem_singleton.mp hloc; rfl
    · cases h; cases hloc
  have hGraph : lowerGraph (language := s0Lang) callRetSimpleMIR = .ok callRetSimpleMem := by
    with_unfolding_all rfl
  have hRun : edge.run callRetSimpleMIR = .ok callRetSimpleMem := lowerMemory_eq_lowerGraph_of_ok hGraph
  have hVal := lowerMemory_validated (prodPasses lcbProfile) rfl
  obtain ⟨hOutWF, hLow, hMut⟩ := hVal.1 callRetSimpleMIR callRetSimpleMem hWF hRun
  have hDstStep01 : Dst.step callRetSimpleMem startState callRetInHelper := by
    with_unfolding_all
      exact ⟨rfl, ⟨_, rfl, rfl, [], startState, _, _, rfl, rfl, rfl, rfl, .nil _⟩, [], rfl⟩
  have hFinInHelper : Dst.finite callRetSimpleMem callRetInHelper :=
    ⟨startState, by with_unfolding_all rfl, .cons hDstStep01 (.nil _)⟩
  have hRetAt : callRetSimpleMem.ReturnAt (language := s0Lang) callRetInHelper callRetInHelper callRetInHelper
      (some ⟨u8Ty, .literal ⟨[42]⟩⟩) callRetCaller [] [val42] := by
    refine ⟨rfl, ⟨_, by with_unfolding_all rfl, rfl, rfl⟩, rfl, by with_unfolding_all rfl, .nil _, rfl⟩
  obtain ⟨hResResume, hExhIff⟩ :=
    lowerMemory_reachable_return_exhausted_iff hWF hRun callRetSimple_safe hFinInHelper hRetAt
  exact ⟨hWF, hRun, hOutWF, ⟨hLow, hMut⟩, hResResume, hExhIff⟩

-- Witness 7: ambiguous lifetime join loop (`badJoinMIR`) — raw `lowerGraph` fails with `.lifetime`,
-- while production `lowerMemory` succeeds via `specializeMIR` with full `Memory.HandoffWF`,
-- `LowersMemory`, `RetainsTypedRoots`, and diverging executions on both MIR and Memory.
private def badJoinMIR : MIR s0Low lcbProfile :=
  let b0 : MBlock := ⟨⟨0⟩, [], [⟨orig, .bind p0 (.literal ⟨[42]⟩)⟩], .jump ⟨⟨0⟩, []⟩, []⟩
  { base with
    functions := [(mainFn, [(⟨0⟩, u8Ty)], ⟨⟨0⟩, #[b0]⟩)]
    mutableLocals := [(mainFn, [⟨0⟩])] }

private def badJoinBlock : MemoryBlock s0Low :=
  ⟨⟨0⟩, [], [⟨orig, .bind ⟨p0, .virtual⟩ (.literal ⟨[42]⟩)⟩], .jump ⟨⟨0⟩, []⟩, []⟩

private def badJoinGraph : MemoryGraph s0Low := ⟨⟨0⟩, #[badJoinBlock]⟩

private def badJoinPrepared : PreparedGraphs s0Low lcbProfile :=
  { functions := [(mainFn, [(⟨0⟩, u8Ty)], badJoinGraph)]
    storage := [(mainFn, [(⟨0⟩, .virtual)])]
    layouts := [(mainFn, [])] }

private theorem badJoinMIR_wf : badJoinMIR.HandoffWF (language := s0Lang) := by
  letI := s0Lang.typeDecidableEq
  refine mir_handoffWF_of_u8
    ((Concrete.Memory.checkPromotion_iff _).mp (by with_unfolding_all rfl))
    ((checkView_iff (badJoinMIR.logicalView (language := s0Lang))).mp (by with_unfolding_all decide)) ?_
  intro fn locals graph hm r ty hloc
  cases List.mem_singleton.mp hm
  cases List.mem_singleton.mp hloc
  rfl

private theorem badJoinMIR_raw_lowerGraph_err :
    ∃ j, lowerGraph (language := s0Lang) badJoinMIR = .error (.lifetime j) := by
  have hprepExact : prepareGraph (language := s0Lang) badJoinMIR = .ok badJoinPrepared := by
    with_unfolding_all rfl
  cases h : lowerGraph (language := s0Lang) badJoinMIR with
  | error e =>
    cases e with
    | lifetime j => exact ⟨j, rfl⟩
    | layout _ =>
      unfold lowerGraph at h
      rw [hprepExact] at h
      simp only [Except.mapError, bind, Except.bind] at h
      split at h
      · rename_i hinner
        split at hinner
        · cases hinner; cases h
        · cases hinner
      · cases h
  | ok m =>
    obtain ⟨graphs, hprep, hplaced⟩ := (lowerGraph_formation h badJoinMIR_wf.1).placement
    cases Except.ok.inj (hprep.symm.trans hprepExact)
    obtain ⟨placed, _, hpg⟩ := hplaced mainFn [(⟨0⟩, u8Ty)] badJoinGraph (.head _)
    obtain ⟨pb0, _, hblk⟩ := hpg.blocks.forward badJoinBlock (.head _)
    have hbody := hblk.body
    have hdef : definitionRoot [(⟨0⟩, u8Ty)] (MemoryInst.bind (lang := s0Low) ⟨p0, .virtual⟩ (.literal ⟨[42]⟩)) = some ⟨0⟩ := by
      with_unfolding_all rfl
    have hfp : EntryPath badJoinGraph ⟨0⟩ (⟨0⟩, false) := .initial (by with_unfolding_all decide)
    have htp : EntryPath badJoinGraph ⟨0⟩ (⟨0⟩, true) :=
      .edge hfp (by with_unfolding_all decide) (by with_unfolding_all decide)
    generalize pb0.body = dstBody at hbody
    cases hbody with
    | keep hkeep _ =>
      have hch := hkeep ⟨0⟩ hdef
      have h1 := entryLifetime_on_path badJoinGraph badJoinBlock ⟨0⟩ hfp hch
      cases h1
    | start hdef' hch _ =>
      cases Option.some.inj (hdef'.symm.trans hdef)
      have h2 := entryLifetime_on_path badJoinGraph badJoinBlock ⟨0⟩ htp hch
      cases h2

private def badJoinSpecMIR : MIR s0Low lcbProfile :=
  let b0 : MBlock := ⟨⟨0⟩, [], [⟨orig, .bind p0 (.literal ⟨[42]⟩)⟩], .jump ⟨⟨1⟩, []⟩, []⟩
  let b1 : MBlock := ⟨⟨1⟩, [], [⟨orig, .bind p0 (.literal ⟨[42]⟩)⟩], .jump ⟨⟨1⟩, []⟩, []⟩
  { badJoinMIR with functions := [(mainFn, [(⟨0⟩, u8Ty)], ⟨⟨0⟩, #[b0, b1]⟩)] }

private def badJoinSpecMem : M :=
  let vp0 : MemoryPlace _ u8Ty := ⟨p0, .virtual⟩
  let blk0 : MemoryBlock s0Low :=
    ⟨⟨0⟩, [], [⟨orig, .beginLifetime ⟨0⟩⟩, ⟨orig, .bind vp0 (.literal ⟨[42]⟩)⟩], .jump ⟨⟨1⟩, []⟩, []⟩
  let blk1 : MemoryBlock s0Low :=
    ⟨⟨1⟩, [], [⟨orig, .bind vp0 (.literal ⟨[42]⟩)⟩], .jump ⟨⟨1⟩, []⟩, []⟩
  { project := base.project, entry := mainFn, signatures := base.signatures
    functions := [(mainFn, [(⟨0⟩, u8Ty)], ⟨⟨0⟩, #[blk0, blk1]⟩)]
    storage := [(mainFn, [(⟨0⟩, .virtual)])]
    layouts := [(mainFn, [])]
    mutableLocals := [(mainFn, [⟨0⟩])] }

private theorem specializeMIR_badJoin_eq :
    specializeMIR badJoinMIR = badJoinSpecMIR := by
  have hAmb : hasAmbiguousJoin badJoinGraph ⟨0⟩ = true := by
    cases h : hasAmbiguousJoin badJoinGraph ⟨0⟩ with
    | true => rfl
    | false =>
      have hUnamb := rootUnambiguousAt_of_hasAmbiguousJoin_false h (block := badJoinBlock) List.mem_cons_self
      have hfp : EntryPath badJoinGraph ⟨0⟩ (⟨0⟩, false) := .initial (by with_unfolding_all decide)
      have htp : EntryPath badJoinGraph ⟨0⟩ (⟨0⟩, true) :=
        .edge hfp (by with_unfolding_all decide) (by with_unfolding_all decide)
      rcases hUnamb with hP | hNoPred | hNotBoth
      · cases hP
      · exact False.elim (by
          have hHas : badJoinGraph.blocks.any (fun b => b.ending.successors.any (·.target == badJoinBlock.id)) = true := by
            with_unfolding_all decide
          rw [hHas] at hNoPred; cases hNoPred)
      · exact False.elim (hNotBoth ⟨htp, hfp⟩)
  have hRoots : ambiguousRoots [(⟨0⟩, u8Ty)] (badJoinMIR.functions[0].2.2) = [⟨0⟩] := by
    unfold ambiguousRoots
    have hToLog : toLogicalGraph (badJoinMIR.functions[0].2.2) = badJoinGraph := by with_unfolding_all rfl
    simp only [List.map_cons, List.map_nil, List.filter_cons, List.filter_nil, hToLog, hAmb]
    with_unfolding_all rfl
  have hSplit : splitGraphForRoots [⟨0⟩] (badJoinMIR.functions[0].2.2) =
      badJoinSpecMIR.functions[0].2.2 := by
    cbv
  show { badJoinMIR with
    functions := [(mainFn, [(⟨0⟩, u8Ty)],
      splitGraphForRoots (ambiguousRoots [(⟨0⟩, u8Ty)] (badJoinMIR.functions[0].2.2))
        (badJoinMIR.functions[0].2.2))] } = badJoinSpecMIR
  rw [hRoots, hSplit]
  rfl

example :
    let edge := (registry (prodPasses lcbProfile)).lowerMemory
    (∃ j, lowerGraph (language := s0Lang) badJoinMIR = .error (.lifetime j)) ∧
    ∃ mem,
      edge.inputInvariant badJoinMIR ∧
      edge.run badJoinMIR = .ok mem ∧
      edge.outputInvariant mem ∧
      edge.success badJoinMIR mem ∧
      RetainsTypedRoots badJoinMIR mem ∧
      (∃ run, Src.diverges badJoinMIR run) ∧
      (∃ run, Dst.diverges mem run) := by
  intro edge
  have hVal := lowerMemory_validated (prodPasses lcbProfile) rfl
  obtain ⟨mem, hRun⟩ := lowerMemory_ok_of_wf badJoinMIR_wf
  obtain ⟨hOutWF, hLow, hMut⟩ := hVal.1 badJoinMIR mem badJoinMIR_wf hRun
  -- Construct an explicit diverging run of `badJoinMIR` in `Src`.
  let boundSt : State :=
    { startState with
      instruction := 1
      live := [⟨0⟩]
      initialized := [⟨0⟩]
      virtualValues := [(⟨0⟩, val42)] }
  let loopHead : State := { boundSt with instruction := 0 }
  have hInitS : Src.initial badJoinMIR startState := by with_unfolding_all rfl
  have hBind0 : Src.step badJoinMIR startState boundSt := by
    with_unfolding_all
      exact ⟨rfl, ⟨rfl, val42, startState, { boundSt with instruction := 0 }, rfl,
        .cons ⟨by decide, Or.inl ⟨rfl, rfl⟩⟩ ⟨⟨rfl, nofun⟩, nofun, rfl, ⟨rfl, nofun⟩⟩ (.nil _), rfl⟩, [], rfl⟩
  have hJump : Src.step badJoinMIR boundSt loopHead := by
    with_unfolding_all
      exact ⟨rfl, ⟨_, rfl, rfl, [], boundSt, _, rfl, rfl, rfl, .nil _⟩, [], rfl⟩
  have hRebind : Src.step badJoinMIR loopHead boundSt := by
    with_unfolding_all
      exact ⟨rfl, ⟨rfl, val42, loopHead, loopHead, rfl,
        .cons rfl ⟨⟨rfl, fun _ => rfl⟩, nofun, rfl, ⟨rfl, nofun⟩⟩ (.nil _), rfl⟩, [], rfl⟩
  let srcRun : Nat → State
    | 0 => startState
    | n + 1 => if n % 2 = 0 then boundSt else loopHead
  have hDivSrc : Src.diverges badJoinMIR srcRun := by
    refine ⟨hInitS, ?_⟩
    intro i
    cases i with
    | zero => exact hBind0
    | succ k =>
      change Src.step badJoinMIR (if k % 2 = 0 then boundSt else loopHead)
        (if (k + 1) % 2 = 0 then boundSt else loopHead)
      by_cases hmod : k % 2 = 0
      · have hnext : (k + 1) % 2 ≠ 0 := by omega
        simp only [hmod, ↓reduceIte, hnext]
        exact hJump
      · have hnext : (k + 1) % 2 = 0 := by omega
        simp only [hmod, ↓reduceIte, hnext]
        exact hRebind
  -- Identify `mem = badJoinSpecMem` directly from `lowerGraph_formation`'s `PlacedGraph`.
  have hSpecOk : lowerGraph (language := s0Lang) badJoinSpecMIR = .ok mem := by
    have hRun' := hRun
    change lowerMemory badJoinMIR = .ok mem at hRun'
    unfold lowerMemory at hRun'
    obtain ⟨j, hRaw⟩ := badJoinMIR_raw_lowerGraph_err
    rw [hRaw, specializeMIR_badJoin_eq] at hRun'
    cases hSp : lowerGraph (language := s0Lang) badJoinSpecMIR with
    | error _ => rw [hSp] at hRun'; cases hRun'
    | ok m' => rw [hSp] at hRun'; cases Except.ok.inj hRun'; rfl
  letI := s0Lang.typeDecidableEq
  have hSpecWF : (badJoinSpecMIR.logicalView (language := s0Lang)).ViewWF (language := s0Lang) :=
    (checkView_iff (badJoinSpecMIR.logicalView (language := s0Lang))).mp (by with_unfolding_all decide)
  have hSpecHand := lowerGraph_formation hSpecOk hSpecWF
  let specBlk0 : MemoryBlock s0Low :=
    ⟨⟨0⟩, [], [⟨orig, .bind ⟨p0, .virtual⟩ (.literal ⟨[42]⟩)⟩], .jump ⟨⟨1⟩, []⟩, []⟩
  let specBlk1 : MemoryBlock s0Low :=
    ⟨⟨1⟩, [], [⟨orig, .bind ⟨p0, .virtual⟩ (.literal ⟨[42]⟩)⟩], .jump ⟨⟨1⟩, []⟩, []⟩
  let specGraph : MemoryGraph s0Low := ⟨⟨0⟩, #[specBlk0, specBlk1]⟩
  let specPrepared : PreparedGraphs s0Low lcbProfile :=
    { functions := [(mainFn, [(⟨0⟩, u8Ty)], specGraph)]
      storage := [(mainFn, [(⟨0⟩, .virtual)])]
      layouts := [(mainFn, [])] }
  have hPrepExact : prepareGraph (language := s0Lang) badJoinSpecMIR = .ok specPrepared := by
    with_unfolding_all rfl
  obtain ⟨graphs, hPrep, hPlaced⟩ := hSpecHand.placement
  cases Except.ok.inj (hPrep.symm.trans hPrepExact)
  obtain ⟨placedG, hMemFn, hPG⟩ := hPlaced mainFn [(⟨0⟩, u8Ty)] specGraph (.head _)
  have hDef0 : definitionRoot [(⟨0⟩, u8Ty)] (MemoryInst.bind (lang := s0Low) ⟨p0, .virtual⟩ (.literal ⟨[42]⟩)) = some ⟨0⟩ := by
    with_unfolding_all rfl
  -- Block 0 (`id = 0`) starts with `p0` dead (`EntryPath (0, false)`), so `pb0` inserts `beginLifetime 0`.
  obtain ⟨pb0, hpb0Mem, hpb0Blk⟩ := hPG.blocks.forward specBlk0 (.head _)
  have hfp0 : EntryPath specGraph ⟨0⟩ (⟨0⟩, false) := .initial (by with_unfolding_all decide)
  have hpb0Body : pb0.body = [⟨orig, .beginLifetime ⟨0⟩⟩, ⟨orig, .bind ⟨p0, .virtual⟩ (.literal ⟨[42]⟩)⟩] := by
    have hb := hpb0Blk.body
    generalize pb0.body = db at hb
    cases hb with
    | keep hkeep hrest =>
      have h1 := entryLifetime_on_path specGraph specBlk0 ⟨0⟩ hfp0 (hkeep ⟨0⟩ hDef0)
      cases h1
    | start hdef' _ hrest =>
      cases Option.some.inj (hdef'.symm.trans hDef0)
      cases hrest
      rfl
  have hpb0Eq : pb0 = ⟨⟨0⟩, [], [⟨orig, .beginLifetime ⟨0⟩⟩, ⟨orig, .bind ⟨p0, .virtual⟩ (.literal ⟨[42]⟩)⟩], .jump ⟨⟨1⟩, []⟩, []⟩ := by
    cases pb0
    cases hpb0Blk.id; cases hpb0Blk.params; cases hpb0Blk.ending; cases hpb0Blk.boundary
    cases hpb0Body
    rfl
  -- Block 1 (`id = 1`) enters with `p0` live (`EntryPath (1, true)`), so `pb1` keeps `[bind p0 42]`.
  obtain ⟨pb1, hpb1Mem, hpb1Blk⟩ := hPG.blocks.forward specBlk1 (.tail _ (.head _))
  have htp1 : EntryPath specGraph ⟨0⟩ (⟨1⟩, true) :=
    .edge hfp0 (by with_unfolding_all decide) (by with_unfolding_all decide)
  have hpb1Body : pb1.body = [⟨orig, .bind ⟨p0, .virtual⟩ (.literal ⟨[42]⟩)⟩] := by
    have hb := hpb1Blk.body
    generalize pb1.body = db at hb
    cases hb with
    | start hdef' hch _ =>
      cases Option.some.inj (hdef'.symm.trans hDef0)
      have h2 := entryLifetime_on_path specGraph specBlk1 ⟨0⟩ htp1 hch
      cases h2
    | keep _ hrest =>
      cases hrest
      rfl
  have hpb1Eq : pb1 = ⟨⟨1⟩, [], [⟨orig, .bind ⟨p0, .virtual⟩ (.literal ⟨[42]⟩)⟩], .jump ⟨⟨1⟩, []⟩, []⟩ := by
    cases pb1
    cases hpb1Blk.id; cases hpb1Blk.params; cases hpb1Blk.ending; cases hpb1Blk.boundary
    cases hpb1Body
    rfl
  have hPlacedEq : placedG = ⟨⟨0⟩, #[pb0, pb1]⟩ := by
    have hEntry : placedG.entry = ⟨0⟩ := hPG.entry.symm
    have hKeys : specGraph.blocks.toList.map Block.id = placedG.blocks.toList.map Block.id :=
      hPG.blocks.keys Block.id Block.id (fun _ _ h => h.id)
    have hLen : placedG.blocks.toList.length = 2 := by
      have := congrArg List.length hKeys
      simpa [specGraph] using this.symm
    have hListEq : placedG.blocks.toList = [pb0, pb1] := by
      cases hBlks : placedG.blocks.toList with
      | nil => rw [hBlks] at hLen; cases hLen
      | cons a rest =>
        cases rest with
        | nil => rw [hBlks] at hLen; cases hLen
        | cons b rest' =>
          cases rest' with
          | cons _ _ => rw [hBlks] at hLen; cases hLen
          | nil =>
            rw [hBlks] at hKeys hpb0Mem hpb1Mem
            have hKeys' : [⟨0⟩, ⟨1⟩] = [a.id, b.id] := by
              simpa [specGraph, specBlk0, specBlk1] using hKeys
            injection hKeys' with haId hTailKeys
            injection hTailKeys with hbId _
            have hA : a = pb0 := by
              rcases List.mem_cons.mp hpb0Mem with rfl | hb0
              · rfl
              · cases List.mem_singleton.mp hb0
                rw [hpb0Eq] at hbId; cases hbId
            have hB : b = pb1 := by
              rcases List.mem_cons.mp hpb1Mem with rfl | hb1
              · rw [hpb1Eq] at haId; cases haId
              · exact (List.mem_singleton.mp hb1).symm
            rw [hA, hB]
    rcases placedG with ⟨ent, ⟨blks⟩⟩
    dsimp only at hEntry hListEq
    subst hEntry
    subst hListEq
    rfl
  have hMemShape : mem = { badJoinSpecMem with functions := [(mainFn, [(⟨0⟩, u8Ty)], placedG)] } := by
    have hUnf := hSpecOk
    unfold lowerGraph at hUnf
    rw [hPrepExact] at hUnf
    simp only [Except.mapError, bind, Except.bind, pure, Except.pure, specPrepared,
      List.mapM_cons, List.mapM_nil] at hUnf
    split at hUnf
    · cases hUnf
    · rename_i fns hFns
      cases Except.ok.inj hUnf
      have hFnOnly : fns = [(mainFn, [(⟨0⟩, u8Ty)], placedG)] := by
        split at hFns
        · cases hFns
        · rename_i res hRes
          cases Except.ok.inj hFns
          split at hRes
          · cases hRes
          · rename_i pg hPg
            cases Except.ok.inj hRes
            cases List.mem_singleton.mp hMemFn
            rfl
      rw [hFnOnly]
      rfl
  -- Build the diverging target run directly on `mem = badJoinSpecMem`.
  let mInit : State := startState
  let mOpened : State := { mInit with instruction := 1, live := [⟨0⟩] }
  let mBound0 : State :=
    { mInit with instruction := 2, live := [⟨0⟩], initialized := [⟨0⟩], virtualValues := [(⟨0⟩, val42)] }
  let mHead1 : State := { mBound0 with block := ⟨1⟩, instruction := 0 }
  let mBound1 : State := { mHead1 with instruction := 1 }
  let dstRun : Nat → State
    | 0 => mInit
    | 1 => mOpened
    | 2 => mBound0
    | n + 3 => if n % 2 = 0 then mHead1 else mBound1
  have hDivDst : Dst.diverges mem dstRun := by
    rw [hMemShape, hPlacedEq, hpb0Eq, hpb1Eq]
    refine ⟨by with_unfolding_all rfl, fun i => ?_⟩
    match i with
    | 0 =>
      with_unfolding_all
        exact ⟨rfl, ⟨_, rfl, { mOpened with instruction := 0 }, ⟨by decide, Or.inl ⟨rfl, rfl⟩⟩, rfl⟩, [], rfl⟩
    | 1 =>
      with_unfolding_all
        exact ⟨rfl, ⟨_, rfl, val42, mOpened, { mBound0 with instruction := 1 }, rfl,
          ⟨⟨rfl, nofun⟩, nofun, rfl, ⟨rfl, nofun⟩⟩, rfl⟩, [], rfl⟩
    | 2 =>
      with_unfolding_all
        exact ⟨rfl, ⟨_, rfl, rfl, [], mBound0, _, rfl, rfl, rfl, .nil _⟩, [], rfl⟩
    | k + 3 =>
      change Dst.step _ (if k % 2 = 0 then mHead1 else mBound1)
        (if (k + 1) % 2 = 0 then mHead1 else mBound1)
      by_cases hmod : k % 2 = 0
      · have hnext : (k + 1) % 2 ≠ 0 := by omega
        simp only [hmod, ↓reduceIte, hnext]
        with_unfolding_all
          exact ⟨rfl, ⟨_, rfl, val42, mHead1, mHead1, rfl,
            ⟨⟨rfl, fun _ => rfl⟩, nofun, rfl, ⟨rfl, nofun⟩⟩, rfl⟩, [], rfl⟩
      · have hnext : (k + 1) % 2 = 0 := by omega
        simp only [hmod, ↓reduceIte, hnext]
        with_unfolding_all
          exact ⟨rfl, ⟨_, rfl, rfl, [], mBound1, _, rfl, rfl, rfl, .nil _⟩, [], rfl⟩
  exact ⟨badJoinMIR_raw_lowerGraph_err, mem, badJoinMIR_wf, hRun, hOutWF, ⟨hLow, hMut⟩,
    hLow.retainsTypedRoots, ⟨srcRun, hDivSrc⟩, ⟨dstRun, hDivDst⟩⟩

-- Witness 8: generic `CoreLanguage` operation control for `ISS-0125` `ResidentHandles.of_operation`:
-- for ANY `CoreLanguage`, any operation step preserves both active and suspended-caller handle residency.
example {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {memory : Interfaces.Memory lang profile} {q : MemoryRegisters language profile}
    {logical : Bool} {env op inputs output values addresses result effects changed}
    (hRes : ResidentHandles memory q)
    (hOp : language.operation env op inputs output values profile.memoryTarget addresses
      (Interfaces.Memory.operationStore q logical) result effects changed) :
    ResidentHandles memory (Interfaces.Memory.applyOperation q logical changed) ∧
    (∀ ceiling, profile.memoryTarget.addressCeiling ≤ ceiling →
      memory.TransferCheckpoint (Interfaces.Memory.applyOperation q logical changed) ceiling) :=
  let hNext := ResidentHandles.of_operation hRes hOp
  ⟨hNext, fun _ hge => hNext.transferCheckpoint hge⟩

/-! ### 3. Ten D5 rejected wrong-compiler mutants on fixed `slice0` -/

-- Mutant 1: alters the lowered return literal `42` to `43`.
private def wrongReturnMemory : M :=
  let vp0 : MemoryPlace _ u8Ty := ⟨p0, .virtual⟩
  let blk : MemoryBlock s0Low :=
    ⟨⟨0⟩, [], [⟨orig, .beginLifetime ⟨0⟩⟩, ⟨orig, .bind vp0 (.literal ⟨[43]⟩)⟩],
      .ret (some ⟨u8Ty, .copy vp0⟩), []⟩
  { project := base.project, entry := mainFn, signatures := base.signatures
    functions := [(mainFn, [(⟨0⟩, u8Ty)], ⟨⟨0⟩, #[blk]⟩)]
    storage := [(mainFn, [(⟨0⟩, .virtual)])], layouts := [(mainFn, [])] }

example :
    let mutant := passesWithLowerMemory lcbProfile fun _ => .ok wrongReturnMemory
    ¬ (registry mutant).lowerMemory.Validated := by
  intro mutant hVal
  have hLow := (hVal.1 base wrongReturnMemory base_wf rfl).2.1
  obtain ⟨_, _, hSafe, _, _, _⟩ := Concrete.Memory.BindReturn.refines_42
  let opened : State := { startState with live := [⟨0⟩] }
  let val43 : s0Lang.operands.Val := .scalar (.int .u8 43)
  let stored : State := { opened with initialized := [⟨0⟩], virtualValues := [(⟨0⟩, val43)] }
  let bound42 : State := { startState with live := [⟨0⟩], initialized := [⟨0⟩], virtualValues := [(⟨0⟩, val42)] }
  have hStep1 : Dst.step wrongReturnMemory startState opened.advance := by
    with_unfolding_all exact ⟨rfl, ⟨_, rfl, opened, ⟨by decide, Or.inl ⟨rfl, rfl⟩⟩, rfl⟩, [], rfl⟩
  have hStep2 : Dst.step wrongReturnMemory opened.advance { stored with instruction := 2 } := by
    with_unfolding_all
      exact ⟨rfl, ⟨_, rfl, val43, opened.advance, _, rfl, ⟨⟨rfl, fun _ => rfl⟩, nofun, rfl, rfl, nofun⟩, rfl⟩, [], rfl⟩
  have hFin : Dst.finite wrongReturnMemory { stored with instruction := 2 } :=
    ⟨startState, by with_unfolding_all rfl, .cons hStep1 (.cons hStep2 (.nil _))⟩
  have hRes : Dst.result wrongReturnMemory { stored with instruction := 2 } (.returned 43 ByteArray.empty) := by
    with_unfolding_all rfl
  rcases LowersMemory.result_or_exhausted hLow hSafe hFin hRes with ⟨p, hpFin, hpRes, _⟩ | hBad
  · have hCases : p = startState ∨ p = { bound42 with instruction := 1 } := by
      apply finite_invariant Src base _ (fun _ h => .inl (by with_unfolding_all exact h)) _ hpFin
      rintro _ next (rfl | rfl) tick
      · have step : base.logicalView.InstructionStep startState next true (.bind ⟨p0, .virtual⟩ (.literal ⟨[42]⟩)) := by
          with_unfolding_all exact tick.2.1.2
        obtain ⟨v, ar, s, hrd, hw, rfl⟩ := step
        have e : some (val42, startState) = some (v, ar) := by with_unfolding_all exact hrd
        cases e
        cases hw with
        | cons hbeg hwr hnil =>
          cases hnil
          rcases hbeg.2 with ⟨_, rfl⟩ | ⟨hmat, _⟩
          · have hst : some bound42 = some s := by with_unfolding_all exact hwr.2.2.1
            cases hst; exact .inr rfl
          · have bad : some StorageClass.virtual = some StorageClass.materialized := by with_unfolding_all exact hmat
            cases bad
      · exact (Src.terminal base _ (.returned 42 ByteArray.empty) (by with_unfolding_all rfl) next tick).elim
    rcases hCases with rfl | rfl
    · have bad : none = some (ConcreteSpec.Transition.Observation.returned 43 ByteArray.empty) := by with_unfolding_all exact hpRes
      cases bad
    · have bad : some (ConcreteSpec.Transition.Observation.returned 42 ByteArray.empty) =
          some (ConcreteSpec.Transition.Observation.returned 43 ByteArray.empty) := by
        with_unfolding_all exact hpRes
      cases bad
  · cases hBad

-- Mutant 2: unplaced mutant (drops inserted `beginLifetime`, leaving target stuck on safe `base`).
example :
    let unplaced : M := { base.logicalView with layouts := [(mainFn, [])] }
    let mutant := passesWithLowerMemory lcbProfile fun _ => .ok unplaced
    ¬ (registry mutant).lowerMemory.Validated := by
  intro unplaced mutant hVal
  have hLow := (hVal.1 base unplaced base_wf rfl).2.1
  obtain ⟨_, _, hSafe, _, _, _⟩ := Concrete.Memory.BindReturn.refines_42
  exact (hLow.2.2.2.2.2.2.2.2.2.2 hSafe).2.2 startState Concrete.Memory.BindReturn.unplaced_stuck

-- Mutant 3: drops declared local root `⟨0⟩` from `mem.functions`, violating frozen `RetainsTypedRoots`.
example :
    let mutant := passesWithLowerMemory lcbProfile fun mir =>
      (lowerMemory mir).map fun mem =>
        { mem with functions := List.map (fun (fn, _, g) => (fn, [], g)) mem.functions }
    ¬ (registry mutant).lowerMemory.Validated := by
  intro mutant hVal
  obtain ⟨mem, hOk⟩ := lowerMemory_ok_of_wf base_wf
  let bad : M := { mem with functions := List.map (fun (fn, _, g) => (fn, [], g)) mem.functions }
  have hRun : (registry mutant).lowerMemory.run base = .ok bad := by
    dsimp only [registry, passesWithLowerMemory, mutant]
    rw [hOk]; rfl
  have hRet := (hVal.1 base bad base_wf hRun).2.1.retainsTypedRoots
  obtain ⟨dstLocs, _, hMemDst, hIff⟩ := hRet.2.2.2.2.1 mainFn [(⟨0⟩, u8Ty)] _ List.mem_cons_self
  have hEmpty : dstLocs = [] := by
    simp only [bad, List.mem_map] at hMemDst
    obtain ⟨⟨_, _, _⟩, _, heq⟩ := hMemDst
    cases heq
    rfl
  have hIn := (hIff ⟨0⟩ u8Ty).mp List.mem_cons_self
  rw [hEmpty] at hIn
  cases hIn

-- Mutant 4: retypes declared local root `⟨0⟩` from `u8` to `bool`, violating frozen `RetainsTypedRoots`.
example :
    let mutant := passesWithLowerMemory lcbProfile fun mir =>
      (lowerMemory mir).map fun mem =>
        { mem with functions := List.map (fun (fn, locs, g) =>
            (fn, List.map (fun (r, _) => (r, boolTy)) locs, g)) mem.functions }
    ¬ (registry mutant).lowerMemory.Validated := by
  intro mutant hVal
  obtain ⟨mem, hOk⟩ := lowerMemory_ok_of_wf base_wf
  let bad : M :=
    { mem with functions := List.map (fun (fn, locs, g) =>
        (fn, List.map (fun (r, _) => (r, boolTy)) locs, g)) mem.functions }
  have hRun : (registry mutant).lowerMemory.run base = .ok bad := by
    dsimp only [registry, passesWithLowerMemory, mutant]
    rw [hOk]; rfl
  have hRet := (hVal.1 base bad base_wf hRun).2.1.retainsTypedRoots
  obtain ⟨dstLocs, _, hMemDst, hIff⟩ := hRet.2.2.2.2.1 mainFn [(⟨0⟩, u8Ty)] _ List.mem_cons_self
  have hIn := (hIff ⟨0⟩ u8Ty).mp List.mem_cons_self
  simp only [bad, List.mem_map] at hMemDst
  obtain ⟨⟨_, origLocs, _⟩, _, heq⟩ := hMemDst
  cases heq
  simp only [List.mem_map] at hIn
  obtain ⟨⟨_, _⟩, _, hPair⟩ := hIn
  cases hPair

-- Mutant 5: promotes nominal root `⟨0⟩` to `.virtual`, violating `PromotionSound`.
example :
    let mutant := passesWithLowerMemory lcbProfile fun mir =>
      (lowerMemory mir).map fun mem =>
        { mem with storage := List.map (fun (fn, cls) =>
            (fn, List.map (fun (r, _) => (r, .virtual)) cls)) mem.storage }
    ¬ (registry mutant).lowerMemory.Validated := by
  intro mutant hVal
  obtain ⟨mem, hOk⟩ := lowerMemory_ok_of_wf emptyNominalMIR_wf
  let bad : M :=
    { mem with storage := List.map (fun (fn, cls) =>
        (fn, List.map (fun (r, _) => (r, .virtual)) cls)) mem.storage }
  have hRun : (registry mutant).lowerMemory.run emptyNominalMIR = .ok bad := by
    dsimp only [registry, passesWithLowerMemory, mutant]
    rw [hOk]; rfl
  have hProm := (hVal.1 emptyNominalMIR bad emptyNominalMIR_wf hRun).2.1.2.2.2.2.2.1
  obtain ⟨cls, st, hLuFn, hLuR, hIff⟩ :=
    hProm.1 mainFn [(⟨0⟩, emptyTy)] _ List.mem_cons_self ⟨0⟩ emptyTy List.mem_cons_self
  have hVirt : st = .virtual := by
    have hMemFn := AList.lookup_mem hLuFn
    simp only [bad, List.mem_map] at hMemFn
    obtain ⟨⟨_, origCls⟩, _, heq⟩ := hMemFn
    cases heq
    have hMemR := AList.lookup_mem hLuR
    simp only [List.mem_map] at hMemR
    obtain ⟨⟨_, _⟩, _, hrEq⟩ := hMemR
    cases hrEq
    rfl
  exact Bool.noConfusion (show false = true from (hIff.mp hVirt).1)

-- Mutant 6: drops `memory.mutableLocals` to `[]` on `mutableLocalMIR`.
example :
    let mutant := passesWithLowerMemory lcbProfile fun mir =>
      (lowerMemory mir).map fun mem => { mem with mutableLocals := [] }
    ¬ (registry mutant).lowerMemory.Validated := by
  intro mutant hVal
  obtain ⟨mem, hOk⟩ := lowerMemory_ok_of_wf mutableLocalMIR_wf
  let bad : M := { mem with mutableLocals := [] }
  have hRun : (registry mutant).lowerMemory.run mutableLocalMIR = .ok bad := by
    dsimp only [registry, passesWithLowerMemory, mutant]
    rw [hOk]; rfl
  have hMut := (hVal.1 mutableLocalMIR bad mutableLocalMIR_wf hRun).2.2
  cases hMut

-- Mutant 7: substitutes `memory.project` with `otherProject ≠ base.project`.
example :
    let mutant := passesWithLowerMemory lcbProfile fun mir =>
      (lowerMemory mir).map fun mem => { mem with project := otherProject }
    ¬ (registry mutant).lowerMemory.Validated := by
  intro mutant hVal
  obtain ⟨mem, hOk⟩ := lowerMemory_ok_of_wf base_wf
  let bad : M := { mem with project := otherProject }
  have hRun : (registry mutant).lowerMemory.run base = .ok bad := by
    dsimp only [registry, passesWithLowerMemory, mutant]
    rw [hOk]; rfl
  have hProj := (hVal.1 base bad base_wf hRun).2.1.1
  exact otherProject_ne_base hProj

-- Mutant 8: drops block origins from an unreachable block, violating `PreservesOrigins`.
private def deadOrigin : Origin := ⟨⟨99⟩, orig.lexical, orig.evidenceKey⟩

private def deadOriginMIR : MIR s0Low lcbProfile :=
  let b0 : MBlock := base.functions[0].2.2.blocks[0]
  let b1 : MBlock := ⟨⟨1⟩, [], [], .trap .abort deadOrigin, [deadOrigin]⟩
  { base with functions := [(mainFn, [(⟨0⟩, u8Ty)], ⟨⟨0⟩, #[b0, b1]⟩)] }

example :
    let mutant := passesWithLowerMemory lcbProfile fun _ => lowerMemory base
    ¬ (registry mutant).lowerMemory.Validated := by
  intro mutant hVal
  letI := s0Lang.typeDecidableEq
  have hDeadWF : deadOriginMIR.HandoffWF (language := s0Lang) := by
    refine mir_handoffWF_of_u8
      ((Concrete.Memory.checkPromotion_iff _).mp (by with_unfolding_all rfl))
      ((checkView_iff (deadOriginMIR.logicalView (language := s0Lang))).mp (by with_unfolding_all decide)) ?_
    intro fn locals graph hm r ty hloc
    cases List.mem_singleton.mp hm
    cases List.mem_singleton.mp hloc
    rfl
  obtain ⟨memBase, hOk⟩ := lowerMemory_ok_of_wf base_wf
  have hRun : (registry mutant).lowerMemory.run deadOriginMIR = .ok memBase := hOk
  have hOrigs := (hVal.1 deadOriginMIR memBase hDeadWF hRun).2.1.2.2.1
  have hInSrc : deadOrigin ∈ deadOriginMIR.origins := by
    with_unfolding_all decide
  have hInBase : deadOrigin ∈ memBase.origins := hOrigs.2 deadOrigin hInSrc
  have hOrigBase := (lowerMemory_lowersMemory base_wf hOk).2.2.1
  have hInBaseSrc : deadOrigin ∈ base.origins := hOrigBase.1 deadOrigin hInBase
  have hNotIn : deadOrigin ∉ base.origins := by
    with_unfolding_all decide
  exact hNotIn hInBaseSrc

-- Mutant 9: wraps raw `lowerGraph` without ambiguous-join specialization, refusing well-formed
-- `badJoinMIR` against the frozen `refusal := fun _ _ => False` contract.
example :
    let rawPass (mir : MIR s0Low lcbProfile) : Except StageFailure M :=
      match lowerGraph (language := s0Lang) mir with
      | .ok m => .ok m
      | .error _ => .error (.invalidInput invalidMIRRule)
    let mutant := passesWithLowerMemory lcbProfile rawPass
    ¬ (registry mutant).lowerMemory.Validated := by
  intro rawPass mutant hVal
  have hErr : (registry mutant).lowerMemory.run badJoinMIR = .error (.invalidInput invalidMIRRule) := by
    change rawPass badJoinMIR = .error (.invalidInput invalidMIRRule)
    unfold rawPass
    obtain ⟨j, hRaw⟩ := badJoinMIR_raw_lowerGraph_err
    rw [hRaw]
  exact hVal.2 badJoinMIR (.invalidInput invalidMIRRule) badJoinMIR_wf hErr

-- Mutant 10: corrupts materialized root layout from `.scalar 0 1` to `.scalar 4 4` on `emptyNominalMIR`,
-- violating `LayoutsMatch`.
example :
    let mutant := passesWithLowerMemory lcbProfile fun mir =>
      (lowerMemory mir).map fun mem =>
        { mem with layouts := List.map (fun (fn, ls) =>
            (fn, List.map (fun (r, _) => (r, .scalar 4 4)) ls)) mem.layouts }
    ¬ (registry mutant).lowerMemory.Validated := by
  intro mutant hVal
  have hGraphOk : (lowerGraph (language := s0Lang) emptyNominalMIR).isOk = true := by
    with_unfolding_all decide
  cases hG : lowerGraph (language := s0Lang) emptyNominalMIR with
  | error _ => rw [hG] at hGraphOk; cases hGraphOk
  | ok mem =>
    have hOk : lowerMemory emptyNominalMIR = .ok mem := lowerMemory_eq_lowerGraph_of_ok hG
    let bad : M :=
      { mem with layouts := List.map (fun (fn, ls) =>
          (fn, List.map (fun (r, _) => (r, .scalar 4 4)) ls)) mem.layouts }
    have hRun : (registry mutant).lowerMemory.run emptyNominalMIR = .ok bad := by
      dsimp only [registry, passesWithLowerMemory, mutant]
      rw [hOk]; rfl
    have hLayMatch := (hVal.1 emptyNominalMIR bad emptyNominalMIR_wf hRun).2.1.2.2.2.1
    have hRet := (hVal.1 emptyNominalMIR bad emptyNominalMIR_wf hRun).2.1.retainsTypedRoots
    have hLayEq : ((lowerGraph (language := s0Lang) emptyNominalMIR).toOption.map (·.layouts)) =
        some [(mainFn, [(⟨0⟩, .scalar 0 1)])] := by
      with_unfolding_all rfl
    rw [hG] at hLayEq
    have hMemLay : mem.layouts = [(mainFn, [(⟨0⟩, .scalar 0 1)])] := Option.some.inj hLayEq
    have hLayIn : (mainFn, [(⟨0⟩, Layout.scalar 4 4)]) ∈ bad.layouts := by
      simp only [bad, hMemLay, List.map_cons, List.map_nil]
      exact List.mem_cons_self
    obtain ⟨dstLocs, dstGraph, ty, _, hMemFn, hRootTy, _, _, hBadMatch⟩ :=
      hLayMatch.2 mainFn [(⟨0⟩, Layout.scalar 4 4)] (⟨0⟩ : PlaceId) (Layout.scalar 4 4) hLayIn List.mem_cons_self
    obtain ⟨srcLocs, _, hMemSrc, hIff⟩ := hRet.2.2.2.2.2 mainFn dstLocs dstGraph hMemFn
    cases List.mem_singleton.mp hMemSrc
    have hInSrc : ((⟨0⟩ : PlaceId), ty) ∈ [(⟨0⟩, emptyTy)] := (hIff ⟨0⟩ ty).mp hRootTy
    cases List.mem_singleton.mp hInSrc
    have hDecl : bad.declarations = emptyNominalMIR.declarations :=
      (hVal.1 emptyNominalMIR bad emptyNominalMIR_wf hRun).2.1.2.2.2.2.1.2
    have hTrue : s0Lang.layout bad.declarations lcbProfile.memoryTarget emptyTy = some (.scalar 0 1) := by
      rw [hDecl]
      rfl
    rw [hTrue] at hBadMatch
    cases Option.some.inj hBadMatch


/-! ### Relaxed `LowersMemory`: a differently shaped carrier derived from the registered output

The 2026-12-06 reseal removed the checkpoint simulation from `LowersMemory`; it is now the
internal proof technique `Memory.CheckpointRefinement`. The control starts from the registered
`lowerMemory` output for `return 42` (`bindReturnControl`) and its `LowersMemory` evidence, and
mutates only the graph: every block returns the literal `42` directly, and the eliminated
instructions' origins move to the block's control-boundary metadata. The facts that read only
the function and locals tables carry over from the producer; the graph facts and the behavior
are proved for the mutant. The relaxed contract accepts it, and the checkpoint refinement
refuses it: the source binds root 0, which the carrier never begins. -/

/-- The registered `lowerMemory` output for `bindReturnControl` (checked by
`bindReturn_lowered`). -/
private def bindReturnMemory : M :=
  let root : MemoryPlace s0Lang.operands.Ty u8Ty := ⟨⟨⟨0⟩, []⟩, .virtual⟩
  { project := base.project, entry := base.entry, signatures := base.signatures
    functions := [(base.entry, [(⟨0⟩, u8Ty)], ⟨⟨0⟩, #[⟨⟨0⟩, [],
      [⟨orig, .beginLifetime ⟨0⟩⟩, ⟨orig, .bind root (.literal ⟨[42]⟩)⟩],
      .ret (some ⟨u8Ty, .copy root⟩), []⟩]⟩)]
    storage := [(base.entry, [(⟨0⟩, .virtual)])], layouts := [(base.entry, [])] }

private theorem bindReturn_lowered : lowerMemory base = .ok bindReturnMemory := by
  kernel_rfl

/-- `LowersMemory` for the registered output, from the registered stage's validation. -/
private theorem bindReturn_lowersMemory : LowersMemory (language := s0Lang) base bindReturnMemory :=
  ((lowerMemory_validated (prodPasses lcbProfile) rfl).1 base bindReturnMemory base_wf
    bindReturn_lowered).2.1

/-- Replace every graph of `m` by `f` of it; every other table stays. -/
private def mapGraphs (f : MemoryGraph s0Low → MemoryGraph s0Low) (m : M) : M :=
  { m with functions := List.map (fun (row : FnId × LocalTypes s0Lang.operands.Ty × MemoryGraph s0Low) =>
      (row.1, row.2.1, f row.2.2)) m.functions }

private theorem mem_mapGraphs {f : MemoryGraph s0Low → MemoryGraph s0Low} {m : M} {fn locals graph} :
    (fn, locals, graph) ∈ (mapGraphs f m).functions ↔
      ∃ original, (fn, locals, original) ∈ m.functions ∧ graph = f original := by
  simp only [mapGraphs, List.mem_map, Prod.mk.injEq]
  constructor
  · rintro ⟨⟨fn', locals', original⟩, member, rfl, rfl, rfl⟩
    exact ⟨original, member, rfl⟩
  · rintro ⟨original, member, rfl⟩
    exact ⟨(fn, locals, original), member, rfl, rfl, rfl⟩

private theorem mapGraphs_keys (f : MemoryGraph s0Low → MemoryGraph s0Low) (m : M) :
    List.map Prod.fst (mapGraphs f m).functions = List.map Prod.fst m.functions := by
  simp [mapGraphs, List.map_map, Function.comp_def]

/-- The facts of `LowersMemory` that read the function table only through its locals carry
over to any graph mutation. -/
private theorem mapGraphs_tables {mir : MIR s0Low lcbProfile} {m : M} (f : MemoryGraph s0Low → MemoryGraph s0Low)
    (lowered : LowersMemory (language := s0Lang) mir m) :
    LayoutsMatch s0Lang.layout (mapGraphs f m) ∧
    PromotionSound (language := s0Lang) mir (mapGraphs f m) ∧
    RetainsTypedRoots mir (mapGraphs f m) ∧ (mapGraphs f m).LayoutsWF := by
  obtain ⟨_, _, _, ⟨layoutsLocal, layoutsSlot⟩, _, ⟨promoted, virtual⟩,
    ⟨mirKeys, memKeys, mirLocals, memLocals, forward, backward⟩, layoutsWF, _⟩ := lowered
  refine ⟨⟨fun fn locals graph member => ?_, fun fn slots place d row slot => ?_⟩,
    ⟨promoted, fun fn classes place row slot => ?_⟩,
    ⟨mirKeys, (mapGraphs_keys f m).symm ▸ memKeys, mirLocals, fun fn locals graph member => ?_,
      fun fn locals graph member => ?_, fun fn locals graph member => ?_⟩, layoutsWF⟩
  · obtain ⟨original, member, -⟩ := mem_mapGraphs.mp member
    exact layoutsLocal fn locals original member
  · obtain ⟨locals, graph, ty, classes, member, rest⟩ := layoutsSlot fn slots place d row slot
    exact ⟨locals, f graph, ty, classes, mem_mapGraphs.mpr ⟨graph, member, rfl⟩, rest⟩
  · obtain ⟨ty, source, sourceGraph, target, targetGraph, sourceMember, sourceSlot, member, rest⟩ :=
      virtual fn classes place row slot
    exact ⟨ty, source, sourceGraph, target, f targetGraph, sourceMember, sourceSlot,
      mem_mapGraphs.mpr ⟨targetGraph, member, rfl⟩, rest⟩
  · obtain ⟨original, member, -⟩ := mem_mapGraphs.mp member
    exact memLocals fn locals original member
  · obtain ⟨target, targetGraph, member, same⟩ := forward fn locals graph member
    exact ⟨target, f targetGraph, mem_mapGraphs.mpr ⟨targetGraph, member, rfl⟩, same⟩
  · obtain ⟨original, member, -⟩ := mem_mapGraphs.mp member
    exact backward fn locals original member

/-- The mutation: each block returns the literal `42`; its instructions' origins become
control-boundary metadata. -/
private def returnImmediately (graph : MemoryGraph s0Low) : MemoryGraph s0Low :=
  ⟨graph.entry, graph.blocks.map fun block =>
    ⟨block.id, block.params, [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩),
      block.body.map LocatedOp.origin ++ block.boundaryOrigins⟩⟩

private abbrev immediateMemory : M := mapGraphs returnImmediately bindReturnMemory

private abbrev opened : State := {startState with live := [⟨0⟩]}
private abbrev bound : State :=
  {opened with initialized := [⟨0⟩], virtualValues := [(⟨0⟩, val42)]}

/-- The source binds root 0 and reaches its return. -/
private theorem base_binds : Src.step base startState bound.advance := by
  with_unfolding_all
    refine ⟨rfl, ⟨rfl, val42, startState, bound, rfl, ?_, rfl⟩, [], rfl⟩
    exact .cons (started := opened) (stored := bound) ⟨by decide, Or.inl ⟨rfl, rfl⟩⟩
      ⟨⟨rfl, fun _ => rfl⟩, nofun, rfl, rfl, nofun⟩ (.nil _)

/-- The bind is the only source step from the entry. -/
private theorem base_binds_only {q : State} (tick : Src.step base startState q) : q = bound.advance := by
  have step : base.logicalView.InstructionStep startState q true (.bind (⟨⟨⟨0⟩, []⟩, .virtual⟩ : MemoryPlace s0Lang.operands.Ty u8Ty) (.literal ⟨[42]⟩)) := by
    with_unfolding_all exact tick.2.1.2
  obtain ⟨v, afterRead, s, read, writes, rfl⟩ := step
  have e : some (val42, startState) = some (v, afterRead) := by with_unfolding_all exact read
  cases e
  cases writes with
  | cons openedHere written tail =>
    cases tail
    rcases openedHere.2 with ⟨_, rfl⟩ | ⟨materialized, _⟩
    · have eq : some bound = some s := by with_unfolding_all exact written.2.2.1
      cases eq
      rfl
    · have no : some StorageClass.virtual = some StorageClass.materialized := by
        with_unfolding_all exact materialized
      contradiction

private def immediateBlock : MemoryBlock s0Low :=
  ⟨⟨0⟩, [], [], .ret (some ⟨u8Ty, .literal ⟨[42]⟩⟩), [orig, orig]⟩

private theorem immediate_shape :
    immediateMemory = { bindReturnMemory with
      functions := [(base.entry, [(⟨0⟩, u8Ty)], ⟨⟨0⟩, #[immediateBlock]⟩)] } := by
  kernel_rfl

private theorem immediate_origins : immediateMemory.origins = bindReturnMemory.origins := by
  kernel_rfl

private theorem immediate_tables : immediateMemory.TablesWF := by
  rw [immediate_shape]
  have signature : AList.lookup base.signatures base.entry = some ⟨[], some u8Ty⟩ := by kernel_rfl
  have single {α β : Type} (a : α) (b : β) : (List.map Prod.fst [(a, b)]).Nodup :=
    List.nodup_cons.mpr ⟨List.not_mem_nil, List.nodup_nil⟩
  refine ⟨single _ _, single _ _, single _ _, single _ _, ?_, ?_, ?_⟩
  · intro fn classes h
    cases List.mem_singleton.mp h
    exact List.nodup_cons.mpr ⟨List.not_mem_nil, List.nodup_nil⟩
  · intro fn slots h
    cases List.mem_singleton.mp h
    exact List.nodup_nil
  · intro fn locals graph member
    cases List.mem_singleton.mp member
    refine ⟨List.nodup_cons.mpr ⟨List.not_mem_nil, List.nodup_nil⟩,
      ⟨List.nodup_cons.mpr ⟨List.not_mem_nil, List.nodup_nil⟩,
        ⟨immediateBlock, List.mem_singleton_self _, rfl⟩, ?_⟩,
      _, signature, ⟨immediateBlock, List.mem_singleton_self _, rfl, rfl⟩, ?_⟩
    · intro block included
      cases List.mem_singleton.mp included
      exact fun _ => nofun
    · intro block included
      cases List.mem_singleton.mp included
      constructor
      · rfl
      · intro op member
        cases member

private theorem base_starts : Src.initial base startState := by with_unfolding_all rfl

private theorem immediate_returns :
    Dst.result immediateMemory startState (.returned 42 ByteArray.empty) := by
  change Interfaces.Memory.hostedResult immediateMemory startState = some (.returned 42 ByteArray.empty)
  kernel_rfl

private theorem immediate_initial : immediateMemory.entryState = startState := by
  kernel_rfl

private theorem base_returns : Src.result base bound.advance (.returned 42 ByteArray.empty) := by
  with_unfolding_all rfl

private theorem base_trace : Src.trace base bound.advance = [] := by
  with_unfolding_all rfl

private theorem immediate_start_trace : Dst.trace immediateMemory startState = [] := by
  with_unfolding_all rfl

private theorem immediate_trace : Src.trace base bound.advance = Dst.trace immediateMemory startState :=
  base_trace.trans immediate_start_trace.symm

private theorem immediate_behavior :
    BehaviorRefinement Src Dst Src.result (Memory.MatchingResult (language := s0Lang))
      base immediateMemory := by
  apply StageInterfaceControls.matchingRefinement (language := s0Lang)
  refine StageInterfaceControls.refinesToTerminal Src Dst bound.advance startState
    (.returned 42 ByteArray.empty) ⟨startState, base_starts, .cons base_binds (.nil _)⟩
    base_returns immediate_returns
    (fun x h => by with_unfolding_all exact h.trans immediate_initial) ?_
    immediate_trace
  intro o observed
  exact (Option.some.inj (immediate_returns.symm.trans observed)).symm

/-- The checkpoint refinement refuses the mutant: after the source's bind, root 0 is live in
the source and never begun in the carrier. -/
private theorem immediate_no_checkpoints :
    ¬ immediateMemory.CheckpointRefinement (language := s0Lang) base := by
  intro checkpoints
  obtain ⟨_, _, safe, _⟩ := Concrete.Memory.BindReturn.refines_42
  obtain ⟨sim, represents⟩ := checkpoints safe
  have targetInitial : Dst.initial immediateMemory startState := by
    with_unfolding_all exact immediate_initial
  have targetReach : Dst.finite immediateMemory startState := ⟨_, targetInitial, .nil _⟩
  obtain ⟨p, pInitial, related⟩ := sim.targetInitial startState targetInitial
  have initial : p = startState := by with_unfolding_all exact pInitial
  rw [initial] at related
  obtain ⟨finish, path, result, _⟩ := sim.targetFinish startState startState _
    ⟨_, base_starts, .nil _⟩ targetReach related immediate_returns
  cases path with
  | nil =>
    have absent : none = some (ConcreteSpec.Transition.Observation.returned 42 ByteArray.empty) := by
      with_unfolding_all exact result
    cases absent
  | @cons _ next _ tick _ =>
    have stepped := base_binds_only tick.1
    have physical := (represents next startState ⟨_, base_starts, .cons tick.1 (.nil _)⟩
      targetReach tick.2).1.1
    rw [stepped] at physical
    exact List.not_mem_nil (physical.2.2.1 ⟨0⟩ (List.mem_cons_self ..))

/-- Positive control for the relaxed `LowersMemory`: the registered output meets it, and so
does its mutant `immediateMemory`, which returns `42` without beginning root 0. The checkpoint
refinement, the internal technique of the MIR→Memory proof, refuses the mutant. -/
theorem immediate_return_lowersMemory :
    lowerMemory base = .ok bindReturnMemory ∧
    LowersMemory (language := s0Lang) base bindReturnMemory ∧
    LowersMemory (language := s0Lang) base immediateMemory ∧
    ¬ immediateMemory.CheckpointRefinement (language := s0Lang) base := by
  have producer := bindReturn_lowersMemory
  obtain ⟨project, entry, origins, _, header, _, _, _, _, logicalTables, _⟩ := id producer
  obtain ⟨layouts, promotion, retains, layoutsWF⟩ := mapGraphs_tables returnImmediately producer
  exact ⟨bindReturn_lowered, producer, ⟨project, entry, immediate_origins ▸ origins, layouts, header,
    promotion, retains, layoutsWF, immediate_tables, logicalTables, immediate_behavior⟩,
    immediate_no_checkpoints⟩

end StageInterfaceControls.D5Memory
