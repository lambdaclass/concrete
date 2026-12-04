import Concrete.Memory.SSARenamingSim.Edge
import Concrete.Memory.SSARenamingSim.Transfer
import Concrete.Memory.SSARenamingSim.Operation
import Concrete.Memory.SSARenamingSim.Lifetime
import Concrete.Memory.SSARenamingSim.Destructure
import ConcreteChecks.SSARenaming.Destructure
import ConcreteChecks.SSARenaming.Residual
import ConcreteChecks.SSARenaming.Edge

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)
open Concrete.Memory.ReferenceSSA Concrete.Memory.SSARenaming
open StageInterfaceControls.EntryReentry (profile low L base origin u8 helper)

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

private inductive Fixture : Mem → Output → Prop where
  | destructure : Fixture destructureInput destructureOutput
  | residual : Fixture residualInput residualOutput
  | reconciledEdge : Fixture edgeInput edgeOutput

private theorem fixtureRenaming_refines {m : Mem} {s : Output} (fixture : Fixture m s) :
    Refinement m s := by
  cases fixture
  · exact destructureRefines
  · exact residualRefines
  · exact edgeRefines

private theorem fixtureSuccess {m : Mem} {s : Output}
    (fixture : Fixture m s) (built : edge.run m = .ok s) :
    edge.success m s :=
  let facts := buildSSA_static built
  ⟨facts.buildsSSAWith (fixtureRenaming_refines fixture), facts.mutable⟩

theorem destructureSuccess : edge.inputInvariant destructureInput ∧
    edge.run destructureInput = .ok destructureOutput ∧ edge.outputInvariant destructureOutput ∧
    edge.success destructureInput destructureOutput :=
  ⟨destructureAdmitted, destructureBuilt.1, destructureBuilt.2,
    fixtureSuccess .destructure destructureBuilt.1⟩

/-- The registered zero-sized materialized lifetime start uses the
instruction and target location recovered by the checker. -/
theorem destructureMaterializedBegin :
    let view := destructureOutput.regView (language := sliceLanguage slice0)
    let base := SSA.baseOf (language := sliceLanguage slice0) destructureOutput mainFn
    ∃ before targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      InstructionPoint destructureInput view.metaView base before p q →
      destructureInput.InstructionStep p next false (.beginLifetime ⟨0⟩) false →
      ∃ qNext, view.StepOutcome q qNext false ∧
        InstructionPoint destructureInput view.metaView base before next qNext := by
  let graph := (destructureInput.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  have evidence := buildSSA_instruction destructureBuilt.1 (fn := mainFn)
    (graph := graph) (block := block) (idx := 0) (inst := ⟨origin, .beginLifetime ⟨0⟩⟩)
    rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored =>
    obtain ⟨before, targetBlock, start, simulate⟩ := stored.beginStep evidence.1
    refine ⟨before, targetBlock, start, ?_⟩
    intro p q next frame block pc point step
    obtain ⟨targetNext, motion, _, related⟩ := (simulate p q frame block pc point).1 next step
    rcases motion with ⟨virtual, _⟩ | ⟨_, tick⟩
    · cases (show destructureInput.classAt (language := sliceLanguage slice0) mainFn ⟨0⟩ = some .materialized from rfl).symm.trans virtual
    · exact ⟨targetNext, tick, related⟩
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

/-- Exercise the forward empty-destructure simulation at the fetched
instruction of the registered compiler output. -/
theorem destructureMaterializedEmpty :
    let view := destructureOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) destructureOutput mainFn
    ∃ before after targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      StackedInstructionPoint destructureInput destructureOutput before p q →
      destructureInput.InstructionStep p next false (.destructure emptyPlace []) false →
      ∃ qNext, view.StepOutcome q qNext false ∧
        InstructionPoint destructureInput view.metaView registerBase after next qNext := by
  let graph := (destructureInput.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  have evidence := buildSSA_instruction destructureBuilt.1 (fn := mainFn)
    (graph := graph) (block := block) (idx := 2) (inst := ⟨origin, .destructure emptyPlace []⟩)
    rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored => exact stored.destructure
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

/-- The registered aggregate construction uses the checked operation
and the actual store update from the forward simulation. -/
theorem destructureConstructEmpty :
    let view := destructureOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) destructureOutput mainFn
    let inst : MemoryInst low := .op (opcode := .named ⟨"constructEmpty"⟩)
      (types := []) emptyPlace () .nil [] []
    ∃ before after targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      StackedInstructionPoint destructureInput destructureOutput before p q →
      destructureInput.InstructionStep p next false inst false →
      ∃ final qNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
        view.StepOutcome final qNext false ∧
        InstructionPoint destructureInput view.metaView registerBase after next qNext := by
  let graph := (destructureInput.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  let inst : MemoryInst low := .op (opcode := .named ⟨"constructEmpty"⟩)
    (types := []) emptyPlace () .nil [] []
  have evidence := buildSSA_instruction destructureBuilt.1 (fn := mainFn)
    (graph := graph) (block := block) (idx := 1) (inst := ⟨origin, inst⟩) rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored =>
    exact stored.operation evidence.1 (buildSSA_wf destructureBuilt.1)
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

private abbrev virtualEmpty : MemoryPlace EarlyTy emptyTy := ⟨⟨⟨0⟩, []⟩, .virtual⟩
private abbrev virtualUnit : MemoryPlace EarlyTy (.scalar .unit) := ⟨⟨⟨1⟩, []⟩, .virtual⟩

private abbrev consumeEmptyOperation : MemoryInst low :=
  .op (opcode := .named ⟨"destructureEmpty"⟩) virtualUnit ()
    (.cons (.move virtualEmpty) .nil) [] []

private def consumeEmptyInput : Mem :=
  let body : List (LocatedOp (MemoryInst low)) :=
    [⟨origin, .beginLifetime ⟨0⟩⟩,
     ⟨origin, .op (opcode := .named ⟨"constructEmpty"⟩) virtualEmpty () .nil [] []⟩,
     ⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, consumeEmptyOperation⟩,
     ⟨origin, .endLifetime ⟨1⟩⟩, ⟨origin, .endLifetime ⟨0⟩⟩]
  { destructureInput with
    functions := [(mainFn, [(⟨0⟩, emptyTy), (⟨1⟩, .scalar .unit)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], body, ret42, []⟩]⟩)]
    layouts := [(mainFn, [])]
    storage := [(mainFn, [(⟨0⟩, .virtual), (⟨1⟩, .virtual)])] }

private def consumeEmptyOutput : Output := (edge.run consumeEmptyInput).toOption.getD destructureOutput

private theorem consumeEmptyBuilt : edge.run consumeEmptyInput = .ok consumeEmptyOutput := by
  with_unfolding_all rfl

/-- The registered producer consumes a non-Copy register and defines a
virtual result using the ordinary operation rule. -/
theorem registeredLinearOperation :
    let view := consumeEmptyOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) consumeEmptyOutput mainFn
    ∃ before after targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      StackedInstructionPoint consumeEmptyInput consumeEmptyOutput before p q →
      consumeEmptyInput.InstructionStep p next false consumeEmptyOperation false →
      ∃ final qNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
        view.StepOutcome final qNext false ∧
        InstructionPoint consumeEmptyInput view.metaView registerBase after next qNext := by
  let graph := (consumeEmptyInput.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  have evidence := buildSSA_instruction consumeEmptyBuilt (fn := mainFn)
    (graph := graph) (block := block) (idx := 3) (inst := ⟨origin, consumeEmptyOperation⟩) rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored => exact stored.operation evidence.1 (buildSSA_wf consumeEmptyBuilt)
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

theorem destructureMaterializedEnd :
    let view := destructureOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) destructureOutput mainFn
    ∃ before targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      InstructionPoint destructureInput view.metaView registerBase before p q →
      destructureInput.InstructionStep p next false (.endLifetime ⟨0⟩) false →
      ∃ qNext, view.StepOutcome q qNext false ∧
        InstructionPoint destructureInput view.metaView registerBase
          (updateRho before ⟨0⟩ none) next qNext := by
  let graph := (destructureInput.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  have evidence := buildSSA_instruction destructureBuilt.1 (fn := mainFn)
    (graph := graph) (block := block) (idx := 3) (inst := ⟨origin, .endLifetime ⟨0⟩⟩)
    rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored =>
    obtain ⟨before, targetBlock, start, simulate⟩ := stored.endStep evidence.1
    refine ⟨before, targetBlock, start, ?_⟩
    intro p q next frame block pc point step
    obtain ⟨targetNext, motion, _, related⟩ := simulate p q next frame block pc point step
    rcases motion with ⟨virtual, _⟩ | ⟨_, tick⟩
    · cases (show destructureInput.classAt (language := sliceLanguage slice0) mainFn ⟨0⟩ = some .materialized from rfl).symm.trans virtual
    · exact ⟨targetNext, tick, related⟩
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

private def copyLoadInput : Mem :=
  let body : List (LocatedOp (MemoryInst low)) :=
    [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, .bind (bytePlace 0) (literalByte 7)⟩,
      ⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, .assign (bytePlace 1) (.copy (bytePlace 0))⟩,
      ⟨origin, .endLifetime ⟨1⟩⟩, ⟨origin, .endLifetime ⟨0⟩⟩]
  {edgeInput with functions := [(mainFn, [(⟨0⟩, u8), (⟨1⟩, u8)],
    ⟨⟨0⟩, #[⟨⟨0⟩, [], body, ret42, []⟩]⟩)]}

private def copyLoadOutput : Output := (buildSSA copyLoadInput).toOption.getD edgeOutput

private theorem copyLoadBuilt : buildSSA copyLoadInput = .ok copyLoadOutput := by
  with_unfolding_all rfl

/-- Validate the two-step physical assignment against the actual checked
load and assignment emitted by the reference producer. -/
theorem registeredPhysicalCopyAssignment :
    let view := copyLoadOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) copyLoadOutput mainFn
    ∃ before after targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      StackedInstructionPoint copyLoadInput copyLoadOutput before p q →
      copyLoadInput.InstructionStep p next false (.assign (bytePlace 1) (.copy (bytePlace 0))) false →
      ∃ qNext, Steps (fun a b => view.StepOutcome a b false) q qNext ∧
        InstructionPoint copyLoadInput view.metaView registerBase after next qNext := by
  let graph := (copyLoadInput.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  have evidence := buildSSA_instruction copyLoadBuilt (fn := mainFn)
    (graph := graph) (block := block) (idx := 3) (inst := ⟨origin, .assign (bytePlace 1) (.copy (bytePlace 0))⟩)
    rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored =>
    exact StoredInstRenaming.transfer (bind := false) stored (buildSSA_wf copyLoadBuilt) evidence.1.2
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

theorem residualVirtualBegin :
    let view := residualOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) residualOutput mainFn
    ∃ before targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      InstructionPoint residualInput view.metaView registerBase before p q →
      residualInput.InstructionStep p next false (.beginLifetime ⟨0⟩) false →
      (next.instruction = p.instruction + 1 ∧
        InstructionPoint residualInput view.metaView registerBase before next q) ∧
        ¬ residualInput.BeginExhausted p ⟨0⟩ := by
  let graph := (residualInput.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  have evidence := buildSSA_instruction residualBuilt.1 (fn := mainFn)
    (graph := graph) (block := block) (idx := 0) (inst := ⟨origin, .beginLifetime ⟨0⟩⟩)
    rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored =>
    obtain ⟨before, targetBlock, start, simulate⟩ := stored.beginStep evidence.1
    refine ⟨before, targetBlock, start, ?_⟩
    intro p q next frame block pc point step
    obtain ⟨targetNext, motion, advanced, related⟩ := (simulate p q frame block pc point).1 next step
    rcases motion with ⟨_, rfl⟩ | ⟨physical, _⟩
    · obtain ⟨opened, begins, _⟩ := step
      exact ⟨⟨advanced, related⟩, fun exhausted => exhausted.unavailable ⟨opened, begins⟩⟩
    · cases (show residualInput.classAt (language := sliceLanguage slice0) mainFn ⟨0⟩ = some .virtual from rfl).symm.trans physical
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

private def copyOperation : MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (bytePlace 1) ()
    (.cons (.copy (bytePlace 0)) (.cons (literalByte 3) .nil)) [] []

private def copyOperationInput : Mem :=
  let body : List (LocatedOp (MemoryInst low)) :=
    [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, .bind (bytePlace 0) (literalByte 7)⟩,
      ⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, copyOperation⟩,
      ⟨origin, .endLifetime ⟨1⟩⟩, ⟨origin, .endLifetime ⟨0⟩⟩]
  {edgeInput with functions := [(mainFn, [(⟨0⟩, u8), (⟨1⟩, u8)],
    ⟨⟨0⟩, #[⟨⟨0⟩, [], body, ret42, []⟩]⟩)]}

private def copyOperationOutput : Output := (buildSSA copyOperationInput).toOption.getD edgeOutput

private theorem copyOperationBuilt : buildSSA copyOperationInput = .ok copyOperationOutput := by
  with_unfolding_all rfl

theorem registeredCopyOperation :
    let view := copyOperationOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) copyOperationOutput mainFn
    ∃ before after targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      StackedInstructionPoint copyOperationInput copyOperationOutput before p q →
      copyOperationInput.InstructionStep p next false copyOperation false →
      ∃ final qNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
        view.StepOutcome final qNext false ∧
        InstructionPoint copyOperationInput view.metaView registerBase after next qNext := by
  let graph := (copyOperationInput.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  have evidence := buildSSA_instruction copyOperationBuilt (fn := mainFn)
    (graph := graph) (block := block) (idx := 3) (inst := ⟨origin, copyOperation⟩) rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored =>
    exact stored.operation evidence.1 (buildSSA_wf copyOperationBuilt)
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    obtain ⟨_, member, _⟩ := impossible.hasResidualAdd
    cases member

theorem residualInitialPoint :
    InstructionPoint residualInput
      (residualOutput.regView (language := sliceLanguage slice0)).metaView
      (SSA.baseOf (language := sliceLanguage slice0) residualOutput residualInput.entry)
      (Concrete.Memory.SSARenamingCheck.CheckEnv.empty :
        Concrete.Memory.SSARenamingCheck.CheckEnv slice0).rho
      residualInput.entryState (residualOutput.regView (language := sliceLanguage slice0)).entryState := by
  obtain ⟨checked⟩ := buildSSA_renaming residualBuilt.1
  exact (initialInstructionPoint checked.static (checked.entry residualInput.entry (by decide))).1

theorem residualEntryPrologue
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice0)) residualInput) :
    let view := residualOutput.regView (language := sliceLanguage slice0)
    ∃ witness : RenamingWitness EarlyTy low.literal, ∃ q,
      view.Step view.entryState q ∧
      witness.blockMap (residualInput.entryState (language := sliceLanguage slice0)).block =
        some q.block ∧ q.instruction = 0 ∧
      InstructionPoint residualInput view.metaView
        (SSA.baseOf (language := sliceLanguage slice0) residualOutput residualInput.entry)
        (witness.entryRho (residualInput.entryState (language := sliceLanguage slice0)).block)
        residualInput.entryState q := by
  obtain ⟨checked⟩ := buildSSA_renaming residualBuilt.1
  exact ⟨checked.program.witnessOf residualInput.entry,
    entryPrologueStep checked.static (checked.entry residualInput.entry (by decide)) safe⟩

theorem residualVirtualBind :
    let memory := residualInputWith 255 2 true
    let ssa := residualOutputWith 255 2 true
    let view := ssa.regView (language := sliceLanguage slice0)
    let base := SSA.baseOf (language := sliceLanguage slice0) ssa mainFn
    ∃ before after targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      StackedInstructionPoint memory ssa before p q →
      memory.InstructionStep p next false (.bind (virtualByte 0) (literalByte 7)) false →
      ∃ targetNext, Steps (fun a b => view.StepOutcome a b false) q targetNext ∧
        InstructionPoint memory view.metaView base after next targetNext := by
  let memory := residualInputWith 255 2 true
  let ssa := residualOutputWith 255 2 true
  let graph := (memory.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  have evidence := buildSSA_instruction initializedResidualBuilt (fn := mainFn) (graph := graph)
    (block := block) (idx := 1) (inst := ⟨origin, .bind (virtualByte 0) (literalByte 7)⟩)
    rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored =>
    exact StoredInstRenaming.transfer (bind := true) stored (buildSSA_wf initializedResidualBuilt) evidence.1.2
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

theorem residualSuccess : edge.inputInvariant residualInput ∧
    edge.run residualInput = .ok residualOutput ∧ edge.outputInvariant residualOutput ∧
    edge.success residualInput residualOutput :=
  ⟨residualAdmitted, residualBuilt.1, residualBuilt.2,
    fixtureSuccess .residual residualBuilt.1⟩

theorem edgeSuccess : edge.inputInvariant edgeInput ∧
    edge.run edgeInput = .ok edgeOutput ∧ edge.outputInvariant edgeOutput ∧ edge.success edgeInput edgeOutput :=
  ⟨edgeAdmitted, edgeBuilt.1, edgeBuilt.2,
    fixtureSuccess .reconciledEdge edgeBuilt.1⟩


private theorem edgeSegmentKeepsHead {source : Mem} {target : Output} {fn block idx before}
    {head ending prelude body origins after endingPrelude suffix root}
    (segment : Concrete.Memory.SSARenamingCheck.SegmentRenames source target fn block idx before
      [⟨origin, .beginLifetime root⟩] head prelude body origins after ending endingPrelude suffix) :
    ending = head := by
  cases segment with
  | ordinary _ _ tail => cases tail; rfl
  | residual rename _ _ _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

/-- Exercise the checked glue route with both literal arguments, including
the physical batch and its possible resource refusal. -/
theorem registeredLiteralPhysicalEdge :
    let view := edgeOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) edgeOutput mainFn
    let sourceEdge : CFGEdge (Sigma (MemoryRead EarlyTy low.literal)) :=
      ⟨⟨1⟩, [⟨u8, literalByte 7⟩, ⟨u8, literalByte 9⟩]⟩
    ∃ (before after : Register.Env slice0), ∀ p q next mode,
      q.frame = mainFn → q.block = ⟨0⟩ → q.instruction = 1 →
      InstructionPoint edgeInput view.metaView registerBase before p q →
      edgeInput.Transfer sourceEdge p next mode →
      ∃ glueArrival glueExit, view.StepOutcome q glueArrival false ∧ view.StepOutcome glueArrival glueExit mode ∧
        (mode = false → ∃ targetNext, view.StepOutcome glueExit targetNext false ∧
          InstructionPoint edgeInput view.metaView registerBase after next targetNext) := by
  obtain ⟨checked⟩ := buildSSA_renaming edgeBuilt.1
  let sourceGraph := (edgeInput.functions[0]'(by decide)).2.2
  let sourceHead := sourceGraph.blocks[0]'(by decide)
  let retained := ((edgeOutput.functions[0]'(by decide)).2.2).blocks[1]'(by decide)
  obtain ⟨locals, graph, head, before, ending, _, _, _, ⟨lookup, headFound⟩, _, segment, term, _⟩ :=
    checked.program.renamingOf mainFn sourceGraph rfl sourceHead (.head _)
  have retainedEq : head = retained := by
    have known : AList.lookup edgeOutput.functions mainFn =
        some ((edgeOutput.functions[0]'(by decide)).2) := rfl
    have parts := Prod.mk.inj (Option.some.inj (lookup.symm.trans known))
    rw [parts.2, checked.witnessEq] at headFound
    exact Option.some.inj (headFound.symm.trans (by with_unfolding_all rfl))
  have sameEnd : ending = head := edgeSegmentKeepsHead segment
  subst ending
  rw [retainedEq] at term
  let sourceEdge : CFGEdge (Sigma (MemoryRead EarlyTy low.literal)) :=
    ⟨⟨1⟩, [⟨u8, literalByte 7⟩, ⟨u8, literalByte 9⟩]⟩
  let targetEdge : CFGEdge (Register.TypedRead slice0) := ⟨⟨2⟩, []⟩
  change Concrete.Memory.SSARenamingCheck.TermRenames edgeInput mainFn sourceHead.id graph
    (checked.program.witnessOf mainFn) before _ (.jump sourceEdge) (.jump targetEdge) at term
  refine ⟨before, (checked.program.witnessOf mainFn).entryRho ⟨1⟩, ?_⟩
  intro p q next mode frame atBlock pc point ran
  have found : graph.blocks.find? (·.id == q.block) = some retained := by
    have known : AList.lookup edgeOutput.functions mainFn =
        some ((edgeOutput.functions[0]'(by decide)).2) := rfl
    have parts := Prod.mk.inj (Option.some.inj (lookup.symm.trans known))
    rw [parts.2, atBlock]
    rfl
  refine EdgeRenames.literalPhysicalJump term.2 lookup rfl ?_ found rfl frame pc point ?_ (by decide) ran
  · intro operand member
    rcases List.mem_cons.mp member with rfl | tail
    · exact ⟨_, rfl⟩
    · rcases List.mem_singleton.mp tail with rfl
      exact ⟨_, rfl⟩
  · intro header actual
    have sourceFrame := point.frame.trans frame
    have known : edgeInput.blockAt {p with block := sourceEdge.target} =
        some (sourceGraph.blocks[1]'(by decide)) := by
      change (edgeInput.graphAt p.frame).bind _ = _
      rw [sourceFrame]
      rfl
    cases Option.some.inj (actual.symm.trans known)
    intro parameter member
    rcases List.mem_cons.mp member with rfl | tail
    · rfl
    · rcases List.mem_singleton.mp tail with rfl
      rfl

private def dormantLinearRoot : MemoryPlace EarlyTy emptyTy := ⟨⟨⟨0⟩, []⟩, .virtual⟩

private def dormantLinearInput : Mem :=
  let body : List (LocatedOp (MemoryInst low)) :=
    [⟨origin, .beginLifetime ⟨0⟩⟩,
     ⟨origin, .op (opcode := .named ⟨"constructEmpty"⟩) dormantLinearRoot () .nil [] []⟩]
  let entry : MemoryBlock low := ⟨⟨0⟩, [], body, .jump ⟨⟨1⟩, []⟩, []⟩
  let loop : MemoryBlock low := ⟨⟨1⟩, [], [], .jump ⟨⟨1⟩, []⟩, []⟩
  { destructureInput with
    functions := [(mainFn, [(⟨0⟩, emptyTy)], ⟨⟨0⟩, #[entry, loop]⟩)]
    layouts := [(mainFn, [])]
    storage := [(mainFn, [(⟨0⟩, .virtual)])] }

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000
private def dormantLinearOutput : Output := (buildSSA dormantLinearInput).toOption.getD destructureOutput

private abbrev dormantLinearView := dormantLinearOutput.regView (language := sliceLanguage slice0)

private theorem dormantLinearBuilt : buildSSA dormantLinearInput = .ok dormantLinearOutput := by with_unfolding_all rfl

private theorem dormantLinearRegisterType : dormantLinearView.metaView.rootType (language := sliceLanguage slice0) mainFn
    (BIR.register (language := sliceLanguage slice0) (SSA.baseOf dormantLinearOutput mainFn)
      (⟨0⟩ : SSAValue EarlyTy emptyTy)).logical.root = some emptyTy := by
  with_unfolding_all rfl

private theorem dormantLinearJumps {q : MemoryRegisters (sliceLanguage slice0) profile} :
    q.frame = mainFn → q.block = ⟨0⟩ → q.instruction = 1 →
    ∃ next, Concrete.Contracts.Steps (fun a b => dormantLinearView.StepOutcome a b false) q next ∧
      next.frame = q.frame ∧ next.block = ⟨1⟩ ∧ next.initialized = q.initialized := by
  intro frame block pc
  let glue : MemoryRegisters (sliceLanguage slice0) profile := {q with block := ⟨2⟩, instruction := 0}
  let head : MemoryRegisters (sliceLanguage slice0) profile := {q with block := ⟨1⟩, instruction := 0}
  have glueFound : dormantLinearView.metaView.blockAt glue = some ⟨⟨2⟩, [], [], .jump ⟨⟨1⟩, []⟩, []⟩ := by
    simp only [glue, Memory.blockAt, frame]
    with_unfolding_all rfl
  have headFound : dormantLinearView.metaView.blockAt head = some ⟨⟨1⟩, [], [], .jump ⟨⟨3⟩, []⟩, []⟩ := by
    simp only [head, Memory.blockAt, frame]
    with_unfolding_all rfl
  have startFound : dormantLinearView.metaView.blockAt q = some ⟨⟨0⟩, [], [], .jump ⟨⟨2⟩, []⟩, [origin]⟩ := by
    simp only [Memory.blockAt, frame, block]
    with_unfolding_all rfl
  have startSize : ∃ body, dormantLinearView.bodyAt q.frame q.block = some body ∧ body.length = 1 := by
    rw [frame, block]
    with_unfolding_all exact ⟨_, rfl, rfl⟩
  obtain ⟨body, bodyFound, size⟩ := startSize
  have tick₁ : dormantLinearView.StepOutcome q glue false := by
    refine ⟨body, _, bodyFound, startFound, ?_⟩
    have atEnd : q.instruction = body.length := pc.trans size.symm
    rw [List.getElem?_eq_none_iff.mpr (by omega)]
    exact ⟨atEnd, Concrete.Memory.SSARenaming.emptyJump glueFound rfl⟩
  have tick₂ : dormantLinearView.StepOutcome glue head false := by
    refine ⟨[], _, ?_, glueFound, ⟨rfl, Concrete.Memory.SSARenaming.emptyJump headFound rfl⟩⟩
    simp only [glue, frame]
    with_unfolding_all rfl
  exact ⟨head, .cons tick₁ (.cons tick₂ (.nil _)), rfl, rfl, rfl⟩

/-- The register in the dormant-name probe is initialized by the producer's
located operation on an actual path from the target entry. -/
private theorem dormantLinearInitialized :
    ∃ q : MemoryRegisters (sliceLanguage slice0) profile,
      Concrete.Contracts.Steps (fun a b => dormantLinearView.StepOutcome a b false) dormantLinearView.entryState q ∧
      q.frame = mainFn ∧ q.block = ⟨0⟩ ∧ q.instruction = 1 ∧
      q.initialized.contains
        (BIR.register (language := sliceLanguage slice0) (SSA.baseOf dormantLinearOutput mainFn)
          (⟨0⟩ : SSAValue EarlyTy emptyTy)).logical.root = true := by
  let ready := atPoint dormantLinearView.entryState ⟨0⟩ 0
  let place := BIR.register (language := sliceLanguage slice0) (SSA.baseOf dormantLinearOutput mainFn)
    (⟨0⟩ : SSAValue EarlyTy emptyTy)
  let construct : MemoryViewOp low :=
    .located origin (.op (opcode := .named ⟨"constructEmpty"⟩) (types := []) place () .nil [] [])
  have atHead : dormantLinearView.metaView.blockAt ready = some ⟨⟨0⟩, [], [], .jump ⟨⟨2⟩, []⟩, [origin]⟩ := by
    with_unfolding_all rfl
  have entryTick : dormantLinearView.StepOutcome dormantLinearView.entryState ready false := by
    refine ⟨[], ⟨⟨4⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩, ?_, ?_, ?_⟩
    · with_unfolding_all rfl
    · with_unfolding_all rfl
    · exact ⟨by with_unfolding_all rfl, Concrete.Memory.SSARenaming.emptyJump atHead rfl⟩
  obtain ⟨saved, write⟩ := registerParam_of_available (target := dormantLinearView.metaView)
    (q := ready) (root := place.logical.root) (value := .other emptyId)
    (show dormantLinearView.metaView.rootType ready.frame place.logical.root = some emptyTy from by with_unfolding_all rfl)
    (by with_unfolding_all rfl) (by with_unfolding_all rfl)
    ⟨rfl, rfl, nofun⟩ ⟨nofun, nofun⟩ (by intro impossible; cases impossible)
  have tick : dormantLinearView.StepOutcome ready saved.advance false := by
    refine ⟨[construct], _, ?_, atHead, ?_⟩
    · with_unfolding_all rfl
    · change dormantLinearView.opStep ready saved.advance construct false
      refine ⟨[], ready, [], .other emptyId, [], Memory.operationStore ready false, saved,
        rfl, rfl, rfl, ⟨rfl, by with_unfolding_all rfl, rfl, rfl⟩, rfl, ?_, ?_⟩
      · with_unfolding_all exact write
      · cases saved
        simp [MemoryRegisters.advance]
  have readyFrame : ready.frame = mainFn := by with_unfolding_all rfl
  have readyInit : ready.initialized = [] := rfl
  have frames : saved.frame = mainFn ∧ saved.block = ⟨0⟩ ∧ saved.instruction = 0 ∧
      saved.initialized.contains place.logical.root = true := by
    cases write with
    | cons begin wrote tail =>
      cases tail
      have opened := writesPoint wrote
      rw [write_initialized wrote]
      obtain ⟨atBlock, atPC, atFrame, _⟩ := opened
      split at begin
      · cases begin
        exact ⟨atFrame.trans readyFrame, atBlock, atPC, by simp [readyInit]⟩
      · rcases begin.2 with ⟨_, rfl⟩ | ⟨physical, _⟩
        · exact ⟨atFrame.trans readyFrame, atBlock, atPC, by simp [readyInit]⟩
        · have virtual : dormantLinearView.metaView.classAt ready.frame place.logical.root = some .virtual := by with_unfolding_all rfl
          cases virtual.symm.trans physical
  exact ⟨saved.advance, .cons entryTick (.cons tick (.nil _)), frames.1, frames.2.1,
    congrArg (· + 1) frames.2.2.1, frames.2.2.2⟩


/-- The checked loop drops its unused source name, and the empty transfers
keep the non-Copy target register initialized across the edge. -/
theorem registeredDormantLinearCoverage :
    edge.inputInvariant dormantLinearInput ∧
    ∃ checked : Concrete.Memory.SSARenamingCheck.CheckedRenaming dormantLinearInput dormantLinearOutput
        (Concrete.Memory.SSARenamingCheck.producerWitness dormantLinearInput),
      ∃ targetNext : MemoryRegisters (sliceLanguage slice0) profile,
        targetNext.block = ⟨1⟩ ∧
        Concrete.Contracts.Steps (fun a b => dormantLinearView.StepOutcome a b false) dormantLinearView.entryState targetNext ∧
        ¬ LinearRegisterCoverage (language := sliceLanguage slice0) dormantLinearView.metaView
          (SSA.baseOf dormantLinearOutput mainFn) ((checked.program.witnessOf mainFn).entryRho ⟨1⟩) targetNext := by
  obtain ⟨checked⟩ := buildSSA_renaming dormantLinearBuilt
  obtain ⟨q, prefixSteps, frame, block, pc, initialized⟩ := dormantLinearInitialized
  obtain ⟨targetNext, route, nextFrame, atLoop, same⟩ := dormantLinearJumps frame block pc
  refine ⟨?_, checked, targetNext, atLoop, prefixSteps.append route, ?_⟩
  · letI := (sliceLanguage slice0).typeDecidableEq
    exact (Concrete.Memory.checkHandoff_iff (language := sliceLanguage slice0) _).mp (by decide +kernel)
  · intro covered
    have declared : dormantLinearView.metaView.rootType targetNext.frame
        (BIR.register (language := sliceLanguage slice0) (SSA.baseOf dormantLinearOutput mainFn)
          (⟨0⟩ : SSAValue EarlyTy emptyTy)).logical.root = some emptyTy :=
      (nextFrame.trans frame).symm ▸ dormantLinearRegisterType
    obtain ⟨_, bound⟩ := covered emptyTy ⟨0⟩ declared rfl (same.symm ▸ initialized)
    rw [checked.witnessEq] at bound
    with_unfolding_all cases bound

private def revisitFrom : MemoryPlace EarlyTy emptyTy := ⟨⟨⟨0⟩, []⟩, .virtual⟩
private def revisitOwner : MemoryPlace EarlyTy emptyTy := ⟨⟨⟨1⟩, []⟩, .virtual⟩
private def revisitConstruct : MemoryInst low :=
  .op (opcode := .named ⟨"constructEmpty"⟩) (types := []) revisitFrom () .nil [] []
private def dormantRevisitInput : Mem :=
  let counter := virtualByte 2
  let entry : MemoryBlock low :=
    ⟨⟨0⟩, [], [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, .beginLifetime ⟨1⟩⟩,
      ⟨origin, .beginLifetime ⟨2⟩⟩, ⟨origin, .bind counter (literalByte 254)⟩],
      .jump ⟨⟨1⟩, []⟩, []⟩
  let loop : MemoryBlock low :=
    ⟨⟨1⟩, [], [⟨origin, revisitConstruct⟩, ⟨origin, .call helper none [⟨u8, .copy counter⟩] []⟩,
      ⟨origin, .assign revisitOwner (.move revisitFrom)⟩,
      ⟨origin, .assign counter (literalByte 255)⟩], .jump ⟨⟨1⟩, []⟩, []⟩
  let arg := virtualByte 0
  let called : MemoryBlock low := ⟨⟨0⟩, [⟨u8, arg⟩],
    [⟨origin, checkedAdd arg (.copy arg) (literalByte 1)⟩], .ret none, []⟩
  { destructureInput with
    signatures := [(mainFn, ⟨[], some u8⟩), (helper, ⟨[u8], none⟩)]
    functions := [(mainFn, [(⟨0⟩, emptyTy), (⟨1⟩, emptyTy), (⟨2⟩, u8)], ⟨⟨0⟩, #[entry, loop]⟩),
      (helper, [(⟨0⟩, u8)], ⟨⟨0⟩, #[called]⟩)]
    layouts := [(mainFn, []), (helper, [])]
    storage := [(mainFn, [(⟨0⟩, .virtual), (⟨1⟩, .virtual), (⟨2⟩, .virtual)]), (helper, [(⟨0⟩, .virtual)])]
    mutableLocals := [(mainFn, [⟨2⟩]), (helper, [⟨0⟩])] }

private def dormantRevisitOutput : Output := (buildSSA dormantRevisitInput).toOption.getD destructureOutput

private theorem dormantRevisitAdmitted : edge.inputInvariant dormantRevisitInput := by
  letI := L.typeDecidableEq
  exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)

private theorem dormantRevisitBuilt : buildSSA dormantRevisitInput = .ok dormantRevisitOutput := by with_unfolding_all rfl

private def revisitRegister : SSAValue EarlyTy emptyTy := ⟨2⟩

/-- The first pass moves the value to a different source root without
a target move. The backedge carries only the Copy counter, leaving the
original register initialized at its next definition. The helper's
checked add can trap on the second pass before the source assigns to
the dormant owner again. -/
theorem dormantRevisitShape :
    edge.inputInvariant dormantRevisitInput ∧
    ∃ checked : Concrete.Memory.SSARenamingCheck.CheckedRenaming dormantRevisitInput dormantRevisitOutput
        (Concrete.Memory.SSARenamingCheck.producerWitness dormantRevisitInput),
      ∃ locals graph loop glue,
        AList.lookup dormantRevisitOutput.functions mainFn = some (locals, graph) ∧
        graph.blocks.find? (·.id == ⟨1⟩) = some loop ∧
        loop.params = [⟨u8, ⟨0⟩⟩] ∧
        loop.body = [.located origin (.op (opcode := .named ⟨"constructEmpty"⟩)
          (types := []) (.reg revisitRegister) () .nil [] []),
          .located origin (.call helper none [⟨u8, .value ⟨0⟩⟩] [])] ∧
        loop.ending = .jump ⟨⟨3⟩, [⟨u8, .literal ⟨[255]⟩⟩]⟩ ∧
        graph.blocks.find? (·.id == ⟨3⟩) = some glue ∧
        (glue.params.map Sigma.fst) = [u8] ∧ glue.body = [] ∧
        (∃ arg : SSAValue EarlyTy u8, glue.ending = .jump ⟨⟨1⟩, [⟨u8, .value arg⟩]⟩) ∧
        (checked.program.witnessOf mainFn).entryRho ⟨1⟩ revisitOwner.logical.root = none := by
  obtain ⟨checked⟩ := buildSSA_renaming dormantRevisitBuilt
  let image := (List.get dormantRevisitOutput.functions ⟨0, by with_unfolding_all decide⟩).2
  let loop := image.2.blocks[3]'(by with_unfolding_all decide)
  let glue := image.2.blocks[4]'(by with_unfolding_all decide)
  refine ⟨dormantRevisitAdmitted, checked, image.1, image.2, loop, glue, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  all_goals first | (with_unfolding_all rfl) | (with_unfolding_all exact ⟨_, rfl⟩) | skip
  rw [checked.witnessEq]
  with_unfolding_all rfl

/-- The producer's fetched constructor cannot write the previous iteration's
still-initialized register. This is a local obstruction at the loop head. -/
theorem dormantRevisitTargetWriteRefused
    {q next : MemoryRegisters (sliceLanguage slice0) profile} {exhausting : Bool}
    (frame : q.frame = mainFn) (block : q.block = ⟨1⟩) (pc : q.instruction = 0)
    (live : q.live.contains (BIR.register (language := sliceLanguage slice0)
      (SSA.baseOf dormantRevisitOutput mainFn) revisitRegister).logical.root = true)
    (initialized : Memory.initializedAt q (BIR.register (language := sliceLanguage slice0)
      (SSA.baseOf dormantRevisitOutput mainFn) revisitRegister).logical.root [] = true) :
    ¬ (dormantRevisitOutput.regView (language := sliceLanguage slice0)).StepOutcome q next exhausting := by
  let view := dormantRevisitOutput.regView (language := sliceLanguage slice0)
  let dst := BIR.register (language := sliceLanguage slice0)
    (SSA.baseOf dormantRevisitOutput mainFn) revisitRegister
  let op : MemoryViewOp low :=
    .located origin (.op (opcode := .named ⟨"constructEmpty"⟩) (types := []) dst () .nil [] [])
  have fetch : (view.bodyAt q.frame q.block).bind (·[q.instruction]?) = some op := by
    rw [frame, block, pc]
    with_unfolding_all rfl
  rintro ⟨body, _, bodyAt, _, step⟩
  rw [bodyAt] at fetch
  change body[q.instruction]? = some op at fetch
  rw [fetch] at step
  change view.opStep q next op exhausting at step
  obtain ⟨_, afterReads, _, _, _, changed, stored, read, _, _, _, _, write, _⟩ := step
  change some ([], q) = some (_, afterReads) at read
  cases read
  change view.metaView.ParamOutcome [⟨_, dst⟩] [_]
    (Memory.applyOperation (Memory.prepareAddresses q []) false changed) stored exhausting at write
  cases exhausting with
  | true =>
    apply write.2.2
    have member : dst.logical.root ∈ q.live := List.contains_iff_mem.mp live
    change view.metaView.ParamSpaceFits [⟨_, dst⟩]
      (Memory.applyOperation (Memory.prepareAddresses q []) false changed)
    have stillLive : (Memory.applyOperation (Memory.prepareAddresses q []) false changed).live =
        q.live := by with_unfolding_all rfl
    simp only [Memory.ParamSpaceFits, Memory.freshLayouts, List.map_cons, List.map_nil,
      Memory.freshLayoutsFrom, stillLive, ite_eq_left member]
    exact True.intro
  | false =>
    change view.metaView.WriteParams [⟨_, dst⟩] [_]
      (Memory.applyOperation (Memory.prepareAddresses q []) false changed) stored false at write
    cases write with
    | cons begins writes _ =>
      change (if q.live.contains dst.logical.root then _ else _) at begins
      rw [live] at begins
      simp only [↓reduceIte] at begins
      subst_vars
      have copy := writes.1.2 initialized
      cases copy

private abbrev revisitView := dormantRevisitOutput.regView (language := L)

private abbrev revisitSourceStep := (Memory.Execution (language := L)).step dormantRevisitInput
private abbrev revisitTargetStep := (SSA.Execution (language := L)).step dormantRevisitOutput

private theorem revisitSourceNormal {a b} (tick : dormantRevisitInput.StepOutcome a b false)
    (before : a.resourceExhausted = false) (after : b.resourceExhausted = false) :
    revisitSourceStep a b :=
  Memory.execution_step_iff.mpr (by
    simp only [Memory.Step, before, after, Bool.false_eq_true, ↓reduceIte]
    with_unfolding_all exact tick)

private theorem revisitTargetNormal {a b} (tick : revisitView.StepOutcome a b false)
    (before : a.resourceExhausted = false) (after : b.resourceExhausted = false) :
    revisitTargetStep a b :=
  SSA.execution_step_iff.mpr (by
    simp only [RegView.Step, before, after, Bool.false_eq_true, ↓reduceIte]
    with_unfolding_all exact tick)

-- Fetches and closed semantic premises are reduced in the kernel.
local macro "revisitWrite" : tactic =>
  `(tactic| with_unfolding_all refine ⟨⟨?_, ?_⟩, nofun, ?_, ⟨?_, nofun⟩⟩ <;>
    first | (with_unfolding_all rfl) | (intro h; first | (with_unfolding_all rfl) | (with_unfolding_all exact Bool.noConfusion h)))

local macro "revisitBegin" : tactic =>
  `(tactic| with_unfolding_all refine ⟨?_, .inl ⟨?_, ?_⟩⟩ <;>
    first | (with_unfolding_all rfl) | (decide +kernel))

local macro "revisitParams" : tactic =>
  `(tactic| with_unfolding_all
    repeat (first
      | exact .nil _
      | refine .cons (started := ?_) (stored := ?_) ?_ ?_ ?_
        rotate_left 2
        · first | (with_unfolding_all rfl) | revisitBegin
        · revisitWrite))

local macro "revisitSourceFetch" : tactic =>
  `(tactic| with_unfolding_all
    (refine ⟨?_, ?_, ?_⟩
     rotate_left 1
     · with_unfolding_all rfl))

local macro "revisitTargetFetch" : tactic =>
  `(tactic| with_unfolding_all
    (refine ⟨?_, ?_, ?_, ?_, ?_⟩
     rotate_left 2
     · with_unfolding_all rfl
     · with_unfolding_all rfl))

local macro "revisitTransfer" : tactic =>
  `(tactic| with_unfolding_all
    (refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
     rotate_left 3
     · with_unfolding_all rfl
     · with_unfolding_all rfl
     · with_unfolding_all rfl
     · revisitParams))

local macro "revisitJump" : tactic =>
  `(tactic| with_unfolding_all refine ⟨?_, ?_⟩ <;> first | (with_unfolding_all rfl) | revisitTransfer)

local macro "revisitConstructStep" : tactic =>
  `(tactic| with_unfolding_all
    (refine ⟨[], ?_, [], .other emptyId, [], ?_, ?_, ?_, ?_, ?_, ⟨?_, ?_, ?_, ?_⟩, ?_, ?_, ?_⟩
     rotate_left 3
     all_goals (first | (with_unfolding_all rfl) | revisitWrite | revisitParams)))

local macro "revisitTick" : tactic =>
  `(tactic| with_unfolding_all (refine Steps.cons (b := ?_) ?_ ?_; rotate_left 1))

local macro "sourceTick " step:tactic : tactic =>
  `(tactic|
    (revisitTick
     · refine revisitSourceNormal ?_ ?_ ?_
       · revisitSourceFetch
         $step
       · with_unfolding_all rfl
       · with_unfolding_all rfl))

local macro "targetTick " step:tactic : tactic =>
  `(tactic|
    (revisitTick
     · refine revisitTargetNormal ?_ ?_ ?_
       · revisitTargetFetch
         $step
       · with_unfolding_all rfl
       · with_unfolding_all rfl))

local macro "revisitLifetime" : tactic =>
  `(tactic| with_unfolding_all
    (refine ⟨?_, ?_, ?_⟩
     rotate_left 1
     · revisitBegin
     · with_unfolding_all rfl))

local macro "revisitAssign" : tactic =>
  `(tactic| with_unfolding_all
    (refine ⟨?_, ?_, ?_, ?_, ?_, ?_⟩
     rotate_left 3
     · with_unfolding_all rfl
     · revisitWrite
     · with_unfolding_all rfl))

local macro "revisitCall" : tactic =>
  `(tactic| with_unfolding_all
    (constructor
     · with_unfolding_all rfl
     refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
     rotate_left 4
     · with_unfolding_all rfl
     · with_unfolding_all rfl
     · with_unfolding_all rfl
     · with_unfolding_all rfl
     · revisitParams))

local macro "revisitReturn" : tactic =>
  `(tactic| with_unfolding_all
    (refine ⟨?_, ?_⟩
     · with_unfolding_all rfl
     refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
     rotate_left 5
     · with_unfolding_all rfl
     · with_unfolding_all rfl
     · repeat (first
         | exact .nil _
         | refine .cons (ended := ?_) ?_ ?_
           rotate_left 1
           · refine ⟨⟨?_, ?_⟩, .inl ⟨?_, ?_⟩⟩ <;>
               first | (with_unfolding_all rfl) | (decide +kernel))
     · with_unfolding_all rfl
     · revisitParams))

local macro "revisitSourceAdd" : tactic =>
  `(tactic| with_unfolding_all
    (refine ⟨?_, ?_, [], .scalar (.int .u8 255), [], ?_, ?_, ?_, ?_, ?_,
       ⟨?_, ?_, ?_, ?_⟩, ?_, ?_, ?_⟩
     rotate_left 4
     all_goals (first | (with_unfolding_all rfl) | revisitWrite)))

local macro "revisitTargetAdd" : tactic =>
  `(tactic| with_unfolding_all
    (refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, 254, 1, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
     rotate_left 8
     all_goals (first | (with_unfolding_all rfl) | (decide +kernel) | revisitParams)))

local macro "revisitBranch" : tactic =>
  `(tactic| with_unfolding_all
    (refine ⟨?_, ?_⟩
     · with_unfolding_all rfl
     refine ⟨?_, ?_, false, ?_, ?_, ?_⟩
     rotate_left 2
     · with_unfolding_all rfl
     · with_unfolding_all rfl
     · revisitTransfer))

private theorem revisitSource : ∃ p pNext : MemoryRegisters L profile,
    Steps revisitSourceStep dormantRevisitInput.entryState p ∧
    p.frame = mainFn ∧ p.block = ⟨1⟩ ∧ p.instruction = 0 ∧
    Memory.initializedAt p revisitOwner.logical.root [] = true ∧
    Memory.initializedAt p revisitFrom.logical.root [] = false ∧
    revisitSourceStep p pNext := by
  refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  rotate_left 2
  · sourceTick revisitLifetime
    sourceTick revisitLifetime
    sourceTick revisitLifetime
    sourceTick revisitAssign
    sourceTick revisitJump
    sourceTick revisitConstructStep
    sourceTick revisitCall
    sourceTick revisitSourceAdd
    sourceTick revisitReturn
    sourceTick revisitAssign
    sourceTick revisitAssign
    sourceTick revisitJump
    exact .nil _
  · with_unfolding_all rfl
  · with_unfolding_all rfl
  · with_unfolding_all rfl
  · with_unfolding_all rfl
  · with_unfolding_all rfl
  · refine revisitSourceNormal ?_ ?_ ?_
    · revisitSourceFetch
      revisitConstructStep
    · with_unfolding_all rfl
    · with_unfolding_all rfl

private abbrev revisitDestination :=
  BIR.register (language := L) (SSA.baseOf dormantRevisitOutput mainFn) revisitRegister

private theorem revisitTargetBlocked {q}
    (frame : q.frame = mainFn) (block : q.block = ⟨1⟩) (pc : q.instruction = 0)
    (live : q.live.contains revisitDestination.logical.root = true)
    (initialized : Memory.initializedAt q revisitDestination.logical.root [] = true) :
    ∀ next, ¬ revisitTargetStep q next := by
  intro next tick
  have step := SSA.execution_step_iff.mp tick
  unfold RegView.Step at step
  split at step
  · exact step
  · split at step
    · obtain ⟨_, _, exhausted⟩ := step
      exact dormantRevisitTargetWriteRefused frame block pc live initialized exhausted
    · exact dormantRevisitTargetWriteRefused frame block pc live initialized step

private theorem revisitTarget : ∃ q : MemoryRegisters L profile,
    Steps revisitTargetStep revisitView.entryState q ∧
    q.frame = mainFn ∧ q.block = ⟨1⟩ ∧ q.instruction = 0 ∧
    Memory.initializedAt q revisitDestination.logical.root [] = true ∧
    revisitView.hostedResult q = none ∧ ∀ next, ¬ revisitTargetStep q next := by
  refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  rotate_left 1
  · targetTick revisitJump
    targetTick revisitJump
    targetTick revisitJump
    targetTick revisitConstructStep
    targetTick revisitCall
    targetTick revisitJump
    targetTick revisitTargetAdd
    targetTick revisitBranch
    targetTick revisitReturn
    targetTick revisitJump
    targetTick revisitJump
    exact .nil _
  · with_unfolding_all rfl
  · with_unfolding_all rfl
  · with_unfolding_all rfl
  · with_unfolding_all rfl
  · with_unfolding_all rfl
  · apply revisitTargetBlocked <;> with_unfolding_all rfl

/-- The admitted Memory program can execute the constructor again after
moving its first result. Its registered SSA image reaches the same loop
head with the constructor's register still occupied. -/
theorem loop_definition_occupied_reachable :
    edge.inputInvariant dormantRevisitInput ∧
    edge.run dormantRevisitInput = .ok dormantRevisitOutput ∧
    Nonempty (Concrete.Memory.SSARenamingCheck.CheckedRenaming dormantRevisitInput dormantRevisitOutput
      (Concrete.Memory.SSARenamingCheck.producerWitness dormantRevisitInput)) ∧
    ∃ p q pNext : MemoryRegisters L profile,
      Steps revisitSourceStep dormantRevisitInput.entryState p ∧
      Steps revisitTargetStep revisitView.entryState q ∧
      p.frame = mainFn ∧ q.frame = mainFn ∧ p.block = ⟨1⟩ ∧ q.block = ⟨1⟩ ∧
      p.instruction = 0 ∧ q.instruction = 0 ∧
      Memory.initializedAt p revisitOwner.logical.root [] = true ∧
      Memory.initializedAt p revisitFrom.logical.root [] = false ∧
      Memory.initializedAt q revisitDestination.logical.root [] = true ∧
      revisitSourceStep p pNext ∧
      revisitView.hostedResult q = none ∧
      ∀ qNext, ¬ revisitTargetStep q qNext := by
  obtain ⟨checked⟩ := buildSSA_renaming dormantRevisitBuilt
  obtain ⟨p, pNext, sourcePath, sourceFrame, sourceBlock, sourcePC, owner, vacant, sourceStep⟩ :=
    revisitSource
  obtain ⟨q, targetPath, targetFrame, targetBlock, targetPC, occupied, noResult, blocked⟩ :=
    revisitTarget
  exact ⟨dormantRevisitAdmitted, dormantRevisitBuilt, ⟨checked⟩, p, q, pNext,
    sourcePath, targetPath, sourceFrame, targetFrame, sourceBlock, targetBlock, sourcePC, targetPC,
    owner, vacant, occupied, sourceStep, noResult, blocked⟩

end ConcreteChecks.SSARenaming
