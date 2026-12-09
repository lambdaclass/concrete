import ConcreteChecks.KernelRefl
import Concrete.Memory.SSARenamingSim.Edge
import Concrete.Memory.SSARenamingSim.TransferCursor
import Concrete.Memory.SSARenamingSim.ResidualCursor
import Concrete.Memory.SSARenamingSim.Operation
import Concrete.Memory.SSARenamingSim.Lifetime
import Concrete.Memory.SSARenamingSim.Destructure
import Concrete.Memory.SSARenamingSim.Program
import ConcreteChecks.SSARenaming.Residual
import ConcreteChecks.SSARenaming.Destructure

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.SSARenaming Concrete.Memory
open ConcreteSpec.Transition (Steps)
open SSARenamingCheck ReferenceSSA

private theorem transferLoadInterval {slice : Slice}
    (prelude loads ops tail : List (SSAOp (sliceLoweringLanguage slice))) :
    ResidualLoadInterval (prelude ++ (loads ++ ops) ++ tail) loads (prelude.length + loads.length) := by
  rw [List.append_assoc prelude, List.append_assoc loads, ← List.append_assoc prelude]
  exact residualLoadInterval_split prelude loads (ops ++ tail)

private theorem StoredInstRenaming.transferInterval {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin bind ty} {dst : MemoryPlace EarlyTy ty} {read}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, transferInstruction bind dst read⟩) :
    ∃ before afterRead after loads operand ops origins targetBlock start,
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0)
        before read loads operand afterRead ∧
      TransferDestRenames (language := sliceLanguage slice) afterRead origin dst operand ops origins after ∧
      StoredLoadInterval ssa fn targetBlock (start + loads.length) loads ∧
      (∀ op, ops = [op] → StoredLoadPrefix ssa fn targetBlock (start + loads.length) loads op) ∧
      ReferenceSSA.Register.Env.AvoidsDefs before (loads ++ ops) := by
  obtain ⟨locals, graph, image, prelude, _, tail, origins, before, after, lookup, found, body, rename, fresh⟩ := stored
  cases bind <;> cases rename
  all_goals
    rename_i middle loads ops operand readRename destRename
    refine ⟨before, middle, after, loads, operand, ops, origins, image.id, prelude.length,
      readRename, destRename, ?_, ?_, fresh⟩
    · exact ⟨locals, graph, image, lookup, found,
        body.symm ▸ transferLoadInterval (slice := slice) prelude loads ops tail⟩
    · intro op singleton
      subst ops
      exact StoredLoadPrefix.ofBody lookup found body

private theorem TransferDestRenames.shape
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {before after : Rho language.operands.Ty lang.literal}
    {origin ty} {dst : MemoryPlace _ ty} {operand ops origins}
    (rename : TransferDestRenames (language := language) before origin dst operand ops origins after) :
    (∃ place, dst = ⟨place, .materialized⟩ ∧ ops = [.located origin (.assign place operand)] ∧ after = before) ∨
    (∃ root, dst = ⟨⟨root, []⟩, .virtual⟩ ∧ after = updateRho before root (some ⟨ty, operand⟩)) := by
  cases rename with
  | materialized => exact .inl ⟨_, rfl, rfl, rfl⟩
  | virtual => exact .inr ⟨_, rfl, rfl⟩

/-- A checked bind or assignment reads its operand once on each side.
Virtual destinations bind the prepared SSA name. Materialized destinations
consume the prepared operand and perform the checked store. -/
theorem StoredInstRenaming.transfer {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin bind ty} {dst : MemoryPlace EarlyTy ty}
    {src : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, transferInstruction bind dst src⟩)
    (formed : ssa.WF (language := sliceLanguage slice))
    (checked : SSARenamingCheck.InstructionChecked source fn (transferInstruction bind dst src)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa (continuation := continuation) before p q →
        source.InstructionStep p next false (transferInstruction bind dst src) false →
        ∃ targetNext, Steps (fun a b => view.StepOutcome a b false) q targetNext ∧
          InstructionPoint source view.metaView base after next targetNext ∧
          LinearRegisterCoverage (language := sliceLanguage slice) view.metaView base targetNext := by
  have checkedPlaces : SSARenamingCheck.PlaceChecked source fn dst ∧
      SSARenamingCheck.ReadChecked source fn src := by
    cases bind <;> exact checked
  obtain ⟨before, middle, after, loads, operand, ops, _, targetBlock, start, rename, dest, interval,
    atAssign, fresh⟩ := StoredInstRenaming.transferInterval stored
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  refine ⟨before, after, targetBlock, start, ?_⟩
  intro p q next frame atBlock pc stacked step
  have point := stacked.active
  have coverage := stacked.coverage
  have callerFrame := stacked.active.frame.trans frame
  rw [callerFrame] at point coverage
  obtain ⟨value, ps, saved, evaluated, written, rfl⟩ := transfer_read_write step
  let renamed : OperandsRename (language := sliceLanguage slice) (.instOperand fn block idx) 0 before
      [⟨ty, src⟩] loads [⟨ty, operand⟩] middle :=
    (List.append_nil loads) ▸ OperandsRename.cons rename .nil
  have reads : source.readOperands [⟨ty, src⟩] p = some ([value], ps) := by
    change (source.readValue p src >>= _) = _
    rw [evaluated]
    rfl
  have startPC : q.instruction = start + loads.length - loads.length := by omega
  obtain ⟨final, steps, _, run, initializes⟩ := interval.runOperands formed renamed frame atBlock
    startPC point fresh
    (by intro arg member; cases List.mem_singleton.mp member; exact checkedPlaces.2) coverage reads
  obtain ⟨_, _, _, _, finalFrame, finalBlock, finalPC, finalBacking, _⟩ :=
    interval.simulateLoadPrefix formed point.toInstructionBacking run
  obtain ⟨_, _, targetRead, sourceRead, replay, consumed⟩ :=
    interval.consumeOperands formed renamed point stacked.handoff (callerFrame ▸ stacked.declared) fresh run
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (reads.symm.trans sourceRead))
  have afterReadCoverage := interval.coverageAfterOperands formed renamed frame finalFrame
    finalBacking.targetUnique coverage initializes replay
  change (view.metaView.readValue final (BIR.registerRead base operand) >>= fun (v, state) =>
    some ([v], state)) = some ([value], targetRead) at replay
  obtain ⟨⟨loaded, state⟩, ran, outcome⟩ := Option.bind_eq_some_iff.mp replay
  simp only [Option.some.injEq, Prod.mk.injEq, List.cons.injEq, and_true] at outcome
  obtain ⟨loadedEq, stateEq⟩ := outcome
  subst loaded state
  rcases TransferDestRenames.shape dest with ⟨place, dstEq, opsEq, afterEq⟩ | ⟨root, dstEq, afterEq⟩
  · subst dst ops after
    obtain ⟨targetSaved, targetWrite, related⟩ := consumed.afterMaterializedWrite written
    have inserted := atAssign _ rfl
    have tick : view.StepOutcome final targetSaved.advance false :=
      (inserted.atOperation finalFrame finalBlock finalPC).mpr
      ⟨value, targetRead, targetSaved, ran, targetWrite, rfl⟩
    have live := write_live targetWrite
    have params : view.metaView.WriteParams [⟨ty, ⟨place, .materialized⟩⟩] [value]
        targetRead targetSaved false := .cons (by rw [ite_eq_left live]) targetWrite (.nil _)
    obtain ⟨locals, graph, _, lookup, _, _, _⟩ := inserted.stored
    have readFrame := (Memory.readValue_frame ran).frame.trans finalFrame
    have below := materialized_lt_graphBase lookup (readFrame ▸ (write_tracked targetWrite).choose_spec.2)
    have vacant := afterReadCoverage.afterWrites params (by
      intro row member
      cases List.mem_singleton.mp member
      exact .inl ((SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup).symm ▸ below))
    exact ⟨targetSaved.advance, steps.append (.cons tick (.nil _)),
      related.advanceSource.advanceTarget, vacant⟩
  · subst dst after
    have copy : (sliceLanguage slice).operands.isCopy ty = true := by
      obtain ⟨_, declared, cls, typed, _⟩ := checkedPlaces.1
      have copied := Concrete.Memory.virtualRootType_copy stacked.handoff cls declared
      exact typed rfl ▸ copied
    have unchanged : targetRead = final := by
      cases operand with
      | literal literal =>
        change view.metaView.readValue final (.literal literal) = some (value, targetRead) at ran
        have eval := (Memory.readLiteral_eq (language := sliceLanguage slice)
          (lang := sliceLoweringLanguage slice) view.metaView final literal).symm.trans ran
        obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp eval
        exact (Prod.mk.inj eq).2.symm
      | value reg =>
        simp only [BIR.registerRead, copy, ↓reduceIte] at ran
        exact (Memory.copyRead_iff ..).mp ran |>.2.2.2
    have available := operandValue_read ran
    subst targetRead
    have savedPoint : InstructionPoint source view.metaView base _ saved final :=
      ⟨consumed.toInstructionBacking.afterVirtualWrite written, consumed.virtual.afterTransfer available written⟩
    exact ⟨final, steps, savedPoint.advanceSource, afterReadCoverage⟩

theorem StoredInstRenaming.operation {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin opcode types ty checks addresses} {dst : MemoryPlace EarlyTy ty}
    {args : Args (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) types}
    {op : (sliceLoweringLanguage slice).operation opcode types ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, .op dst op args checks addresses⟩)
    (checked : SSARenamingCheck.InstructionChecked source fn (.op dst op args checks addresses))
    (formed : ssa.WF (language := sliceLanguage slice)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa (continuation := continuation) before p q →
        source.InstructionStep p next false (.op dst op args checks addresses) false →
        ∃ final targetNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
          view.StepOutcome final targetNext false ∧
          InstructionPoint source view.metaView base after next targetNext ∧
          LinearRegisterCoverage (language := sliceLanguage slice) view.metaView base targetNext := by
  obtain ⟨_, _, image, prelude, _, _, _, before, after, lookup, found, body, rename, fresh⟩ := stored
  cases rename with
  | operation _ rename destination =>
    have atOp := StoredLoadPrefix.ofBody lookup found body
    refine ⟨before, after, image.id, prelude.length, ?_⟩
    intro p q next frame atBlock pc stacked step
    obtain ⟨final, targetNext, steps, _, executes, aligned, position, _⟩ :=
      atOp.operation rename destination fresh checked formed frame atBlock
        (pc.trans (Nat.add_sub_cancel _ _).symm) stacked step
    have same := position.sourceFrame.trans (stacked.active.frame.trans frame)
    exact ⟨final, targetNext, steps, executes, same ▸ aligned.active, same ▸ aligned.coverage⟩

/-- Empty-field destructures can consume either a physical aggregate or a
register. A nonempty field projection cannot step in the slice semantics. -/
theorem StoredInstRenaming.destructure {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin ty fields} {src : MemoryPlace EarlyTy ty}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .destructure src fields⟩) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa (continuation := continuation) before p q →
        source.InstructionStep p next false (.destructure src fields) false →
        ∃ targetNext, view.StepOutcome q targetNext false ∧
          InstructionPoint source view.metaView base after next targetNext ∧
          LinearRegisterCoverage view.metaView base targetNext := by
  obtain ⟨_, _, image, prelude, ops, tail, _, before, after, lookup, found, body, rename, _⟩ := stored
  obtain ⟨aggregate, dests, middle, rfl, aggregateRename, destinations⟩ := rename.destructureParts
  have atOp : StoredLoadPrefix ssa fn image.id (prelude.length + [].length) []
      (.located origin (.destructure aggregate dests)) := StoredLoadPrefix.ofBody lookup found body
  refine ⟨before, after, image.id, prelude.length, ?_⟩
  intro p q next frame atBlock pc stacked step
  have empty : fields = [] := Classical.byContradiction fun nonempty => slice_destructure_no_step nonempty step
  subst fields
  obtain ⟨rfl, rfl⟩ := destinations.noDestinations
  obtain ⟨value, ps, values, saved, evaluated, valid, projected, writes, rfl⟩ := step
  cases writes
  have point := stacked.active
  rw [stacked.active.frame.trans frame] at point
  obtain ⟨read, ran, related⟩ := point.replayAggregate aggregateRename
    (stacked.declared.copy stacked.handoff)
    (.instOperand fn block idx 0) evaluated
  refine ⟨read.advance, (atOp.atOperation frame atBlock pc).mpr ?_, related.advanceSource.advanceTarget, ?_⟩
  · exact ⟨value, read, [], read, ran, point.metadata.declarations ▸ valid, projected, .nil _, rfl⟩
  · have coverage := stacked.coverage
    rw [stacked.active.frame.trans frame] at coverage
    have vacant := coverage.afterRead ran
    exact vacant

end ConcreteChecks.SSARenaming

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ConcreteSpec.Transition (Steps)
open Concrete.Memory.ReferenceSSA Concrete.Memory.SSARenaming
open Concrete.Memory.SSARenamingCheck
open StageInterfaceControls.EntryReentry (profile low L base origin u8 helper)

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

/-- Produce the unmodified input through the registry, then validate the
perturbed artifact with the same checker used by the registered producer. -/
def checkProduced (memory : Mem) (mutate : Output → Output := id)
    (editWitness : FnId → CheckWitness slice0 → CheckWitness slice0 := fun _ => id)
    (mutateMemory : Mem → Mem := id) : Option (Except CheckFailure Unit) :=
  match buildSSA memory with
  | .error _ => none
  | .ok output =>
    some ((checkRenaming (mutateMemory memory) (mutate output)
      (fun fn => editWitness fn (producerWitness memory fn))).map (fun _ => ()))

/-- The registered edge's run, output invariant and success contract on a built carrier. -/
private theorem fixtureSuccess {m : Mem} {s : Output}
    (admitted : edge.inputInvariant m) (built : buildSSA m = .ok s) :
    ∃ remaining, edge.run m = .ok (s, remaining) ∧ edge.outputInvariant (s, remaining) ∧
      edge.success m (s, remaining) :=
  let facts := buildSSA_static (memory := m) (ssa := s) built
  let ⟨remaining, run, output⟩ := registeredRun built
  ⟨remaining, run, output, facts.buildsSSAWith (ssaRenaming_refines admitted built), facts.mutable⟩

theorem destructureSuccess : edge.inputInvariant destructureInput ∧
    ∃ remaining, edge.run destructureInput = .ok (destructureOutput, remaining) ∧
      edge.outputInvariant (destructureOutput, remaining) ∧
      edge.success destructureInput (destructureOutput, remaining) :=
  ⟨destructureAdmitted, fixtureSuccess destructureAdmitted destructureBuilt.1⟩

/-- Reach the aggregate construction through the registered producer's entry
and materialized-lifetime cursors. -/
theorem destructureConstructPoint :
    let block := (destructureInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
    ∃ (program : CheckedProgramRenaming destructureInput destructureOutput)
      (p q : State),
      destructureInput.blockAt p = some block ∧ p.instruction = 1 ∧
      p.resourceExhausted = false ∧ memSem.finite destructureInput p ∧
      SegmentPoint destructureInput destructureOutput program
        (continuation := CheckedContinuation destructureInput destructureOutput program) p q := by
  obtain ⟨checked⟩ := buildSSA_renaming destructureBuilt.1
  let source := destructureInput
  let start : State := source.entryState (language := L)
  let view := destructureOutput.regView (language := L)
  let head := fixturePoint view.entryState 0 0
  let block := (source.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
  have found : source.blockAt start = some block := by with_unfolding_all rfl
  have empty : ∀ b, source.blockAt start = some b → b.params = [] := by
    intro b lookup
    cases Option.some.inj (found.symm.trans lookup)
    rfl
  let entry := checked.entry source.entry (by decide)
  obtain ⟨arrived, _, _, retained, _, position, started, noParams, active⟩ :=
    entryProloguePositioned_of_empty checked.static entry empty
  have mapped : (checked.program.witnessOf source.entry).blockMap start.block = some ⟨0⟩ := by
    rw [checked.witnessEq]
    with_unfolding_all rfl
  have same : arrived = head := by
    have blockEq := Option.some.inj (retained.symm.trans mapped)
    exact position.trans (by rw [blockEq]; with_unfolding_all rfl)
  subst arrived
  have initial := SegmentPoint.atEntry
    (continuation := CheckedContinuation source destructureOutput checked.program)
    destructureAdmitted entry retained position started noParams active
  let q : State := {head with live := [⟨0⟩], instruction := 1}
  have target : view.StepOutcome head q false := by
    with_unfolding_all apply (viewOutcome (rv := view) (q := head) rfl rfl).mpr
    exact ⟨{head with live := [⟨0⟩]}, ⟨by decide, .inr ⟨rfl, .scalar 0 1, rfl, .inl ⟨rfl, rfl⟩⟩⟩, rfl⟩
  have first : block.body[start.instruction]? = some ⟨origin, .beginLifetime ⟨0⟩⟩ := rfl
  obtain ⟨p, tick, running, advanced⟩ :=
    initial.reflectMaterializedBegin found first (by rfl) (by rfl) target
  have raw : source.StepOutcome start p false := by
    have host : source.Step start p := Memory.execution_step_iff.mp tick
    simpa only [Memory.Step, show start.resourceExhausted = false from rfl, running,
      Bool.false_eq_true, ite_false] using host
  obtain ⟨opened, began, rfl⟩ := raw.instructionAt found first
  have shape := beginsPoint began
  have pc : opened.advance.instruction = 1 := congrArg (· + 1) shape.2.1
  have fetch : source.blockAt opened.advance = some block := by
    unfold Memory.blockAt
    rw [MemoryRegisters.advance_toMemoryFrame, shape.2.2.1, shape.1]
    exact found
  exact ⟨checked.program, _, q, fetch, pc, running,
    ⟨start, Memory.execution_initial_iff.mpr rfl, .cons tick (.nil _)⟩, advanced⟩

/-- Reflect the allocated lifetime at the checked segment cursor. -/
theorem destructureMaterializedBegin :
    let block := (destructureInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
    let view := destructureOutput.regView (language := L)
    ∃ program : CheckedProgramRenaming destructureInput destructureOutput,
      ∀ p q next : MemoryRegisters L profile,
        SegmentPoint destructureInput destructureOutput program
          (continuation := CheckedContinuation destructureInput destructureOutput program) p q →
        destructureInput.blockAt p = some block → p.instruction = 0 → p.frame = mainFn →
        p.resourceExhausted = false →
        view.StepOutcome q next false →
        ∃ sourceNext, memSem.step destructureInput p sourceNext ∧ sourceNext.resourceExhausted = false ∧
          SegmentPoint destructureInput destructureOutput program
            (continuation := CheckedContinuation destructureInput destructureOutput program) sourceNext next := by
  obtain ⟨checked⟩ := buildSSA_renaming (destructureBuilt.1)
  refine ⟨checked.program, ?_⟩
  intro p q next point found pc frame running tick
  let block := (destructureInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
  have fetched : block.body[p.instruction]? = some ⟨origin, .beginLifetime ⟨0⟩⟩ := by
    rw [pc]
    rfl
  have physical : destructureInput.classAt (language := L) p.frame ⟨0⟩ = some .materialized := by
    rw [frame]
    rfl
  exact point.reflectMaterializedBegin found fetched physical running tick

/-- Advance the allocated lifetime at the checked segment cursor. -/
theorem destructureMaterializedBeginProgress :
    let block := (destructureInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
    ∃ program : CheckedProgramRenaming destructureInput destructureOutput,
      ∀ p q : MemoryRegisters L profile,
        SegmentPoint destructureInput destructureOutput program
          (continuation := CheckedContinuation destructureInput destructureOutput program) p q →
        destructureInput.blockAt p = some block → p.instruction = 0 → p.frame = mainFn →
        p.resourceExhausted = false → q.resourceExhausted = false →
        memSem.finite destructureInput p →
        ∃ next, ssaSem.step destructureOutput q next := by
  obtain ⟨checked⟩ := buildSSA_renaming (destructureBuilt.1)
  refine ⟨checked.program, ?_⟩
  intro p q point found pc frame running targetRunning reached
  let block := (destructureInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
  have fetched : block.body[p.instruction]? = some ⟨origin, .beginLifetime ⟨0⟩⟩ := by
    rw [pc]
    rfl
  have physical : destructureInput.classAt (language := L) p.frame ⟨0⟩ = some .materialized := by
    rw [frame]
    rfl
  have kept : ¬ ErasedInstruction destructureInput p := by
    intro erased
    cases erased with
    | begin lookup actual cls =>
      cases Option.some.inj (found.symm.trans lookup)
      cases Option.some.inj (fetched.symm.trans actual)
      cases physical.symm.trans cls
    | release lookup actual cls =>
      cases Option.some.inj (found.symm.trans lookup)
      cases Option.some.inj (fetched.symm.trans actual)
    | @transfer _ _ _ _ bind _ lookup actual _ =>
      cases Option.some.inj (found.symm.trans lookup)
      cases bind <;> cases Option.some.inj (fetched.symm.trans actual)
  exact (point.planBegin found fetched running targetRunning kept destructureSourceRun.1 reached).1

/-- Exercise the forward empty-destructure simulation at the fetched
instruction of the registered compiler output. -/
theorem destructureMaterializedEmpty
    {continuation : SavedContinuation L low} :
    let view := destructureOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) destructureOutput mainFn
    ∃ before after targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      StackedInstructionPoint destructureInput destructureOutput (continuation := continuation) before p q →
      destructureInput.InstructionStep p next false (.destructure emptyPlace []) false →
      ∃ qNext, view.StepOutcome q qNext false ∧
        InstructionPoint destructureInput view.metaView registerBase after next qNext ∧
        LinearRegisterCoverage view.metaView registerBase qNext := by
  let graph := (destructureInput.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  have evidence := buildSSA_instruction destructureBuilt.1 (fn := mainFn)
    (graph := graph) (block := block) (idx := 2) (inst := ⟨origin, .destructure emptyPlace []⟩)
    rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored => exact StoredInstRenaming.destructure stored
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

private abbrev constructEmptyInst : MemoryInst low :=
  .op (opcode := .named ⟨"constructEmpty"⟩) (types := []) emptyPlace () .nil [] []

/-- The registered aggregate construction uses the checked operation
and the actual store update from the forward simulation. -/
theorem destructureConstructEmpty
    {continuation : SavedContinuation L low} :
    let view := destructureOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) destructureOutput mainFn
    let inst : MemoryInst low := .op (opcode := .named ⟨"constructEmpty"⟩)
      (types := []) emptyPlace () .nil [] []
    ∃ before after targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      StackedInstructionPoint destructureInput destructureOutput (continuation := continuation) before p q →
      destructureInput.InstructionStep p next false inst false →
      ∃ final qNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
        view.StepOutcome final qNext false ∧
        InstructionPoint destructureInput view.metaView registerBase after next qNext ∧
        LinearRegisterCoverage (language := sliceLanguage slice0) view.metaView registerBase qNext := by
  let graph := (destructureInput.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  let inst : MemoryInst low := .op (opcode := .named ⟨"constructEmpty"⟩)
    (types := []) emptyPlace () .nil [] []
  have evidence := buildSSA_instruction destructureBuilt.1 (fn := mainFn)
    (graph := graph) (block := block) (idx := 1) (inst := ⟨origin, inst⟩) rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored =>
    exact StoredInstRenaming.operation stored evidence.1 (buildSSA_wf destructureBuilt.1)
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

/-- The producer supplies a reachable related pair at the construction site. -/
theorem destructureConstructEmptyReachable :
    let view := destructureOutput.regView (language := L)
    let block := (destructureInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
    ∃ (program : CheckedProgramRenaming destructureInput destructureOutput)
      (after : Register.Env slice0) (p q next final qNext : State),
      destructureInput.blockAt p = some block ∧ p.instruction = 1 ∧
      SegmentPoint destructureInput destructureOutput program
        (continuation := CheckedContinuation destructureInput destructureOutput program) p q ∧
      memSem.finite destructureInput p ∧
      destructureInput.InstructionStep p next false constructEmptyInst false ∧
      Steps (fun a b => view.StepOutcome a b false) q final ∧
      view.StepOutcome final qNext false ∧
      StackedInstructionPoint destructureInput destructureOutput
        (continuation := CheckedContinuation destructureInput destructureOutput program) after next qNext := by
  obtain ⟨program, p, q, found, pc, running, reached, point⟩ := destructureConstructPoint
  let block := (destructureInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
  have fetched : block.body[p.instruction]? = some ⟨origin, constructEmptyInst⟩ := by rw [pc]; rfl
  obtain ⟨next, step⟩ := operation_steppable_of_safe destructureSourceRun.1 reached running found fetched rfl
  rcases point.ordinaryOrResidual found fetched with
    ⟨_, after, _, _, checked, stacked, rename, fresh, image, _⟩ | ⟨_, _, _, _, impossible⟩
  · cases rename with
    | operation _ args dest =>
      obtain ⟨_, _, stored, prelude, _, lookup, targetAt, targetPC, body⟩ := image
      have id := eq_of_beq (Array.find?_some
        (p := fun b : Register.EarlySSABlock slice0 => b.id == q.block) targetAt)
      have atOp := StoredLoadPrefix.ofBody lookup (id ▸ targetAt) body
      obtain ⟨final, qNext, steps, _, tick, aligned, _, _⟩ :=
        atOp.operation args dest fresh checked destructureBuilt.2 stacked.active.frame.symm id.symm
          (targetPC.trans (Nat.add_sub_cancel _ _).symm) stacked step
      exact ⟨program, after, p, q, next, final, qNext, found, pc, point, reached, step, steps, tick, aligned⟩
  · cases impossible

private abbrev virtualUnit : MemoryPlace EarlyTy (.scalar .unit) := ⟨⟨⟨1⟩, []⟩, .virtual⟩

private abbrev consumeEmptyOperation : MemoryInst low :=
  .op (opcode := .named ⟨"destructureEmpty"⟩) virtualUnit ()
    (.cons (.move emptyPlace) .nil) [] []

private def consumeEmptyInput : Mem :=
  let body : List (LocatedOp (MemoryInst low)) :=
    [⟨origin, .beginLifetime ⟨0⟩⟩,
     ⟨origin, .op (opcode := .named ⟨"constructEmpty"⟩) emptyPlace () .nil [] []⟩,
     ⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, consumeEmptyOperation⟩,
     ⟨origin, .endLifetime ⟨1⟩⟩, ⟨origin, .endLifetime ⟨0⟩⟩]
  { destructureInput with
    functions := [(mainFn, [(⟨0⟩, emptyTy), (⟨1⟩, .scalar .unit)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], body, ret42, []⟩]⟩)]
    storage := [(mainFn, [(⟨0⟩, .materialized), (⟨1⟩, .virtual)])] }

private theorem consumeEmptyLowered :
    (Register.lowerFunctions consumeEmptyInput.storage consumeEmptyInput.functions).toOption.isSome = true := by
  decide +kernel

private def consumeEmptyOutput : Output := loweredFixtureOutput consumeEmptyInput consumeEmptyLowered

private theorem consumeEmptyBuilt : buildSSA consumeEmptyInput = .ok consumeEmptyOutput :=
  loweredFixtureOutput_built consumeEmptyInput consumeEmptyLowered (by decide +kernel)

/-- The registered producer consumes a non-Copy register and defines a
virtual result using the ordinary operation rule. -/
theorem registeredLinearOperation
    {continuation : SavedContinuation L low} :
    let view := consumeEmptyOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) consumeEmptyOutput mainFn
    ∃ before after targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      StackedInstructionPoint consumeEmptyInput consumeEmptyOutput (continuation := continuation) before p q →
      consumeEmptyInput.InstructionStep p next false consumeEmptyOperation false →
      ∃ final qNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
        view.StepOutcome final qNext false ∧
        InstructionPoint consumeEmptyInput view.metaView registerBase after next qNext ∧
        LinearRegisterCoverage (language := sliceLanguage slice0) view.metaView registerBase qNext := by
  let graph := (consumeEmptyInput.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  have evidence := buildSSA_instruction (memory := consumeEmptyInput) (ssa := consumeEmptyOutput) consumeEmptyBuilt (fn := mainFn)
    (graph := graph) (block := block) (idx := 3) (inst := ⟨origin, consumeEmptyOperation⟩) rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored => exact StoredInstRenaming.operation stored evidence.1 (buildSSA_wf (memory := consumeEmptyInput) (ssa := consumeEmptyOutput) consumeEmptyBuilt)
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

/-- Reflect the release of the registered materialized root. -/
theorem destructureMaterializedEnd :
    let block := (destructureInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
    let view := destructureOutput.regView (language := L)
    ∃ program : CheckedProgramRenaming destructureInput destructureOutput,
      ∀ p q next : MemoryRegisters L profile,
        SegmentPoint destructureInput destructureOutput program
          (continuation := CheckedContinuation destructureInput destructureOutput program) p q →
        destructureInput.blockAt p = some block → p.instruction = 3 → p.frame = mainFn →
        p.resourceExhausted = false → memSem.finite destructureInput p →
        view.StepOutcome q next false →
        ∃ sourceNext, memSem.step destructureInput p sourceNext ∧ sourceNext.resourceExhausted = false ∧
          SegmentPoint destructureInput destructureOutput program
            (continuation := CheckedContinuation destructureInput destructureOutput program) sourceNext next := by
  obtain ⟨checked⟩ := buildSSA_renaming (destructureBuilt.1)
  refine ⟨checked.program, ?_⟩
  intro p q next point found pc frame running reached tick
  let block := (destructureInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
  have fetched : block.body[p.instruction]? = some ⟨origin, .endLifetime ⟨0⟩⟩ := by
    rw [pc]
    rfl
  have physical : destructureInput.classAt (language := L) p.frame ⟨0⟩ = some .materialized := by
    rw [frame]
    rfl
  exact point.reflectMaterializedEnd found fetched physical running reached tick

/-- Advance the release of the registered materialized root. -/
theorem destructureMaterializedEndProgress :
    let block := (destructureInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
    ∃ program : CheckedProgramRenaming destructureInput destructureOutput,
      ∀ p q : MemoryRegisters L profile,
        SegmentPoint destructureInput destructureOutput program
          (continuation := CheckedContinuation destructureInput destructureOutput program) p q →
        destructureInput.blockAt p = some block → p.instruction = 3 → p.frame = mainFn →
        p.resourceExhausted = false → q.resourceExhausted = false →
        memSem.finite destructureInput p →
        ∃ next, ssaSem.step destructureOutput q next := by
  obtain ⟨checked⟩ := buildSSA_renaming (destructureBuilt.1)
  refine ⟨checked.program, ?_⟩
  intro p q point found pc frame running targetRunning reached
  let block := (destructureInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
  have fetched : block.body[p.instruction]? = some ⟨origin, .endLifetime ⟨0⟩⟩ := by
    rw [pc]
    rfl
  have physical : destructureInput.classAt (language := L) p.frame ⟨0⟩ = some .materialized := by
    rw [frame]
    rfl
  have kept : ¬ ErasedInstruction destructureInput p := by
    intro erased
    cases erased with
    | begin lookup actual cls =>
      cases Option.some.inj (found.symm.trans lookup)
      cases Option.some.inj (fetched.symm.trans actual)
    | release lookup actual cls =>
      cases Option.some.inj (found.symm.trans lookup)
      cases Option.some.inj (fetched.symm.trans actual)
      cases physical.symm.trans cls
    | @transfer _ _ _ _ bind _ lookup actual _ =>
      cases Option.some.inj (found.symm.trans lookup)
      cases bind <;> cases Option.some.inj (fetched.symm.trans actual)
  exact (point.planEnd found fetched running targetRunning kept destructureSourceRun.1 reached).1

private def copyLoadInput : Mem :=
  let body : List (LocatedOp (MemoryInst low)) :=
    [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, .bind (bytePlace 0) (literalByte 7)⟩,
      ⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, .assign (bytePlace 1) (.copy (bytePlace 0))⟩,
      ⟨origin, .endLifetime ⟨1⟩⟩, ⟨origin, .endLifetime ⟨0⟩⟩]
  {edgeInput with functions := [(mainFn, [(⟨0⟩, u8), (⟨1⟩, u8)],
    ⟨⟨0⟩, #[⟨⟨0⟩, [], body, ret42, []⟩]⟩)]}

private theorem copyLoadLowered :
    (Register.lowerFunctions copyLoadInput.storage copyLoadInput.functions).toOption.isSome = true := by
  decide +kernel

private def copyLoadOutput : Output := loweredFixtureOutput copyLoadInput copyLoadLowered

private theorem copyLoadBuilt : buildSSA copyLoadInput = .ok copyLoadOutput :=
  loweredFixtureOutput_built copyLoadInput copyLoadLowered (by decide +kernel)

/-- Validate the two-step physical assignment against the actual checked
load and assignment emitted by the reference producer. -/
theorem registeredPhysicalCopyAssignment
    {continuation : SavedContinuation L low} :
    let view := copyLoadOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) copyLoadOutput mainFn
    ∃ before after targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      StackedInstructionPoint copyLoadInput copyLoadOutput (continuation := continuation) before p q →
      copyLoadInput.InstructionStep p next false (.assign (bytePlace 1) (.copy (bytePlace 0))) false →
      ∃ qNext, Steps (fun a b => view.StepOutcome a b false) q qNext ∧
        InstructionPoint copyLoadInput view.metaView registerBase after next qNext ∧
        LinearRegisterCoverage (language := sliceLanguage slice0) view.metaView registerBase qNext := by
  let graph := (copyLoadInput.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  have evidence := buildSSA_instruction (memory := copyLoadInput) (ssa := copyLoadOutput) copyLoadBuilt (fn := mainFn)
    (graph := graph) (block := block) (idx := 3) (inst := ⟨origin, .assign (bytePlace 1) (.copy (bytePlace 0))⟩)
    rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored =>
    exact StoredInstRenaming.transfer (bind := false) stored (buildSSA_wf (memory := copyLoadInput) (ssa := copyLoadOutput) copyLoadBuilt) evidence.1
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

/-- The registered physical assignment leaves one pending target
operation after its load. That operation pairs with the source assignment. -/
theorem registeredPhysicalAssignmentCursor :
    let source := Memory.Execution (language := L)
    let view := copyLoadOutput.regView (language := L)
    let entry := (copyLoadInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
    ∃ program : Concrete.Memory.SSARenamingCheck.CheckedProgramRenaming copyLoadInput copyLoadOutput,
      ∀ p q loaded : MemoryRegisters L profile,
        SegmentPoint copyLoadInput copyLoadOutput program
          (continuation := CheckedContinuation copyLoadInput copyLoadOutput program) p q →
        copyLoadInput.blockAt p = some entry →
        p.instruction = 3 →
        p.resourceExhausted = false →
        ProgramSafe source copyLoadInput →
        source.finite copyLoadInput p →
        view.StepOutcome q loaded false →
        (∃ next, view.StepOutcome loaded next false) ∧
        ∀ next exhausting, view.StepOutcome loaded next exhausting →
          exhausting = false ∧
          SimStep (source.step copyLoadInput) (TransferCursor copyLoadInput copyLoadOutput program
            (continuation := CheckedContinuation copyLoadInput copyLoadOutput program))
            (fun p _ => sourceSegmentRank copyLoadInput p) (fun _ q => targetBlockRank copyLoadOutput q)
            p loaded next := by
  obtain ⟨checked⟩ := buildSSA_renaming copyLoadBuilt
  refine ⟨checked.program, ?_⟩
  intro p q loaded point found pc running safe reached loadTick
  have fetched : ((copyLoadInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)).body[p.instruction]? =
      some ⟨origin, transferInstruction false (bytePlace 1) (.copy (bytePlace 0))⟩ := by
    exact congrArg (fun i => ((copyLoadInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)).body[i]?) pc
  exact TransferCursor.finishPending (mode := .copy) point found fetched loadTick running safe reached
    (buildSSA_wf copyLoadBuilt)

/-- The registered residual add supplies the scheduled operand interval
from the same checked segment as its continuation. -/
theorem registeredResidualOperandSchedule :
    let block := (residualInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
    ∃ program : Concrete.Memory.SSARenamingCheck.CheckedProgramRenaming residualInput residualOutput,
      ∀ p q : MemoryRegisters L profile,
        SegmentPoint residualInput residualOutput program
          (continuation := CheckedContinuation residualInput residualOutput program) p q →
        residualInput.blockAt p = some block →
        p.instruction = 1 →
        p.resourceExhausted = false →
        ProgramSafe memSem residualInput →
        memSem.finite residualInput p →
        ∃ loaded count, Nonempty (OperandSchedule (residualOutput.regView (language := L)) q loaded count) := by
  obtain ⟨checked⟩ := buildSSA_renaming residualBuilt.1
  refine ⟨checked.program, ?_⟩
  intro p q point found pc running safe reached
  let block := (residualInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
  let inst : LocatedOp (MemoryInst low) := ⟨origin, checkedAdd (virtualByte 0) (literalByte 1) (literalByte 2)⟩
  have fetched : block.body[p.instruction]? = some inst :=
    congrArg (fun i => block.body[i]?) pc
  have residual : inst.instruction.HasResidualAdd := ⟨_, .head _, rfl, rfl⟩
  obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, cursor⟩ := point.residual found fetched residual
  obtain ⟨loaded, _, schedule⟩ := cursor.load (buildSSA_wf residualBuilt.1) safe running reached
  exact ⟨loaded, _, schedule⟩

/-- The virtual lifetime advances the checked source cursor without a target tick. -/
theorem residualVirtualBegin :
    let block := (residualInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
    ∃ program : CheckedProgramRenaming residualInput residualOutput,
      ∀ p q : MemoryRegisters L profile,
        SegmentPoint residualInput residualOutput program
          (continuation := CheckedContinuation residualInput residualOutput program) p q →
        residualInput.blockAt p = some block → p.instruction = 0 → p.frame = mainFn →
        p.resourceExhausted = false → ProgramSafe memSem residualInput → memSem.finite residualInput p →
        (∃ next, memSem.step residualInput p next) ∧
        (∀ next, memSem.step residualInput p next →
          SegmentPoint residualInput residualOutput program
            (continuation := CheckedContinuation residualInput residualOutput program) next q ∧
          next.resourceExhausted = false ∧ sourceSegmentRank residualInput next < sourceSegmentRank residualInput p) := by
  obtain ⟨checked⟩ := buildSSA_renaming residualBuilt.1
  refine ⟨checked.program, ?_⟩
  intro p q point found pc frame running safe reached
  have virtual : residualInput.classAt (language := L) p.frame ⟨0⟩ = some .virtual := by
    rw [frame]
    rfl
  let block := (residualInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
  have fetched : block.body[p.instruction]? = some ⟨origin, .beginLifetime ⟨0⟩⟩ := by
    rw [pc]
    rfl
  obtain ⟨next, tick, after, continued, decreases⟩ :=
    point.eraseOnce running safe reached (.begin found fetched virtual)
  have raw := (Memory.execution_step_iff.mp tick).normal (fun _ exhausted => by
    have failure := exhausted.instructionAt found fetched
    cases virtual.symm.trans failure.materialized)
  have zero : ∀ layout, residualInput.layoutAt (language := L) p.frame ⟨0⟩ = some layout → layout.size = 0 := by
    intro layout lookup
    rw [frame] at lookup
    cases lookup
  have only := (closedZeroOrVirtualBegin found fetched running continued zero
    (raw.instructionAt found fetched)).2
  exact ⟨⟨next, tick⟩, fun actual step => (only actual step).symm ▸ ⟨after, continued, decreases⟩⟩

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

private theorem copyOperationLowered :
    (Register.lowerFunctions copyOperationInput.storage copyOperationInput.functions).toOption.isSome = true := by
  decide +kernel

private def copyOperationOutput : Output := loweredFixtureOutput copyOperationInput copyOperationLowered

private theorem copyOperationBuilt : buildSSA copyOperationInput = .ok copyOperationOutput :=
  loweredFixtureOutput_built copyOperationInput copyOperationLowered (by decide +kernel)

theorem registeredCopyOperation
    {continuation : SavedContinuation L low} :
    let view := copyOperationOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) copyOperationOutput mainFn
    ∃ before after targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      StackedInstructionPoint copyOperationInput copyOperationOutput (continuation := continuation) before p q →
      copyOperationInput.InstructionStep p next false copyOperation false →
      ∃ final qNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
        view.StepOutcome final qNext false ∧
        InstructionPoint copyOperationInput view.metaView registerBase after next qNext ∧
        LinearRegisterCoverage (language := sliceLanguage slice0) view.metaView registerBase qNext := by
  let graph := (copyOperationInput.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  have evidence := buildSSA_instruction (memory := copyOperationInput) (ssa := copyOperationOutput) copyOperationBuilt (fn := mainFn)
    (graph := graph) (block := block) (idx := 3) (inst := ⟨origin, copyOperation⟩) rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored =>
    exact StoredInstRenaming.operation stored evidence.1 (buildSSA_wf (memory := copyOperationInput) (ssa := copyOperationOutput) copyOperationBuilt)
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

theorem residualVirtualBind
    {continuation : SavedContinuation L low} :
    let memory := residualInputWith 255 2 true
    let ssa := residualOutputWith 255 2 true
    let view := ssa.regView (language := sliceLanguage slice0)
    let base := SSA.baseOf (language := sliceLanguage slice0) ssa mainFn
    ∃ before after targetBlock start, ∀ p q next,
      q.frame = mainFn → q.block = targetBlock → q.instruction = start →
      StackedInstructionPoint memory ssa (continuation := continuation) before p q →
      memory.InstructionStep p next false (.bind (virtualByte 0) (literalByte 7)) false →
      ∃ targetNext, Steps (fun a b => view.StepOutcome a b false) q targetNext ∧
        InstructionPoint memory view.metaView base after next targetNext ∧
        LinearRegisterCoverage (language := sliceLanguage slice0) view.metaView base targetNext := by
  let memory := residualInputWith 255 2 true
  let ssa := residualOutputWith 255 2 true
  let graph := (memory.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  have evidence := buildSSA_instruction initializedResidualBuilt (fn := mainFn) (graph := graph)
    (block := block) (idx := 1) (inst := ⟨origin, .bind (virtualByte 0) (literalByte 7)⟩)
    rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored =>
    exact StoredInstRenaming.transfer (bind := true) stored (buildSSA_wf initializedResidualBuilt) evidence.1
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

theorem residualSuccess : edge.inputInvariant residualInput ∧
    ∃ remaining, edge.run residualInput = .ok (residualOutput, remaining) ∧
      edge.outputInvariant (residualOutput, remaining) ∧
      edge.success residualInput (residualOutput, remaining) :=
  ⟨residualAdmitted, fixtureSuccess residualAdmitted residualBuilt.1⟩

theorem edgeSuccess : edge.inputInvariant edgeInput ∧
    ∃ remaining, edge.run edgeInput = .ok (edgeOutput, remaining) ∧
      edge.outputInvariant (edgeOutput, remaining) ∧ edge.success edgeInput (edgeOutput, remaining) :=
  ⟨edgeAdmitted, fixtureSuccess edgeAdmitted edgeBuilt.1⟩


private theorem edgeSegmentKeepsHead {source : Mem} {target : Output} {fn block idx before}
    {head ending prelude body origins after endingPrelude suffix root}
    (segment : Concrete.Memory.SSARenamingCheck.SegmentRenames source target fn block idx before
      [⟨origin, .beginLifetime root⟩] head prelude body origins after ending endingPrelude suffix) :
    ending = head ∧ after = before := by
  cases segment with
  | ordinary instruction _ tail => cases tail; cases instruction <;> exact ⟨rfl, rfl⟩
  | residual rename _ _ _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

/-- Exercise both outcomes of the general jump simulation through the
registered compiler result and its checked renaming. -/
theorem registeredLiteralPhysicalEdge :
    let view := edgeOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) edgeOutput mainFn
    ∃ (before after : Register.Env slice0), ∀ p q next,
      (Memory.Execution (language := sliceLanguage slice0)).finite edgeInput p →
      p.block = ⟨0⟩ → p.instruction = 1 →
      q.frame = mainFn → q.block = ⟨0⟩ → q.instruction = 1 →
      InstructionPoint edgeInput view.metaView registerBase before p q →
      LinearRegisterCoverage view.metaView registerBase q →
      q.resourceExhausted = false →
      (Memory.Execution (language := sliceLanguage slice0)).step edgeInput p next →
      (next.resourceExhausted = false →
        ∃ targetNext, Steps (fun a b => view.StepOutcome a b false) q targetNext ∧
          InstructionPoint edgeInput view.metaView registerBase after next targetNext ∧
          LinearRegisterCoverage view.metaView registerBase targetNext) ∧
      (next.resourceExhausted = true →
        ∃ loaded failed, Steps (fun a b => view.StepOutcome a b false) q loaded ∧
          view.StepOutcome loaded failed true) ∧
      (∃ targetNext, Steps ((SSA.Execution (language := sliceLanguage slice0)).step edgeOutput) q targetNext ∧
        targetNext.resourceExhausted = next.resourceExhausted ∧
        (next.resourceExhausted = true →
          (Memory.Execution (language := sliceLanguage slice0)).result edgeInput next .resourceExhausted ∧
          (SSA.Execution (language := sliceLanguage slice0)).result edgeOutput targetNext .resourceExhausted)) := by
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
  obtain ⟨sameEnd, sameEnv⟩ := edgeSegmentKeepsHead segment
  subst ending
  rw [retainedEq] at term
  let sourceEdge : CFGEdge (Sigma (MemoryRead EarlyTy low.literal)) :=
    ⟨⟨1⟩, [⟨u8, literalByte 7⟩, ⟨u8, literalByte 9⟩]⟩
  let targetEdge : CFGEdge (Register.TypedRead slice0) := ⟨⟨2⟩, []⟩
  change Concrete.Memory.SSARenamingCheck.TermRenames edgeInput mainFn sourceHead.id graph
    (checked.program.witnessOf mainFn) before _ (.jump sourceEdge) (.jump targetEdge) at term
  refine ⟨before, (checked.program.witnessOf mainFn).entryRho ⟨1⟩, ?_⟩
  intro p q next reached sourceBlock sourcePC frame atBlock pc point coverage running ran
  have found : graph.blocks.find? (·.id == q.block) = some retained := by
    have known : AList.lookup edgeOutput.functions mainFn =
        some ((edgeOutput.functions[0]'(by decide)).2) := rfl
    have parts := Prod.mk.inj (Option.some.inj (lookup.symm.trans known))
    rw [parts.2, atBlock]
    rfl
  have sourceFetch : edgeInput.blockAt (language := sliceLanguage slice0) p = some sourceHead := by
    have sourceFrame := point.frame.trans frame
    unfold Memory.blockAt
    rw [sourceFrame, sourceBlock]
    rfl
  have sourceGraphFound : edgeInput.graphAt mainFn = some sourceGraph := rfl
  have entry := checked.entry mainFn (by rw [sourceGraphFound]; rfl)
  have declared := EntryRenames.declared entry sourceGraphFound
  have declaredBefore : RhoDeclared (language := sliceLanguage slice0) edgeInput mainFn before :=
    sameEnv.symm ▸ declared
  refine ⟨?_, ?_, ?_⟩
  · exact EdgeRenames.jumpNormal term.2 edgeAdmitted (buildSSA_wf edgeBuilt.1) lookup
      reached frame sourceFetch sourcePC rfl found pc rfl declaredBefore point coverage ran
  · exact EdgeRenames.jumpExhausted term.2 edgeAdmitted (buildSSA_wf edgeBuilt.1) lookup
      reached frame sourceFetch sourcePC rfl found pc rfl declaredBefore point coverage ran
  · obtain ⟨targetNext, steps, flags, _, observation⟩ :=
      EdgeRenames.jumpHosted term.2 edgeAdmitted (buildSSA_wf edgeBuilt.1) lookup
        reached frame sourceFetch sourcePC rfl found pc rfl declaredBefore point coverage running ran
    exact ⟨targetNext, steps, flags, observation⟩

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

/-- The dormant root is rejected by Copy-only promotion admission. -/
theorem registeredDormantLinearRefusal :
    edge.run dormantLinearInput = .error promotionRefusal ∧
    (buildSSAImage dormantLinearInput).isOk = true :=
  ⟨by kernel_rfl, by kernel_rfl⟩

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

private theorem dormantRevisitLowered :
    (Register.lowerFunctions dormantRevisitInput.storage dormantRevisitInput.functions).toOption.isSome = true := by
  decide +kernel

private def dormantRevisitOutput : Output := loweredFixtureOutput dormantRevisitInput dormantRevisitLowered

theorem dormantRevisitRefused : edge.run dormantRevisitInput = .error promotionRefusal := by
  with_unfolding_all rfl

private theorem dormantRevisitBuilt :
    Prod.fst <$> buildSSAImage dormantRevisitInput = .ok dormantRevisitOutput :=
  buildSSAImage_eq_candidate (except_eq_ok_get _ dormantRevisitLowered) (by decide +kernel)

private def revisitRegister : SSAValue EarlyTy emptyTy := ⟨2⟩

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

private theorem dormantRevisitFormerAdmission :
    dormantRevisitInput.ViewWF (language := L) ∧
    dormantRevisitInput.InstructionsFormed L ∧
    dormantRevisitInput.VirtualParamsWF ∧
    dormantRevisitInput.DefinitelyBound (language := L) ∧
    dormantRevisitInput.PromotionPlacesWF L := by
  letI := L.typeDecidableEq
  exact ⟨(Concrete.Memory.checkView_iff _).mp (by decide +kernel),
    (Memory.checkInstructionsFormed_iff ..).mp (by decide +kernel),
    (Memory.checkVirtualParams_iff _).mp (by decide +kernel),
    (Memory.checkDefinitelyBound_iff _).mp (by decide +kernel),
    (Memory.checkPromotionPlaces_iff ..).mp (by decide +kernel)⟩

/-- The Memory program can execute the constructor again after moving its
first result. The producer image under the former admission domain
reaches the same loop head with the constructor's register still occupied. -/
theorem loop_definition_occupied_reachable :
    dormantRevisitInput.ViewWF (language := L) ∧
    dormantRevisitInput.InstructionsFormed L ∧
    dormantRevisitInput.VirtualParamsWF ∧
    dormantRevisitInput.DefinitelyBound (language := L) ∧
    dormantRevisitInput.PromotionPlacesWF L ∧
    edge.run dormantRevisitInput = .error promotionRefusal ∧
    Prod.fst <$> buildSSAImage dormantRevisitInput = .ok dormantRevisitOutput ∧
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
  obtain ⟨checked⟩ : Nonempty (Concrete.Memory.SSARenamingCheck.CheckedRenaming dormantRevisitInput
      dormantRevisitOutput (Concrete.Memory.SSARenamingCheck.producerWitness dormantRevisitInput)) := by
    have built := dormantRevisitBuilt
    cases image : buildSSAImage dormantRevisitInput with
    | error => rw [image] at built; cases built
    | ok result =>
      rw [image] at built
      obtain ⟨carrier, remaining⟩ := result
      obtain rfl : carrier = dormantRevisitOutput := Except.ok.inj built
      exact buildSSAImage_renaming image
  obtain ⟨p, pNext, sourcePath, sourceFrame, sourceBlock, sourcePC, owner, vacant, sourceStep⟩ :=
    revisitSource
  obtain ⟨q, targetPath, targetFrame, targetBlock, targetPC, occupied, noResult, blocked⟩ :=
    revisitTarget
  obtain ⟨view, formed, params, bound, places⟩ := dormantRevisitFormerAdmission
  exact ⟨view, formed, params, bound, places, dormantRevisitRefused, dormantRevisitBuilt, ⟨checked⟩, p, q, pNext,
    sourcePath, targetPath, sourceFrame, targetFrame, sourceBlock, targetBlock, sourcePC, targetPC,
    owner, vacant, occupied, sourceStep, noResult, blocked⟩

end ConcreteChecks.SSARenaming
