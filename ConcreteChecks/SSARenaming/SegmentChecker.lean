import Concrete.Memory.SSARenamingSim.Call
import Concrete.Memory.SSARenamingSim.Rank
import Concrete.Memory.SSARenamingSim.Cursor
import ConcreteChecks.SSARenaming.Registered
import Concrete.Memory.SSARenamingCheck.Program

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)
open Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
open Concrete.Memory.SSARenaming Concrete.Memory.SSARenamingCheck
open StageInterfaceControls.EntryReentry (profile low L origin u8 helper src)

set_option maxRecDepth 10000
set_option maxHeartbeats 6000000

private def checkBuilt (memory : Mem) (mutate : Output → Output := id)
    (budget : Nat := 50000) (mutateMemory : Mem → Mem := id) : Option (Except CheckFailure Unit) :=
  match edge.run memory with
  | .error _ => none
  | .ok output => some <| (do
    let memory := mutateMemory memory
    let supported ← checkSegmentSupport memory ⟨memory.entry, ⟨0⟩, .boundary 0⟩
    for (fn, _, graph) in memory.functions do
      let witness := CheckWitness.ofPlans (computeBlockPlans graph).1
      let _ ← graph.blocks.toList.foldlM (fun traps block => do
        let result ← checkSegmentWithSupport memory (mutate output) fn block.id witness supported traps
        pure result.traps) []
    pure () : CheckM Unit).run' budget

example : checkBuilt destructureInput = some (.ok ()) := by with_unfolding_all rfl
example : checkBuilt residualInput = some (.ok ()) := by with_unfolding_all rfl
example : checkBuilt edgeInput = some (.ok ()) := by with_unfolding_all rfl
example : checkBuilt src = some (.ok ()) := by with_unfolding_all rfl

private def callFixture : Mem :=
  let call : MemoryInst low := .call helper (some ⟨u8, virtualByte 0⟩) [⟨u8, literalByte 7⟩] []
  let main : EarlyMemBlock slice0 := ⟨⟨0⟩, [],
    [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, call⟩, ⟨origin, call⟩], ret42, []⟩
  let called : EarlyMemBlock slice0 := ⟨⟨0⟩, [⟨u8, virtualByte 0⟩], [], .ret (some ⟨u8, .copy (virtualByte 0)⟩), []⟩
  { residualInput with
    signatures := [(mainFn, ⟨[], some u8⟩), (helper, ⟨[u8], some u8⟩)]
    functions := [(mainFn, [(⟨0⟩, u8)], ⟨⟨0⟩, #[main]⟩), (helper, [(⟨0⟩, u8)], ⟨⟨0⟩, #[called]⟩)]
    storage := [(mainFn, [(⟨0⟩, .virtual)]), (helper, [(⟨0⟩, .virtual)])]
    mutableLocals := [(mainFn, [⟨0⟩])] }

example : checkBuilt callFixture = some (.ok ()) := by with_unfolding_all rfl

private def callFixtureOutput : Output := (buildSSA callFixture).toOption.getD edgeOutput

private theorem callFixtureBuilt : buildSSA callFixture = .ok callFixtureOutput := by
  with_unfolding_all rfl

theorem registeredStackedEntry :
    StackedInstructionPoint callFixture callFixtureOutput
      (CheckEnv.empty (slice := slice0)).rho
      (callFixture.entryState (language := sliceLanguage slice0))
      (callFixtureOutput.regView (language := sliceLanguage slice0)).entryState := by
  obtain ⟨checked⟩ := buildSSA_renaming callFixtureBuilt
  letI := (sliceLanguage slice0).typeDecidableEq
  have handoff := (Concrete.Memory.checkHandoff_iff (language := sliceLanguage slice0) callFixture).mp
    (by decide +kernel)
  exact initialStackedInstructionPoint handoff checked.static (checked.entry callFixture.entry (by decide))

/-- The registered entry accepts the actual target state and rejects an
undeclared root inserted into its live list. -/
theorem registeredStackedPointDoesNotImplyCleanup :
    let p := callFixture.entryState (language := L)
    let view := callFixtureOutput.regView (language := L)
    let q := view.entryState
    StackedInstructionPoint callFixture callFixtureOutput (CheckEnv.empty (slice := slice0)).rho p q ∧
      ¬ StackedInstructionPoint callFixture callFixtureOutput (CheckEnv.empty (slice := slice0)).rho p
        {q with live := [⟨10000⟩]} := by
  dsimp only
  refine ⟨registeredStackedEntry, ?_⟩
  intro altered
  have absent : (callFixtureOutput.regView (language := L)).metaView.rootType callFixture.entry
      ⟨10000⟩ = none := by with_unfolding_all rfl
  rcases altered.active.targetLiveDeclared ⟨10000⟩ (.head _) with ⟨ty, found, _⟩ | tracked
  · cases absent.symm.trans (altered.active.frame.symm ▸ found)
  · have found := (altered.active.metadata.types _ _ tracked).trans tracked.choose_spec.1
    cases absent.symm.trans found

/-- The registered call producer builds a prologue that forwards the
copied virtual parameter and saves the checked caller continuation. -/
theorem registeredParameterizedCall :
    let view := callFixtureOutput.regView (language := sliceLanguage slice0)
    let destination := some (⟨u8, virtualByte 0⟩ : Sigma (MemoryPlace EarlyTy))
    ∃ before targetBlock start, ∃ calleeWitness : RenamingWitness EarlyTy low.literal,
      ∀ p q next, q.frame = mainFn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint callFixture callFixtureOutput before p q →
        callFixture.InstructionStep p next false (.call helper destination [⟨u8, literalByte 7⟩] []) false →
        ∃ entered targetNext, Steps (fun a b => view.StepOutcome a b false) q entered ∧
          Steps (fun a b => view.StepOutcome a b false) entered targetNext ∧
          StackedInstructionPoint callFixture callFixtureOutput
            (calleeWitness.entryRho next.block) next targetNext := by
  let graph := (callFixture.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  obtain ⟨checked⟩ := buildSSA_renaming callFixtureBuilt
  have evidence := checked.instruction (fn := mainFn) (graph := graph) (block := block)
    (idx := 1) (inst := ⟨origin, .call helper (some ⟨u8, virtualByte 0⟩) [⟨u8, literalByte 7⟩] []⟩)
    rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored =>
    obtain ⟨before, targetBlock, start, simulate⟩ := stored.enterParameterizedCall evidence.1
      (checked.entry helper (by decide)) (buildSSA_wf callFixtureBuilt)
    refine ⟨before, targetBlock, start, checked.program.witnessOf helper, ?_⟩
    intro p q next frame block pc point step
    obtain ⟨entered, called, committed, _⟩ := simulate p q next false frame block pc point step
    obtain ⟨targetNext, forward, stacked⟩ := committed rfl
    exact ⟨entered, targetNext, called, forward, stacked⟩
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

/-- Run the checked value-return theorem at the terminator selected by the
registered call fixture's producer. -/
theorem registeredValueReturn :
    let view := callFixtureOutput.regView (language := L)
    ∃ before target start, ∀ (p q next : State) mode,
      q.frame = helper → q.block = target → q.instruction = start →
      StackedInstructionPoint callFixture callFixtureOutput before p q →
      memSem.finite callFixture p →
      callFixture.Return (some ⟨u8, .copy (virtualByte 0)⟩) p next mode →
      ∃ final targetNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
        view.StepOutcome final targetNext mode ∧
        (mode = false → ∃ after, StackedInstructionPoint callFixture callFixtureOutput after next targetNext) := by
  obtain ⟨checked⟩ := buildSSA_renaming callFixtureBuilt
  let source := (callFixture.functions[1]'(by decide)).2.2
  let block := source.blocks[0]'(by decide)
  obtain ⟨locals, graph, target, consumed, suffix, before, lookup, found, interval, _, term⟩ :=
    (checked.program.renamingOf helper source rfl block (.head _)).terminatorInterval
  change TermRenames callFixture helper block.id graph (checked.program.witnessOf helper) before suffix
    (.ret (some ⟨u8, .copy (virtualByte 0)⟩)) target.ending at term
  cases ending : target.ending with
  | ret option =>
    cases option with
    | none => rw [ending] at term; cases term
    | some row =>
      obtain ⟨ty, operand⟩ := row
      rw [ending] at term
      have same : ty = u8 := by obtain ⟨same, _⟩ := term; exact same
      subst ty
      refine ⟨before, target.id, target.body.length - suffix.length, ?_⟩
      intro p q next mode frame label pc point reached step
      exact TermRenames.valueReturn term (buildSSA_wf callFixtureBuilt) lookup (label.symm ▸ found) ending
        (label.symm ▸ interval) pc frame point reached step
  | jump _ | branch _ _ _ | trap _ _ | invalid =>
    rw [ending] at term
    cases term

private def voidCallFixture : Mem :=
  let main : EarlyMemBlock slice0 := ⟨⟨0⟩, [], [⟨origin, .call helper none [] []⟩], ret42, []⟩
  let called : EarlyMemBlock slice0 := ⟨⟨0⟩, [], [], .ret none, []⟩
  { callFixture with
    signatures := [(mainFn, ⟨[], some u8⟩), (helper, ⟨[], none⟩)]
    functions := [(mainFn, [], ⟨⟨0⟩, #[main]⟩), (helper, [], ⟨⟨0⟩, #[called]⟩)]
    storage := [(mainFn, []), (helper, [])]
    mutableLocals := [] }

private def voidCallOutput : Output := (buildSSA voidCallFixture).toOption.getD edgeOutput

private theorem voidCallBuilt : buildSSA voidCallFixture = .ok voidCallOutput := by
  with_unfolding_all rfl

/-- The return with an empty destination list uses the checked terminator
of the retained callee block. -/
theorem registeredImmediateVoidReturn :
    let view := voidCallOutput.regView (language := sliceLanguage slice0)
    ∃ head : SSABlock low, ∀ p q before,
      StackedInstructionPoint voidCallFixture voidCallOutput before p q →
      voidCallFixture.Return none (enterCallee p helper ⟨0⟩ none) (restoredCaller p) false ∧
      view.StepOutcome (enterCallee q helper head.id none) (restoredCaller q) false ∧
      StackedInstructionPoint voidCallFixture voidCallOutput before (restoredCaller p) (restoredCaller q) := by
  obtain ⟨checked⟩ := buildSSA_renaming voidCallBuilt
  let sourceGraph := (voidCallFixture.functions[1]'(by decide)).2.2
  let sourceBlock := sourceGraph.blocks[0]'(by decide)
  obtain ⟨locals, graph, head, _, _, _, _, _, ⟨lookup, headFound⟩, _, segment, term, _⟩ :=
    checked.program.renamingOf helper sourceGraph rfl sourceBlock (.head _)
  cases segment with
  | done =>
    change TermRenames voidCallFixture helper sourceBlock.id graph (checked.program.witnessOf helper)
      ((checked.program.witnessOf helper).entryRho sourceBlock.id) head.body (.ret none) head.ending at term
    have body : head.body = [] := by
      cases h : head.ending with
      | ret value =>
        cases value with
        | none =>
          rw [h] at term
          exact term
        | some _ =>
          rw [h] at term
          exact False.elim term
      | jump _ | branch _ _ _ | trap _ _ | invalid =>
        rw [h] at term
        exact False.elim term
    have mapped : some head.id = (checked.program.witnessOf helper).blockMap sourceBlock.id :=
      eq_of_beq (Array.find?_some (p := fun b : SSABlock low =>
        some b.id == (checked.program.witnessOf helper).blockMap sourceBlock.id) headFound)
    have found : graph.blocks.find? (·.id == head.id) = some head := by
      rw [← mapped] at headFound
      simpa using headFound
    exact ⟨head, fun _ _ _ point => point.immediateVoidReturn lookup found body term⟩

private def progressBlock (hasValue : Bool) : EarlyMemBlock slice0 :=
  ⟨⟨0⟩, [], [], .ret (if hasValue then some ⟨u8, literalByte 42⟩ else none), []⟩

private def progressFixture (hasValue : Bool) : Mem :=
  { edgeInput with
    signatures := [(mainFn, ⟨[], if hasValue then some u8 else none⟩)]
    functions := [(mainFn, [], ⟨⟨0⟩, #[progressBlock hasValue]⟩)]
    storage := [(mainFn, [])]
    layouts := [(mainFn, [])]
    mutableLocals := [] }


private def progressOutput (hasValue : Bool) : Output :=
  (edge.run (progressFixture hasValue)).toOption.getD edgeOutput

private theorem progressBuilt (hasValue : Bool) :
    buildSSA (progressFixture hasValue) = .ok (progressOutput hasValue) := by
  cases hasValue <;> with_unfolding_all rfl

private theorem progressNoStep (hasValue : Bool) (next : State) :
    ¬ memSem.step (progressFixture hasValue) ((progressFixture hasValue).entryState (language := L)) next := by
  intro step
  let source := progressFixture hasValue
  let q := source.entryState (language := L)
  let block := progressBlock hasValue
  have fetched : source.blockAt q = some block := rfl
  have noneAt : block.body[q.instruction]? = none := rfl
  have noRaw (stopped : State) (mode : Bool) (raw : source.StepOutcome q stopped mode) : False := by
    have control := raw.terminatorAt fetched noneAt
    have returned : source.Return (if hasValue then some ⟨u8, literalByte 42⟩ else none)
        q stopped mode := control
    obtain ⟨_, _, _, _, _, callers, _⟩ := returned
    change [] = _ at callers
    cases callers
  have raw : source.Step q next := Memory.execution_step_iff.mp step
  change (if next.resourceExhausted then _ else _) at raw
  split at raw
  · obtain ⟨_, stopped, tick⟩ := raw
    exact noRaw stopped true tick
  · exact noRaw next false raw

private theorem progressOK : ProgramSafe memSem (progressFixture true) := by
  intro q stuck
  obtain ⟨first, initial, path⟩ := stuck.1
  have firstEq := Memory.execution_initial_iff.mp initial
  subst first
  cases path with
  | nil => exact stuck.2.2 (.returned 42 ByteArray.empty) (by
      with_unfolding_all exact Memory.execution_result_iff.mpr rfl)
  | cons tick _ => exact progressNoStep true _ tick

private theorem progressStuck :
    memSem.stuck (progressFixture false) ((progressFixture false).entryState (language := L)) := by
  refine ⟨⟨_, Memory.execution_initial_iff.mpr rfl, .nil _⟩, progressNoStep false, ?_⟩
  intro obs got
  have result := Memory.execution_result_iff.mp got
  change none = some obs at result
  cases result

/-- Both variants are accepted by the registered producer. The void
entry's source execution is stuck even though its renaming checks pass. -/
theorem registeredStuckProgress (hasValue : Bool) :
    ∃ output, edge.run (progressFixture hasValue) = .ok output ∧
      StackedInstructionPoint (progressFixture hasValue) output (CheckEnv.empty (slice := slice0)).rho
        ((progressFixture hasValue).entryState (language := L))
        (output.regView (language := L)).entryState ∧
      (ProgramSafe memSem (progressFixture hasValue) ↔ hasValue = true) := by
  have built := progressBuilt hasValue
  obtain ⟨checked⟩ := buildSSA_renaming built
  letI := L.typeDecidableEq
  have handoff := (Concrete.Memory.checkHandoff_iff (language := L) (progressFixture hasValue)).mp
    (by cases hasValue <;> decide +kernel)
  refine ⟨progressOutput hasValue, built, initialStackedInstructionPoint handoff checked.static
    (checked.entry mainFn (by cases hasValue <;> decide)), ?_⟩
  cases hasValue with
  | false => exact ⟨fun safe => False.elim (safe _ progressStuck), nofun⟩
  | true => exact ⟨fun _ => rfl, fun _ => progressOK⟩

private abbrev progressView := (progressOutput true).regView (language := L)

private def progressHead : State := { progressView.entryState with block := ⟨0⟩, instruction := 0 }

private theorem progressPrologueRaw (next : State) (mode : Bool) :
    progressView.StepOutcome progressView.entryState next mode ↔ mode = false ∧ next = progressHead := by
  with_unfolding_all refine (viewOutcome (rv := progressView) (q := progressView.entryState)
    (n := next) (mode := mode) rfl rfl).trans ?_
  with_unfolding_all
    exact (and_iff_right rfl).trans (emptyJump (m := progressView.metaView) (q := progressView.entryState) rfl rfl)

private theorem progressPrologueOnly {next : State}
    (tick : ssaSem.step (progressOutput true) progressView.entryState next) :
    next = progressHead := by
  have raw := SSA.execution_step_iff.mp tick
  change (if next.resourceExhausted then _ else _) at raw
  split at raw
  · obtain ⟨_, stopped, ran⟩ := raw
    exact Bool.noConfusion ((progressPrologueRaw stopped true).mp ran).1
  · exact ((progressPrologueRaw next false).mp raw).2

private theorem progressPrologueChecked :
    ssaSem.step (progressOutput true) progressView.entryState progressHead := by
  obtain ⟨checked⟩ := buildSSA_renaming (progressBuilt true)
  obtain ⟨next, tick, _, _, _⟩ := entryPrologueStep checked.static
    (checked.entry mainFn (by decide)) progressOK
  have hosted := SSA.execution_step_iff.mpr tick
  exact progressPrologueOnly hosted ▸ hosted

/-- The registered prologue reaches the checked instruction cursor used by
the source-rank and terminator lemmas. -/
theorem registeredEntryCursor :
    ∃ program : CheckedProgramRenaming (progressFixture true) (progressOutput true),
      SegmentPoint (progressFixture true) (progressOutput true) program
        ((progressFixture true).entryState (language := L)) progressHead := by
  obtain ⟨checked⟩ := buildSSA_renaming (progressBuilt true)
  letI := L.typeDecidableEq
  have handoff := (Concrete.Memory.checkHandoff_iff (language := L) (progressFixture true)).mp
    (by decide +kernel)
  obtain ⟨next, raw, aligned⟩ := SegmentPoint.initial handoff checked.static
    (checked.entry mainFn (by decide)) progressOK
  have same := progressPrologueOnly (SSA.execution_step_iff.mpr raw)
  exact ⟨checked.program, same ▸ aligned⟩

private theorem hostedReturnOfRaw {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {memory : Memory lang profile}
    {state : MemoryRegisters language profile} {status bytes}
    (raw : memory.terminalObservation state = some (.returned status bytes)) :
    memory.hostedResult state = some (.returned status bytes) := by
  unfold Memory.hostedResult
  rw [raw]
  rfl

/-- The safe registered control takes one ranked target-only prologue
step, then reflects the source's hosted result. -/
theorem registeredProgressRanked :
    Nonempty (ProgRel memSem ssaSem (progressFixture true) (progressOutput true)) := by
  let src := progressFixture true
  let output := progressOutput true
  let p := src.entryState (language := L)
  let q := progressView.entryState
  let rel := fun s t => s = p ∧ (t = q ∨ t = progressHead)
  let rank := fun (_ : State) (t : State) => if t.block = q.block then 1 else 0
  have initial : ssaSem.initial output q := SSA.execution_initial_iff.mpr rfl
  have finished : ssaSem.result output progressHead (.returned 42 ByteArray.empty) :=
    SSA.execution_result_iff.mpr (by with_unfolding_all rfl)
  have sourceFinished : memSem.result src p (.returned 42 ByteArray.empty) := by
    obtain ⟨_, cursor⟩ := registeredEntryCursor
    have reached : memSem.finite src p := ⟨p, Memory.execution_initial_iff.mpr rfl, .nil _⟩
    have raw := cursor.reflectReturn (source := src) (ssa := output)
      (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
      (buildSSA_wf (progressBuilt true)) (buildSSA_static (progressBuilt true))
      progressOK reached rfl rfl (by with_unfolding_all rfl)
    exact Memory.execution_result_iff.mpr (hostedReturnOfRaw raw)
  refine ⟨{
    related := rel
    sourceRank := fun _ _ => 0
    targetRank := rank
    initial := ?_
    step := ?_
    finish := ?_
    progress := ?_
    runningTrace := ?_ }⟩
  · intro t begins
    have same := SSA.execution_initial_iff.mp begins
    exact ⟨p, Memory.execution_initial_iff.mpr rfl, rfl, .inl same⟩
  · intro s t next _ _ point tick
    rcases point with ⟨same, atStart | atEnd⟩
    · subst s t
      have last := progressPrologueOnly tick
      subst next
      exact .targetOnly ⟨rfl, .inr rfl⟩ (by with_unfolding_all decide)
    · subst t
      exact False.elim (ssaSem.terminal _ _ _ finished _ tick)
  · intro s t obs _ _ point done
    rcases point with ⟨same, atStart | atEnd⟩
    · subst t
      exact False.elim (ssaSem.terminal _ _ _ done _ progressPrologueChecked)
    · subst s t
      have sameObs := Option.some.inj ((SSA.execution_result_iff.mp finished).symm.trans
        (SSA.execution_result_iff.mp done))
      subst obs
      exact ⟨p, .nil _, sourceFinished, by with_unfolding_all rfl⟩
  · intro _ t _ _ point
    rcases point with ⟨_, atStart | atEnd⟩
    · exact .inl ⟨progressHead, atStart.symm ▸ progressPrologueChecked⟩
    · exact .inr ⟨_, atEnd.symm ▸ finished⟩
  · intro s _ next _ ⟨same, _⟩ step _
    subst s
    exact False.elim (progressNoStep true next step)

theorem registeredProgressRefines :
    BehaviorRefinement memSem ssaSem memSem.result ssaSem.result (progressFixture true) (progressOutput true) := by
  obtain ⟨simulation⟩ := registeredProgressRanked
  exact simulation.refines

private def updateBlock (id : BlockId) (edit : SSABlock low → SSABlock low) (output : Output) : Output :=
  { output with functions := AList.update output.functions mainFn fun (locals, graph) =>
      (locals, { graph with blocks := graph.blocks.map fun b => if b.id = id then edit b else b }) }

private def updateInstruction (block : BlockId) (index : Nat) (edit : SSAInst low → SSAInst low) : Output → Output :=
  updateBlock block fun b =>
    { b with body := b.body.modify index fun
        | .located site inst => .located site (edit inst)
        | op => op }

private abbrev virtualFlag : MemoryPlace EarlyTy (.scalar .bool) := ⟨⟨⟨2⟩, []⟩, .virtual⟩

/-- Two distinct, already defined registers of the same type reach the add. -/
private def loadedFixture (residual : Bool) : Mem :=
  let left := bytePlace 0
  let right := bytePlace 1
  let op : MemoryInst low :=
    if residual then checkedAdd left (.copy left) (.copy right)
    else .addWithOverflow .u8 left virtualFlag (.copy left) (.copy right)
  let body : List (LocatedOp (MemoryInst low)) :=
    [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, .bind left (literalByte 1)⟩,
     ⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, .bind right (literalByte 2)⟩,
     ⟨origin, .beginLifetime ⟨2⟩⟩, ⟨origin, op⟩,
     ⟨origin, .endLifetime ⟨1⟩⟩, ⟨origin, .endLifetime ⟨0⟩⟩]
  { edgeInput with
    functions := [(mainFn, [(⟨0⟩, u8), (⟨1⟩, u8), (⟨2⟩, .scalar .bool)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], body, ret42, []⟩]⟩)]
    storage := [(mainFn, [(⟨0⟩, .materialized), (⟨1⟩, .materialized), (⟨2⟩, .virtual)])] }

example : checkBuilt (loadedFixture false) = some (.ok ()) := by with_unfolding_all rfl
example : checkBuilt (loadedFixture true) = some (.ok ()) := by with_unfolding_all rfl
example : checkBuilt (residualInputWith 1 2 true) = some (.ok ()) := by with_unfolding_all rfl

private def wrongRead : Output → Output :=
  updateInstruction ⟨0⟩ 6 fun
    | .addWithOverflow t dst flag (.value left) (.value _) =>
      .addWithOverflow t dst flag (.value left) (.value left)
    | inst => inst

example : checkBuilt (loadedFixture false) wrongRead =
    some (.error ⟨⟨``InstRenames.addWithOverflow, 1⟩, ⟨mainFn, ⟨0⟩, .instruction 5⟩⟩) := by
  with_unfolding_all rfl

private def wrongClass : Output → Output :=
  updateInstruction ⟨0⟩ 1 fun
    | .op (.place _) op args checks addresses => .op (.reg ⟨0⟩) op args checks addresses
    | inst => inst

example : checkBuilt destructureInput wrongClass =
    some (.error ⟨⟨``DestRenames, 1⟩, ⟨mainFn, ⟨0⟩, .instruction 1⟩⟩) := by with_unfolding_all rfl

private def reusedDefinition : Output → Output :=
  updateInstruction ⟨0⟩ 1 fun
    | .call callee (some ⟨ty, .reg reg⟩) args checks =>
      .call callee (some ⟨ty, .reg ⟨reg.id - 1⟩⟩) args checks
    | inst => inst

example : checkBuilt callFixture reusedDefinition =
    some (.error ⟨⟨``Env.AvoidsDefs, 1⟩, ⟨mainFn, ⟨0⟩, .instruction 2⟩⟩) := by with_unfolding_all rfl

private def wrongResultType : Output → Output :=
  updateInstruction ⟨0⟩ 0 fun
    | .call callee (some ⟨_, .reg reg⟩) args checks =>
      .call callee (some ⟨.scalar .bool, .reg ⟨reg.id⟩⟩) args checks
    | inst => inst

example : checkBuilt callFixture wrongResultType =
    some (.error ⟨⟨``CallDestRenames, 1⟩, ⟨mainFn, ⟨0⟩, .instruction 1⟩⟩) := by with_unfolding_all rfl

private def wrongCalleeResult (memory : Mem) : Mem :=
  { memory with signatures := AList.update memory.signatures helper fun signature =>
      { signature with result := some (.scalar .bool) } }

-- Build with the original signature, then change only the callee declaration.
example : checkBuilt callFixture (mutateMemory := wrongCalleeResult) =
    some (.error ⟨⟨``CallResultChecked, 1⟩, ⟨mainFn, ⟨0⟩, .instruction 1⟩⟩) := by
  with_unfolding_all rfl

/-- Both guards have the same lexical origin. Redirecting the second guard
to the first trap preserves that origin and must still fail. -/
private def reusedTrap : Output → Output :=
  updateBlock ⟨2⟩ fun b => match b.ending with
    | .branch test yes no => { b with ending := .branch test { yes with target := ⟨1⟩ } no }
    | _ => b

example : checkBuilt residualInput reusedTrap =
    some (.error ⟨⟨``ResidualGuard, 1⟩, ⟨mainFn, ⟨1⟩, .trap⟩⟩) := by with_unfolding_all rfl

example :
    (checkRenaming residualInput (reusedTrap residualOutput) (producerWitness residualInput)).map (fun _ => ()) =
      .error ⟨⟨``ResidualGuard, 1⟩, ⟨mainFn, ⟨1⟩, .trap⟩⟩ := by
  with_unfolding_all rfl

private def wrongTrapOrigin : Output → Output :=
  updateBlock ⟨3⟩ fun b => match b.ending with
    | .trap kind site => { b with ending := .trap kind { site with operation := ⟨99⟩ } }
    | _ => b

example : checkBuilt residualInput wrongTrapOrigin =
    some (.error ⟨⟨``ResidualGuard, 1⟩, ⟨mainFn, ⟨3⟩, .trap⟩⟩) := by with_unfolding_all rfl

example : checkBuilt residualInput id 0 =
    some (.error ⟨⟨``Concrete.Validation.Checker.tick, 1⟩, ⟨mainFn, ⟨0⟩, .instruction 0⟩⟩) := by with_unfolding_all rfl

end ConcreteChecks.SSARenaming
