import Concrete.Memory.SSARenamingSim.Call
import ConcreteChecks.SSARenaming.Registered
import Concrete.Memory.SSARenamingCheck.Program

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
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
  let call : MemoryInst low := .call helper (some ⟨u8, virtualByte 0⟩) [] []
  let main : EarlyMemBlock slice0 := ⟨⟨0⟩, [],
    [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, call⟩, ⟨origin, call⟩], ret42, []⟩
  let called : EarlyMemBlock slice0 := ⟨⟨0⟩, [], [], ret42, []⟩
  { residualInput with
    signatures := [(mainFn, ⟨[], some u8⟩), (helper, ⟨[], some u8⟩)]
    functions := [(mainFn, [(⟨0⟩, u8)], ⟨⟨0⟩, #[main]⟩), (helper, [], ⟨⟨0⟩, #[called]⟩)]
    storage := [(mainFn, [(⟨0⟩, .virtual)]), (helper, [])]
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

/-- Instantiate the local parameterless call simulation on the retained
result case from the checked producer. -/
theorem registeredParameterlessCall :
    let view := callFixtureOutput.regView (language := sliceLanguage slice0)
    let registerBase := SSA.baseOf (language := sliceLanguage slice0) callFixtureOutput mainFn
    let destination := some (⟨u8, virtualByte 0⟩ : Sigma (MemoryPlace EarlyTy))
    ∃ before after targetBlock start targetDest, ∃ calleeWitness : RenamingWitness EarlyTy low.literal,
      CallDestRenames (language := sliceLanguage slice0) before destination targetDest after ∧
      ∀ p q next, q.frame = mainFn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint callFixture callFixtureOutput before p q →
        callFixture.InstructionStep p next false (.call helper destination [] []) false →
        ∃ entered targetNext, view.StepOutcome q entered false ∧ view.StepOutcome entered targetNext false ∧
          next.callers.head? = some ⟨p.advance.toMemoryFrame, destination⟩ ∧
          targetNext.callers.head? = some ⟨q.advance.toMemoryFrame,
            targetDest.map (fun d => ⟨d.1, decodeDest registerBase d.2⟩)⟩ ∧
          StackedInstructionPoint callFixture callFixtureOutput
            (calleeWitness.entryRho next.block) next targetNext := by
  let graph := (callFixture.functions[0]'(by decide)).2.2
  let block := graph.blocks[0]'(by decide)
  obtain ⟨checked⟩ := buildSSA_renaming callFixtureBuilt
  have evidence := checked.instruction (fn := mainFn) (graph := graph) (block := block)
    (idx := 1) (inst := ⟨origin, .call helper (some ⟨u8, virtualByte 0⟩) [] []⟩)
    rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored =>
    obtain ⟨before, after, targetBlock, start, dest, destination, simulate⟩ :=
      stored.parameterlessCall (checked.entry helper (by decide)) (buildSSA_wf callFixtureBuilt)
    exact ⟨before, after, targetBlock, start, dest, checked.program.witnessOf helper, destination, simulate⟩
  | residual rename _ =>
    obtain ⟨_, _, _, _, _, impossible, _, _, _⟩ := rename.operands
    cases impossible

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
