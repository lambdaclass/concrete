import ConcreteChecks.KernelRefl
import ConcreteChecks.SSARenaming.FiniteRun
import ConcreteChecks.StageInterfaces.Memory.EntryReentry
import Concrete.Memory.ReferenceSSAValidation

namespace StageInterfaceControls.ConsumedCarryStop

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA
open ConcreteChecks.SSARenaming (ClosedRun closedZeroOrVirtualBegin closedLifetimeEnd closedOrdinaryOperation)
open StageInterfaceControls.EntryReentry (base origin)

private abbrev L := sliceLanguage slice0
private abbrev low := EarlyLowering slice0
private abbrev P : Profile := ⟨.llvm, .x86_64Linux, 32, 4096, 1000000⟩
private abbrev u8 := EarlyTy.scalar (.int .u8)
private def decl : DeclId := ⟨base.entry.module, ⟨"Token"⟩⟩
private abbrev token := EarlyTy.nominal decl
private def holder (storage : StorageClass) : MemoryPlace EarlyTy token := ⟨⟨⟨0⟩, []⟩, storage⟩
private def sum : MemoryPlace EarlyTy u8 := ⟨⟨⟨1⟩, []⟩, .virtual⟩
private def unit : MemoryPlace EarlyTy (.scalar .unit) := ⟨⟨⟨2⟩, []⟩, .virtual⟩

private def makeToken (storage : StorageClass) : MemoryInst low :=
  .op (opcode := .named ⟨"constructEmpty"⟩) (types := []) (holder storage) () .nil [] []

private def takeToken (storage : StorageClass) : MemoryInst low :=
  .op (opcode := .named ⟨"destructureEmpty"⟩) unit ()
    (.cons (.move (holder storage)) .nil) [] []

private def checkedSum : MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) sum ()
    (.cons (.literal ⟨[20]⟩) (.cons (.literal ⟨[22]⟩) .nil)) [⟨0, .overflow, .residual⟩] []

private def inputWith (storage : StorageClass) (retain : Bool) : EarlyMem slice0 P :=
  let consume := [⟨origin, .beginLifetime ⟨2⟩⟩, ⟨origin, takeToken storage⟩, ⟨origin, .endLifetime ⟨2⟩⟩]
  let checked := [⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, checkedSum⟩]
  let body : EarlyMemBlock slice0 :=
    ⟨⟨0⟩, [], [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, makeToken storage⟩] ++
      (if retain then checked ++ consume else consume ++ checked), .trap .abort origin, []⟩
  {project := base.project, entry := base.entry, signatures := [(base.entry, ⟨[], some u8⟩)],
   functions := [(base.entry, [(⟨0⟩, token), (⟨1⟩, u8), (⟨2⟩, .scalar .unit)], ⟨⟨0⟩, #[body]⟩)],
   storage := [(base.entry, [(⟨0⟩, storage), (⟨1⟩, .virtual), (⟨2⟩, .virtual)])],
   layouts := [(base.entry, if storage == .materialized then [(⟨0⟩, .scalar 0 1)] else [])],
   declarations := [(decl, ⟨decl.name, false, []⟩)]}

private abbrev input := inputWith .materialized false
private abbrev retainedInput := inputWith .virtual true

private def passes : Passes slice0 P :=
  {ConcreteChecks.StageInterfaces.D5Core.corePasses slice0 P with
    buildSSA := buildSSAWithWork, buildBIR := Concrete.BIR.Build.build}

private abbrev route := registry passes

private def lowered := Register.lowerFunctions input.storage input.functions

private theorem loweredOk : lowered.toOption.isSome = true := by decide +kernel

private def ssa := Register.candidate input (lowered.toOption.get loweredOk)

private def guardArguments (out : Register.EarlySSA slice0 P) : List (List EarlyTy) :=
  out.functions.flatMap fun (_, _, graph) =>
    graph.blocks.toList.filterMap fun block =>
      match block.ending with
      | .branch _ _ cont => some (cont.arguments.map Sigma.fst)
      | _ => none

private def moveLoadRegisters (out : Register.EarlySSA slice0 P) : List Nat :=
  out.functions.flatMap fun (_, _, graph) =>
    graph.blocks.toList.flatMap fun block =>
      block.body.filterMap fun op =>
        match op with
        | .synthetic _ (.load .move reg _) => some reg.id
        | _ => none

set_option maxRecDepth 8000 in
set_option maxHeartbeats 4000000 in
/-- The stored token is moved through a temporary before checked addition.
The guard passes only the Copy result onward. -/
theorem consumedBeforeGuard :
    route.buildSSA.inputInvariant input ∧
    (∃ remaining, route.buildSSA.run input = .ok (ssa, remaining)) ∧
    moveLoadRegisters ssa = [0] ∧ guardArguments ssa = [[u8]] ∧
    (Concrete.BIR.Build.build ssa).isOk = true := by
  letI := L.typeDecidableEq
  have built : buildSSA input = .ok ssa :=
    buildSSA_eq_candidate (except_eq_ok_get lowered loweredOk) (by kernel_rfl)
  exact ⟨(Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel),
    buildSSA_withWork built, by kernel_rfl, by kernel_rfl, by kernel_rfl⟩

set_option maxRecDepth 8000 in
set_option maxHeartbeats 4000000 in
/-- The former promotion domain carried the virtual token through the guard.
The registered admission now rejects this same input before lowering. -/
theorem retainedTokenRefused :
    route.buildSSA.run retainedInput = .error promotionRefusal ∧
    (buildSSAImage retainedInput).toOption.map (guardArguments ∘ Prod.fst) = some [[u8, token]] := by
  exact ⟨by kernel_rfl, by kernel_rfl⟩

private abbrev sourceExecution := Memory.Execution (language := L) (lang := low) (profile := P)
private abbrev targetExecution := BIR.Execution (language := L) (lang := low) (profile := P)

private theorem targetTick {out : Register.EarlySSA slice0 P} {q next : MemoryRegisters L P}
    (outcome : RegView.StepOutcome (language := L) (lang := low) (out.regView (language := L)) q next false)
    (running : q.resourceExhausted = false) (continued : next.resourceExhausted = false) :
    (SSA.Execution (language := L)).step out q next :=
  SSA.execution_step_iff.mpr (by simpa only [RegView.Step, running, continued, Bool.false_eq_true,
    ite_false] using outcome)

-- Reduce the closed side before inferring semantic successors. This keeps
-- successive steps from accumulating expanded copies of earlier states.
open Lean Meta Elab Tactic in
local elab "fixtureRfl" : tactic => withMainContext do
  let goal ← getMainGoal
  let some (_, lhs, rhs) ← matchEq? (← instantiateMVars (← goal.getType))
    | throwError "expected an equality"
  let (closed, other) := if lhs.hasMVar then (rhs, lhs) else (lhs, rhs)
  unless !closed.hasMVar do throwError "expected a closed side"
  let value ← whnf closed
  unless ← withAssignableSyntheticOpaque (isDefEq other value) do
    throwError "fixture equality failed"
  goal.assign (← mkEqRefl value)
  replaceMainGoal []

local macro "fixtureBegin" : tactic =>
  `(tactic| (refine ⟨by decide, ?_⟩
             first
             | (apply Or.inl; constructor <;> fixtureRfl)
             | (apply Or.inr
                refine ⟨rfl, _, rfl, ?_⟩
                apply Or.inl
                constructor <;> fixtureRfl)))

local macro "fixtureWrite" : tactic =>
  `(tactic| (refine ⟨⟨rfl, ?_⟩, ?_, ?_, ?_⟩
             · intro h; first | rfl | contradiction
             · intro h; first | exact ⟨_, rfl, by decide⟩ | contradiction
             · fixtureRfl
             · refine ⟨rfl, ?_⟩
               intro h; first | exact .inl rfl | contradiction))

local macro "fixtureParam" : tactic =>
  `(tactic| (refine .cons (started := ?_) (stored := ?_) ?_ ?_ ?_
             rotate_left 2
             · first | fixtureRfl | fixtureBegin
             · fixtureWrite))

local macro "fixtureParams" : tactic =>
  `(tactic| (repeat fixtureParam
             refine Memory.WriteParams.nil _))

local macro "fixtureOperation" : tactic =>
  `(tactic| (refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
             rotate_left 7
             · fixtureRfl
             · fixtureRfl
             · fixtureRfl
             · refine ⟨?_, ?_, ?_, ?_⟩ <;> fixtureRfl
             · fixtureRfl
             · first | fixtureWrite | fixtureParams
             · fixtureRfl))

local macro "fixtureLifetimeStart" : tactic =>
  `(tactic| (refine ⟨?_, ?_, ?_⟩
             rotate_left
             · fixtureBegin
             · fixtureRfl))

local macro "fixtureLifetimeEnd" : tactic =>
  `(tactic| (refine ⟨?_, ?_, ?_⟩
             rotate_left
             · refine ⟨⟨by decide, rfl⟩, Or.inl ⟨rfl, ?_⟩⟩
               fixtureRfl
             · fixtureRfl))

private abbrev sourceBlock : EarlyMemBlock slice0 := (input.functions[0]'(by decide)).2.2.blocks[0]

local macro "sourceInstruction" rule:ident instruction:tactic : tactic =>
  `(tactic| (refine ClosedRun.prepend (next := ?_) ?_ ?_
             rotate_left
             · apply ($rule (memory := input) (block := sourceBlock) (origin := origin)
                 (by fixtureRfl) (by fixtureRfl) (by fixtureRfl))
               case tick => $instruction:tactic
               case continued => fixtureRfl
               all_goals first
               | (intro layout lookup; cases lookup <;> rfl)
               | (intro _ _ _ _; rfl)))

private abbrev view := ssa.regView (language := L)

local macro "targetInstruction" instruction:tactic : tactic =>
  `(tactic| (refine ConcreteSpec.Transition.Steps.cons (b := ?_) (targetTick (out := ssa) ?_ ?_ ?_) ?_
             rotate_left
             · refine ⟨_, _, rfl, rfl, ?_⟩
               $instruction:tactic
             · fixtureRfl
             · fixtureRfl))

local macro "fixtureTransfer" : tactic =>
  `(tactic| (refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
             rotate_left 3
             · fixtureRfl
             · fixtureRfl
             · fixtureRfl
             · fixtureParams))

local macro "fixtureJump" : tactic =>
  `(tactic| (refine ⟨rfl, ?_⟩
             fixtureTransfer))

local macro "fixtureMoveLoad" : tactic =>
  `(tactic| (refine ⟨?_, ?_, ?_, ?_, ?_, ?_⟩
             rotate_left 3
             · fixtureRfl
             · fixtureParams
             · fixtureRfl))

local macro "fixtureAdd" : tactic =>
  `(tactic| (refine ⟨rfl, rfl, by decide, ?_, ?_, ?_, ?_, 20, 22, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
             rotate_left 5
             · fixtureRfl
             · fixtureRfl
             · fixtureRfl
             · fixtureRfl
             · fixtureParams
             · fixtureRfl))

local macro "fixtureBranch" : tactic =>
  `(tactic| (refine ⟨rfl, ?_, ?_, ?_, ?_, ?_, ?_⟩
             rotate_left 3
             · fixtureRfl
             · fixtureRfl
             · fixtureTransfer))

private def abortSite := runtimeSite input.project origin
private theorem abortSiteOk : abortSite.isSome = true := by kernel_rfl
private def abortObservation : ConcreteSpec.Transition.Observation :=
  .trapped 134 .abort (abortSite.get abortSiteOk)
    (trapDiagnostic input.project .abort origin.operation origin.lexical)

set_option maxRecDepth 10000 in
set_option maxHeartbeats 6000000 in
private theorem sourceClosedRun :
    ∃ last, ClosedRun sourceExecution input (input.entryState (language := L)) last abortObservation := by
  with_unfolding_all
    sourceInstruction closedZeroOrVirtualBegin fixtureLifetimeStart
    sourceInstruction closedOrdinaryOperation fixtureOperation
    sourceInstruction closedZeroOrVirtualBegin fixtureLifetimeStart
    sourceInstruction closedOrdinaryOperation fixtureOperation
    sourceInstruction closedLifetimeEnd fixtureLifetimeEnd
    sourceInstruction closedZeroOrVirtualBegin fixtureLifetimeStart
    sourceInstruction closedOrdinaryOperation fixtureOperation
    refine ⟨_, ClosedRun.finish ?_⟩
    apply Memory.execution_result_iff.mpr
    fixtureRfl

theorem consumedSourceRun :
    ProgramSafe sourceExecution input ∧ sourceExecution.observes input abortObservation := by
  obtain ⟨last, run⟩ := sourceClosedRun
  obtain ⟨path, result⟩ := run.steps
  exact ⟨run.safe (fun _ => Memory.execution_initial_iff.mp),
    ⟨last, ⟨_, Memory.execution_initial_iff.mpr rfl, path⟩, result⟩⟩

set_option maxRecDepth 10000 in
set_option maxHeartbeats 6000000 in
private theorem ssaAborts : (SSA.Execution (language := L)).observes ssa abortObservation := by
  with_unfolding_all
    refine ⟨?_, ⟨view.entryState, rfl, ?_⟩, ?_⟩
    rotate_left
    · targetInstruction fixtureJump
      targetInstruction fixtureLifetimeStart
      targetInstruction fixtureOperation
      targetInstruction fixtureMoveLoad
      targetInstruction fixtureOperation
      targetInstruction fixtureAdd
      targetInstruction fixtureBranch
      refine ConcreteSpec.Transition.Steps.nil _
    · apply SSA.execution_result_iff.mpr
      kernel_rfl

private theorem observesBuiltBIR {out : Register.EarlySSA slice0 P} {remaining : Nat}
    {binary : BIR low P} {observation : ConcreteSpec.Transition.Observation}
    (built : route.buildBIR.run (out, remaining) = .ok binary)
    (seen : (SSA.Execution (language := L)).observes out observation) :
    targetExecution.observes binary observation := by
  change Concrete.BIR.Build.build out = .ok binary at built
  let observes (rv : RegView low P) := (registerExecution (language := L)).observes rv observation
  exact Eq.mp (congrArg observes (Concrete.BIR.Build.build_regView_eq (language := L) built)) seen

theorem targetFollowsSource :
    ∃ out : BIR low P, ∃ remaining, route.buildSSA.run input = .ok (ssa, remaining) ∧
      route.buildBIR.run (ssa, remaining) = .ok out ∧
      sourceExecution.observes input abortObservation ∧ targetExecution.observes out abortObservation := by
  obtain ⟨remaining, handed⟩ := consumedBeforeGuard.2.1
  -- The registered BIR edge reads only the carrier; stated for an abstract carrier so that
  -- unification never evaluates the build.
  have runs : ∀ carrier : Register.EarlySSA slice0 P × Nat,
      route.buildBIR.run carrier = Concrete.BIR.Build.build carrier.1 := fun _ => rfl
  have ok : (Concrete.BIR.Build.build ssa).toOption.isSome = true := by kernel_rfl
  have built : route.buildBIR.run (ssa, remaining) =
      .ok ((Concrete.BIR.Build.build ssa).toOption.get ok) :=
    (runs (ssa, remaining)).trans (except_eq_ok_get (Concrete.BIR.Build.build ssa) ok)
  generalize (Concrete.BIR.Build.build ssa).toOption.get ok = out at built
  exact ⟨out, remaining, handed, built, consumedSourceRun.2,
    observesBuiltBIR (out := ssa) (binary := out) (observation := abortObservation) built ssaAborts⟩

end StageInterfaceControls.ConsumedCarryStop
