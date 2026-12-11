import ConcreteChecks.KernelRefl
import Concrete.Memory.ReferenceSSAValidation
import Concrete.Validation.RegisterFormation
import ConcreteChecks.StageInterfaces.Memory.EntryReentrySource
import ConcreteChecks.StageInterfaces.D5Core
import Concrete.BIR.Build
import ConcreteChecks.StageInterfaces.Refusals

open Concrete Concrete.Memory Concrete.Interfaces Concrete.Contracts ConcreteSpec.Transition ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA
set_option maxRecDepth 8000
namespace StageInterfaceControls.EntryReentry

def referencePasses : Passes slice0 profile :=
  { ConcreteChecks.StageInterfaces.D5Core.corePasses slice0 profile with
    buildSSA := ReferenceSSA.buildSSAWithWork
    buildBIR := Concrete.BIR.Build.build }

private def registerOutput : Interfaces.SSA low profile :=
  let jump n : ReferenceSSA.Register.EarlySSATerm slice0 := .jump ⟨⟨n⟩, []⟩
  let result : ReferenceSSA.Register.EarlySSATerm slice0 := .ret (some ⟨u8, .literal ⟨[42]⟩⟩)
  let dead (trap cont : Nat) ending : List (SSABlock low) :=
    [⟨⟨1⟩, [], [.located origin (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩)
        (.literal ⟨[1]⟩) (.literal ⟨[2]⟩))],
      .branch (.value ⟨1⟩) ⟨⟨trap⟩, []⟩ ⟨⟨cont⟩, [⟨u8, .value ⟨0⟩⟩]⟩, [origin]⟩,
      ⟨⟨trap⟩, [], [], .trap .overflow origin, []⟩,
      ⟨⟨cont⟩, [⟨u8, ⟨2⟩⟩], [], ending, []⟩]
  let main : List (SSABlock low) := [⟨⟨4⟩, [], [], jump 0, []⟩,
    ⟨⟨0⟩, [], [.located origin (.call helper none [⟨uT, .literal uLit⟩] [])], result, []⟩]
  let callee : List (SSABlock low) := [
    ⟨⟨5⟩, [⟨uT, ⟨3⟩⟩], [.synthetic (.entryPrologue helper)
      (.transfer [⟨uT, p.logical⟩] [⟨uT, .value ⟨3⟩⟩])], jump 0, []⟩,
    ⟨⟨0⟩, [], [], jump 2, []⟩,
    ⟨⟨2⟩, [], [.synthetic (.jumpEdge helper ⟨0⟩ ⟨0⟩)
      (.transfer [⟨uT, p.logical⟩] [⟨uT, .literal uLit⟩])], jump 0, []⟩]
  ReferenceSSA.Register.candidate src [(base.entry, [], ⟨⟨4⟩, (main ++ dead 2 3 result).toArray⟩),
    (helper, [(⟨0⟩, uT)], ⟨⟨5⟩, (callee ++ dead 3 4 (.ret none)).toArray⟩)]

/-- The real producer uses a distinct call entry and sends the source backedge to the
body head. Both the prologue and the backedge transfer parameters as a group. -/
theorem register_entry_reentry :
    Prod.fst <$> (registry referencePasses).buildSSA.run src = .ok registerOutput ∧
      registerOutput.WF (language := L) := by
  have lowered : Register.lowerFunctions src.storage src.functions = .ok registerOutput.functions := by
    kernel_rfl
  have accepted : (buildSSA src).isOk = true := by decide +kernel
  have produced := buildSSA_eq_candidate (memory := src)
    (functions := registerOutput.functions) lowered accepted
  exact ⟨produced, buildSSA_wf produced⟩

private def withCallCheck (check : OperationCheck) : EarlyMem slice0 profile :=
  { src with functions := List.map (fun (fn, locals, graph) =>
      let blocks := graph.blocks.map fun block =>
        let body := block.body.map fun op =>
          match op.instruction with
          | .call callee dst args _ => {op with instruction := .call callee dst args [check]}
          | _ => op
        {block with body}
      (fn, locals, {graph with blocks})) src.functions }


/-- The input passes Memory formation, and the producer refuses its residual call check. -/
theorem register_residual_call_refused :
    (withCallCheck residual).HandoffWF (language := L) ∧
    (registry referencePasses).buildSSA.run (withCallCheck residual) = .error residualCheckRefusal := by
  letI := L.typeDecidableEq
  exact ⟨(Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel),
    by with_unfolding_all rfl⟩

private def discharged : OperationCheck := { residual with disposition := .discharged }

theorem register_discharged_call_retained :
    ∃ ssa, (registry referencePasses).buildSSA.run (withCallCheck discharged) = .ok ssa ∧
      (ssa.1.functions.flatMap (fun (_, _, graph) => graph.blocks.toList.flatMap Block.body)).any
        (fun op => match op with
          | .located _ (.call _ _ _ checks) => decide (checks = [discharged])
          | _ => false) = true := by
  let output := (registry referencePasses).buildSSA.run (withCallCheck discharged)
  let retained (ssa : Interfaces.SSA low profile × Nat) :=
    let ssa := ssa.1
    (ssa.functions.flatMap (fun (_, _, graph) => graph.blocks.toList.flatMap Block.body)).any
      (fun op => match op with
        | .located _ (.call _ _ _ checks) => decide (checks = [discharged])
        | _ => false)
  have checked : (match output with | .ok ssa => retained ssa | .error _ => false) = true :=
    by decide +kernel
  generalize produced : output = verdict at checked
  cases verdict with
  | error => contradiction
  | ok ssa => exact ⟨ssa, produced, checked⟩

private def withDeadOperation (op : MemoryInst low) : EarlyMem slice0 profile :=
  let dead := { m1 with body := [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, op⟩] }
  { src with functions := [(base.entry, [(⟨0⟩, u8)], ⟨⟨0⟩, #[m0, dead]⟩),
      (helper, [(⟨0⟩, uT), (⟨1⟩, u8)], hg)] }

private def deadArithmetic (opcode : ArithOp) (checks : List OperationCheck) : MemoryInst low :=
  .op (opcode := .arithmetic (.plain opcode)) (types := [u8, u8])
    (⟨⟨⟨0⟩, []⟩, .virtual⟩ : MemoryPlace EarlyTy u8) ()
    (.cons (.literal ⟨[2]⟩) (.cons (.literal ⟨[1]⟩) .nil)) checks []

private abbrev residualRule : StageFailure := .invalidInput ⟨``Memory.SSAResidualChecksSupported, 1⟩

private theorem registeredResidualRefusal (input : EarlyMem slice0 profile) :
    (registry referencePasses).buildSSA.refusal input residualRule ↔
      input.SSAResidualChecksSupported = false := by
  exact (StageInterfaceControls.buildSSA_invalidInput_iff referencePasses input _).trans
    (by simp)

/-- The same registry that emits the exact invalid-input rule admits it only
for unsupported lists of residual checks. -/
theorem register_residual_refusal_exact :
    let edge := (registry referencePasses).buildSSA
    let cases := [
      (withCallCheck residual, withCallCheck discharged),
      (withDeadOperation (deadArithmetic .add [{residual with discriminator := 1}]),
       withDeadOperation (deadArithmetic .add [{discharged with discriminator := 1}])),
      (withDeadOperation (deadArithmetic .sub [residual]),
       withDeadOperation (deadArithmetic .sub [discharged])),
      (withDeadOperation (deadArithmetic .add [residual, {residual with discriminator := 1}]),
       withDeadOperation (deadArithmetic .add [residual, {discharged with discriminator := 1}]))]
    ∀ fixture ∈ cases,
      edge.run fixture.1 = .error residualRule ∧ edge.refusal fixture.1 residualRule ∧
        (edge.run fixture.2).isOk = true ∧ ¬ edge.refusal fixture.2 residualRule := by
  intro edge fixtures fixture member
  simp only [fixtures, List.mem_cons, List.not_mem_nil, or_false] at member
  rcases member with rfl | rfl | rfl | rfl <;>
    refine ⟨by with_unfolding_all rfl, (registeredResidualRefusal _).mpr (by decide +kernel),
      by decide +kernel, ?_⟩ <;>
    rw [registeredResidualRefusal] <;> decide +kernel

end StageInterfaceControls.EntryReentry
