import Concrete.SourcePreparationProof

namespace ConcreteChecks.StageInterfaces.Frontend.SourceExecution

open ConcreteSpec
open ConcreteSpec.StageInterface
open ConcreteSpec.StageInterface.SurfacePreparation
open ConcreteSpec.Surface0 (Span)

private def leftPlus : Span := ⟨27, 28, 1, 28, ⟨0⟩⟩
private def rightPlus : Span := ⟨37, 38, 1, 38, ⟨0⟩⟩
private def outerPlus : Span := ⟨30, 31, 1, 31, ⟨0⟩⟩

-- return (255 + 1) + (254 + 2); both inner additions trap at distinct operators.
private def twoTraps : Surface0.Program :=
  ⟨"main", leftPlus,
    [.ret (.add (.add (.integer 255 none leftPlus) (.integer 1 none leftPlus) leftPlus)
      (.add (.integer 254 none rightPlus) (.integer 2 none rightPlus) rightPlus) outerPlus)
      outerPlus], outerPlus⟩

-- return 255 + 1;
private def oneTrap : Surface0.Program :=
  ⟨"main", leftPlus,
    [.ret (.add (.integer 255 none leftPlus) (.integer 1 none leftPlus) leftPlus) leftPlus],
    leftPlus⟩

private abbrev Preparation := Surface0.Program → Purpose → Except RefusalCause EarlyProgram

private def swapOperandEvaluation : Preparation := fun ast purpose =>
  (prepareSurface0 ast purpose).map fun p =>
    match p.bindings with
    | left :: right :: rest => { p with bindings := right :: left :: rest }
    | _ => p

private def dropCheckedAdd : Preparation := fun ast purpose =>
  (prepareSurface0 ast purpose).map fun p =>
    { p with bindings := p.bindings.map fun b => match b.statement.e with
        | .atom _ => b
        | .add lhs _ => ⟨⟨b.statement.x, .atom lhs⟩, b.operationSpan, b.declarationSpan, (), b.name⟩ }

private def PreservesLocated (prepare : Preparation) : Prop :=
  ∀ ast purpose p, prepare ast purpose = .ok p → Slice0Source.run ast = runLocated p

private def PreservesOutcome (prepare : Preparation) : Prop :=
  ∀ ast purpose p, prepare ast purpose = .ok p →
    let core := Slice0.toCore p.eraseLocations
    Slice0Source.outcome (Slice0Source.run ast) = run core (core.body.length + 1)

theorem pristineLocated : PreservesLocated (fun ast purpose => prepareSurface0 ast purpose) :=
  fun ast purpose _ h => prepareSurface0_preservesLocated ast purpose h

theorem pristineOutcome : PreservesOutcome (fun ast purpose => prepareSurface0 ast purpose) :=
  fun ast purpose _ h => prepareSurface0_preservesExecution ast purpose h

-- Both prepared programs still trap. Only the located theorem distinguishes
-- the order mutation, since the two operations report the same trap kind.
theorem swappedOperandsRejected : ¬ PreservesLocated swapOperandEvaluation := by
  intro preserves
  have same := preserves twoTraps .eligibility _ rfl
  change Except.error (Slice0Source.Fault.trap .arithmeticOverflow leftPlus) =
    Except.error (Slice0Source.Fault.trap .arithmeticOverflow rightPlus) at same
  have different : (Except.error (Slice0Source.Fault.trap .arithmeticOverflow leftPlus) :
      Except Slice0Source.Fault Int) ≠ .error (.trap .arithmeticOverflow rightPlus) := by decide +kernel
  exact different same

theorem droppedCheckedAddRejected : ¬ PreservesOutcome dropCheckedAdd := by
  intro preserves
  have same := preserves oneTrap .admission _ rfl
  change Outcome.trap .arithmeticOverflow = Outcome.exit 255 at same
  cases same

end ConcreteChecks.StageInterfaces.Frontend.SourceExecution
