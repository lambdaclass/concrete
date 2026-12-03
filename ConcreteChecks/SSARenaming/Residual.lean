import ConcreteChecks.SSARenaming.Execution
import Concrete.Memory.SSARenamingResidual

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)
open Concrete.Memory.ReferenceSSA Concrete.Memory.SSARenaming
open StageInterfaceControls.EntryReentry (profile low L base origin u8)

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

private def openVirtual (q : State) (r : Nat) : State :=
  {q with live := ⟨r⟩ :: q.live}

private def setVirtual (q : State) (r : Nat) (v : EarlyValue) : State :=
  {q with initialized := if q.initialized.contains ⟨r⟩ then q.initialized else ⟨r⟩ :: q.initialized
          virtualValues := (⟨r⟩, v) :: AList.erase q.virtualValues ⟨r⟩}

private def defineVirtual (q : State) (r : Nat) (v : EarlyValue) : State :=
  setVirtual (openVirtual q r) r v

private abbrev bool (b : Bool) : EarlyValue := .scalar (.bool b)
private abbrev overflowSlot (r : Nat) : MemoryPlace EarlyTy (.scalar .bool) :=
  ⟨⟨⟨r⟩, []⟩, .virtual⟩

private theorem virtualWrite {m : Mem} {q : State} {r : Nat} {ty : EarlyTy} {v : EarlyValue}
    (write : m.writeValue (language := L) q (⟨⟨⟨r⟩, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty) v =
      some (setVirtual q r v))
    (valid : m.validPlace q (⟨⟨⟨r⟩, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty) = true)
    (copy : L.operands.isCopy ty = true)
    (load : m.loadValue (setVirtual q r v) (⟨⟨⟨r⟩, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty) = some v) :
    m.Writes q (⟨⟨⟨r⟩, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty) v (setVirtual q r v) :=
  ⟨⟨valid, fun _ => copy⟩, nofun, write, load, nofun⟩

private theorem definingVirtual {m : Mem} {q last : State} {tail vs} {r : Nat} {ty : EarlyTy} {v}
    (fresh : ⟨r⟩ ∉ q.live)
    (cls : m.classAt (language := L) q.frame ⟨r⟩ = some .virtual)
    (write : m.Writes (openVirtual q r) (⟨⟨⟨r⟩, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty)
      v (defineVirtual q r v))
    (rest : VirtualWrites (language := L) m tail vs (defineVirtual q r v) last) :
    VirtualWrites (language := L) m (⟨ty, ⟨⟨⟨r⟩, []⟩, .virtual⟩⟩ :: tail) (v :: vs) q last := by
  refine .cons cls ?_ write rest
  have noLive : q.live.contains ⟨r⟩ = false := by
    simpa using fresh
  simp only [noLive, Bool.false_eq_true, ite_false]
  exact ⟨fresh, .inl ⟨cls, rfl⟩⟩

private theorem virtualAddTick {m : Mem} {q n stored : State} {mode : Bool} {r flag : Nat}
    {lhs rhs : MemoryRead EarlyTy low.literal u8} {x y : Int}
    (disjoint : placesDisjoint (virtualByte r).logical (overflowSlot flag).logical)
    (left : m.readValue (language := L) q lhs = some (byte x, q))
    (right : m.readValue (language := L) q rhs = some (byte y, q))
    (write : VirtualWrites (language := L) m [⟨u8, virtualByte r⟩, ⟨_, overflowSlot flag⟩]
      [byte (wrapping .u8 .add x y), bool (decide (ConcreteSpec.Core.checked .u8 .add x y = .error .overflow))] q stored)
    (fits : m.ParamSpaceFits [⟨u8, virtualByte r⟩, ⟨_, overflowSlot flag⟩] q) :
    m.InstructionStepWith q n false true (.addWithOverflow .u8 (virtualByte r) (overflowSlot flag) lhs rhs) mode ↔
      mode = false ∧ n = stored.advance := by
  constructor
  · rintro ⟨_, _, _, lv, afterLhs, rv, afterReads, a, b, save, hl, hr, ha, hb, hw, rfl⟩
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (left.symm.trans hl))
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (right.symm.trans hr))
    change byte x = byte a at ha
    change byte y = byte b at hb
    cases (CVal.int.inj (CoreValue.scalar.inj ha)).2
    cases (CVal.int.inj (CoreValue.scalar.inj hb)).2
    obtain ⟨hm, eq⟩ := (write.outcome fits).mp hw
    exact ⟨hm, congrArg MemoryRegisters.advance eq⟩
  · rintro ⟨rfl, rfl⟩
    exact ⟨rfl, rfl, disjoint, byte x, q, byte y, q, x, y, stored, left, right, rfl, rfl,
      write.fixed.mpr rfl, rfl⟩

private theorem falseBranchTick {m : Mem} {q n stored : State} {mode : Bool}
    {test : MemoryRead EarlyTy low.literal (.scalar .bool)} {yes no} {values} {block : MemoryBlock low}
    (evaluated : m.readValue (language := L) q test = some (bool false, q))
    (args : m.readOperands no.arguments q = some (values, q))
    (found : m.blockAt {q with block := no.target} = some block)
    (tys : no.arguments.map Sigma.fst = block.params.map Sigma.fst)
    (plan : VirtualWrites (language := L) m block.params values
      {q with block := no.target, instruction := 0} stored)
    (fits : m.ParamSpaceFits block.params {q with block := no.target, instruction := 0}) :
    m.ControlStep q n (.branch test yes no) mode ↔ mode = false ∧ n = stored := by
  constructor
  · rintro ⟨value, afterTest, flag, htest, hflag, vals, read, dest, hread, hdest, _, transfer⟩
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluated.symm.trans htest))
    have noOverflow : false = flag := Option.some.inj hflag
    subst flag
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (args.symm.trans hread))
    cases Option.some.inj (found.symm.trans hdest)
    exact (plan.outcome fits).mp transfer
  · rintro ⟨rfl, rfl⟩
    exact ⟨bool false, q, false, evaluated, rfl, values, q, block, args, found, tys, plan.fixed.mpr rfl⟩

private abbrev rView := residualOutput.regView (language := L)
private def rHead : State := fixturePoint rView.entryState 0 0
private def rSum₁ : State := defineVirtual rHead 0 (byte 3)
private def rFlag₁ : State := defineVirtual rSum₁ 1 (bool false)
private def rGuard₁ : State := rFlag₁.advance
private def rCont₁ : State := defineVirtual (fixturePoint rGuard₁ 2 0) 2 (byte 3)
private def rSum₂ : State := defineVirtual rCont₁ 3 (byte 6)
private def rFlag₂ : State := defineVirtual rSum₂ 4 (bool false)
private def rGuard₂ : State := rFlag₂.advance
private def rCont₂ : State := defineVirtual (fixturePoint rGuard₂ 4 0) 5 (byte 6)
private def rEnd : State := defineVirtual rCont₂ 6 (byte 3)

private theorem rPrologue : ∀ n mode, rView.StepOutcome rView.entryState n mode ↔ mode = false ∧ n = rHead := by
  intro n mode
  with_unfolding_all
    refine (viewOutcome (rv := rView) (q := rView.entryState) (n := n) (mode := mode) rfl rfl).trans ?_
    exact (and_iff_right (by rfl : rView.entryState.instruction = ([] : List (MemoryViewOp low)).length)).trans
      (emptyJump (m := rView.metaView) (q := rView.entryState) rfl rfl)

private theorem rAdd₁ : ∀ n mode, rView.StepOutcome rHead n mode ↔ mode = false ∧ n = rGuard₁ := by
  intro n mode
  with_unfolding_all
    refine (viewOutcome (rv := rView) (q := rHead) (n := n) (mode := mode) rfl rfl).trans ?_
    refine virtualAddTick (q := rHead) (r := 0) (flag := 1) (x := 1) (y := 2) (stored := rFlag₁)
      (.inl (by decide)) rfl rfl ?_ trivial
    exact definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl)
      (definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl) (.nil _))

private theorem rBranch₁ : ∀ n mode, rView.StepOutcome rGuard₁ n mode ↔ mode = false ∧ n = rCont₁ := by
  intro n mode
  with_unfolding_all
    refine (viewOutcome (rv := rView) (q := rGuard₁) (n := n) (mode := mode) rfl rfl).trans ?_
    refine (and_iff_right (by rfl : rGuard₁.instruction = 1)).trans ?_
    refine falseBranchTick (q := rGuard₁) (stored := rCont₁) (values := [byte 3]) rfl rfl rfl rfl ?_ trivial
    exact definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl) (.nil _)

private theorem rAdd₂ : ∀ n mode, rView.StepOutcome rCont₁ n mode ↔ mode = false ∧ n = rGuard₂ := by
  intro n mode
  with_unfolding_all
    refine (viewOutcome (rv := rView) (q := rCont₁) (n := n) (mode := mode) rfl rfl).trans ?_
    refine virtualAddTick (q := rCont₁) (r := 3) (flag := 4) (x := 3) (y := 3) (stored := rFlag₂)
      (.inl (by decide)) rfl rfl ?_ trivial
    exact definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl)
      (definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl) (.nil _))

private theorem rBranch₂ : ∀ n mode, rView.StepOutcome rGuard₂ n mode ↔ mode = false ∧ n = rEnd := by
  intro n mode
  with_unfolding_all
    refine (viewOutcome (rv := rView) (q := rGuard₂) (n := n) (mode := mode) rfl rfl).trans ?_
    refine (and_iff_right (by rfl : rGuard₂.instruction = 1)).trans ?_
    refine falseBranchTick (q := rGuard₂) (stored := rEnd) (values := [byte 6, byte 3]) rfl rfl rfl rfl ?_ trivial
    exact definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl)
      (definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl) (.nil _))

private theorem residualRun : ClosedRun ssaSem residualOutput rView.entryState rEnd (returned 6) := by
  have step₀ := closedTick (s := residualOutput) rfl rfl rPrologue
  have step₁ := closedTick (s := residualOutput) rfl rfl rAdd₁
  have step₂ := closedTick (s := residualOutput) rfl rfl rBranch₁
  have step₃ := closedTick (s := residualOutput) rfl rfl rAdd₂
  have step₄ := closedTick (s := residualOutput) rfl rfl rBranch₂
  exact .next step₀.1 step₀.2 (.next step₁.1 step₁.2 (.next step₂.1 step₂.2
    (.next step₃.1 step₃.2 (.next step₄.1 step₄.2 (.finish (SSA.execution_result_iff.mpr
      (by with_unfolding_all rfl)))))))

private def rSource₀ : State := residualInput.entryState (language := L)
private def rSource₁ : State := (openVirtual rSource₀ 0).advance
private def rSource₂ : State := (setVirtual rSource₁ 0 (byte 3)).advance
private def rSource₃ : State := (openVirtual rSource₂ 1).advance
private def rSourceEnd : State := (setVirtual rSource₃ 1 (byte 6)).advance

private theorem residualSource : Steps (memSem.step residualInput)
    (residualInput.entryState (language := L)) rSourceEnd := by
  have firstLifetime : memSem.step residualInput rSource₀ rSource₁ := by
    apply Memory.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, rfl, openVirtual rSource₀ 0, ⟨by decide, .inl ⟨rfl, rfl⟩⟩, rfl⟩
  have firstAdd : memSem.step residualInput rSource₁ rSource₂ := by
    apply Memory.execution_step_iff.mpr
    with_unfolding_all
      refine ⟨_, rfl, residual_step (memory := residualInput) (p := rSource₁)
        (afterReads := rSource₁) (stored := setVirtual rSource₁ 0 (byte 3))
        (x := 1) (y := 2) rfl ?_ ⟨_, .head _, rfl⟩ (by decide) rfl
        (virtualWrite rfl rfl rfl rfl)⟩
      exact fun check member _ => List.mem_singleton.mp member ▸ ⟨rfl, rfl⟩
  have secondLifetime : memSem.step residualInput rSource₂ rSource₃ := by
    apply Memory.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, rfl, openVirtual rSource₂ 1, ⟨by decide, .inl ⟨rfl, rfl⟩⟩, rfl⟩
  have secondAdd : memSem.step residualInput rSource₃ rSourceEnd := by
    apply Memory.execution_step_iff.mpr
    with_unfolding_all
      refine ⟨_, rfl, residual_step (memory := residualInput) (p := rSource₃)
        (afterReads := rSource₃) (stored := setVirtual rSource₃ 1 (byte 6))
        (x := 3) (y := 3) rfl ?_ ⟨_, .head _, rfl⟩ (by decide) rfl
        (virtualWrite rfl rfl rfl rfl)⟩
      exact fun check member _ => List.mem_singleton.mp member ▸ ⟨rfl, rfl⟩
  exact .cons firstLifetime (.cons firstAdd (.cons secondLifetime (.cons secondAdd (.nil _))))

theorem residualRefines : Refinement residualInput residualOutput :=
  closedFixture residualSource (by with_unfolding_all rfl) residualRun (by with_unfolding_all rfl) rfl


end ConcreteChecks.SSARenaming
