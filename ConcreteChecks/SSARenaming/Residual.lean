import ConcreteChecks.KernelRefl
import ConcreteChecks.SSARenaming.Execution
import Concrete.Memory.SSARenamingSim.Program

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ConcreteSpec.Transition (Steps)
open Concrete.Memory.ReferenceSSA Concrete.Memory.SSARenaming
open Concrete.Memory.SSARenamingCheck (CheckedProgramRenaming)
open StageInterfaceControls.EntryReentry (profile low L base origin u8)

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

private def loweredOutput (m : Mem)
    (lowered : (Register.lowerFunctions m.storage m.functions).toOption.isSome = true) : Output :=
  Register.candidate m ((Register.lowerFunctions m.storage m.functions).toOption.get lowered)

private theorem loweredOutputBuilt (m : Mem)
    (lowered : (Register.lowerFunctions m.storage m.functions).toOption.isSome = true)
    (accepted : (buildSSA m).isOk = true) :
    buildSSA m = .ok (loweredOutput m lowered) :=
  buildSSA_eq_candidate (memory := m)
    (except_eq_ok_get (Register.lowerFunctions m.storage m.functions) lowered) accepted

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

/-- The registered residual-add output has a closed run returning 6. -/
theorem residualRun :
    ∃ output last, buildSSA residualInput = .ok output ∧
      ClosedRun ssaSem output (output.regView (language := L)).entryState last (returned 6) := by
  refine ⟨residualOutput, rEnd, residualBuilt.1, ?_⟩
  have step₀ := closedTick (s := residualOutput) rfl rfl rPrologue
  have step₁ := closedTick (s := residualOutput) rfl rfl rAdd₁
  have step₂ := closedTick (s := residualOutput) rfl rfl rBranch₁
  have step₃ := closedTick (s := residualOutput) rfl rfl rAdd₂
  have step₄ := closedTick (s := residualOutput) rfl rfl rBranch₂
  exact .next step₀.1 step₀.2 (.next step₁.1 step₁.2 (.next step₂.1 step₂.2
    (.next step₃.1 step₃.2 (.next step₄.1 step₄.2 (.finish (SSA.execution_result_iff.mpr
      (by with_unfolding_all rfl)))))))

private abbrev rSourceEntry : State := residualInput.entryState (language := L)
private def rSourceOpen₀ : State := (openVirtual rSourceEntry 0).advance
private def rSourceSum₀ : State := (setVirtual rSourceOpen₀ 0 (byte 3)).advance
private def rSourceOpen₁ : State := (openVirtual rSourceSum₀ 1).advance
private def rSourceSum₁ : State := (setVirtual rSourceOpen₁ 1 (byte 6)).advance

private theorem rSourceRun : ClosedRun memSem residualInput rSourceEntry rSourceSum₁ (returned 6) := by
  let block := (residualInput.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
  have begin₀ : residualInput.InstructionStep (language := L) rSourceEntry rSourceOpen₀
      false (.beginLifetime ⟨0⟩) false :=
    ⟨openVirtual rSourceEntry 0, ⟨by decide, .inl ⟨rfl, rfl⟩⟩, rfl⟩
  have begin₁ : residualInput.InstructionStep (language := L) rSourceSum₀ rSourceOpen₁
      false (.beginLifetime ⟨1⟩) false :=
    ⟨openVirtual rSourceSum₀ 1, ⟨by decide, .inl ⟨rfl, rfl⟩⟩, rfl⟩
  have sum₀ : residualInput.InstructionStep (language := L) rSourceOpen₀ rSourceSum₀ false
      (checkedAdd (virtualByte 0) (literalByte 1) (literalByte 2)) false := by
    exact ⟨[byte 1, byte 2], rSourceOpen₀, [], byte 3, [], Memory.operationStore rSourceOpen₀ false,
      setVirtual rSourceOpen₀ 0 (byte 3), rfl, rfl, rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl,
      virtualWrite rfl rfl rfl rfl, rfl⟩
  have sum₁ : residualInput.InstructionStep (language := L) rSourceOpen₁ rSourceSum₁ false
      (checkedAdd (virtualByte 1) (.copy (virtualByte 0)) (literalByte 3)) false := by
    exact ⟨[byte 3, byte 3], rSourceOpen₁, [], byte 6, [], Memory.operationStore rSourceOpen₁ false,
      setVirtual rSourceOpen₁ 1 (byte 6), rfl, rfl, rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl,
      virtualWrite rfl rfl rfl rfl, rfl⟩
  obtain ⟨s₀, u₀⟩ := closedZeroOrVirtualBegin (memory := residualInput) (block := block) (origin := origin)
    rfl rfl rfl rfl (fun _ missing => by cases missing) begin₀
  obtain ⟨s₁, u₁⟩ := closedOrdinaryOperation (memory := residualInput) (block := block) (origin := origin)
    rfl rfl rfl rfl sum₀
  obtain ⟨s₂, u₂⟩ := closedZeroOrVirtualBegin (memory := residualInput) (block := block) (origin := origin)
    rfl rfl rfl rfl (fun _ missing => by cases missing) begin₁
  obtain ⟨s₃, u₃⟩ := closedOrdinaryOperation (memory := residualInput) (block := block) (origin := origin)
    rfl rfl rfl rfl sum₁
  exact .next s₀ u₀ (.next s₁ u₁ (.next s₂ u₂ (.next s₃ u₃
    (.finish (Memory.execution_result_iff.mpr (by with_unfolding_all rfl))))))

theorem residualSourceRun :
    ProgramSafe memSem residualInput ∧ memSem.observes residualInput (returned 6) := by
  obtain ⟨path, result⟩ := rSourceRun.steps
  exact ⟨rSourceRun.safe (fun _ => Memory.execution_initial_iff.mp),
    ⟨rSourceSum₁, ⟨_, Memory.execution_initial_iff.mpr rfl, path⟩, result⟩⟩

private abbrev explicitAdd : MemoryInst low :=
  .addWithOverflow .u8 (virtualByte 0) (overflowSlot 1) (literalByte 255) (literalByte 2)

private def explicitOverflowInput : Mem :=
  { residualInput with
    functions := [(mainFn, [(⟨0⟩, u8), (⟨1⟩, .scalar .bool)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, .beginLifetime ⟨1⟩⟩,
        ⟨origin, explicitAdd⟩], .ret (some ⟨u8, .copy (virtualByte 0)⟩), []⟩]⟩)] }

private theorem explicitOverflowLowered :
    (Register.lowerFunctions explicitOverflowInput.storage explicitOverflowInput.functions).toOption.isSome =
      true := by decide +kernel

private abbrev explicitOutput := loweredOutput explicitOverflowInput explicitOverflowLowered
private abbrev explicitView := explicitOutput.regView (language := L)
private abbrev explicitBlock : MemoryBlock low := (explicitOverflowInput.functions[0]'(by decide)).2.2.blocks[0]
private abbrev explicitStart := explicitOverflowInput.entryState (language := L)
private abbrev explicitHead := fixturePoint explicitView.entryState 0 0
private abbrev explicitOpened := (openVirtual explicitStart 0).advance
private abbrev explicitSource := (openVirtual explicitOpened 1).advance
private abbrev explicitSum := setVirtual explicitSource 0 (byte 1)
private abbrev explicitSaved := setVirtual explicitSum 1 (bool true)

private theorem explicitOverflowBuilt : buildSSA explicitOverflowInput = .ok explicitOutput :=
  loweredOutputBuilt explicitOverflowInput explicitOverflowLowered (by decide +kernel)

private theorem explicitSkipBegin {program : CheckedProgramRenaming explicitOverflowInput explicitOutput}
    {p next : State} {root : PlaceId}
    (point : SegmentPoint explicitOverflowInput explicitOutput program
      (continuation := CheckedContinuation explicitOverflowInput explicitOutput program) p explicitHead)
    (found : explicitOverflowInput.blockAt p = some explicitBlock)
    (fetched : explicitBlock.body[p.instruction]? = some ⟨origin, .beginLifetime root⟩)
    (virtual : explicitOverflowInput.classAt p.frame root = some .virtual)
    (began : explicitOverflowInput.Begins p root next) :
    SegmentPoint explicitOverflowInput explicitOutput program
      (continuation := CheckedContinuation explicitOverflowInput explicitOutput program) next.advance explicitHead := by
  rcases point.ordinaryOrResidual found fetched with
    ⟨_, _, _, _, _, stacked, rename, _, _, resume⟩ | ⟨_, _, _, _, impossible⟩
  · cases rename with
    | beginMaterialized wrong => cases virtual.symm.trans wrong
    | beginVirtual cls =>
      have shape := beginsPoint began
      have nextBlock : explicitOverflowInput.blockAt next.advance = some explicitBlock := by
        unfold Memory.blockAt
        rw [MemoryRegisters.advance_toMemoryFrame, shape.2.2.1, shape.1]
        exact found
      exact resume next.advance explicitHead shape.2.2.1 nextBlock shape.1
        (congrArg (· + 1) shape.2.1) rfl (Nat.add_zero _).symm
        ⟨shape.2.2.1.symm ▸ (stacked.active.afterVirtualBegin cls began).advanceSource,
          shape.2.2.1.symm ▸ stacked.coverage, shape.2.2.1.symm ▸ stacked.declared, stacked.handoff,
          shape.2.2.2.1.symm ▸ stacked.callers⟩
  · cases impossible

private theorem explicitOverflowPoint :
    ∃ program : CheckedProgramRenaming explicitOverflowInput explicitOutput,
      SegmentPoint explicitOverflowInput explicitOutput program
        (continuation := CheckedContinuation explicitOverflowInput explicitOutput program)
        explicitSource explicitHead := by
  obtain ⟨checked⟩ := buildSSA_renaming (memory := explicitOverflowInput) (ssa := explicitOutput)
    explicitOverflowBuilt
  letI := L.typeDecidableEq
  have admitted : edge.inputInvariant explicitOverflowInput :=
    (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)
  have entry := checked.entry explicitOverflowInput.entry (by decide)
  have empty : ∀ block, explicitOverflowInput.blockAt explicitStart = some block → block.params = [] := by
    intro block found
    cases Option.some.inj ((show explicitOverflowInput.blockAt explicitStart = some explicitBlock by
      with_unfolding_all rfl).symm.trans found)
    rfl
  obtain ⟨arrived, _, _, retained, _, position, started, noParams, active⟩ :=
    entryProloguePositioned_of_empty checked.static entry empty
  have mapped : (checked.program.witnessOf explicitOverflowInput.entry).blockMap explicitStart.block =
      some ⟨0⟩ := by
    rw [checked.witnessEq]
    with_unfolding_all rfl
  have headEq : arrived = explicitHead :=
    position.trans (by rw [Option.some.inj (retained.symm.trans mapped)]; with_unfolding_all rfl)
  subst arrived
  have initial := SegmentPoint.atEntry
    (continuation := CheckedContinuation explicitOverflowInput explicitOutput checked.program)
    admitted entry retained position started noParams active
  have first := explicitSkipBegin (root := ⟨0⟩) (next := openVirtual explicitStart 0) initial
    (by with_unfolding_all rfl) (by with_unfolding_all rfl) (by with_unfolding_all rfl)
    (by with_unfolding_all exact ⟨by decide, .inl ⟨rfl, rfl⟩⟩)
  exact ⟨checked.program, explicitSkipBegin (root := ⟨1⟩) (next := openVirtual explicitOpened 1) first (by with_unfolding_all rfl)
    (by with_unfolding_all rfl) (by with_unfolding_all rfl)
    (by with_unfolding_all exact ⟨by decide, .inl ⟨rfl, rfl⟩⟩)⟩

private theorem explicitSourceAdd {next : State} {mode : Bool} :
    explicitOverflowInput.InstructionStep explicitSource next false explicitAdd mode ↔
      mode = false ∧ next = explicitSaved.advance := by
  constructor
  · intro step
    cases mode with
    | true => exact (Memory.addWithOverflow_cannot_exhaust step).elim
    | false =>
      obtain ⟨_, _, _, lv, afterLeft, rv, afterRight, x, y, saved, left, right,
        intLeft, intRight, ⟨middle, sum, flag⟩, rfl⟩ := step
      have readLeft : explicitOverflowInput.readValue explicitSource (literalByte 255) =
          some (byte 255, explicitSource) := rfl
      have readRight : explicitOverflowInput.readValue explicitSource (literalByte 2) =
          some (byte 2, explicitSource) := rfl
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (readLeft.symm.trans left))
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (readRight.symm.trans right))
      change byte 255 = byte x at intLeft
      change byte 2 = byte y at intRight
      cases (CVal.int.inj (CoreValue.scalar.inj intLeft)).2
      cases (CVal.int.inj (CoreValue.scalar.inj intRight)).2
      have middleEq : middle = explicitSum := Option.some.inj (sum.2.2.1.symm.trans rfl)
      subst middle
      have savedEq : saved = explicitSaved := Option.some.inj (flag.2.2.1.symm.trans rfl)
      exact ⟨rfl, congrArg MemoryRegisters.advance savedEq⟩
  · rintro ⟨rfl, rfl⟩
    exact ⟨rfl, rfl, .inl (by decide), byte 255, explicitSource, byte 2, explicitSource, 255, 2,
      explicitSaved, rfl, rfl, rfl, rfl,
      ⟨explicitSum, virtualWrite rfl rfl rfl rfl, virtualWrite rfl rfl rfl rfl⟩, rfl⟩

private theorem explicitSourceSafe :
    ProgramSafe memSem explicitOverflowInput ∧ memSem.finite explicitOverflowInput explicitSource := by
  have first := closedZeroOrVirtualBegin (memory := explicitOverflowInput) (block := explicitBlock)
    (origin := origin) (q := explicitStart) (next := explicitOpened) (root := ⟨0⟩)
    (by with_unfolding_all rfl) rfl rfl rfl (fun _ missing => by cases missing)
    ⟨openVirtual explicitStart 0, ⟨by decide, .inl ⟨rfl, rfl⟩⟩, rfl⟩
  have second := closedZeroOrVirtualBegin (memory := explicitOverflowInput) (block := explicitBlock)
    (origin := origin) (q := explicitOpened) (next := explicitSource) (root := ⟨1⟩)
    (by with_unfolding_all rfl) rfl rfl rfl (fun _ missing => by cases missing)
    ⟨openVirtual explicitOpened 1, ⟨by decide, .inl ⟨rfl, rfl⟩⟩, rfl⟩
  have add := closedMemoryTick (memory := explicitOverflowInput) (p := explicitSource)
    (next := explicitSaved.advance) rfl rfl (fun _ _ =>
      (memoryInstructionOutcome (inst := ⟨origin, explicitAdd⟩)
        (by with_unfolding_all rfl : explicitOverflowInput.blockAt explicitSource = some explicitBlock)
        rfl).trans explicitSourceAdd)
  have run : ClosedRun memSem explicitOverflowInput explicitStart explicitSaved.advance (returned 1) :=
    .next first.1 first.2 (.next second.1 second.2 (.next add.1 add.2
      (.finish (Memory.execution_result_iff.mpr (by with_unfolding_all rfl)))))
  exact ⟨run.safe (fun _ => Memory.execution_initial_iff.mp),
    ⟨explicitStart, Memory.execution_initial_iff.mpr rfl, .cons first.1 (.cons second.1 (.nil _))⟩⟩

/-- A direct Memory overflow instruction writes two already-live virtual
destinations. The registered producer's simulated tick preserves the overflow flag. -/
theorem explicitOverflowTick :
    buildSSA explicitOverflowInput = .ok explicitOutput ∧
    explicitSource.live.contains ⟨0⟩ = true ∧ explicitSource.live.contains ⟨1⟩ = true ∧
    ∃ targetNext, explicitOverflowInput.StepOutcome explicitSource explicitSaved.advance false ∧
      explicitView.StepOutcome explicitHead targetNext false ∧
      explicitOverflowInput.loadValue explicitSaved.advance (overflowSlot 1) =
        explicitView.metaView.loadValue targetNext (overflowSlot 1) ∧
      explicitView.metaView.loadValue targetNext (overflowSlot 1) = some (bool true) := by
  obtain ⟨_, point⟩ := explicitOverflowPoint
  have found : explicitOverflowInput.blockAt explicitSource = some explicitBlock := by with_unfolding_all rfl
  have fetched : explicitBlock.body[explicitSource.instruction]? = some ⟨origin, explicitAdd⟩ := rfl
  obtain ⟨next, sourceStep⟩ :=
    addWithOverflow_steppable_of_safe explicitSourceSafe.1 explicitSourceSafe.2 rfl found fetched
  have nextEq := (explicitSourceAdd.mp sourceStep).2
  subst next
  rcases point.ordinaryOrResidual found fetched with
    ⟨_, _, _, _, checked, stacked, rename, fresh, image, _⟩ | ⟨_, _, _, _, impossible⟩
  · cases rename with
    | addWithOverflow left right sum flag apart =>
      cases left.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩)
      cases right.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩)
      obtain ⟨_, graph, stored, prelude, _, lookup, targetAt, pc, body⟩ := image
      have id := eq_of_beq (Array.find?_some
        (p := fun b : Register.EarlySSABlock slice0 => b.id == explicitHead.block) targetAt)
      have atOp := StoredLoadPrefix.ofBody lookup (id ▸ targetAt) body
      obtain ⟨final, targetNext, _, ⟨schedule⟩, tick, aligned, _, _⟩ :=
        atOp.checkedAdd left right sum flag apart fresh checked
          (buildSSA_wf (memory := explicitOverflowInput) explicitOverflowBuilt)
          stacked.active.frame.symm id.symm pc stacked sourceStep
      have unchanged : final = explicitHead := schedule.last.symm.trans schedule.first
      subst final
      obtain ⟨_, _, _, savedLookup, savedBlock, _, savedOp⟩ := atOp.stored
      cases Option.some.inj (lookup.symm.trans savedLookup)
      cases Option.some.inj ((id ▸ targetAt).symm.trans savedBlock)
      have start : prelude.length = 0 := pc.symm
      have atZero := (congrArg (fun i => stored.body[i]?) start).symm.trans savedOp
      let expectedGraph := (explicitOutput.functions[0]'(by decide)).2.2
      have expectedLookup : AList.lookup explicitOutput.functions explicitSource.frame =
          some ((explicitOutput.functions[0]'(by decide)).2.1, expectedGraph) := by
        with_unfolding_all rfl
      have graphEq := (Prod.mk.inj (Option.some.inj (lookup.symm.trans expectedLookup))).2
      subst graph
      let firstOp (block : Register.EarlySSABlock slice0) := block.body[0]?
      have expectedOp :
          (expectedGraph.blocks.find? (·.id == explicitHead.block)).bind firstOp = some
            (.located origin (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩)
              (.literal ⟨[255]⟩) (.literal ⟨[2]⟩))) := by with_unfolding_all rfl
      have actualOp := (congrArg (fun block => block.bind firstOp) targetAt).symm.trans expectedOp
      let flagOf : SSAOp low → Option (SSADest EarlyTy (.scalar .bool)) :=
        fun op => match op with
        | .located _ (.addWithOverflow _ _ flag _ _) => some flag
        | _ => none
      have flagDest := Option.some.inj
        (congrArg flagOf (Option.some.inj (atZero.symm.trans actualOp)))
      obtain ⟨reg, destEq, afterEq⟩ := DestRenames.virtualParts (language := L) flag
      have regEq := SSADest.reg.inj (destEq.symm.trans flagDest)
      have agreement := aligned.active.virtual ⟨1⟩ (.scalar .bool) (.value ⟨1⟩)
        (by simp [afterEq, updateRho, regEq] <;> rfl)
      have flagTrue : explicitOverflowInput.loadValue explicitSaved.advance (overflowSlot 1) =
          some (bool true) := by with_unfolding_all rfl
      exact ⟨explicitOverflowBuilt, rfl, rfl, targetNext, ⟨_, rfl, sourceStep⟩, tick,
        agreement, agreement.symm.trans flagTrue⟩
  · cases impossible

private abbrev trapInput := residualInputWith 255 2 true
private abbrev trapOutput := residualOutputWith 255 2 true
private abbrev trapView := trapOutput.regView (language := L)
private def trapHead : State := fixturePoint trapView.entryState 0 0
private def trapStored : State := defineVirtual (defineVirtual trapHead 0 (byte 1)) 1 (bool true)
private def trapGuard : State := trapStored.advance
private def trapEnd : State := fixturePoint trapGuard 1 0
private def trapOpened : State := (openVirtual (trapInput.entryState (language := L)) 0).advance
private def trapInitialized : State := setVirtual trapOpened 0 (byte 7)
private def trapSource : State := trapInitialized.advance

private theorem trapSourceReachable :
    Steps (memSem.step trapInput) (trapInput.entryState (language := L)) trapSource := by
  refine .cons (b := trapOpened) (Memory.execution_step_iff.mpr ?_)
    (.cons (Memory.execution_step_iff.mpr ?_) (.nil _))
  · with_unfolding_all
      exact ⟨_, rfl, openVirtual (trapInput.entryState (language := L)) 0,
        ⟨by decide, .inl ⟨rfl, rfl⟩⟩, rfl⟩
  · refine ⟨_, by with_unfolding_all rfl, ?_⟩
    exact ⟨byte 7, trapOpened, trapInitialized, rfl, virtualWrite rfl rfl rfl rfl, rfl⟩

private theorem trapState :
    ResidualAddEntry trapInput trapView.metaView 0 mainFn ⟨0⟩ 2 (firstAddRho true) (firstAddRho true) trapSource trapHead trapGuard
      ⟨origin, checkedAdd (virtualByte 0) (literalByte 255) (literalByte 2)⟩ [] .u8 (virtualByte 0)
      (.literal ⟨[255]⟩) (.literal ⟨[2]⟩) ⟨0⟩ ⟨1⟩ := by
  refine ⟨?_, ?_, ?_⟩
  · intro l r _ _ _ _ shape _ _
    cases shape
    exact ⟨trivial, fun _ _ _ _ _ => trivial⟩
  · intro l r shape x y pt eval noOverflow
    cases shape
    change some ([byte 255, byte 2], trapSource) = some ([byte x, byte y], pt) at eval
    obtain ⟨values, rfl⟩ := Prod.mk.inj (Option.some.inj eval)
    obtain ⟨left, tail⟩ := List.cons.inj values
    have right := (List.cons.inj tail).1
    cases (CVal.int.inj (CoreValue.scalar.inj left)).2
    cases (CVal.int.inj (CoreValue.scalar.inj right)).2
    exact (noOverflow rfl).elim
  · intro l r shape x y pt eval _ _ _ _
    cases shape
    exact .nil

/-- Overflow takes the true edge even when the initialized destination forbids writes. -/
theorem residualTrueEdge :
    edge.inputInvariant trapInput ∧ buildSSA trapInput = .ok trapOutput ∧
    Steps (memSem.step trapInput) (trapInput.entryState (language := L)) trapSource ∧
    trapInput.loadValue trapSource (virtualByte 0) = some (byte 7) ∧
    trapInput.authorizeWrite trapSource (virtualByte 0) = none ∧
    trapView.StepOutcome trapHead trapGuard false ∧ trapView.StepOutcome trapGuard trapEnd false ∧
    trapInput.instructionTrap (language := L) trapSource
      (checkedAdd (virtualByte 0) (literalByte 255) (literalByte 2)) = some .overflow ∧
    trapView.terminalObservation trapEnd = trapInput.terminalObservation trapSource := by
  have add : trapView.StepOutcome trapHead trapGuard false := by
    with_unfolding_all
      apply (viewOutcome (rv := trapView) (q := trapHead) (n := trapGuard) (mode := false) rfl rfl).mpr
    apply (virtualAddTick (m := trapView.metaView) (lhs := literalByte 255) (rhs := literalByte 2) (q := trapHead) (n := trapGuard) (r := 0) (flag := 1)
      (x := 255) (y := 2) (stored := trapStored) (.inl (by decide)) rfl rfl ?_ (by with_unfolding_all trivial)).mpr ⟨rfl, rfl⟩
    exact definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl)
      (definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl) (.nil _))
  have branch : trapView.StepOutcome trapGuard trapEnd false := by
    with_unfolding_all
      apply (viewOutcome (rv := trapView) (q := trapGuard) (n := trapEnd) (mode := false) rfl rfl).mpr
      exact ⟨rfl, bool true, trapGuard, true, rfl, rfl, [], trapGuard, _, rfl, rfl, rfl, .nil _⟩
  obtain ⟨_, _, _, _, rename⟩ := initializedTrapRenaming
  have traced := rename.step trapState ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩ add branch
  have built : buildSSA trapInput = .ok trapOutput :=
    registeredCandidate (by with_unfolding_all rfl) (by kernel_rfl) (by decide +kernel)
  refine ⟨?_, built, trapSourceReachable, rfl, rfl, add, branch, ?_⟩
  · letI := L.typeDecidableEq
    exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)
  rcases traced.2.2 with ⟨trap, _, _, endpoint⟩ | ⟨_, step, _, _, _⟩
  · refine ⟨trap, ?_⟩
    with_unfolding_all exact (endpoint.terminalObservation rfl).trans (by rfl)
  · obtain ⟨_, _, _, _, _, _, _, read, absent, _⟩ := step
    have computed : trapInput.readArgs (language := L) (.cons (literalByte 255) (.cons (literalByte 2) .nil))
        trapSource = some ([byte 255, byte 2], trapSource) := rfl
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (computed.symm.trans read))
    cases absent

private abbrev physicalTrapAdd := checkedAdd (bytePlace 0) (literalByte 255) (literalByte 2)

private def physicalTrapInput : Mem :=
  { trapInput with
    functions := [(mainFn, [(⟨0⟩, u8)], ⟨⟨0⟩, #[
      ⟨⟨0⟩, [], [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, physicalTrapAdd⟩],
        .ret (some ⟨u8, .copy (bytePlace 0)⟩), []⟩]⟩)]
    storage := [(mainFn, [(⟨0⟩, .materialized)])]
    layouts := [(mainFn, [(⟨0⟩, .scalar 1 1)])] }

private theorem physicalTrapLowered : (Register.lowerFunctions physicalTrapInput.storage
    physicalTrapInput.functions).toOption.isSome = true := by decide +kernel

private def physicalTrapOutput : Output := loweredOutput physicalTrapInput physicalTrapLowered

private abbrev physicalTrapView := physicalTrapOutput.regView (language := L)

private def openPhysicalTrap (q : State) : State :=
  let range : Hybrid.Range := ⟨⟨⟨0⟩, 1, some ⟨0⟩⟩, 1, 1⟩
  { q with
    live := [⟨0⟩]
    materialized := [(⟨0⟩, range)]
    bytes := ⟨[(⟨0⟩, ConcreteSpec.Core.Mem.candidate ⟨0⟩ 1 1 1)], 1⟩ }

private abbrev physicalTrapStart := physicalTrapInput.entryState (language := L)
private abbrev physicalTrapSource := (openPhysicalTrap physicalTrapStart).advance
private def physicalTrapHead : State := {physicalTrapView.entryState with block := ⟨0⟩}
private abbrev physicalTrapTarget := (openPhysicalTrap physicalTrapHead).advance
private def physicalTrapStored : State := defineVirtual (defineVirtual physicalTrapTarget 1 (byte 1)) 2 (bool true)
private abbrev physicalTrapGuard := physicalTrapStored.advance
private def physicalTrapEnd : State := atPoint physicalTrapGuard ⟨1⟩ 0

/-- The registered producer traps on overflow with a materialized destination.
The true edge observes the trap while the destination remains uninitialized. -/
theorem residualMaterializedTrueEdge :
    edge.inputInvariant physicalTrapInput ∧ buildSSA physicalTrapInput = .ok physicalTrapOutput ∧
    Steps (memSem.step physicalTrapInput) physicalTrapStart physicalTrapSource ∧
    Steps (ssaSem.step physicalTrapOutput) physicalTrapView.entryState physicalTrapEnd ∧
    physicalTrapInput.instructionTrap physicalTrapSource physicalTrapAdd = some .overflow ∧
    physicalTrapView.terminalObservation physicalTrapEnd =
      physicalTrapInput.terminalObservation physicalTrapSource ∧
    physicalTrapEnd.bytes = physicalTrapTarget.bytes ∧
    ¬ (⟨0⟩ : PlaceId) ∈ physicalTrapEnd.initialized := by
  have built : buildSSA physicalTrapInput = .ok physicalTrapOutput :=
    loweredOutputBuilt physicalTrapInput physicalTrapLowered (by decide +kernel)
  refine ⟨?_, built, ?_, ?_, by with_unfolding_all rfl, by with_unfolding_all rfl, rfl, by decide⟩
  · letI := L.typeDecidableEq
    exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)
  · refine .cons (Memory.execution_step_iff.mpr ?_) (.nil _)
    with_unfolding_all exact ⟨_, rfl, _, ⟨by decide,
      .inr ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, _, rfl, rfl⟩⟩⟩, rfl⟩
  · refine .cons (b := physicalTrapHead) (SSA.execution_step_iff.mpr ?_)
      (.cons (b := physicalTrapTarget) (SSA.execution_step_iff.mpr ?_)
        (.cons (b := physicalTrapGuard) (SSA.execution_step_iff.mpr ?_)
          (.cons (SSA.execution_step_iff.mpr ?_) (.nil _))))
    · with_unfolding_all exact ⟨_, _, rfl, rfl, rfl, _, _, _, rfl, rfl, rfl, .nil _⟩
    · with_unfolding_all exact ⟨_, _, rfl, rfl, _, ⟨by decide,
        .inr ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, _, rfl, rfl⟩⟩⟩, rfl⟩
    · with_unfolding_all refine ⟨_, _, rfl, rfl, ?_⟩
      with_unfolding_all
        change physicalTrapView.metaView.InstructionStepWith physicalTrapTarget physicalTrapGuard false true
          (.addWithOverflow .u8 (virtualByte 1) (overflowSlot 2) (literalByte 255) (literalByte 2)) false
      apply (virtualAddTick (m := physicalTrapView.metaView)
        (lhs := literalByte 255) (rhs := literalByte 2)
        (q := physicalTrapTarget) (n := physicalTrapGuard) (r := 1) (flag := 2)
        (x := 255) (y := 2) (stored := physicalTrapStored)
        (.inl (by decide)) rfl rfl ?_ (by with_unfolding_all trivial)).mpr ⟨rfl, rfl⟩
      with_unfolding_all
        exact definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl)
          (definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl) (.nil _))
    · with_unfolding_all exact
        ⟨_, _, rfl, rfl, rfl, bool true, _, true, rfl, rfl, [], _, _, rfl, rfl, rfl, .nil _⟩

-- A separate materialized input lets both loads execute, even though the
-- checked add will trap and leave its destination uninitialized.
private def loadedTrapAdd : MemoryInst low :=
  checkedAdd (bytePlace 0) (.copy (bytePlace 1)) (.copy (bytePlace 1))

private def loadedTrapInput : Mem :=
  { physicalTrapInput with
    functions := [(mainFn, [(⟨0⟩, u8), (⟨1⟩, u8)], ⟨⟨0⟩, #[
      ⟨⟨0⟩, [], [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, .beginLifetime ⟨1⟩⟩,
        ⟨origin, .bind (bytePlace 1) (literalByte 130)⟩, ⟨origin, loadedTrapAdd⟩],
        .ret (some ⟨u8, .copy (bytePlace 0)⟩), []⟩]⟩)]
    storage := [(mainFn, [(⟨0⟩, .materialized), (⟨1⟩, .materialized)])]
    layouts := [(mainFn, [(⟨0⟩, .scalar 1 1), (⟨1⟩, .scalar 1 1)])] }

private theorem loadedTrapLowered : (Register.lowerFunctions loadedTrapInput.storage
    loadedTrapInput.functions).toOption.isSome = true := by decide +kernel

private def loadedTrapOutput : Output := loweredOutput loadedTrapInput loadedTrapLowered

private theorem loadedTrapBuilt : buildSSA loadedTrapInput = .ok loadedTrapOutput :=
  loweredOutputBuilt loadedTrapInput loadedTrapLowered (by decide +kernel)

private abbrev loadedTrapView := loadedTrapOutput.regView (language := L)
private def loadSite (idx : Nat) : CFGSite := .instOperand mainFn ⟨0⟩ 3 idx
private def loadedOperand (idx : Nat) : SSAOp low :=
  .synthetic (loadSite idx) (.load .copy (⟨idx⟩ : SSAValue EarlyTy u8) (bytePlace 1).logical)
private def loadedOperands : List (SSAOp low) := [loadedOperand 0, loadedOperand 1]
private def loadedAdd : SSAOp low :=
  .located origin (.addWithOverflow .u8 (.reg ⟨2⟩) (.reg ⟨3⟩) (.value ⟨0⟩) (.value ⟨1⟩))

private def loadedSource : State :=
  let opened := openPhysicalTrap (loadedTrapInput.entryState (language := L))
  let scratchRange : Hybrid.Range := ⟨⟨⟨0⟩, 2, some ⟨1⟩⟩, 1, 1⟩
  let both : State := {opened with
    instruction := 3
    live := ⟨1⟩ :: opened.live
    materialized := (⟨1⟩, scratchRange) :: opened.materialized
    bytes := ⟨(⟨1⟩, ConcreteSpec.Core.Mem.candidate ⟨0⟩ 2 1 1) :: opened.bytes.blocks, 2⟩ }
  (loadedTrapInput.writeValue both (bytePlace 1) (byte 130)).getD both

private def loadedOnce : State := (defineVirtual loadedSource 2 (byte 130)).advance
private def loadedTwice : State := (defineVirtual loadedOnce 3 (byte 130)).advance

private theorem loadedPrefix : StoredLoadPrefix loadedTrapOutput mainFn ⟨0⟩ 5 loadedOperands loadedAdd := by
  let sourceGraph := (loadedTrapInput.functions[0]'(by decide)).2.2
  let source := sourceGraph.blocks[0]'(by decide)
  have evidence := buildSSA_instruction (memory := loadedTrapInput) (ssa := loadedTrapOutput) loadedTrapBuilt (fn := mainFn) (graph := sourceGraph)
    (block := source) (idx := 3) (inst := ⟨origin, loadedTrapAdd⟩) rfl (.head _) rfl
  cases evidence.2 with
  | ordinary stored =>
    obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, rename, _⟩ := stored
    cases rename with
    | operation plain _ _ => exact (plain ⟨_, .head _, rfl, rfl⟩).elim
  | residual rename checkedLoads =>
    obtain ⟨_, _, _, _, _, shape, left, right, split⟩ := rename.operands
    cases shape
    have count : _ := congrArg List.length split
    obtain ⟨_, leftOps, _, _⟩ := left.materializedLoad (mode := .copy)
    obtain ⟨_, rightOps, _, _⟩ := right.materializedLoad (mode := .copy)
    rw [leftOps, rightOps] at count
    obtain ⟨locals, graph, block, targetIndex, lookup, _, found, member, id, slot, last, fetched, _, _, paired⟩ :=
      rename.guard.stored
    let actualGraph := (loadedTrapOutput.functions[0]'(by with_unfolding_all decide)).2.2
    let guardBlock := actualGraph.blocks[1]'(by with_unfolding_all decide)
    have sameRow : (locals, graph) = ([(⟨0⟩, u8), (⟨1⟩, u8)], actualGraph) :=
      Option.some.inj (lookup.symm.trans (by with_unfolding_all rfl))
    obtain ⟨localEq, graphEq⟩ := Prod.mk.inj sameRow
    subst locals graph
    have possibilities : block ∈ [actualGraph.blocks[0]'(by with_unfolding_all decide), guardBlock,
        actualGraph.blocks[2]'(by with_unfolding_all decide), actualGraph.blocks[3]'(by with_unfolding_all decide)] := by
      with_unfolding_all exact member
    have sameBlock : block = guardBlock := by
      rcases List.mem_cons.mp possibilities with rfl | tail
      · with_unfolding_all cases fetched
      rcases List.mem_cons.mp tail with same | tail
      · exact same
      rcases List.mem_cons.mp tail with rfl | lastBlock
      · with_unfolding_all cases fetched
      · cases List.mem_singleton.mp lastBlock
        cases targetIndex with
        | zero => with_unfolding_all cases fetched
        | succ idx => cases idx <;> with_unfolding_all cases fetched
    subst block
    have sameIndex : targetIndex = 5 := by
      have length : guardBlock.body.length = 6 := by with_unfolding_all rfl
      have indexed : targetIndex + 1 = 6 := last.trans length
      omega
    subst targetIndex
    have targetBlock : _ = (⟨0⟩ : BlockId) := id.symm.trans (by with_unfolding_all rfl)
    have targetSlot := OccurrenceSlot.instruction.inj slot
    subst_vars
    obtain ⟨_, _, storedBlock, rowAt, blockAt, interval, operation⟩ := checkedLoads.stored
    have eqRow := Option.some.inj (lookup.symm.trans rowAt)
    cases eqRow
    have eqBlock := Option.some.inj (found.symm.trans blockAt)
    subst storedBlock
    have len := count.trans (show _ = 2 from rfl)
    unfold ResidualLoadInterval at interval
    rw [len] at interval
    have loadsEq := interval.2.symm
    have expected : guardBlock.body[5]? = some loadedAdd := by with_unfolding_all rfl
    have addEq := Option.some.inj (operation.symm.trans expected)
    rw [loadsEq, addEq] at checkedLoads
    with_unfolding_all exact checkedLoads

private theorem loadedBacking : InstructionBacking loadedTrapInput loadedTrapView.metaView loadedSource loadedSource := by
  refine ⟨rfl, buildSSA_placementMetadata loadedTrapBuilt, ?_, ?_, ?_, by decide, by decide, ⟨rfl, nofun⟩, rfl, rfl, by decide, by decide, ?_, ⟨rfl, nofun⟩, Own.OwnIdsBounded.empty, ?_, ⟨rfl, rfl⟩, by with_unfolding_all rfl, ?_⟩
  · exact fun _ _ => ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
  · intro root cls
    change AList.lookup [(⟨0⟩, StorageClass.materialized), (⟨1⟩, StorageClass.materialized)] root =
      some StorageClass.virtual at cls
    by_cases first : (⟨0⟩ : PlaceId) = root <;> by_cases second : (⟨1⟩ : PlaceId) = root <;>
      simp [AList.lookup, first, second] at cls
  · intro root _
    exact ⟨rfl, rfl, nofun⟩
  · intro root cls
    change AList.lookup [(⟨0⟩, StorageClass.materialized), (⟨1⟩, StorageClass.materialized)] root =
      some StorageClass.virtual at cls
    by_cases first : (⟨0⟩ : PlaceId) = root <;> by_cases second : (⟨1⟩ : PlaceId) = root <;>
      simp [AList.lookup, first, second] at cls
  · intro root member
    exact List.mem_append_left [⟨0⟩] member
  · intro root member
    rcases List.mem_cons.mp member with same | member
    · subst root
      exact .inr ⟨u8, rfl, rfl⟩
    cases List.mem_singleton.mp member
    exact .inr ⟨u8, rfl, rfl⟩

private theorem firstLoaded : loadedTrapView.StepOutcome loadedSource loadedOnce false := by
  with_unfolding_all apply (viewOutcome (rv := loadedTrapView) (q := loadedSource) rfl rfl).mpr
  have writes : loadedTrapView.metaView.WriteParams [⟨u8, virtualByte 2⟩] [byte 130]
      loadedSource (defineVirtual loadedSource 2 (byte 130)) false :=
    .cons (by with_unfolding_all exact ⟨by decide, .inl ⟨rfl, rfl⟩⟩)
      (by with_unfolding_all exact virtualWrite rfl rfl rfl rfl) (.nil _)
  with_unfolding_all exact ⟨byte 130, loadedSource, defineVirtual loadedSource 2 (byte 130), rfl, writes, rfl⟩

private theorem secondLoaded : loadedTrapView.StepOutcome loadedOnce loadedTwice false := by
  with_unfolding_all apply (viewOutcome (rv := loadedTrapView) (q := loadedOnce) rfl rfl).mpr
  have writes : loadedTrapView.metaView.WriteParams [⟨u8, virtualByte 3⟩] [byte 130]
      loadedOnce (defineVirtual loadedOnce 3 (byte 130)) false :=
    .cons (by with_unfolding_all exact ⟨by decide, .inl ⟨rfl, rfl⟩⟩)
      (by with_unfolding_all exact virtualWrite rfl rfl rfl rfl) (.nil _)
  with_unfolding_all exact ⟨byte 130, loadedOnce, defineVirtual loadedOnce 3 (byte 130), rfl, writes, rfl⟩

/-- Real steps in the registered output leave the earlier load readable
after the later load, at the exact checked-add slot. -/
theorem residualTwoLoadedOperands :
    loadedTrapView.metaView.loadValue loadedTwice (virtualByte 2) = some (byte 130) ∧
    loadedTrapView.metaView.loadValue loadedTwice (virtualByte 3) = some (byte 130) ∧
    loadedTwice.instruction = 5 := by
  let inputRead : Sigma (MemoryRead EarlyTy low.literal) := ⟨u8, .copy (bytePlace 1)⟩
  let reads := [(inputRead, some 0), (inputRead, some 1)]
  have run : OperandLoadRun loadedTrapInput loadedTrapOutput mainFn ⟨0⟩ loadedOperands 5
      0 reads loadedSource loadedSource loadedTwice := by
    refine .cons rfl rfl rfl (show loadedOperands[0]? = some (loadedOperand 0) from rfl)
      ⟨u8, rfl, rfl⟩ firstLoaded ?_
    intro value read evaluated
    change some (byte 130, loadedSource) = some (value, read) at evaluated
    cases (Prod.mk.inj (Option.some.inj evaluated)).2
    refine .cons rfl rfl rfl (show loadedOperands[1]? = some (loadedOperand 1) from rfl)
      ⟨u8, rfl, rfl⟩ secondLoaded ?_
    intro value read evaluated
    exact .nil rfl rfl rfl
  obtain ⟨_, values, read, evaluated, _, _, pc, _, retained⟩ :=
    loadedPrefix.interval.simulateLoadPrefix (buildSSA_wf (memory := loadedTrapInput) (ssa := loadedTrapOutput) loadedTrapBuilt) loadedBacking run
  change some ([byte 130, byte 130], loadedSource) = some (values, read) at evaluated
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj evaluated)
  with_unfolding_all exact ⟨retained _ _ (.head _) ⟨0⟩ rfl rfl,
    retained _ _ (.tail _ (.head _)) ⟨1⟩ rfl rfl, pc⟩

private abbrev mixedBinding : MemoryInst low :=
  .addWithOverflow .u8 (virtualByte 2) (overflowSlot 3) (literalByte 127) (literalByte 2)

private abbrev mixedLoadedAdd : MemoryInst low :=
  checkedAdd (bytePlace 0) (.copy (bytePlace 1)) (.copy (virtualByte 2))

private def mixedLoadedInput : Mem :=
  {loadedTrapInput with
    functions := [(mainFn, [(⟨0⟩, u8), (⟨1⟩, u8), (⟨2⟩, u8), (⟨3⟩, .scalar .bool)], ⟨⟨0⟩, #[
      ⟨⟨0⟩, [], [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, .beginLifetime ⟨1⟩⟩,
        ⟨origin, .bind (bytePlace 1) (literalByte 130)⟩, ⟨origin, .beginLifetime ⟨2⟩⟩,
        ⟨origin, .beginLifetime ⟨3⟩⟩, ⟨origin, mixedBinding⟩, ⟨origin, mixedLoadedAdd⟩],
        .ret (some ⟨u8, .copy (bytePlace 0)⟩), []⟩]⟩)]
    storage := [(mainFn, [(⟨0⟩, .materialized), (⟨1⟩, .materialized), (⟨2⟩, .virtual), (⟨3⟩, .virtual)])]}

private theorem mixedLoadedLowered : (Register.lowerFunctions mixedLoadedInput.storage
    mixedLoadedInput.functions).toOption.isSome = true := by decide +kernel

private def mixedLoadedOutput : Output := loweredOutput mixedLoadedInput mixedLoadedLowered

private theorem mixedLoadedBuilt : buildSSA mixedLoadedInput = .ok mixedLoadedOutput :=
  loweredOutputBuilt mixedLoadedInput mixedLoadedLowered (by decide +kernel)

private abbrev mixedLoadedView := mixedLoadedOutput.regView (language := L)
private abbrev mixedLoadedGraph : MemoryGraph low := (mixedLoadedInput.functions[0]'(by decide)).2.2
private abbrev mixedLoadedBlock : MemoryBlock low := mixedLoadedGraph.blocks[0]
private abbrev mixedTargetGraph : SSAGraph low :=
  (mixedLoadedOutput.functions[0]'(by with_unfolding_all decide)).2.2
private abbrev mixedTargetBlock : SSABlock low := mixedTargetGraph.blocks[1]'(by with_unfolding_all decide)

private abbrev mixedLoadedEnv : Register.Env slice0 :=
  Register.Env.set (Register.Env.set (slice := slice0) emptyRho ⟨2⟩ ⟨u8, .value ⟨0⟩⟩) ⟨3⟩ ⟨.scalar .bool, .value ⟨1⟩⟩

private def mixedTargetBound : State := defineVirtual (defineVirtual loadedSource 2 (byte 129)) 3 (bool false)
private def mixedLoadStart : State := mixedTargetBound.advance
private def mixedSourceRead : State := {mixedTargetBound with instruction := 6}
private def mixedAtAdd : State := (defineVirtual mixedLoadStart 4 (byte 130)).advance

private theorem mixedBindingTick : mixedLoadedView.StepOutcome loadedSource mixedLoadStart false := by
  with_unfolding_all
    apply (viewOutcome (rv := mixedLoadedView) (q := loadedSource) (n := mixedLoadStart) (mode := false) rfl rfl).mpr
    apply (virtualAddTick (m := mixedLoadedView.metaView)
      (q := loadedSource) (n := mixedLoadStart) (x := 127) (y := 2) (r := 2) (flag := 3)
      (lhs := literalByte 127) (rhs := literalByte 2) (stored := mixedTargetBound)
      (.inl (by decide)) rfl rfl ?_ (by trivial)).mpr ⟨rfl, rfl⟩
    exact definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl)
      (definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl) (.nil _))

private theorem mixedLoadTick : mixedLoadedView.StepOutcome mixedLoadStart mixedAtAdd false := by
  with_unfolding_all apply (viewOutcome (rv := mixedLoadedView) (q := mixedLoadStart) rfl rfl).mpr
  have writes : mixedLoadedView.metaView.WriteParams [⟨u8, virtualByte 4⟩] [byte 130]
      mixedLoadStart (defineVirtual mixedLoadStart 4 (byte 130)) false :=
    .cons (by with_unfolding_all exact ⟨by decide, .inl ⟨rfl, rfl⟩⟩)
      (by with_unfolding_all exact virtualWrite rfl rfl rfl rfl) (.nil _)
  with_unfolding_all exact ⟨byte 130, mixedLoadStart, defineVirtual mixedLoadStart 4 (byte 130), rfl, writes, rfl⟩

private theorem mixedLoadPrefix_reached : ssaSem.finite mixedLoadedOutput loadedSource := by
  let entry := mixedLoadedView.entryState
  let head := atPoint entry ⟨0⟩ 0
  let sumOpen := (openPhysicalTrap head).advance
  let bothOpen : State := { loadedSource with
    instruction := 2
    initialized := []
    zeroValues := []
    bytes := ⟨(⟨1⟩, ConcreteSpec.Core.Mem.candidate ⟨0⟩ 2 1 1) :: sumOpen.bytes.blocks, 2⟩ }
  have prologue : ssaSem.step mixedLoadedOutput entry head := by
    apply SSA.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, _, rfl, rfl, rfl, [], _, _, rfl, rfl, rfl, .nil _⟩
  have beginSum : ssaSem.step mixedLoadedOutput head sumOpen := by
    apply SSA.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, _, rfl, rfl, _, ⟨by decide, .inr
      ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, _, rfl, rfl⟩⟩⟩, rfl⟩
  have beginOperand : ssaSem.step mixedLoadedOutput sumOpen bothOpen := by
    apply SSA.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, _, rfl, rfl, _, ⟨by decide, .inr
      ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 2, ⟨1⟩, _, rfl, rfl⟩⟩⟩, rfl⟩
  have initializeOperand : ssaSem.step mixedLoadedOutput bothOpen loadedSource := by
    apply SSA.execution_step_iff.mpr
    with_unfolding_all refine ⟨_, _, rfl, rfl, byte 130, bothOpen, {loadedSource with instruction := 2}, rfl, ?_, rfl⟩
    with_unfolding_all refine ⟨⟨rfl, fun _ => rfl⟩, fun _ => ⟨.scalar 1 1, rfl, by decide⟩, rfl, rfl, ?_⟩
    intro _
    refine .inr ⟨_, [(0, [.init 130 none])], rfl, rfl, ?_, ?_⟩
    · intro _
      exact ⟨0, [.init 130 none], .head _, by decide⟩
    · intro offset bytes member
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (List.mem_singleton.mp member)
      with_unfolding_all exact ⟨by decide, by decide, rfl⟩
  exact ⟨_, SSA.execution_initial_iff.mpr rfl,
    .cons prologue (.cons beginSum (.cons beginOperand (.cons initializeOperand (.nil _))))⟩

private theorem mixedLoadedPoint : InstructionPoint mixedLoadedInput mixedLoadedView.metaView
    (SSA.baseOf (language := L) mixedLoadedOutput mainFn) mixedLoadedEnv mixedSourceRead mixedLoadStart := by
  refine ⟨⟨rfl, buildSSA_placementMetadata mixedLoadedBuilt, ?_, ?_, ?_, by decide, by decide, ⟨rfl, nofun⟩, rfl, rfl, by decide, by decide, ?_, ⟨rfl, nofun⟩, Own.OwnIdsBounded.empty, ?_, ⟨rfl, rfl⟩, by with_unfolding_all rfl, ?_⟩, ?_⟩
  · exact fun _ _ => ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
  · intro _ _
    exact ⟨rfl, rfl, nofun⟩
  · intro _ _
    exact ⟨rfl, rfl, nofun⟩
  · intro root classified
    have first : (⟨0⟩ : PlaceId) ≠ root := by
      intro eq
      subst root
      cases (show some StorageClass.materialized = some StorageClass.virtual from classified)
    have second : (⟨1⟩ : PlaceId) ≠ root := by
      intro eq
      subst root
      cases (show some StorageClass.materialized = some StorageClass.virtual from classified)
    change AList.lookup [(⟨1⟩, _), (⟨0⟩, _)] root = none
    simp [AList.lookup, first, second]
  · intro root member
    exact List.mem_append_left [⟨0⟩] member
  · intro root member
    change root ∈ ([⟨3⟩, ⟨2⟩, ⟨1⟩, ⟨0⟩] : List PlaceId) at member
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl | rfl | rfl
    · with_unfolding_all exact .inl ⟨.scalar .bool, rfl, rfl⟩
    · with_unfolding_all exact .inl ⟨u8, rfl, rfl⟩
    · exact .inr ⟨u8, rfl, rfl⟩
    · exact .inr ⟨u8, rfl, rfl⟩
  · intro root ty operand slot
    by_cases h₃ : root = ⟨3⟩
    · subst root
      change some (⟨.scalar .bool, .value ⟨1⟩⟩ : Sigma (SSARead EarlyTy low.literal)) = _ at slot
      cases slot
      with_unfolding_all rfl
    · by_cases h₂ : root = ⟨2⟩
      · subst root
        change some (⟨u8, .value ⟨0⟩⟩ : Sigma (SSARead EarlyTy low.literal)) = _ at slot
        cases slot
        with_unfolding_all rfl
      · change (if root = ⟨3⟩ then _ else if root = ⟨2⟩ then _ else none) = _ at slot
        simp [h₃, h₂] at slot

private theorem mixedLoadedRenaming :
    ∃ loads lhs rhs sum flag occurrence edge next param resume,
      InstRenames.ResidualAdd mixedLoadedInput mixedLoadedOutput mainFn ⟨0⟩ 6 mixedLoadedEnv mixedLoadedEnv
        ⟨origin, mixedLoadedAdd⟩ loads .u8 (bytePlace 0) sum flag lhs rhs occurrence edge next param resume ∧
      occurrence = ⟨mainFn, ⟨0⟩, .instruction (4 + loads.length)⟩ := by
  obtain ⟨checked⟩ := buildSSA_renaming (memory := mixedLoadedInput) (ssa := mixedLoadedOutput) mixedLoadedBuilt
  have renamed := checked.program.renamingOf mainFn mixedLoadedGraph rfl mixedLoadedBlock (.head _)
  rw [checked.witnessEq] at renamed
  obtain ⟨locals, graph, head, _, _, _, _, _, found, _, segment, _, _⟩ := renamed
  have sameGraph : (locals, graph) = ([(⟨0⟩, u8), (⟨1⟩, u8)], mixedTargetGraph) :=
    Option.some.inj (found.1.symm.trans (by with_unfolding_all rfl))
  cases sameGraph
  have sameHead : head = mixedTargetBlock := Option.some.inj (found.2.symm.trans (by with_unfolding_all rfl))
  subst head
  have initial : (Concrete.Memory.SSARenamingCheck.producerWitness mixedLoadedInput mainFn).toRenamingWitness.entryRho
      mixedLoadedBlock.id = emptyRho := by with_unfolding_all rfl
  rw [initial] at segment
  generalize bodyEq : mixedTargetBlock.body = body at segment
  cases segment with
  | residual impossible _ _ _ =>
    obtain ⟨_, _, _, _, _, incompatible, _, _, _⟩ := impossible.operands
    cases incompatible
  | ordinary inst0 _ tail0 =>
    cases inst0 with
    | beginVirtual wrong => cases wrong
    | beginMaterialized _ =>
      cases tail0 with
      | residual impossible _ _ _ =>
        obtain ⟨_, _, _, _, _, incompatible, _, _, _⟩ := impossible.operands
        cases incompatible
      | ordinary inst1 _ tail1 =>
        cases inst1 with
        | beginVirtual wrong => cases wrong
        | beginMaterialized _ =>
          cases tail1 with
          | residual impossible _ _ _ =>
            obtain ⟨_, _, _, _, _, incompatible, _, _, _⟩ := impossible.operands
            cases incompatible
          | ordinary inst2 _ tail2 =>
            cases inst2 with
            | bind read dest =>
              cases read.literalEnvironment
              cases read.literalOperand
              cases read.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩)
              obtain ⟨rfl, rfl, rfl⟩ := dest.materializedParts
              cases tail2 with
              | residual impossible _ _ _ =>
                obtain ⟨_, _, _, _, _, incompatible, _, _, _⟩ := impossible.operands
                cases incompatible
              | ordinary inst3 _ tail3 =>
                cases inst3 with
                | beginMaterialized wrong => cases wrong
                | beginVirtual _ =>
                  cases tail3 with
                  | residual impossible _ _ _ =>
                    obtain ⟨_, _, _, _, _, incompatible, _, _, _⟩ := impossible.operands
                    cases incompatible
                  | ordinary inst4 _ tail4 =>
                    cases inst4 with
                    | beginMaterialized wrong => cases wrong
                    | beginVirtual _ =>
                      cases tail4 with
                      | residual impossible _ _ _ =>
                        obtain ⟨_, _, _, _, _, incompatible, _, _, _⟩ := impossible.operands
                        cases incompatible
                      | ordinary inst5 _ tail5 =>
                        cases inst5 with
                        | addWithOverflow left right sum flag _ =>
                          cases left.literalEnvironment
                          cases right.literalEnvironment
                          cases left.literalOperand
                          cases right.literalOperand
                          cases left.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩)
                          cases right.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩)
                          obtain ⟨sumReg, rfl, rfl⟩ := sum.virtualParts
                          obtain ⟨flagReg, rfl, rfl⟩ := flag.virtualParts
                          have emitted : (some (.located origin (.addWithOverflow .u8
                              (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[127]⟩) (.literal ⟨[2]⟩))) : Option (SSAOp low)) =
                              some (.located origin (.addWithOverflow .u8
                                (.reg sumReg) (.reg flagReg) (.literal ⟨[127]⟩) (.literal ⟨[2]⟩))) :=
                            by with_unfolding_all exact congrArg (fun ops : Register.Body slice0 => ops[3]?) bodyEq
                          cases emitted
                          cases tail5 with
                          | ordinary notResidual _ _ =>
                            cases notResidual with
                            | operation plain _ _ => exact (plain ⟨_, .head _, rfl, rfl⟩).elim
                          | residual add _ _ _ =>
                            obtain ⟨_, _, _, _, _, shape, left, right, _⟩ := add.operands
                            cases shape
                            obtain ⟨_, _, _, rfl⟩ := left.materializedLoad (mode := .copy)
                            cases right.virtualCopyEnvironment
                            exact ⟨_, _, _, _, _, _, _, _, _, _, add, by with_unfolding_all rfl⟩

/-- The registered producer places a materialized load between a virtual
register definition and the checked add. At the add the right operand still
reads the original register, and the executed load supplies the left value. -/
theorem residualLoadedWithLiveVirtual :
    buildSSA mixedLoadedInput = .ok mixedLoadedOutput ∧ mixedLoadedOutput.WF (language := L) ∧
    ssaSem.finite mixedLoadedOutput mixedAtAdd ∧
    mixedAtAdd.instruction = 5 ∧
    mixedLoadedView.metaView.loadValue mixedAtAdd (virtualByte 4) = some (byte 130) ∧
    mixedLoadedView.metaView.loadValue mixedAtAdd (virtualByte 2) = some (byte 129) := by
  obtain ⟨loads, lhs, rhs, sum, flag, occurrence, edge, next, param, resume, rename, location⟩ :=
    mixedLoadedRenaming
  obtain ⟨l, r, middle, leftLoads, rightLoads, shape, left, right, split⟩ := rename.operands
  cases shape
  obtain ⟨temp, leftOps, leftReg, env⟩ := left.materializedLoad (mode := .copy)
  have rightOps := right.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩)
  have rightReg := right.virtualCopyOperand
  subst middle
  have bound : mixedLoadedEnv ⟨2⟩ = some ⟨u8, .value ⟨0⟩⟩ := rfl
  cases Option.some.inj (bound.symm.trans rightReg)
  subst lhs
  subst leftLoads
  subst rightLoads
  subst loads
  subst occurrence
  have run : OperandLoadRun mixedLoadedInput mixedLoadedOutput mainFn ⟨0⟩
      [.synthetic (.instOperand mainFn ⟨0⟩ 6 0) (.load .copy temp (bytePlace 1).logical)] 5
      0 [(⟨u8, .copy (bytePlace 1)⟩, some 0), (⟨u8, .copy (virtualByte 2)⟩, none)]
      mixedSourceRead mixedLoadStart mixedAtAdd := by
    refine .cons rfl rfl rfl
      (show ([.synthetic (.instOperand mainFn ⟨0⟩ 6 0)
        (.load .copy temp (bytePlace 1).logical)] : List (SSAOp low))[0]? =
          some (.synthetic (.instOperand mainFn ⟨0⟩ 6 0) (.load .copy temp (bytePlace 1).logical)) from rfl)
      ⟨u8, rfl, rfl⟩ mixedLoadTick ?_
    intro value read evaluated
    change some (byte 130, mixedSourceRead) = some (value, read) at evaluated
    cases (Prod.mk.inj (Option.some.inj evaluated)).2
    exact .skip right rfl (.nil rfl rfl rfl)
  have operands : OperandsRename (language := L) (.instOperand mainFn ⟨0⟩ 6) 0 mixedLoadedEnv
      [⟨u8, .copy (bytePlace 1)⟩, ⟨u8, .copy (virtualByte 2)⟩]
      [.synthetic (.instOperand mainFn ⟨0⟩ 6 0) (.load .copy temp (bytePlace 1).logical)]
      [⟨u8, .value temp⟩, ⟨u8, .value ⟨0⟩⟩] mixedLoadedEnv :=
    .cons left (.cons right .nil)
  have prefixLoads := rename.storedLoadPrefix
  obtain ⟨values, read, sourceReads, replay, _⟩ := prefixLoads.interval.prepareOperands
    (buildSSA_wf (memory := mixedLoadedInput) (ssa := mixedLoadedOutput) mixedLoadedBuilt) operands mixedLoadedPoint rename.fresh run
  have expectedReads : mixedLoadedInput.readOperands
      [⟨u8, .copy (bytePlace 1)⟩, ⟨u8, .copy (virtualByte 2)⟩] mixedSourceRead =
        some ([byte 130, byte 129], mixedSourceRead) := by with_unfolding_all rfl
  have sameValues := (Prod.mk.inj (Option.some.inj (sourceReads.symm.trans expectedReads))).1
  subst values
  obtain ⟨leftValue, leftLoaded, rest⟩ := Option.bind_eq_some_iff.mp replay
  change (operandValue mixedLoadedView.metaView (SSA.baseOf (language := L) mixedLoadedOutput mainFn)
    mixedAtAdd (.value (⟨0⟩ : SSAValue EarlyTy u8))).bind
      (fun v => some [leftValue, v]) = some [byte 130, byte 129] at rest
  obtain ⟨rightValue, rightLoaded, valuesEq⟩ := Option.bind_eq_some_iff.mp rest
  change some [leftValue, rightValue] = some [byte 130, byte 129] at valuesEq
  obtain ⟨rfl, tailEq⟩ := List.cons.inj (Option.some.inj valuesEq)
  cases (List.cons.inj tailEq).1
  obtain ⟨locals, graph, image, lookup, found, interval, _⟩ := prefixLoads.stored
  have same := Option.some.inj (lookup.symm.trans (show AList.lookup mixedLoadedOutput.functions mainFn =
    some ([(⟨0⟩, u8), (⟨1⟩, u8)], mixedTargetGraph) from by with_unfolding_all rfl))
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj same
  cases Option.some.inj (found.symm.trans (show mixedTargetGraph.blocks.find? (·.id == ⟨0⟩) =
    some mixedTargetBlock from by with_unfolding_all rfl))
  have loadList : ([.synthetic (.instOperand mainFn ⟨0⟩ 6 0)
      (.load .copy (⟨2⟩ : SSAValue EarlyTy u8) (bytePlace 1).logical)] : List (SSAOp low)) =
      [.synthetic (.instOperand mainFn ⟨0⟩ 6 0) (.load .copy temp (bytePlace 1).logical)] :=
    by with_unfolding_all exact interval.2
  have loadEq := (List.cons.inj loadList).1
  cases loadEq
  have bindStep : ssaSem.step mixedLoadedOutput loadedSource mixedLoadStart :=
    SSA.execution_step_iff.mpr (by with_unfolding_all exact mixedBindingTick)
  have loadStep : ssaSem.step mixedLoadedOutput mixedLoadStart mixedAtAdd :=
    SSA.execution_step_iff.mpr (by with_unfolding_all exact mixedLoadTick)
  have reached := Concrete.Memory.finite_next (Concrete.Memory.finite_next mixedLoadPrefix_reached bindStep) loadStep
  with_unfolding_all exact ⟨mixedLoadedBuilt, buildSSA_wf (memory := mixedLoadedInput) (ssa := mixedLoadedOutput) mixedLoadedBuilt, reached, rfl, leftLoaded, rightLoaded⟩

#guard_msgs (drop info) in #print axioms residualLoadedWithLiveVirtual

/-- The materialized return load belongs to the stored continuation of the
source segment, after its residual split. -/
theorem registeredResidualReturnInterval :
    ∃ (target : SSABlock low) (reg : SSAValue EarlyTy u8),
      StoredLoadInterval mixedLoadedOutput mainFn target.id target.body.length
        [.synthetic (.returnVal mainFn mixedLoadedBlock.id) (.load .copy reg (bytePlace 0).logical)] := by
  obtain ⟨checked⟩ := buildSSA_renaming (memory := mixedLoadedInput) (ssa := mixedLoadedOutput) mixedLoadedBuilt
  obtain ⟨_, graph, target, _, suffix, env, _, _, interval, _, term⟩ :=
    (checked.program.renamingOf mainFn mixedLoadedGraph rfl mixedLoadedBlock (.head _)).terminatorInterval
  change Concrete.Memory.SSARenamingCheck.TermRenames mixedLoadedInput mainFn mixedLoadedBlock.id graph
    (checked.program.witnessOf mainFn) env suffix (.ret (some ⟨u8, .copy (bytePlace 0)⟩)) target.ending at term
  cases exit : target.ending with
  | ret value =>
    cases value with
    | none => rw [exit] at term; cases term
    | some value =>
      obtain ⟨ty, operand⟩ := value
      rw [exit] at term
      obtain ⟨same, after, _, _, renamed⟩ := term
      obtain ⟨reg, emitted, _, _⟩ := ReadRenames.materializedLoad (mode := .copy) renamed
      exact ⟨target, reg, emitted ▸ interval⟩
  | branch _ _ _ | jump _ | trap _ _ | invalid =>
    rw [exit] at term
    cases term

end ConcreteChecks.SSARenaming
