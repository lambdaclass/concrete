import Concrete.Memory.SSARenamingSim.EdgeParameters
import Concrete.Memory.SSARenamingSim.Rank

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

/-- An actual tick at the checked synthetic load equals any normal replay
of that load. The emitted register's class rules out allocation choices
and exhaustion. -/
theorem StoredLoadInterval.loadOutcome_unique {slice : Slice} {profile : Profile}
    {ssa : ReferenceSSA.Register.EarlySSA slice profile} {fn block stop loads i ty site mode place}
    {reg : SSAValue EarlyTy ty} {q planned actual : MemoryRegisters (sliceLanguage slice) profile}
    {exhausting}
    (interval : StoredLoadInterval ssa fn block stop loads)
    (formed : ssa.WF (language := sliceLanguage slice))
    (frame : q.frame = fn) (atBlock : q.block = block)
    (pc : q.instruction = stop - loads.length + i)
    (load : loads[i]? = some (.synthetic site (.load mode reg place)))
    (plannedTick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q planned false)
    (actualTick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q actual exhausting) :
    exhausting = false ∧ actual = planned := by
  have fetch := interval.atLoad load
  have located := fetch.atOperation (next := planned) (exhausting := false) frame atBlock pc
  have defined : ⟨ty, reg⟩ ∈ opDefs (.synthetic site (.load mode reg place) :
      SSAOp (sliceLoweringLanguage slice)) := .head _
  obtain ⟨_, cls, _⟩ := fetch.definitionReady formed defined
  obtain ⟨v, read, saved, evaluated, writes, rfl⟩ := located.mp plannedTick
  obtain ⟨v', read', saved', evaluated', writes', rfl⟩ :=
    (fetch.atOperation frame atBlock pc).mp actualTick
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluated.symm.trans evaluated'))
  have readFrame := (Memory.readValue_frame evaluated).frame.trans frame
  obtain ⟨normal, same⟩ := virtualParamOutcome_unique (fun row member => by
    cases List.mem_singleton.mp member
    exact readFrame.symm ▸ cls) writes writes'
  exact ⟨normal, congrArg MemoryRegisters.advance same.symm⟩

/-- The remaining operand loads are an ordered sequence of target ticks
inside one stored block. Each tick has the checked register outcome. -/
structure OperandSchedule {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (view : RegView lang profile)
    (start finish : MemoryRegisters language profile) (count : Nat) where
  checkpoint : Nat → MemoryRegisters language profile
  first : checkpoint 0 = start
  last : checkpoint count = finish
  position : ∀ j ≤ count, (checkpoint j).instruction = start.instruction + j
  frame : ∀ j ≤ count, (checkpoint j).frame = start.frame ∧ (checkpoint j).block = start.block
  tick : ∀ j < count, view.StepOutcome (checkpoint j) (checkpoint (j + 1)) false
  unique : ∀ j < count, ∀ actual mode, view.StepOutcome (checkpoint j) actual mode →
    mode = false ∧ actual = checkpoint (j + 1)

/-- The checked operand-run witness gives a schedule that reflects all
actual target ticks before the located operation. -/
theorem OperandLoadRun.schedule {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block stop loads i reads p q final}
    (stored : StoredLoadInterval ssa fn block stop loads)
    (formed : ssa.WF (language := sliceLanguage slice))
    (run : OperandLoadRun source ssa fn block loads stop i reads p q final)
    (backing : InstructionBacking source (ssa.regView (language := sliceLanguage slice)).metaView p q) :
    Nonempty (OperandSchedule (ssa.regView (language := sliceLanguage slice)) q final (loads.length - i)) := by
  induction run with
  | nil =>
    rw [Nat.sub_self]
    exact ⟨⟨fun _ => _, rfl, rfl, fun j le => by simp [Nat.eq_zero_of_le_zero le],
      fun _ _ => ⟨rfl, rfl⟩, fun j inside => (Nat.not_lt_zero j inside).elim,
      fun j inside => (Nat.not_lt_zero j inside).elim⟩⟩
  | skip rename evaluated _ ih =>
    exact ih (backing.afterVirtualRead rename evaluated)
  | @cons index p q mid endState reads exhausting site mode ty place reg frame label pc fetch tracked expected _ ih =>
    have atLoad := stored.atLoad fetch
    have executed := (atLoad.atOperation frame label pc).mp expected
    have cls := atLoad.registerClass (reg := reg) (show ⟨ty, reg⟩ ∈
      opDefs (.synthetic site (.load mode reg place) : SSAOp (sliceLoweringLanguage slice)) from .head _)
    obtain ⟨rfl, value, read, evaluated, point⟩ :=
      backing.afterSyntheticLoad tracked (frame.symm ▸ cls) executed
    obtain ⟨rest⟩ := ih value read evaluated point
    have inside := (List.getElem?_eq_some_iff.mp fetch).1
    let count := loads.length - (index + 1)
    have length : loads.length - index = count + 1 := by dsimp [count]; omega
    have pos : mid.instruction = q.instruction + 1 ∧ mid.frame = q.frame ∧ mid.block = q.block := by
      obtain ⟨_, readTarget, saved, evaluatedTarget, written, rfl⟩ := executed
      have readPoint := Memory.readValue_frame evaluatedTarget
      have wrotePoint := paramOutcomePoint written
      exact ⟨congrArg (· + 1) (wrotePoint.2.1.trans readPoint.instruction),
        wrotePoint.2.2.1.trans readPoint.frame, wrotePoint.1.trans readPoint.block⟩
    rw [length]
    let states : Nat → MemoryRegisters (sliceLanguage slice) profile
      | 0 => q
      | j + 1 => rest.checkpoint j
    refine ⟨⟨states, rfl, rest.last, ?_, ?_, ?_, ?_⟩⟩
    · intro j le
      cases j with
      | zero => rfl
      | succ j =>
        have tailPC := rest.position j (Nat.le_of_succ_le_succ le)
        change (rest.checkpoint j).instruction = q.instruction + (j + 1)
        rw [tailPC, pos.1]
        omega
    · intro j le
      cases j with
      | zero => exact ⟨rfl, rfl⟩
      | succ j =>
        obtain ⟨f, b⟩ := rest.frame j (Nat.le_of_succ_le_succ le)
        exact ⟨f.trans pos.2.1, b.trans pos.2.2⟩
    · intro j less
      cases j with
      | zero =>
        exact Eq.mp (congrArg (fun target => (ssa.regView (language := sliceLanguage slice)).StepOutcome q target false)
          rest.first.symm) expected
      | succ j => exact rest.tick j (Nat.lt_of_succ_lt_succ less)
    · intro j less actual exhausting actualTick
      cases j with
      | zero =>
        obtain ⟨normal, equal⟩ := stored.loadOutcome_unique formed frame label pc fetch expected actualTick
        exact ⟨normal, equal.trans rest.first.symm⟩
      | succ j => exact rest.unique j (Nat.lt_of_succ_lt_succ less) actual exhausting actualTick

/-- A hosted tick within a scheduled operand interval takes its checked
register step. The synthetic load cannot report resource exhaustion. -/
theorem OperandSchedule.hostedTick {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {view : RegView lang profile} {start finish count}
    (plan : OperandSchedule view start finish count) {index}
    (inside : index < count) (running : (plan.checkpoint index).resourceExhausted = false) :
    view.Step (plan.checkpoint index) (plan.checkpoint (index + 1)) ∧
    ∀ actual, view.Step (plan.checkpoint index) actual → actual = plan.checkpoint (index + 1) := by
  have executes := plan.tick index inside
  have normal := normalOutcome_running running executes
  constructor
  · unfold RegView.Step
    rw [running, normal]
    exact executes
  · intro actual progressed
    unfold RegView.Step at progressed
    rw [running] at progressed
    cases exhausted : actual.resourceExhausted with
    | false =>
      rw [exhausted] at progressed
      exact (plan.unique index inside actual false progressed).2
    | true =>
      rw [exhausted] at progressed
      obtain ⟨_, failed, notNormal⟩ := progressed
      exact Bool.noConfusion (plan.unique index inside failed true notNormal).1

/-- A load-only interval decreases the number of instructions still
needed to reach its endpoint, with the source state held at its boundary. -/
theorem OperandSchedule.rankedTick {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {view : RegView lang profile} {start finish count A}
    (plan : OperandSchedule view start finish count) {index}
    (inside : index < count) (running : (plan.checkpoint index).resourceExhausted = false)
    {source : A → A → Prop} {related : A → MemoryRegisters language profile → Prop}
    {sourceRank : A → MemoryRegisters language profile → Nat} {p : A}
    (belongs : ∀ j ≤ count, related p (plan.checkpoint j))
    {actual} (tick : view.Step (plan.checkpoint index) actual) :
    SimStep source related sourceRank (fun _ q => finish.instruction - q.instruction)
      p (plan.checkpoint index) actual := by
  cases (plan.hostedTick inside running).2 actual tick
  apply SimStep.targetOnly (belongs _ inside)
  have first := plan.position index (Nat.le_of_lt inside)
  have next := plan.position (index + 1) inside
  have last : finish.instruction = start.instruction + count :=
    (congrArg (fun q => q.instruction) plan.last).symm.trans (plan.position count (Nat.le_refl _))
  change finish.instruction - (plan.checkpoint (index + 1)).instruction <
    finish.instruction - (plan.checkpoint index).instruction
  rw [first, next, last]
  omega

end Concrete.Memory.SSARenaming
