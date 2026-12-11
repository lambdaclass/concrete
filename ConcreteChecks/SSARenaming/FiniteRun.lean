import Concrete.Memory.RunLemmas
import Concrete.Memory.Execution

namespace ConcreteChecks.SSARenaming

open Concrete.Contracts ConcreteSpec.Transition Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

/-- A finite path with a proof of every outgoing step at its running states.
This covers target progress, all possible terminal runs and absence of divergence. -/
inductive ClosedRun {A E : Type} (sem : Semantics A E) (a : A) :
    sem.State → sem.State → ConcreteSpec.Transition.Observation → Prop where
  | finish {q o} : sem.result a q o → ClosedRun sem a q q o
  | next {q q' last o} :
      sem.step a q q' → (∀ n, sem.step a q n → n = q') →
      ClosedRun sem a q' last o → ClosedRun sem a q last o

theorem ClosedRun.prepend {A E : Type} {sem : Semantics A E} {a : A} {q next o}
    (tick : sem.step a q next ∧ ∀ n, sem.step a q n → n = next)
    (rest : ∃ last, ClosedRun sem a next last o) : ∃ last, ClosedRun sem a q last o := by
  obtain ⟨last, run⟩ := rest
  exact ⟨last, .next tick.1 tick.2 run⟩

theorem ClosedRun.steps {A E : Type} {sem : Semantics A E} {a : A} {q last o}
    (run : ClosedRun sem a q last o) : Steps (sem.step a) q last ∧ sem.result a last o := by
  induction run with
  | finish result => exact ⟨.nil _, result⟩
  | next tick _ _ ih => exact ⟨.cons tick ih.1, ih.2⟩

theorem ClosedRun.safe {A E : Type} {sem : Semantics A E} {a : A} {entry last o}
    (run : ClosedRun sem a entry last o) (initial : ∀ q, sem.initial a q → q = entry) :
    ProgramSafe sem a := by
  have progress {q} (path : Steps (sem.step a) entry q) :
      (∃ next, sem.step a q next) ∨ (∃ result, sem.result a q result) := by
    clear initial
    induction run with
    | finish result =>
      cases path with
      | nil => exact .inr ⟨_, result⟩
      | cons tick _ => exact (sem.terminal _ _ _ result _ tick).elim
    | next tick only _ ih =>
      cases path with
      | nil => exact .inl ⟨_, tick⟩
      | cons actual rest =>
        cases only _ actual
        exact ih rest
  intro q stuck
  obtain ⟨start, entered, path⟩ := stuck.1
  rcases progress (initial start entered ▸ path) with ⟨next, tick⟩ | ⟨result, done⟩
  · exact stuck.2.1 next tick
  · exact stuck.2.2 result done

theorem memoryInstructionOutcome {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {memory : Memory lang profile} {p n : MemoryRegisters language profile} {mode block inst}
    (found : memory.blockAt p = some block) (fetched : block.body[p.instruction]? = some inst) :
    memory.StepOutcome p n mode ↔ memory.InstructionStep p n false inst.instruction mode := by
  refine ⟨fun tick => tick.instructionAt found fetched, fun tick => ⟨_, found, ?_⟩⟩
  rw [fetched]
  exact tick

theorem closedMemoryTick {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {memory : Memory lang profile} {p next : MemoryRegisters language profile}
    (running : p.resourceExhausted = false) (continued : next.resourceExhausted = false)
    (outcome : ∀ n mode, memory.StepOutcome p n mode ↔ mode = false ∧ n = next) :
    Memory.Execution.step memory p next ∧ ∀ n, Memory.Execution.step memory p n → n = next := by
  refine ⟨Memory.execution_step_iff.mpr ?_, fun n step => ?_⟩
  · simpa only [Memory.Step, running, continued, Bool.false_eq_true, ite_false] using
      (outcome next false).mpr ⟨rfl, rfl⟩
  · exact ((outcome n false).mp ((Memory.execution_step_iff.mp step).normal
      (fun _ failure => Bool.noConfusion ((outcome _ true).mp failure).1))).2

/-- Slice operations have a functional read, evaluation and store update.
The source instruction performs a single write after applying that update. -/
theorem ordinaryOperation_unique {slice : Slice} {profile : Profile}
    {memory : Memory (sliceLoweringLanguage slice) profile}
    {q a b : MemoryRegisters (sliceLanguage slice) profile}
    {op types ty dst args checks addresses}
    {code : (sliceLoweringLanguage slice).operation op types ty}
    (left : memory.InstructionStep q a false (.op dst code args checks addresses) false)
    (right : memory.InstructionStep q b false (.op dst code args checks addresses) false) : a = b := by
  obtain ⟨lv, lread, la, lresult, le, lc, ls, lr, _, _, ⟨_, lrun, rfl, rfl⟩, _, lw, rfl⟩ := left
  obtain ⟨rv, rread, ra, rresult, re, rc, rs, rr, _, _, ⟨_, rrun, rfl, rfl⟩, _, rw, rfl⟩ := right
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (lr.symm.trans rr))
  cases Res.ok.inj (lrun.symm.trans rrun)
  cases Option.some.inj (lw.2.2.1.symm.trans rw.2.2.1)
  rfl

theorem closedOrdinaryOperation {slice : Slice} {profile : Profile}
    {memory : Memory (sliceLoweringLanguage slice) profile}
    {q next : MemoryRegisters (sliceLanguage slice) profile}
    {block origin op types ty dst args checks addresses}
    {code : (sliceLoweringLanguage slice).operation op types ty}
    (found : memory.blockAt q = some block)
    (fetched : block.body[q.instruction]? = some ⟨origin, .op dst code args checks addresses⟩)
    (running : q.resourceExhausted = false) (continued : next.resourceExhausted = false)
    (tick : memory.InstructionStep q next false (.op dst code args checks addresses) false) :
    Memory.Execution.step memory q next ∧ ∀ n, Memory.Execution.step memory q n → n = next := by
  apply closedMemoryTick running continued
  intro n mode
  refine (memoryInstructionOutcome found fetched).trans ?_
  cases mode with
  | false => exact ⟨fun step => ⟨rfl, ordinaryOperation_unique step tick⟩, fun ⟨_, eq⟩ => eq ▸ tick⟩
  | true =>
    refine ⟨?_, fun ⟨eq, _⟩ => Bool.noConfusion eq⟩
    rintro ⟨_, _, _, _, _, _, _, _, _, _, _, _, impossible, _⟩
    exact impossible.elim

theorem closedZeroOrVirtualBegin {slice : Slice} {profile : Profile}
    {memory : Memory (sliceLoweringLanguage slice) profile}
    {q next : MemoryRegisters (sliceLanguage slice) profile} {block origin root}
    (found : memory.blockAt q = some block)
    (fetched : block.body[q.instruction]? = some ⟨origin, .beginLifetime root⟩)
    (running : q.resourceExhausted = false) (continued : next.resourceExhausted = false)
    (zero : ∀ layout, memory.layoutAt q.frame root = some layout → layout.size = 0)
    (tick : memory.InstructionStep q next false (.beginLifetime root) false) :
    Memory.Execution.step memory q next ∧ ∀ n, Memory.Execution.step memory q n → n = next := by
  obtain ⟨opened, began, rfl⟩ := tick
  have shape {n} (step : memory.Begins q root n) : n = {q with live := root :: q.live} := by
    rcases step.2 with ⟨_, eq⟩ | ⟨_, layout, lookup, ⟨_, eq⟩ | ⟨positive, _⟩⟩
    · exact eq
    · exact eq
    · exact (Nat.ne_of_gt positive (zero layout lookup)).elim
  apply closedMemoryTick running continued
  intro n mode
  refine (memoryInstructionOutcome found fetched).trans ?_
  cases mode with
  | false =>
    refine ⟨?_, fun ⟨_, eq⟩ => ⟨opened, began, eq⟩⟩
    rintro ⟨other, step, rfl⟩
    exact ⟨rfl, congrArg MemoryRegisters.advance ((shape step).trans (shape began).symm)⟩
  | true => exact ⟨fun refused => (refused.unavailable ⟨opened, began⟩).elim,
      fun ⟨eq, _⟩ => Bool.noConfusion eq⟩

theorem closedLifetimeEnd {slice : Slice} {profile : Profile}
    {memory : Memory (sliceLoweringLanguage slice) profile}
    {q next : MemoryRegisters (sliceLanguage slice) profile} {block origin root}
    (found : memory.blockAt q = some block)
    (fetched : block.body[q.instruction]? = some ⟨origin, .endLifetime root⟩)
    (running : q.resourceExhausted = false) (continued : next.resourceExhausted = false)
    (unbacked : memory.ZeroUnbacked q)
    (tick : memory.InstructionStep q next false (.endLifetime root) false) :
    Memory.Execution.step memory q next ∧ ∀ n, Memory.Execution.step memory q n → n = next := by
  obtain ⟨ended, released, rfl⟩ := tick
  apply closedMemoryTick running continued
  intro n mode
  refine (memoryInstructionOutcome found fetched).trans ?_
  cases mode with
  | false =>
    refine ⟨?_, fun ⟨_, eq⟩ => ⟨ended, released, eq⟩⟩
    rintro ⟨other, step, rfl⟩
    exact ⟨rfl, congrArg MemoryRegisters.advance (Memory.Ends.unique unbacked step released)⟩
  | true => exact ⟨False.elim, fun ⟨eq, _⟩ => Bool.noConfusion eq⟩

end ConcreteChecks.SSARenaming
