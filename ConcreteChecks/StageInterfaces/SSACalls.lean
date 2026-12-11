import ConcreteChecks.StageInterfaces.Memory.Fixtures
import ConcreteChecks.StageInterfaces.Refinement

open Concrete
open Concrete.Interfaces
open ConcreteSpec Core Core.SourcePathSpan StageInterface StageGrammar

namespace StageInterfaceControls

private def callingSSA (kind : TrapKind) : SSA testLowering testProfile :=
  let entry : Block _ _ _ := ⟨⟨0⟩, [], [.located testOrigin (.call callee none [])],
    .ret (some ⟨(), .literal ⟨[0]⟩⟩), []⟩
  let helper : Block _ _ _ := ⟨⟨0⟩, [], [], .trap kind testOrigin, []⟩
  ⟨tabProject, Exec.Demo.mainF, [(callee, ⟨[], none⟩)],
    [(Exec.Demo.mainF, [], ⟨⟨0⟩, #[entry]⟩), (callee, [], ⟨⟨0⟩, #[helper]⟩)], [], [], []⟩

private def callerBlock : MemoryBlock testLowering :=
  ⟨⟨0⟩, [], [⟨testOrigin, .call callee none []⟩], .ret (some ⟨(), .literal ⟨[0]⟩⟩), []⟩

private def memoryHelper (kind : TrapKind) : MemoryBlock testLowering :=
  ⟨⟨0⟩, [], [], .trap kind testOrigin, []⟩

private def callingMemory (kind : TrapKind) : Memory testLowering testProfile :=
  ⟨tabProject, Exec.Demo.mainF, [(callee, ⟨[], none⟩)],
    [(Exec.Demo.mainF, [], ⟨⟨0⟩, #[callerBlock]⟩), (callee, [], ⟨⟨0⟩, #[memoryHelper kind]⟩)],
    [], [(Exec.Demo.mainF, []), (callee, [])], [], []⟩

abbrev memoryExecution := Memory.Execution (language := testLanguage)
  (lang := testLowering) (profile := testProfile)

abbrev ssaExecution := SSA.Execution (language := testLanguage)
  (lang := testLowering) (profile := testProfile)

private def helperState : MemoryRegisters testLanguage testProfile :=
  {storeInitial with frame := callee, callers := [⟨storeInitial.advance.toMemoryFrame, none⟩]}

def helperTrap (kind : TrapKind) : ConcreteSpec.Transition.Observation :=
  .trapped 134 kind ⟨⟨testSite.id⟩, ⟨mainSourcePath.render.text, span.line, span.col⟩⟩
    (trapDiagnostic tabProject kind testSite span)

private theorem callAtEntry (kind : TrapKind) :
    memoryExecution.step (callingMemory kind) storeInitial helperState := by
  with_unfolding_all
    exact ⟨rfl, ⟨_, rfl, rfl, [], _, _, _, rfl, rfl, rfl, rfl, .nil _⟩, _, rfl⟩

private theorem callUnique (kind : TrapKind) (memory : Memory testLowering testProfile)
    (calleeGraph : memory.graphAt (language := testLanguage) callee = some ⟨⟨0⟩, #[memoryHelper kind]⟩)
    (q : memoryExecution.State) (mode : Bool)
    (call : memory.Call (language := testLanguage) callee none [] storeInitial q mode) :
    q = helperState ∧ mode = false := by
  obtain ⟨values, afterRead, graph, calleeEntry, read, graphFound, blockFound, _, params⟩ := call
  have read' : some ([], storeInitial) = some (values, afterRead) := read
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj read')
  rw [calleeGraph] at graphFound
  cases Option.some.inj graphFound
  have found : some (memoryHelper kind) = some calleeEntry := by with_unfolding_all exact blockFound
  cases Option.some.inj found
  with_unfolding_all exact Memory.ParamOutcome.empty params

private theorem callOutcomeUnique {startDefinitions : Bool} (kind : TrapKind) (q : memoryExecution.State)
    (mode : Bool) (raw : (callingMemory kind).StepOutcome storeInitial q mode startDefinitions) :
    q = helperState ∧ mode = false := by
  obtain ⟨block, found, call⟩ := raw
  have fetched : some callerBlock = some block := by with_unfolding_all exact found
  cases Option.some.inj fetched
  change _ ∧ (callingMemory kind).Call callee none [] storeInitial q mode at call
  exact callUnique kind _ (by with_unfolding_all rfl) q mode call.2

private theorem callAtEntryUnique {startDefinitions : Bool} (kind : TrapKind) (q : memoryExecution.State)
    (tick : (callingMemory kind).Step storeInitial q startDefinitions) :
    q = helperState := by
  exact (callOutcomeUnique kind _ _ (Memory.Step.normal tick fun _ h => Bool.noConfusion (callOutcomeUnique kind _ _ h).2)).1

private theorem regCallAtEntry (kind : TrapKind) :
    ssaExecution.step (callingSSA kind) storeInitial helperState := by
  apply SSA.execution_step_iff.mpr
  with_unfolding_all exact ⟨_, _, rfl, rfl, rfl, [], _, _, _, rfl, rfl, rfl, rfl, .nil _⟩

private theorem regCallAtEntryUnique (kind : TrapKind) (q : ssaExecution.State)
    (tick : ssaExecution.step (callingSSA kind) storeInitial q) : q = helperState := by
  have step := SSA.execution_step_iff.mp tick
  have outcome {p : memoryExecution.State} {mode : Bool}
      (raw : ((callingSSA kind).regView (language := testLanguage)).StepOutcome storeInitial p mode) :
      p = helperState ∧ mode = false := by
    obtain ⟨body, blk, bodyAt, blockAt, run⟩ := raw
    have sameBody : some [.located testOrigin (.call callee none [])] = some body := by
      with_unfolding_all exact bodyAt
    have sameBlock : some {callerBlock with body := []} = some blk := by with_unfolding_all exact blockAt
    cases Option.some.inj sameBody
    cases Option.some.inj sameBlock
    change _ ∧ ((callingSSA kind).regView (language := testLanguage)).metaView.Call
      callee none [] storeInitial p mode at run
    exact callUnique kind _ (by with_unfolding_all rfl) p mode run.2
  unfold RegView.Step at step
  have live : storeInitial.resourceExhausted = false := rfl
  simp only [live, Bool.false_eq_true, ↓reduceIte] at step
  split at step
  · obtain ⟨_, _, run⟩ := step
    exact Bool.noConfusion (outcome run).2
  · exact (outcome step).1

private theorem callingAddsMatch (kind : TrapKind) :
    ResidualAddsMatch (language := testLanguage) (callingMemory kind) (callingSSA kind) := by
  refine ⟨[], .nil, .nil, ?_, ?_, ?_, ?_⟩
  · simp
  · intro occ op atOp res
    obtain ⟨locals, graph, block, idx, hf, hb, _, _, found⟩ := atOp
    simp only [callingMemory, List.mem_cons, List.not_mem_nil, or_false, Prod.mk.injEq] at hf
    rcases hf with ⟨_, rfl, rfl⟩ | ⟨_, rfl, rfl⟩
    · cases List.mem_singleton.mp hb
      cases idx with
      | zero => cases Option.some.inj found; cases res
      | succ n => simp [callerBlock] at found
    · cases List.mem_singleton.mp hb
      simp [memoryHelper] at found
  · intro occ origin t dst flag lhs rhs atOp
    obtain ⟨locals, graph, block, idx, hf, hb, _, _, found⟩ := atOp
    simp only [callingSSA, List.mem_cons, List.not_mem_nil, or_false, Prod.mk.injEq] at hf
    rcases hf with ⟨_, rfl, rfl⟩ | ⟨_, rfl, rfl⟩
    · cases List.mem_singleton.mp hb
      cases idx with
      | zero => cases found
      | succ n => simp at found
    · cases List.mem_singleton.mp hb
      simp at found
  · intro occ origin inst ty atOp plain
    obtain ⟨locals, graph, block, idx, hf, hb, _, _, found⟩ := atOp
    simp only [callingSSA, List.mem_cons, List.not_mem_nil, or_false, Prod.mk.injEq] at hf
    rcases hf with ⟨_, rfl, rfl⟩ | ⟨_, rfl, rfl⟩
    · cases List.mem_singleton.mp hb
      cases idx with
      | zero => cases Option.some.inj found; cases plain
      | succ n => simp at found
    · cases List.mem_singleton.mp hb
      simp at found

-- The mutation changes only the reached helper's trap. All metadata is retained.
set_option maxRecDepth 4096 in
example :
    let source := callingMemory .divisionByZero
    ¬ BuildsSSA (language := testLanguage) source (callingSSA .abort) := by
  dsimp only
  intro lowered
  let source := callingMemory .divisionByZero
  have terminal : memoryExecution.result source helperState (helperTrap .divisionByZero) := by
    with_unfolding_all rfl
  have limits : ∀ q, memoryExecution.finite source q → q = storeInitial ∨ q = helperState := by
    rintro q ⟨p, starts, path⟩
    have eq : p = storeInitial := by with_unfolding_all exact starts
    rw [eq] at path
    cases path with
    | nil => exact .inl rfl
    | cons tick rest =>
      obtain rfl := callAtEntryUnique .divisionByZero _ tick.2.1
      cases rest with
      | nil => exact .inr rfl
      | cons next _ => exact (memoryExecution.terminal _ _ _ terminal _ next).elim
  have safe : ProgramSafe memoryExecution source := by
    intro q stuck
    rcases limits q stuck.1 with rfl | rfl
    · exact stuck.2.1 helperState (callAtEntry .divisionByZero)
    · exact stuck.2.2 _ terminal
  have targetTick := regCallAtEntry .abort
  have targetResult : ssaExecution.result (callingSSA .abort) helperState (helperTrap .abort) :=
    SSA.execution_result_iff.mpr (by with_unfolding_all rfl)
  obtain ⟨q, reached, result, _⟩ := (lowered.2.2.2.2.2.2 safe).1 helperState (helperTrap .abort)
    ⟨storeInitial, SSA.execution_initial_iff.mpr (by with_unfolding_all rfl), .cons targetTick (.nil _)⟩ targetResult
  rcases limits q reached with rfl | rfl
  · have absent : (none : Option ConcreteSpec.Transition.Observation) = some (helperTrap .abort) := by
      with_unfolding_all exact result
    cases absent
  · have wrong : some (helperTrap .divisionByZero) = some (helperTrap .abort) := by
      with_unfolding_all exact result
    have eq := Option.some.inj wrong
    change ConcreteSpec.Transition.Observation.trapped _ _ _ _ = _ at eq
    cases eq

-- The reachable-helper trap substitution above has a positive counterpart
-- on the very same Memory → SSA edge.
set_option maxRecDepth 4096 in
set_option maxHeartbeats 1400000 in
example :
    BuildsSSA (language := testLanguage) (callingMemory .divisionByZero) (callingSSA .divisionByZero) := by
  let ssa := callingSSA .divisionByZero
  let memory := callingMemory .divisionByZero
  let outcome := helperTrap .divisionByZero
  refine ⟨rfl, rfl, rfl, ⟨rfl, rfl⟩, by with_unfolding_all exact ⟨fun _ h => h, fun _ h => h⟩,
    callingAddsMatch .divisionByZero, ?_⟩
  have targetTick := regCallAtEntry .divisionByZero
  have targetOnly (q : ssaExecution.State) (tick : ssaExecution.step ssa storeInitial q) : q = helperState :=
    regCallAtEntryUnique .divisionByZero q tick
  have terminal : ssaExecution.result ssa helperState outcome := SSA.execution_result_iff.mpr (by with_unfolding_all rfl)
  have reachable (q : ssaExecution.State) (finite : ssaExecution.finite ssa q) :
      q = storeInitial ∨ q = helperState := by
    obtain ⟨start, initial, path⟩ := finite
    have equal : start = storeInitial := by with_unfolding_all exact SSA.execution_initial_iff.mp initial
    rw [equal] at path
    cases path with
    | nil => exact .inl rfl
    | cons step rest =>
      obtain rfl := targetOnly _ step
      cases rest with
      | nil => exact .inr rfl
      | cons step _ => exact (ssaExecution.terminal _ _ _ terminal _ step).elim
  refine finiteProgressRefines memoryExecution ssaExecution memory ssa outcome helperState
    ⟨storeInitial, by with_unfolding_all rfl, .cons (callAtEntry .divisionByZero) (.nil _)⟩
    (Memory.execution_result_iff.mpr (by with_unfolding_all rfl)) ?_ ?_ (fun q => if q.frame == callee then 0 else 1) ?_
  · intro q finite
    rcases reachable q finite with rfl | rfl
    · exact .inl ⟨_, targetTick⟩
    · exact .inr terminal
  · intro q o finite result
    rcases reachable q finite with rfl | rfl
    · have absent : none = some o := by with_unfolding_all exact SSA.execution_result_iff.mp result
      cases absent
    · have same : some outcome = some o := by with_unfolding_all exact SSA.execution_result_iff.mp result
      exact ⟨(Option.some.inj same).symm, trace_agree rfl (by with_unfolding_all rfl)⟩
  · intro q q' finite step
    rcases reachable q finite with rfl | rfl
    · obtain rfl := targetOnly q' step
      exact (by decide : 0 < 1)
    · exact (ssaExecution.terminal _ _ _ terminal _ step).elim

end StageInterfaceControls
