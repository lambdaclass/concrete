import ConcreteChecks.SSARenaming.Execution
import Concrete.Memory.SSARenamingPlacement

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)
open Concrete.Memory.ReferenceSSA Concrete.Memory.SSARenaming
open StageInterfaceControls.EntryReentry (profile low L base origin u8)

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

private abbrev edgeMemory := edgeInput
private abbrev edgeMeta := edgeView.metaView

private theorem edgeMetadata : PlacementMetadata (language := L) edgeMemory edgeMeta (fun _ _ => True) := by
  refine ⟨?_, fun _ _ _ => rfl, rfl, fun _ _ _ => rfl, rfl⟩
  intro fn root _
  unfold Memory.rootType
  let locals : LocalTypes EarlyTy := [(⟨0⟩, u8), (⟨1⟩, u8)]
  have a : ∃ graph, edgeMemory.functions = [(mainFn, locals, graph)] := by with_unfolding_all exact ⟨_, rfl⟩
  have b : ∃ graph, edgeMeta.functions = [(mainFn, locals, graph)] := by with_unfolding_all exact ⟨_, rfl⟩
  obtain ⟨_, hm⟩ := a
  obtain ⟨_, hs⟩ := b
  with_unfolding_all rw [hm, hs]
  by_cases hf : mainFn = fn <;> simp [AList.lookup, hf, Option.bind]

private structure EdgePoint (q : State) (block pc : Nat) : Prop where
  frame : q.frame = mainFn
  id : q.block = ⟨block⟩
  index : q.instruction = pc
  running : q.resourceExhausted = false
  callers : q.callers = []

private theorem EdgePoint.relocate {q : State} {b i : Nat} (h : EdgePoint q b i) (block pc : Nat) :
    EdgePoint (atPoint q ⟨block⟩ pc) block pc :=
  ⟨h.frame, rfl, rfl, h.running, h.callers⟩

private theorem EdgePoint.same {q : State} {b i : Nat} (h : EdgePoint q b i) :
    atPoint q ⟨b⟩ i = q := by
  rw [← h.id, ← h.index, atPoint_self]

private abbrev eParams : List (Sigma (MemoryPlace EarlyTy)) :=
  [⟨u8, bytePlace 0⟩, ⟨u8, bytePlace 1⟩]
private abbrev eValues : List EarlyValue := [byte 7, byte 9]

private theorem edgeFetched {q : State} {b i : Nat} (h : EdgePoint q b i) :
    edgeView.bodyAt q.frame q.block = edgeView.bodyAt mainFn ⟨b⟩ := by rw [h.frame, h.id]

private theorem edgeTargetBlock {q : State} {b i : Nat} (h : EdgePoint q b i) :
    edgeMeta.blockAt q = edgeMeta.blockAt (atPoint headState ⟨b⟩ 0) :=
  Memory.blockAt_congr h.frame h.id

private theorem edgeSourceBlock {q : State} {b i : Nat} (h : EdgePoint q b i) :
    edgeMemory.blockAt q = edgeMemory.blockAt (atPoint headState ⟨b⟩ 0) :=
  Memory.blockAt_congr h.frame h.id

private theorem edgeStartRaw {n : State} {mode : Bool} :
    edgeView.StepOutcome headState n mode ↔ edgeMemory.StepOutcome headState n mode := by
  have hs : edgeMemory.blockAt headState = some (edgeMemory.functions[0].2.2.blocks[0]) := rfl
  constructor
  · intro target
    have body := (viewOutcome (rv := edgeView) (q := headState) (n := n) (mode := mode) (by with_unfolding_all rfl) (by with_unfolding_all rfl)).mp target
    with_unfolding_all change edgeMeta.InstructionStepWith headState n false true (.beginLifetime ⟨1⟩) mode at body
    refine ⟨_, hs, ?_⟩
    with_unfolding_all change edgeMemory.InstructionStepWith headState n false false (.beginLifetime ⟨1⟩) mode
    cases mode
    · obtain ⟨opened, began, eq⟩ := body
      exact ⟨opened, edgeMetadata.symm.begins_same began trivial, eq⟩
    · exact edgeMetadata.symm.beginExhausted_same body trivial
  · intro source
    have body := source.instructionAt (op := ⟨origin, .beginLifetime ⟨1⟩⟩) hs (by with_unfolding_all rfl)
    apply (viewOutcome (rv := edgeView) (q := headState) (n := n) (mode := mode) (by with_unfolding_all rfl) (by with_unfolding_all rfl)).mpr
    with_unfolding_all change edgeMeta.InstructionStepWith headState n false true (.beginLifetime ⟨1⟩) mode
    cases mode
    · obtain ⟨opened, began, eq⟩ := body
      exact ⟨opened, edgeMetadata.begins_same began trivial, eq⟩
    · exact edgeMetadata.beginExhausted_same body trivial

private theorem edgeStart {n : State} :
    ssaSem.step edgeOutput headState n ↔ memSem.step edgeInput headState n := by
  refine SSA.execution_step_iff.trans (Iff.trans ?_ Memory.execution_step_iff.symm)
  cases hn : n.resourceExhausted <;>
    simp only [RegView.Step, Memory.Step, show headState.resourceExhausted = false from rfl, hn,
      Bool.false_eq_true, ite_false, ite_true]
  · exact edgeStartRaw
  · exact and_congr_right (fun _ => exists_congr (fun _ => edgeStartRaw))

private theorem edgePrologue : ∀ n mode, edgeView.StepOutcome edgeView.entryState n mode ↔
    mode = false ∧ n = headState := by
  intro n mode
  with_unfolding_all
    refine (viewOutcome (rv := edgeView) (q := edgeView.entryState) (n := n) (mode := mode) rfl rfl).trans ?_
    exact (and_iff_right (by rfl : edgeView.entryState.instruction = ([] : List (MemoryViewOp low)).length)).trans
      (emptyJump (m := edgeMeta) (q := edgeView.entryState) rfl rfl)

private theorem edgeCapture {q : State} (point : EdgePoint q 0 1) :
    ∀ n mode, edgeView.StepOutcome q n mode ↔ mode = false ∧ n = atPoint q ⟨2⟩ 0 := by
  intro n mode
  have fetched := (edgeFetched point).trans (show edgeView.bodyAt mainFn ⟨0⟩ = some
    [.located origin (.beginLifetime ⟨1⟩)] from rfl)
  have block := edgeTargetBlock point
  with_unfolding_all refine (viewOutcome (n := n) (mode := mode) fetched (block.trans rfl)).trans ?_
  rw [point.index]
  have found : edgeMeta.blockAt {q with block := ⟨2⟩} =
      edgeMeta.blockAt (atPoint headState ⟨2⟩ 0) :=
    Memory.blockAt_congr point.frame rfl
  with_unfolding_all
    exact (and_iff_right (rfl : (1 : Nat) = 1)).trans (emptyJump (found.trans rfl) rfl)

private theorem edgeStoreRaw {q n : State} (point : EdgePoint q 2 0) {mode : Bool} :
    edgeView.StepOutcome q n mode ↔
      ∃ stored, edgeMeta.ParamOutcome eParams eValues q stored mode ∧ n = stored.advance := by
  let op : MemoryViewOp low := .synthetic (.jumpEdge mainFn ⟨0⟩ ⟨1⟩)
    (.transfer [⟨u8, (bytePlace 0).logical⟩, ⟨u8, (bytePlace 1).logical⟩]
      [⟨u8, literalByte 7⟩, ⟨u8, literalByte 9⟩])
  have fetched : edgeView.bodyAt q.frame q.block = some [op] := (edgeFetched point).trans rfl
  with_unfolding_all refine (viewOutcome (n := n) (mode := mode) fetched
    ((edgeTargetBlock point).trans rfl)).trans ?_
  rw [point.index]
  change edgeView.opStep q n op mode ↔ _
  constructor
  · rintro ⟨values, afterRead, stored, read, _, outcome, eq⟩
    change some (eValues, q) = some (values, afterRead) at read
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj read)
    exact ⟨stored, outcome, eq⟩
  · rintro ⟨stored, outcome, eq⟩
    exact ⟨eValues, q, stored, rfl, rfl, outcome, eq⟩

private theorem edgeJumpRaw {p n : State} (point : EdgePoint p 0 1) {mode : Bool} :
    edgeMemory.StepOutcome p n mode ↔
      edgeMemory.ParamOutcome eParams eValues (atPoint p ⟨1⟩ 0) n mode := by
  have head := (edgeSourceBlock point).trans (show edgeMemory.blockAt
    (atPoint headState ⟨0⟩ 0) = some edgeMemory.functions[0].2.2.blocks[0] from rfl)
  have tail := (edgeSourceBlock (point.relocate 1 0)).trans (show edgeMemory.blockAt
    (atPoint headState ⟨1⟩ 0) = some edgeMemory.functions[0].2.2.blocks[1] from rfl)
  have pc : edgeMemory.functions[0].2.2.blocks[0].body[p.instruction]? = none := by
    rw [point.index]
    rfl
  constructor
  · intro step
    obtain ⟨values, afterRead, dest, read, found, _, outcome⟩ := step.terminatorAt head pc
    change some (eValues, p) = some (values, afterRead) at read
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj read)
    change edgeMemory.blockAt (atPoint p ⟨1⟩ 0) = some dest at found
    cases Option.some.inj (tail.symm.trans found)
    exact outcome
  · intro outcome
    refine (memoryEndOutcome (n := n) (mode := mode) head pc).mpr ?_
    exact ⟨point.index, eValues, p, _, rfl, tail, rfl, outcome⟩

private theorem edgeFinishJump {q : State} (point : EdgePoint q 2 1) :
    ∀ n mode, edgeView.StepOutcome q n mode ↔ mode = false ∧ n = atPoint q ⟨1⟩ 0 := by
  intro n mode
  have fetched := (edgeFetched point).trans (show edgeView.bodyAt mainFn ⟨2⟩ = some
    [.synthetic (.jumpEdge mainFn ⟨0⟩ ⟨1⟩)
      (.transfer [⟨u8, (bytePlace 0).logical⟩, ⟨u8, (bytePlace 1).logical⟩]
        [⟨u8, literalByte 7⟩, ⟨u8, literalByte 9⟩])] from rfl)
  with_unfolding_all refine (viewOutcome (n := n) (mode := mode) fetched
    ((edgeTargetBlock point).trans rfl)).trans ?_
  rw [point.index]
  have found : edgeMeta.blockAt {q with block := ⟨1⟩} =
      edgeMeta.blockAt (atPoint headState ⟨1⟩ 0) :=
    Memory.blockAt_congr point.frame rfl
  with_unfolding_all
    exact (and_iff_right (rfl : (1 : Nat) = 1)).trans (emptyJump (found.trans rfl) rfl)

private theorem edgeStoreAdvance {q n : State} (point : EdgePoint q 2 0)
    (step : ssaSem.step edgeOutput q n) :
    ∃ p, memSem.step edgeInput (atPoint q ⟨0⟩ 1) p ∧
      ((EdgePoint n 2 1 ∧ p = atPoint n ⟨1⟩ 0) ∨
        (p.resourceExhausted = true ∧ n.resourceExhausted = true ∧ n.effects = p.effects)) := by
  let source := atPoint q ⟨0⟩ 1
  let arrive := atPoint q ⟨1⟩ 0
  have sourcePoint : EdgePoint source 0 1 := point.relocate 0 1
  have running := point.running
  have raw := SSA.execution_step_iff.mp step
  unfold RegView.Step at raw
  cases exhaust : n.resourceExhausted
  · simp only [running, exhaust, Bool.false_eq_true, ite_false] at raw
    obtain ⟨stored, batch, rfl⟩ := (edgeStoreRaw point).mp raw
    obtain ⟨blk, pc, frame, calls, _, flag⟩ := paramOutcomePoint batch
    have next : EdgePoint stored.advance 2 1 :=
      ⟨frame.trans point.frame, blk.trans point.id, congrArg (· + 1) (pc.trans point.index),
        flag.trans point.running, calls.trans point.callers⟩
    refine ⟨atPoint stored ⟨1⟩ 0, Memory.execution_step_iff.mpr ?_,
      .inl ⟨next, rfl⟩⟩
    have outcome : edgeMemory.ParamOutcome eParams eValues arrive
        (atPoint stored ⟨1⟩ 0) false :=
      edgeMetadata.symm.paramOutcome batch ⟨1⟩ 0 (fun _ _ => trivial)
    simp only [Memory.Step, show (atPoint q ⟨0⟩ 1).resourceExhausted = false from point.running, show
      (atPoint stored ⟨1⟩ 0).resourceExhausted = false from next.running,
      Bool.false_eq_true, ite_false]
    exact (edgeJumpRaw sourcePoint).mpr outcome
  · simp only [running, exhaust, Bool.false_eq_true, ite_false, ite_true] at raw
    obtain ⟨rfl, next, raw⟩ := raw
    obtain ⟨stored, batch, _⟩ := (edgeStoreRaw point).mp raw
    refine ⟨{source with resourceExhausted := true}, Memory.execution_step_iff.mpr ?_,
      .inr ⟨rfl, rfl, rfl⟩⟩
    simp only [Memory.Step, show (atPoint q ⟨0⟩ 1).resourceExhausted = false from point.running, Bool.false_eq_true, ite_false, ite_true]
    exact ⟨rfl, _, (edgeJumpRaw sourcePoint).mpr (edgeMetadata.symm.paramOutcome batch ⟨1⟩ 0 (fun _ _ => trivial))⟩

private theorem edgeStoreProgress {q p : State} (point : EdgePoint q 2 0)
    (step : memSem.step edgeInput (atPoint q ⟨0⟩ 1) p) :
    ∃ n, ssaSem.step edgeOutput q n := by
  let source := atPoint q ⟨0⟩ 1
  have sourcePoint : EdgePoint source 0 1 := point.relocate 0 1
  have sourceStep := Memory.execution_step_iff.mp step
  unfold Memory.Step at sourceStep
  cases exhaust : p.resourceExhausted
  · simp only [show (atPoint q ⟨0⟩ 1).resourceExhausted = false from point.running, exhaust, Bool.false_eq_true, ite_false] at sourceStep
    have batch := (edgeJumpRaw sourcePoint).mp sourceStep
    let stored := atPoint p ⟨2⟩ 0
    have writes : edgeMeta.ParamOutcome eParams eValues q stored false := by
      have path := edgeMetadata.paramOutcome batch ⟨2⟩ 0 (fun _ _ => trivial)
      change edgeMeta.ParamOutcome eParams eValues
        (atPoint q ⟨2⟩ 0) stored false at path
      exact point.same ▸ path
    refine ⟨stored.advance, SSA.execution_step_iff.mpr ?_⟩
    simp only [RegView.Step, point.running, show stored.advance.resourceExhausted = false from exhaust,
      Bool.false_eq_true, ite_false]
    exact (edgeStoreRaw point).mpr ⟨stored, writes, rfl⟩
  · simp only [show (atPoint q ⟨0⟩ 1).resourceExhausted = false from point.running, exhaust, Bool.false_eq_true, ite_false, ite_true] at sourceStep
    obtain ⟨_, stepAt, raw⟩ := sourceStep
    have batch := (edgeJumpRaw sourcePoint).mp raw
    have path := edgeMetadata.paramOutcome batch ⟨2⟩ 0 (fun _ _ => trivial)
    change edgeMeta.ParamOutcome eParams eValues
      (atPoint q ⟨2⟩ 0)
      (atPoint stepAt ⟨2⟩ 0) true at path
    rw [point.same] at path
    refine ⟨{q with resourceExhausted := true}, SSA.execution_step_iff.mpr ?_⟩
    simp only [RegView.Step, point.running, Bool.false_eq_true, ite_false, ite_true]
    exact ⟨trivial, _, (edgeStoreRaw point).mpr ⟨_, path, rfl⟩⟩

private theorem sourceProgress {m : Mem} {q : State} (safe : ProgramSafe memSem m)
    (reached : memSem.finite m q) :
    (∃ o, memSem.result m q o) ∨ ∃ n, memSem.step m q n := by
  classical
  by_cases progress : (∃ o, memSem.result m q o) ∨ ∃ n, memSem.step m q n
  · exact progress
  · exact (safe q ⟨reached, fun n step => progress (.inr ⟨n, step⟩),
      fun o result => progress (.inl ⟨o, result⟩)⟩).elim

private theorem edgeHeadObservesNone : edgeInput.hostedResult (language := L) headState = none := by
  with_unfolding_all rfl

private theorem edgeJumpObservesNone {p : State} (point : EdgePoint p 0 1) :
    edgeInput.hostedResult p = none := by
  have head := (edgeSourceBlock point).trans (show edgeMemory.blockAt
    (atPoint headState ⟨0⟩ 0) = some edgeMemory.functions[0].2.2.blocks[0] from rfl)
  have noObservation := Memory.terminalObservation_of_jump point.running head point.index
    (show edgeMemory.functions[0].2.2.blocks[0].ending = .jump ⟨⟨1⟩, [⟨u8, literalByte 7⟩, ⟨u8, literalByte 9⟩]⟩ from rfl)
  change edgeMemory.hostedResult p = none
  unfold Memory.hostedResult
  rw [noObservation]
  rfl

private theorem edgeReturnNoStep {q n : State} (point : EdgePoint q 1 0) :
    ¬ memSem.step edgeInput q n := by
  intro step
  obtain ⟨next, mode, raw⟩ := (Memory.execution_step_iff.mp step).exists_outcome
  have found := (edgeSourceBlock point).trans (show edgeMemory.blockAt
    (atPoint headState ⟨1⟩ 0) = some edgeMemory.functions[0].2.2.blocks[1] from rfl)
  have pc : edgeMemory.functions[0].2.2.blocks[1].body[q.instruction]? = none := by rw [point.index]; rfl
  have atReturn := raw.terminatorAt found pc
  obtain ⟨caller, rest, _, _, _, stack, _⟩ := atReturn
  rw [point.callers] at stack
  cases stack

private theorem edgeReturnResult {q : State} (point : EdgePoint q 1 0) :
    edgeView.hostedResult q = edgeInput.hostedResult q := by
  have found := (edgeSourceBlock point).trans (show edgeMemory.blockAt
    (atPoint headState ⟨1⟩ 0) = some edgeMemory.functions[0].2.2.blocks[1] from rfl)
  have fetched := (edgeFetched point).trans (show edgeView.bodyAt mainFn ⟨1⟩ = some [] from rfl)
  have metadata := (edgeTargetBlock point).trans (show edgeMeta.blockAt
    (atPoint headState ⟨1⟩ 0) =
      some ⟨⟨1⟩, [], [], ret42, []⟩ from by with_unfolding_all rfl)
  have canEnd : q.live.all (edgeMeta.canEnd q) = q.live.all (edgeMemory.canEnd q) :=
    congrArg (fun f => q.live.all f) (funext fun root => (edgeMetadata.canEnd_same q root trivial).symm)
  have target : edgeView.terminalObservation q =
      if q.live.all (edgeMeta.canEnd q) then some (Concrete.Interfaces.Observation.returned 42 ByteArray.empty) else none := by
    unfold RegView.terminalObservation
    with_unfolding_all rw [fetched, metadata, point.index, point.running]
    have activation : (!q.callers.isEmpty || q.frame != edgeMeta.entry) = false := by
      rw [point.callers, point.frame]
      rfl
    with_unfolding_all
      change (if (!q.callers.isEmpty || q.frame != edgeMeta.entry) then none else
        (if !(q.live.all (edgeMeta.canEnd q)) then none else some (Concrete.Interfaces.Observation.returned 42 ByteArray.empty))) = _
    rw [activation]
    cases q.live.all (edgeMeta.canEnd q) <;> rfl
  have source : edgeMemory.terminalObservation q =
      if q.live.all (edgeMemory.canEnd q) then some (Concrete.Interfaces.Observation.returned 42 ByteArray.empty) else none := by
    unfold Memory.terminalObservation
    with_unfolding_all rw [found, point.index, point.running]
    have activation : (!q.callers.isEmpty || q.frame != edgeMemory.entry) = false := by
      rw [point.callers, point.frame]
      rfl
    with_unfolding_all
      change (if (!q.callers.isEmpty || q.frame != edgeMemory.entry) then none else
        (if !(q.live.all (edgeMemory.canEnd q)) then none else some (Concrete.Interfaces.Observation.returned 42 ByteArray.empty))) = _
    rw [activation]
    cases q.live.all (edgeMemory.canEnd q) <;> rfl
  unfold RegView.hostedResult Memory.hostedResult
  rw [target, source, canEnd]
  cases q.live.all (edgeMemory.canEnd q) <;> rfl


private theorem edgeReturnTargetNoStep {q n : State} (point : EdgePoint q 1 0) :
    ¬ ssaSem.step edgeOutput q n := by
  intro step
  have raw := SSA.execution_step_iff.mp step
  have impossible : ∀ q' mode, ¬ edgeView.StepOutcome q q' mode := by
    intro q' mode tick
    have fetched := (edgeFetched point).trans (show edgeView.bodyAt mainFn ⟨1⟩ = some [] from rfl)
    have metadata := (edgeTargetBlock point).trans (show edgeMeta.blockAt
      (atPoint headState ⟨1⟩ 0) =
        some ⟨⟨1⟩, [], [], ret42, []⟩ from by with_unfolding_all rfl)
    have body := (viewOutcome (n := q') (mode := mode) fetched metadata).mp tick
    with_unfolding_all
      change q.instruction = 0 ∧ edgeMeta.Return (some ⟨u8, literalByte 42⟩) q q' mode at body
    obtain ⟨caller, rest, _, _, _, stack, _⟩ := body.2
    rw [point.callers] at stack
    cases stack
  unfold RegView.Step at raw
  rw [point.running] at raw
  simp only [Bool.false_eq_true, ite_false] at raw
  split at raw
  · exact impossible _ true raw.2.choose_spec
  · exact impossible n false raw

private theorem edgeStoreObservesNone {q : State} (point : EdgePoint q 2 0) :
    edgeView.hostedResult q = none := by
  let op : MemoryViewOp low := .synthetic (.jumpEdge mainFn ⟨0⟩ ⟨1⟩)
    (.transfer [⟨u8, (bytePlace 0).logical⟩, ⟨u8, (bytePlace 1).logical⟩]
      [⟨u8, literalByte 7⟩, ⟨u8, literalByte 9⟩])
  have fetched : edgeView.bodyAt q.frame q.block = some [op] := (edgeFetched point).trans rfl
  have block := (edgeTargetBlock point).trans (show edgeMeta.blockAt
    (atPoint headState ⟨2⟩ 0) =
      some ⟨⟨2⟩, [], [], .jump ⟨⟨1⟩, []⟩, []⟩ from by with_unfolding_all rfl)
  unfold RegView.hostedResult RegView.terminalObservation
  with_unfolding_all rw [point.running, fetched, block, point.index]
  rfl

private theorem edgeHeadNext {q : State} (step : memSem.step edgeInput headState q)
    (running : q.resourceExhausted = false) : EdgePoint q 0 1 := by
  have raw := Memory.execution_step_iff.mp step
  simp only [Memory.Step, show headState.resourceExhausted = false from rfl, running,
    Bool.false_eq_true, ite_false] at raw
  have fetched : edgeMemory.blockAt headState = some edgeMemory.functions[0].2.2.blocks[0] := rfl
  have atPC : edgeMemory.functions[0].2.2.blocks[0].body[headState.instruction]? =
      some ⟨origin, .beginLifetime ⟨1⟩⟩ := by with_unfolding_all rfl
  obtain ⟨started, begins, rfl⟩ := raw.instructionAt fetched atPC
  obtain ⟨b, i, f, c, _, _⟩ := beginsPoint begins
  exact ⟨f, b, congrArg (· + 1) (i.trans (by with_unfolding_all rfl)), running, c⟩

private theorem closedPointTick {q : State} {fromBlock fromIndex toBlock toIndex : Nat}
    (point : EdgePoint q fromBlock fromIndex)
    (raw : ∀ n mode, edgeView.StepOutcome q n mode ↔
      mode = false ∧ n = atPoint q ⟨toBlock⟩ toIndex) :
    ssaSem.step edgeOutput q (atPoint q ⟨toBlock⟩ toIndex) ∧
      ∀ n, ssaSem.step edgeOutput q n → n = atPoint q ⟨toBlock⟩ toIndex :=
  closedTick (s := edgeOutput) (q := q) (next := atPoint q ⟨toBlock⟩ toIndex)
    point.running point.running raw

private inductive EdgeRelation : Nat → State → State → Prop where
  | entry : EdgeRelation 5 (edgeInput.entryState (language := L)) edgeView.entryState
  | head : EdgeRelation 4 headState headState
  | beforeTransfer {q} : EdgePoint q 0 1 → EdgeRelation 3 q q
  | transfer {q} : EdgePoint q 2 0 →
      EdgeRelation 2 (atPoint q ⟨0⟩ 1) q
  | afterTransfer {q} : EdgePoint q 2 1 →
      EdgeRelation 1 (atPoint q ⟨1⟩ 0) q
  | finished {q} : EdgePoint q 1 0 → EdgeRelation 0 q q
  | exhausted {p q} : p.resourceExhausted = true → q.resourceExhausted = true →
      q.effects = p.effects → EdgeRelation 0 p q

private theorem edgeAdvance {depth : Nat} {p q q' : State} (related : EdgeRelation depth p q)
    (step : ssaSem.step edgeOutput q q') :
    ∃ depth' p', depth' < depth ∧ (p = p' ∨ memSem.step edgeInput p p') ∧ EdgeRelation depth' p' q' := by
  cases related with
  | entry =>
    have tick := closedTick (s := edgeOutput) rfl rfl edgePrologue
    cases tick.2 _ step
    exact ⟨4, headState, by decide, .inl (by with_unfolding_all rfl), .head⟩
  | head =>
    have sourceStep := edgeStart.mp step
    cases h : q'.resourceExhausted
    · exact ⟨3, q', by decide, .inr sourceStep, .beforeTransfer (edgeHeadNext sourceStep h)⟩
    · exact ⟨0, q', by decide, .inr sourceStep, .exhausted h h rfl⟩
  | beforeTransfer point =>
    have tick := closedPointTick point (edgeCapture point)
    cases tick.2 _ step
    refine ⟨2, _, by decide, .inl rfl, ?_⟩
    simpa only [atPoint_twice, point.same] using EdgeRelation.transfer (point.relocate 2 0)
  | transfer point =>
    obtain ⟨p', sourceStep, ⟨next, rfl⟩ | ⟨hp, hq, effects⟩⟩ := edgeStoreAdvance point step
    · exact ⟨1, _, by decide, .inr sourceStep, .afterTransfer next⟩
    · exact ⟨0, p', by decide, .inr sourceStep, .exhausted hp hq effects⟩
  | afterTransfer point =>
    have tick := closedPointTick point (edgeFinishJump point)
    cases tick.2 _ step
    exact ⟨0, _, by decide, .inl rfl, .finished (point.relocate 1 0)⟩
  | finished point => exact (edgeReturnTargetNoStep point step).elim
  | exhausted _ stopped _ =>
    have raw := SSA.execution_step_iff.mp step
    unfold RegView.Step at raw
    simp only [stopped, ite_true] at raw

private theorem edgeResult {depth : Nat} {p q : State} {o : Concrete.Contracts.Observation}
    (related : EdgeRelation depth p q) (observed : ssaSem.result edgeOutput q o) :
    memSem.result edgeInput p o ∧ memSem.trace edgeInput p = ssaSem.trace edgeOutput q := by
  have result := SSA.execution_result_iff.mp observed
  cases related with
  | entry => exact (ssaSem.terminal _ _ _ observed _ (closedTick (s := edgeOutput) rfl rfl edgePrologue).1).elim
  | head =>
    have noneFound : edgeView.hostedResult headState = none := by with_unfolding_all rfl
    have impossible := noneFound.symm.trans result
    cases impossible
  | beforeTransfer point =>
    exact (ssaSem.terminal _ _ _ observed _ (closedPointTick point (edgeCapture point)).1).elim
  | transfer point =>
    have impossible := (edgeStoreObservesNone point).symm.trans result
    cases impossible
  | afterTransfer point =>
    exact (ssaSem.terminal _ _ _ observed _ (closedPointTick point (edgeFinishJump point)).1).elim
  | finished point =>
    have same := edgeReturnResult point
    exact ⟨Memory.execution_result_iff.mpr (same.symm.trans result), trace_agree rfl same⟩
  | exhausted source target effects =>
    have hs := Memory.execution_result_iff.mp (edgeInput.exhausted_result source)
    have ht : edgeView.hostedResult q = some .resourceExhausted := by
      unfold RegView.hostedResult RegView.terminalObservation
      rw [target]
      rfl
    exact ⟨Memory.execution_result_iff.mpr (hs.trans (ht.symm.trans result)), trace_agree effects (ht.trans hs.symm)⟩

private theorem edgeProgress (safe : ProgramSafe memSem edgeInput) {depth : Nat} {p q : State}
    (reach : memSem.finite edgeInput p) (related : EdgeRelation depth p q) :
    (∃ o, ssaSem.result edgeOutput q o) ∨ ∃ next, ssaSem.step edgeOutput q next := by
  cases related with
  | entry => exact .inr ⟨_, (closedTick (s := edgeOutput) rfl rfl edgePrologue).1⟩
  | head =>
    rcases sourceProgress safe reach with ⟨_, result⟩ | ⟨_, step⟩
    · have impossible := edgeHeadObservesNone.symm.trans (Memory.execution_result_iff.mp result)
      cases impossible
    · exact .inr ⟨_, edgeStart.mpr step⟩
  | beforeTransfer point =>
    exact .inr ⟨_, (closedPointTick point (edgeCapture point)).1⟩
  | transfer point =>
    rcases sourceProgress safe reach with ⟨_, result⟩ | ⟨_, step⟩
    · have impossible := (edgeJumpObservesNone (point.relocate 0 1)).symm.trans
        (Memory.execution_result_iff.mp result)
      cases impossible
    · exact .inr (edgeStoreProgress point step)
  | afterTransfer point =>
    exact .inr ⟨_, (closedPointTick point (edgeFinishJump point)).1⟩
  | finished point =>
    rcases sourceProgress safe reach with ⟨_, result⟩ | ⟨_, step⟩
    · exact .inl ⟨_, SSA.execution_result_iff.mpr ((edgeReturnResult point).trans (Memory.execution_result_iff.mp result))⟩
    · exact (edgeReturnNoStep point step).elim
  | exhausted _ target _ =>
    refine .inl ⟨.resourceExhausted, SSA.execution_result_iff.mpr ?_⟩
    unfold RegView.hostedResult RegView.terminalObservation
    rw [target]
    rfl

theorem edgeRefines : Refinement edgeInput edgeOutput :=
  FiniteSimulation.refines fun safe =>
    { related := EdgeRelation
      initial := fun q start => by
        cases SSA.execution_initial_iff.mp start
        exact ⟨5, _, Memory.execution_initial_iff.mpr rfl, .entry⟩
      advance := edgeAdvance
      result := edgeResult
      progress := edgeProgress safe }


end ConcreteChecks.SSARenaming
