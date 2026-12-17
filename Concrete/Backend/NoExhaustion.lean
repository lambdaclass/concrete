import Concrete.Backend.Collapse
import Concrete.Memory.RunLemmas
import Concrete.Memory.SSARenamingResidual
import Concrete.SSA.ZSTErasure.AddressIsolation

/-! # A supported BIR never exhausts its memory

A `.resourceExhausted` result of `BIR.Execution` needs a step that fails to reserve memory for a
materialized place. The Slice 0 backends accept only register destinations (`firstUnsupported`
refuses every other storage form), and registers are numbered above the materialized locals of
their function. So every execution of a well-formed BIR that the feature scan accepts runs without
reserving anything (`finite_running`) and has no `.resourceExhausted` result
(`result_ne_resourceExhausted`), on either backend and for every program, safe or not.

This is the terminal-observation fact a source-to-LLVM composition needs. `P_print` matches a
terminating LLVM behaviour with a BIR result, and the MIR → Memory contract matches every Memory
result except `.resourceExhausted`. -/

namespace Concrete.Backend.NoExhaustion

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
  {profile : Profile}

/-- No destination in the list is a materialized place of `fn`, so writing them reserves nothing. -/
private def Unreserved (memory : Memory lang profile) (fn : FnId)
    (places : List (Sigma (MemoryPlace language.operands.Ty))) : Prop :=
  ∀ p ∈ places, memory.classAt fn p.2.logical.root ≠ some .materialized

private theorem freshLayoutsFrom_nil {memory : Memory lang profile} {fn : FnId} {roots : List PlaceId}
    (none : ∀ root ∈ roots, memory.classAt fn root ≠ some .materialized) :
    ∀ live, memory.freshLayoutsFrom fn live roots = [] := by
  induction roots with
  | nil => intro _; rfl
  | cons root rest ih =>
    intro live
    have tail := ih fun r found => none r (List.mem_cons_of_mem _ found)
    unfold Memory.freshLayoutsFrom
    split
    · exact tail live
    · simp [tail (root :: live), none root List.mem_cons_self]

private theorem Unreserved.normal {memory : Memory lang profile}
    {places : List (Sigma (MemoryPlace language.operands.Ty))} {values}
    {q next : MemoryRegisters language profile} {exhausting}
    (free : Unreserved memory q.frame places)
    (outcome : memory.ParamOutcome places values q next exhausting) : exhausting = false := by
  cases exhausting with
  | false => rfl
  | true =>
    refine (Memory.ParamSpaceFits.not_exhausted ?_ outcome).elim
    unfold Memory.ParamSpaceFits Memory.ReservationsFit Memory.freshLayouts
    rw [freshLayoutsFrom_nil (by
      intro root found
      obtain ⟨p, present, rfl⟩ := List.mem_map.mp found
      exact free p present)]
    trivial

/-- The instruction writes only destinations that reserve nothing, and begins no lifetime. -/
private def ReservesNothing (memory : Memory lang profile) (fn : FnId) : MemoryInst lang → Prop
  | .bind dst _ => Unreserved memory fn [⟨_, dst⟩]
  | .op dst .. => Unreserved memory fn [⟨_, dst⟩]
  | .addWithOverflow _ dst flag .. => Unreserved memory fn [⟨_, dst⟩, ⟨_, flag⟩]
  | .destructure _ bindings => Unreserved memory fn (bindings.map Prod.snd)
  | .call _ dst .. => Unreserved memory fn dst.toList
  | .beginLifetime _ => False
  | .assign .. | .endLifetime _ => True

/-- A memory program that never reserves: no block parameter and no instruction destination is a
materialized place, and no instruction begins a lifetime. -/
private structure RegisterOnly (memory : Memory lang profile) : Prop where
  params : ∀ fn graph, memory.graphAt fn = some graph → ∀ block ∈ graph.blocks.toList,
    Unreserved memory fn block.params
  body : ∀ fn graph, memory.graphAt fn = some graph → ∀ block ∈ graph.blocks.toList,
    ∀ op ∈ block.body, ReservesNothing memory fn op.instruction

/-- Every suspended call returns into a destination that reserves nothing. -/
private def CallersUnreserved (memory : Memory lang profile) (q : MemoryRegisters language profile) : Prop :=
  ∀ c ∈ q.callers, Unreserved memory c.caller.frame c.destination.toList

private theorem blockAt_mem {memory : Memory lang profile} {q : MemoryRegisters language profile} {block}
    (found : memory.blockAt q = some block) :
    ∃ graph, memory.graphAt q.frame = some graph ∧ block ∈ graph.blocks.toList := by
  obtain ⟨graph, lookup, present⟩ := Option.bind_eq_some_iff.mp found
  rw [← Array.find?_toList] at present
  exact ⟨graph, lookup, List.mem_of_find?_eq_some present⟩

private theorem prepareAddresses_callers (q : MemoryRegisters language profile)
    (operands : List (Sigma (MemoryPlace language.operands.Ty))) :
    (Memory.prepareAddresses q operands).callers = q.callers := by
  induction operands generalizing q with
  | nil => rfl
  | cons address rest ih =>
    unfold Memory.prepareAddresses
    rw [List.foldl_cons]
    by_cases found : (q.addressIds.lookup address.2.logical.root).isSome = true <;>
      simp only [found] <;> exact ih _

open Concrete.Memory.SSARenaming (paramOutcomePoint readArgs_eq_readOperands)

private theorem outcome_callers {memory : Memory lang profile} {places values}
    {q next : MemoryRegisters language profile} {exhausting}
    (ready : CallersUnreserved memory q)
    (outcome : memory.ParamOutcome places values q next exhausting) : CallersUnreserved memory next := by
  unfold CallersUnreserved
  rw [(paramOutcomePoint outcome).2.2.2.1]
  exact ready

private theorem read_callers {memory : Memory lang profile} {q read : MemoryRegisters language profile}
    (ready : CallersUnreserved memory q) (same : Memory.ReadFrame q read) :
    CallersUnreserved memory read := by
  unfold CallersUnreserved
  rw [same.callers]
  exact ready

private theorem transfer_normal {memory : Memory lang profile} (program : RegisterOnly memory)
    {q next : MemoryRegisters language profile} {edge exhausting}
    (ready : CallersUnreserved memory q) (step : memory.Transfer edge q next exhausting) :
    exhausting = false ∧ CallersUnreserved memory next := by
  obtain ⟨_, read, block, reads, target, _, outcome⟩ := step
  have same := Memory.readOperands_frame reads
  obtain ⟨graph, lookup, present⟩ := blockAt_mem target
  have free := program.params _ graph lookup block present
  let arriving : MemoryRegisters language profile := {read with block := edge.target, instruction := 0}
  have atTarget : Unreserved memory arriving.frame block.params :=
    (congrArg (fun fn => Unreserved memory fn block.params) same.frame).mpr free
  have suspended : CallersUnreserved memory arriving := read_callers (read := read) ready same
  exact ⟨atTarget.normal outcome, outcome_callers suspended outcome⟩

private theorem control_normal {memory : Memory lang profile} (program : RegisterOnly memory)
    {q next : MemoryRegisters language profile} {ending exhausting}
    (ready : CallersUnreserved memory q) (step : memory.ControlStep q next ending exhausting) :
    exhausting = false ∧ CallersUnreserved memory next := by
  cases ending with
  | jump edge => exact transfer_normal program ready step
  | branch test yes no =>
    obtain ⟨_, _, _, read, _, transfer⟩ := step
    exact transfer_normal program (read_callers ready (Memory.readValue_frame read)) transfer
  | ret value =>
    obtain ⟨caller, rest, _, _, _, stack, _, _, _, outcome⟩ := step
    have suspended : ∀ c ∈ caller :: rest, Unreserved memory c.caller.frame c.destination.toList :=
      fun c found => ready c (stack ▸ found)
    exact ⟨Unreserved.normal (suspended caller List.mem_cons_self) outcome,
      outcome_callers (fun c found => suspended c (List.mem_cons_of_mem _ found)) outcome⟩
  | trap | invalid => exact step.elim

private theorem instruction_normal {memory : Memory lang profile} (program : RegisterOnly memory)
    {q next : MemoryRegisters language profile} {inst : MemoryInst lang} {exhausting}
    (ready : CallersUnreserved memory q) (free : ReservesNothing memory q.frame inst)
    (step : memory.InstructionStepWith q next false true inst exhausting) :
    exhausting = false ∧ CallersUnreserved memory next := by
  cases inst with
  | bind dst src =>
    obtain ⟨_, read, stored, reads, outcome, rfl⟩ := step
    change memory.ParamOutcome _ _ read stored exhausting at outcome
    have same := Memory.readValue_frame reads
    exact ⟨Unreserved.normal (same.frame.symm ▸ free) outcome,
      outcome_callers (next := stored) (read_callers ready same) outcome⟩
  | assign dst src =>
    cases exhausting
    · obtain ⟨_, _, stored, reads, writes, rfl⟩ := step
      have stack := (Concrete.Memory.SSARenaming.writesPoint writes).2.2.2.1
      exact ⟨rfl, fun c found =>
        read_callers ready (Memory.readValue_frame reads) c (stack ▸ (show c ∈ stored.callers from found))⟩
    · exact step.elim
  | op dst f args checks addresses =>
    obtain ⟨_, read, _, _, _, changed, stored, reads, _, _, _, _, outcome, rfl⟩ := step
    change memory.ParamOutcome _ _
      (Memory.applyOperation (Memory.prepareAddresses read addresses) false changed) stored exhausting at outcome
    rw [readArgs_eq_readOperands] at reads
    have same := Memory.readOperands_frame reads
    have frame := (Concrete.SSA.ZSTErasure.prepareAddresses_frame read addresses).trans same.frame
    have applied : CallersUnreserved memory
        (Memory.applyOperation (Memory.prepareAddresses read addresses) false changed) := by
      intro c found
      obtain ⟨old, present, rfl⟩ := List.mem_map.mp found
      exact read_callers ready same old (prepareAddresses_callers read addresses ▸ present)
    exact ⟨Unreserved.normal (show Unreserved memory
        (Memory.applyOperation (Memory.prepareAddresses read addresses) false changed).frame _ from
          frame.symm ▸ free) outcome,
      outcome_callers (next := stored) applied outcome⟩
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, _, _, _, read, _, _, stored, left, right, _, _, outcome, rfl⟩ := step
    change memory.ParamOutcome _ _ read stored exhausting at outcome
    have same := (Memory.readValue_frame left).trans (Memory.readValue_frame right)
    exact ⟨Unreserved.normal (same.frame.symm ▸ free) outcome,
      outcome_callers (next := stored) (read_callers ready same) outcome⟩
  | beginLifetime place => exact free.elim
  | endLifetime place =>
    cases exhausting
    · obtain ⟨ended, ends, rfl⟩ := step
      exact ⟨rfl, fun c found => ready c (ends.frame.2.2.2.1 ▸ (show c ∈ ended.callers from found))⟩
    · exact step.elim
  | destructure src bindings =>
    obtain ⟨_, read, _, stored, reads, _, _, outcome, rfl⟩ := step
    have same := Memory.readValue_frame reads
    exact ⟨Unreserved.normal (same.frame.symm ▸ free) outcome,
      outcome_callers (next := stored) (read_callers ready same) outcome⟩
  | call callee dst args checks =>
    obtain ⟨_, _, read, graph, entry, reads, lookup, atEntry, _, outcome⟩ := step
    have same := Memory.readOperands_frame reads
    rw [← Array.find?_toList] at atEntry
    refine ⟨Unreserved.normal (program.params callee graph lookup entry
      (List.mem_of_find?_eq_some atEntry)) outcome, outcome_callers ?_ outcome⟩
    intro c found
    rcases List.mem_cons.mp found with rfl | suspended
    · exact (congrArg (fun fn => Unreserved memory fn dst.toList) same.frame).mpr free
    · exact read_callers ready same c suspended

private theorem step_normal {memory : Memory lang profile} (program : RegisterOnly memory)
    {q next : MemoryRegisters language profile} (ready : CallersUnreserved memory q)
    (step : memory.Step q next true) :
    next.resourceExhausted = false ∧ CallersUnreserved memory next := by
  have outcome {exhausting} {n : MemoryRegisters language profile}
      (tick : memory.StepOutcome q n exhausting true) :
      exhausting = false ∧ CallersUnreserved memory n := by
    obtain ⟨block, found, action⟩ := tick
    obtain ⟨graph, lookup, present⟩ := blockAt_mem found
    split at action
    · rename_i op fetched
      exact instruction_normal program ready
        (program.body _ graph lookup block present op (List.mem_of_getElem? fetched)) action
    · exact control_normal program ready action.2
  unfold Memory.Step at step
  cases running : q.resourceExhausted <;> simp only [running, Bool.false_eq_true, ↓reduceIte] at step
  cases stopped : next.resourceExhausted <;> simp only [stopped, Bool.false_eq_true, ↓reduceIte] at step
  · exact ⟨rfl, (outcome step).2⟩
  · obtain ⟨_, _, tick⟩ := step
    cases (outcome tick).1

/-- The collapsed memory of a supported BIR writes only registers. -/
private theorem bir_registerOnly {bir : BIR lang profile} (wf : bir.WF (language := language))
    (supported : firstUnsupported (language := language) bir = none) :
    RegisterOnly (Collapse.memory (bir.regView (language := language))) := by
  have register {fn locals graph} (stored : AList.lookup bir.functions fn = some (locals, graph))
      {ty : language.operands.Ty} (dst : SSADest language.operands.Ty ty) (isRegister : dst.isRegister = true) :
      (Collapse.memory (bir.regView (language := language))).classAt fn
        (decodeDest (graphBase locals graph) dst).logical.root ≠ some .materialized := by
    cases dst with
    | reg value => exact Collapse.classAt_register_ne_materialized stored value.id
    | place => cases isRegister
  constructor
  · intro fn found lookup block present
    obtain ⟨locals, graph, stored, rfl⟩ := Collapse.graphAt_stored wf lookup
    rw [Array.toList_map] at present
    obtain ⟨source, _, rfl⟩ := List.mem_map.mp present
    intro param inParams
    obtain ⟨value, _, rfl⟩ := List.mem_map.mp inParams
    exact Collapse.classAt_register_ne_materialized stored value.2.id
  · intro fn found lookup block present op inBody
    obtain ⟨locals, graph, stored, rfl⟩ := Collapse.graphAt_stored wf lookup
    rw [Array.toList_map] at present
    obtain ⟨source, inGraph, rfl⟩ := List.mem_map.mp present
    obtain ⟨origin, inst, inSource, registers, noLifetime, rfl⟩ :=
      Collapse.birBody_mem supported (AList.lookup_mem stored) inGraph inBody
    cases inst with
    | op dst => exact fun p found => List.mem_singleton.mp found ▸ register stored dst (registers _ List.mem_cons_self)
    | addWithOverflow t dst flag =>
      intro p found
      rcases List.mem_cons.mp found with rfl | last
      · exact register stored dst (registers _ List.mem_cons_self)
      · exact List.mem_singleton.mp last ▸ register stored flag (registers _ (List.mem_cons_of_mem _ List.mem_cons_self))
    | destructure src bindings =>
      intro p found
      rw [List.map_map] at found
      obtain ⟨binding, bound, rfl⟩ := List.mem_map.mp found
      exact register stored binding.2.2 (registers _ (List.mem_map_of_mem bound))
    | call callee dst =>
      intro p found
      cases dst with
      | none => cases found
      | some dst => exact List.mem_singleton.mp found ▸ register stored dst.2 (registers _ List.mem_cons_self)
    | beginLifetime place => exact noLifetime place rfl
    | assign | endLifetime => trivial

/-- Every reachable state of a well-formed BIR that the feature scan accepts is running: no
execution, of a safe program or not, has exhausted its memory. -/
theorem finite_running {bir : BIR lang profile} (wf : bir.WF (language := language))
    (supported : firstUnsupported (language := language) bir = none)
    {q : MemoryRegisters language profile} (reached : (BIR.Execution (language := language)).finite bir q) :
    q.resourceExhausted = false := by
  refine (Concrete.Memory.finite_invariant (BIR.Execution (language := language)) bir
    (fun q : MemoryRegisters language profile => q.resourceExhausted = false ∧
      CallersUnreserved (Collapse.memory (bir.regView (language := language))) q) ?_ ?_ reached).1
  · rintro q start
    rw [BIR.execution_initial_iff.mp start, Collapse.entryState_eq wf supported]
    exact ⟨rfl, fun _ found => nomatch found⟩
  · intro p q ready step
    exact step_normal (bir_registerOnly wf supported) ready.2
      ((Collapse.step_iff wf supported p q).mp (BIR.execution_step_iff.mp step))

/-- **No `.resourceExhausted` result.** A terminating execution of a well-formed BIR that the
feature scan accepts returns or traps. -/
theorem result_ne_resourceExhausted {bir : BIR lang profile} (wf : bir.WF (language := language))
    (supported : firstUnsupported (language := language) bir = none)
    {q : MemoryRegisters language profile} {o : ConcreteSpec.Transition.Observation}
    (reached : (BIR.Execution (language := language)).finite bir q)
    (finished : (BIR.Execution (language := language)).result bir q o) : o ≠ .resourceExhausted := by
  rintro rfl
  have running := finite_running wf supported reached
  obtain ⟨observed, atEnd, result⟩ := Option.bind_eq_some_iff.mp (BIR.execution_result_iff.mp finished)
  have exhausted : observed = .resourceExhausted := by
    cases observed with
    | resourceExhausted => rfl
    | returned | startupRefused => cases result
    | trapped =>
      obtain ⟨_, _, result⟩ := Option.bind_eq_some_iff.mp result
      obtain ⟨_, _, result⟩ := Option.bind_eq_some_iff.mp result
      cases result
  subst exhausted
  unfold RegView.terminalObservation at atEnd
  simp only [running, Bool.false_eq_true, ↓reduceIte] at atEnd
  obtain ⟨_, _, atEnd⟩ := Option.bind_eq_some_iff.mp atEnd
  obtain ⟨_, _, atEnd⟩ := Option.bind_eq_some_iff.mp atEnd
  split at atEnd
  · obtain ⟨⟨_, _⟩, _, atEnd⟩ := Option.bind_eq_some_iff.mp atEnd
    obtain ⟨_, _, atEnd⟩ := Option.bind_eq_some_iff.mp atEnd
    split at atEnd <;> cases atEnd
  · split at atEnd
    · cases atEnd
    · split at atEnd
      · split at atEnd
        · cases atEnd
        · obtain ⟨⟨_, _⟩, _, atEnd⟩ := Option.bind_eq_some_iff.mp atEnd
          dsimp only at atEnd
          split at atEnd
          · cases atEnd
          · obtain ⟨_, _, atEnd⟩ := Option.bind_eq_some_iff.mp atEnd
            split at atEnd <;> cases atEnd
      · obtain ⟨_, _, atEnd⟩ := Option.bind_eq_some_iff.mp atEnd
        split at atEnd <;> cases atEnd
      all_goals cases atEnd

end Concrete.Backend.NoExhaustion
