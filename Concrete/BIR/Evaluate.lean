import Concrete.Memory.Evaluate
import Concrete.Backend.LCBWordLemmas

/-!
# An executable evaluator for the Slice 0 BIR subset

`Interfaces.BIR.Execution` is relational: the hosted execution of the BIR's register view
(`BIR.regView`), whose instructions are fetched from the lowered `bodies` and whose
terminators, reads and writes are the metadata Memory's own operations. `evaluate` runs a BIR
program from its entry state for at most `fuel` steps. At each state it first asks the
semantics' own hosted result (`RegView.hostedResult`, which observes returns and traps);
otherwise it takes one step of the subset the Slice 0 fixtures produce on both routes:

* a located `op` writing a whole virtual register, `addWithOverflow` writing a result and a
  flag register, `bind`, and `beginLifetime` of a virtual root, each with the register view's
  start-definition outcome (`InstructionStepWith … false true`, a `ParamOutcome` write);
* a `jump`, or a `branch` on a register, transferring its arguments to the target block's
  parameters (`Memory.Transfer`).

Anything else (a synthetic operation, a call, a materialized write, an exhausting step) and
running out of fuel is an explicit `Refusal`, never a guessed outcome.

`evaluate_sound`: a successful evaluation is an execution of `Interfaces.BIR.Execution` with
that observation (`BIR.execution_step_iff`, `BIR.execution_result_iff`).
-/

namespace Concrete.BIR.Evaluate

open ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Interfaces
open ConcreteSpec.Transition (Steps)
open Concrete.Memory.Evaluate (writeVirtual writeVirtual_sound beginVirtual beginVirtual_sound
  readArgs_exhausted execEarlyOp execEarlyOp_sound)

/-! ## Parameter writes and transfers -/

section Generic

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- The start of one parameter write: a live root stays, a dead one begins as a virtual root. -/
def startParam (memory : Interfaces.Memory lang profile) (state : MemoryRegisters language profile)
    (root : PlaceId) : Option (MemoryRegisters language profile) :=
  if state.live.contains root then some state else beginVirtual memory state root

theorem startParam_sound {memory : Interfaces.Memory lang profile}
    {state started : MemoryRegisters language profile} {root : PlaceId}
    (h : startParam memory state root = some started) :
    (if state.live.contains root then started = state else memory.Begins state root started) ∧
      started.resourceExhausted = state.resourceExhausted := by
  unfold startParam at h
  cases hLive : state.live.contains root with
  | true =>
    simp only [hLive, ↓reduceIte, Option.some.injEq] at h
    subst h
    exact ⟨rfl, rfl⟩
  | false =>
    simp only [hLive, Bool.false_eq_true, ↓reduceIte] at h ⊢
    exact beginVirtual_sound h

/-- `Memory.WriteParams` (not exhausting) of whole virtual places, in order. -/
def writeParams (memory : Interfaces.Memory lang profile) :
    List (Sigma (MemoryPlace language.operands.Ty)) → List language.operands.Val →
    MemoryRegisters language profile → Option (MemoryRegisters language profile)
  | [], [], state => some state
  | ⟨_, place⟩ :: params, value :: values, state => do
    let started ← startParam memory state place.logical.root
    let stored ← writeVirtual memory started place value
    writeParams memory params values stored
  | _, _, _ => none

theorem writeParams_sound {memory : Interfaces.Memory lang profile} :
    ∀ {params : List (Sigma (MemoryPlace language.operands.Ty))} {values : List language.operands.Val}
      {state next : MemoryRegisters language profile},
      writeParams memory params values state = some next →
      memory.WriteParams params values state next false ∧
        next.resourceExhausted = state.resourceExhausted
  | [], [], _, _, h => by cases h; exact ⟨.nil _, rfl⟩
  | ⟨_, _⟩ :: _, _ :: _, _, _, h => by
    obtain ⟨started, hStart, rest⟩ := Option.bind_eq_some_iff.mp h
    obtain ⟨stored, hWrite, hRest⟩ := Option.bind_eq_some_iff.mp rest
    obtain ⟨begins, hExhStart⟩ := startParam_sound hStart
    obtain ⟨writes, hExhWrite⟩ := writeVirtual_sound hWrite
    obtain ⟨params, hExh⟩ := writeParams_sound hRest
    exact ⟨.cons begins writes params, hExh.trans (hExhWrite.trans hExhStart)⟩
  | [], _ :: _, _, _, h | _ :: _, [], _, _, h => by cases h

theorem paramOutcome_of_writeParams {memory : Interfaces.Memory lang profile}
    {params : List (Sigma (MemoryPlace language.operands.Ty))} {values : List language.operands.Val}
    {state next : MemoryRegisters language profile}
    (h : writeParams memory params values state = some next) :
    memory.ParamOutcome params values state next false ∧
      next.resourceExhausted = state.resourceExhausted := by
  obtain ⟨writes, hExh⟩ := writeParams_sound h
  refine ⟨?_, hExh⟩
  simp only [Interfaces.Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
  exact writes

theorem readOperands_exhausted {memory : Interfaces.Memory lang profile} :
    {args : List (Sigma (MemoryRead _ lang.literal))} →
    {state read : MemoryRegisters language profile} → {values : List language.operands.Val} →
    memory.readOperands args state = some (values, read) →
      read.resourceExhausted = state.resourceExhausted
  | [], _, _, _, h => by cases h; rfl
  | ⟨_, _⟩ :: rest, _, _, _, h => by
    obtain ⟨⟨_, after⟩, head, tail⟩ := Option.bind_eq_some_iff.mp h
    obtain ⟨⟨_, final⟩, more, eq⟩ := Option.bind_eq_some_iff.mp tail
    cases eq
    exact (readOperands_exhausted (args := rest) more).trans
      (Interfaces.Memory.readValue_frame head).resourceExhausted

/-- `Memory.Transfer` (not exhausting) along `edge`: read its arguments, then write them to
the target block's parameters at the target's first instruction. -/
def transfer (memory : Interfaces.Memory lang profile)
    (edge : CFGEdge (Sigma (MemoryRead _ lang.literal))) (state : MemoryRegisters language profile) :
    Option (MemoryRegisters language profile) := do
  let (values, afterRead) ← memory.readOperands edge.arguments state
  let block ← memory.blockAt {state with block := edge.target}
  have := language.typeDecidableEq
  if edge.arguments.map Sigma.fst = block.params.map Sigma.fst then
    writeParams memory block.params values {afterRead with block := edge.target, instruction := 0}
  else none

theorem transfer_sound {memory : Interfaces.Memory lang profile}
    {edge : CFGEdge (Sigma (MemoryRead _ lang.literal))} {state next : MemoryRegisters language profile}
    (h : transfer memory edge state = some next) :
    memory.Transfer edge state next false ∧ next.resourceExhausted = state.resourceExhausted := by
  unfold transfer at h
  obtain ⟨⟨values, afterRead⟩, hRead, rest⟩ := Option.bind_eq_some_iff.mp h
  obtain ⟨block, hBlock, rest⟩ := Option.bind_eq_some_iff.mp rest
  dsimp only at rest
  split at rest
  · rename_i hTypes
    obtain ⟨outcome, hExh⟩ := paramOutcome_of_writeParams rest
    have read : afterRead.resourceExhausted = state.resourceExhausted :=
      readOperands_exhausted hRead
    exact ⟨⟨values, afterRead, block, hRead, hBlock, hTypes, outcome⟩, hExh.trans read⟩
  · cases rest

/-- The metadata Memory's `ControlStep` (not exhausting) for a jump or a branch. Returns and
traps are terminal: the hosted result observes them. -/
def control (memory : Interfaces.Memory lang profile) (state : MemoryRegisters language profile) :
    MemoryTerm lang → Option (MemoryRegisters language profile)
  | .jump edge => transfer memory edge state
  | .branch test yes no => do
    let (value, afterRead) ← memory.readValue state test
    let flag ← language.operands.test value
    transfer memory (if flag then yes else no) afterRead
  | _ => none

theorem control_sound {memory : Interfaces.Memory lang profile}
    {state next : MemoryRegisters language profile} {ending : MemoryTerm lang}
    (h : control memory state ending = some next) :
    memory.ControlStep state next ending false ∧ next.resourceExhausted = state.resourceExhausted := by
  cases ending with
  | jump edge => exact transfer_sound h
  | branch test yes no =>
    obtain ⟨⟨value, afterRead⟩, hRead, rest⟩ := Option.bind_eq_some_iff.mp h
    obtain ⟨flag, hFlag, hTransfer⟩ := Option.bind_eq_some_iff.mp rest
    obtain ⟨moves, hExh⟩ := transfer_sound hTransfer
    exact ⟨⟨value, afterRead, flag, hRead, hFlag, moves⟩,
      hExh.trans (Interfaces.Memory.readValue_frame hRead).resourceExhausted⟩
  | ret | trap | invalid => cases h

/-- The integer of type `t` a scalar value carries. -/
def intPayload {Other : Type} (t : IntTy) : CoreValue Other → Option Int
  | .scalar (.int t' x) => if t' = t then some x else none
  | _ => none

theorem intPayload_eq {Other : Type} {t : IntTy} {v : CoreValue Other} {x : Int}
    (h : intPayload t v = some x) : v = .scalar (.int t x) := by
  cases v with
  | scalar c =>
    cases c with
    | int t' y =>
      by_cases ht : t' = t
      · subst ht
        simp only [intPayload, ↓reduceIte, Option.some.injEq] at h
        subst h
        rfl
      · simp [intPayload, ht] at h
    | _ => simp [intPayload] at h
  | other => simp [intPayload] at h

end Generic

/-! ## One step of the evaluated subset -/

variable {slice : Slice} {profile : Profile}

/-- The BIR programs of a slice's registered carrier. -/
abbrev Program (slice : Slice) (profile : Profile) :=
  Interfaces.BIR (sliceLoweringLanguage slice) profile

/-- The register views of those programs. -/
abbrev View (slice : Slice) (profile : Profile) :=
  RegView (sliceLoweringLanguage slice) profile

/-- The registers of `Interfaces.BIR.Execution` on that carrier. -/
abbrev State (slice : Slice) (profile : Profile) := MemoryRegisters (sliceLanguage slice) profile

/-- One located instruction of the evaluated subset, with the register view's ordinary
start-definition outcome (`InstructionStepWith … false true … false`). -/
def instruction (memory : Interfaces.Memory (sliceLoweringLanguage slice) profile)
    (state : State slice profile) :
    MemoryInst (sliceLoweringLanguage slice) → Option (State slice profile)
  | .beginLifetime place => (beginVirtual memory state place).map (·.advance)
  | .bind dst src => do
    let (value, afterRead) ← memory.readValue state src
    let stored ← writeParams memory [⟨_, dst⟩] [value] afterRead
    return stored.advance
  | @MemoryInst.op _ _ opcode types ty dst _ args checks addresses => do
    let (values, afterReads) ← memory.readArgs args state
    if (Interfaces.Memory.firstTrap (language := sliceLanguage slice) (.operator opcode) values
        checks).isSome then none
    else if !addresses.isEmpty then none
    else
      let result ← execEarlyOp memory.declarations opcode types ty values
      let ready := Interfaces.Memory.prepareAddresses afterReads addresses
      let afterOperation :=
        Interfaces.Memory.applyOperation ready false (Interfaces.Memory.operationStore ready false)
      let stored ← writeParams memory [⟨_, dst⟩] [result] afterOperation
      return {stored.advance with effects := stored.effects ++ []}
  | .addWithOverflow t dst flag lhs rhs =>
    if (sliceLanguage slice).scalarType ((sliceLoweringLanguage slice).intTy t) = some (.int t) ∧
        (sliceLanguage slice).scalarType (sliceLoweringLanguage slice).bool = some .bool ∧
        placesDisjoint dst.logical flag.logical then do
      let (lv, afterLhs) ← memory.readValue state lhs
      let (rv, afterReads) ← memory.readValue afterLhs rhs
      let x ← intPayload t ((sliceLanguage slice).valueShape ▸ lv)
      let y ← intPayload t ((sliceLanguage slice).valueShape ▸ rv)
      let sum : (sliceLanguage slice).operands.Val :=
        (sliceLanguage slice).valueShape.symm ▸ CoreValue.scalar (.int t (wrapping t .add x y))
      let overflowed : (sliceLanguage slice).operands.Val :=
        (sliceLanguage slice).valueShape.symm ▸
          CoreValue.scalar (.bool (decide (checked t .add x y = .error .overflow)))
      let stored ← writeParams memory [⟨_, dst⟩, ⟨_, flag⟩] [sum, overflowed] afterReads
      return stored.advance
    else none
  | _ => none

theorem instruction_sound {memory : Interfaces.Memory (sliceLoweringLanguage slice) profile}
    {state next : State slice profile} {inst : MemoryInst (sliceLoweringLanguage slice)}
    (h : instruction memory state inst = some next) :
    memory.InstructionStepWith state next false true inst false ∧
      next.resourceExhausted = state.resourceExhausted := by
  cases inst with
  | beginLifetime place =>
    obtain ⟨started, hBegin, rfl⟩ := Option.map_eq_some_iff.mp h
    obtain ⟨begins, hExh⟩ := beginVirtual_sound hBegin
    exact ⟨⟨started, begins, rfl⟩, hExh⟩
  | bind dst src =>
    obtain ⟨⟨value, afterRead⟩, hRead, rest⟩ := Option.bind_eq_some_iff.mp h
    obtain ⟨stored, hWrite, hEq⟩ := Option.bind_eq_some_iff.mp rest
    cases Option.some.inj hEq
    obtain ⟨outcome, hExh⟩ := paramOutcome_of_writeParams hWrite
    refine ⟨⟨value, afterRead, stored, hRead, ?_, rfl⟩, ?_⟩
    · simp only [Bool.or_true, ↓reduceIte]
      exact outcome
    · exact hExh.trans (Interfaces.Memory.readValue_frame hRead).resourceExhausted
  | @op opcode types ty dst operation args checks addresses =>
    obtain ⟨⟨values, afterReads⟩, hRead, rest⟩ := Option.bind_eq_some_iff.mp h
    dsimp only at rest
    cases hTrap : (Interfaces.Memory.firstTrap (language := sliceLanguage slice) (.operator opcode)
        values checks) with
    | some _ => simp [hTrap] at rest
    | none =>
      simp only [hTrap, Option.isSome_none, Bool.false_eq_true, ↓reduceIte] at rest
      cases addresses with
      | cons _ _ => simp at rest
      | nil =>
        simp only [List.isEmpty_nil, Bool.not_true, Bool.false_eq_true, ↓reduceIte] at rest
        obtain ⟨result, hOp, rest⟩ := Option.bind_eq_some_iff.mp rest
        obtain ⟨stored, hWrite, hEq⟩ := Option.bind_eq_some_iff.mp rest
        cases Option.some.inj hEq
        obtain ⟨outcome, hExh⟩ := paramOutcome_of_writeParams hWrite
        refine ⟨⟨values, afterReads, [], result, [],
          Interfaces.Memory.operationStore (Interfaces.Memory.prepareAddresses afterReads []) false,
          stored, hRead, hTrap, rfl, execEarlyOp_sound hOp, rfl, ?_, rfl⟩, ?_⟩
        · simp only [Bool.or_true, ↓reduceIte]
          exact outcome
        · have read := readArgs_exhausted hRead
          exact hExh.trans read
  | addWithOverflow t dst flag lhs rhs =>
    dsimp only [instruction] at h
    split at h
    · rename_i guards
      obtain ⟨hInt, hBool, hDisjoint⟩ := guards
      obtain ⟨⟨lv, afterLhs⟩, hLhs, rest⟩ := Option.bind_eq_some_iff.mp h
      obtain ⟨⟨rv, afterReads⟩, hRhs, rest⟩ := Option.bind_eq_some_iff.mp rest
      obtain ⟨x, hx, rest⟩ := Option.bind_eq_some_iff.mp rest
      obtain ⟨y, hy, rest⟩ := Option.bind_eq_some_iff.mp rest
      obtain ⟨stored, hWrite, hEq⟩ := Option.bind_eq_some_iff.mp rest
      cases Option.some.inj hEq
      obtain ⟨outcome, hExh⟩ := paramOutcome_of_writeParams hWrite
      refine ⟨⟨hInt, hBool, hDisjoint, lv, afterLhs, rv, afterReads, x, y, stored, hLhs, hRhs,
        intPayload_eq hx, intPayload_eq hy, ?_, rfl⟩, ?_⟩
      · simp only [Bool.or_true, ↓reduceIte]
        exact outcome
      · exact hExh.trans ((Interfaces.Memory.readValue_frame hRhs).resourceExhausted.trans
          (Interfaces.Memory.readValue_frame hLhs).resourceExhausted)
    · cases h
  | assign | endLifetime | destructure | call => cases h

/-- One step of the evaluated subset from a running state of the register view: the located
instruction at the PC, or the block's terminator once the PC is past the lowered body. -/
def step (rv : View slice profile) (state : State slice profile) : Option (State slice profile) :=
  if state.resourceExhausted then none
  else match rv.bodyAt state.frame state.block, rv.metaView.blockAt state with
    | some body, some block =>
      match body[state.instruction]? with
      | some (.located _ inst) => instruction rv.metaView state inst
      | some (.synthetic _ _) => none
      | none =>
        if state.instruction = body.length then control rv.metaView state block.ending else none
    | _, _ => none

/-- **Each evaluated step is a step of the register view.** -/
theorem step_sound {rv : View slice profile} {state next : State slice profile}
    (h : step rv state = some next) : rv.Step state next := by
  unfold step at h
  cases hExh : state.resourceExhausted with
  | true => simp [hExh] at h
  | false =>
    simp only [hExh, Bool.false_eq_true, ↓reduceIte] at h
    cases hBody : rv.bodyAt state.frame state.block with
    | none => simp [hBody] at h
    | some body =>
      cases hBlock : rv.metaView.blockAt state with
      | none => simp [hBody, hBlock] at h
      | some block =>
        simp only [hBody, hBlock] at h
        have outcome : rv.StepOutcome state next false ∧ next.resourceExhausted = false := by
          cases hOp : body[state.instruction]? with
          | some op =>
            rw [hOp] at h
            cases op with
            | located origin inst =>
              obtain ⟨tick, hNext⟩ := instruction_sound h
              exact ⟨⟨body, block, hBody, hBlock, by rw [hOp]; exact tick⟩, hNext.trans hExh⟩
            | synthetic => cases h
          | none =>
            rw [hOp] at h
            dsimp only at h
            split at h
            · rename_i hPC
              obtain ⟨tick, hNext⟩ := control_sound h
              exact ⟨⟨body, block, hBody, hBlock, by rw [hOp]; exact ⟨hPC, tick⟩⟩, hNext.trans hExh⟩
            · cases h
        unfold RegView.Step
        simp only [hExh, outcome.2, Bool.false_eq_true, ↓reduceIte]
        exact outcome.1

/-! ## The evaluator -/

/-- Why an evaluation produced no observation. -/
inductive Refusal where
  /-- The step bound ran out before a hosted result. -/
  | fuel
  /-- No hosted result, and the next step is outside the evaluated subset (or stuck). -/
  | unsupported
  deriving DecidableEq, Repr

/-- Run from `state` for at most `fuel` steps: the semantics' hosted result if there is one,
otherwise one evaluated step. -/
def run (rv : View slice profile) :
    Nat → State slice profile → Except Refusal ConcreteSpec.Transition.Observation
  | 0, _ => .error .fuel
  | fuel + 1, state =>
    match rv.hostedResult state with
    | some observation => .ok observation
    | none =>
      match step rv state with
      | some next => run rv fuel next
      | none => .error .unsupported

/-- Evaluate a BIR program from the entry state of its register view. -/
def evaluate (bir : Program slice profile) (fuel : Nat) :
    Except Refusal ConcreteSpec.Transition.Observation :=
  run (bir.regView (language := sliceLanguage slice)) fuel
    (bir.regView (language := sliceLanguage slice)).entryState

theorem run_sound {bir : Program slice profile} :
    ∀ {fuel : Nat} {state : State slice profile} {o : ConcreteSpec.Transition.Observation},
      run (bir.regView (language := sliceLanguage slice)) fuel state = .ok o →
      ∃ q, Steps ((Interfaces.BIR.Execution (language := sliceLanguage slice)).step bir) state q ∧
        (Interfaces.BIR.Execution (language := sliceLanguage slice)).result bir q o
  | 0, _, _, h => by cases h
  | fuel + 1, state, o, h => by
    unfold run at h
    cases hRes : (bir.regView (language := sliceLanguage slice)).hostedResult state with
    | some observation =>
      rw [hRes] at h
      cases h
      exact ⟨state, .nil _, Interfaces.BIR.execution_result_iff.mpr hRes⟩
    | none =>
      rw [hRes] at h
      dsimp only at h
      cases hStep : step (bir.regView (language := sliceLanguage slice)) state with
      | none => rw [hStep] at h; cases h
      | some next =>
        rw [hStep] at h
        obtain ⟨q, path, result⟩ := run_sound h
        exact ⟨q, .cons (Interfaces.BIR.execution_step_iff.mpr (step_sound hStep)) path, result⟩

/-- **Soundness**: a successful evaluation is an execution of the registered BIR semantics
with that observation. -/
theorem evaluate_sound {bir : Program slice profile} {fuel : Nat}
    {o : ConcreteSpec.Transition.Observation}
    (h : evaluate bir fuel = .ok o) :
    (Interfaces.BIR.Execution (language := sliceLanguage slice)).observes bir o := by
  obtain ⟨q, path, result⟩ := run_sound h
  exact ⟨q, ⟨_, Interfaces.BIR.execution_initial_iff.mpr rfl, path⟩, result⟩

/-! ## The result word of an observation -/

/-- The trap-table slot a trapped observation of `bir` names: the one entry of that kind whose
origin resolves to the observed site (`runtimeSite`), or nothing if none or several do. -/
def trapSlot (bir : Program slice profile) (kind : TrapKind)
    (site : ConcreteSpec.Transition.DiagnosticSite) : Option Nat :=
  match (List.range bir.sites.size).filter (fun slot =>
      match bir.sites[slot]? with
      | some entry => entry.kind == kind && runtimeSite bir.project entry.origin == some site
      | none => false) with
  | [slot] => some slot
  | _ => none

/-- The LCB return word that encodes an observation of `bir` under the registered return-word
ABI: an exit status as `LCBWordLemmas.exitWordBits`, a trap as `trapWordBits` of its slot.
`LCBWordLemmas.decodeReturnWord` reads either back. -/
def resultWord (bir : Program slice profile) : ConcreteSpec.Transition.Observation → Option (BitVec 32)
  | .returned status _ => some (Backend.LCBWordLemmas.exitWordBits status.toNat)
  | .trapped _ kind site _ => (trapSlot bir kind site).map Backend.LCBWordLemmas.trapWordBits
  | _ => none

end Concrete.BIR.Evaluate
