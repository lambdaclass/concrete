import Concrete.Memory.SSARenamingReturn

/-!
# `Memory.StateWF` is a reachable invariant (IR1 spike, unsealed)

This file proves that the state invariant `Memory.StateWF` (`SSARenamingStateWF`) holds at
`Memory.Initial` and is preserved by every `Memory.Step` and every register-view
`SpikeRegView.Step`. Each primitive of the sealed semantics has one preservation lemma, generic
in the `memory` it runs on, and both step relations are proved from the same lemmas. The
primitive lemmas live next to their first users, so that the relational proofs can take the
unary facts of intermediate states from them:

- in `SSARenamingStateWF`: the frame transports `FrameWF.transport`, `FrameWF.congr`,
  `StateWF.of_frame`, `StateWF.congr`, and `StateWF.of_unaddressed` for witness states;
- in `SSARenamingSpike`: reads (`StateWF.readValue`, `StateWF.readOperands`,
  `StateWF.readArgs`), writes (`StateWF.writeValue` of a valid place, `StateWF.writes`,
  `StateWF.writeParams`, `StateWF.paramOutcome`), begins (`StateWF.start`, `StateWF.begins`),
  operations (`StateWF.prepareAddresses`, `StateWF.prepareAddresses_mat`,
  `StateWF.applyOperation`), `StateWF.transfer`, and the register view's synthetic load
  (`SpikeRegView.stateWF_load`);
- in `SSARenamingCall`: the fresh callee state (`StateWF.calleeStart`);
- in `SSARenamingReturn`: lifetime ends (`StateWF.ends`, `StateWF.endLocals`).

This file adds:

- steps: `StateWF.instStep` (physical, either `startDefinitions`), `StateWF.call`,
  `StateWF.ret`, `StateWF.controlStep`, `StateWF.stepOutcome`;
- `Memory.StateWF.initial`, `Memory.StateWF.step`, `Memory.StateWF.steps`;
- `SpikeRegView.stateWF_step`, `SpikeRegView.stateWF_steps`.

Two hypotheses enter: `PreservesOwnIdsBounded language` (the opaque `language.operation`
keeps ownership identities bounded) and the static wholeness of the program's places
(`Memory.VirtualPlacesWhole`, `SpikeRegView.VirtualPlacesWhole`): the fetched op's or terminator's
reads are whole (a field move out of a virtual root would record a moved field for it).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open Concrete.Contracts (Steps)
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section StateWFStep

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

local instance instTyDecEqStateWF : DecidableEq language.operands.Ty := language.typeDecidableEq

namespace StateWFLemmas

theorem mapM_isSome {α β : Type} {f : α → Option β} :
    ∀ {l : List α} {r : List β}, l.mapM f = some r → ∀ a ∈ l, (f a).isSome = true
  | [], _, _, a, ha => nomatch ha
  | x :: xs, r, h, a, ha => by
    rw [List.mapM_cons] at h
    obtain ⟨b, hb, h⟩ := Option.bind_eq_some_iff.mp h
    obtain ⟨bs, hbs, _⟩ := Option.bind_eq_some_iff.mp h
    rcases List.mem_cons.mp ha with rfl | ha
    · rw [hb]; rfl
    · exact mapM_isSome hbs a ha

end StateWFLemmas

open StateWFLemmas

/-! ## Instruction steps -/

theorem _root_.Concrete.Interfaces.Memory.StateWF.dst {memory : Memory lang profile} {sd : Bool}
    {ty : language.operands.Ty} {dst : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {s s' : MemoryRegisters language profile} (h : memory.StateWF s)
    (hW : if (false || sd) = true then memory.ParamOutcome [⟨ty, dst⟩] [v] s s' false
      else if false = true then False else memory.Writes s dst v s') : memory.StateWF s' := by
  cases sd with
  | true => simp only [Bool.false_or, ↓reduceIte] at hW; exact h.paramOutcome hW
  | false => exact h.writes hW

theorem _root_.Concrete.Interfaces.Memory.StateWF.call {memory : Memory lang profile}
    {callee : FnId}
    {dst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {args : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (hW : ReadsWhole args) (h : memory.StateWF s) (hC : memory.Call callee dst args s n ex) :
    memory.StateWF n := by
  obtain ⟨values, afterRead, graph, entry, hR, _, _, _, hP⟩ := hC
  have h1 := (h.readOperands hW hR).1
  exact Memory.StateWF.paramOutcome (h1.calleeStart callee graph.entry dst) hP

theorem _root_.Concrete.Interfaces.Memory.StateWF.ret {memory : Memory lang profile}
    {operand : Option (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (hW : ReadsWhole operand.toList) (h : memory.StateWF s) (hRet : memory.Return operand s n ex) :
    memory.StateWF n := by
  obtain ⟨caller, rest, values, afterRead, ended, hCs, hR, hE, _, hP⟩ := hRet
  obtain ⟨h1, n1⟩ := h.readOperands hW hR
  obtain ⟨h2, n2⟩ := h1.endLocals hE
  have hN : s.nextAddressId ≤ ended.nextAddressId := by omega
  refine Memory.StateWF.paramOutcome ?_ hP
  refine ⟨(h.callers caller (hCs ▸ List.mem_cons_self)).mono hN, fun c hc => ?_, h2.ownBounded⟩
  exact (h.callers c (hCs ▸ List.mem_cons_of_mem _ hc)).mono hN

/-- A physical instruction step (`logical = false`), for either `startDefinitions`. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.instStep {memory : Memory lang profile}
    (hOwn : PreservesOwnIdsBounded language) {sd : Bool}
    {inst : MemoryInst lang} {s n : MemoryRegisters language profile}
    (hW : InstWhole inst) (h : memory.StateWF s) (hS : memory.InstructionStepWith s n false sd inst false) :
    memory.StateWF n := by
  cases inst with
  | bind dst src =>
    obtain ⟨value, afterRead, stored, hR, hW', rfl⟩ := hS
    exact ((h.readValue hW.2 hR).dst hW').congr
  | assign dst src =>
    simp only [Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at hS
    obtain ⟨value, afterRead, stored, hR, hW', rfl⟩ := hS
    exact ((h.readValue hW.2 hR).writes hW').congr
  | op dst f args checks addrs =>
    obtain ⟨values, afterReads, operands, result, effects, changed, stored, hA, _, hRes, hOp, _, hW', rfl⟩ := hS
    have h1 := h.readArgs hW.2.1 hA
    have hMat : ∀ o ∈ addrs, memory.classAt afterReads.frame o.2.logical.root ≠ some .virtual := by
      intro o ho
      have hs := mapM_isSome hRes o ho
      cases hr : memory.resolveAddress (Memory.prepareAddresses afterReads addrs) false o with
      | none => rw [hr] at hs; cases hs
      | some a =>
        have hm := (resolveAddress_physical_materialized hr).2
        rw [(prepareAddresses_ctx afterReads addrs).1] at hm
        rw [hm]; exact fun e => by cases e
    have h2 := h1.prepareAddresses hMat
    have h3 := h2.applyOperation (logical := false) (hOwn _ _ _ _ _ _ _ _ _ _ _ hOp h2.ownBounded)
    exact (h3.dst hW').congr
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, lv, afterLhs, rv, afterReads, x, y, stored, hL, hR, _, _, hW', rfl⟩ := hS
    have h1 := (h.readValue hW.2.2.1 hL).readValue hW.2.2.2 hR
    cases sd with
    | true => simp only [Bool.false_or, ↓reduceIte] at hW'; exact (h1.paramOutcome hW').congr
    | false =>
      simp only [Bool.false_or, Bool.false_eq_true, ↓reduceIte] at hW'
      obtain ⟨mid, hw1, hw2⟩ := hW'
      exact ((h1.writes hw1).writes hw2).congr
  | beginLifetime place =>
    simp only [Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at hS
    obtain ⟨started, hB, rfl⟩ := hS
    exact (h.begins hB).congr
  | endLifetime place =>
    simp only [Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at hS
    obtain ⟨ended, hE, rfl⟩ := hS
    exact (h.ends hE).congr
  | destructure src bindings =>
    obtain ⟨value, afterRead, fields, stored, hR, _, _, hP, rfl⟩ := hS
    exact ((h.readValue (by split <;> exact hW.1) hR).paramOutcome hP).congr
  | call callee dst args checks => exact h.call hW.2 hS.2

theorem _root_.Concrete.Interfaces.Memory.StateWF.controlStep {memory : Memory lang profile}
    {ending : MemoryTerm lang}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (hW : TermWhole ending) (h : memory.StateWF s) (hS : memory.ControlStep s n ending ex) :
    memory.StateWF n := by
  cases ending with
  | jump edge => exact h.transfer hW hS
  | branch test yes no =>
    obtain ⟨value, afterRead, flag, hR, _, hT⟩ := hS
    exact (h.readValue hW.1 hR).transfer (by cases flag with | true => exact hW.2.1 | false => exact hW.2.2) hT
  | ret value => exact h.ret (fun a ha => hW a (by simpa using ha)) hS
  | trap => exact hS.elim
  | invalid => exact hS.elim

/-- **Step-level wholeness**: a block a `Memory` state is at names whole virtual places only. -/
theorem _root_.Concrete.Interfaces.Memory.VirtualPlacesWhole.block {memory : Memory lang profile}
    (hVW : memory.VirtualPlacesWhole) {q : MemoryRegisters language profile} {blk : MemoryBlock lang}
    (h : memory.blockAt q = some blk) : BlockWhole blk := by
  obtain ⟨g, hg, hb, -⟩ := blockAt_spec h
  unfold Memory.graphAt at hg
  obtain ⟨⟨locals, g'⟩, hl, he⟩ := Option.map_eq_some_iff.mp hg
  cases he
  exact hVW _ (AList.lookup_mem hl) blk hb

/-- The ops of a register-view body name whole virtual places only. -/
theorem SpikeRegView.VirtualPlacesWhole.body {rv : SpikeRegView lang profile} (hVW : rv.VirtualPlacesWhole)
    {fn : FnId} {b : BlockId} {body : List (MemoryViewOp lang)} (h : rv.bodyAt fn b = some body) :
    ∀ op ∈ body, ViewOpWhole op := by
  unfold SpikeRegView.bodyAt at h
  obtain ⟨bs, hbs, hb⟩ := Option.bind_eq_some_iff.mp h
  exact hVW.2 _ (AList.lookup_mem hbs) _ (AList.lookup_mem hb)

theorem _root_.Concrete.Interfaces.Memory.StateWF.stepOutcome {memory : Memory lang profile}
    (hOwn : PreservesOwnIdsBounded language) (hVW : memory.VirtualPlacesWhole) {sd : Bool}
    {s n : MemoryRegisters language profile}
    (h : memory.StateWF s) (hS : memory.StepOutcome s n false sd) : memory.StateWF n := by
  obtain ⟨block, hBlk, hB⟩ := hS
  have hBW := hVW.block hBlk
  split at hB
  · next op hop => exact h.instStep hOwn (hBW.2.1 op (List.mem_of_getElem? hop)) hB
  · exact h.controlStep hBW.2.2 hB.2

/-! ## The reachable invariant of `Memory` -/

theorem _root_.Concrete.Interfaces.Memory.StateWF.initial {memory : Memory lang profile}
    {q : MemoryRegisters language profile} (hInit : memory.Initial q) : memory.StateWF q := by
  obtain ⟨_, hC, _, _, _, _, hM, hL, hI, hZ, _, _, hO, hA, _, hMv, _⟩ := hInit
  refine ⟨⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩, ?_, ?_⟩
  · exact (Memory.StateCore.of_empty hL hM hC).current
  · show q.initialized.Nodup; rw [hI]; exact List.nodup_nil
  · show ∀ p ∈ q.initialized, p ∈ q.live; rw [hI]; exact fun _ h => nomatch h
  · show ∀ e ∈ q.materialized, _; rw [hM]; exact fun _ h => nomatch h
  · show ∀ e ∈ q.materialized, _; rw [hM]; exact fun _ h => nomatch h
  · intro r _; show AList.lookup q.addressIds r = none; rw [hA]; rfl
  · intro r p _ hm; change (r, p) ∈ q.movedFields at hm; rw [hMv] at hm; exact nomatch hm
  · intro r v hm; change (r, v) ∈ q.zeroValues at hm; rw [hZ] at hm; exact nomatch hm
  · intro x y i hx; change AList.lookup q.addressIds x = some i at hx; rw [hA] at hx; cases hx
  · intro x i hx; change AList.lookup q.addressIds x = some i at hx; rw [hA] at hx; cases hx
  · intro c hc; rw [hC] at hc; exact nomatch hc
  · rw [hO]; exact Own.OwnIdsBounded.empty

/-- **Every `Memory` step preserves `StateWF`**, for either `startDefinitions`, including an
exhausted step (which commits only the exhaustion flag). -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.step {memory : Memory lang profile}
    (hOwn : PreservesOwnIdsBounded language) (hVW : memory.VirtualPlacesWhole) {sd : Bool}
    {q n : MemoryRegisters language profile}
    (h : memory.StateWF q) (hS : memory.Step q n sd) : memory.StateWF n := by
  unfold Memory.Step at hS
  split at hS
  · exact hS.elim
  · split at hS
    · obtain ⟨rfl, -⟩ := hS
      exact h.congr
    · exact h.stepOutcome hOwn hVW hS

theorem _root_.Concrete.Interfaces.Memory.StateWF.steps {memory : Memory lang profile}
    (hOwn : PreservesOwnIdsBounded language) (hVW : memory.VirtualPlacesWhole) {sd : Bool}
    {q n : MemoryRegisters language profile}
    (h : memory.StateWF q) (hS : Steps (fun a b => memory.Step a b sd) q n) :
    memory.StateWF n := by
  induction hS with
  | nil => exact h
  | cons hStep _ ih => exact ih (h.step hOwn hVW hStep)

/-! ## The reachable invariant of the register view -/

theorem SpikeRegView.stateWF_opStep {rv : SpikeRegView lang profile}
    (hOwn : PreservesOwnIdsBounded language)
    {op : MemoryViewOp lang} {s n : MemoryRegisters language profile}
    (hW : ViewOpWhole op) (h : rv.metaView.StateWF s) (hS : rv.opStep s n op false) : rv.metaView.StateWF n := by
  cases op with
  | located o inst => exact h.instStep hOwn hW hS
  | synthetic site synth =>
    cases synth with
    | transfer dests args =>
      obtain ⟨values, afterRead, stored, hR, _, hP, rfl⟩ := hS
      exact ((h.readOperands hW hR).1.paramOutcome hP).congr
    | load mode dst src => exact SpikeRegView.stateWF_load hW.2 h hS

/-- **Every register-view step preserves `StateWF`** of its metadata, from the same primitive
lemmas as `Memory.StateWF.step`: located instructions, synthetic transfers and loads, the
terminator, and an exhausted step. -/
theorem SpikeRegView.stateWF_step {rv : SpikeRegView lang profile}
    (hOwn : PreservesOwnIdsBounded language) (hVW : rv.VirtualPlacesWhole)
    {s n : MemoryRegisters language profile}
    (h : rv.metaView.StateWF s) (hS : rv.Step s n) : rv.metaView.StateWF n := by
  unfold SpikeRegView.Step at hS
  split at hS
  · exact hS.elim
  · split at hS
    · obtain ⟨rfl, -⟩ := hS
      exact h.congr
    · obtain ⟨body, blk, hBody, hBlk, hB⟩ := hS
      split at hB
      · next op hop => exact SpikeRegView.stateWF_opStep hOwn (hVW.body hBody op (List.mem_of_getElem? hop)) h hB
      · exact h.controlStep (hVW.1.block hBlk).2.2 hB.2

theorem SpikeRegView.stateWF_steps {rv : SpikeRegView lang profile}
    (hOwn : PreservesOwnIdsBounded language) (hVW : rv.VirtualPlacesWhole)
    {s n : MemoryRegisters language profile}
    (h : rv.metaView.StateWF s) (hS : Steps rv.Step s n) : rv.metaView.StateWF n := by
  induction hS with
  | nil => exact h
  | cons hStep _ ih => exact ih (SpikeRegView.stateWF_step hOwn hVW h hStep)

/-! ## The reachable heap invariant of the register view

The register view's reachable invariant `StateCore ∧ ResidentHandles` (of its metadata) comes
from its own runs, from the same generic lemmas as `Memory`'s (`ResidentHandles.reachableStep`):
located instructions (`ResidentHandles.instStep`), the synthetic transfer and load
(`SpikeRegView.residentHandles_transfer`, `SpikeRegView.residentHandles_load`), the block ending
(`ResidentHandles.controlStep`), and an exhausted step. No hypothesis enters. -/

theorem SpikeRegView.residentHandles_step {rv : SpikeRegView lang profile}
    {s n : MemoryRegisters language profile}
    (h : Memory.StateCore s ∧ ResidentHandles rv.metaView s) (hS : rv.Step s n) :
    Memory.StateCore n ∧ ResidentHandles rv.metaView n := by
  obtain ⟨hc, hr⟩ := h
  unfold SpikeRegView.Step at hS
  split at hS
  · exact hS.elim
  · split at hS
    · obtain ⟨rfl, -⟩ := hS
      exact ⟨hc.congr, residentHandles_of_same_layout hr⟩
    · obtain ⟨body, blk, _, _, hB⟩ := hS
      split at hB
      · exact ⟨SpikeRegView.stateCore_opStep hc hB, SpikeRegView.residentHandles_opStep hc hr hB⟩
      · exact ⟨hc.controlStep hB.2, ResidentHandles.controlStep hc hr hB.2⟩

theorem SpikeRegView.residentHandles_steps {rv : SpikeRegView lang profile}
    {s n : MemoryRegisters language profile}
    (h : Memory.StateCore s ∧ ResidentHandles rv.metaView s) (hS : Steps rv.Step s n) :
    Memory.StateCore n ∧ ResidentHandles rv.metaView n := by
  induction hS with
  | nil => exact h
  | cons hStep _ ih => exact ih (SpikeRegView.residentHandles_step h hStep)

/-- **The register view's reachable invariants (rd22 task 4).** Every state the register view
reaches from one of its initial states (`SpikeRegView.Initial`, read against `bodies`) satisfies `StateWF` (the physical-step invariant)
and the heap layer `StateCore ∧ ResidentHandles`, each from its own runs: the initial state
(`Memory.StateWF.initial`, `ResidentHandles.initial`), then `SpikeRegView.stateWF_steps` and
`SpikeRegView.residentHandles_steps`. -/
theorem SpikeRegView.reachable {rv : SpikeRegView lang profile}
    (hOwn : PreservesOwnIdsBounded language) (hVW : rv.VirtualPlacesWhole)
    {q₀ n : MemoryRegisters language profile} (hInit : rv.Initial q₀) (hS : Steps rv.Step q₀ n) :
    rv.metaView.StateWF n ∧ Memory.StateCore n ∧ ResidentHandles rv.metaView n := by
  have hWF₀ := Memory.StateWF.initial hInit.1
  obtain ⟨⟨_, hC, _, _, _, _, hM, _, _, _, hB, _⟩, -⟩ := hInit
  have hRes := SpikeRegView.residentHandles_steps ⟨hWF₀.core, ResidentHandles.initial ⟨hM, hB, hC⟩⟩ hS
  exact ⟨SpikeRegView.stateWF_steps hOwn hVW hWF₀ hS, hRes⟩

end StateWFStep

end Concrete.Memory.SSARenamingSpike
