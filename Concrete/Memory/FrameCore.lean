import Concrete.Memory.Lowering
import Concrete.Memory.TransferProgress

/-!
# The ceiling-free core of the `Memory` state invariant

`Memory.FrameCore f` holds for one activation `f` when its live roots are duplicate-free, its
materialized keys are duplicate-free, and every materialized root is live. `Memory.StateCore q`
asks it of the running activation and of each saved caller.

These facts need no hypothesis on the language or the program, and they survive every
primitive at **any** allocator ceiling. Each primitive has one preservation lemma here, generic
in the `memory` it runs on and in the ceiling, so the same lemmas serve `Memory`, the register
view's metadata, `SSA` and `BIR`, and the hypothetical parameter writes at the transfer ceiling.

Each fact has one owner:
- the spike's `Memory.FrameWF` (`SSARenamingStateWF`) extends `FrameCore`; its own fields are
  the facts whose preservation needs a hypothesis;
- `ResidentHandles` (`Refinement`) holds only the heap facts at the physical ceiling and takes
  `StateCore` as a premise instead of restating it.
-/

namespace Concrete.Memory

open ConcreteSpec.Core

/-! ## List helpers shared by the core and the resident layer -/

theorem alist_erase_sublist {α β : Type} [DecidableEq α] (xs : AList α β) (k : α) :
    (AList.erase xs k).Sublist xs := by
  induction xs with
  | nil => exact .slnil
  | cons x rest ih =>
    simp only [AList.erase]
    split
    · exact ih.cons x
    · exact ih.cons_cons x

theorem erase_mem_iff_nodup {α : Type} [BEq α] [LawfulBEq α] {xs : List α}
    (hnd : xs.Nodup) (x y : α) : y ∈ xs.erase x ↔ y ∈ xs ∧ y ≠ x := by
  induction xs with
  | nil => simp
  | cons a rest ih =>
    obtain ⟨hnot, hrest⟩ := List.nodup_cons.mp hnd
    simp only [List.erase_cons]
    cases hbeq : (a == x) with
    | true =>
      have rfl_ax : a = x := eq_of_beq hbeq
      subst rfl_ax
      simp only [↓reduceIte, List.mem_cons]
      exact ⟨fun hy => ⟨.inr hy, fun h => hnot (h ▸ hy)⟩,
        fun ⟨h1, h2⟩ => h1.elim (fun h => (h2 h).elim) id⟩
    | false =>
      have hne : a ≠ x := ne_of_beq_false hbeq
      simp only [Bool.false_eq_true, ↓reduceIte, List.mem_cons, ih hrest]
      exact ⟨fun h => h.elim (fun h => ⟨.inl h, h ▸ hne⟩) (fun ⟨hm, hn⟩ => ⟨.inr hm, hn⟩),
        fun ⟨h1, h2⟩ => h1.elim .inl (fun hm => .inr ⟨hm, h2⟩)⟩

/-- Membership in an erased association list. -/
theorem alist_erase_mem_iff {α β : Type} [DecidableEq α] (xs : AList α β) (k : α)
    (e : α × β) : e ∈ AList.erase xs k ↔ e ∈ xs ∧ e.1 ≠ k := by
  induction xs with
  | nil => simp [AList.erase]
  | cons x rest ih =>
    simp only [AList.erase]
    split
    · rename_i hx
      rw [ih]
      exact ⟨fun ⟨hm, hn⟩ => ⟨.tail _ hm, hn⟩,
        fun ⟨hm, hn⟩ => (List.mem_cons.mp hm).elim (fun h => (hn (h ▸ hx)).elim) (fun h => ⟨h, hn⟩)⟩
    · rename_i hx
      simp only [List.mem_cons, ih]
      exact ⟨fun h => h.elim (fun he => ⟨.inl he, he ▸ hx⟩) (fun ⟨hm, hn⟩ => ⟨.inr hm, hn⟩),
        fun ⟨h1, h2⟩ => h1.elim .inl (fun hm => .inr ⟨hm, h2⟩)⟩

end Concrete.Memory

namespace Concrete.Interfaces.Memory

open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **The ceiling-free core of one activation.** -/
structure FrameCore {Value : Type} (f : MemoryFrame Value) : Prop where
  liveNodup : f.live.Nodup
  matNodup : (List.map Prod.fst f.materialized).Nodup
  matSubLive : ∀ place range, (place, range) ∈ f.materialized → place ∈ f.live

/-- **The ceiling-free core of a state**: the running activation and every saved caller. -/
structure StateCore (q : MemoryRegisters language profile) : Prop where
  current : FrameCore q.toMemoryFrame
  callers : ∀ c ∈ q.callers, FrameCore c.caller

/-- The core is decidable, so a concrete witness state discharges it with `decide`. -/
instance FrameCore.decidable {Value : Type} (f : MemoryFrame Value) : Decidable (FrameCore f) :=
  decidable_of_iff (f.live.Nodup ∧ (List.map Prod.fst f.materialized).Nodup ∧
      ∀ e ∈ f.materialized, e.1 ∈ f.live)
    ⟨fun ⟨a, b, c⟩ => ⟨a, b, fun p r h => c (p, r) h⟩, fun ⟨a, b, c⟩ => ⟨a, b, fun e h => c e.1 e.2 h⟩⟩

theorem FrameCore.congr {Value : Type} {f f' : MemoryFrame Value} (h : FrameCore f)
    (hL : f'.live = f.live := by rfl) (hM : f'.materialized = f.materialized := by rfl) :
    FrameCore f' :=
  ⟨hL ▸ h.liveNodup, hM ▸ h.matNodup, fun p r hm => hL ▸ h.matSubLive p r (hM ▸ hm)⟩

/-- The fresh frame of a callee. -/
theorem FrameCore.empty {Value : Type} (fn : FnId) (b : BlockId) (i : Nat) :
    FrameCore (⟨fn, b, i, [], [], [], [], [], [], []⟩ : MemoryFrame Value) :=
  ⟨.nil, .nil, fun _ _ h => nomatch h⟩

theorem StateCore.congr {q q' : MemoryRegisters language profile} (h : StateCore q)
    (hL : q'.live = q.live := by rfl) (hM : q'.materialized = q.materialized := by rfl)
    (hC : q'.callers = q.callers := by rfl) : StateCore q' :=
  ⟨h.current.congr hL hM, fun c hc => h.callers c (hC ▸ hc)⟩

/-- A state without live roots, materialized handles or callers (an initial state). -/
theorem StateCore.of_empty {q : MemoryRegisters language profile}
    (hL : q.live = []) (hM : q.materialized = []) (hC : q.callers = []) : StateCore q :=
  ⟨⟨hL ▸ .nil, hM ▸ .nil, fun _ _ h => by rw [hM] at h; cases h⟩,
    fun _ h => by rw [hC] at h; cases h⟩

/-! ## Primitives -/

/-- A write changes neither the live roots, the materialized handles nor the callers. -/
theorem writeValue_layout {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {ty : language.operands.Ty} {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {c : Nat} (h : memory.writeValue s p v c = some n) :
    n.live = s.live ∧ n.materialized = s.materialized ∧ n.callers = s.callers := by
  unfold Concrete.Interfaces.Memory.writeValue at h
  dsimp only at h
  split at h
  · cases h
  cases hA : memory.authorizeWrite s p c with
  | none => rw [hA] at h; cases h
  | some owners =>
    rw [hA] at h
    simp only [bind, Option.bind] at h
    split at h
    · split at h
      · cases h
      · cases h; exact ⟨rfl, rfl, rfl⟩
    · split at h
      · split at h
        · cases h
        · cases h; exact ⟨rfl, rfl, rfl⟩
      · split at h
        · cases h
        · cases hb : byteRuns profile.memoryTarget ty v with
          | none => simp only [hb] at h; cases h
          | some runs =>
            simp only [hb] at h
            split at h
            · cases h
            · cases h; exact ⟨rfl, rfl, rfl⟩

theorem StateCore.readValue {memory : Memory lang profile} {s s' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {rd : MemoryRead language.operands.Ty lang.literal ty}
    {v : language.operands.Val} (h : StateCore s) (hR : memory.readValue s rd = some (v, s')) :
    StateCore s' :=
  have hF := readValue_frame hR
  h.congr (Concrete.Memory.readValue_live memory s s' rd hR) hF.materialized hF.callers

theorem StateCore.readOperands {memory : Memory lang profile}
    {ops : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s s' : MemoryRegisters language profile} {vs : List language.operands.Val}
    (h : StateCore s) (hR : memory.readOperands ops s = some (vs, s')) : StateCore s' :=
  have hF := readOperands_frame hR
  have hL : s'.live = s.live := by
    induction ops generalizing s vs with
    | nil => cases hR; rfl
    | cons op rest ih =>
      obtain ⟨ty, op⟩ := op
      obtain ⟨⟨_, mid⟩, h1, h2⟩ := Option.bind_eq_some_iff.mp hR
      obtain ⟨⟨_, fin⟩, h3, eq⟩ := Option.bind_eq_some_iff.mp h2
      cases eq
      exact (ih (h.readValue h1) h3 (readOperands_frame h3)).trans
        (Concrete.Memory.readValue_live memory s mid op h1)
  h.congr hL hF.materialized hF.callers

theorem StateCore.readArgs {memory : Memory lang profile}
    {types : List language.operands.Ty} {args : Args (MemoryRead language.operands.Ty lang.literal) types}
    {s s' : MemoryRegisters language profile} {vs : List language.operands.Val}
    (h : StateCore s) (hR : memory.readArgs args s = some (vs, s')) : StateCore s' := by
  induction args generalizing s vs with
  | nil => cases hR; exact h
  | cons rd rest ih =>
    obtain ⟨⟨_, mid⟩, h1, h2⟩ := Option.bind_eq_some_iff.mp hR
    obtain ⟨⟨_, fin⟩, h3, eq⟩ := Option.bind_eq_some_iff.mp h2
    cases eq
    exact ih (h.readValue h1) h3

theorem StateCore.prepareAddresses {addrs : List (Sigma (MemoryPlace language.operands.Ty))}
    {s : MemoryRegisters language profile} (h : StateCore s) :
    StateCore (Concrete.Interfaces.Memory.prepareAddresses s addrs) := by
  unfold Concrete.Interfaces.Memory.prepareAddresses
  induction addrs generalizing s with
  | nil => exact h
  | cons a rest ih =>
    simp only [List.foldl_cons]
    apply ih
    split
    · exact h
    · exact h.congr

theorem StateCore.applyOperation {s : MemoryRegisters language profile} {logical : Bool}
    {st : OperationStore language.operands.Val} (h : StateCore s) :
    StateCore (Concrete.Interfaces.Memory.applyOperation s logical st) := by
  refine ⟨?_, fun c hc => ?_⟩
  · cases logical <;> exact h.current.congr
  · simp only [Concrete.Interfaces.Memory.applyOperation, List.mem_map] at hc
    obtain ⟨c0, hc0, rfl⟩ := hc
    cases logical <;> exact (h.callers c0 hc0).congr

theorem StateCore.writeValue {memory : Memory lang profile} {s s' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {c : Nat} (h : StateCore s) (hW : memory.writeValue s p v c = some s') : StateCore s' :=
  have hl := writeValue_layout hW
  h.congr hl.1 hl.2.1 hl.2.2

theorem StateCore.writes {memory : Memory lang profile} {s s' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {c : Nat} (h : StateCore s) (hW : memory.Writes s p v s' c) : StateCore s' :=
  h.writeValue hW.2.2.1

theorem StateCore.begins {memory : Memory lang profile} {s s' : MemoryRegisters language profile}
    {root : PlaceId} {c : Nat} (h : StateCore s) (hB : memory.Begins s root s' c) : StateCore s' := by
  have hfresh := hB.1
  have hLN : (root :: s.live).Nodup := List.nodup_cons.mpr ⟨hfresh, h.current.liveNodup⟩
  have hSub : ∀ p r, (p, r) ∈ s.materialized → p ∈ root :: s.live :=
    fun p r hm => .tail _ (h.current.matSubLive p r hm)
  rcases hB.2 with ⟨_, rfl⟩ | ⟨_, l, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩
  · exact ⟨⟨hLN, h.current.matNodup, hSub⟩, h.callers⟩
  · exact ⟨⟨hLN, h.current.matNodup, hSub⟩, h.callers⟩
  · refine ⟨⟨hLN, List.nodup_cons.mpr ⟨?_, h.current.matNodup⟩, ?_⟩, h.callers⟩
    · intro hm
      obtain ⟨⟨p, r⟩, hpr, hp⟩ := List.mem_map.mp hm
      dsimp only at hp; subst hp
      exact hfresh (h.current.matSubLive p r hpr)
    · intro p r hm
      rcases List.mem_cons.mp hm with hEq | hTail
      · cases hEq; exact .head _
      · exact hSub p r hTail

/-- The start of a parameter write (`WriteParams.cons`: the root is live already, or it begins). -/
theorem StateCore.start {memory : Memory lang profile} {s s' : MemoryRegisters language profile}
    {root : PlaceId} {c : Nat} (h : StateCore s)
    (hS : if s.live.contains root then s' = s else memory.Begins s root s' c) : StateCore s' := by
  split at hS
  · subst hS; exact h
  · exact h.begins hS

/-- Parameter writes keep the core at any ceiling, including an exhausted prefix. -/
theorem StateCore.writeParams {memory : Memory lang profile} {c : Nat}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s s' : MemoryRegisters language profile} {ex : Bool}
    (h : StateCore s) (hP : memory.WriteParams ps vs s s' ex c) : StateCore s' := by
  induction hP with
  | nil _ => exact h
  | cons hStart hW _ ih => exact ih ((h.start hStart).writes hW)
  | exhausted _ => exact h

theorem StateCore.paramOutcome {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s s' : MemoryRegisters language profile} {ex : Bool}
    (h : StateCore s) (hP : memory.ParamOutcome ps vs s s' ex) : StateCore s' := by
  unfold Concrete.Interfaces.Memory.ParamOutcome at hP
  split at hP
  · exact h.writeParams hP.1
  · exact h.writeParams hP

/-- The frame left by ending `place`: both lists lose `place`. -/
theorem FrameCore.erase {Value : Type} {f f' : MemoryFrame Value} {place : PlaceId} (h : FrameCore f)
    (hL : f'.live = f.live.erase place) (hM : f'.materialized = AList.erase f.materialized place) :
    FrameCore f' := by
  have hSub := Concrete.Memory.alist_erase_sublist f.materialized place
  refine ⟨hL ▸ h.liveNodup.erase place, hM ▸ (hSub.map Prod.fst).nodup h.matNodup, ?_⟩
  intro p r hm
  rw [hM] at hm
  rw [hL]
  obtain ⟨hm0, hne⟩ := (Concrete.Memory.alist_erase_mem_iff f.materialized place (p, r)).mp hm
  exact (Concrete.Memory.erase_mem_iff_nodup h.liveNodup place p).mpr ⟨h.matSubLive p r hm0, hne⟩

theorem StateCore.ends {memory : Memory lang profile} {s s' : MemoryRegisters language profile}
    {place : PlaceId} (h : StateCore s) (he : memory.Ends s place s') : StateCore s' := by
  rcases he.2 with ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;>
    exact ⟨h.current.erase rfl rfl, h.callers⟩

theorem StateCore.endLocals {memory : Memory lang profile} {places : List PlaceId}
    {s s' : MemoryRegisters language profile} (h : StateCore s) (he : memory.EndLocals places s s') :
    StateCore s' := by
  induction he with
  | nil _ => exact h
  | cons step _ ih => exact ih (h.ends step)

/-- Ending every live root clears the materialized handles. -/
theorem endLocals_clears_materialized {memory : Memory lang profile}
    {places : List PlaceId} {q ended : MemoryRegisters language profile}
    (hsub : ∀ p r, (p, r) ∈ q.materialized → p ∈ places)
    (hel : memory.EndLocals places q ended) :
    ended.materialized = [] := by
  induction hel with
  | nil s =>
    cases hmat : s.materialized with
    | nil => rfl
    | cons e _ => exact (List.not_mem_nil (hsub e.1 e.2 (hmat ▸ .head _))).elim
  | @cons place rest s mid fin hstep _ ih =>
    apply ih
    intro p r hm
    have hmatEq : mid.materialized = AList.erase s.materialized place := by
      rcases hstep.2 with ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;> rfl
    rw [hmatEq] at hm
    obtain ⟨hm0, hne⟩ := (Concrete.Memory.alist_erase_mem_iff s.materialized place (p, r)).mp hm
    rcases List.mem_cons.mp (hsub p r hm0) with rfl | hrest
    · exact (hne rfl).elim
    · exact hrest

/-- The resumed caller of a return, after the callee's locals end. -/
theorem StateCore.resume {ended : MemoryRegisters language profile} {caller rest}
    (h : StateCore ended) (hc : ended.callers = caller :: rest) :
    StateCore (ReturnAt.resume caller rest ended) :=
  ⟨h.callers caller (hc ▸ List.mem_cons_self), fun c hm => h.callers c (hc ▸ List.mem_cons_of_mem _ hm)⟩

/-- The resumed caller at a `ReturnAt`. -/
theorem StateCore.returnAt {memory : Memory lang profile} {q read ended : MemoryRegisters language profile}
    {operand caller rest vs} (h : StateCore q)
    (ret : memory.ReturnAt (language := language) q read ended operand caller rest vs) :
    StateCore (ReturnAt.resume caller rest ended) :=
  ((h.readOperands ret.args).endLocals ret.release).resume
    (ret.release.frame.2.2.2.1.trans ((readOperands_frame ret.args).callers.trans ret.callers))

/-! ## Steps -/

theorem StateCore.transfer {memory : Memory lang profile}
    {edge : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (h : StateCore s) (hT : memory.Transfer edge s n ex) : StateCore n := by
  obtain ⟨values, afterRead, block, hR, _, _, hP⟩ := hT
  exact StateCore.paramOutcome (h.readOperands hR).congr hP

theorem StateCore.call {memory : Memory lang profile} {callee : FnId}
    {dst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {args : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (h : StateCore s) (hC : memory.Call callee dst args s n ex) : StateCore n := by
  obtain ⟨values, afterRead, graph, entry, hR, _, _, _, hP⟩ := hC
  have h1 := h.readOperands hR
  refine StateCore.paramOutcome ⟨FrameCore.empty _ _ _, fun c hc => ?_⟩ hP
  rcases List.mem_cons.mp hc with rfl | hc
  · exact h1.current.congr
  · exact h1.callers c hc

theorem StateCore.ret {memory : Memory lang profile}
    {operand : Option (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (h : StateCore s) (hRet : memory.Return operand s n ex) : StateCore n := by
  obtain ⟨caller, rest, values, afterRead, ended, hCs, hR, hE, _, hP⟩ := hRet
  have hCallEq : ended.callers = caller :: rest :=
    hE.frame.2.2.2.1.trans ((readOperands_frame hR).callers.trans hCs)
  exact StateCore.paramOutcome (((h.readOperands hR).endLocals hE).resume hCallEq) hP

theorem StateCore.dst {memory : Memory lang profile} {sd : Bool}
    {ty : language.operands.Ty} {dst : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {s s' : MemoryRegisters language profile} (h : StateCore s)
    (hW : if (false || sd) = true then memory.ParamOutcome [⟨ty, dst⟩] [v] s s' false
      else if false = true then False else memory.Writes s dst v s') : StateCore s' := by
  cases sd with
  | true => simp only [Bool.false_or, ↓reduceIte] at hW; exact h.paramOutcome hW
  | false => exact h.writes hW

/-- A physical instruction step (`logical = false`), for either `startDefinitions`. -/
theorem StateCore.instStep {memory : Memory lang profile} {sd : Bool}
    {inst : MemoryInst lang} {s n : MemoryRegisters language profile}
    (h : StateCore s) (hS : memory.InstructionStepWith s n false sd inst false) : StateCore n := by
  cases inst with
  | bind dst src =>
    obtain ⟨value, afterRead, stored, hR, hW, rfl⟩ := hS
    exact ((h.readValue hR).dst hW).congr
  | assign dst src =>
    simp only [Concrete.Interfaces.Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at hS
    obtain ⟨value, afterRead, stored, hR, hW, rfl⟩ := hS
    exact ((h.readValue hR).writes hW).congr
  | op dst f args checks addrs =>
    obtain ⟨values, afterReads, operands, result, effects, changed, stored, hA, _, _, _, _, hW, rfl⟩ := hS
    have h3 : StateCore (Concrete.Interfaces.Memory.applyOperation
        (Concrete.Interfaces.Memory.prepareAddresses afterReads addrs) false changed) :=
      (h.readArgs hA).prepareAddresses.applyOperation
    exact (h3.dst hW).congr
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, lv, afterLhs, rv, afterReads, x, y, stored, hL, hR, _, _, hW, rfl⟩ := hS
    have h1 := (h.readValue hL).readValue hR
    cases sd with
    | true => simp only [Bool.false_or, ↓reduceIte] at hW; exact (h1.paramOutcome hW).congr
    | false =>
      simp only [Bool.false_or, Bool.false_eq_true, ↓reduceIte] at hW
      obtain ⟨mid, hw1, hw2⟩ := hW
      exact ((h1.writes hw1).writes hw2).congr
  | beginLifetime place =>
    simp only [Concrete.Interfaces.Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at hS
    obtain ⟨started, hB, rfl⟩ := hS
    exact (h.begins hB).congr
  | endLifetime place =>
    simp only [Concrete.Interfaces.Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at hS
    obtain ⟨ended, hE, rfl⟩ := hS
    exact (h.ends hE).congr
  | destructure src bindings =>
    obtain ⟨value, afterRead, fields, stored, hR, _, _, hP, rfl⟩ := hS
    exact ((h.readValue hR).paramOutcome hP).congr
  | call callee dst args checks => exact h.call hS.2

theorem StateCore.controlStep {memory : Memory lang profile} {ending : MemoryTerm lang}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (h : StateCore s) (hS : memory.ControlStep s n ending ex) : StateCore n := by
  cases ending with
  | jump edge => exact h.transfer hS
  | branch test yes no =>
    obtain ⟨value, afterRead, flag, hR, _, hT⟩ := hS
    exact (h.readValue hR).transfer hT
  | ret value => exact h.ret hS
  | trap => exact hS.elim
  | invalid => exact hS.elim

theorem StateCore.stepOutcome {memory : Memory lang profile} {sd : Bool}
    {s n : MemoryRegisters language profile}
    (h : StateCore s) (hS : memory.StepOutcome s n false sd) : StateCore n := by
  obtain ⟨block, _, hB⟩ := hS
  split at hB
  · exact h.instStep hB
  · exact h.controlStep hB.2

/-- **Every `Memory` step keeps the core**, for either `startDefinitions`, with no hypothesis. -/
theorem StateCore.step {memory : Memory lang profile} {sd : Bool}
    {q n : MemoryRegisters language profile}
    (h : StateCore q) (hS : memory.Step q n sd) : StateCore n := by
  unfold Concrete.Interfaces.Memory.Step at hS
  split at hS
  · exact hS.elim
  · split at hS
    · obtain ⟨rfl, -⟩ := hS
      exact h.congr
    · exact h.stepOutcome hS

end Concrete.Interfaces.Memory
