import Concrete.Memory.SSARenamingReturn

/-!
# `Memory.StateWF` is a reachable invariant (IR1 spike, unsealed)

This file proves that the state invariant `Memory.StateWF` (`SSARenamingStateWF`) holds at
`Memory.Initial` and is preserved by every `Memory.Step` and every register-view
`SpikeRegView.Step`. Each primitive of the sealed semantics has one preservation lemma, generic
in the `memory` it runs on, and both step relations are proved from the same lemmas:

- reads: `StateWF.readValue`, `StateWF.readOperands`, `StateWF.readArgs`;
- writes: `StateWF.writeValue` (of a valid place), `StateWF.writes`, `StateWF.writeParams`,
  `StateWF.paramOutcome` (both outcomes);
- lifetimes: `StateWF.begins`, `StateWF.ends`, `StateWF.endLocals`;
- operations: `StateWF.prepareAddresses` (materialized operands), `StateWF.applyOperation`;
- steps: `StateWF.instStep` (physical, either `startDefinitions`), `StateWF.call`,
  `StateWF.ret`, `StateWF.transfer`, `StateWF.controlStep`, `StateWF.stepOutcome`;
- `Memory.StateWF.initial`, `Memory.StateWF.step`, `Memory.StateWF.steps`;
- `SpikeRegView.stateWF_step`, `SpikeRegView.stateWF_steps`.

Two hypotheses enter: `PreservesOwnIdsBounded language` (the opaque `language.operation`
keeps ownership identities bounded) and the static fact `Memory.VirtualRootsFieldless` (a field
move out of a virtual root would record a moved field for a virtual root).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section StateWFStep

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

local instance instTyDecEqStateWF : DecidableEq language.operands.Ty := language.typeDecidableEq

namespace StateWFLemmas

theorem lookup_erase_some {κ α : Type} [DecidableEq κ] {l : AList κ α} {k x : κ} {i : α}
    (h : AList.lookup (AList.erase l k) x = some i) : AList.lookup l x = some i := by
  rw [AList.lookup_erase] at h
  split at h
  · cases h
  · exact h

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

theorem map_fst_map {V : Type} (g : PlaceId × V → PlaceId × V) (l : List (PlaceId × V))
    (hg : ∀ x, (g x).1 = x.1) : (l.map g).map Prod.fst = l.map Prod.fst := by
  induction l with
  | nil => rfl
  | cons x xs ih => simp only [List.map_cons, hg x, ih]

end StateWFLemmas

open StateWFLemmas

/-! ## Transport of a frame and of a state -/

/-- A frame stays well formed when its lists only shrink, except for entries the new frame
justifies itself. -/
theorem _root_.Concrete.Interfaces.Memory.FrameWF.transport {memory : Memory lang profile}
    {f f' : MemoryFrame language.operands.Val} {n n' : Nat} (h : memory.FrameWF f n)
    (hF : f'.frame = f.frame) (hLN : f'.live.Nodup) (hIN : f'.initialized.Nodup)
    (hIL : ∀ p ∈ f'.initialized, p ∈ f'.live)
    (hMat : ∀ e ∈ f'.materialized, e ∈ f.materialized ∨ memory.classAt f.frame e.1 = some .materialized)
    (hAddr : ∀ x i, AList.lookup f'.addressIds x = some i → AList.lookup f.addressIds x = some i)
    (hMoved : ∀ e ∈ f'.movedFields, e ∈ f.movedFields ∨ memory.classAt f.frame e.1 ≠ some .virtual)
    (hZero : ∀ r v, (r, v) ∈ f'.zeroValues →
      (∃ v', (r, v') ∈ f.zeroValues) ∨ memory.classAt f.frame r ≠ some .virtual)
    (hn : n ≤ n') : memory.FrameWF f' n' where
  liveNodup := hLN
  initNodup := hIN
  initLive := hIL
  matKeysMat := fun e he => by
    rw [hF]
    rcases hMat e he with h1 | h1
    · exact h.matKeysMat e h1
    · exact h1
  noVirtAddr := fun root hv => by
    rw [hF] at hv
    cases hl : AList.lookup f'.addressIds root with
    | none => rfl
    | some i =>
      have := hAddr root i hl
      rw [h.noVirtAddr root hv] at this
      cases this
  noVirtMoved := fun root path hv hm => by
    rw [hF] at hv
    rcases hMoved _ hm with h1 | h1
    · exact h.noVirtMoved root path hv h1
    · exact h1 hv
  noVirtZero := fun root val hm hv => by
    rw [hF] at hv
    rcases hZero root val hm with ⟨v', h1⟩ | h1
    · exact h.noVirtZero root v' h1 hv
    · exact h1 hv
  addrDistinct := fun x y i hx hy => h.addrDistinct x y i (hAddr x i hx) (hAddr y i hy)
  addrFresh := fun x i hx => Nat.lt_of_lt_of_le (h.addrFresh x i (hAddr x i hx)) hn

/-- A frame with the same lists (zero-size values up to their values) is well formed. -/
theorem _root_.Concrete.Interfaces.Memory.FrameWF.congr {memory : Memory lang profile}
    {f f' : MemoryFrame language.operands.Val} {n n' : Nat} (h : memory.FrameWF f n)
    (hF : f'.frame = f.frame := by rfl) (hL : f'.live = f.live := by rfl)
    (hI : f'.initialized = f.initialized := by rfl) (hM : f'.materialized = f.materialized := by rfl)
    (hA : f'.addressIds = f.addressIds := by rfl) (hMv : f'.movedFields = f.movedFields := by rfl)
    (hZ : List.map Prod.fst f'.zeroValues = List.map Prod.fst f.zeroValues := by rfl)
    (hn : n ≤ n' := by first | exact Nat.le_refl _ | omega) :
    memory.FrameWF f' n' :=
  h.transport hF (hL ▸ h.liveNodup) (hI ▸ h.initNodup)
    (fun p hp => hL ▸ h.initLive p (hI ▸ hp)) (fun e he => .inl (hM ▸ he))
    (fun x i hx => hA ▸ hx) (fun e he => .inl (hMv ▸ he))
    (fun r v hm => by
      have hk : r ∈ List.map Prod.fst f'.zeroValues := List.mem_map_of_mem (f := Prod.fst) hm
      rw [hZ] at hk
      obtain ⟨⟨r', v'⟩, hm', hr⟩ := List.mem_map.mp hk
      cases hr
      exact .inl ⟨v', hm'⟩) hn

/-- The fresh frame of a callee is well formed. -/
theorem _root_.Concrete.Interfaces.Memory.FrameWF.empty (memory : Memory lang profile) (fn : FnId)
    (b : BlockId) (i n : Nat) :
    memory.FrameWF (⟨fn, b, i, [], [], [], [], [], [], []⟩ : MemoryFrame language.operands.Val) n where
  liveNodup := List.nodup_nil
  initNodup := List.nodup_nil
  initLive := fun _ h => nomatch h
  matKeysMat := fun _ h => nomatch h
  noVirtAddr := fun _ _ => rfl
  noVirtMoved := fun _ _ _ h => nomatch h
  noVirtZero := fun _ _ h => nomatch h
  addrDistinct := fun _ _ _ h => nomatch h
  addrFresh := fun _ _ h => nomatch h

theorem _root_.Concrete.Interfaces.Memory.StateWF.of_frame {memory : Memory lang profile}
    {q q' : MemoryRegisters language profile} (h : memory.StateWF q)
    (hF : memory.FrameWF q'.toMemoryFrame q'.nextAddressId) (hO : Own.OwnIdsBounded q'.ownership)
    (hC : q'.callers = q.callers := by rfl)
    (hN : q.nextAddressId ≤ q'.nextAddressId := by first | exact Nat.le_refl _ | omega) :
    memory.StateWF q' :=
  ⟨hF, fun c hc => (h.callers c (hC ▸ hc)).mono hN, hO⟩

/-- A state with the same frame lists, callers, counter and ownership is well formed. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.congr {memory : Memory lang profile}
    {q q' : MemoryRegisters language profile} (h : memory.StateWF q)
    (hF : q'.frame = q.frame := by rfl) (hL : q'.live = q.live := by rfl)
    (hI : q'.initialized = q.initialized := by rfl) (hM : q'.materialized = q.materialized := by rfl)
    (hA : q'.addressIds = q.addressIds := by rfl) (hMv : q'.movedFields = q.movedFields := by rfl)
    (hZ : List.map Prod.fst q'.zeroValues = List.map Prod.fst q.zeroValues := by rfl)
    (hC : q'.callers = q.callers := by rfl) (hN : q'.nextAddressId = q.nextAddressId := by rfl)
    (hO : q'.ownership = q.ownership := by rfl) : memory.StateWF q' :=
  h.of_frame (h.current.congr hF hL hI hM hA hMv hZ (by omega)) (hO ▸ h.ownBounded) hC (by omega)

/-! ## Reads -/

theorem loadValue_validPlace {memory : Memory lang profile} {s : MemoryRegisters language profile}
    {ty : language.operands.Ty} {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    (h : memory.loadValue s p = some v) : memory.validPlace s p = true := by
  unfold Memory.loadValue at h
  split at h
  · unfold Memory.loadBacking at h
    cases hv : memory.validPlace s p
    · simp [hv] at h
    · rfl
  · cases h

/-- A valid place with a field path is not rooted at a virtual root. -/
theorem validPlace_path_not_virtual {memory : Memory lang profile} (hVF : memory.VirtualRootsFieldless)
    {s : MemoryRegisters language profile} {ty : language.operands.Ty}
    {p : MemoryPlace language.operands.Ty ty} (hV : memory.validPlace s p = true)
    (hP : p.logical.path ≠ []) : memory.classAt s.frame p.logical.root ≠ some .virtual := by
  intro hvirt
  unfold Memory.validPlace at hV
  have hd := (of_decide_eq_true hV).2
  cases hrt : memory.rootType s.frame p.logical.root with
  | none => rw [hrt] at hd; cases hd
  | some rt =>
    rw [hrt] at hd
    obtain ⟨⟨root, path⟩, cls⟩ := p
    cases path with
    | nil => exact hP rfl
    | cons fld rest =>
      have hn := hVF _ _ _ hvirt hrt fld
      simp only [Option.bind_eq_bind, Option.bind_some, List.foldlM_cons, hn] at hd
      cases hd

theorem _root_.Concrete.Interfaces.Memory.StateWF.readValue {memory : Memory lang profile}
    (hVF : memory.VirtualRootsFieldless) {s s' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {rd : MemoryRead language.operands.Ty lang.literal ty}
    {v : language.operands.Val} (h : memory.StateWF s) (hR : memory.readValue s rd = some (v, s')) :
    memory.StateWF s' := by
  cases rd with
  | literal lit =>
    rw [Memory.readLiteral_eq] at hR
    obtain ⟨_, _, hR⟩ := Option.map_eq_some_iff.mp hR
    cases (Prod.mk.inj hR).2
    exact h
  | copy p =>
    obtain rfl := ((Memory.copyRead_iff memory s p v s').mp hR).2.2.2
    exact h
  | move p =>
    simp only [Memory.readValue, bind, Option.bind] at hR
    cases ho : Own.move (memory.ownerView s p.logical.root ty .owned).1
        (memory.ownerView s p.logical.root ty .owned).2 <;>
      cases hv : memory.loadValue s p <;> simp only [ho, hv] at hR <;> try contradiction
    split at hR
    · next hP =>
      obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj hR)
      have hNV : memory.classAt s.frame p.logical.root ≠ some .virtual :=
        validPlace_path_not_virtual hVF (loadValue_validPlace hv)
          (fun e => by rw [e] at hP; cases hP)
      refine h.of_frame (h.current.transport rfl h.current.liveNodup h.current.initNodup
        h.current.initLive (fun e he => .inl he) (fun _ _ hx => hx) (fun e he => ?_)
        (fun r v hm => .inl ⟨v, hm⟩) (Nat.le_refl _)) h.ownBounded
      rcases List.mem_cons.mp he with rfl | he
      · exact .inr hNV
      · exact .inl he
    · obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj hR)
      refine h.of_frame (h.current.transport rfl h.current.liveNodup (h.current.initNodup.erase _)
        (fun p hp => h.current.initLive p (List.mem_of_mem_erase hp)) (fun e he => .inl he)
        (fun _ _ hx => hx) (fun e he => .inl he)
        (fun r v hm => .inl ⟨v, alist_mem_erase_of_mem hm⟩) (Nat.le_refl _))
        (commitOwner_idsBounded h.ownBounded)

theorem readValue_next {memory : Memory lang profile} {s s' : MemoryRegisters language profile}
    {ty : language.operands.Ty} {rd : MemoryRead language.operands.Ty lang.literal ty}
    {v : language.operands.Val} (hR : memory.readValue s rd = some (v, s')) :
    s'.nextAddressId = s.nextAddressId :=
  (readValue_initialized_subset hR).2.2.2.2.2.1

theorem _root_.Concrete.Interfaces.Memory.StateWF.readOperands {memory : Memory lang profile}
    (hVF : memory.VirtualRootsFieldless) :
    ∀ {xs : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
      {s s' : MemoryRegisters language profile} {vs : List language.operands.Val},
      memory.StateWF s → memory.readOperands xs s = some (vs, s') →
      memory.StateWF s' ∧ s'.nextAddressId = s.nextAddressId
  | [], s, s', vs, h, hR => by
    simp only [Memory.readOperands, Option.some.injEq, Prod.mk.injEq] at hR
    obtain ⟨_, rfl⟩ := hR
    exact ⟨h, rfl⟩
  | ⟨_, rd⟩ :: rest, s, s', vs, h, hR => by
    simp only [Memory.readOperands, bind, Option.bind] at hR
    cases h1 : memory.readValue s rd with
    | none => simp [h1] at hR
    | some p1 =>
      obtain ⟨v, s1⟩ := p1
      simp only [h1] at hR
      cases h2 : memory.readOperands rest s1 with
      | none => simp [h2] at hR
      | some p2 =>
        obtain ⟨vs', s2⟩ := p2
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at hR
        obtain ⟨_, rfl⟩ := hR
        obtain ⟨hw, hn⟩ := Concrete.Interfaces.Memory.StateWF.readOperands hVF (h.readValue hVF h1) h2
        exact ⟨hw, hn.trans (readValue_next h1)⟩

theorem _root_.Concrete.Interfaces.Memory.StateWF.readArgs {memory : Memory lang profile}
    (hVF : memory.VirtualRootsFieldless) :
    ∀ {tys : List language.operands.Ty} {args : Args (MemoryRead language.operands.Ty lang.literal) tys}
      {s s' : MemoryRegisters language profile} {vs : List language.operands.Val},
      memory.StateWF s → memory.readArgs args s = some (vs, s') → memory.StateWF s'
  | _, .nil, s, s', vs, h, hR => by
    simp only [Memory.readArgs, Option.some.injEq, Prod.mk.injEq] at hR
    obtain ⟨_, rfl⟩ := hR
    exact h
  | _, .cons rd rest, s, s', vs, h, hR => by
    simp only [Memory.readArgs, bind, Option.bind] at hR
    cases h1 : memory.readValue s rd with
    | none => simp [h1] at hR
    | some p1 =>
      obtain ⟨v, s1⟩ := p1
      simp only [h1] at hR
      cases h2 : memory.readArgs rest s1 with
      | none => simp [h2] at hR
      | some p2 =>
        obtain ⟨vs', s2⟩ := p2
        simp only [h2, pure, Option.some.injEq, Prod.mk.injEq] at hR
        obtain ⟨_, rfl⟩ := hR
        exact Concrete.Interfaces.Memory.StateWF.readArgs hVF (h.readValue hVF h1) h2

/-! ## Writes -/

theorem replaceLocal_shape {tbl : AList PlaceId language.operands.Val} {ty : language.operands.Ty}
    {l : Place language.operands.Ty ty} {v : language.operands.Val}
    {t : AList PlaceId language.operands.Val}
    (hR : Memory.replaceLocal (language := language) tbl l v = some t) :
    ∃ st, t = (l.root, st) :: AList.erase tbl l.root := by
  unfold Memory.replaceLocal at hR
  simp only [bind, Option.bind, pure] at hR
  split at hR
  · exact ⟨_, (Option.some.inj hR).symm⟩
  · cases hb : AList.lookup tbl l.root with
    | none => rw [hb] at hR; cases hR
    | some b =>
      rw [hb] at hR
      dsimp only at hR
      cases hf : language.replaceField b l.path v with
      | none => rw [hf] at hR; cases hR
      | some st =>
        rw [hf] at hR
        dsimp only at hR
        exact ⟨st, (Option.some.inj hR).symm⟩

/-- A write to a valid place. Validity ties the storage annotation to the root's class, so a
zero-size value is recorded only for a materialized root. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.writeValue {memory : Memory lang profile}
    {s s' : MemoryRegisters language profile} {ty : language.operands.Ty}
    {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val} {c : Nat}
    (h : memory.StateWF s) (hValid : memory.validPlace s p = true)
    (hW : memory.writeValue s p v c = some s') : memory.StateWF s' := by
  have hCls : memory.classAt s.frame p.logical.root = some p.storage := by
    unfold Memory.validPlace at hValid
    exact (of_decide_eq_true hValid).1
  unfold Memory.writeValue at hW
  dsimp only at hW
  by_cases hG : (!s.live.contains p.logical.root || !memory.mayInitialize s p c) = true
  · simp only [hG, ↓reduceIte] at hW; cases hW
  have hG' := Bool.eq_false_iff.mpr hG
  simp only [hG', Bool.false_eq_true, ↓reduceIte] at hW
  have hLive : p.logical.root ∈ s.live := by
    simp only [Bool.or_eq_false_iff, Bool.not_eq_eq_eq_not] at hG'
    exact List.contains_iff_mem.mp (by simpa using hG'.1)
  cases hA : memory.authorizeWrite s p c with
  | none => rw [hA] at hW; cases hW
  | some owners =>
    rw [hA] at hW
    simp only [bind, Option.bind] at hW
    have hMW : memory.StateWF (Memory.markWritten s p owners) := by
      refine h.of_frame (h.current.transport rfl h.current.liveNodup ?_ ?_ (fun e he => .inl he)
        (fun _ _ hx => hx) (fun e he => .inl ((List.mem_filter.mp he).1))
        (fun r v hm => .inl ⟨v, hm⟩) (Nat.le_refl _)) ?_
      · show (if s.initialized.contains p.logical.root then s.initialized
          else p.logical.root :: s.initialized).Nodup
        split
        · exact h.current.initNodup
        · next hc =>
          exact List.nodup_cons.mpr ⟨fun hm => hc (List.contains_iff_mem.mpr hm), h.current.initNodup⟩
      · show ∀ x ∈ (if s.initialized.contains p.logical.root then s.initialized
          else p.logical.root :: s.initialized), x ∈ s.live
        split
        · exact h.current.initLive
        · intro x hx
          rcases List.mem_cons.mp hx with rfl | hx
          · exact hLive
          · exact h.current.initLive x hx
      · show Own.OwnIdsBounded (if p.logical.path.isEmpty then _ else s.ownership)
        split
        · exact commitOwner_idsBounded h.ownBounded
        · exact h.ownBounded
    obtain ⟨l, cls⟩ := p
    cases cls with
    | virtual =>
      dsimp only at hW
      cases hR : Memory.replaceLocal (language := language)
          (Memory.markWritten s ⟨l, .virtual⟩ owners).virtualValues l v with
      | none => rw [hR] at hW; cases hW
      | some t =>
        rw [hR] at hW
        simp only [pure, Option.some.injEq] at hW
        subst hW
        exact hMW.congr
    | materialized =>
      dsimp only at hW
      split at hW
      · cases hR : Memory.replaceLocal (language := language)
            (Memory.markWritten s ⟨l, .materialized⟩ owners).zeroValues l v with
        | none => rw [hR] at hW; cases hW
        | some t =>
          rw [hR] at hW
          simp only [pure, Option.some.injEq] at hW
          subst hW
          obtain ⟨st, rfl⟩ := replaceLocal_shape hR
          refine hMW.of_frame (hMW.current.transport rfl hMW.current.liveNodup hMW.current.initNodup
            hMW.current.initLive (fun e he => .inl he) (fun _ _ hx => hx) (fun e he => .inl he)
            (fun r v hm => ?_) (Nat.le_refl _)) hMW.ownBounded
          rcases List.mem_cons.mp hm with he | hm
          · cases he
            right
            show memory.classAt s.frame l.root ≠ some .virtual
            rw [hCls]; exact fun e => by cases e
          · exact .inl ⟨v, alist_mem_erase_of_mem hm⟩
      · cases hrg : memory.rangeAt (Memory.markWritten s ⟨l, .materialized⟩ owners) l with
        | none => rw [hrg] at hW; cases hW
        | some rg =>
          rw [hrg] at hW
          simp only at hW
          cases hbr : Memory.byteRuns profile.memoryTarget ty v with
          | none => rw [hbr] at hW; cases hW
          | some runs =>
            rw [hbr] at hW
            simp only at hW
            cases hsr : Memory.storeRuns profile.memoryTarget c rg runs
                (Memory.markWritten s ⟨l, .materialized⟩ owners).bytes with
            | none => rw [hsr] at hW; cases hW
            | some bs =>
              rw [hsr] at hW
              simp only [pure, Option.some.injEq] at hW
              subst hW
              exact hMW.congr

theorem _root_.Concrete.Interfaces.Memory.StateWF.writes {memory : Memory lang profile}
    {s s' : MemoryRegisters language profile} {ty : language.operands.Ty}
    {p : MemoryPlace language.operands.Ty ty} {v : language.operands.Val} {c : Nat}
    (h : memory.StateWF s) (hW : memory.Writes s p v s' c) : memory.StateWF s' :=
  h.writeValue hW.1.1 hW.2.2.1

/-! ## Lifetimes -/

theorem _root_.Concrete.Interfaces.Memory.StateWF.begins {memory : Memory lang profile}
    {s s' : MemoryRegisters language profile} {root : PlaceId} {c : Nat}
    (h : memory.StateWF s) (hB : memory.Begins s root s' c) : memory.StateWF s' := by
  have hLN : (root :: s.live).Nodup := List.nodup_cons.mpr ⟨hB.1, h.current.liveNodup⟩
  have hIL : ∀ x ∈ s.initialized, x ∈ root :: s.live :=
    fun x hx => List.mem_cons_of_mem _ (h.current.initLive x hx)
  rcases hB.2 with ⟨_, rfl⟩ | ⟨hm, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩
  · exact h.of_frame (h.current.transport rfl hLN h.current.initNodup hIL (fun e he => .inl he)
      (fun _ _ hx => hx) (fun e he => .inl he) (fun r v hm => .inl ⟨v, hm⟩) (Nat.le_refl _)) h.ownBounded
  · exact h.of_frame (h.current.transport rfl hLN h.current.initNodup hIL (fun e he => .inl he)
      (fun _ _ hx => hx) (fun e he => .inl he) (fun r v hm => .inl ⟨v, hm⟩) (Nat.le_refl _)) h.ownBounded
  · refine h.of_frame (h.current.transport rfl hLN h.current.initNodup hIL (fun e he => ?_)
      (fun _ _ hx => hx) (fun e he => .inl he) (fun r v hm => .inl ⟨v, hm⟩) (Nat.le_refl _)) h.ownBounded
    rcases List.mem_cons.mp he with rfl | he
    · exact .inr hm
    · exact .inl he

theorem _root_.Concrete.Interfaces.Memory.StateWF.ends {memory : Memory lang profile}
    {s s' : MemoryRegisters language profile} {root : PlaceId}
    (h : memory.StateWF s) (hE : memory.Ends s root s') : memory.StateWF s' := by
  have hO := Ends.ownBounded hE h.ownBounded
  obtain ⟨-, B, -, rfl⟩ := ends_iff.mp hE
  refine h.of_frame (h.current.transport rfl (h.current.liveNodup.erase _)
    (h.current.initNodup.erase _) (fun x hx => ?_)
    (fun e he => .inl (alist_mem_erase_of_mem he)) (fun _ _ hx => lookup_erase_some hx)
    (fun e he => .inl ((List.mem_filter.mp he).1))
    (fun r v hm => .inl ⟨v, alist_mem_erase_of_mem hm⟩) (Nat.le_refl _)) hO
  have hne : x ≠ root := fun e => by
    subst e; exact cf_nodup_not_mem_erase h.current.initNodup hx
  exact (cf_mem_erase_of_ne hne).mpr (h.current.initLive x (List.mem_of_mem_erase hx))

theorem ends_next {memory : Memory lang profile} {s s' : MemoryRegisters language profile}
    {root : PlaceId} (hE : memory.Ends s root s') : s'.nextAddressId = s.nextAddressId := by
  obtain ⟨-, B, -, rfl⟩ := ends_iff.mp hE
  rfl

theorem _root_.Concrete.Interfaces.Memory.StateWF.endLocals {memory : Memory lang profile}
    {L : List PlaceId} {s s' : MemoryRegisters language profile}
    (h : memory.StateWF s) (hE : memory.EndLocals L s s') :
    memory.StateWF s' ∧ s'.nextAddressId = s.nextAddressId := by
  induction hE with
  | nil => exact ⟨h, rfl⟩
  | cons hEnd _ ih =>
    obtain ⟨hw, hn⟩ := ih (h.ends hEnd)
    exact ⟨hw, hn.trans (ends_next hEnd)⟩

/-! ## Parameter writes -/

theorem _root_.Concrete.Interfaces.Memory.StateWF.writeParams {memory : Memory lang profile} {c : Nat}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s s' : MemoryRegisters language profile} {ex : Bool}
    (h : memory.StateWF s) (hP : memory.WriteParams ps vs s s' ex c) : memory.StateWF s' := by
  induction hP with
  | nil _ => exact h
  | cons hStart hW _ ih =>
    apply ih
    split at hStart
    · subst hStart; exact h.writes hW
    · exact (h.begins hStart).writes hW
  | exhausted _ => exact h

theorem _root_.Concrete.Interfaces.Memory.StateWF.paramOutcome {memory : Memory lang profile}
    {ps : List (Sigma (MemoryPlace language.operands.Ty))} {vs : List language.operands.Val}
    {s s' : MemoryRegisters language profile} {ex : Bool}
    (h : memory.StateWF s) (hP : memory.ParamOutcome ps vs s s' ex) : memory.StateWF s' := by
  unfold Memory.ParamOutcome at hP
  split at hP
  · exact h.writeParams hP.1
  · exact h.writeParams hP

/-! ## Operations -/

/-- Address identities are drawn fresh, and only for non-virtual roots. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.prepareAddresses {memory : Memory lang profile} :
    ∀ {ops : List (Sigma (MemoryPlace language.operands.Ty))} {s : MemoryRegisters language profile},
      memory.StateWF s → (∀ op ∈ ops, memory.classAt s.frame op.2.logical.root ≠ some .virtual) →
      memory.StateWF (Memory.prepareAddresses s ops)
  | [], _, h, _ => h
  | op :: rest, s, h, hMat => by
    unfold Memory.prepareAddresses
    simp only [List.foldl_cons]
    have hRest : ∀ o ∈ rest, memory.classAt s.frame o.2.logical.root ≠ some .virtual :=
      fun o ho => hMat o (List.mem_cons_of_mem _ ho)
    split
    · exact Concrete.Interfaces.Memory.StateWF.prepareAddresses h hRest
    · next hNone =>
      apply Concrete.Interfaces.Memory.StateWF.prepareAddresses (s := { s with
        addressIds := (op.2.logical.root, ⟨s.nextAddressId⟩) :: s.addressIds,
        nextAddressId := s.nextAddressId + 1 }) ?_ hRest
      have hNV := hMat op List.mem_cons_self
      have hLk : AList.lookup s.addressIds op.2.logical.root = none := by
        cases hl : AList.lookup s.addressIds op.2.logical.root with
        | none => rfl
        | some _ => rw [hl] at hNone; exact absurd rfl hNone
      have hFresh : ∀ y, AList.lookup s.addressIds y ≠ some ⟨s.nextAddressId⟩ := fun y hy =>
        Nat.lt_irrefl _ (h.current.addrFresh y _ hy)
      refine ⟨⟨h.current.liveNodup, h.current.initNodup, h.current.initLive, h.current.matKeysMat,
        fun r hv => ?_, h.current.noVirtMoved, h.current.noVirtZero, fun x y i hx hy => ?_,
        fun x i hx => ?_⟩, fun c hc => (h.callers c hc).mono (Nat.le_succ _), h.ownBounded⟩
      · have hne : op.2.logical.root ≠ r := fun e => hNV (e ▸ hv)
        show AList.lookup ((op.2.logical.root, _) :: s.addressIds) r = none
        rw [alist_lookup_cons_ne hne]
        exact h.current.noVirtAddr r hv
      · change AList.lookup ((op.2.logical.root, _) :: s.addressIds) x = some i at hx
        change AList.lookup ((op.2.logical.root, _) :: s.addressIds) y = some i at hy
        by_cases hxr : op.2.logical.root = x <;> by_cases hyr : op.2.logical.root = y
        · exact hxr.symm.trans hyr
        · subst hxr
          rw [alist_lookup_cons_eq] at hx
          rw [alist_lookup_cons_ne hyr, ← hx] at hy
          exact absurd hy (hFresh y)
        · subst hyr
          rw [alist_lookup_cons_eq] at hy
          rw [alist_lookup_cons_ne hxr, ← hy] at hx
          exact absurd hx (hFresh x)
        · rw [alist_lookup_cons_ne hxr] at hx
          rw [alist_lookup_cons_ne hyr] at hy
          exact h.current.addrDistinct x y i hx hy
      · change AList.lookup ((op.2.logical.root, _) :: s.addressIds) x = some i at hx
        show i.id < s.nextAddressId + 1
        by_cases hxr : op.2.logical.root = x
        · subst hxr
          rw [alist_lookup_cons_eq] at hx
          cases hx
          exact Nat.lt_succ_self _
        · rw [alist_lookup_cons_ne hxr] at hx
          exact Nat.lt_succ_of_lt (h.current.addrFresh x i hx)

/-- Installing an operation's store changes addressed values (not their keys), bytes and
ownership. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.applyOperation {memory : Memory lang profile}
    {s : MemoryRegisters language profile} {logical : Bool}
    {st : OperationStore language.operands.Val} (h : memory.StateWF s)
    (hO : Own.OwnIdsBounded st.ownership) : memory.StateWF (Memory.applyOperation s logical st) := by
  refine ⟨?_, fun c hc => ?_, hO⟩
  · cases logical
    · exact h.current.congr (hZ := map_fst_map _ _ (fun x => by cases x; rfl))
    · exact h.current.congr
  · simp only [Memory.applyOperation, List.mem_map] at hc
    obtain ⟨c0, hc0, rfl⟩ := hc
    cases logical
    · exact (h.callers c0 hc0).congr (hZ := map_fst_map _ _ (fun x => by cases x; rfl))
    · exact (h.callers c0 hc0).congr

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
    (hVF : memory.VirtualRootsFieldless) {callee : FnId}
    {dst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {args : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (h : memory.StateWF s) (hC : memory.Call callee dst args s n ex) : memory.StateWF n := by
  obtain ⟨values, afterRead, graph, entry, hR, _, _, _, hP⟩ := hC
  have h1 := (h.readOperands hVF hR).1
  refine Memory.StateWF.paramOutcome ?_ hP
  refine ⟨Memory.FrameWF.empty memory callee graph.entry 0 _, fun c hc => ?_, h1.ownBounded⟩
  rcases List.mem_cons.mp hc with rfl | hc
  · exact h1.current.congr
  · exact h1.callers c hc

theorem _root_.Concrete.Interfaces.Memory.StateWF.ret {memory : Memory lang profile}
    (hVF : memory.VirtualRootsFieldless) {operand : Option (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (h : memory.StateWF s) (hRet : memory.Return operand s n ex) : memory.StateWF n := by
  obtain ⟨caller, rest, values, afterRead, ended, hCs, hR, hE, _, hP⟩ := hRet
  obtain ⟨h1, n1⟩ := h.readOperands hVF hR
  obtain ⟨h2, n2⟩ := h1.endLocals hE
  have hN : s.nextAddressId ≤ ended.nextAddressId := by omega
  refine Memory.StateWF.paramOutcome ?_ hP
  refine ⟨(h.callers caller (hCs ▸ List.mem_cons_self)).mono hN, fun c hc => ?_, h2.ownBounded⟩
  exact (h.callers c (hCs ▸ List.mem_cons_of_mem _ hc)).mono hN

theorem _root_.Concrete.Interfaces.Memory.StateWF.transfer {memory : Memory lang profile}
    (hVF : memory.VirtualRootsFieldless) {edge : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (h : memory.StateWF s) (hT : memory.Transfer edge s n ex) : memory.StateWF n := by
  obtain ⟨values, afterRead, block, hR, _, _, hP⟩ := hT
  exact Memory.StateWF.paramOutcome (h.readOperands hVF hR).1.congr hP

/-- A physical instruction step (`logical = false`), for either `startDefinitions`. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.instStep {memory : Memory lang profile}
    (hVF : memory.VirtualRootsFieldless) (hOwn : PreservesOwnIdsBounded language) {sd : Bool}
    {inst : MemoryInst lang} {s n : MemoryRegisters language profile}
    (h : memory.StateWF s) (hS : memory.InstructionStepWith s n false sd inst false) :
    memory.StateWF n := by
  cases inst with
  | bind dst src =>
    obtain ⟨value, afterRead, stored, hR, hW, rfl⟩ := hS
    exact ((h.readValue hVF hR).dst hW).congr
  | assign dst src =>
    simp only [Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at hS
    obtain ⟨value, afterRead, stored, hR, hW, rfl⟩ := hS
    exact ((h.readValue hVF hR).writes hW).congr
  | op dst f args checks addrs =>
    obtain ⟨values, afterReads, operands, result, effects, changed, stored, hA, _, hRes, hOp, _, hW, rfl⟩ := hS
    have h1 := h.readArgs hVF hA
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
    exact (h3.dst hW).congr
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, lv, afterLhs, rv, afterReads, x, y, stored, hL, hR, _, _, hW, rfl⟩ := hS
    have h1 := (h.readValue hVF hL).readValue hVF hR
    cases sd with
    | true => simp only [Bool.false_or, ↓reduceIte] at hW; exact (h1.paramOutcome hW).congr
    | false =>
      simp only [Bool.false_or, Bool.false_eq_true, ↓reduceIte] at hW
      obtain ⟨mid, hw1, hw2⟩ := hW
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
    exact ((h.readValue hVF hR).paramOutcome hP).congr
  | call callee dst args checks => exact h.call hVF hS.2

theorem _root_.Concrete.Interfaces.Memory.StateWF.controlStep {memory : Memory lang profile}
    (hVF : memory.VirtualRootsFieldless) {ending : MemoryTerm lang}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (h : memory.StateWF s) (hS : memory.ControlStep s n ending ex) : memory.StateWF n := by
  cases ending with
  | jump edge => exact h.transfer hVF hS
  | branch test yes no =>
    obtain ⟨value, afterRead, flag, hR, _, hT⟩ := hS
    exact (h.readValue hVF hR).transfer hVF hT
  | ret value => exact h.ret hVF hS
  | trap => exact hS.elim
  | invalid => exact hS.elim

theorem _root_.Concrete.Interfaces.Memory.StateWF.stepOutcome {memory : Memory lang profile}
    (hVF : memory.VirtualRootsFieldless) (hOwn : PreservesOwnIdsBounded language) {sd : Bool}
    {s n : MemoryRegisters language profile}
    (h : memory.StateWF s) (hS : memory.StepOutcome s n false sd) : memory.StateWF n := by
  obtain ⟨block, _, hB⟩ := hS
  split at hB
  · exact h.instStep hVF hOwn hB
  · exact h.controlStep hVF hB.2

/-! ## The reachable invariant of `Memory` -/

theorem _root_.Concrete.Interfaces.Memory.StateWF.initial {memory : Memory lang profile}
    {q : MemoryRegisters language profile} (hInit : memory.Initial q) : memory.StateWF q := by
  obtain ⟨_, hC, _, _, _, _, hM, hL, hI, hZ, _, _, hO, hA, _, hMv, _⟩ := hInit
  refine ⟨⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩, ?_, ?_⟩
  · show q.live.Nodup; rw [hL]; exact List.nodup_nil
  · show q.initialized.Nodup; rw [hI]; exact List.nodup_nil
  · show ∀ p ∈ q.initialized, p ∈ q.live; rw [hI]; exact fun _ h => nomatch h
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
    (hVF : memory.VirtualRootsFieldless) (hOwn : PreservesOwnIdsBounded language) {sd : Bool}
    {q n : MemoryRegisters language profile}
    (h : memory.StateWF q) (hS : memory.Step q n sd) : memory.StateWF n := by
  unfold Memory.Step at hS
  split at hS
  · exact hS.elim
  · split at hS
    · obtain ⟨rfl, -⟩ := hS
      exact h.congr
    · exact h.stepOutcome hVF hOwn hS

theorem _root_.Concrete.Interfaces.Memory.StateWF.steps {memory : Memory lang profile}
    (hVF : memory.VirtualRootsFieldless) (hOwn : PreservesOwnIdsBounded language) {sd : Bool}
    {q n : MemoryRegisters language profile}
    (h : memory.StateWF q) (hS : Concrete.Contracts.Steps (fun a b => memory.Step a b sd) q n) :
    memory.StateWF n := by
  induction hS with
  | nil => exact h
  | cons hStep _ ih => exact ih (h.step hVF hOwn hStep)

/-! ## The reachable invariant of the register view -/

theorem SpikeRegView.stateWF_opStep {rv : SpikeRegView lang profile}
    (hVF : rv.metaView.VirtualRootsFieldless) (hOwn : PreservesOwnIdsBounded language)
    {op : MemoryViewOp lang} {s n : MemoryRegisters language profile}
    (h : rv.metaView.StateWF s) (hS : rv.opStep s n op false) : rv.metaView.StateWF n := by
  cases op with
  | located o inst => exact h.instStep hVF hOwn hS
  | synthetic site synth =>
    cases synth with
    | transfer dests args =>
      obtain ⟨values, afterRead, stored, hR, _, hP, rfl⟩ := hS
      exact ((h.readOperands hVF hR).1.paramOutcome hP).congr
    | load mode dst src =>
      obtain ⟨value, afterRead, stored, hR, hP, rfl⟩ := hS
      exact ((h.readValue hVF hR).paramOutcome hP).congr

/-- **Every register-view step preserves `StateWF`** of its metadata, from the same primitive
lemmas as `Memory.StateWF.step`: located instructions, synthetic transfers and loads, the
terminator, and an exhausted step. -/
theorem SpikeRegView.stateWF_step {rv : SpikeRegView lang profile}
    (hVF : rv.metaView.VirtualRootsFieldless) (hOwn : PreservesOwnIdsBounded language)
    {s n : MemoryRegisters language profile}
    (h : rv.metaView.StateWF s) (hS : rv.Step s n) : rv.metaView.StateWF n := by
  unfold SpikeRegView.Step at hS
  split at hS
  · exact hS.elim
  · split at hS
    · obtain ⟨rfl, -⟩ := hS
      exact h.congr
    · obtain ⟨body, blk, _, _, hB⟩ := hS
      split at hB
      · exact SpikeRegView.stateWF_opStep hVF hOwn h hB
      · exact h.controlStep hVF hB.2

theorem SpikeRegView.stateWF_steps {rv : SpikeRegView lang profile}
    (hVF : rv.metaView.VirtualRootsFieldless) (hOwn : PreservesOwnIdsBounded language)
    {s n : MemoryRegisters language profile}
    (h : rv.metaView.StateWF s) (hS : rv.Steps s n) : rv.metaView.StateWF n := by
  induction hS with
  | refl => exact h
  | step hStep _ ih => exact ih (SpikeRegView.stateWF_step hVF hOwn h hStep)

end StateWFStep

end Concrete.Memory.SSARenamingSpike
