import Concrete.Memory.SSARenamingFrames

/-!
# Call entry and the pushed frame (IR1 spike, unsealed)

A call's callee frame is fresh, so its parameters are written directly by `Memory.Call`'s
`ParamOutcome`, on both sides, with no split block. The entry clause (`EntryRenames`, with
`EntrySlot`) is part of `ProgramRenaming`. This file gives:

- `entry_params_progress`: when `Memory` writes the entry parameters (`memParam`), the register
  view writes the lowered ones (`regParam`, same order and values), and `StateRel` holds after
  them under `rho` re-pointed at the header registers (`rhoAfterEntry`).
- `calleeStart`, `StateRel.calleeStart`: the fresh callee states, related under the empty `rho`.
- `EntryOK.of_static`: the static entry clause gives the runtime entry conditions.
- `call_entry_progress`: the callee side of a call, from `ProgramRenaming`: the register view's
  call finds the lowered entry and writes its parameters, and the callee states are related by
  `ActiveRel` under the callee entry's `rho` (state and point).
- `InstRenames.call_inv`, `CallerRel.push`: the caller side, the pushed continuations are related
  by `CallerRel` under the call site's record.

The call's operand reads and loads, the trap agreement, the assembled call step and its
exhaustion outcome are not here yet (rd10 report, next steps).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section Call

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- The runtime side conditions of the entry writes, threaded with the `rho` being built: each
root has its class (and a virtual one its type and a typed header register), a virtual root may be
overwritten only when `Copy` and mutable (at a callee entry nothing is initialized; a return's
destination may be), each root differs from every later root, and a virtual parameter's header register does not
interfere with the `rho` built so far. -/
def EntryOK (mem : Memory lang profile) (rv : SpikeRegView lang profile) (base : Nat)
    (q : MemoryRegisters language profile) :
    Rho language.operands.Ty lang.literal → List (EntrySlot language.operands.Ty) → Prop
  | _, [] => True
  | rho, .mat _ pl :: rest => mem.classAt q.frame pl.root = some .materialized ∧
      (∀ s ∈ rest, s.root ≠ pl.root) ∧ EntryOK mem rv base q rho rest
  | rho, .virt ty x p :: rest => mem.classAt q.frame x = some .virtual ∧
      mem.rootType q.frame x = some ty ∧
      (x ∈ q.initialized → language.operands.isCopy ty = true ∧
        ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true) ∧
      rv.metaView.rootType q.frame ⟨base + p.id⟩ = some ty ∧
      DefNonInterfering rho x p.id ∧
      (∀ s ∈ rest, s.root ≠ x) ∧ EntryOK mem rv base q (updateRho rho x (some ⟨ty, .value p⟩)) rest

theorem EntryOK.mono {mem : Memory lang profile} {rv : SpikeRegView lang profile} {base : Nat}
    {q n : MemoryRegisters language profile} {root0 : PlaceId} (hF : n.frame = q.frame)
    (hI : ∀ r, r ≠ root0 → r ∈ n.initialized → r ∈ q.initialized) :
    ∀ {rho : Rho language.operands.Ty lang.literal} {slots : List (EntrySlot language.operands.Ty)},
      (∀ s ∈ slots, s.root ≠ root0) → EntryOK mem rv base q rho slots → EntryOK mem rv base n rho slots
  | _, [], _, _ => trivial
  | _, .mat _ _ :: _, hNot, ⟨h1, h2, h3⟩ =>
    ⟨hF ▸ h1, h2, EntryOK.mono hF hI (fun s hs => hNot s (List.mem_cons_of_mem _ hs)) h3⟩
  | _, .virt _ x _ :: _, hNot, ⟨h1, h2, h3, h4, h5, h6, h7⟩ =>
    ⟨hF ▸ h1, hF ▸ h2, fun hx => hF ▸ h3 (hI x (hNot _ List.mem_cons_self) hx), hF ▸ h4, h5, h6,
      EntryOK.mono hF hI (fun s hs => hNot s (List.mem_cons_of_mem _ hs)) h7⟩

/-- A virtual write initializes only its own root. -/
theorem writeValue_initialized_virtual {memory : Memory lang profile}
    {s n : MemoryRegisters language profile} {ty : language.operands.Ty}
    (pl : Place language.operands.Ty ty) {val : language.operands.Val} {ceiling : Nat}
    (h : memory.writeValue s ⟨pl, .virtual⟩ val ceiling = some n) :
    ∀ r, r ≠ pl.root → r ∈ n.initialized → r ∈ s.initialized := by
  intro r hr hm
  unfold Memory.writeValue at h
  dsimp only at h
  by_cases hG : (!s.live.contains pl.root || !memory.mayInitialize s ⟨pl, .virtual⟩ ceiling) = true
  · simp only [hG, ↓reduceIte] at h; cases h
  have hG' := Bool.eq_false_iff.mpr hG
  simp only [hG', Bool.false_eq_true, ↓reduceIte] at h
  cases hA : memory.authorizeWrite s ⟨pl, .virtual⟩ ceiling with
  | none => rw [hA] at h; cases h
  | some owners =>
    rw [hA] at h
    simp only [bind, Option.bind] at h
    cases hR : Memory.replaceLocal (language := language)
        (Memory.markWritten s ⟨pl, .virtual⟩ owners).virtualValues pl val with
    | none => rw [hR] at h; cases h
    | some t =>
      rw [hR] at h
      simp only [pure, Option.some.injEq] at h
      subst h
      change r ∈ (if s.initialized.contains pl.root then s.initialized else pl.root :: s.initialized) at hm
      split at hm
      · exact hm
      · exact (List.mem_cons.mp hm).resolve_left hr

/-- **A virtual write does not read the ceiling**: with no address identity, no moved field
and a write permission, `Memory`'s virtual write at one ceiling is its write at every ceiling. -/
theorem writes_virtual_ceiling {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {ty : language.operands.Ty} {x : PlaceId} {val : language.operands.Val}
    (hXCls : memory.classAt s.frame x = some .virtual) (hXTy : memory.rootType s.frame x = some ty)
    (hXLive : x ∈ s.live) (hNoAddrX : AList.lookup s.addressIds x = none)
    (hNoMovedX : ∀ path, (x, path) ∉ s.movedFields) (hOwnB : Own.OwnIdsBounded s.ownership)
    (hXWritePerm : x ∈ s.initialized → language.operands.isCopy ty = true ∧
      ((AList.lookup memory.mutableLocals s.frame).getD []).contains x = true)
    {c c' : Nat} (h : memory.Writes s (ty := ty) ⟨⟨x, []⟩, .virtual⟩ val n c) :
    memory.Writes s (ty := ty) ⟨⟨x, []⟩, .virtual⟩ val n c' := by
  have h1 := mem_write_virtual_only (val := val) hXCls hXTy hXLive hNoAddrX hNoMovedX hOwnB hXWritePerm c
  have h2 := mem_write_virtual_only (val := val) hXCls hXTy hXLive hNoAddrX hNoMovedX hOwnB hXWritePerm c'
  dsimp only at h1 h2
  rw [Option.some.inj (h.2.2.1.symm.trans h1.2.2.1)]
  exact h2

/-- A virtual root begins without reading the ceiling: the begin (or the already-live case) is the
same at every ceiling, and only adds the root to `live`. -/
theorem begins_virtual_ceiling {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {r : PlaceId} {ceiling c : Nat} (hCls : memory.classAt s.frame r = some .virtual)
    (h : if s.live.contains r then n = s else memory.Begins s r n c) :
    (if s.live.contains r then n = s else memory.Begins s r n ceiling) ∧
      (n = s ∧ r ∈ s.live ∨ n = {s with live := r :: s.live}) := by
  split at h
  · rename_i hc
    simp only [hc, ↓reduceIte]
    exact ⟨h, Or.inl ⟨h, List.contains_iff_mem.mp hc⟩⟩
  · rename_i hc
    simp only [hc, Bool.false_eq_true, ↓reduceIte]
    obtain ⟨hNL, hCase⟩ := h
    rcases hCase with ⟨hV, rfl⟩ | ⟨hM, _⟩
    · exact ⟨⟨hNL, Or.inl ⟨hV, rfl⟩⟩, Or.inr rfl⟩
    · rw [hCls] at hM; cases hM

/-- **Entry parameter writes, `Memory` to register view.** When `Memory` writes the entry
parameters (`memParam`, in order), the register view writes the lowered parameters (`regParam`,
same order and values), and `StateRel` holds after them under `rho` re-pointed at the header
registers. -/
theorem entry_params_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {ceiling : Nat} :
    ∀ (slots : List (EntrySlot language.operands.Ty)) {vals : List language.operands.Val}
      {rho : Rho language.operands.Ty lang.literal} {q q' n : MemoryRegisters language profile},
      FrameCompat mem ssa q.frame base →
      StateRel mem ssa.regView base rho [] q q' →
      mem.StateWF q → ssa.regView.metaView.StateWF q' →
      EntryOK mem ssa.regView base q rho slots →
      mem.WriteParams (slots.map EntrySlot.memParam) vals q n false ceiling →
      ∃ n', ssa.regView.metaView.WriteParams (slots.map (EntrySlot.regParam base)) vals q' n' false ceiling ∧
        StateRel mem ssa.regView base (rhoAfterEntry rho slots) [] n n'
  | [], _, rho, q, q', n, _, hRel, _, _, _, hW => by
    cases hW
    exact ⟨q', .nil q', hRel⟩
  | .mat _ _ :: _, [], _, _, _, _, _, _, _, _, _, hW => by
    simp only [List.map_cons, EntrySlot.memParam] at hW; cases hW
  | .virt _ _ _ :: _, [], _, _, _, _, _, _, _, _, _, hW => by
    simp only [List.map_cons, EntrySlot.memParam] at hW; cases hW
  | .mat ty p :: rest, v :: vs, rho, q, q', n, hCompat, hRel, hWF, hWF', ⟨hMat, hNot, hOK⟩, hW => by
    obtain ⟨started, stored, hBeg, hWr, hRest⟩ := WriteParams.cons_inv hW
    have eL := contains_agree (hRel.matLiveAgree p.root hMat)
    have hBegin : ∃ started', (if q'.live.contains p.root then started' = q'
          else ssa.regView.metaView.Begins q' p.root started' ceiling) ∧
        StateRel mem ssa.regView base rho [] started started' ∧
        started.frame = q.frame ∧ started.initialized = q.initialized := by
      dsimp only [EntrySlot.memParam] at hBeg
      rw [eL]
      split at hBeg
      · rename_i hc
        subst hBeg
        exact ⟨q', by simp only [hc, ↓reduceIte], hRel, rfl, rfl⟩
      · rename_i hc
        obtain ⟨started', hB, hR, hF, -, -, -, -⟩ := begins_mat_progress hForm (ceiling := ceiling) hCompat hRel p.root hMat hBeg
        refine ⟨started', by simp only [hc, Bool.false_eq_true, ↓reduceIte]; exact hB, hR, hF, ?_⟩
        obtain ⟨-, hCase⟩ := hBeg
        rcases hCase with ⟨hV, _⟩ | ⟨_, layout, _, hSz⟩
        · rw [hMat] at hV; cases hV
        · rcases hSz with ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩ <;> rfl
    obtain ⟨started', hBeg', hRelS, hFS, hInitS⟩ := hBegin
    obtain ⟨stored', hWr', hRelW, hFW, -, -, -, -, -, -, hInW⟩ :=
      writes_mat_progress hForm hHdr (hFS ▸ hCompat) hRelS p (hFS ▸ hMat) hWr
    have hWFW : mem.StateWF stored := (hWF.start hBeg).writes hWr
    have hWFW' : ssa.regView.metaView.StateWF stored' := (hWF'.start hBeg').writes hWr'
    have hOK' : EntryOK mem ssa.regView base stored rho rest :=
      EntryOK.mono (root0 := p.root) (hFW.trans hFS)
        (fun r hr hm => hInitS ▸ (hInW r hr).mp hm) hNot hOK
    obtain ⟨n', hWP', hRelN⟩ :=
      entry_params_progress hForm hHdr rest (((hFW.trans hFS)).symm ▸ hCompat) hRelW hWFW hWFW' hOK' hRest
    exact ⟨n', .cons hBeg' hWr' hWP', hRelN⟩
  | .virt ty x p :: rest, v :: vs, rho, q, q', n, hCompat, hRel, hWF, hWF',
      ⟨hXCls, hXTy, hXPerm0, hRegTy, hNonInt, hNot, hOK⟩, hW => by
    obtain ⟨started, stored, hBeg, hWr, hRest⟩ := WriteParams.cons_inv hW
    have hBegin : StateRel mem ssa.regView base rho [] started q' ∧ started.frame = q.frame ∧
        started.initialized = q.initialized ∧ x ∈ started.live := by
      dsimp only [EntrySlot.memParam] at hBeg
      split at hBeg
      · rename_i hc
        subst hBeg
        exact ⟨hRel, rfl, rfl, List.contains_iff_mem.mp hc⟩
      · obtain ⟨-, hCase⟩ := hBeg
        rcases hCase with ⟨_, rfl⟩ | ⟨hM, _⟩
        · exact ⟨StateRel.mem_live_virtual hRel hXCls, rfl, rfl, List.mem_cons_self⟩
        · rw [hXCls] at hM; cases hM
    obtain ⟨hRelS, hFS, hInitS, hXLive⟩ := hBegin
    have hWFS : mem.StateWF started := hWF.start hBeg
    have hXCls' : mem.classAt started.frame x = some .virtual := hFS ▸ hXCls
    have hXPerm : x ∈ started.initialized → language.operands.isCopy ty = true ∧
        ((AList.lookup mem.mutableLocals started.frame).getD []).contains x = true :=
      fun h => hFS ▸ hXPerm0 (hInitS ▸ h)
    -- the `Memory` write, at the default ceiling (a virtual write does not read the ceiling)
    have hWr0 : mem.Writes started (ty := ty) ⟨⟨x, []⟩, .virtual⟩ v stored :=
      writes_virtual_ceiling hXCls' (hFS ▸ hXTy) hXLive (hWFS.current.noVirtAddr x hXCls')
        (fun path => hWFS.current.noVirtMoved x path hXCls') hWFS.ownBounded hXPerm hWr
    have hRegTy' : ssa.regView.metaView.rootType q'.frame ⟨base + p.id⟩ = some ty := by
      rw [hRelS.frameEq, hFS]; exact hRegTy
    obtain ⟨stored1, stored', hP', hWr1, hRelW⟩ := write_virtual_progress hForm (v := p) (val := v)
      (hFS ▸ hCompat) hRelS hWFS hWF' hXCls' (hFS ▸ hXTy) hXLive hXPerm hRegTy' hNonInt
    have hSt : stored1 = stored := Option.some.inj (hWr1.2.2.1.symm.trans hWr0.2.2.1)
    subst hSt
    have hFSt : stored1.frame = q.frame := (writeValue_frame_virtual _ hWr.2.2.1).trans hFS
    -- the register view's single write, moved to `ceiling`
    have hP1 : ssa.regView.metaView.WriteParams [⟨ty, BIR.register base p⟩] [v] q' stored' false := hP'
    obtain ⟨st1, sd1, hB1, hW1, hN1⟩ := WriteParams.cons_inv hP1
    have e1 : sd1 = stored' := by cases hN1; rfl
    subst e1
    have hRegVirt : ssa.regView.metaView.classAt q'.frame ⟨base + p.id⟩ = some .virtual := by
      have h := (hCompat.regVirtual hForm p.id ty hRegTy).1
      rwa [← hFS, ← hRelS.frameEq] at h
    have hMut : ((AList.lookup ssa.regView.metaView.mutableLocals q'.frame).getD []).contains ⟨base + p.id⟩ = true := by
      have h := (hCompat.regVirtual hForm p.id ty hRegTy).2.2
      rwa [← hFS, ← hRelS.frameEq] at h
    obtain ⟨hB1c, hSt1⟩ := begins_virtual_ceiling (ceiling := ceiling) hRegVirt hB1
    have hW1c : ssa.regView.metaView.Writes st1 (BIR.register base p) v sd1 ceiling := by
      have hNoAddr := hWF'.current.noVirtAddr _ hRegVirt
      have hNoMv := fun path => hWF'.current.noVirtMoved _ path hRegVirt
      have hOwn : Own.OwnIdsBounded q'.ownership := hWF'.ownBounded
      have hPermR : (⟨base + p.id⟩ : PlaceId) ∈ q'.initialized → language.operands.isCopy ty = true ∧
          ((AList.lookup ssa.regView.metaView.mutableLocals q'.frame).getD []).contains ⟨base + p.id⟩ = true :=
        fun h => ⟨def_register_reinit_copy hRelS hXPerm hNonInt hRegTy' h, hMut⟩
      rcases hSt1 with ⟨rfl, hLive⟩ | rfl
      · exact writes_virtual_ceiling hRegVirt hRegTy' hLive hNoAddr hNoMv hOwn hPermR hW1
      · exact writes_virtual_ceiling (s := {q' with live := (⟨base + p.id⟩ : PlaceId) :: q'.live})
          hRegVirt hRegTy' List.mem_cons_self hNoAddr hNoMv hOwn hPermR hW1
    -- the initialized roots grow by `x` only
    have hInW : ∀ r, r ≠ x → r ∈ stored1.initialized → r ∈ q.initialized := by
      intro r hr hm
      exact hInitS ▸ writeValue_initialized_virtual _ hWr.2.2.1 r hr hm
    have hOK' : EntryOK mem ssa.regView base stored1 (updateRho rho x (some ⟨ty, .value p⟩)) rest :=
      EntryOK.mono (root0 := x) hFSt hInW hNot hOK
    have hWFW : mem.StateWF stored1 := hWFS.writes hWr
    have hWFW' : ssa.regView.metaView.StateWF sd1 := (hWF'.start hB1c).writes hW1c
    obtain ⟨n', hWP', hRelN⟩ :=
      entry_params_progress hForm hHdr rest (hFSt.symm ▸ hCompat) hRelW hWFW hWFW' hOK' hRest
    exact ⟨n', .cons hB1c hW1c hWP', hRelN⟩

/-- **Entry parameter writes, register view to `Memory`** (the reverse of `entry_params_progress`).
When the register view writes the lowered parameters (`regParam`), `Memory` writes the entry
parameters (`memParam`, same order and values), and `StateRel` holds after them under `rho`
re-pointed at the header registers. -/
theorem entry_params_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile} (hForm : ssa.Formed) (hHdr : HeaderAgree mem ssa) {base : Nat}
    {ceiling : Nat} :
    ∀ (slots : List (EntrySlot language.operands.Ty)) {vals : List language.operands.Val}
      {rho : Rho language.operands.Ty lang.literal} {q q' n' : MemoryRegisters language profile},
      FrameCompat mem ssa q.frame base →
      StateRel mem ssa.regView base rho [] q q' →
      mem.StateWF q → ssa.regView.metaView.StateWF q' →
      EntryOK mem ssa.regView base q rho slots →
      ssa.regView.metaView.WriteParams (slots.map (EntrySlot.regParam base)) vals q' n' false ceiling →
      ∃ n, mem.WriteParams (slots.map EntrySlot.memParam) vals q n false ceiling ∧
        StateRel mem ssa.regView base (rhoAfterEntry rho slots) [] n n'
  | [], _, rho, q, q', n', _, hRel, _, _, _, hW => by
    cases hW
    exact ⟨q, .nil q, hRel⟩
  | .mat _ _ :: _, [], _, _, _, _, _, _, _, _, _, hW => by
    simp only [List.map_cons, EntrySlot.regParam] at hW; cases hW
  | .virt _ _ _ :: _, [], _, _, _, _, _, _, _, _, _, hW => by
    simp only [List.map_cons, EntrySlot.regParam] at hW; cases hW
  | .mat ty p :: rest, v :: vs, rho, q, q', n', hCompat, hRel, hWF, hWF', ⟨hMat, hNot, hOK⟩, hW => by
    obtain ⟨started', stored', hBeg', hWr', hRest'⟩ := WriteParams.cons_inv hW
    have eL := contains_agree (hRel.matLiveAgree p.root hMat)
    have hBegin : ∃ started, (if q.live.contains p.root then started = q
          else mem.Begins q p.root started ceiling) ∧
        StateRel mem ssa.regView base rho [] started started' ∧
        started.frame = q.frame ∧ started.initialized = q.initialized := by
      dsimp only [EntrySlot.regParam] at hBeg'
      rw [eL] at hBeg'
      split at hBeg'
      · rename_i hc
        subst hBeg'
        exact ⟨q, by simp only [hc, ↓reduceIte], hRel, rfl, rfl⟩
      · rename_i hc
        obtain ⟨started, hB, hR, hF, -, -, -, -⟩ := begins_mat_simulates hForm hCompat hRel p.root hMat hBeg'
        refine ⟨started, by simp only [hc, Bool.false_eq_true, ↓reduceIte]; exact hB, hR, hF, ?_⟩
        obtain ⟨-, hCase⟩ := hB
        rcases hCase with ⟨hV, _⟩ | ⟨_, layout, _, hSz⟩
        · rw [hMat] at hV; cases hV
        · rcases hSz with ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩ <;> rfl
    obtain ⟨started, hBeg, hRelS, hFS, hInitS⟩ := hBegin
    obtain ⟨stored, hWr, hRelW, hFW, -, -, -, -, -, -, hInW⟩ :=
      writes_mat_simulates hForm hHdr (hFS ▸ hCompat) hRelS p (hFS ▸ hMat) hWr'
    have hWFW : mem.StateWF stored := (hWF.start hBeg).writes hWr
    have hWFW' : ssa.regView.metaView.StateWF stored' := (hWF'.start hBeg').writes hWr'
    have hOK' : EntryOK mem ssa.regView base stored rho rest :=
      EntryOK.mono (root0 := p.root) (hFW.trans hFS)
        (fun r hr hm => hInitS ▸ (hInW r hr).mp hm) hNot hOK
    obtain ⟨n, hWP, hRelN⟩ :=
      entry_params_simulates hForm hHdr rest (((hFW.trans hFS)).symm ▸ hCompat) hRelW hWFW hWFW' hOK' hRest'
    exact ⟨n, .cons hBeg hWr hWP, hRelN⟩
  | .virt ty x p :: rest, v :: vs, rho, q, q', n', hCompat, hRel, hWF, hWF',
      ⟨hXCls, hXTy, hXPerm0, hRegTy, hNonInt, hNot, hOK⟩, hW => by
    obtain ⟨st1, sd1, hB1, hW1, hRest'⟩ := WriteParams.cons_inv hW
    -- `Memory` begins `x` when it is not live (a virtual begin only conses it)
    have hBegin : ∃ started : MemoryRegisters language profile,
        (if q.live.contains x then started = q else mem.Begins q x started ceiling) ∧
        StateRel mem ssa.regView base rho [] started q' ∧ started.frame = q.frame ∧
        started.initialized = q.initialized ∧ x ∈ started.live := by
      by_cases hc : q.live.contains x = true
      · exact ⟨q, by simp only [hc, ↓reduceIte], hRel, rfl, rfl, List.contains_iff_mem.mp hc⟩
      · refine ⟨{q with live := x :: q.live}, ?_, StateRel.mem_live_virtual hRel hXCls, rfl, rfl,
          List.mem_cons_self⟩
        simp only [hc, Bool.false_eq_true, ↓reduceIte]
        exact ⟨fun h => hc (List.contains_iff_mem.mpr h), .inl ⟨hXCls, rfl⟩⟩
    obtain ⟨started, hBeg, hRelS, hFS, hInitS, hXLive⟩ := hBegin
    have hWFS : mem.StateWF started := hWF.start hBeg
    have hXCls' : mem.classAt started.frame x = some .virtual := hFS ▸ hXCls
    have hXPerm : x ∈ started.initialized → language.operands.isCopy ty = true ∧
        ((AList.lookup mem.mutableLocals started.frame).getD []).contains x = true :=
      fun h => hFS ▸ hXPerm0 (hInitS ▸ h)
    have hRegTy' : ssa.regView.metaView.rootType q'.frame ⟨base + p.id⟩ = some ty := by
      rw [hRelS.frameEq, hFS]; exact hRegTy
    have hRegVirt : ssa.regView.metaView.classAt q'.frame ⟨base + p.id⟩ = some .virtual := by
      have h := (hCompat.regVirtual hForm p.id ty hRegTy).1
      rwa [← hFS, ← hRelS.frameEq] at h
    have hMut : ((AList.lookup ssa.regView.metaView.mutableLocals q'.frame).getD []).contains ⟨base + p.id⟩ = true := by
      have h := (hCompat.regVirtual hForm p.id ty hRegTy).2.2
      rwa [← hFS, ← hRelS.frameEq] at h
    -- the register view's single write, at the default ceiling
    obtain ⟨hB0, hSt1⟩ := begins_virtual_ceiling (ceiling := profile.memoryTarget.addressCeiling) hRegVirt hB1
    have hNoAddr := hWF'.current.noVirtAddr _ hRegVirt
    have hNoMv := fun path => hWF'.current.noVirtMoved _ path hRegVirt
    have hOwn : Own.OwnIdsBounded q'.ownership := hWF'.ownBounded
    have hPermR : (⟨base + p.id⟩ : PlaceId) ∈ q'.initialized → language.operands.isCopy ty = true ∧
        ((AList.lookup ssa.regView.metaView.mutableLocals q'.frame).getD []).contains ⟨base + p.id⟩ = true :=
      fun h => ⟨def_register_reinit_copy hRelS hXPerm hNonInt hRegTy' h, hMut⟩
    have hW0 : ssa.regView.metaView.Writes st1 (BIR.register base p) v sd1 := by
      rcases hSt1 with ⟨e, hLive⟩ | e
      · rw [e] at hW1 ⊢
        exact writes_virtual_ceiling hRegVirt hRegTy' hLive hNoAddr hNoMv hOwn hPermR hW1
      · rw [e] at hW1 ⊢
        exact writes_virtual_ceiling (s := {q' with live := (⟨base + p.id⟩ : PlaceId) :: q'.live})
          hRegVirt hRegTy' List.mem_cons_self hNoAddr hNoMv hOwn hPermR hW1
    have hParam : ssa.regView.metaView.ParamOutcome [⟨ty, BIR.register base p⟩] [v] q' sd1 false := by
      simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
      exact .cons hB0 hW0 (.nil _)
    obtain ⟨stored, hWr0, hRelW, -, -⟩ := write_virtual_simulates (hFS ▸ hCompat) hRelS hWFS hWF' hXCls' (hFS ▸ hXTy)
      hXLive hXPerm hRegVirt hNonInt hParam
    -- `Memory`'s write, moved to `ceiling`
    have hWr : mem.Writes started (ty := ty) ⟨⟨x, []⟩, .virtual⟩ v stored ceiling :=
      writes_virtual_ceiling hXCls' (hFS ▸ hXTy) hXLive (hWFS.current.noVirtAddr x hXCls')
        (fun path => hWFS.current.noVirtMoved x path hXCls') hWFS.ownBounded hXPerm hWr0
    have hFSt : stored.frame = q.frame := (writeValue_frame_virtual _ hWr0.2.2.1).trans hFS
    have hInW : ∀ r, r ≠ x → r ∈ stored.initialized → r ∈ q.initialized := by
      intro r hr hm
      exact hInitS ▸ writeValue_initialized_virtual _ hWr0.2.2.1 r hr hm
    have hOK' : EntryOK mem ssa.regView base stored (updateRho rho x (some ⟨ty, .value p⟩)) rest :=
      EntryOK.mono (root0 := x) hFSt hInW hNot hOK
    have hWFW : mem.StateWF stored := hWFS.writes hWr
    have hWFW' : ssa.regView.metaView.StateWF sd1 := (hWF'.start hB1).writes hW1
    obtain ⟨n, hWP, hRelN⟩ :=
      entry_params_simulates hForm hHdr rest (hFSt.symm ▸ hCompat) hRelW hWFW hWFW' hOK' hRest'
    exact ⟨n, .cons hBeg hWr hWP, hRelN⟩

/-! ## The fresh callee state -/

-- `calleeStart` is defined with the choice-threaded call (`SSARenamingStepChoice`).

/-- The fresh callee state is well formed when the caller's state is: the callee frame is empty,
the caller's frame (advanced) is saved unchanged, and the ownership is the caller's. -/
theorem _root_.Concrete.Interfaces.Memory.StateWF.calleeStart {memory : Memory lang profile}
    {a : MemoryRegisters language profile} (h : memory.StateWF a) (callee : FnId) (entry : BlockId)
    (dst : Option (Sigma (MemoryPlace language.operands.Ty))) :
    memory.StateWF (calleeStart callee entry a dst) := by
  refine ⟨Memory.FrameWF.empty memory callee entry 0 _, fun c hc => ?_, h.ownBounded⟩
  rcases List.mem_cons.mp hc with rfl | hc
  · exact h.current.congr
  · exact h.callers c hc

/-- **The two fresh callee states are related** under the empty `rho`, with no pending loads: their
frames are empty, the shared fields come from the related states after the operand reads, and the
pushed caller frames keep their addressed values. -/
theorem StateRel.calleeStart {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base base' : Nat} {rho : Rho language.operands.Ty lang.literal}
    {a a' : MemoryRegisters language profile} (hRel : StateRel mem rv base rho [] a a')
    (callee : FnId) (entry entry' : BlockId) (dst dst' : Option (Sigma (MemoryPlace language.operands.Ty))) :
    StateRel mem rv base' (fun _ => none) [] (SSARenamingSpike.calleeStart callee entry a dst)
      (SSARenamingSpike.calleeStart callee entry' a' dst') where
  frameEq := rfl
  bytesEq := hRel.bytesEq
  zeroValuesEq := rfl
  materializedEq := rfl
  addressIdsEq := rfl
  nextAddressIdEq := hRel.nextAddressIdEq
  ownershipEq := hRel.ownershipEq
  movedFieldsEq := rfl
  effectsEq := hRel.effectsEq
  exhaustedEq := rfl
  callersAddressedEq := by
    simp only [SSARenamingSpike.calleeStart, List.map_cons, hRel.callersAddressedEq]
    show ((a'.toMemoryFrame.addressIds, a'.toMemoryFrame.zeroValues) :: _) = _
    rw [hRel.addressIdsEq, hRel.zeroValuesEq]
    rfl
  matLiveAgree := fun _ _ => Iff.rfl
  matInitAgree := fun _ _ => Iff.rfl
  regLiveValid := fun _ h => nomatch h
  virtAgree := fun _ _ _ _ h => nomatch h
  pendingAgree := fun _ h => nomatch h
  pendingNodup := List.nodup_nil
  pendingDisjointRho := fun _ h => nomatch h
  linearOwned := fun _ _ _ _ h => nomatch h
  linearRhoUnique := fun _ _ _ _ _ _ _ _ _ _ _ _ h => nomatch h

/-- **The static entry clause gives the runtime entry conditions** in the fresh callee frame:
from the empty `rho`, each header register is fresh (the header registers are distinct, and the
`rho` being built maps only earlier parameters to earlier registers). -/
theorem EntryOK.of_static {mem : Memory lang profile} {rv : SpikeRegView lang profile} {base : Nat}
    {q : MemoryRegisters language profile} (hInit : q.initialized = []) :
    ∀ (slots : List (EntrySlot language.operands.Ty)) (rho : Rho language.operands.Ty lang.literal)
      (used : List Nat),
      (∀ z sr, rho z = some sr → match sr.2 with | .value r => r.id ∈ used | .literal _ => True) →
      (∀ i ∈ EntrySlot.regIds slots, i ∉ used) →
      (slots.map EntrySlot.root).Nodup → (EntrySlot.regIds slots).Nodup →
      (∀ s ∈ slots, match s with
        | .virt ty x p => mem.classAt q.frame x = some .virtual ∧ mem.rootType q.frame x = some ty ∧
            rv.metaView.rootType q.frame ⟨base + p.id⟩ = some ty
        | .mat _ pl => mem.classAt q.frame pl.root = some .materialized) →
      EntryOK mem rv base q rho slots
  | [], _, _, _, _, _, _, _ => trivial
  | .mat _ pl :: rest, rho, used, hRho, hFresh, hRoots, hRegs, hCls => by
    refine ⟨hCls _ List.mem_cons_self, fun s hs hEq => ?_, EntryOK.of_static hInit rest rho used hRho
      (fun i hi => hFresh i hi) (List.nodup_cons.mp hRoots).2 hRegs (fun s hs => hCls s (List.mem_cons_of_mem _ hs))⟩
    exact (List.nodup_cons.mp hRoots).1 (by
      have := List.mem_map_of_mem (f := EntrySlot.root) hs
      rw [hEq] at this; exact this)
  | .virt ty x p :: rest, rho, used, hRho, hFresh, hRoots, hRegs, hCls => by
    obtain ⟨h1, h2, h3⟩ := hCls _ List.mem_cons_self
    have hPNot : p.id ∉ used := hFresh p.id List.mem_cons_self
    have hRegs' := List.nodup_cons.mp hRegs
    refine ⟨h1, h2, fun h => absurd h (by rw [hInit]; exact List.not_mem_nil), h3, ?_, fun s hs hEq => ?_,
      EntryOK.of_static hInit rest _ (p.id :: used) ?_ ?_ (List.nodup_cons.mp hRoots).2 hRegs'.2
        (fun s hs => hCls s (List.mem_cons_of_mem _ hs))⟩
    · intro z sr _ hz
      have := hRho z sr hz
      obtain ⟨t, r⟩ := sr
      cases r with
      | literal _ => trivial
      | value r => exact fun hm => hPNot (by rw [List.mem_singleton] at hm; exact hm ▸ this)
    · exact (List.nodup_cons.mp hRoots).1 (by
        have := List.mem_map_of_mem (f := EntrySlot.root) hs
        rw [hEq] at this; exact this)
    · intro z sr hz
      by_cases hZX : z = x
      · subst hZX
        simp only [updateRho, ↓reduceIte, Option.some.injEq] at hz
        subst hz
        exact List.mem_cons_self
      · have : updateRho rho x (some ⟨ty, .value p⟩) z = rho z := by simp [updateRho, hZX]
        rw [this] at hz
        have := hRho z sr hz
        obtain ⟨t, r⟩ := sr
        cases r with
        | literal _ => trivial
        | value r => exact List.mem_cons_of_mem _ this
    · intro i hi hm
      rcases List.mem_cons.mp hm with rfl | hm
      · exact hRegs'.1 hi
      · exact hFresh i (List.mem_cons_of_mem _ hi) hm

/-- A block found in the function's graph is its `blockOf`. -/
theorem blockOf_of_find {mem : Memory lang profile} {fn : FnId} {g : MemoryGraph lang} {b : BlockId}
    {blk : MemoryBlock lang} (hg : mem.graphAt fn = some g) (hf : g.blocks.find? (·.id == b) = some blk) :
    blockOf mem fn b = some blk := by
  unfold blockOf; rw [hg]; exact hf

/-- **Call entry, `Memory` to register view.** When `Memory`'s call writes the callee's entry
parameters into the fresh frame, the register view writes the lowered entry parameters (from the
callee's `EntryRenames`) into its fresh frame, and the two callee states are related by
`ActiveRel` under the callee entry's `rho`: `StateRel` from the entry writes, and the point
relation at the entry block's first instruction. -/
theorem call_entry_progress {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {a a' n : MemoryRegisters language profile} (hRel : StateRel mem ssa.regView base rho [] a a')
    (hWF : mem.StateWF a) (hWF' : ssa.regView.metaView.StateWF a')
    {callee : FnId} {g : MemoryGraph lang} {entry : MemoryBlock lang}
    (hg : mem.graphAt callee = some g) (hEntry : g.blocks.find? (·.id == g.entry) = some entry)
    {values : List language.operands.Val} (dst dst' : Option (Sigma (MemoryPlace language.operands.Ty)))
    (hW : mem.ParamOutcome entry.params values (SSARenamingSpike.calleeStart callee g.entry a dst) n false) :
    ∃ (g' : MemoryGraph lang) (entry' : MemoryBlock lang) (n' : MemoryRegisters language profile),
      ssa.regView.metaView.graphAt callee = some g' ∧ g'.entry = g.entry ∧
      g'.blocks.find? (·.id == g'.entry) = some entry' ∧
      entry'.params.map Sigma.fst = entry.params.map Sigma.fst ∧
      ssa.regView.metaView.ParamOutcome entry'.params values
        (SSARenamingSpike.calleeStart callee g'.entry a' dst') n' false ∧
      ActiveRel mem ssa P ((P.witnessOf callee).entryRho g.entry) [] [] n n' := by
  obtain ⟨g0, g', entryM, entryR, slots, hg0, hg', hEq, hfM, hfR, hpM, hpR, hRoots, hRegs, hCls, hMap,
    hRho⟩ := P.entries callee g hg
  replace hCls := entrySlots_typed hForm hg' hfR hpR hCls
  cases (Option.some.inj (hg.symm.trans hg0))
  cases (Option.some.inj (hEntry.symm.trans hfM))
  have hCompat : FrameCompat mem ssa callee (ssa.baseOf callee) := P.compat callee (by rw [hg]; rfl)
  have hRel0 := hRel.calleeStart (base' := ssa.baseOf callee) callee g.entry g.entry dst dst'
  have hOK : EntryOK mem ssa.regView (ssa.baseOf callee) (SSARenamingSpike.calleeStart callee g.entry a dst)
      (fun _ => none) slots :=
    EntryOK.of_static rfl slots _ [] (fun _ _ h => nomatch h) (fun _ _ h => nomatch h) hRoots hRegs hCls
  have hW' : mem.WriteParams (slots.map EntrySlot.memParam) values
      (SSARenamingSpike.calleeStart callee g.entry a dst) n false := by
    rw [← hpM]; exact paramOutcome_false hW
  obtain ⟨n', hWR, hRelN⟩ := entry_params_progress hForm P.header slots hCompat hRel0 (hWF.calleeStart _ _ _)
    (hWF'.calleeStart _ _ _) hOK hW'
  have hCtx := (writeParams_grows hW' rfl).1
  have hCtx' := (writeParams_grows hWR rfl).1
  refine ⟨g', entryR, n', hg', hEq, by rw [hEq]; exact hfR, ?_, ?_, ?_⟩
  · rw [hpR, hpM, List.map_map, List.map_map]
    exact List.map_congr_left fun sl _ => by cases sl <;> rfl
  · rw [hEq]
    simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    rw [hpR]; exact hWR
  · refine ⟨R.of_stateRel (by rw [hCtx.1, hRho]; exact hRelN), ?_⟩
    have hBlk : blockOf mem callee g.entry = some entry := blockOf_of_find hg hEntry
    exact PointRel.entry P hCtx.1 hCtx.2.1 (hCtx'.1.trans rfl) hBlk hMap hCtx'.2.1 hCtx.2.2.1 hCtx'.2.2.1

/-- **The callee entry, register view to `Memory`** (the reverse of `call_entry_progress`): when
the register view's call finds the lowered callee and writes its entry parameters, `Memory`'s call
finds the callee and writes its entry parameters, and `ActiveRel` holds at the callee entry. -/
theorem call_entry_simulates {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {base : Nat} {rho : Rho language.operands.Ty lang.literal}
    {a a' n' : MemoryRegisters language profile} (hRel : StateRel mem ssa.regView base rho [] a a')
    (hWF : mem.StateWF a) (hWF' : ssa.regView.metaView.StateWF a')
    {callee : FnId} {g' : MemoryGraph lang} {entry' : MemoryBlock lang}
    (hg' : ssa.regView.metaView.graphAt callee = some g') (hEntry' : g'.blocks.find? (·.id == g'.entry) = some entry')
    {values : List language.operands.Val} (dst dst' : Option (Sigma (MemoryPlace language.operands.Ty)))
    (hW : ssa.regView.metaView.ParamOutcome entry'.params values (SSARenamingSpike.calleeStart callee g'.entry a' dst') n' false) :
    ∃ (g : MemoryGraph lang) (entry : MemoryBlock lang) (n : MemoryRegisters language profile),
      mem.graphAt callee = some g ∧ g'.entry = g.entry ∧
      g.blocks.find? (·.id == g.entry) = some entry ∧
      entry'.params.map Sigma.fst = entry.params.map Sigma.fst ∧
      mem.ParamOutcome entry.params values (SSARenamingSpike.calleeStart callee g.entry a dst) n false ∧
      ActiveRel mem ssa P ((P.witnessOf callee).entryRho g.entry) [] [] n n' := by
  obtain ⟨g, hg⟩ : ∃ g, mem.graphAt callee = some g := by
    have h := P.inventory callee
    rw [hg'] at h
    exact Option.isSome_iff_exists.mp (by simpa using h)
  obtain ⟨g0, g1, entryM, entryR, slots, hg0, hg1, hEq, hfM, hfR, hpM, hpR, hRoots, hRegs, hCls, hMap,
    hRho⟩ := P.entries callee g hg
  replace hCls := entrySlots_typed hForm hg1 hfR hpR hCls
  cases (Option.some.inj (hg.symm.trans hg0))
  cases (Option.some.inj (hg'.symm.trans hg1))
  rw [hEq] at hEntry'
  cases (Option.some.inj (hEntry'.symm.trans hfR))
  have hCompat : FrameCompat mem ssa callee (ssa.baseOf callee) := P.compat callee (by rw [hg]; rfl)
  have hRel0 := hRel.calleeStart (base' := ssa.baseOf callee) callee g.entry g.entry dst dst'
  have hOK : EntryOK mem ssa.regView (ssa.baseOf callee) (SSARenamingSpike.calleeStart callee g.entry a dst)
      (fun _ => none) slots :=
    EntryOK.of_static rfl slots _ [] (fun _ _ h => nomatch h) (fun _ _ h => nomatch h) hRoots hRegs hCls
  have hW' : ssa.regView.metaView.WriteParams (slots.map (EntrySlot.regParam (ssa.baseOf callee))) values
      (SSARenamingSpike.calleeStart callee g.entry a' dst') n' false := by
    rw [← hpR, ← hEq]; exact paramOutcome_false hW
  obtain ⟨n, hWM, hRelN⟩ := entry_params_simulates hForm P.header slots hCompat hRel0 (hWF.calleeStart _ _ _)
    (hWF'.calleeStart _ _ _) hOK hW'
  have hCtx := (writeParams_grows hWM rfl).1
  have hCtx' := (writeParams_grows hW' rfl).1
  refine ⟨g, entryM, n, hg, hEq, hfM, ?_, ?_, ?_⟩
  · rw [hpR, hpM, List.map_map, List.map_map]
    exact List.map_congr_left fun sl _ => by cases sl <;> rfl
  · simp only [Memory.ParamOutcome, Bool.false_eq_true, ↓reduceIte]
    rw [hpM]; exact hWM
  · refine ⟨R.of_stateRel (by rw [hCtx.1, hRho]; exact hRelN), ?_⟩
    have hBlk : blockOf mem callee g.entry = some entryM := blockOf_of_find hg hfM
    exact PointRel.entry P hCtx.1 hCtx.2.1 (hCtx'.1.trans rfl) hBlk hMap hCtx'.2.1 hCtx.2.2.1 hCtx'.2.2.1

/-! ## The caller side: the pushed frame -/

/-- **Inverting the call clause**: a call's renaming is `InstRenames.call`. -/
theorem InstRenames.call_inv {fn : FnId} {blk : BlockId} {idx : Nat}
    {rho0 rho' : Rho language.operands.Ty lang.literal} {orig : Origin} {callee : FnId}
    {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {checks : List OperationCheck}
    {ops : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {b : List Origin}
    (h : InstRenames fn blk idx rho0 ⟨orig, .call callee mDst mArgs checks⟩ ops b rho') :
    ∃ (rho1 : Rho language.operands.Ty lang.literal)
      (loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)))
      (sArgs : List (Sigma (SSARead language.operands.Ty lang.literal)))
      (sDst : Option (Sigma (SSADest language.operands.Ty))),
      OperandsRename (.instOperand fn blk idx) 0 rho0 mArgs loads sArgs rho1 ∧
      OptDestRenames rho1 mDst sDst rho' ∧
      ops = loads ++ [.located orig (.call callee sDst sArgs checks)] ∧ b = [] := by
  cases h with
  | call hArgs hDst => exact ⟨_, _, _, _, hArgs, hDst, rfl, rfl⟩

/-- **A call's synthetic loads are well formed** (`LoadsWellFormed`, derived by
`InstLoweredAt.loadsWellFormed`): the loads of the call at `hOp` that the point relation lowers. -/
theorem call_loadsWellFormed {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (hForm : ssa.Formed) (hPP : mem.PromotionPlacesWF language) {fn : FnId} {b b' : BlockId}
    {mBlk : MemoryBlock lang} (hBlk : blockOf mem fn b = some mBlk) {i : Nat} {orig : Origin}
    {callee : FnId} {mDst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {mArgs : List (Sigma (MemoryRead language.operands.Ty lang.literal))} {checks : List OperationCheck}
    (hOp : mBlk.body[i]? = some ⟨orig, .call callee mDst mArgs checks⟩)
    {rho rho1 : Rho language.operands.Ty lang.literal}
    {sBody loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))} {sBnd : List Origin}
    {sArgs : List (Sigma (SSARead language.operands.Ty lang.literal))}
    {sDst : Option (Sigma (SSADest language.operands.Ty))} {site : Nat → CFGSite}
    (hLook : AList.lookup (ssa.blocksOf fn) b' = some (sBody, sBnd))
    (hSub : List.Sublist (loads ++ [.located orig (.call callee sDst sArgs checks)]) sBody)
    (hFresh : LoadsFresh rho (loads ++ [.located orig (.call callee sDst sArgs checks)]))
    (hOR : OperandsRename site 0 rho mArgs loads sArgs rho1) :
    LoadsWellFormed mem ssa.regView fn (ssa.baseOf fn) rho loads [] :=
  InstLoweredAt.loadsWellFormed (tail := [_]) ⟨⟨_, _, _, hLook, hSub⟩, hFresh⟩ hForm hPP hBlk
    (List.mem_of_getElem? hOp) fun o ho => MatLoadIn.mono (fun _ h => List.mem_append_right _ h) (hOR.matLoads o ho)

/-- `FrameRel` does not read the program counter. -/
theorem FrameRel.setPC {mem : Memory lang profile} {rv : SpikeRegView lang profile} {base : Nat}
    {rho : Rho language.operands.Ty lang.literal} {pending : Pending language.operands.Ty language.operands.Val}
    {f f' : MemoryFrame language.operands.Val} (h : FrameRel mem rv base rho pending f f') (i i' : Nat) :
    FrameRel mem rv base rho pending {f with instruction := i} {f' with instruction := i'} := by
  cases h; constructor <;> assumption

/-- **The pushed caller frame is related.** After the call's operand reads (`StateRel` under
`rho1`, no pending loads), with the call site's renaming recorded in `s` (`SiteRenames`) and the
register view's resume point related under `rho2` (`PointRel` at `(blk, idx + 1)`), the two
continuations a call pushes satisfy `CallerRel` under `s`. -/
theorem CallerRel.push {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) {s : SavedFrame lang} {a a' : MemoryRegisters language profile}
    (hRel : StateRel mem ssa.regView (ssa.baseOf a.frame) s.rho1 [] a a')
    (hB : a.block = s.blk) (hI : a.instruction = s.idx) (hSite : SiteRenames mem a.frame s)
    (hLow : CallLowered ssa a.frame s.sDst) (hPt : PointRel mem ssa P s.rho2 0 a.advance.toMemoryFrame a'.advance.toMemoryFrame) :
    CallerRel mem ssa P s ⟨a.advance.toMemoryFrame, s.mDst⟩
      ⟨a'.advance.toMemoryFrame, decodeOptDest (ssa.baseOf a.frame) s.sDst⟩ where
  frame := hRel.toFrameRel.setPC _ _
  blockEq := hB
  pcEq := by show a.instruction + 1 = s.idx + 1; rw [hI]
  site := hSite
  lowered := hLow
  point := hPt
  destM := rfl
  destR := rfl

end Call

end Concrete.Memory.SSARenamingSpike
