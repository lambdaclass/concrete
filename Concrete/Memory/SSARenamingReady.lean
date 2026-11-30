import Concrete.Memory.SSARenamingHosted

/-!
# Readiness from the `Memory` step (IR1 spike, unsealed; rd14 C2)

The simulation and progress lemmas take runtime side conditions (`VirtualReadReady`,
`OperandReady`, `MixedArgsReady`, `OperandsReady`, `SlotsOK`). This file derives them from the
`Memory` step itself plus `Memory.StateWF`, so that no runtime hypothesis remains beyond the step:

- a successful `readValue` makes its operand ready (`OperandReady.of_readValue`), given only that
  a `.virtual`-tagged read place is whole (`ReadWhole`, a static fact of the read's own place);
- a successful `readOperands` makes the whole operand list ready (`OperandsReady.of_readOperands`,
  `MixedArgsReady.of_readOperands`);
- a successful non-exhausting parameter write makes its slots `SlotsOK` at the written state
  (`SlotsOK.of_writeParams`), given the sealed distinctness of the target's virtual parameter
  roots (`VirtualParamDestinations`); materialized parameter roots may repeat.
  The write permission of an initialized virtual parameter (Copy and mutable) is read off
  `authorizeWrite` (`virtual_write_mutable`).

`SlotsOK` is stated at the state after the argument reads (`qMid`), not before them: a jump may
move a root into its own parameter (`jump T(move x)` with `T(x)`), so a linear `x` initialized
before the reads is not initialized at the write.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section Ready

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- A `.virtual`-tagged place names a whole root (empty path). -/
def PlaceWhole {ty : language.operands.Ty} (pl : MemoryPlace language.operands.Ty ty) : Prop :=
  pl.storage = .virtual → pl.logical.path = []

/-- The read's own place is whole when it is `.virtual`-tagged. -/
def ReadWhole {ty : language.operands.Ty} : MemoryRead language.operands.Ty lang.literal ty → Prop
  | .literal _ => True
  | .copy pl => PlaceWhole pl
  | .move pl => PlaceWhole pl

/-- What a successful load of a place says about its root. -/
theorem loadValue_some_facts {mem : Memory lang profile} {q : MemoryRegisters language profile}
    {ty : language.operands.Ty} {pl : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    (h : mem.loadValue q pl = some v) :
    mem.classAt q.frame pl.logical.root = some pl.storage ∧
    ((mem.rootType q.frame pl.logical.root).bind fun rt => pl.logical.path.foldlM language.fieldType rt) =
      some ty ∧
    pl.logical.root ∈ q.live ∧ pl.logical.root ∈ q.initialized := by
  letI := language.typeDecidableEq
  unfold Memory.loadValue at h
  cases hI : Memory.initializedAt q pl.logical.root pl.logical.path with
  | false => rw [hI] at h; simp at h
  | true =>
    rw [hI] at h
    simp only [↓reduceIte] at h
    unfold Memory.loadBacking at h
    cases hV : mem.validPlace q pl with
    | false => rw [hV] at h; simp at h
    | true =>
      cases hL : q.live.contains pl.logical.root with
      | false => rw [hV, hL] at h; simp at h
      | true =>
        unfold Memory.validPlace at hV
        obtain ⟨hC, hT⟩ := of_decide_eq_true hV
        unfold Memory.initializedAt at hI
        refine ⟨hC, ?_, List.contains_iff_mem.mp hL, ?_⟩
        · simpa [bind] using hT
        · exact List.contains_iff_mem.mp (Bool.and_eq_true_iff.mp hI).1

theorem readValue_some_load {mem : Memory lang profile} {q q1 : MemoryRegisters language profile}
    {ty : language.operands.Ty} {r : MemoryRead language.operands.Ty lang.literal ty}
    {v : language.operands.Val} (h : mem.readValue q r = some (v, q1)) :
    match r with
    | .literal _ => True
    | .copy pl => mem.loadValue q pl = some v
    | .move pl => (mem.loadValue q pl).isSome = true := by
  cases r with
  | literal => trivial
  | copy pl => exact ((Memory.copyRead_iff mem q pl v q1).mp h).2.2.1
  | move pl =>
    have hSome : (mem.readValue q (.move pl)).isSome = true := by rw [h]; rfl
    exact ((Memory.moveRead_iff mem q pl).mp hSome).2

/-- **A successful read makes its operand ready.** -/
theorem OperandReady.of_readValue {mem : Memory lang profile} {q q1 : MemoryRegisters language profile}
    {ty : language.operands.Ty} {r : MemoryRead language.operands.Ty lang.literal ty}
    {v : language.operands.Val} (hWhole : ReadWhole r) (h : mem.readValue q r = some (v, q1)) :
    OperandReady mem q r := by
  have hLoad := readValue_some_load h
  have virt : ∀ (pl : MemoryPlace language.operands.Ty ty), PlaceWhole pl → pl.storage = .virtual →
      ∀ w, mem.loadValue q pl = some w →
      mem.classAt q.frame pl.logical.root = some .virtual ∧
      mem.rootType q.frame pl.logical.root = some ty ∧
      pl.logical.root ∈ q.live ∧ pl.logical.root ∈ q.initialized := by
    intro pl hW hS w hw
    obtain ⟨hC, hT, hL, hI⟩ := loadValue_some_facts hw
    rw [hW hS] at hT
    rw [hS] at hC
    refine ⟨hC, ?_, hL, hI⟩
    cases hr : mem.rootType q.frame pl.logical.root with
    | none => rw [hr] at hT; cases hT
    | some rt => rw [hr] at hT; simpa using hT
  cases r with
  | literal => trivial
  | copy pl =>
    simp only [OperandReady]
    cases hS : pl.storage with
    | virtual =>
      obtain ⟨hC, hT, hL, hI⟩ := virt pl hWhole hS v hLoad
      exact ⟨hC, hT, hL, hI, readValue_copy_isCopy h⟩
    | materialized =>
      have := (loadValue_some_facts hLoad).1
      rwa [hS] at this
  | move pl =>
    simp only [OperandReady]
    obtain ⟨w, hw⟩ := Option.isSome_iff_exists.mp hLoad
    cases hS : pl.storage with
    | virtual =>
      obtain ⟨hC, hT, hL, hI⟩ := virt pl hWhole hS w hw
      exact ⟨hC, hT, hL, hI, readValue_move_not_isCopy h⟩
    | materialized =>
      have := (loadValue_some_facts hw).1
      rwa [hS] at this

/-- A literal or a `.virtual`-tagged read. -/
def ReadIsVirtual {ty : language.operands.Ty} : MemoryRead language.operands.Ty lang.literal ty → Prop
  | .literal _ => True
  | .copy pl => pl.storage = .virtual
  | .move pl => pl.storage = .virtual

/-- `VirtualReadReady` for a virtual or literal read, from the read itself. -/
theorem VirtualReadReady.of_readValue {mem : Memory lang profile} {q q1 : MemoryRegisters language profile}
    {ty : language.operands.Ty} {r : MemoryRead language.operands.Ty lang.literal ty}
    {v : language.operands.Val} (hWhole : ReadWhole r)
    (hVirt : ReadIsVirtual r)
    (h : mem.readValue q r = some (v, q1)) : VirtualReadReady mem q r := by
  have hR := OperandReady.of_readValue hWhole h
  cases r with
  | literal => trivial
  | copy pl => simp only [OperandReady] at hR; simp only [ReadIsVirtual] at hVirt; rw [hVirt] at hR; exact hR
  | move pl => simp only [OperandReady] at hR; simp only [ReadIsVirtual] at hVirt; rw [hVirt] at hR; exact hR

/-- Every read of a list is whole. -/
def ReadsWhole (reads : List (Sigma (MemoryRead language.operands.Ty lang.literal))) : Prop :=
  ∀ r ∈ reads, ReadWhole (lang := lang) r.2

/-- **A successful `readOperands` makes the operand list ready.** -/
theorem OperandsReady.of_readOperands {mem : Memory lang profile} :
    ∀ {reads : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
      {q q1 : MemoryRegisters language profile} {vs : List language.operands.Val},
      ReadsWhole reads → mem.readOperands reads q = some (vs, q1) → OperandsReady mem q reads
  | [], _, _, _, _, _ => trivial
  | ⟨_, r⟩ :: rest, q, _, _, hW, h => by
    simp only [Memory.readOperands, bind, Option.bind] at h
    cases hr : mem.readValue q r with
    | none => rw [hr] at h; cases h
    | some p =>
      obtain ⟨v, qa⟩ := p
      rw [hr] at h
      cases hrest : mem.readOperands rest qa with
      | none => simp [hrest] at h
      | some p2 =>
        obtain ⟨vs2, qb⟩ := p2
        refine ⟨OperandReady.of_readValue (hW _ List.mem_cons_self) hr, fun v' q' hr' => ?_⟩
        rw [hr] at hr'
        obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hr')
        exact OperandsReady.of_readOperands (fun x hx => hW x (List.mem_cons_of_mem _ hx)) hrest

/-- **A successful `readOperands` makes mixed arguments ready.** -/
theorem MixedArgsReady.of_readOperands {mem : Memory lang profile} {tys : List language.operands.Ty}
    {mA : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {q q1 : MemoryRegisters language profile} {vs : List language.operands.Val}
    (hW : ReadsWhole mA.memoryReads) (h : mem.readOperands mA.memoryReads q = some (vs, q1)) :
    MixedArgsReady mem q mA :=
  OperandsReady.toMixed mA (OperandsReady.of_readOperands hW h)

/-! ## Write permission of a virtual destination -/

/-- The converse of `unaddressed_own_reinitialize_some` at `.owned`: reinitializing the fresh
slot of an unaddressed owned root needs a mutable root. -/
theorem unaddressed_own_reinitialize_mutable {memory : Memory lang profile}
    {state : MemoryRegisters language profile}
    {root : PlaceId} {ty : language.operands.Ty}
    (hNoAddr : AList.lookup state.addressIds root = none)
    (hBound : Own.OwnIdsBounded state.ownership) {owners : Own.State}
    (h : Own.reinitialize (memory.ownerView state root ty .owned).1
      (memory.ownerView state root ty .owned).2 = some owners) :
    ((AList.lookup memory.mutableLocals state.frame).getD []).contains root = true := by
  have hFresh := ownerView_unaddressed_fresh (memory := memory) (state := state)
    (root := root) (ty := ty) (status := .owned) hNoAddr hBound
  have hSlotNone : Own.slot state.ownership ⟨max state.nextAddressId state.ownership.nextPlace⟩ = none := by
    simpa [Memory.ownerView, hNoAddr] using hFresh.1
  unfold Own.reinitialize Memory.ownerView at h
  simp only [hNoAddr, Option.getD, hSlotNone, Option.map] at h
  simp only [Own.slot, List.find?_cons, beq_self_eq_true, bind, Option.bind] at h
  cases hM : ((AList.lookup memory.mutableLocals state.frame).getD []).contains root with
  | true => rfl
  | false =>
    exfalso
    simp at h
    have hc := List.contains_iff_mem.mpr h.1.1.2
    simp only [Option.getD] at hM
    rw [hM] at hc; cases hc

/-- **An initialized virtual destination that `Memory` writes is mutable.** -/
theorem virtual_write_mutable {mem : Memory lang profile} {s n : MemoryRegisters language profile}
    {ty : language.operands.Ty} {x : PlaceId} {v : language.operands.Val} {c : Nat}
    (hWF : mem.StateWF s) (hCls : mem.classAt s.frame x = some .virtual) (hInit : x ∈ s.initialized)
    (h : mem.writeValue s (ty := ty) ⟨⟨x, []⟩, .virtual⟩ v c = some n) :
    ((AList.lookup mem.mutableLocals s.frame).getD []).contains x = true := by
  have hNoAddr : AList.lookup s.addressIds x = none := hWF.current.noVirtAddr x hCls
  have hNoMoved : ∀ path, (x, path) ∉ s.movedFields := fun path => hWF.current.noVirtMoved x path hCls
  have hDiscFalse : ∀ allowCopy, mem.discardRemainder s (ty := ty) ⟨⟨x, []⟩, .virtual⟩ allowCopy c = false := by
    intro allowCopy
    unfold Memory.discardRemainder
    have hEmpty : (s.movedFields.filterMap fun (owner, moved) =>
        if owner == x && [].isPrefixOf moved then some (moved.drop 0) else none) = [] := by
      apply List.filterMap_eq_nil_iff.mpr
      intro e he
      obtain ⟨o, mp⟩ := e
      by_cases ho : o = x
      · subst ho; exact absurd he (hNoMoved mp)
      · simp [ho]
    change (!((s.movedFields.filterMap fun (owner, moved) =>
        if owner == x && [].isPrefixOf moved then some (moved.drop 0) else none).isEmpty) && _) = false
    rw [hEmpty]; rfl
  have hAnyFalse : (s.movedFields.any fun (owner, moved) => owner == x && moved.isPrefixOf []) = false := by
    apply List.any_eq_false.mpr
    intro e he
    obtain ⟨o, mp⟩ := e
    by_cases ho : o = x
    · subst ho; exact absurd he (hNoMoved mp)
    · simp [ho]
  unfold Memory.writeValue at h
  dsimp only at h
  by_cases hG : (!s.live.contains x || !mem.mayInitialize s (ty := ty) ⟨⟨x, []⟩, .virtual⟩ c) = true
  · simp only [hG, ↓reduceIte] at h; cases h
  simp only [Bool.eq_false_iff.mpr hG, Bool.false_eq_true, ↓reduceIte] at h
  cases hA : mem.authorizeWrite s (ty := ty) ⟨⟨x, []⟩, .virtual⟩ c with
  | none => rw [hA] at h; cases h
  | some owners =>
    unfold Memory.authorizeWrite Memory.writeOwnerView at hA
    rw [hDiscFalse true, hDiscFalse false] at hA
    simp only [Bool.false_and, Bool.false_eq_true, ↓reduceIte, Bool.or_false] at hA
    rw [hAnyFalse, Bool.or_false, List.contains_iff_mem.mpr hInit] at hA
    simp only [Bool.not_true, Bool.false_eq_true, ↓reduceIte] at hA
    exact unaddressed_own_reinitialize_mutable hNoAddr hWF.ownBounded hA

/-! ## `SlotsOK` from the parameter writes -/

/-- The head write of a non-exhausting parameter write, with its frame and growth facts. -/
theorem writeParams_head {mem : Memory lang profile} {c : Nat} {ty : language.operands.Ty}
    {place : MemoryPlace language.operands.Ty ty} {ps : List (Sigma (MemoryPlace language.operands.Ty))}
    {v : language.operands.Val} {vs : List language.operands.Val} {q n : MemoryRegisters language profile}
    (h : mem.WriteParams (⟨ty, place⟩ :: ps) (v :: vs) q n false c) (hWF : mem.StateWF q) :
    ∃ started stored, started.frame = q.frame ∧ stored.frame = q.frame ∧
      (∀ r, r ∈ q.initialized → r ∈ started.initialized) ∧
      (∀ r, r ∈ q.initialized → r ∈ stored.initialized) ∧
      mem.StateWF started ∧ mem.Writes started place v stored c ∧ mem.StateWF stored ∧
      mem.WriteParams ps vs stored n false c := by
  obtain ⟨started, stored, hStart, hW, hRest⟩ := WriteParams.cons_inv h
  have hS : Ctx q started ∧ Grows q.toMemoryFrame started.toMemoryFrame := by
    split at hStart
    · subst hStart; exact ⟨Ctx.refl _, GrowsBut.refl _ _⟩
    · exact begins_grows hStart
  have hWFs : mem.StateWF started := hWF.start hStart
  obtain ⟨⟨hC1, -⟩, hG1, -⟩ := writes_evStep hW
  exact ⟨started, stored, hS.1.1, hC1.1.trans hS.1.1, fun r hr => (hS.2.2 r id).2.1 hr,
    fun r hr => (hG1.2 r id).2.1 ((hS.2.2 r id).2.1 hr), hWFs, hW, hWFs.writes hW, hRest⟩

theorem EdgeSlot.virtualParamDestinations_tail {Ty Val : Type} (sl : EdgeSlot Ty Val)
    (rest : List (EdgeSlot Ty Val))
    (h : VirtualParamDestinations ((sl :: rest).map EdgeSlot.memParam)) :
    VirtualParamDestinations (rest.map EdgeSlot.memParam) := by
  cases sl <;> simp_all [VirtualParamDestinations, EdgeSlot.memParam]

theorem EdgeSlot.virtualParamDestinations_head {Ty Val : Type} {ty : Ty} {x : PlaceId}
    {c : SSAValue Ty ty} {v : Val} (rest : List (EdgeSlot Ty Val))
    (h : VirtualParamDestinations ((EdgeSlot.virt ty x c v :: rest).map EdgeSlot.memParam)) :
    ∀ ty' x' (c' : SSAValue Ty ty') v', EdgeSlot.virt ty' x' c' v' ∈ rest → x' ≠ x := by
  intro ty' x' c' v' hm hx
  subst hx
  simp only [VirtualParamDestinations, List.map_cons, EdgeSlot.memParam, List.filter_cons, beq_self_eq_true,
    ↓reduceIte, List.map_cons, List.nodup_cons, List.mem_map, List.mem_filter] at h
  exact h.1.1 ⟨_, ⟨⟨_, hm, rfl⟩, rfl⟩, rfl⟩

/-- **The slots of a successful non-exhausting parameter write are `SlotsOK` at the state it
starts from**, given the sealed `VirtualParamDestinations` of the target block's parameters
(distinct virtual roots). A virtual root differs from every materialized root because
`classAt` is a function; materialized roots may repeat. -/
theorem SlotsOK.of_writeParams {mem : Memory lang profile} {c : Nat} :
    ∀ (slots : List (EdgeSlot language.operands.Ty language.operands.Val))
      {vals : List language.operands.Val} {q n : MemoryRegisters language profile},
      VirtualParamDestinations (slots.map EdgeSlot.memParam) → mem.StateWF q →
      mem.WriteParams (slots.map EdgeSlot.memParam) vals q n false c → SlotsOK mem q slots
  | [], _, _, _, _, _, _ => trivial
  | sl :: rest, vals, q, n, hVP, hWF, h => by
    letI := language.typeDecidableEq
    have hVP' := EdgeSlot.virtualParamDestinations_tail sl rest hVP
    cases vals with
    | nil => cases sl <;> cases h
    | cons v vs =>
      cases sl with
      | mat ty p cap val =>
        obtain ⟨started, stored, hFs, hFt, -, hIt, hWFs, hW, hWFt, hRest⟩ := writeParams_head h hWF
        have hRestQ : SlotsOK mem q rest :=
          SlotsOK.mono_sub (q := stored) (n := q) hFt.symm hIt
            (SlotsOK.of_writeParams rest hVP' hWFt hRest)
        have hDec := of_decide_eq_true hW.1.1
        rw [hFs] at hDec
        exact ⟨hDec.1, hRestQ⟩
      | virt ty x cap val =>
        obtain ⟨started, stored, hFs, hFt, hIs, hIt, hWFs, hW, hWFt, hRest⟩ := writeParams_head h hWF
        have hRestQ : SlotsOK mem q rest :=
          SlotsOK.mono_sub (q := stored) (n := q) hFt.symm hIt
            (SlotsOK.of_writeParams rest hVP' hWFt hRest)
        have hDec := of_decide_eq_true hW.1.1
        rw [hFs] at hDec
        obtain ⟨hCls, hTy⟩ := hDec
        have hDist : ∀ s ∈ rest, s.root ≠ x := by
          intro s hs hEq
          cases s with
          | mat ty' p' c' v' =>
            have hM := SlotsOK.mat_mem rest hRestQ ty' p' c' v' hs
            simp only [EdgeSlot.root] at hEq
            rw [hEq, hCls] at hM; cases hM
          | virt ty' x' c' v' =>
            exact EdgeSlot.virtualParamDestinations_head rest hVP ty' x' c' v' hs hEq
        have hTy' : mem.rootType q.frame x = some ty := by
          simp only [bind, List.foldlM_nil] at hTy
          cases hr : mem.rootType q.frame x with
          | none => rw [hr] at hTy; cases hTy
          | some rt => rw [hr] at hTy; simpa using hTy
        refine ⟨hCls, hTy', fun hI => ?_, hDist, hRestQ⟩
        have hIs' : x ∈ started.initialized := hIs x hI
        have hClsS : mem.classAt started.frame x = some .virtual := by rw [hFs]; exact hCls
        have hCopy : language.operands.isCopy ty = true :=
          hW.1.2 (initializedAt_of_no_moved hIs' fun path => hWFs.current.noVirtMoved x path hClsS)
        refine ⟨hCopy, ?_⟩
        have := virtual_write_mutable hWFs hClsS hIs' hW.2.2.1
        rwa [hFs] at this

/-- The sealed `VirtualParamsWF` at a block reached by `blockAt`. -/
theorem virtualParamDestinations_of_blockAt {mem : Memory lang profile}
    (hVP : mem.VirtualParamsWF) {q : MemoryRegisters language profile} {blk : MemoryBlock lang}
    (h : mem.blockAt q = some blk) : VirtualParamDestinations blk.params := by
  obtain ⟨g, hg, hb, -⟩ := blockAt_spec h
  unfold Memory.graphAt at hg
  obtain ⟨⟨locals, g'⟩, hl, he⟩ := Option.map_eq_some_iff.mp hg
  cases he
  exact hVP _ (AList.lookup_mem hl) blk hb

/-! ## Static wholeness of renamed reads -/

/-- A renamed read is whole: a renamed virtual read names a whole root. -/
theorem ReadRenames.whole {site : CFGSite} {rho rho' : Rho language.operands.Ty lang.literal}
    {ty : language.operands.Ty} {r : MemoryRead language.operands.Ty lang.literal ty}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sr : SSARead language.operands.Ty lang.literal ty}
    (h : ReadRenames site rho r loads sr rho') : ReadWhole r := by
  cases h with
  | literal => trivial
  | virtualCopy => intro _; rfl
  | virtualMove => intro _; rfl
  | materializedLoad mode p v _ =>
    cases mode <;> (intro hS; cases hS)

/-- A renamed read without loads is a literal or a virtual read. -/
theorem ReadRenames.isVirtual_of_nil {site : CFGSite} {rho rho' : Rho language.operands.Ty lang.literal}
    {ty : language.operands.Ty} {r : MemoryRead language.operands.Ty lang.literal ty}
    {sr : SSARead language.operands.Ty lang.literal ty}
    (h : ReadRenames site rho r [] sr rho') : ReadIsVirtual r := by
  cases h with
  | literal => trivial
  | virtualCopy => rfl
  | virtualMove => rfl

theorem ArgsRename.readsWhole {siteOf : Nat → CFGSite} :
    ∀ {i : Nat} {rho rho' : Rho language.operands.Ty lang.literal} {tys : List language.operands.Ty}
      {mA : Args (MemoryRead language.operands.Ty lang.literal) tys}
      {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
      {sA : Args (SSARead language.operands.Ty lang.literal) tys},
      ArgsRename siteOf i rho mA loads sA rho' → ReadsWhole (lang := lang) mA.memoryReads
  | _, _, _, _, _, _, _, .nil => fun _ h => nomatch h
  | _, _, _, _, _, _, _, .cons hr rest => by
    intro x hx
    rcases List.mem_cons.mp hx with rfl | hx
    · exact hr.whole
    · exact ArgsRename.readsWhole rest x hx

/-! ## Filling the edge slots from the `Memory` transfer -/

/-- The runtime slots: the static slots filled with the transferred values, in parameter order. -/
def EdgeSlot.fill {Ty Val : Type} : List (EdgeSlot Ty Unit) → List Val → List (EdgeSlot Ty Val)
  | .mat ty p c _ :: rest, v :: vs => .mat ty p c v :: fill rest vs
  | .virt ty x c _ :: rest, v :: vs => .virt ty x c v :: fill rest vs
  | _, _ => []

theorem EdgeSlot.fill_spec {Ty Val : Type} :
    ∀ (slots0 : List (EdgeSlot Ty Unit)) (vals : List Val), vals.length = slots0.length →
      (fill slots0 vals).map shape = slots0 ∧
      (allCaps (fill slots0 vals)).map (fun e => e.2.2) = vals
  | [], [], _ => ⟨rfl, rfl⟩
  | [], _ :: _, h => by simp at h
  | _ :: _, [], h => by simp at h
  | .mat ty p c () :: rest, v :: vs, h => by
    obtain ⟨h1, h2⟩ := fill_spec rest vs (by simpa using h)
    exact ⟨by simp [fill, shape, h1], by simp [fill, allCaps, h2]⟩
  | .virt ty x c () :: rest, v :: vs, h => by
    obtain ⟨h1, h2⟩ := fill_spec rest vs (by simpa using h)
    exact ⟨by simp [fill, shape, h1], by simp [fill, allCaps, h2]⟩

/-- **The runtime filling of an edge clause, from the `Memory` transfer.** At the state `qMid`
after the argument reads, the filled slots are `SlotsOK`, their capture values are the read
values, and the arguments were ready. The transfer may exhaust: an exhausted transfer is valid at
its transfer ceiling (`ParamsValid`), and `SlotsOK` is read off that write. -/
theorem EdgeRenaming.fill_of_transfer {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {base : Nat} {fn : FnId} {siteOf : Nat → CFGSite} {entry : Rho language.operands.Ty lang.literal}
    {T S C : BlockId} {tys : List language.operands.Ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) tys}
    {loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang))}
    {sArgs : Args (SSARead language.operands.Ty lang.literal) tys}
    {rhoEnd rho1 : Rho language.operands.Ty lang.literal}
    {slots0 : List (EdgeSlot language.operands.Ty Unit)} {ps : List Nat}
    {ks0 : List (CarriedSlot language.operands.Ty lang.literal Unit)} {blkS blkC blkT blkM : MemoryBlock lang}
    (h : EdgeRenaming mem rv base fn siteOf entry T S C mArgs loads sArgs rhoEnd rho1 slots0 ps ks0
      blkS blkC blkT blkM)
    {q n : MemoryRegisters language profile} (hFrame : q.frame = fn)
    (hVF : mem.VirtualRootsFieldless) (hVP : mem.VirtualParamsWF) (hWF : mem.StateWF q)
    {ex : Bool} (hT : mem.Transfer ⟨T, mArgs.memoryReads⟩ q n ex) :
    ∃ (vals : List language.operands.Val) (qMid : MemoryRegisters language profile),
      mem.readOperands mArgs.memoryReads q = some (vals, qMid) ∧
      MixedArgsReady mem q mArgs ∧
      (EdgeSlot.fill slots0 vals).map EdgeSlot.shape = slots0 ∧
      (EdgeSlot.allCaps (EdgeSlot.fill slots0 vals)).map (fun e => e.2.2) = vals ∧
      SlotsOK mem qMid (EdgeSlot.fill slots0 vals) := by
  obtain ⟨vals, qMid, blk, hRead, hBlk, -, hPO⟩ := hT
  have hBlkM := h.blockM q hFrame
  rw [hBlkM] at hBlk
  cases Option.some.inj hBlk
  -- a normal write at the physical ceiling, or (exhausted) the valid write at the transfer ceiling
  obtain ⟨c, nx, hPO⟩ : ∃ c nx, mem.WriteParams blkM.params vals { qMid with block := T, instruction := 0 }
      nx false c := by
    cases ex
    · exact ⟨_, n, hPO⟩
    · obtain ⟨-, ⟨-, nx, hW⟩, -⟩ := hPO
      exact ⟨_, nx, hW⟩
  rw [h.paramsM] at hPO
  have hLen : vals.length = slots0.length := by
    simpa using (WriteParams.length_eq hPO).symm
  obtain ⟨hShape, hVals⟩ := EdgeSlot.fill_spec slots0 vals hLen
  have hParams : (EdgeSlot.fill slots0 vals).map EdgeSlot.memParam = slots0.map EdgeSlot.memParam := by
    have e : ((EdgeSlot.fill slots0 vals).map EdgeSlot.shape).map EdgeSlot.memParam =
        (EdgeSlot.fill slots0 vals).map EdgeSlot.memParam := by
      rw [List.map_map]; exact List.map_congr_left fun sl _ => EdgeSlot.memParam_shape sl
    rw [hShape] at e; exact e.symm
  rw [← hParams] at hPO
  have hWFT : mem.StateWF { qMid with block := T, instruction := 0 } :=
    (hWF.readOperands hVF hRead).1.congr
  have hVPT : VirtualParamDestinations ((EdgeSlot.fill slots0 vals).map EdgeSlot.memParam) := by
    rw [hParams, ← h.paramsM]; exact virtualParamDestinations_of_blockAt hVP hBlkM
  have hOKT := SlotsOK.of_writeParams _ hVPT hWFT hPO
  refine ⟨vals, qMid, hRead, MixedArgsReady.of_readOperands h.argsRename.readsWhole hRead, hShape, hVals,
    SlotsOK.mono_sub (q := { qMid with block := T, instruction := 0 }) (n := qMid) rfl (fun _ h => h) hOKT⟩

/-! ## The premises of an `.op` step from the source's own step -/

/-- **An `.op` into a virtual root, read off the source's step (rd20 task 1).** Any `Memory` step of
the instruction (at any choice, normal or exhausting) makes the mixed arguments ready, the
destination live, and the destination writable after the argument reads (Copy and mutable when
still initialized there). These are the premises `op_with_loads_simulates_at` takes, so the backward
`.op` step needs nothing beyond source safety. -/
theorem op_source_ready {mem : Memory lang profile} {q p : MemoryRegisters language profile}
    {c : StepChoice language} {ex : Bool}
    {opcode : Operator} {types : List language.operands.Ty} {ty : language.operands.Ty} {x : PlaceId}
    {fop : lang.operation opcode types ty}
    {mArgs : Args (MemoryRead language.operands.Ty lang.literal) types}
    {checks : List OperationCheck} {addrs : List (Sigma (Place language.operands.Ty))}
    (hPresOwn : PreservesOwnIdsBounded language) (hVF : mem.VirtualRootsFieldless)
    (hWF : mem.StateWF q) (hW : ReadsWhole mArgs.memoryReads)
    (hMatAddrs : ∀ p ∈ addrs, mem.classAt q.frame p.2.root = some .materialized)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (h : mem.InstructionStepChoice c q p false false
      (.op ⟨⟨x, []⟩, .virtual⟩ fop mArgs checks (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) ex) :
    MixedArgsReady mem q mArgs ∧ x ∈ q.live ∧
      (∀ vs a, mem.readArgs mArgs q = some (vs, a) → x ∈ a.initialized →
        language.operands.isCopy ty = true ∧
        ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true) := by
  obtain ⟨values, afterReads, operands, result, effects, changed, stored, -, hRead, -, -, hOp, -,
    hDest, -⟩ := h
  have hRead' := hRead
  rw [readArgs_eq_readOperands] at hRead'
  have hDest' : mem.Writes (Memory.applyOperation (Memory.prepareAddresses afterReads
      (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed)
      (⟨⟨x, []⟩, .virtual⟩ : MemoryPlace _ ty) result stored := by
    cases ex
    · exact hDest.2
    · exact hDest.elim
  obtain ⟨hFP, hLP, hIP, -⟩ := prepareAddresses_fields afterReads
    (addrs.map fun (p : Sigma (Place language.operands.Ty)) =>
      (⟨p.1, ⟨p.2, .materialized⟩⟩ : Sigma (MemoryPlace language.operands.Ty)))
  obtain ⟨hIR, hLR⟩ := readArgs_initialized_subset hRead
  have hFR : afterReads.frame = q.frame := readOperands_frame hRead'
  refine ⟨MixedArgsReady.of_readOperands hW hRead', ?_, ?_⟩
  · have hL := Memory.writeValue_live hDest'.2.2.1
    rw [← hLR, ← hLP]
    exact List.contains_iff_mem.mp hL
  · intro vs a hA hIn
    rw [hRead] at hA
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hA)
    have hWFA : mem.StateWF (Memory.applyOperation (Memory.prepareAddresses afterReads
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed) :=
      ((hWF.readArgs hVF hRead).prepareAddresses_mat fun p hp => hFR ▸ hMatAddrs p hp).applyOperation
        (hPresOwn _ _ _ _ _ _ _ _ _ _ _ hOp
          ((hWF.readArgs hVF hRead).prepareAddresses_mat fun p hp => hFR ▸ hMatAddrs p hp).ownBounded)
    have hInA : x ∈ (Memory.applyOperation (Memory.prepareAddresses afterReads
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed).initialized := by
      change x ∈ (Memory.prepareAddresses afterReads _).initialized
      rw [hIP]; exact hIn
    have hFA : (Memory.applyOperation (Memory.prepareAddresses afterReads
        (addrs.map fun p => ⟨p.1, ⟨p.2, .materialized⟩⟩)) false changed).frame = q.frame :=
      hFP.trans hFR
    have hClsA := hFA ▸ hXCls
    refine ⟨hDest'.1.2 ?_, hFA ▸ virtual_write_mutable hWFA hClsA hInA hDest'.2.2.1⟩
    unfold Memory.initializedAt
    rw [List.contains_iff_mem.mpr hInA, Bool.true_and, Bool.not_eq_true']
    apply List.any_eq_false.mpr
    intro e he
    have := hWFA.current.noVirtMoved x e.2 hClsA
    obtain ⟨o, mp⟩ := e
    by_cases ho : o = x
    · subst ho; exact absurd he this
    · simp [ho]

/-! ## The premises of a virtual `.bind`/`.assign` from the source's own step -/

/-- A successful whole read defines its source: a literal encodes, and a virtual read names a
ready root that holds a value (`virtual_loadValue_eq`). -/
theorem SourceReadDefined.of_readValue {mem : Memory lang profile}
    {q q1 : MemoryRegisters language profile} {ty : language.operands.Ty}
    {r : MemoryRead language.operands.Ty lang.literal ty} {v : language.operands.Val}
    (hWF : mem.StateWF q) (hWhole : ReadWhole r) (h : mem.readValue q r = some (v, q1)) :
    SourceReadDefined mem q r := by
  have hReady := OperandReady.of_readValue hWhole h
  have hLoad := readValue_some_load h
  have val : ∀ (pl : MemoryPlace language.operands.Ty ty), PlaceWhole pl → pl.storage = .virtual →
      mem.classAt q.frame pl.logical.root = some .virtual →
      mem.rootType q.frame pl.logical.root = some ty → pl.logical.root ∈ q.live →
      pl.logical.root ∈ q.initialized → ∀ w, mem.loadValue q pl = some w →
      ∃ v, AList.lookup q.virtualValues pl.logical.root = some v := by
    rintro ⟨⟨root, path⟩, st⟩ hW hS hC hT hL hI w hw
    obtain rfl : path = [] := hW hS
    obtain rfl : st = .virtual := hS
    rw [virtual_loadValue_eq hC hT hL hI (hWF.current.noVirtMoved root · hC)] at hw
    exact ⟨w, hw⟩
  cases r with
  | literal lit =>
    simp only [SourceReadDefined]
    rw [Memory.readLiteral_eq] at h
    cases hl : language.literal ty lit.encoding with
    | none => simp [hl] at h
    | some w => exact ⟨w, rfl⟩
  | copy pl =>
    simp only [SourceReadDefined]
    simp only [OperandReady] at hReady
    cases hS : pl.storage with
    | virtual =>
      rw [hS] at hReady
      obtain ⟨hC, hT, hL, hI, -⟩ := hReady
      exact ⟨⟨hC, hT, hL, hI, readValue_copy_isCopy h⟩, val pl hWhole hS hC hT hL hI v hLoad⟩
    | materialized => rw [hS] at hReady; exact hReady
  | move pl =>
    simp only [SourceReadDefined]
    simp only [OperandReady] at hReady
    obtain ⟨w, hw⟩ := Option.isSome_iff_exists.mp hLoad
    cases hS : pl.storage with
    | virtual =>
      rw [hS] at hReady
      obtain ⟨hC, hT, hL, hI, -⟩ := hReady
      exact ⟨⟨hC, hT, hL, hI, readValue_move_not_isCopy h⟩, val pl hWhole hS hC hT hL hI w hw⟩
    | materialized => rw [hS] at hReady; exact hReady

/-- **A whole virtual move un-initializes its root.** After `move y` of a whole virtual root, `y`
is not initialized: the self-move `x := move x` writes `x` fresh, so its after-read write
permission holds whatever `x`'s mutability. -/
theorem virtual_move_uninit {mem : Memory lang profile} {q a : MemoryRegisters language profile}
    {ty : language.operands.Ty} {y : PlaceId} {v : language.operands.Val}
    (hWF : mem.StateWF q) (h : mem.readValue q (ty := ty) (.move ⟨⟨y, []⟩, .virtual⟩) = some (v, a)) :
    y ∉ a.initialized := by
  have hDef : SourceReadDefined mem q (ty := ty) (.move ⟨⟨y, []⟩, .virtual⟩) :=
    SourceReadDefined.of_readValue hWF (fun _ => rfl) h
  obtain ⟨⟨hC, hT, hL, hI, hLin⟩, w, hw⟩ := hDef
  rw [virtual_move_readValue hWF hC hT hL hI hLin hw] at h
  obtain ⟨-, rfl⟩ := Prod.mk.inj (Option.some.inj h)
  exact cf_nodup_not_mem_erase hWF.current.initNodup

/-- **A virtual write after a read, read off the source's step (rd21 task 1).** A `Memory` read of
`src` followed by the write of the virtual root `x` defines the source, makes `x` live, and makes
`x` writable after the read (Copy and mutable when still initialized there): the premises
`virtual_zero_write_core` takes. The permission is the after-read form the write checks, so the
self-move `x := move x` of a linear `x` is covered (the read un-initializes `x`). -/
theorem virtual_write_source_ready {mem : Memory lang profile}
    {q afterRead stored : MemoryRegisters language profile} {ty : language.operands.Ty} {x : PlaceId}
    {src : MemoryRead language.operands.Ty lang.literal ty} {val : language.operands.Val}
    (hVF : mem.VirtualRootsFieldless) (hWF : mem.StateWF q) (hW : ReadWhole src)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (hRead : mem.readValue q src = some (val, afterRead))
    (hDest : mem.Writes afterRead (⟨⟨x, []⟩, .virtual⟩ : MemoryPlace _ ty) val stored) :
    SourceReadDefined mem q src ∧ x ∈ q.live ∧
      (∀ v a, mem.readValue q src = some (v, a) → x ∈ a.initialized →
        language.operands.isCopy ty = true ∧
        ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true) := by
  obtain ⟨-, hLR, -⟩ := readValue_initialized_subset hRead
  have hFR : afterRead.frame = q.frame := (readValue_frame_effects_inst hRead).1
  refine ⟨SourceReadDefined.of_readValue hWF hW hRead, ?_, ?_⟩
  · have hL := Memory.writeValue_live hDest.2.2.1
    rw [← hLR]
    exact List.contains_iff_mem.mp hL
  · intro v a hA hIn
    rw [hRead] at hA
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hA)
    have hWFA : mem.StateWF afterRead := hWF.readValue hVF hRead
    have hClsA := hFR ▸ hXCls
    refine ⟨hDest.1.2 ?_, hFR ▸ virtual_write_mutable hWFA hClsA hIn hDest.2.2.1⟩
    unfold Memory.initializedAt
    rw [List.contains_iff_mem.mpr hIn, Bool.true_and, Bool.not_eq_true']
    apply List.any_eq_false.mpr
    intro e he
    have := hWFA.current.noVirtMoved x e.2 hClsA
    obtain ⟨o, mp⟩ := e
    by_cases ho : o = x
    · subst ho; exact absurd he this
    · simp [ho]

/-- The premises of a virtual `.bind` or `.assign` from any `Memory` step of it (at any choice):
`virtual_write_source_ready`, and the step is normal and chooses nothing (no placement, no
answer). -/
theorem bindAssign_source_ready {mem : Memory lang profile} {q p : MemoryRegisters language profile}
    {c : StepChoice language} {ex : Bool} {ty : language.operands.Ty} {x : PlaceId}
    {src : MemoryRead language.operands.Ty lang.literal ty}
    {inst : MemoryInst lang}
    (hInst : inst = .bind ⟨⟨x, []⟩, .virtual⟩ src ∨ inst = .assign ⟨⟨x, []⟩, .virtual⟩ src)
    (hVF : mem.VirtualRootsFieldless) (hWF : mem.StateWF q) (hW : ReadWhole src)
    (hXCls : mem.classAt q.frame x = some .virtual)
    (h : mem.InstructionStepChoice c q p false false inst ex) :
    ex = false ∧ c = ⟨[], none⟩ ∧ SourceReadDefined mem q src ∧ x ∈ q.live ∧
      (∀ v a, mem.readValue q src = some (v, a) → x ∈ a.initialized →
        language.operands.isCopy ty = true ∧
        ((AList.lookup mem.mutableLocals q.frame).getD []).contains x = true) := by
  obtain ⟨pls, ans⟩ := c
  rcases hInst with rfl | rfl
  · obtain ⟨hAns, val, afterRead, stored, hRead, hDest, -⟩ := h
    cases ex
    · obtain ⟨hPl, hWr⟩ := hDest
      cases hPl; cases hAns
      exact ⟨rfl, rfl, virtual_write_source_ready hVF hWF hW hXCls hRead hWr⟩
    · exact hDest.elim
  · cases ex
    · obtain ⟨hPl, hAns, val, afterRead, stored, hRead, hWr, -⟩ := h
      cases hPl; cases hAns
      exact ⟨rfl, rfl, virtual_write_source_ready hVF hWF hW hXCls hRead hWr⟩
    · exact h.elim

/-! ## Witness: the self-move of an immutable linear root -/

/-- **The self-move `x := move x` (rd21 task 1).** An immutable (`mutableLocals = []`) linear
virtual root `⟨3⟩`, initialized and holding `v_y`, is bound to its own move. The before-read
permission fails (`⟨3⟩` is initialized and not mutable), yet the step is accepted: the read
un-initializes `⟨3⟩` (`virtual_move_uninit`), so the after-read permission holds and `Memory`
writes `⟨3⟩` fresh. The register view takes zero steps, and `R` relates the result to the unchanged
register state with `⟨3⟩` still renamed to `v_y`. -/
theorem concrete_zero_linear_self_move_step :
    let vY : SSAValue EarlyTy witnessLinTy := ⟨2⟩
    let rho0 : Rho EarlyTy witnessLowering.literal :=
      fun p => if p = ⟨3⟩ then some ⟨witnessLinTy, .value vY⟩ else none
    let mem : Memory witnessLowering witnessProfile := {
      r2MixMem with
      layouts := [(witnessFn, [])]
      storage := [(witnessFn, [(⟨0⟩, .virtual), (⟨3⟩, .virtual)])] }
    let rv : SpikeRegView witnessLowering witnessProfile := r2MixRV
    let q0 : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨3⟩, .other witnessLinDecl)], [], [⟨0⟩, ⟨3⟩], [⟨3⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    let q0' : MemoryRegisters r2Language witnessProfile :=
      ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨12⟩, .other witnessLinDecl)], [], [⟨12⟩], [⟨12⟩], [], [], []⟩,
        Mem.Memory.empty, [], [], {}, 0, false⟩
    (⟨3⟩ ∈ q0.initialized ∧ ((AList.lookup mem.mutableLocals q0.frame).getD []).contains ⟨3⟩ = false) ∧
    ∃ q1,
      mem.InstructionStepWith (language := r2Language) q0 q1 false false
        (.bind (ty := witnessLinTy) ⟨⟨⟨3⟩, []⟩, .virtual⟩ (.move ⟨⟨⟨3⟩, []⟩, .virtual⟩)) false ∧
      R (language := r2Language) mem rv r2Base
        (updateRho (updateRho rho0 ⟨3⟩ none) ⟨3⟩ (some ⟨witnessLinTy, .value vY⟩))
        [] [] q1 q0' := by
  let vY : SSAValue EarlyTy witnessLinTy := ⟨2⟩
  let rho0 : Rho EarlyTy witnessLowering.literal :=
    fun p => if p = ⟨3⟩ then some ⟨witnessLinTy, .value vY⟩ else none
  let mem : Memory witnessLowering witnessProfile := {
    r2MixMem with
    layouts := [(witnessFn, [])]
    storage := [(witnessFn, [(⟨0⟩, .virtual), (⟨3⟩, .virtual)])] }
  let q0 : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨3⟩, .other witnessLinDecl)], [], [⟨0⟩, ⟨3⟩], [⟨3⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  let q0' : MemoryRegisters r2Language witnessProfile :=
    ⟨⟨witnessFn, ⟨0⟩, 0, [(⟨12⟩, .other witnessLinDecl)], [], [⟨12⟩], [⟨12⟩], [], [], []⟩,
      Mem.Memory.empty, [], [], {}, 0, false⟩
  have hWF0 : mem.StateWF (language := r2Language) q0 :=
    Memory.StateWF.of_unaddressed (language := r2Language) (by decide) (by decide) (by decide)
      (fun _ h => nomatch h) (fun _ h => nomatch h) (fun _ _ h => nomatch h) rfl rfl rfl .empty
  have hR0 : R (language := r2Language) mem r2MixRV r2Base rho0 [] [] q0 q0' :=
    R.of_checkpoint {
      frameEq := rfl, bytesEq := rfl, zeroValuesEq := rfl, materializedEq := rfl,
      addressIdsEq := rfl, nextAddressIdEq := rfl, ownershipEq := rfl, movedFieldsEq := rfl,
      effectsEq := rfl, exhaustedEq := rfl, callersAddressedEq := rfl,
      matLiveAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 3 => cases hp | 1 | 2 => cases hp | n + 4 => cases hp
      matInitAgree := fun p hp => by
        cases p with | mk n => match n with | 0 | 3 => cases hp | 1 | 2 => cases hp | n + 4 => cases hp
      regLiveValid := fun p hp => by
        have hEq := List.mem_singleton.mp hp; subst hEq; exact Or.inr ⟨by decide, rfl⟩
      virtAgree := fun x xTy hx hTy hxInit hTrk => by
        have hEq := List.mem_singleton.mp hxInit; subst hEq
        have hEqTy : witnessLinTy = xTy := Option.some.inj hTy; subst hEqTy
        exact ⟨.value vY, rfl, rfl, List.mem_cons_self, List.mem_cons_self, rfl⟩
      pendingAgree := fun _ h => nomatch h
      pendingNodup := List.nodup_nil
      pendingDisjointRho := fun _ h => nomatch h
      linearOwned := fun w wTy hwTy hwLin hwInit => by
        have hEq := List.mem_singleton.mp hwInit
        have hw2 : w = 2 := by have := PlaceId.mk.inj hEq; dsimp [r2Base] at this; omega
        subst hw2
        have hEqTy : witnessLinTy = wTy := Option.some.inj hwTy; subst hEqTy
        exact Or.inr ⟨⟨3⟩, rfl, rfl, List.mem_cons_self, rfl⟩
      linearRhoUnique := fun x z _ _ _ _ _ _ _ _ _ _ _ _ hxR hzR _ => by
        by_cases h3 : x = ⟨3⟩ <;> by_cases h3' : z = ⟨3⟩
        · exact h3.trans h3'.symm
        · simp [rho0, h3'] at hzR
        · simp [rho0, h3] at hxR
        · simp [rho0, h3] at hxR }
  obtain ⟨q1, hStep, hR1, _⟩ :=
    bind_virtual_zero_simulates (language := r2Language) (lang := witnessLowering)
      (fn := witnessFn) (blk := ⟨0⟩) (instIdx := 0) (x := ⟨3⟩) (loads := []) (pending := [])
      (mem := mem) (q := q0) (q' := q0')
      (fun _ _ _ _ _ _ => rfl) hWF0
      hR0 trivial (.virtualMove ⟨3⟩ (.value vY) rfl)
      ⟨⟨rfl, rfl, by decide, by decide, rfl⟩, .other witnessLinDecl, rfl⟩
      rfl rfl (by decide) (fun _ _ h hIn => absurd hIn (virtual_move_uninit hWF0 h))
  exact ⟨⟨by decide, rfl⟩, q1, hStep, hR1⟩

end Ready

end Concrete.Memory.SSARenamingSpike

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section StepForms

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- **Jump simulation from the `Memory` step alone (rd14 C2).** `jump_simulates` with its
runtime filling (argument readiness, slot values, `SlotsOK`) derived from the `Memory` transfer:
the register view runs the split edge into a state related to the `Memory` successor. -/
theorem jump_simulates_step {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    (P : ProgramRenaming mem rv) {rho : Rho language.operands.Ty lang.literal}
    {q q' n : MemoryRegisters language profile}
    (hA : ActiveRel mem rv P rho [] [] q q') {srcM : MemoryBlock lang} (hSrc : mem.blockAt q = some srcM)
    {T : BlockId} {mReads : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hEnd : srcM.ending = .jump ⟨T, mReads⟩) (hPC : q.instruction = srcM.body.length)
    (hEx : q.resourceExhausted = false) (hDB : mem.DefinitelyBound) (hCert : CertBound mem q)
    (hVF : mem.VirtualRootsFieldless) (hVF' : rv.metaView.VirtualRootsFieldless)
    (hVP : mem.VirtualParamsWF) (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    (hT : mem.Transfer ⟨T, mReads⟩ q n false) :
    ∃ n'', rv.Steps q' n'' ∧ ActiveRel mem rv P ((P.witnessOf q.frame).entryRho T) [] [] n n'' := by
  obtain ⟨S, C, tys, mArgs, loads, sArgs, rho1, slots0, ps, ks0, blkS, blkC, blkT, blkM, hReads, hEdge,
    hGo⟩ := jump_simulates P hA hSrc hEnd hPC hEx hDB hCert hVF hVF' hWF hWF' hT
  subst hReads
  obtain ⟨vals, qMid, hRead, hReady, hShape, hVals, hOK⟩ := hEdge.fill_of_transfer rfl hVF hVP hWF hT
  exact hGo _ vals qMid hShape hReady hRead hVals hOK

/-- **Branch simulation from the `Memory` step alone (rd14 C2).** `branch_simulates` with the
test's readiness and the taken arm's runtime filling derived from the `Memory` step. -/
theorem branch_simulates_step {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    (P : ProgramRenaming mem rv) {rho : Rho language.operands.Ty lang.literal}
    {q q' afterRead n : MemoryRegisters language profile}
    (hA : ActiveRel mem rv P rho [] [] q q') {srcM : MemoryBlock lang} (hSrc : mem.blockAt q = some srcM)
    {test : MemoryRead language.operands.Ty lang.literal lang.bool}
    {yes no : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hEnd : srcM.ending = .branch test yes no) (hPC : q.instruction = srcM.body.length)
    (hEx : q.resourceExhausted = false) (hDB : mem.DefinitelyBound) (hCert : CertBound mem q)
    (hVF : mem.VirtualRootsFieldless) (hVF' : rv.metaView.VirtualRootsFieldless)
    (hVP : mem.VirtualParamsWF) (hWF : mem.StateWF q) (hWF' : rv.metaView.StateWF q')
    {v : language.operands.Val} {flag : Bool}
    (hTest : mem.readValue q test = some (v, afterRead))
    (hFlag : language.operands.test v = some flag)
    (hT : mem.Transfer (if flag then yes else no) afterRead n false) :
    ∃ n'', rv.Steps q' n'' ∧
      ActiveRel mem rv P ((P.witnessOf q.frame).entryRho (if flag then yes else no).target) [] [] n n'' := by
  have hTestReady : VirtualReadReady mem q test := by
    obtain ⟨-, hPt⟩ := hA
    obtain ⟨bodyB, blkB, -, -, -, hTerm⟩ := hPt.at_end hSrc hPC
    rw [hEnd] at hTerm
    obtain ⟨Ty, rYes⟩ := yes
    obtain ⟨Tn, rNo⟩ := no
    obtain ⟨sTest, rhoT, Sy, Sn, hTestRen, -⟩ := hTerm
    exact VirtualReadReady.of_readValue hTestRen.whole hTestRen.isVirtual_of_nil hTest
  obtain ⟨S, C, tys, mArgs, loads, sArgs, rhoT, rho1, slots0, ps, ks0, blkS, blkC, blkT, blkM, hReads, hEdge,
    hGo⟩ := branch_simulates P hA hSrc hEnd hPC hEx hDB hCert hVF hVF' hWF hWF' hTestReady hTest hFlag hT
  have hFr : afterRead.frame = q.frame := (readValue_frame_effects_inst hTest).1
  have hT' : mem.Transfer ⟨(if flag then yes else no).target, mArgs.memoryReads⟩ afterRead n false := by
    rw [hReads]; exact hT
  obtain ⟨vals, qMid, hRead, hReady, hShape, hVals, hOK⟩ :=
    hEdge.fill_of_transfer hFr hVF hVP (hWF.readValue hVF hTest) hT'
  exact hGo _ vals qMid hShape hReady hRead hVals hOK

end StepForms

end Concrete.Memory.SSARenamingSpike
