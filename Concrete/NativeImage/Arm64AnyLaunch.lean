import Concrete.NativeImage.Arm64Launch

/-!
# Every admitted launch, provisioned or not (R-0754, milestone 3, part A, plan step 4)

`Arm64Launch` relates the reference state to every launch whose stack mapping holds the window
below its stack pointer (`Arm64Launch.entry_shifted`, the launch premise `hroom`). A launch that
provisions less is not related: below its stack mapping lies the vDSO (readable, any bytes), a
segment (readable, possibly writable) or nothing, so the window's bytes have no counterpart there.
This file relates the reference run to **every** admissible launch, at the price of a stricter
reference.

**The lazy reference.** `lazyState p h get lo top` is `Arm64Launch.refState` with every window byte
read-write and `lazyFree` (`lazyRw`): the vendored memory refuses a load of a `lazyFree` byte
(`Memory.canRead`) and a store clears the flag (`Memory.write8`). A reference run from it that does
not fault therefore loads only window bytes it stored before. A launch's byte at the shifted address
of a window byte the reference has not stored is unconstrained.

**The relation.** `Loose img lo top d s t` says that `t` is `s` with the stack pointer moved down by
`d` and another memory (`eq`), where the memories agree (`LooseMem`):
- an image byte a store cannot change in `s` (`modifiable`, `Memory.canWrite`'s test, false) is the
  same cell in `t`; every image byte is executable in `t` exactly when it is in `s`;
- every window byte of `s` is read-write (`lazyFree` or not), and a window byte of `s` that is not
  `lazyFree` (stored by the run) is the cell `t` has at the address shifted by `d`;
- outside the image, no byte of either memory is executable;
- every mapped byte of `t` is readable and anonymous (the entry memory's cells, kept by stores).
`Fits img lo top d`: the window holds no image address, `d < 2^64` and `d` is a multiple of 16.
Unlike `Arm64Launch.Layout`, the shifted window may meet the image.

**The step check.** `looseOk img lo top s` is `Arm64Launch.stepOk` with, for each load or store,
`freshOk`: a load through the stack pointer reads bytes that are not `lazyFree` in `s`; a load
through another register reads image bytes no store can change in `s`; no store goes through a
register other than the stack pointer.

**One step.** `step_loose`: from related states where `looseOk` holds of the reference state, every
step of the launch's state either has a step of the reference state with related successors, or
is a store that faults: the launch's byte at the shifted address is not writable, and the successor
is stopped at the same program counter. A store the launch's memory accepts writes a read-write,
non-`lazyFree` byte, the same cell the reference's store writes; an image byte it changes is one
the reference could change too, so the reference reads none such (`freshOk`).

**Every launch.** `entry_loose`: for every launch admissible for the headers (`LinuxEntry.Admissible`)
and every choice of the vDSO's bytes, with a window above every segment's pages and `top` a multiple
of 16 below `2^64` at or above the stack mapping's end, the launch's vendored entry state is `Loose`
from the lazy reference state by `top - stackPointer`, with `Fits`. No premise on the launch's stack
provisioning.
-/

namespace Concrete.NativeImage.Arm64AnyLaunch

open Arm64
open Concrete.NativeImage.Arm64Svc Concrete.NativeImage.Arm64Run
open Concrete.NativeImage.Arm64Launch

/-! ## The lazy reference -/

/-- The permission of a window byte of the lazy reference: read-write and `lazyFree`. -/
def lazyRw : Perm := { Perm.rw with lazyFree := true }

/-- A byte a store may change: writable and not executable (`Memory.canWrite`'s test). -/
def modifiable (p : Option Perm) : Bool := p.w && !p.x

theorem canWrite_eq (m : Memory) (a : BitVec 64) (n : Nat) : m.canWrite a n = m.allPerm modifiable a n :=
  rfl

/-! ## The relation -/

/-- **Two memories that agree on what a run from the lazy reference reads** (see the module
documentation). -/
structure LooseMem (img : BitVec 64 → Bool) (lo top d : Nat) (ms mt : Memory) : Prop where
  image : ∀ a, img a = true → modifiable (ms.perm a) = false → mt.cells a = ms.cells a
  imageX : ∀ a, img a = true → (mt.perm a).x = (ms.perm a).x
  window : ∀ a, inWin lo top a = true →
    ∃ p v, ms.cells a = some (some p, v) ∧ { p with lazyFree := false } = Perm.rw
  stack : ∀ a, inWin lo top a = true → ms.isLazyFree a = false →
    mt.cells (a - BitVec.ofNat 64 d) = ms.cells a
  nxS : ∀ a, img a = false → (ms.perm a).x = false
  nxT : ∀ a, img a = false → (mt.perm a).x = false
  normT : ∀ a p v, mt.cells a = some (some p, v) → p.r = true ∧ p.anon = true

/-- **`t` is `s` with the stack pointer moved down by `d` and a memory that agrees** (`LooseMem`). -/
structure Loose (img : BitVec 64 → Bool) (lo top d : Nat) (s t : State) : Prop where
  eq : t = withSM (s.sp - BitVec.ofNat 64 d) t.mem s
  mem : LooseMem img lo top d s.mem t.mem

/-- **The static facts the relation's steps use**: the window holds no image address, and the shift
is a multiple of 16 below `2^64`. -/
structure Fits (img : BitVec 64 → Bool) (lo top d : Nat) : Prop where
  winApart : ∀ a : BitVec 64, lo ≤ a.toNat → a.toNat < top → img a = false
  d_lt : d < 2 ^ 64
  align : d % 16 = 0

variable {img : BitVec 64 → Bool} {lo top d : Nat} {s t : State}

theorem Fits.winApart' (F : Fits img lo top d) {a : BitVec 64} (ha : inWin lo top a = true) :
    img a = false := by
  simp only [inWin, decide_eq_true_eq] at ha
  exact F.winApart a ha.1 ha.2

theorem Loose.status (h : Loose img lo top d s t) : t.status = s.status := by rw [h.eq]; rfl
theorem Loose.pc (h : Loose img lo top d s t) : t.pc = s.pc := by rw [h.eq]; rfl
theorem Loose.sp (h : Loose img lo top d s t) : t.sp = s.sp - BitVec.ofNat 64 d := by rw [h.eq]; rfl
theorem Loose.readReg64 (h : Loose img lo top d s t) (r : GReg) :
    t.readReg64 r.toReg = s.readReg64 r.toReg := by rw [h.eq]; simp
theorem Loose.gpr (h : Loose img lo top d s t) (i : BitVec 5) :
    t.readReg64 (.gpr i) = s.readReg64 (.gpr i) := h.readReg64 (.gpr i)
theorem Loose.call (h : Loose img lo top d s t) : call t = call s := by rw [h.eq]; rfl

theorem LooseMem.perm_x {ms mt : Memory} (h : LooseMem img lo top d ms mt) (a : BitVec 64) :
    (mt.perm a).x = (ms.perm a).x := by
  cases hi : img a
  · rw [h.nxS a hi, h.nxT a hi]
  · exact h.imageX a hi

/-- **The code reads the same**: an executable byte is an image byte no store can change. -/
theorem LooseMem.codeWord {ms mt : Memory} (h : LooseMem img lo top d ms mt) (a : BitVec 64) :
    Arm64Sym.codeWord mt a = Arm64Sym.codeWord ms a := by
  have hx : ∀ b n, mt.allPerm (·.x) b n = ms.allPerm (·.x) b n := by
    intro b n
    induction n generalizing b with
    | zero => rfl
    | succ n ih => simp only [Memory.allPerm, ih, h.perm_x]
  unfold Arm64Sym.codeWord
  have hce : mt.canExec a 4 = ms.canExec a 4 := hx a 4
  rw [hce]
  split
  · next hc =>
    have hall := (Arm64Sym.allPerm_iff ms _ a 4).mp hc.2
    have e : ∀ c < 4, mt.read8 (a + BitVec.ofNat 64 c) = ms.read8 (a + BitVec.ofNat 64 c) := by
      intro c hc'
      have := hall c hc'
      cases hi : img (a + BitVec.ofNat 64 c)
      · rw [h.nxS _ hi] at this; cases this
      · unfold Memory.read8
        rw [h.image _ hi (by simp only [modifiable, this, Bool.not_true, Bool.and_false])]
    simp only [Memory.read32]
    rw [show (0#64 : BitVec 64) = BitVec.ofNat 64 0 from rfl, show (1#64 : BitVec 64) = BitVec.ofNat 64 1 from rfl,
      show (2#64 : BitVec 64) = BitVec.ofNat 64 2 from rfl, show (3#64 : BitVec 64) = BitVec.ofNat 64 3 from rfl,
      e 0 (by decide), e 1 (by decide), e 2 (by decide), e 3 (by decide)]
  · rfl

theorem Loose.fetch (h : Loose img lo top d s t) : Arm64Svc.fetch t = Arm64Svc.fetch s := by
  rw [Arm64Sym.fetch_eq_codeWord, Arm64Sym.fetch_eq_codeWord, h.pc, h.mem.codeWord]

theorem Loose.setStatus (hS : Loose img lo top d s t) (e : ExecStatus) :
    Loose img lo top d (s.setStatus e) (t.setStatus e) :=
  ⟨by rw [hS.eq]; rfl, hS.mem⟩

theorem Loose.advancePC (hS : Loose img lo top d s t) : Loose img lo top d s.advancePC t.advancePC :=
  ⟨by rw [hS.eq]; rfl, hS.mem⟩

theorem Loose.writeReg (hS : Loose img lo top d s t) (w : Width) (r : GReg) (v : BitVec 64) :
    Loose img lo top d (s.writeReg w r.toReg v) (t.writeReg w r.toReg v) := by
  refine ⟨?_, ?_⟩
  · rw [hS.eq]; cases r <;> rfl
  · cases r <;> exact hS.mem

theorem Loose.noSyscalls (hS : Loose img lo top d s t) :
    Loose img lo top d (noSyscalls s) (noSyscalls t) := hS.setStatus _

/-! ## Loads -/

theorem noLazy_at {m : Memory} : ∀ {a : BitVec 64} {n : Nat}, m.allNoLazyFree a n = true →
    ∀ j < n, m.isLazyFree (a + BitVec.ofNat 64 j) = false
  | _, 0, _, _, hj => absurd hj (Nat.not_lt_zero _)
  | a, n + 1, h, j, hj => by
    simp only [Memory.allNoLazyFree, Bool.and_eq_true, Bool.not_eq_true'] at h
    cases j with
    | zero => simpa using h.1
    | succ j =>
      have := noLazy_at h.2 j (by omega)
      rwa [BitVec.add_assoc, ← BitVec.ofNat_add, Nat.add_comm 1 j] at this

/-- A load through the stack pointer of window bytes the reference stored reads the launch's bytes
at the shifted addresses, which are the same cells. -/
theorem LooseMem.agree_sp {ms mt : Memory} (h : LooseMem img lo top d ms mt) {a : BitVec 64} {n : Nat}
    (hw : ∀ j < n, inWin lo top (a + BitVec.ofNat 64 j) = true) (hl : ms.allNoLazyFree a n = true) :
    Agree ms mt a (a - BitVec.ofNat 64 d) n := by
  intro j hj
  rw [BitVec.sub_add_comm]
  exact h.stack _ (hw j hj) (noLazy_at hl j hj)

/-- A load through another register of image bytes no store can change reads the same cells. -/
theorem LooseMem.agree_img {ms mt : Memory} (h : LooseMem img lo top d ms mt) {a : BitVec 64} {n : Nat}
    (hi : ∀ j < n, img (a + BitVec.ofNat 64 j) = true)
    (hf : ms.allPerm (fun p => !modifiable p) a n = true) :
    Agree ms mt a (a - BitVec.ofNat 64 0) n := by
  intro j hj
  rw [show BitVec.ofNat 64 0 = 0#64 from rfl, BitVec.sub_zero]
  have := (Arm64Sym.allPerm_iff ms _ a n).mp hf j hj
  exact h.image _ (hi j hj) (by simpa using this)

/-! ## Stores -/

theorem perm_rw_of {p : Perm} (hr : p.r = true) (hw : p.w = true) (hx : p.x = false) (ha : p.anon = true) :
    { p with lazyFree := false } = Perm.rw := by
  cases p; simp_all [Perm.rw]

/-- **A byte store through the stack pointer that the launch's memory accepts keeps the
agreement.** -/
theorem LooseMem.write8 (F : Fits img lo top d) {ms mt : Memory} (h : LooseMem img lo top d ms mt)
    {x : BitVec 64} (hx : inWin lo top x = true)
    (ht : modifiable (mt.perm (x - BitVec.ofNat 64 d)) = true) (v : BitVec 8) :
    LooseMem img lo top d (ms.write8 x v) (mt.write8 (x - BitVec.ofNat 64 d) v) := by
  obtain ⟨ps, vs, hcs, hps⟩ := h.window x hx
  -- the launch's byte at the shifted address: mapped, read-write, so its store writes `Perm.rw`
  have ⟨pt, vt, hct⟩ : ∃ pt vt, mt.cells (x - BitVec.ofNat 64 d) = some (some pt, vt) := by
    unfold modifiable Memory.perm at ht
    split at ht
    · next pt vt hc => exact ⟨pt, vt, hc⟩
    · simp at ht
  have hpt : { pt with lazyFree := false } = Perm.rw := by
    obtain ⟨hr, ha⟩ := h.normT _ _ _ hct
    simp only [modifiable, Memory.perm, hct, Option.w, Option.x, Perm.rwx, Bool.and_eq_true,
      Bool.not_eq_true'] at ht
    exact perm_rw_of hr ht.1 ht.2 ha
  have hrawS : ms.rawPerm x = some ps := by unfold Memory.rawPerm; rw [hcs]
  have hrawT : mt.rawPerm (x - BitVec.ofNat 64 d) = some pt := by unfold Memory.rawPerm; rw [hct]
  refine ⟨fun a ha hm => ?_, fun a ha => ?_, fun a ha => ?_, fun a ha hl => ?_, fun a ha => ?_,
    fun a ha => ?_, fun a p w hc => ?_⟩
  · rw [Arm64Sym.perm_write8] at hm
    have n1 : a ≠ x := fun e => by rw [e, F.winApart' hx] at ha; cases ha
    have n2 : a ≠ x - BitVec.ofNat 64 d := fun e => by
      have := h.image a ha hm
      rw [e] at this
      have hp : mt.perm (x - BitVec.ofNat 64 d) = ms.perm (x - BitVec.ofNat 64 d) := by
        unfold Memory.perm; rw [this]
      rw [hp, ← e, hm] at ht; cases ht
    show (if a = _ then _ else _) = (if a = _ then _ else _)
    simp only [n1, n2, ↓reduceIte]; exact h.image a ha hm
  · rw [Arm64Sym.perm_write8, Arm64Sym.perm_write8]; exact h.imageX a ha
  · show ∃ p v, (if a = x then _ else _) = _ ∧ _
    by_cases e : a = x
    · subst e
      simp only [↓reduceIte, hrawS]
      exact ⟨_, _, rfl, by simpa using hps⟩
    · simp only [e, ↓reduceIte]; exact h.window a ha
  · show (if _ = _ then _ else _) = (if a = x then _ else _)
    by_cases e : a = x
    · subst e
      simp only [↓reduceIte, hrawS, hrawT]
      rw [hpt, hps]
    · have n1 : a - BitVec.ofNat 64 d ≠ x - BitVec.ofNat 64 d := fun e' => e (by bv_omega)
      simp only [Arm64Sym.isLazyFree_write8, e, ↓reduceIte] at hl
      simp only [n1, e, ↓reduceIte]; exact h.stack a ha hl
  · rw [Arm64Sym.perm_write8]; exact h.nxS a ha
  · rw [Arm64Sym.perm_write8]; exact h.nxT a ha
  · change (if a = _ then _ else _) = _ at hc
    split at hc
    · simp only [hrawT, Option.some.injEq, Prod.mk.injEq] at hc
      obtain ⟨rfl, -⟩ := hc
      rw [hpt]; exact ⟨rfl, rfl⟩
    · exact h.normT a p w hc

theorem LooseMem.write8_at (F : Fits img lo top d) {ms mt : Memory} (h : LooseMem img lo top d ms mt)
    {a : BitVec 64} {c n : Nat} (hc : c < n) (hx : inWin lo top (a + BitVec.ofNat 64 c) = true)
    (ht : mt.canWrite (a - BitVec.ofNat 64 d) n = true) (v : BitVec 8) :
    LooseMem img lo top d (ms.write8 (a + BitVec.ofNat 64 c) v)
      (mt.write8 (a - BitVec.ofNat 64 d + BitVec.ofNat 64 c) v) := by
  have hm := (Arm64Sym.allPerm_iff mt _ _ n).mp ht c hc
  rw [BitVec.sub_add_comm] at hm ⊢
  exact h.write8 F hx hm v

/-- **A store through the stack pointer that the launch's memory accepts keeps the agreement.** -/
theorem LooseMem.writeSized (F : Fits img lo top d) {ms mt : Memory} (h : LooseMem img lo top d ms mt)
    {a : BitVec 64} {sz : MemWidth} (hw : ∀ j < sz.bytes, inWin lo top (a + BitVec.ofNat 64 j) = true)
    (ht : mt.canWrite (a - BitVec.ofNat 64 d) sz.bytes = true) (v : BitVec 64) :
    LooseMem img lo top d (ms.writeSized sz a v) (mt.writeSized sz (a - BitVec.ofNat 64 d) v) := by
  have w : ∀ {ms mt : Memory}, LooseMem img lo top d ms mt ∧ mt.canWrite (a - BitVec.ofNat 64 d) sz.bytes = true →
      ∀ c, c < sz.bytes → ∀ v : BitVec 8,
        LooseMem img lo top d (ms.write8 (a + BitVec.ofNat 64 c) v)
            (mt.write8 (a - BitVec.ofNat 64 d + BitVec.ofNat 64 c) v) ∧
          (mt.write8 (a - BitVec.ofNat 64 d + BitVec.ofNat 64 c) v).canWrite (a - BitVec.ofNat 64 d)
            sz.bytes = true :=
    fun hp c hc v => ⟨hp.1.write8_at F hc (hw c hc) hp.2 v, by rw [Arm64Sym.canWrite_write8]; exact hp.2⟩
  have h0 : LooseMem img lo top d ms mt ∧ mt.canWrite (a - BitVec.ofNat 64 d) sz.bytes = true := ⟨h, ht⟩
  cases sz <;> simp only [MemWidth.bytes] at w
  · have := (w h0 0 (by decide) (v.truncate 8)).1
    simp only [BitVec.add_zero] at this
    exact this
  · simp only [Memory.writeSized, Memory.write16]
    exact (w (w h0 0 (by decide) _) 1 (by decide) _).1
  · simp only [Memory.writeSized, Memory.write32]
    exact (w (w (w (w h0 0 (by decide) _) 1 (by decide) _) 2 (by decide) _) 3 (by decide) _).1
  · simp only [Memory.writeSized, Memory.write64]
    exact (w (w (w (w (w (w (w (w h0 0 (by decide) _) 1 (by decide) _) 2 (by decide) _) 3 (by decide) _)
      4 (by decide) _) 5 (by decide) _) 6 (by decide) _) 7 (by decide) _).1

/-! ## The step check -/

/-- **What a load or store of the reference state must read or write** for the relation (see the
module documentation). -/
def freshOk : Form → State → Bool
  | .ldr _ sz _ _ .sp off, s => s.mem.allNoLazyFree (s.readReg64 Base.sp.toReg + off) sz.bytes
  | .ldr _ sz _ _ (.reg r) off, s =>
    s.mem.allPerm (fun p => !modifiable p) (s.readReg64 (Base.reg r).toReg + off) sz.bytes
  | .str _ _ (.reg _) _, _ => false
  | _, _ => true

/-- **The check of one lazy reference state's instruction**: `Arm64Launch.stepOk`, with `freshOk`
for the instruction's form. -/
def looseOk (img : BitVec 64 → Bool) (lo top : Nat) (s : State) : Bool :=
  match fetch s with
  | none => true
  | some w =>
    if udfWord w then true
    else
      match Arm64.decode w with
      | none => true
      | some i =>
        match classify i with
        | some f => formOk img lo top f s && freshOk f s
        | none => false

theorem looseOk_svc (hok : looseOk img lo top s = true) {w : BitVec 32}
    (hf : fetch s = some w) (hu : udfWord w = false) (hd : Arm64.decode w = some svc0) :
    ∀ fd buf count, call s ≠ some (.write fd buf count) := by
  intro fd buf count hc
  have hcl : classify svc0 = some .svc := rfl
  simp only [looseOk, hf, hu, Bool.false_eq_true, ↓reduceIte, hd, hcl, formOk, hc,
    Bool.false_and] at hok

theorem looseOk_inst (hok : looseOk img lo top s = true) {w : BitVec 32} {i : Instr}
    (hf : fetch s = some w) (hu : udfWord w = false) (hd : Arm64.decode w = some i) :
    ∃ f, classify i = some f ∧ formOk img lo top f s = true ∧ freshOk f s = true := by
  simp only [looseOk, hf, hu, Bool.false_eq_true, ↓reduceIte, hd] at hok
  split at hok
  · next f hc =>
    rw [Bool.and_eq_true] at hok
    exact ⟨f, hc, hok.1, hok.2⟩
  · cases hok

/-! ## One step -/

theorem Loose.base (F : Fits img lo top d) (hS : Loose img lo top d s t) (base : Base) (off : BitVec 64) :
    t.readReg64 base.toReg + off = s.readReg64 base.toReg + off - BitVec.ofNat 64 (base.shift d) ∧
      checkRegSPAligned t base.toReg = checkRegSPAligned s base.toReg := by
  cases base with
  | sp =>
    refine ⟨?_, ?_⟩
    · show t.sp + off = s.sp + off - _
      rw [hS.sp]; show _ = _ - BitVec.ofNat 64 d; bv_omega
    · show t.spAligned = s.spAligned
      simp only [Arm64Sym.spAligned_eq, hS.sp]
      exact aligned_sub _ F.align F.d_lt
  | reg r =>
    refine ⟨?_, ?_⟩
    · show t.readReg64 r.toReg + off = s.readReg64 r.toReg + off - BitVec.ofNat 64 0
      rw [hS.readReg64 r, show BitVec.ofNat 64 0 = 0#64 from rfl, BitVec.sub_zero]
    · cases r <;> rfl

theorem ldr_loose (F : Fits img lo top d) (hS : Loose img lo top d s t) {h : State → State}
    {w : RegWidth} {sz : MemWidth} {sg : Bool} {rt : GReg} {base : Base} {off : BitVec 64}
    (hok : accessOk img lo top base off sz.bytes s = true)
    (hfr : freshOk (.ldr w sz sg rt base off) s = true) :
    Loose img lo top d (execInstWithSvc h (Form.ldr w sz sg rt base off).toInstr s)
      (execInstWithSvc h (Form.ldr w sz sg rt base off).toInstr t) := by
  obtain ⟨hE, hal⟩ := hS.base F base off
  have hag : Agree s.mem t.mem (s.readReg64 base.toReg + off)
      (s.readReg64 base.toReg + off - BitVec.ofNat 64 (base.shift d)) sz.bytes := by
    cases base with
    | sp =>
      exact hS.mem.agree_sp (fun j hj => List.all_eq_true.mp hok j (List.mem_range.mpr hj)) hfr
    | reg r =>
      exact hS.mem.agree_img (fun j hj => by
        have := List.all_eq_true.mp hok j (List.mem_range.mpr hj); exact this) hfr
  simp only [Form.toInstr, execInstWithSvc, execLdr, checkAddrSPAligned, AddrMode.baseReg, evalAddrMode]
  simp only [hal, hE, hag.canRead, hag.readSized]
  rcases Bool.eq_false_or_eq_true (checkRegSPAligned s base.toReg) with ha | ha <;>
    rcases Bool.eq_false_or_eq_true (s.mem.canRead (s.readReg64 base.toReg + off) sz.bytes) with hr | hr <;>
    simp only [ha, hr, Bool.not_true, Bool.not_false, Bool.false_eq_true, ↓reduceIte] <;>
    first | exact hS.setStatus _ | exact (hS.writeReg _ _ _).advancePC

/-- **A store through the stack pointer**: the launch's memory accepts it and the successors are
related, or refuses it and the launch's successor is stopped at the same program counter. -/
theorem str_loose (F : Fits img lo top d) (hS : Loose img lo top d s t) {h : State → State}
    {sz : MemWidth} {rt : GReg} {off : BitVec 64}
    (hok : accessOk img lo top .sp off sz.bytes s = true) :
    Loose img lo top d (execInstWithSvc h (Form.str sz rt .sp off).toInstr s)
        (execInstWithSvc h (Form.str sz rt .sp off).toInstr t) ∨
      ((execInstWithSvc h (Form.str sz rt .sp off).toInstr t).status ≠ .Running ∧
        (execInstWithSvc h (Form.str sz rt .sp off).toInstr t).pc = t.pc) := by
  obtain ⟨hE, hal⟩ := hS.base F .sp off
  have hw : ∀ j < sz.bytes, inWin lo top (s.readReg64 Base.sp.toReg + off + BitVec.ofNat 64 j) = true :=
    fun j hj => List.all_eq_true.mp hok j (List.mem_range.mpr hj)
  -- the reference's window is read-write, so its store succeeds
  have hsw : s.mem.canWrite (s.readReg64 Base.sp.toReg + off) sz.bytes = true := by
    rw [canWrite_eq, Arm64Sym.allPerm_iff]
    intro c hc
    obtain ⟨p, v, hcell, hp⟩ := hS.mem.window _ (hw c hc)
    have e : p.w = true ∧ p.x = false := by
      have h1 := congrArg Perm.w hp; have h2 := congrArg Perm.x hp
      exact ⟨h1, h2⟩
    simp only [modifiable, Memory.perm, hcell, Option.w, Option.x, Perm.rwx, e, Bool.not_false,
      Bool.and_self]
  simp only [Form.toInstr, execInstWithSvc, execStr, checkAddrSPAligned, AddrMode.baseReg, evalAddrMode]
  simp only [hal, hE, hS.readReg64 rt]
  simp only [Base.shift] at hE ⊢
  rcases Bool.eq_false_or_eq_true (checkRegSPAligned s Base.sp.toReg) with ha | ha
  · rcases Bool.eq_false_or_eq_true
        (t.mem.canWrite (s.readReg64 Base.sp.toReg + off - BitVec.ofNat 64 d) sz.bytes) with ht | ht
    · refine .inl ⟨?_, ?_⟩
      · simp only [ha, ht, hsw, Bool.not_true, Bool.false_eq_true, ↓reduceIte]
        rw [hS.eq]; rfl
      · simp only [ha, ht, hsw, Bool.not_true, Bool.false_eq_true, ↓reduceIte]
        exact hS.mem.writeSized F hw ht _
    · refine .inr ?_
      simp only [ha, ht, Bool.not_true, Bool.not_false, Bool.false_eq_true, ↓reduceIte]
      exact ⟨by simp [State.setStatus], rfl⟩
  · refine .inl ?_
    simp only [ha, Bool.not_false, ↓reduceIte]
    exact hS.setStatus _

/-- The instruction of a covered form other than a store keeps the relation. -/
theorem exec_loose (F : Fits img lo top d) (hS : Loose img lo top d s t) {h : State → State}
    {f : Form} (hok : formOk img lo top f s = true) (hfr : freshOk f s = true) (hf : f ≠ .svc)
    (hstr : ∀ sz rt base off, f ≠ .str sz rt base off) :
    Loose img lo top d (execInstWithSvc h f.toInstr s) (execInstWithSvc h f.toInstr t) := by
  cases hp : f.pure
  · cases f <;> simp only [Form.pure, reduceCtorEq] at hp
    · rw [hS.eq, spAdd_comm]
      exact ⟨rfl, by rw [exec_spAdd]; exact hS.mem⟩
    · rw [hS.eq, spSub_comm]
      exact ⟨rfl, by rw [exec_spSub]; exact hS.mem⟩
    · exact ldr_loose F hS hok hfr
    · exact absurd rfl (hstr _ _ _ _)
    · exact absurd rfl hf
  · have e0 := pure_comm (h := h) hp s.sp s.mem s
    rw [withSM_self] at e0
    rw [hS.eq, pure_comm hp]
    refine ⟨?_, ?_⟩
    · rw [e0]; rfl
    · rw [e0]; exact hS.mem

/-- **Every step of a launch's related state**: the reference state has a step with a related
successor, or the launch's successor is stopped at the same program counter (a store its memory
refuses). -/
theorem step_loose {page : Nat} (F : Fits img lo top d) (hS : Loose img lo top d s t)
    (hok : looseOk img lo top s = true) {t' : State} (ht : Step page t t') :
    (∃ s', Step page s s' ∧ Loose img lo top d s' t') ∨ (t'.status ≠ .Running ∧ t'.pc = t.pc) := by
  have run_eq : t.status = s.status := hS.status
  cases ht with
  | svc run hf hu hd hsvc =>
    rw [hS.fetch] at hf
    have hnw := looseOk_svc hok hf hu hd
    cases hsvc with
    | write hc => rw [hS.call] at hc; exact absurd hc (hnw _ _ _)
    | sigpipe hc => rw [hS.call] at hc; exact absurd hc (hnw _ _ _)
    | exitGroup hc =>
      rw [hS.call] at hc
      refine .inl ⟨_, .svc (run_eq ▸ run) hf hu hd (.exitGroup hc), ?_⟩
      rw [show t.readReg64 Reg.x0 = s.readReg64 Reg.x0 from hS.readReg64 (.gpr 0#5)]
      exact hS.setStatus _
    | refuse hc =>
      rw [hS.call] at hc
      exact .inl ⟨_, .svc (run_eq ▸ run) hf hu hd (.refuse hc), hS.noSyscalls⟩
  | inst run hf hu hd hdom =>
    rw [hS.fetch] at hf
    obtain ⟨f, hc, hfo, hfr⟩ := looseOk_inst hok hf hu hd
    have he := classify_sound hc
    subst he
    have hne : f ≠ .svc := by rintro rfl; cases hdom
    by_cases hs : ∃ sz rt base off, f = .str sz rt base off
    · obtain ⟨sz, rt, base, off, rfl⟩ := hs
      cases base with
      | reg r => simp [freshOk] at hfr
      | sp =>
        rcases str_loose F hS hfo with h' | h'
        · exact .inl ⟨_, .inst (run_eq ▸ run) hf hu hd hdom, h'⟩
        · exact .inr h'
    · exact .inl ⟨_, .inst (run_eq ▸ run) hf hu hd hdom,
        exec_loose F hS hfo hfr hne fun sz rt base off e => hs ⟨sz, rt, base, off, e⟩⟩
  | undefined run hf hu =>
    rw [hS.fetch] at hf
    exact .inl ⟨_, .undefined (run_eq ▸ run) hf hu, hS.setStatus _⟩

/-! ## The entry state of every admissible launch -/

section Reference

open Concrete.NativeImage.Elf64 (Profile Headers)
open Concrete.NativeImage.LinuxEntry (EntryState Launch Admissible stackPointer entryState)

/-- **The lazy reference state**: `Arm64Launch.refState` with every window byte read-write and
`lazyFree`. -/
def lazyState (p : Profile) (h : Headers) (get : Nat → Option UInt8) (lo top : Nat) : State :=
  { refState p h get lo top with
    mem := ⟨fun a => if inWin lo top a then some (some lazyRw, 0#8) else (refState p h get lo top).mem.cells a⟩ }

/-- Every mapped byte of an entry memory is readable and anonymous. -/
theorem entry_norm (st : EntryState) (v : BitVec 64 → BitVec 8) :
    ∀ a p b, (entryMemory st v).cells a = some (some p, b) → p.r = true ∧ p.anon = true := by
  intro a p b hc
  rw [entryMemory_cells] at hc
  split at hc
  · cases hc
  · simp only [Option.some.injEq, Prod.mk.injEq] at hc
    obtain ⟨rfl, -⟩ := hc; exact ⟨rfl, rfl⟩
  · simp only [Option.some.injEq, Prod.mk.injEq] at hc
    obtain ⟨rfl, -⟩ := hc; exact ⟨rfl, rfl⟩

/-- **Every admissible launch is related to the lazy reference state**, for every choice of the
vDSO's bytes, with the shift `top - stackPointer`, when the window lies above every segment's pages
and `top` is a multiple of 16 below `2^64` at or above the stack mapping's end. The launch's stack
provisioning is arbitrary. -/
theorem entry_loose {p : Profile} {h : Headers} {get : Nat → Option UInt8} {l : Launch} {lo top : Nat}
    (vdso : BitVec 64 → BitVec 8) (adm : Admissible .aarch64 p h l) (wf : p.WellFormed)
    (htop : top < 2 ^ 64) (htopT : l.stackTop ≤ top) (h16 : top % 16 = 0)
    (hseg : h.segments.all (fun s => decide (s.pageEnd p.pageSize ≤ lo)) = true) :
    Loose (imgAt p h) lo top (top - stackPointer .aarch64 p h l) (lazyState p h get lo top)
        (ofEntry (entryState .aarch64 p h get l) vdso) ∧
      Fits (imgAt p h) lo top (top - stackPointer .aarch64 p h l) := by
  have lay := LinuxEntry.layout adm wf
  have hsp16 := lay.sp_aligned
  have := lay.low_le_sp; have := lay.frame_le; have := lay.random_platform
  have := lay.platform_top; have := lay.top_le_args; have := lay.args_top
  have F : Fits (imgAt p h) lo top (top - stackPointer .aarch64 p h l) :=
    ⟨winApart_of hseg, by omega, by omega⟩
  -- outside the window, the lazy reference's memory is the reference's
  have outside : ∀ a, inWin lo top a = false →
      (lazyState p h get lo top).mem.cells a = (refState p h get lo top).mem.cells a := by
    intro a ha; simp only [lazyState, ha, Bool.false_eq_true, ↓reduceIte]
  have inside : ∀ a, inWin lo top a = true →
      (lazyState p h get lo top).mem.cells a = some (some lazyRw, 0#8) := by
    intro a ha; simp only [lazyState, ha, ↓reduceIte]
  have imgOut : ∀ a, imgAt p h a = true → inWin lo top a = false := by
    intro a ha
    cases hw : inWin lo top a
    · rfl
    · rw [F.winApart' hw] at ha; cases ha
  refine ⟨⟨?_, ⟨fun a ha _ => ?_, fun a ha => ?_, fun a ha => ?_, fun a ha hl => ?_, fun a ha => ?_,
    fun a ha => entry_nx vdso ha, entry_norm _ vdso⟩⟩, F⟩
  · show _ = withSM (BitVec.ofNat 64 top - _) _ _
    rw [entry_sp adm wf htop htopT]; rfl
  · rw [outside a (imgOut a ha)]; exact entry_image vdso adm hseg ha
  · unfold Memory.perm; rw [outside a (imgOut a ha), entry_image vdso adm hseg ha]
  · exact ⟨lazyRw, 0#8, inside a ha, rfl⟩
  · have : (lazyState p h get lo top).mem.isLazyFree a = true := by
      unfold Memory.isLazyFree; rw [inside a ha]; rfl
    rw [this] at hl; cases hl
  · cases hw : inWin lo top a
    · unfold Memory.perm; rw [outside a hw]; exact ref_nx ha
    · unfold Memory.perm; rw [inside a hw]; rfl

end Reference

end Concrete.NativeImage.Arm64AnyLaunch
