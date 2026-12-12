import Concrete.NativeImage.Arm64Run

/-!
# Symbolic execution over the vendored aarch64 model (R-0754)

Lemmas for following the vendored DeepMind evaluator on states that are not concrete, so that a
stretch of code is proved once for every value it can meet (the runtime's write loop under every
schedule of short writes, `Concrete.NativeImage.Arm64WriteAll`), not evaluated per value.

- **Memory.** A byte store (`Memory.write8`) changes only its address's byte and lazy-free bit
  (`read8_write8`, `perm_write8`, `isLazyFree_write8`), so it keeps every permission
  (`canWrite_write8`, `canExec_write8`) and never makes a byte unreadable (`canRead_write8`);
  `read64_write64` and `read32_write32` read a store back.
- **Frames.** `Frame M S F m`: `m` is `M` changed only in the `F` bytes from `S` on, which are
  readable and writable in `m` and writable in `M`. Stores into the frame keep it (`Frame.write64`,
  `Frame.write32`); the code the machine fetches (`Frame.codeWord`: `M`'s executable bytes are
  outside the frame, as a writable byte is never executable) and a buffer outside the frame
  (`Frame.readBytes`) read as in `M`, and a store to one slot leaves the others
  (`read64_write64_frame`, `read64_write32_frame`).
- **Registers and fields.** How each state update the evaluator uses (`writeReg64`, `advancePC`,
  `setPC`, `setMem`, `setPState`) acts on the fields the proofs read.
- **Instructions.** The vendored evaluator's result for each instruction form the runtime's write
  loops and the entry stubs use, under the conditions that make it run (`exec_ldr64_sp`, …).
- **Arithmetic.** `AddWithCarry64` as addition and subtraction, and the flags of a compare with zero.
- **Code.** `decodedAt M a`, the instruction the machine decodes at `a`; `codeAt` checks a table of
  them; `AllReady.code` takes the step of one on a symbolic state.
- **The simp set.** The field lemmas, the frame's stores (`Frame.write64_frame`, …) and the slot
  read-backs are `@[simp]`, so `simp` with a proof's hypotheses normalizes each state it reaches.
-/

namespace Concrete.NativeImage.Arm64Sym

open Arm64

/-! ## Memory -/

theorem read8_write8 (m : Memory) (a b : BitVec 64) (v : BitVec 8) :
    (m.write8 a v).read8 b = if b = a then v else m.read8 b := by
  unfold Memory.read8 Memory.write8
  by_cases h : b = a <;> simp [h]

theorem perm_write8 (m : Memory) (a b : BitVec 64) (v : BitVec 8) :
    (m.write8 a v).perm b = m.perm b := by
  unfold Memory.perm Memory.write8 Memory.rawPerm
  by_cases h : b = a
  · subst h; rcases hc : m.cells b with _ | ⟨_ | p, x⟩ <;> simp [Perm.rwx]
  · simp [h]

theorem isLazyFree_write8 (m : Memory) (a b : BitVec 64) (v : BitVec 8) :
    (m.write8 a v).isLazyFree b = if b = a then false else m.isLazyFree b := by
  unfold Memory.isLazyFree Memory.write8 Memory.rawPerm
  by_cases h : b = a
  · subst h; rcases hc : m.cells b with _ | ⟨_ | p, x⟩ <;> simp
  · simp [h]

theorem allPerm_write8 (m : Memory) (a : BitVec 64) (v : BitVec 8) (p : Option Perm → Bool) :
    ∀ b n, (m.write8 a v).allPerm p b n = m.allPerm p b n
  | _, 0 => rfl
  | b, n + 1 => by simp only [Memory.allPerm, perm_write8, allPerm_write8 m a v p _ n]

theorem allNoLazyFree_write8 (m : Memory) (a : BitVec 64) (v : BitVec 8) :
    ∀ b n, m.allNoLazyFree b n = true → (m.write8 a v).allNoLazyFree b n = true
  | _, 0, _ => rfl
  | b, n + 1, h => by
    simp only [Memory.allNoLazyFree, Bool.and_eq_true, Bool.not_eq_true'] at h ⊢
    refine ⟨?_, allNoLazyFree_write8 m a v _ n h.2⟩
    rw [isLazyFree_write8]; split <;> simp [h.1]

theorem canRead_write8 {m : Memory} {a b : BitVec 64} {v : BitVec 8} {n : Nat}
    (h : m.canRead b n = true) : (m.write8 a v).canRead b n = true := by
  unfold Memory.canRead at *
  rw [Bool.and_eq_true] at h ⊢
  exact ⟨(allPerm_write8 m a v _ b n).trans h.1, allNoLazyFree_write8 m a v b n h.2⟩

theorem canWrite_write8 (m : Memory) (a b : BitVec 64) (v : BitVec 8) (n : Nat) :
    (m.write8 a v).canWrite b n = m.canWrite b n := allPerm_write8 m a v _ b n

theorem canExec_write8 (m : Memory) (a b : BitVec 64) (v : BitVec 8) (n : Nat) :
    (m.write8 a v).canExec b n = m.canExec b n := allPerm_write8 m a v _ b n

private theorem extract_append {w : Nat} (v : BitVec w) (a b : Nat) (h : a = b + 8) {l : Nat} :
    v.extractLsb' a l ++ v.extractLsb' b 8 = v.extractLsb' b (l + 8) :=
  BitVec.extractLsb'_append_extractLsb'_eq_extractLsb' h

theorem bytes64 (v : BitVec 64) :
    v.extractLsb' 56 8 ++ v.extractLsb' 48 8 ++ v.extractLsb' 40 8 ++ v.extractLsb' 32 8 ++
      v.extractLsb' 24 8 ++ v.extractLsb' 16 8 ++ v.extractLsb' 8 8 ++ v.extractLsb' 0 8 = v := by
  rw [extract_append v 56 48 rfl, extract_append v 48 40 rfl, extract_append v 40 32 rfl,
    extract_append v 32 24 rfl, extract_append v 24 16 rfl, extract_append v 16 8 rfl,
    extract_append v 8 0 rfl]
  exact BitVec.extractLsb'_eq_self

theorem bytes32 (v : BitVec 32) :
    v.extractLsb' 24 8 ++ v.extractLsb' 16 8 ++ v.extractLsb' 8 8 ++ v.extractLsb' 0 8 = v := by
  rw [extract_append v 24 16 rfl, extract_append v 16 8 rfl, extract_append v 8 0 rfl]
  exact BitVec.extractLsb'_eq_self

theorem read64_write64 (m : Memory) (a v : BitVec 64) : (m.write64 a v).read64 a = v := by
  simp (config := {decide := true}) only [Memory.read64, Memory.write64, read8_write8,
    BitVec.add_right_inj, ite_true, ite_false]
  exact bytes64 v

theorem read32_write32 (m : Memory) (a : BitVec 64) (v : BitVec 32) : (m.write32 a v).read32 a = v := by
  simp (config := {decide := true}) only [Memory.read32, Memory.write32, read8_write8,
    BitVec.add_right_inj, ite_true, ite_false]
  exact bytes32 v

/-! ## Address arithmetic -/

theorem add_ofNat_add (S : BitVec 64) (c i : Nat) :
    S + BitVec.ofNat 64 c + BitVec.ofNat 64 i = S + BitVec.ofNat 64 (c + i) := by
  rw [BitVec.add_assoc, ← BitVec.ofNat_add]

/-- Two frame offsets below `2^64` name the same address only if they are equal. -/
theorem frame_ne {S : BitVec 64} {c d : Nat} (hc : c < 2 ^ 64) (hd : d < 2 ^ 64) (h : c ≠ d) :
    S + BitVec.ofNat 64 c ≠ S + BitVec.ofNat 64 d := by
  intro e
  rw [BitVec.add_right_inj] at e
  have := congrArg BitVec.toNat e
  simp only [BitVec.toNat_ofNat] at this
  rw [Nat.mod_eq_of_lt hc, Nat.mod_eq_of_lt hd] at this
  exact h this

/-! ## Frame slots

A store at offset `c` from `S` leaves the reads at offsets whose byte ranges are disjoint from the
store's, each lemma stating its own offset and range bounds below `2^64`. -/

theorem read8_write8_frame {m : Memory} {S : BitVec 64} {x y : Nat} (v : BitVec 8)
    (hx : x < 2 ^ 64) (hy : y < 2 ^ 64) (h : y ≠ x) :
    (m.write8 (S + BitVec.ofNat 64 x) v).read8 (S + BitVec.ofNat 64 y) =
      m.read8 (S + BitVec.ofNat 64 y) := by
  rw [read8_write8, ite_eq_right_of_eq_false _ _ (eq_false (frame_ne hy hx h))]

theorem read8_write64_frame {m : Memory} {S : BitVec 64} {c y : Nat} (v : BitVec 64)
    (hc : c + 8 ≤ 2 ^ 64) (hy : y < 2 ^ 64) (h : y < c ∨ c + 8 ≤ y) :
    (m.write64 (S + BitVec.ofNat 64 c) v).read8 (S + BitVec.ofNat 64 y) =
      m.read8 (S + BitVec.ofNat 64 y) := by
  unfold Memory.write64
  simp only [add_ofNat_add]
  simp (disch := omega) only [read8_write8_frame]

theorem read8_write32_frame {m : Memory} {S : BitVec 64} {c y : Nat} (v : BitVec 32)
    (hc : c + 4 ≤ 2 ^ 64) (hy : y < 2 ^ 64) (h : y < c ∨ c + 4 ≤ y) :
    (m.write32 (S + BitVec.ofNat 64 c) v).read8 (S + BitVec.ofNat 64 y) =
      m.read8 (S + BitVec.ofNat 64 y) := by
  unfold Memory.write32
  simp only [add_ofNat_add]
  simp (disch := omega) only [read8_write8_frame]

theorem read64_write64_frame {m : Memory} {S : BitVec 64} {c d : Nat} (v : BitVec 64)
    (hc : c + 8 ≤ 2 ^ 64) (hd : d + 8 ≤ 2 ^ 64) (h : d + 8 ≤ c ∨ c + 8 ≤ d) :
    (m.write64 (S + BitVec.ofNat 64 c) v).read64 (S + BitVec.ofNat 64 d) =
      m.read64 (S + BitVec.ofNat 64 d) := by
  unfold Memory.read64
  simp only [add_ofNat_add]
  simp (disch := omega) only [read8_write64_frame]

theorem read64_write32_frame {m : Memory} {S : BitVec 64} {c d : Nat} (v : BitVec 32)
    (hc : c + 4 ≤ 2 ^ 64) (hd : d + 8 ≤ 2 ^ 64) (h : d + 8 ≤ c ∨ c + 4 ≤ d) :
    (m.write32 (S + BitVec.ofNat 64 c) v).read64 (S + BitVec.ofNat 64 d) =
      m.read64 (S + BitVec.ofNat 64 d) := by
  unfold Memory.read64
  simp only [add_ofNat_add]
  simp (disch := omega) only [read8_write32_frame]

/-- **The permission test of a range, byte by byte.** -/
theorem allPerm_iff (m : Memory) (p : Option Perm → Bool) :
    ∀ (a : BitVec 64) (n : Nat), m.allPerm p a n = true ↔
      ∀ c < n, p (m.perm (a + BitVec.ofNat 64 c)) = true
  | a, 0 => by simp [Memory.allPerm]
  | a, n + 1 => by
    simp only [Memory.allPerm, Bool.and_eq_true, allPerm_iff m p (a + 1#64) n]
    constructor
    · rintro ⟨h0, h⟩ c hc
      cases c with
      | zero => simpa using h0
      | succ c =>
        have := h c (by omega)
        rwa [BitVec.add_assoc, ← BitVec.ofNat_add, Nat.add_comm] at this
    · intro h
      refine ⟨by simpa using h 0 (by omega), fun c hc => ?_⟩
      have := h (c + 1) (by omega)
      rwa [BitVec.add_assoc, ← BitVec.ofNat_add, Nat.add_comm 1 c]

theorem allNoLazyFree_iff (m : Memory) :
    ∀ (a : BitVec 64) (n : Nat), m.allNoLazyFree a n = true ↔
      ∀ c < n, m.isLazyFree (a + BitVec.ofNat 64 c) = false
  | a, 0 => by simp [Memory.allNoLazyFree]
  | a, n + 1 => by
    simp only [Memory.allNoLazyFree, Bool.and_eq_true, Bool.not_eq_true',
      allNoLazyFree_iff m (a + 1#64) n]
    constructor
    · rintro ⟨h0, h⟩ c hc
      cases c with
      | zero => simpa using h0
      | succ c =>
        have := h c (by omega)
        rwa [BitVec.add_assoc, ← BitVec.ofNat_add, Nat.add_comm] at this
    · intro h
      refine ⟨by simpa using h 0 (by omega), fun c hc => ?_⟩
      have := h (c + 1) (by omega)
      rwa [BitVec.add_assoc, ← BitVec.ofNat_add, Nat.add_comm 1 c]

/-- A range inside a range that passes the test passes it. -/
theorem allPerm_sub {m : Memory} {p : Option Perm → Bool} {S : BitVec 64} {F c k : Nat}
    (h : m.allPerm p S F = true) (hk : c + k ≤ F) : m.allPerm p (S + BitVec.ofNat 64 c) k = true := by
  rw [allPerm_iff] at h ⊢
  intro i hi
  have := h (c + i) (by omega)
  rwa [add_ofNat_add]

theorem canRead_sub {m : Memory} {S : BitVec 64} {F c k : Nat} (h : m.canRead S F = true)
    (hk : c + k ≤ F) : m.canRead (S + BitVec.ofNat 64 c) k = true := by
  unfold Memory.canRead at *
  rw [Bool.and_eq_true] at h ⊢
  refine ⟨allPerm_sub h.1 hk, ?_⟩
  rw [allNoLazyFree_iff] at h ⊢
  intro i hi
  have := h.2 (c + i) (by omega)
  rwa [add_ofNat_add]

theorem canWrite_sub {m : Memory} {S : BitVec 64} {F c k : Nat} (h : m.canWrite S F = true)
    (hk : c + k ≤ F) : m.canWrite (S + BitVec.ofNat 64 c) k = true := allPerm_sub h hk

/-! ## Frames -/

/-- **`m` is `M` changed only in the frame** of `F` bytes from `S`, which is readable and writable
in `m` and writable (so not executable) in `M`. -/
structure Frame (M : Memory) (S : BitVec 64) (F : Nat) (m : Memory) : Prop where
  outside : ∀ a, (∀ c < F, a ≠ S + BitVec.ofNat 64 c) → m.cells a = M.cells a
  read : m.canRead S F = true
  write : m.canWrite S F = true
  baseWrite : M.canWrite S F = true

namespace Frame

variable {M m : Memory} {S : BitVec 64} {F : Nat}

theorem refl (hr : M.canRead S F = true) (hw : M.canWrite S F = true) : Frame M S F M :=
  ⟨fun _ _ => rfl, hr, hw, hw⟩

theorem write8 (h : Frame M S F m) {c : Nat} (hc : c < F) (v : BitVec 8) :
    Frame M S F (m.write8 (S + BitVec.ofNat 64 c) v) where
  outside a ha := by
    show (if a = _ then _ else m.cells a) = _
    rw [ite_eq_right_of_eq_false _ _ (eq_false (ha c hc))]; exact h.outside a ha
  read := canRead_write8 h.read
  write := (canWrite_write8 ..).trans h.write
  baseWrite := h.baseWrite

theorem write64 (h : Frame M S F m) {c : Nat} (hc : c + 8 ≤ F) (v : BitVec 64) :
    Frame M S F (m.write64 (S + BitVec.ofNat 64 c) v) := by
  unfold Memory.write64
  simp only [add_ofNat_add]
  exact (((((((h.write8 (by omega) _).write8 (by omega) _).write8 (by omega) _).write8 (by omega)
    _).write8 (by omega) _).write8 (by omega) _).write8 (by omega) _).write8 (by omega) _

theorem write32 (h : Frame M S F m) {c : Nat} (hc : c + 4 ≤ F) (v : BitVec 32) :
    Frame M S F (m.write32 (S + BitVec.ofNat 64 c) v) := by
  unfold Memory.write32
  simp only [add_ofNat_add]
  exact (((h.write8 (by omega) _).write8 (by omega) _).write8 (by omega) _).write8 (by omega) _

theorem canRead (h : Frame M S F m) {c k : Nat} (hk : c + k ≤ F) :
    m.canRead (S + BitVec.ofNat 64 c) k = true := canRead_sub h.read hk

theorem canWrite (h : Frame M S F m) {c k : Nat} (hk : c + k ≤ F) :
    m.canWrite (S + BitVec.ofNat 64 c) k = true := canWrite_sub h.write hk

/-- An executable byte of `M` is outside the frame, so `m` holds `M`'s cell there. -/
theorem cell_of_exec (h : Frame M S F m) {a : BitVec 64} (hx : (M.perm a).x = true) :
    m.cells a = M.cells a := by
  apply h.outside
  intro c hc e
  subst e
  have := (allPerm_iff M _ S F).mp h.baseWrite c hc
  rw [hx] at this
  simp at this

theorem perm_of_exec (h : Frame M S F m) {a : BitVec 64} (hx : (M.perm a).x = true) :
    m.perm a = M.perm a := by
  unfold Memory.perm; rw [h.cell_of_exec hx]

theorem read8_of_exec (h : Frame M S F m) {a : BitVec 64} (hx : (M.perm a).x = true) :
    m.read8 a = M.read8 a := by
  unfold Memory.read8; rw [h.cell_of_exec hx]

end Frame

/-- The executable word at `a` in `M`, as `Arm64Svc.fetch` reads it at a program counter `a`. -/
def codeWord (M : Memory) (a : BitVec 64) : Option (BitVec 32) :=
  if a.toNat % 4 = 0 ∧ M.canExec a 4 = true then some (M.read32 a) else none

theorem fetch_eq_codeWord (s : State) : Arm64Svc.fetch s = codeWord s.mem s.pc := rfl

namespace Frame

variable {M m : Memory} {S : BitVec 64} {F : Nat}

/-- **The frame does not reach the code**: where `M` holds an executable word, so does `m`. -/
theorem codeWord (h : Frame M S F m) {a : BitVec 64} {w : BitVec 32}
    (hc : Arm64Sym.codeWord M a = some w) : Arm64Sym.codeWord m a = some w := by
  unfold Arm64Sym.codeWord at hc ⊢
  split at hc
  · next hx =>
    cases hc
    have hall := (allPerm_iff M _ a 4).mp hx.2
    have e : ∀ c < 4, m.perm (a + BitVec.ofNat 64 c) = M.perm (a + BitVec.ofNat 64 c) ∧
        m.read8 (a + BitVec.ofNat 64 c) = M.read8 (a + BitVec.ofNat 64 c) := fun c hc =>
      ⟨h.perm_of_exec (hall c hc), h.read8_of_exec (hall c hc)⟩
    have hx' : m.canExec a 4 = true := by
      unfold Memory.canExec
      rw [allPerm_iff]
      intro c hc; rw [(e c hc).1]; exact hall c hc
    rw [ite_eq_left_of_eq_true _ _ (eq_true ⟨hx.1, hx'⟩)]
    have r : m.read32 a = M.read32 a := by
      unfold Memory.read32
      have e0 := (e 0 (by decide)).2; have e1 := (e 1 (by decide)).2
      have e2 := (e 2 (by decide)).2; have e3 := (e 3 (by decide)).2
      rw [e0, e1, e2, e3]
    rw [r]
  · cases hc

/-- `readable` at an address outside the frame reads as in `M`. -/
theorem readable (h : Frame M S F m) {x : Nat} (hx : ∀ c < F, BitVec.ofNat 64 x ≠ S + BitVec.ofNat 64 c) :
    Arm64Svc.readable m x = Arm64Svc.readable M x := by
  have e := h.outside _ hx
  have hr : m.canRead (BitVec.ofNat 64 x) 1 = M.canRead (BitVec.ofNat 64 x) 1 := by
    simp only [Memory.canRead, Memory.allPerm, Memory.allNoLazyFree, Memory.perm, Memory.isLazyFree, e]
  have hb : m.read8 (BitVec.ofNat 64 x) = M.read8 (BitVec.ofNat 64 x) := by
    unfold Memory.read8; rw [e]
  unfold Arm64Svc.readable
  rw [hr, hb]

/-- **A buffer outside the frame reads as in `M`.** -/
theorem readBytes (h : Frame M S F m) :
    ∀ {buf n : Nat}, (∀ i < n, ∀ c < F, BitVec.ofNat 64 (buf + i) ≠ S + BitVec.ofNat 64 c) →
      Arm64Run.readBytes m buf n = Arm64Run.readBytes M buf n
  | _, 0, _ => rfl
  | buf, n + 1, hd => by
    simp only [Arm64Run.readBytes]
    rw [h.readable (by simpa using hd 0 (by omega)),
      readBytes h (buf := buf + 1) (n := n) fun i hi c hc => by
        have := hd (i + 1) (by omega) c hc; rwa [Nat.add_assoc, Nat.add_comm 1 i]]

end Frame

end Concrete.NativeImage.Arm64Sym

namespace Concrete.NativeImage.Arm64Sym

open Arm64

/-! ## Fields and registers through the evaluator's state updates -/

section Fields

variable (s : State) (r : Reg) (v : BitVec 64) (i j : BitVec 5)

@[simp] theorem pc_writeReg64 : (s.writeReg64 r v).pc = s.pc := rfl
@[simp] theorem mem_writeReg64 : (s.writeReg64 r v).mem = s.mem := rfl
@[simp] theorem status_writeReg64 : (s.writeReg64 r v).status = s.status := rfl
@[simp] theorem trace_writeReg64 : (s.writeReg64 r v).trace = s.trace := rfl
@[simp] theorem pstate_writeReg64 : (s.writeReg64 r v).pstate = s.pstate := rfl
@[simp] theorem sp_writeReg64_gpr : (s.writeReg64 (.gpr i) v).sp = s.sp := rfl
@[simp] theorem sp_writeReg64_sp : (s.writeReg64 .sp v).sp = v := rfl
@[simp] theorem readReg64_sp : s.readReg64 .sp = s.sp := rfl
@[simp] theorem readReg64_xzr : s.readReg64 .xzr = 0#64 := rfl
@[simp] theorem spAligned_eq : s.spAligned = (s.sp &&& 0b1111#64 == 0#64) := rfl

@[simp] theorem readReg64_writeReg64_gpr :
    (s.writeReg64 (.gpr i) v).readReg64 (.gpr j) =
      if j = 31#5 then 0#64 else if i = 31#5 then s.readReg64 (.gpr j)
      else if j = i then v else s.readReg64 (.gpr j) := by
  simp only [State.readReg64, State.writeReg64, RegFile.read, RegFile.write, beq_iff_eq]
  by_cases hj : j = 31#5 <;> by_cases hi : i = 31#5 <;> simp [hj, hi]

@[simp] theorem readReg64_writeReg64_sp : (s.writeReg64 .sp v).readReg64 (.gpr j) = s.readReg64 (.gpr j) := rfl

@[simp] theorem pc_advancePC : s.advancePC.pc = s.pc + 4#64 := rfl
@[simp] theorem mem_advancePC : s.advancePC.mem = s.mem := rfl
@[simp] theorem status_advancePC : s.advancePC.status = s.status := rfl
@[simp] theorem trace_advancePC : s.advancePC.trace = s.trace := rfl
@[simp] theorem pstate_advancePC : s.advancePC.pstate = s.pstate := rfl
@[simp] theorem sp_advancePC : s.advancePC.sp = s.sp := rfl
@[simp] theorem readReg64_advancePC : s.advancePC.readReg64 r = s.readReg64 r := rfl

@[simp] theorem pc_setPC (a : BitVec 64) : (s.setPC a).pc = a := rfl
@[simp] theorem mem_setPC (a : BitVec 64) : (s.setPC a).mem = s.mem := rfl
@[simp] theorem status_setPC (a : BitVec 64) : (s.setPC a).status = s.status := rfl
@[simp] theorem trace_setPC (a : BitVec 64) : (s.setPC a).trace = s.trace := rfl
@[simp] theorem sp_setPC (a : BitVec 64) : (s.setPC a).sp = s.sp := rfl
@[simp] theorem readReg64_setPC (a : BitVec 64) : (s.setPC a).readReg64 r = s.readReg64 r := rfl

@[simp] theorem pc_setMem (m : Memory) : (s.setMem m).pc = s.pc := rfl
@[simp] theorem mem_setMem (m : Memory) : (s.setMem m).mem = m := rfl
@[simp] theorem status_setMem (m : Memory) : (s.setMem m).status = s.status := rfl
@[simp] theorem trace_setMem (m : Memory) : (s.setMem m).trace = s.trace := rfl
@[simp] theorem sp_setMem (m : Memory) : (s.setMem m).sp = s.sp := rfl
@[simp] theorem readReg64_setMem (m : Memory) : (s.setMem m).readReg64 r = s.readReg64 r := rfl

@[simp] theorem pc_setPState (p : PState) : (s.setPState p).pc = s.pc := rfl
@[simp] theorem mem_setPState (p : PState) : (s.setPState p).mem = s.mem := rfl
@[simp] theorem status_setPState (p : PState) : (s.setPState p).status = s.status := rfl
@[simp] theorem trace_setPState (p : PState) : (s.setPState p).trace = s.trace := rfl
@[simp] theorem sp_setPState (p : PState) : (s.setPState p).sp = s.sp := rfl
@[simp] theorem pstate_setPState (p : PState) : (s.setPState p).pstate = p := rfl
@[simp] theorem readReg64_setPState (p : PState) : (s.setPState p).readReg64 r = s.readReg64 r := rfl

@[simp] theorem pc_appendTrace (e : List TraceEvent) : (s.appendTrace e).pc = s.pc := rfl
@[simp] theorem mem_appendTrace (e : List TraceEvent) : (s.appendTrace e).mem = s.mem := rfl
@[simp] theorem status_appendTrace (e : List TraceEvent) : (s.appendTrace e).status = s.status := rfl
@[simp] theorem trace_appendTrace (e : List TraceEvent) : (s.appendTrace e).trace = s.trace ++ e := rfl
@[simp] theorem sp_appendTrace (e : List TraceEvent) : (s.appendTrace e).sp = s.sp := rfl
@[simp] theorem readReg64_appendTrace (e : List TraceEvent) :
    (s.appendTrace e).readReg64 r = s.readReg64 r := rfl

@[simp] theorem pc_setStatus (e : ExecStatus) : (s.setStatus e).pc = s.pc := rfl
@[simp] theorem mem_setStatus (e : ExecStatus) : (s.setStatus e).mem = s.mem := rfl
@[simp] theorem sp_setStatus (e : ExecStatus) : (s.setStatus e).sp = s.sp := rfl
@[simp] theorem status_setStatus (e : ExecStatus) : (s.setStatus e).status = e := rfl
@[simp] theorem trace_setStatus (e : ExecStatus) : (s.setStatus e).trace = s.trace := rfl
@[simp] theorem readReg64_setStatus (e : ExecStatus) : (s.setStatus e).readReg64 r = s.readReg64 r := rfl

end Fields

/-! ## Arithmetic -/

/-- `AddWithCarry64 x y false` adds. -/
theorem awc_add (x y : BitVec 64) : (AddWithCarry64 x y false).1 = x + y := by
  apply BitVec.eq_of_toNat_eq
  simp only [AddWithCarry64, BitVec.truncate_eq_setWidth, BitVec.toNat_setWidth, BitVec.toNat_add,
    BitVec.toNat_ofNat, Bool.false_eq_true, ↓reduceIte, Nat.zero_mod, Nat.zero_add]
  have hx := x.isLt; have hy := y.isLt
  omega

/-- `AddWithCarry64 x (~~~y) true` subtracts. -/
theorem awc_sub (x y : BitVec 64) : (AddWithCarry64 x (~~~y) true).1 = x - y := by
  apply BitVec.eq_of_toNat_eq
  simp only [AddWithCarry64, BitVec.truncate_eq_setWidth, BitVec.toNat_setWidth, BitVec.toNat_add,
    BitVec.toNat_ofNat, ↓reduceIte, BitVec.toNat_sub, BitVec.toNat_not]
  have hx := x.isLt; have hy := y.isLt
  omega

/-- **A compare with zero** (`subs`/`cmp` of `x` and `0`): the result is `x`, `N` its sign bit, `Z`
whether it is zero, `C` set and `V` clear. -/
theorem awc_cmp0 (x : BitVec 64) :
    AddWithCarry64 x (~~~0#64) true = (x, { n := x.msb, z := x == 0#64, c := true, v := false }) := by
  have hx := x.isLt
  have hres : BitVec.truncate 64 (1#65 + ((~~~0#64).zeroExtend 65 + x.zeroExtend 65)) = x := by
    apply BitVec.eq_of_toNat_eq
    simp only [BitVec.truncate_eq_setWidth, BitVec.toNat_setWidth, BitVec.toNat_add, BitVec.toNat_ofNat,
      BitVec.toNat_not]
    omega
  unfold AddWithCarry64
  simp only [↓reduceIte, hres, Prod.mk.injEq, true_and, PState.mk.injEq]
  constructor
  · rw [BitVec.msb_eq_decide]
    simp only [BitVec.toNat_add, BitVec.toNat_ofNat, BitVec.truncate_eq_setWidth,
      BitVec.toNat_setWidth, BitVec.toNat_not]
    simp
    omega
  · rw [bne_eq_false_iff_eq, BitVec.msb_eq_decide, BitVec.msb_eq_decide]
    simp only [BitVec.toNat_add, BitVec.toNat_ofNat, BitVec.toNat_signExtend,
      BitVec.toNat_setWidth, BitVec.toNat_not, BitVec.msb_eq_decide]
    simp
    split <;> omega


/-! ## Instructions

What the vendored evaluator does for each instruction form the runtime's write loops and the entry
stubs use, under the conditions that make it run: a stack-pointer base is 16-byte aligned, and the
bytes a load reads are readable and a store writes writable. -/

section Instructions

variable (h : State → State) (s : State)

theorem exec_subImm_sp (imm : BitVec 12) :
    execInstWithSvc h (.addSubImm .W64 .SUB .sp .sp imm false) s =
      (s.writeReg64 .sp (s.sp - imm.zeroExtend 64)).advancePC := by
  simp only [execInstWithSvc, execAddSubImm, evalAddSub, State.readReg, State.writeReg,
    readReg64_sp, Bool.false_eq_true, ↓reduceIte, awc_sub]

theorem exec_addImm_sp (imm : BitVec 12) :
    execInstWithSvc h (.addSubImm .W64 .ADD .sp .sp imm false) s =
      (s.writeReg64 .sp (s.sp + imm.zeroExtend 64)).advancePC := by
  simp only [execInstWithSvc, execAddSubImm, evalAddSub, State.readReg, State.writeReg,
    readReg64_sp, Bool.false_eq_true, ↓reduceIte, awc_add]

theorem exec_str64_sp (t : BitVec 5) (off : BitVec 64) (hal : s.spAligned = true)
    (hw : s.mem.canWrite (s.sp + off) 8 = true) :
    execInstWithSvc h (.str .X64 (.gpr t) (.Offset .sp off)) s =
      (s.setMem (s.mem.write64 (s.sp + off) (s.readReg64 (.gpr t)))).advancePC := by
  simp only [execInstWithSvc, execStr, checkAddrSPAligned, checkRegSPAligned, AddrMode.baseReg, hal,
    Bool.not_true, Bool.false_eq_true, ↓reduceIte, evalAddrMode, readReg64_sp, MemWidth.bytes, hw,
    Memory.writeSized]

theorem exec_str32_sp (t : BitVec 5) (off : BitVec 64) (hal : s.spAligned = true)
    (hw : s.mem.canWrite (s.sp + off) 4 = true) :
    execInstWithSvc h (.str .W32 (.gpr t) (.Offset .sp off)) s =
      (s.setMem (s.mem.write32 (s.sp + off) ((s.readReg64 (.gpr t)).truncate 32))).advancePC := by
  simp only [execInstWithSvc, execStr, checkAddrSPAligned, checkRegSPAligned, AddrMode.baseReg, hal,
    Bool.not_true, Bool.false_eq_true, ↓reduceIte, evalAddrMode, readReg64_sp, MemWidth.bytes, hw,
    Memory.writeSized]

theorem exec_ldr64_sp (t : BitVec 5) (off : BitVec 64) (hal : s.spAligned = true)
    (hr : s.mem.canRead (s.sp + off) 8 = true) :
    execInstWithSvc h (.ldr .W64 .X64 false (.gpr t) (.Offset .sp off)) s =
      (s.writeReg64 (.gpr t) (s.mem.read64 (s.sp + off))).advancePC := by
  simp only [execInstWithSvc, execLdr, checkAddrSPAligned, checkRegSPAligned, AddrMode.baseReg, hal,
    Bool.not_true, Bool.false_eq_true, ↓reduceIte, evalAddrMode, readReg64_sp, MemWidth.bytes, hr,
    Memory.readSized, State.writeReg]

theorem exec_ldr32_sp (t : BitVec 5) (off : BitVec 64) (hal : s.spAligned = true)
    (hr : s.mem.canRead (s.sp + off) 4 = true) :
    execInstWithSvc h (.ldr .W32 .W32 false (.gpr t) (.Offset .sp off)) s =
      (s.writeReg64 (.gpr t) ((s.mem.read32 (s.sp + off)).zeroExtend 64)).advancePC := by
  simp only [execInstWithSvc, execLdr, checkAddrSPAligned, checkRegSPAligned, AddrMode.baseReg, hal,
    Bool.not_true, Bool.false_eq_true, ↓reduceIte, evalAddrMode, readReg64_sp, MemWidth.bytes, hr,
    Memory.readSized, State.writeReg]
  congr 2
  apply BitVec.eq_of_toNat_eq
  simp [BitVec.toNat_setWidth]

theorem exec_b (off : BitVec 64) : execInstWithSvc h (.b off) s = s.setPC (s.pc + off) := rfl

theorem exec_bCond (c : CondCode) (off : BitVec 64) :
    execInstWithSvc h (.bCond c off) s =
      if ConditionHolds c s.pstate then s.setPC (s.pc + off) else s.advancePC := rfl

theorem exec_bl (off : BitVec 64) :
    execInstWithSvc h (.bl off) s = (s.writeReg64 (.gpr 30#5) (s.pc + 4#64)).setPC (s.pc + off) := rfl

theorem exec_ret (t : BitVec 5) : execInstWithSvc h (.ret (.gpr t)) s = s.setPC (s.readReg64 (.gpr t)) := rfl

theorem exec_cbz64 (t : BitVec 5) (off : BitVec 64) :
    execInstWithSvc h (.cbz .W64 false (.gpr t) off) s =
      if s.readReg64 (.gpr t) = 0#64 then s.setPC (s.pc + off) else s.advancePC := by
  simp only [execInstWithSvc, State.readReg, Bool.false_eq_true, ↓reduceIte, beq_iff_eq]

theorem exec_cbz32 (t : BitVec 5) (off : BitVec 64) :
    execInstWithSvc h (.cbz .W32 false (.gpr t) off) s =
      if (s.readReg64 (.gpr t)).truncate 32 = 0#32 then s.setPC (s.pc + off) else s.advancePC := by
  simp only [execInstWithSvc, State.readReg, State.readReg32, Bool.false_eq_true, ↓reduceIte, beq_iff_eq]
  congr 1
  apply propext
  constructor
  · intro e; have := congrArg (BitVec.truncate 32) e; simpa using this
  · intro e; rw [e]; rfl

theorem zeroExtend_eq_ofNat {w : Nat} (v : BitVec w) :
    v.zeroExtend 64 = BitVec.ofNat 64 v.toNat := by
  apply BitVec.eq_of_toNat_eq
  simp only [BitVec.toNat_setWidth, BitVec.toNat_ofNat]

theorem exec_movz64 (t : BitVec 5) (imm : BitVec 16) :
    execInstWithSvc h (.moveWide .W64 .MOVZ (.gpr t) imm 0) s =
      (s.writeReg64 (.gpr t) (BitVec.ofNat 64 imm.toNat)).advancePC := by
  simp only [execInstWithSvc, execMoveWide, State.writeReg, BitVec.shiftLeft_zero,
    zeroExtend_eq_ofNat imm]

theorem exec_movz32 (t : BitVec 5) (imm : BitVec 16) :
    execInstWithSvc h (.moveWide .W32 .MOVZ (.gpr t) imm 0) s =
      (s.writeReg64 (.gpr t) (BitVec.ofNat 64 imm.toNat)).advancePC := by
  simp only [execInstWithSvc, execMoveWide, State.writeReg, BitVec.shiftLeft_zero]
  congr 2
  apply BitVec.eq_of_toNat_eq
  simp [BitVec.toNat_setWidth]

/-- `subs rd, rn, #0` (`cmp rn, #0` when `rd` is the zero register). -/
theorem exec_subs0 (d n : BitVec 5) :
    execInstWithSvc h (.addSubImm .W64 .SUBS (.gpr d) (.gpr n) 0#12 false) s =
      ((s.writeReg64 (.gpr d) (s.readReg64 (.gpr n))).setPState
        { n := (s.readReg64 (.gpr n)).msb, z := s.readReg64 (.gpr n) == 0#64, c := true, v := false }).advancePC := by
  simp only [execInstWithSvc, execAddSubImm, evalAddSub, State.readReg, State.writeReg,
    Bool.false_eq_true, ↓reduceIte]
  rw [show BitVec.zeroExtend 64 (0#12) = 0#64 from rfl, awc_cmp0]

/-- `subs xzr, rn, rm` (`cmp rn, rm`) with `rm` holding zero. -/
theorem exec_cmp0 (n m : BitVec 5) (hm : s.readReg64 (.gpr m) = 0#64) :
    execInstWithSvc h (.addSubShift .W64 .SUBS .xzr (.gpr n) (.gpr m) .LSL 0) s =
      (s.setPState
        { n := (s.readReg64 (.gpr n)).msb, z := s.readReg64 (.gpr n) == 0#64, c := true, v := false }).advancePC := by
  simp only [execInstWithSvc, execAddSubShift, evalAddSub, State.readReg, State.writeReg, hm,
    shiftVal, shift64, Nat.zero_mod, BitVec.shiftLeft_zero, ↓reduceIte, awc_cmp0]
  rfl

theorem exec_add (d n m : BitVec 5) :
    execInstWithSvc h (.addSubShift .W64 .ADD (.gpr d) (.gpr n) (.gpr m) .LSL 0) s =
      (s.writeReg64 (.gpr d) (s.readReg64 (.gpr n) + s.readReg64 (.gpr m))).advancePC := by
  simp only [execInstWithSvc, execAddSubShift, evalAddSub, State.readReg, State.writeReg,
    shiftVal, shift64, Nat.zero_mod, BitVec.shiftLeft_zero, Bool.false_eq_true, ↓reduceIte, awc_add]

theorem exec_sub (d n m : BitVec 5) :
    execInstWithSvc h (.addSubShift .W64 .SUB (.gpr d) (.gpr n) (.gpr m) .LSL 0) s =
      (s.writeReg64 (.gpr d) (s.readReg64 (.gpr n) - s.readReg64 (.gpr m))).advancePC := by
  simp only [execInstWithSvc, execAddSubShift, evalAddSub, State.readReg, State.writeReg,
    shiftVal, shift64, Nat.zero_mod, BitVec.shiftLeft_zero, Bool.false_eq_true, ↓reduceIte, awc_sub]

theorem exec_subs (d n m : BitVec 5) :
    execInstWithSvc h (.addSubShift .W64 .SUBS (.gpr d) (.gpr n) (.gpr m) .LSL 0) s =
      ((s.writeReg64 (.gpr d) (s.readReg64 (.gpr n) - s.readReg64 (.gpr m))).setPState
        (AddWithCarry64 (s.readReg64 (.gpr n)) (~~~(s.readReg64 (.gpr m))) true).2).advancePC := by
  simp only [execInstWithSvc, execAddSubShift, evalAddSub, State.readReg, State.writeReg,
    shiftVal, shift64, Nat.zero_mod, BitVec.shiftLeft_zero, ↓reduceIte, ← awc_sub]

/-- `mov xd, xm` (`orr xd, xzr, xm`). -/
theorem exec_mov (d m : BitVec 5) :
    execInstWithSvc h (.logicalShift .W64 .ORR (.gpr d) .xzr (.gpr m) .LSL 0) s =
      (s.writeReg64 (.gpr d) (s.readReg64 (.gpr m))).advancePC := by
  simp only [execInstWithSvc, execLogicalShift, evalLogical, State.readReg, State.writeReg,
    shiftVal, shift64, Nat.zero_mod, BitVec.shiftLeft_zero, readReg64_xzr, BitVec.zero_or, Bool.false_eq_true, ↓reduceIte]

/-- `csinc wd, wzr, wzr, c` (`cset wd, !c`): `wd` is `0` when `c` holds, else `1`. -/
theorem exec_cset (d : BitVec 5) (c : CondCode) :
    execInstWithSvc h (.condSelect .W32 .CSINC (.gpr d) .xzr .xzr c) s =
      (s.writeReg64 (.gpr d) (if ConditionHolds c s.pstate then 0#64 else 1#64)).advancePC := by
  simp only [execInstWithSvc, execCondSelect, State.readReg, State.readReg32, State.writeReg,
    readReg64_xzr]
  split <;> rfl

/-! The loads and stores of a frame slot, with the frame's conditions. -/

variable {h s} in
theorem exec_ldr64_frame {M : Memory} {S : BitVec 64} {F c : Nat} (t : BitVec 5)
    (hfr : Frame M S F s.mem) (hsp : s.sp = S) (hal : S &&& 0b1111#64 = 0#64) (hc : c + 8 ≤ F) :
    execInstWithSvc h (.ldr .W64 .X64 false (.gpr t) (.Offset .sp (BitVec.ofNat 64 c))) s =
      (s.writeReg64 (.gpr t) (s.mem.read64 (S + BitVec.ofNat 64 c))).advancePC := by
  rw [exec_ldr64_sp _ _ _ _ (by simp [hsp, hal]) (by rw [hsp]; exact hfr.canRead hc), hsp]

variable {h s} in
theorem exec_ldr32_frame {M : Memory} {S : BitVec 64} {F c : Nat} (t : BitVec 5)
    (hfr : Frame M S F s.mem) (hsp : s.sp = S) (hal : S &&& 0b1111#64 = 0#64) (hc : c + 4 ≤ F) :
    execInstWithSvc h (.ldr .W32 .W32 false (.gpr t) (.Offset .sp (BitVec.ofNat 64 c))) s =
      (s.writeReg64 (.gpr t) ((s.mem.read32 (S + BitVec.ofNat 64 c)).zeroExtend 64)).advancePC := by
  rw [exec_ldr32_sp _ _ _ _ (by simp [hsp, hal]) (by rw [hsp]; exact hfr.canRead hc), hsp]

variable {h s} in
theorem exec_str64_frame {M : Memory} {S : BitVec 64} {F c : Nat} (t : BitVec 5)
    (hfr : Frame M S F s.mem) (hsp : s.sp = S) (hal : S &&& 0b1111#64 = 0#64) (hc : c + 8 ≤ F) :
    execInstWithSvc h (.str .X64 (.gpr t) (.Offset .sp (BitVec.ofNat 64 c))) s =
      (s.setMem (s.mem.write64 (S + BitVec.ofNat 64 c) (s.readReg64 (.gpr t)))).advancePC := by
  rw [exec_str64_sp _ _ _ _ (by simp [hsp, hal]) (by rw [hsp]; exact hfr.canWrite hc), hsp]

variable {h s} in
theorem exec_str32_frame {M : Memory} {S : BitVec 64} {F c : Nat} (t : BitVec 5)
    (hfr : Frame M S F s.mem) (hsp : s.sp = S) (hal : S &&& 0b1111#64 = 0#64) (hc : c + 4 ≤ F) :
    execInstWithSvc h (.str .W32 (.gpr t) (.Offset .sp (BitVec.ofNat 64 c))) s =
      (s.setMem (s.mem.write32 (S + BitVec.ofNat 64 c) ((s.readReg64 (.gpr t)).truncate 32))).advancePC := by
  rw [exec_str32_sp _ _ _ _ (by simp [hsp, hal]) (by rw [hsp]; exact hfr.canWrite hc), hsp]

end Instructions

open Arm64Svc (udfWord inDomain)
open Arm64Run (AllReady)

/-! ## Code

`decodedAt M a`: the vendored decode of the word at a program counter `a` of memory `M`, if the word
there is fetched (`codeWord`), not a UDF word and decoded; it may be outside `inDomain`: `svc #0`
steps by its own rule (`Arm64Svc.Step.svc`), and any other instruction outside `inDomain` has no
step (`Arm64Svc.outside_no_step`). `codeAt M B tbl` checks a table of
instructions at offsets from `B`; `AllReady.code` takes the step of one. -/

/-- The vendored decode of the word at `a` in `M` when `codeWord` fetches it (aligned, executable)
and it is outside the UDF space; `none` otherwise, including for a UDF word the decoder accepts. -/
def decodedAt (M : Memory) (a : BitVec 64) : Option Instr :=
  match codeWord M a with
  | some w => if udfWord w then none else Arm64.decode w
  | none => none

theorem Frame.fetch_of_decodedAt {M m : Memory} {S : BitVec 64} {F : Nat} (h : Frame M S F m)
    {a : BitVec 64} {i : Instr} (hd : decodedAt M a = some i) :
    ∃ w, Arm64Sym.codeWord m a = some w ∧ udfWord w = false ∧ Arm64.decode w = some i := by
  unfold decodedAt at hd
  split at hd
  · next w hw =>
    split at hd
    · cases hd
    · next hu => exact ⟨w, h.codeWord hw, by simpa using hu, hd⟩
  · cases hd

/-- The word at `a` in `M` is fetched and is a UDF word. -/
def udfAt (M : Memory) (a : BitVec 64) : Bool :=
  match codeWord M a with
  | some w => udfWord w
  | none => false

theorem Frame.fetch_of_udfAt {M m : Memory} {S : BitVec 64} {F : Nat} (h : Frame M S F m)
    {a : BitVec 64} (hd : udfAt M a = true) : ∃ w, Arm64Sym.codeWord m a = some w ∧ udfWord w = true := by
  unfold udfAt at hd
  split at hd
  · next w hw => exact ⟨w, h.codeWord hw, hd⟩
  · cases hd

/-- Every instruction of `tbl`, at its offset from `B`, is what `M` decodes there. -/
def codeAt (M : Memory) (B : BitVec 64) (tbl : List (Nat × Instr)) : Bool :=
  tbl.all fun e => decide (decodedAt M (B + BitVec.ofNat 64 e.1) = some e.2)

theorem codeAt_lookup {M : Memory} {B : BitVec 64} :
    ∀ {tbl : List (Nat × Instr)} {off : Nat} {i : Instr}, codeAt M B tbl = true →
      tbl.lookup off = some i → decodedAt M (B + BitVec.ofNat 64 off) = some i
  | [], _, _, _, hl => by cases hl
  | (o, j) :: tbl, off, i, h, hl => by
    simp only [codeAt, List.all_cons, Bool.and_eq_true, decide_eq_true_eq] at h
    simp only [List.lookup_cons] at hl
    split at hl
    · next he => cases hl; rw [show off = o from (beq_iff_eq.mp he)]; exact h.1
    · exact codeAt_lookup h.2 hl

namespace AllReady

variable {page b : Nat} {P : State → Prop} {M : Memory} {S : BitVec 64} {F : Nat} {s : State}

/-- **One instruction of the domain at a symbolic state**, its word read from `M` through the frame. -/
theorem code {i : Instr} (run : s.status = .Running) (hfr : Frame M S F s.mem)
    (hd : decodedAt M s.pc = some i) (hdom : inDomain i = true)
    (h : AllReady page b P (execInstWithSvc noSyscalls i s)) : AllReady page (b + 1) P s := by
  obtain ⟨w, hw, hu, hdw⟩ := hfr.fetch_of_decodedAt hd
  exact Arm64Run.AllReady.inst run hw hu hdw hdom h

end AllReady

/-! ## The simp set of symbolic runs

A store keeps the frame (`Frame.write64_frame`, `Frame.write32_frame`, `Frame.write64_base`), and a
slot reads back its store and not another's; `simp` uses these, with the field lemmas above, to
normalize the states a symbolic run reaches. -/

@[simp] theorem Frame.write64_frame {M m : Memory} {S : BitVec 64} {F c : Nat} {v : BitVec 64}
    (h : Frame M S F m) (hc : c + 8 ≤ F) : Frame M S F (m.write64 (S + BitVec.ofNat 64 c) v) :=
  h.write64 hc v

@[simp] theorem Frame.write32_frame {M m : Memory} {S : BitVec 64} {F c : Nat} {v : BitVec 32}
    (h : Frame M S F m) (hc : c + 4 ≤ F) : Frame M S F (m.write32 (S + BitVec.ofNat 64 c) v) :=
  h.write32 hc v

/-! The slot at offset `0`, whose address the simplifier writes `S`. -/

@[simp] theorem Frame.write64_base {M m : Memory} {S : BitVec 64} {F : Nat} {v : BitVec 64}
    (h : Frame M S F m) (hc : 8 ≤ F) : Frame M S F (m.write64 S v) := by
  simpa using h.write64 (c := 0) hc v

@[simp] theorem read64_write64_base {m : Memory} {S : BitVec 64} {d : Nat} (v : BitVec 64)
    (hd : d + 8 ≤ 2 ^ 64) (h : 8 ≤ d) :
    (m.write64 S v).read64 (S + BitVec.ofNat 64 d) = m.read64 (S + BitVec.ofNat 64 d) := by
  simpa using read64_write64_frame (m := m) (S := S) (c := 0) v (by omega) hd (by omega)

@[simp] theorem read64_base_write64 {m : Memory} {S : BitVec 64} {c : Nat} (v : BitVec 64)
    (hc : c + 8 ≤ 2 ^ 64) (h : 8 ≤ c) :
    (m.write64 (S + BitVec.ofNat 64 c) v).read64 S = m.read64 S := by
  simpa using read64_write64_frame (m := m) (S := S) (d := 0) v hc (by omega) (by omega)

attribute [simp] read64_write64 read32_write32 read64_write64_frame read64_write32_frame
  add_ofNat_add

end Concrete.NativeImage.Arm64Sym
