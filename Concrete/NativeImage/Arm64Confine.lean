import Concrete.NativeImage.Arm64AnyLaunch
import Concrete.NativeImage.ElfSymbols

/-!
# Where an execution can go after the body returns (R-0754, milestone 3, part A, plan step 4c)

`ReturnCheck.returnsCheck` follows the lazy reference run (`Arm64AnyLaunch.lazyState`) to the first
return from `concrete_body` into its call site, and every launch's execution stays related to it
(`Arm64AnyLaunch.Loose`) up to there. After that return the code is the image's dispatch, `write_all`
(whose `write`s have many outcomes) and `_exit`; the reference run cannot follow every outcome. This
file bounds **where** every execution from a state related to the return state can go, with a check
the kernel evaluates on the return state, so that no execution returns from the body again.

**The abstract state** (`Abs`) keeps, in the reference run's addresses, what fixes the control flow
of the code the check accepts: the program counter, the stack pointer, the link register `x30` if
known, the 8-byte slots known to hold a word (`slots`), and the byte ranges stored since the return
(`dirty`). Every other register and byte is unknown.

**What it says of a launch's state** (`Approx C M lo top d A u`): `u` is running at `A.pc`, its stack
pointer is `A.sp - d`, its `x30` is `A.x30` when known, its word at `a - d` is `v` for every known slot
`(a, v)`, its word at `a - d` is `M`'s word at `a` for every 8-byte slot of the window that `M` (the
memory of the return state) stored (`stored`) and no range of `dirty` meets, and its executable words
(`codeWord`) are those of `C`. The check reads the code from `C`, the memory of the lazy reference
state, whose executable words are the return state's (`code_step`): a kernel evaluation reads `C`
directly instead of through the run's chain of stores.

**One step** (`transfer C M A`): the instruction `C` holds at `A.pc`, through the covered forms
(`Arm64Launch.classify`). A branch goes to its target, a conditional branch to either successor, `bl`
also sets `x30`, `ret x30` goes to the known `x30` (refused if unknown, or through another register),
`add`/`sub sp` move the stack pointer, a load into `x30` gives the known word of its slot (or unknown),
any other form that writes `x30` makes it unknown, a store through the stack pointer marks its range
dirty and forgets the slots it meets (a 64-bit store of a known `x30` records its slot), a store
through another register is refused, and `svc` goes to the next instruction (in the vendored model
`write`'s outcomes all continue there; `exit_group` and the others stop). A word that is not fetched,
a UDF word and a word the vendored decoder does not read have no running successor. `step_sound`:
every step of a state `Approx C M lo top d A u` stops or reaches a state `Approx C M lo top d A' u'`
for some `A'` of `transfer C M A`.

**The closure check** (`closed C M body T`): every abstract state of the table `T` (`Table`, the
states grouped by program counter) lies outside `body`'s extent, and each one's transfer is defined
with successors in `T`. `explore` computes `T` by a worklist from the initial state; the check does
not trust it. `confined`: if `closed C M body T`, every state every execution reaches from a state
`Approx C M lo top d A u` with `A` in `T` is stopped or `Approx` of a member of `T`, so a running one's
instruction lies outside the body (`outside_body`).

**From the return state** (`start`): `Arm64AnyLaunch.Loose img lo top d q t` gives
`Approx C q.mem lo top d (start q) t` when `t` is running and `C` has `q`'s executable words
(`approx_start`). `confineCheck_sound`: if `confineCheck C body q` accepts, no running state an
execution reaches from a state related to `q` has its program counter in the body's extent, so no
such execution returns from the body again.

The check does not decide confinement: an image whose later code is confined may be refused (a `ret`
through a link register loaded from a slot the check does not know, a store through a register other
than the stack pointer, more than `confineFuel` visits).
-/

namespace Concrete.NativeImage.Arm64Confine

open Arm64
open Concrete.NativeImage.Arm64Svc Concrete.NativeImage.Arm64Run
open Concrete.NativeImage.Arm64Launch (GReg Base Form classify classify_sound inWin)
open Concrete.NativeImage.Arm64Sym (codeWord read8_write8 perm_write8 readReg64_writeReg64_gpr)

/-! ## The abstract state -/

/-- **What the check knows of a state** (see the module documentation). -/
structure Abs where
  pc : BitVec 64
  sp : BitVec 64
  x30 : Option (BitVec 64)
  dirty : List (BitVec 64 × Nat)
  slots : List (BitVec 64 × BitVec 64)
  deriving Repr

/-- Field-by-field equality of abstract states, as a `Bool` the kernel evaluates directly (the
kernel reduces it much faster than the derived `DecidableEq`). -/
def Abs.same (A B : Abs) : Bool :=
  Nat.beq A.pc.toNat B.pc.toNat && Nat.beq A.sp.toNat B.sp.toNat && A.x30 == B.x30 &&
    A.dirty == B.dirty && A.slots == B.slots

theorem Abs.eq_of_same {A B : Abs} (h : A.same B = true) : A = B := by
  obtain ⟨pc, sp, x30, dirty, slots⟩ := A
  obtain ⟨pc', sp', x30', dirty', slots'⟩ := B
  simp only [Abs.same, Bool.and_eq_true, beq_iff_eq] at h
  obtain ⟨⟨⟨⟨hpc, hsp⟩, rfl⟩, rfl⟩, rfl⟩ := h
  rw [BitVec.eq_of_toNat_eq (Nat.eq_of_beq_eq_true hpc),
    BitVec.eq_of_toNat_eq (Nat.eq_of_beq_eq_true hsp)]

/-- **A set of abstract states, grouped by program counter** (so a membership test compares the
states at one program counter only). -/
abbrev Table := List (Nat × List Abs)

/-- The states the table holds. -/
def Table.states (T : Table) : List Abs := T.flatMap (·.2)

/-- The states the table holds at the program counter `pc`. -/
def Table.at : Table → Nat → List Abs
  | [], _ => []
  | (p, l) :: T, pc => if Nat.beq p pc then l else Table.at T pc

/-- `A` is a member of the table, by `Abs.same`. -/
def Table.memb (T : Table) (A : Abs) : Bool := (T.at A.pc.toNat).any A.same

/-- The table with `A` added. -/
def Table.insert : Table → Abs → Table
  | [], A => [(A.pc.toNat, [A])]
  | (p, l) :: T, A => if Nat.beq p A.pc.toNat then (p, A :: l) :: T else (p, l) :: Table.insert T A

theorem Table.mem_at : ∀ {T : Table} {pc : Nat} {A : Abs}, A ∈ T.at pc → A ∈ T.states
  | [], _, _, h => by cases h
  | (p, l) :: T, pc, A, h => by
    unfold Table.at at h
    simp only [Table.states, List.flatMap_cons, List.mem_append] at h ⊢
    split at h
    · exact .inl h
    · exact .inr (Table.mem_at h)

theorem Table.mem_of_memb {T : Table} {A : Abs} (h : T.memb A = true) : A ∈ T.states := by
  obtain ⟨B, hB, e⟩ := List.any_eq_true.mp h
  exact Abs.eq_of_same e ▸ Table.mem_at hB

/-- `[a, a + m)` and `[b, b + n)` share no address (modulo `2^64`). -/
def apart (a : BitVec 64) (m : Nat) (b : BitVec 64) (n : Nat) : Bool :=
  (List.range m).all fun i => (List.range n).all fun j => a + BitVec.ofNat 64 i != b + BitVec.ofNat 64 j

/-- The 8 bytes at `a` lie in the window and `M` stored each of them (not `lazyFree`). -/
def stored (M : Memory) (lo top : Nat) (a : BitVec 64) : Bool :=
  (List.range 8).all fun i => inWin lo top (a + BitVec.ofNat 64 i) && !M.isLazyFree (a + BitVec.ofNat 64 i)

/-- The word known at the slot `a`: a recorded slot, or `M`'s word at a stored slot no dirty range
meets. -/
def known (M : Memory) (lo top : Nat) (A : Abs) (a : BitVec 64) : Option (BitVec 64) :=
  match A.slots.lookup a with
  | some v => some v
  | none =>
    if stored M lo top a && A.dirty.all (fun r => apart a 8 r.1 r.2) then some (M.read64 a) else none

/-- Insert into a list kept sorted by address, without duplicates. -/
def insertRange (r : BitVec 64 × Nat) : List (BitVec 64 × Nat) → List (BitVec 64 × Nat)
  | [] => [r]
  | x :: xs =>
    if x = r then x :: xs
    else if r.1.toNat < x.1.toNat ∨ (r.1 = x.1 ∧ r.2 < x.2) then r :: x :: xs
    else x :: insertRange r xs

/-- Insert a slot into a list kept sorted by address. -/
def insertSlot (s : BitVec 64 × BitVec 64) : List (BitVec 64 × BitVec 64) → List (BitVec 64 × BitVec 64)
  | [] => [s]
  | x :: xs => if s.1.toNat ≤ x.1.toNat then s :: x :: xs else x :: insertSlot s xs

theorem insertRange_mem {r y : BitVec 64 × Nat} :
    ∀ {l : List (BitVec 64 × Nat)}, (y = r ∨ y ∈ l) → y ∈ insertRange r l
  | [], h => by
    simp only [insertRange, List.mem_singleton]
    rcases h with e | e
    · exact e
    · cases e
  | x :: xs, h => by
    unfold insertRange
    split
    · next e =>
      rcases h with h | h
      · rw [h, ← e]; exact List.mem_cons_self
      · exact h
    · split
      · rcases h with h | h
        · rw [h]; exact List.mem_cons_self
        · exact List.mem_cons_of_mem _ h
      · rcases h with h | h
        · exact List.mem_cons_of_mem _ (insertRange_mem (.inl h))
        · rcases List.mem_cons.mp h with e | e
          · rw [e]; exact List.mem_cons_self
          · exact List.mem_cons_of_mem _ (insertRange_mem (.inr e))

theorem mem_insertSlot {s x : BitVec 64 × BitVec 64} :
    ∀ {l : List (BitVec 64 × BitVec 64)}, x ∈ insertSlot s l → x = s ∨ x ∈ l
  | [], h => by simp only [insertSlot, List.mem_singleton] at h; exact .inl h
  | y :: ys, h => by
    unfold insertSlot at h
    split at h
    · rcases List.mem_cons.mp h with e | e
      · exact .inl e
      · exact .inr e
    · rcases List.mem_cons.mp h with e | e
      · exact .inr (e ▸ List.mem_cons_self)
      · rcases mem_insertSlot e with e' | e'
        · exact .inl e'
        · exact .inr (List.mem_cons_of_mem _ e')

/-- A store of `n` bytes at `b`: the range is dirty, and the slots it meets are forgotten. -/
def storeAt (A : Abs) (b : BitVec 64) (n : Nat) : Abs :=
  { A with dirty := insertRange (b, n) A.dirty, slots := A.slots.filter fun s => apart s.1 8 b n }

/-- The next instruction. -/
def adv (A : Abs) : Abs := { A with pc := A.pc + 4#64 }

/-- The amount `add`/`sub sp, sp, #imm` adds or subtracts. -/
def spImm (imm : BitVec 12) (sh : Bool) : BitVec 64 :=
  if sh then imm.zeroExtend 64 <<< 12 else imm.zeroExtend 64

/-- The register a data-processing form writes, if the form is one. -/
def dest : Form → Option GReg
  | .adr _ rd _ | .addSubImm _ _ rd .. | .logicalImm _ _ rd .. | .moveWide _ _ rd .. |
    .logicalShift _ _ rd .. | .addSubShift _ _ rd .. | .addSubExt _ _ rd .. |
    .condSelect _ _ rd .. => some rd
  | _ => none

/-- The link register as a form's register operand. -/
def lr : GReg := .gpr 30#5

/-- **One step of the abstract state**, by the form at its program counter (see the module
documentation); `none` refuses. -/
def transferForm (M : Memory) (lo top : Nat) (A : Abs) : Form → Option (List Abs)
  | .b off => some [{ A with pc := A.pc + off }]
  | .bl off => some [{ A with pc := A.pc + off, x30 := some (A.pc + 4#64) }]
  | .bCond _ off | .cbz _ _ _ off | .tbz _ _ _ _ off => some [adv A, { A with pc := A.pc + off }]
  | .ret rn => if rn = lr then A.x30.map fun v => [{ A with pc := v }] else none
  | .spAdd imm sh => some [{ adv A with sp := A.sp + spImm imm sh }]
  | .spSub imm sh => some [{ adv A with sp := A.sp - spImm imm sh }]
  | .ldr w sz sg rt base off =>
    some [{ adv A with x30 :=
      if rt = lr then
        if base = .sp ∧ w = .W64 ∧ sz = .X64 ∧ sg = false then known M lo top A (A.sp + off) else none
      else A.x30 }]
  | .str sz rt .sp off =>
    let A' := storeAt A (A.sp + off) sz.bytes
    some [{ adv A' with slots :=
      if rt = lr ∧ sz = .X64 then
        match A.x30 with
        | some v => insertSlot (A.sp + off, v) A'.slots
        | none => A'.slots
      else A'.slots }]
  | .str _ _ (.reg _) _ => none
  | .svc => some [adv A]
  | f => some [{ adv A with x30 := if dest f = some lr then none else A.x30 }]

/-- **One step of the abstract state**: the instruction `C` holds at `A.pc` (`C` the memory whose
executable words a launch's are). A word not fetched, a
UDF word and a word the decoder does not read have no running successor; an uncovered instruction is
refused. -/
def transfer (C M : Memory) (lo top : Nat) (A : Abs) : Option (List Abs) :=
  match codeWord C A.pc with
  | none => some []
  | some w =>
    if udfWord w then some []
    else
      match Arm64.decode w with
      | none => some []
      | some i =>
        match classify i with
        | some f => transferForm M lo top A f
        | none => none

/-- The address lies in the symbol's extent. -/
def inBody (body : ElfSymbols.Symbol) (a : BitVec 64) : Bool :=
  decide (body.value ≤ a.toNat ∧ a.toNat < body.value + body.size)

/-- **The closure check**: every abstract state of the table lies outside `body`, and its transfer is
defined with every successor in the table. -/
def closed (C M : Memory) (lo top : Nat) (body : ElfSymbols.Symbol) (T : Table) : Bool :=
  T.states.all fun A => !inBody body A.pc &&
    match transfer C M lo top A with
    | some succs => succs.all T.memb
    | none => false

/-- **The worklist** that computes a candidate for `closed` (at most `fuel` visits; `closed` does
not trust it). The test `A.same A` (always true) makes a kernel evaluation reduce every field of each
state when the state is visited: the kernel evaluates lazily, and a field left unreduced would be
reduced later through the whole chain of states it was built from. -/
def explore (C M : Memory) (lo top : Nat) (body : ElfSymbols.Symbol) :
    Nat → List Abs → Table → Option Table
  | 0, _, _ => none
  | _ + 1, [], seen => some seen
  | fuel + 1, A :: work, seen =>
    if !A.same A then none
    else if seen.memb A then explore C M lo top body fuel work seen
    else if inBody body A.pc then none
    else
      match transfer C M lo top A with
      | some succs => explore C M lo top body fuel (succs ++ work) (seen.insert A)
      | none => none

/-- The abstract state of the reference return state `q`: everything but `x30` and the stack
pointer unknown, nothing dirty. -/
def start (q : State) : Abs :=
  ⟨q.pc, q.sp, some (q.readReg64 (.gpr 30#5)), [], []⟩

/-- The visits `confineCheck` allows the worklist. -/
def confineFuel : Nat := 20000

/-- **The confinement check** at the return state `q`, with the code read from `C`: the worklist's
set contains `start q` and is closed. -/
def confineCheck (C : Memory) (lo top : Nat) (body : ElfSymbols.Symbol) (q : State) : Bool :=
  match explore C q.mem lo top body confineFuel [start q] [] with
  | some T => T.memb (start q) && closed C q.mem lo top body T
  | none => false


/-! ## Memory -/

section Memory

theorem read8_writeSized_ne (m : Memory) (sz : MemWidth) (b v y : BitVec 64)
    (h : ∀ j < sz.bytes, y ≠ b + BitVec.ofNat 64 j) : (m.writeSized sz b v).read8 y = m.read8 y := by
  have h0 := h 0 (by cases sz <;> decide)
  rw [show BitVec.ofNat 64 0 = 0#64 from rfl, BitVec.add_zero] at h0
  cases sz with
  | B8 => simp only [Memory.writeSized, read8_write8, h0, ↓reduceIte]
  | H16 =>
    have h1 := h 1 (by decide)
    simp only [Memory.writeSized, Memory.write16, read8_write8]
    simp [h0, h1]
  | W32 =>
    have h1 := h 1 (by decide); have h2 := h 2 (by decide); have h3 := h 3 (by decide)
    simp only [Memory.writeSized, Memory.write32, read8_write8]
    simp [h0, h1, h2, h3]
  | X64 =>
    have h1 := h 1 (by decide); have h2 := h 2 (by decide); have h3 := h 3 (by decide)
    have h4 := h 4 (by decide); have h5 := h 5 (by decide); have h6 := h 6 (by decide)
    have h7 := h 7 (by decide)
    simp only [Memory.writeSized, Memory.write64, read8_write8]
    simp [h0, h1, h2, h3, h4, h5, h6, h7]

/-- **A store apart from a word keeps the word.** -/
theorem read64_writeSized_apart (m : Memory) (sz : MemWidth) (b v x : BitVec 64)
    (h : ∀ i < 8, ∀ j < sz.bytes, x + BitVec.ofNat 64 i ≠ b + BitVec.ofNat 64 j) :
    (m.writeSized sz b v).read64 x = m.read64 x := by
  have e : ∀ i < 8, (m.writeSized sz b v).read8 (x + BitVec.ofNat 64 i) = m.read8 (x + BitVec.ofNat 64 i) :=
    fun i hi => read8_writeSized_ne m sz b v _ (h i hi)
  unfold Memory.read64
  rw [show (0#64 : BitVec 64) = BitVec.ofNat 64 0 from rfl, show (1#64 : BitVec 64) = BitVec.ofNat 64 1 from rfl,
    show (2#64 : BitVec 64) = BitVec.ofNat 64 2 from rfl, show (3#64 : BitVec 64) = BitVec.ofNat 64 3 from rfl,
    show (4#64 : BitVec 64) = BitVec.ofNat 64 4 from rfl, show (5#64 : BitVec 64) = BitVec.ofNat 64 5 from rfl,
    show (6#64 : BitVec 64) = BitVec.ofNat 64 6 from rfl, show (7#64 : BitVec 64) = BitVec.ofNat 64 7 from rfl,
    e 0 (by decide), e 1 (by decide), e 2 (by decide), e 3 (by decide), e 4 (by decide), e 5 (by decide),
    e 6 (by decide), e 7 (by decide)]

theorem apart_spec {a b : BitVec 64} {m n : Nat} (h : apart a m b n = true) :
    ∀ i < m, ∀ j < n, a + BitVec.ofNat 64 i ≠ b + BitVec.ofNat 64 j := by
  intro i hi j hj e
  simp only [apart, List.all_eq_true, List.mem_range, bne_iff_ne, ne_eq] at h
  exact h i hi j hj e

/-- `apart` in the reference's addresses is `apart` at the shifted addresses. -/
theorem apart_shift {a b : BitVec 64} {m n d : Nat} (h : apart a m b n = true) :
    ∀ i < m, ∀ j < n, a - BitVec.ofNat 64 d + BitVec.ofNat 64 i ≠ b - BitVec.ofNat 64 d + BitVec.ofNat 64 j := by
  intro i hi j hj e
  apply apart_spec h i hi j hj
  rw [BitVec.sub_add_comm, BitVec.sub_add_comm] at e
  have := congrArg (· + BitVec.ofNat 64 d) e
  simpa only [BitVec.sub_add_cancel] using this

/-- **A store the memory accepts keeps every executable word**: it writes only bytes that are not
executable, and keeps every permission. -/
theorem codeWord_writeSized {m : Memory} {sz : MemWidth} {b v : BitVec 64}
    (hw : m.canWrite b sz.bytes = true) (a : BitVec 64) :
    codeWord (m.writeSized sz b v) a = codeWord m a := by
  have hperm : ∀ y, (m.writeSized sz b v).perm y = m.perm y := by
    intro y
    cases sz <;> simp only [Memory.writeSized, Memory.write16, Memory.write32, Memory.write64, perm_write8]
  have hx : ∀ y n, (m.writeSized sz b v).allPerm (·.x) y n = m.allPerm (·.x) y n := by
    intro y n
    induction n generalizing y with
    | zero => rfl
    | succ n ih => simp only [Memory.allPerm, ih, hperm]
  unfold codeWord
  have hce : (m.writeSized sz b v).canExec a 4 = m.canExec a 4 := hx a 4
  rw [hce]
  split
  · next hc =>
    have hall := (Arm64Sym.allPerm_iff m _ a 4).mp hc.2
    have hwall := (Arm64Sym.allPerm_iff m _ b sz.bytes).mp hw
    have e : ∀ c < 4, (m.writeSized sz b v).read8 (a + BitVec.ofNat 64 c) = m.read8 (a + BitVec.ofNat 64 c) := by
      intro c hc'
      refine read8_writeSized_ne m sz b v _ fun j hj e => ?_
      have h1 := hall c hc'
      have h2 := hwall j hj
      rw [← e] at h2
      simp only [h1, Bool.not_true, Bool.and_false, Bool.false_eq_true] at h2
    simp only [Memory.read32]
    rw [show (0#64 : BitVec 64) = BitVec.ofNat 64 0 from rfl, show (1#64 : BitVec 64) = BitVec.ofNat 64 1 from rfl,
      show (2#64 : BitVec 64) = BitVec.ofNat 64 2 from rfl, show (3#64 : BitVec 64) = BitVec.ofNat 64 3 from rfl,
      e 0 (by decide), e 1 (by decide), e 2 (by decide), e 3 (by decide)]
  · rfl

end Memory

/-! ## What the abstract state says of a launch's state -/

/-- **A launch's state the abstract state describes** (see the module documentation). -/
structure Approx (C M : Memory) (lo top d : Nat) (A : Abs) (u : State) : Prop where
  run : u.status = .Running
  pc : u.pc = A.pc
  sp : u.sp = A.sp - BitVec.ofNat 64 d
  x30 : ∀ v, A.x30 = some v → u.readReg64 (.gpr 30#5) = v
  slots : ∀ a v, (a, v) ∈ A.slots → u.mem.read64 (a - BitVec.ofNat 64 d) = v
  base : ∀ a, stored M lo top a = true → A.dirty.all (fun r => apart a 8 r.1 r.2) = true →
    u.mem.read64 (a - BitVec.ofNat 64 d) = M.read64 a
  code : ∀ a, codeWord u.mem a = codeWord C a


theorem mem_of_lookup {a v : BitVec 64} :
    ∀ {l : List (BitVec 64 × BitVec 64)}, l.lookup a = some v → (a, v) ∈ l
  | [], h => by cases h
  | (b, w) :: l, h => by
    rw [List.lookup_cons] at h
    rcases Bool.eq_false_or_eq_true (a == b) with e | e <;> rw [e] at h
    · cases h
      rw [beq_iff_eq] at e
      rw [e]; exact List.mem_cons_self
    · exact List.mem_cons_of_mem _ (mem_of_lookup h)

namespace Approx

variable {C M : Memory} {lo top d : Nat} {A : Abs} {u : State}

/-- A successor with the same memory, dirty ranges and slots. -/
theorem keep (hA : Approx C M lo top d A u) {A' : Abs} {u' : State} (run : u'.status = .Running)
    (pc : u'.pc = A'.pc) (sp : u'.sp = A'.sp - BitVec.ofNat 64 d)
    (x30 : ∀ v, A'.x30 = some v → u'.readReg64 (.gpr 30#5) = v) (mem : u'.mem = u.mem)
    (dirty : A'.dirty = A.dirty) (slots : A'.slots = A.slots) : Approx C M lo top d A' u' where
  run := run
  pc := pc
  sp := sp
  x30 := x30
  slots a v h := by rw [mem]; exact hA.slots a v (slots ▸ h)
  base a hs hd := by rw [mem]; exact hA.base a hs (dirty ▸ hd)
  code a := by rw [mem]; exact hA.code a

theorem fetch_eq (hA : Approx C M lo top d A u) : fetch u = codeWord C A.pc := by
  rw [Arm64Sym.fetch_eq_codeWord, hA.code, hA.pc]

/-- The word the abstract state knows at a slot is the launch's word at the shifted slot. -/
theorem known_eq (hA : Approx C M lo top d A u) {a v : BitVec 64} (h : known M lo top A a = some v) :
    u.mem.read64 (a - BitVec.ofNat 64 d) = v := by
  unfold known at h
  split at h
  · next v' hl =>
    cases h
    exact hA.slots a _ (mem_of_lookup hl)
  · split at h
    · next hc =>
      cases h
      rw [Bool.and_eq_true] at hc
      exact hA.base a hc.1 hc.2
    · cases h

end Approx

theorem readReg64_x30_writeReg64 (s : State) (r : GReg) (v : BitVec 64) (hr : r ≠ lr) :
    (s.writeReg64 r.toReg v).readReg64 (.gpr 30#5) = s.readReg64 (.gpr 30#5) := by
  cases r with
  | gpr i =>
    simp only [GReg.toReg, readReg64_writeReg64_gpr]
    have : (30#5 : BitVec 5) ≠ i := fun e => hr (by rw [← e]; rfl)
    simp [this]
  | xzr => rfl

/-- **A data-processing form** goes to the next instruction and keeps `x30` unless it writes it. -/
theorem exec_data {h : State → State} {f : Form} {r : GReg} (hd : dest f = some r) (s : State) :
    (execInstWithSvc h f.toInstr s).pc = s.pc + 4#64 ∧
      (r ≠ lr → (execInstWithSvc h f.toInstr s).readReg64 (.gpr 30#5) = s.readReg64 (.gpr 30#5)) := by
  cases f <;> simp only [dest, reduceCtorEq, Option.some.injEq] at hd <;> subst hd
  all_goals simp only [Form.toInstr, execInstWithSvc, execAddSubImm, execLogicalImm, execMoveWide,
    execLogicalShift, execAddSubShift, execAddSubExt, execCondSelect, State.writeReg]
  all_goals refine ⟨?_, fun hr => ?_⟩
  all_goals (repeat' split) <;> first
    | rfl
    | (simp only [Arm64Sym.readReg64_advancePC, Arm64Sym.readReg64_setPState]
       exact readReg64_x30_writeReg64 _ _ _ hr)

/-- A data-processing form keeps the stack pointer and the memory. -/
theorem exec_data_sm {h : State → State} {f : Form} {r : GReg} (hd : dest f = some r) (s : State) :
    (execInstWithSvc h f.toInstr s).sp = s.sp ∧ (execInstWithSvc h f.toInstr s).mem = s.mem := by
  have hp : f.pure = true := by cases f <;> simp_all [dest, Form.pure]
  have e0 := Arm64Launch.pure_comm (h := h) hp s.sp s.mem s
  rw [Arm64Launch.withSM_self] at e0
  rw [e0]
  exact ⟨rfl, rfl⟩

/-- **A conditional branch** goes to its target or to the next instruction. -/
theorem exec_cond {h : State → State} {f : Form} {off : BitVec 64}
    (hf : (∃ c, f = .bCond c off) ∨ (∃ w nz rt, f = .cbz w nz rt off) ∨
      (∃ w nz rt bit, f = .tbz w nz rt bit off)) (s : State) :
    execInstWithSvc h f.toInstr s = s.setPC (s.pc + off) ∨ execInstWithSvc h f.toInstr s = s.advancePC := by
  rcases hf with ⟨c, rfl⟩ | ⟨w, nz, rt, rfl⟩ | ⟨w, nz, rt, bit, rfl⟩ <;>
    simp only [Form.toInstr, execInstWithSvc] <;> (repeat' split) <;> simp

section Step

variable {C M : Memory} {lo top d : Nat} {A : Abs} {u : State}

/-- A load keeps the relation, `x30` taking the word the abstract state knows at its slot. -/
theorem ldr_sound (hA : Approx C M lo top d A u) {h : State → State} {w : RegWidth} {sz : MemWidth}
    {sg : Bool} {rt : GReg} {base : Base} {off : BitVec 64}
    (run : (execInstWithSvc h (Form.ldr w sz sg rt base off).toInstr u).status = .Running) :
    Approx C M lo top d { adv A with x30 :=
      if rt = lr then
        if base = .sp ∧ w = .W64 ∧ sz = .X64 ∧ sg = false then known M lo top A (A.sp + off) else none
      else A.x30 } (execInstWithSvc h (Form.ldr w sz sg rt base off).toInstr u) := by
  simp only [Form.toInstr, execInstWithSvc, execLdr, evalAddrMode] at run ⊢
  split at run
  · simp at run
  · next hal =>
    simp only [hal, Bool.false_eq_true, ↓reduceIte] at run ⊢
    by_cases hr : u.mem.canRead (u.readReg64 base.toReg + off) sz.bytes = true
    · simp only [hr, Bool.not_true, Bool.false_eq_true, ↓reduceIte] at run ⊢
      refine hA.keep run ?_ ?_ ?_ rfl rfl rfl
      · simp only [Arm64Sym.pc_advancePC, State.writeReg, Arm64Sym.pc_writeReg64, hA.pc]; rfl
      · rw [show (adv A).sp = A.sp from rfl, ← hA.sp]; cases rt <;> rfl
      · intro v hv
        simp only [Arm64Sym.readReg64_advancePC, State.writeReg]
        by_cases hl : rt = lr
        · subst hl
          simp only [↓reduceIte] at hv
          split at hv
          · next hc =>
            obtain ⟨rfl, rfl, rfl, rfl⟩ := hc
            have e := hA.known_eq hv
            simp only [lr, GReg.toReg, readReg64_writeReg64_gpr, Memory.readSized, Base.toReg]
            simp only [Arm64Sym.readReg64_sp, hA.sp] at e ⊢
            rw [← e, BitVec.sub_add_comm]
            simp
          · cases hv
        · simp only [hl, ↓reduceIte] at hv
          rw [readReg64_x30_writeReg64 _ _ _ hl]
          exact hA.x30 v hv
    · simp only [hr, Bool.not_false, ↓reduceIte] at run
      simp at run

/-- A store through the stack pointer that the launch's memory accepts keeps the relation, with its
range dirty, the slots it meets forgotten, and the slot of a stored known `x30` recorded. -/
theorem str_sound (hA : Approx C M lo top d A u) {h : State → State} {sz : MemWidth} {rt : GReg}
    {off : BitVec 64}
    (run : (execInstWithSvc h (Form.str sz rt .sp off).toInstr u).status = .Running) :
    Approx C M lo top d (let A' := storeAt A (A.sp + off) sz.bytes
      { adv A' with slots :=
        if rt = lr ∧ sz = .X64 then
          match A.x30 with
          | some v => insertSlot (A.sp + off, v) A'.slots
          | none => A'.slots
        else A'.slots }) (execInstWithSvc h (Form.str sz rt .sp off).toInstr u) := by
  simp only [Form.toInstr, execInstWithSvc, execStr, evalAddrMode, Base.toReg,
    Arm64Sym.readReg64_sp] at run ⊢
  split at run
  · simp at run
  · next hal =>
    simp only [hal, Bool.false_eq_true, ↓reduceIte] at run ⊢
    by_cases hw : u.mem.canWrite (u.sp + off) sz.bytes = true
    · simp only [hw, Bool.not_true, Bool.false_eq_true, ↓reduceIte] at run ⊢
      have ea : u.sp + off = A.sp + off - BitVec.ofNat 64 d := by rw [hA.sp, BitVec.sub_add_comm]
      have keepW : ∀ a, apart a 8 (A.sp + off) sz.bytes = true →
          (u.mem.writeSized sz (u.sp + off) (u.readReg64 rt.toReg)).read64 (a - BitVec.ofNat 64 d) =
            u.mem.read64 (a - BitVec.ofNat 64 d) := by
        intro a ha
        rw [ea]
        exact read64_writeSized_apart _ _ _ _ _ (apart_shift ha)
      refine ⟨run, by simp [hA.pc, adv, storeAt], by simp [hA.sp, adv, storeAt],
        fun v hv => by simpa using hA.x30 v hv, fun a v hv => ?_, fun a hs hd => ?_, fun a => ?_⟩
      · simp only [storeAt] at hv
        have hold : ∀ a v, (a, v) ∈ A.slots.filter (fun s => apart s.1 8 (A.sp + off) sz.bytes) →
            (u.mem.writeSized sz (u.sp + off) (u.readReg64 rt.toReg)).read64 (a - BitVec.ofNat 64 d) = v := by
          intro a v hm
          rw [List.mem_filter] at hm
          rw [keepW a hm.2]
          exact hA.slots a v hm.1
        simp only [Arm64Sym.mem_advancePC, Arm64Sym.mem_setMem]
        split at hv
        · next hc =>
          obtain ⟨rfl, rfl⟩ := hc
          split at hv
          · next v' hx =>
            rcases mem_insertSlot hv with e | e
            · simp only [Prod.mk.injEq] at e
              obtain ⟨rfl, rfl⟩ := e
              rw [← ea]
              simp only [Memory.writeSized, Arm64Sym.read64_write64, lr, GReg.toReg]
              exact hA.x30 _ hx
            · exact hold a v e
          · exact hold a v hv
        · exact hold a v hv
      · simp only [adv, storeAt] at hd
        have hd' : ∀ r ∈ insertRange (A.sp + off, sz.bytes) A.dirty, apart a 8 r.1 r.2 = true :=
          fun r hr => List.all_eq_true.mp hd r hr
        simp only [Arm64Sym.mem_advancePC, Arm64Sym.mem_setMem]
        rw [keepW a (hd' _ (insertRange_mem (.inl rfl)))]
        exact hA.base a hs (List.all_eq_true.mpr fun r hr => hd' r (insertRange_mem (.inr hr)))
      · simp only [Arm64Sym.mem_advancePC, Arm64Sym.mem_setMem]
        rw [codeWord_writeSized hw]
        exact hA.code a
    · simp only [hw, Bool.not_false, ↓reduceIte] at run
      simp at run

/-- A data-processing form keeps the relation, `x30` unknown if the form writes it. -/
theorem data_sound (hA : Approx C M lo top d A u) {h : State → State} {f : Form} {r : GReg}
    (hd : dest f = some r) (run : (execInstWithSvc h f.toInstr u).status = .Running) :
    Approx C M lo top d { adv A with x30 := if dest f = some lr then none else A.x30 }
      (execInstWithSvc h f.toInstr u) := by
  obtain ⟨hpc, hx⟩ := exec_data (h := h) hd u
  obtain ⟨hsp, hm⟩ := exec_data_sm (h := h) hd u
  refine hA.keep run (by rw [hpc, hA.pc]; rfl) (by rw [hsp, hA.sp]; rfl) (fun v hv => ?_) hm rfl rfl
  rw [hd] at hv
  by_cases hr : r = lr
  · subst hr; simp at hv
  · simp only [Option.some.injEq, hr, ↓reduceIte] at hv
    rw [hx hr]; exact hA.x30 v hv

/-- **One step**: every step of a state the abstract state describes stops, or reaches a state a
successor the transfer gives describes. -/
theorem step_sound {page : Nat} (hA : Approx C M lo top d A u) {succs : List Abs}
    (ht : transfer C M lo top A = some succs) {u' : State} (hs : Step page u u') :
    u'.status ≠ .Running ∨ ∃ A' ∈ succs, Approx C M lo top d A' u' := by
  by_cases run : u'.status = .Running
  case neg => exact .inl run
  refine .inr ?_
  have hf := hA.fetch_eq
  cases hs with
  | svc _ hf' hu hd hsvc =>
    rw [hf] at hf'
    have e : transferForm M lo top A .svc = some [adv A] := rfl
    simp only [transfer, hf', hu, Bool.false_eq_true, ↓reduceIte, hd,
      show classify svc0 = some .svc from rfl, e, Option.some.injEq] at ht
    subst ht
    cases hsvc with
    | write hc o ho bytes hn hdel =>
      refine ⟨adv A, List.mem_singleton_self _, hA.keep run ?_ ?_ (fun v hv => ?_) rfl rfl rfl⟩
      · simp only [afterWrite, Arm64Sym.pc_advancePC, Arm64Sym.pc_writeReg64, Arm64Sym.pc_appendTrace,
          hA.pc]; rfl
      · simp only [afterWrite, Arm64Sym.sp_advancePC, Reg.x0, Arm64Sym.sp_writeReg64_gpr,
          Arm64Sym.sp_appendTrace, hA.sp]; rfl
      · simp only [afterWrite, Arm64Sym.readReg64_advancePC]
        rw [show Reg.x0 = (GReg.gpr 0#5).toReg from rfl, readReg64_x30_writeReg64 _ _ _ (by decide)]
        simp only [Arm64Sym.readReg64_appendTrace]
        exact hA.x30 v hv
    | sigpipe => exact absurd run (by simp [killedAfter, sigpipeStatus])
    | exitGroup => exact absurd run (by simp)
    | refuse => exact absurd run (by simp [noSyscalls])
  | inst _ hf' hu hd hdom =>
    rw [hf] at hf'
    simp only [transfer, hf', hu, Bool.false_eq_true, ↓reduceIte, hd] at ht
    split at ht
    · next f hc =>
      have hi := classify_sound hc
      subst hi
      have data : ∀ r, dest f = some r →
          transferForm M lo top A f = some [{ adv A with x30 := if dest f = some lr then none else A.x30 }] →
          ∃ A' ∈ succs, Approx C M lo top d A' (execInstWithSvc noSyscalls f.toInstr u) := by
        intro r hdst e
        rw [e, Option.some.injEq] at ht
        subst ht
        exact ⟨_, List.mem_singleton_self _, data_sound hA hdst run⟩
      have one : ∀ A', transferForm M lo top A f = some [A'] →
          Approx C M lo top d A' (execInstWithSvc noSyscalls f.toInstr u) →
          ∃ A' ∈ succs, Approx C M lo top d A' (execInstWithSvc noSyscalls f.toInstr u) := by
        intro A' e h
        rw [e, Option.some.injEq] at ht
        subst ht
        exact ⟨_, List.mem_singleton_self _, h⟩
      have cond : ∀ off, ((∃ c, f = .bCond c off) ∨ (∃ w nz rt, f = .cbz w nz rt off) ∨
            (∃ w nz rt bit, f = .tbz w nz rt bit off)) →
          transferForm M lo top A f = some [adv A, { A with pc := A.pc + off }] →
          ∃ A' ∈ succs, Approx C M lo top d A' (execInstWithSvc noSyscalls f.toInstr u) := by
        intro off hform e
        rw [e, Option.some.injEq] at ht
        subst ht
        rcases exec_cond (h := noSyscalls) hform u with e' | e' <;> rw [e'] at run ⊢
        · exact ⟨_, List.mem_cons_of_mem _ (List.mem_singleton_self _),
            hA.keep run (by simp [hA.pc]) (by simp [hA.sp]) (fun v hv => by simpa using hA.x30 v hv) rfl rfl rfl⟩
        · exact ⟨_, List.mem_cons_self,
            hA.keep run (by simp [hA.pc, adv]) (by simp [hA.sp, adv]) (fun v hv => by simpa using hA.x30 v hv)
              rfl rfl rfl⟩
      cases f with
      | adr p rd off => exact data rd rfl rfl
      | addSubImm w op rd rn imm sh => exact data rd rfl rfl
      | logicalImm w op rd rn mask => exact data rd rfl rfl
      | moveWide w op rd imm hw => exact data rd rfl rfl
      | logicalShift w op rd rn rm st a => exact data rd rfl rfl
      | addSubShift w op rd rn rm st a => exact data rd rfl rfl
      | addSubExt w op rd rn rm e a => exact data rd rfl rfl
      | condSelect w op rd rn rm c => exact data rd rfl rfl
      | spAdd imm sh =>
        refine one _ rfl ?_
        rw [Arm64Launch.exec_spAdd] at run ⊢
        refine hA.keep run (by simp [hA.pc, adv]) ?_ (fun v hv => by simpa using hA.x30 v hv) rfl rfl rfl
        simp only [Arm64Sym.sp_advancePC, Arm64Sym.sp_writeReg64_sp, hA.sp, spImm]
        rw [BitVec.sub_add_comm]
      | spSub imm sh =>
        refine one _ rfl ?_
        rw [Arm64Launch.exec_spSub] at run ⊢
        refine hA.keep run (by simp [hA.pc, adv]) ?_ (fun v hv => by simpa using hA.x30 v hv) rfl rfl rfl
        simp only [Arm64Sym.sp_advancePC, Arm64Sym.sp_writeReg64_sp, hA.sp, spImm]
        bv_omega
      | b off =>
        refine one _ rfl ?_
        exact hA.keep run (by simp [Form.toInstr, Arm64Sym.exec_b, hA.pc])
          (by simp [Form.toInstr, Arm64Sym.exec_b, hA.sp])
          (fun v hv => by simpa [Form.toInstr, Arm64Sym.exec_b] using hA.x30 v hv) rfl rfl rfl
      | bl off =>
        refine one _ rfl ?_
        exact hA.keep run (by simp [Form.toInstr, Arm64Sym.exec_bl, hA.pc])
          (by simp [Form.toInstr, Arm64Sym.exec_bl, hA.sp])
          (fun v hv => by simp only [Option.some.injEq] at hv; subst hv; simp [Form.toInstr, Arm64Sym.exec_bl, hA.pc])
          rfl rfl rfl
      | bCond c off => exact cond off (.inl ⟨c, rfl⟩) rfl
      | cbz w nz rt off => exact cond off (.inr (.inl ⟨w, nz, rt, rfl⟩)) rfl
      | tbz w nz rt bit off => exact cond off (.inr (.inr ⟨w, nz, rt, bit, rfl⟩)) rfl
      | nop =>
        refine one _ rfl ?_
        exact hA.keep run (by simp [Form.toInstr, execInstWithSvc, hA.pc, adv]) (by simp [Form.toInstr, execInstWithSvc, hA.sp, adv])
          (fun v hv => by simpa [Form.toInstr, execInstWithSvc, dest] using hA.x30 v hv) rfl rfl rfl
      | ret rn =>
        have e : transferForm M lo top A (.ret rn) =
            if rn = lr then A.x30.map fun v => [{ A with pc := v }] else none := rfl
        rw [e] at ht
        split at ht
        · next hl =>
          subst hl
          cases hx : A.x30 with
          | none => rw [hx] at ht; cases ht
          | some v =>
            rw [hx] at ht
            simp only [Option.map_some, Option.some.injEq] at ht
            subst ht
            refine ⟨_, List.mem_singleton_self _, hA.keep run ?_ (by simp [Form.toInstr, lr, GReg.toReg,
              Arm64Sym.exec_ret, hA.sp]) (fun v' hv' => ?_) rfl rfl rfl⟩
            · simp only [Form.toInstr, lr, GReg.toReg, Arm64Sym.exec_ret, Arm64Sym.pc_setPC]
              exact hA.x30 v hx
            · have e' : v = v' := by simpa using hv'
              subst e'
              simpa [Form.toInstr, lr, GReg.toReg, Arm64Sym.exec_ret] using hA.x30 v hx
        · cases ht
      | ldr w sz sg rt base off => exact one _ rfl (ldr_sound hA run)
      | str sz rt base off =>
        cases base with
        | sp => exact one _ rfl (str_sound hA run)
        | reg r =>
          have e : transferForm M lo top A (.str sz rt (.reg r) off) = none := rfl
          rw [e] at ht; cases ht
      | svc => cases hdom
    · cases ht
  | undefined => exact absurd run (by simp [sigillStatus])

/-! ## The closure -/

theorem closed_spec {body : ElfSymbols.Symbol} {T : Table} (hc : closed C M lo top body T = true)
    {A : Abs} (hA : A ∈ T.states) :
    inBody body A.pc = false ∧ ∃ succs, transfer C M lo top A = some succs ∧
      ∀ A' ∈ succs, A' ∈ T.states := by
  have := List.all_eq_true.mp hc A hA
  rw [Bool.and_eq_true, Bool.not_eq_true'] at this
  obtain ⟨hin, ht⟩ := this
  refine ⟨hin, ?_⟩
  split at ht
  · next succs e =>
    exact ⟨succs, e, fun A' h => Table.mem_of_memb (List.all_eq_true.mp ht A' h)⟩
  · cases ht

/-- **Every execution stays described**: from a state a member of a closed set describes, every
state an execution reaches is stopped, or a member of the set describes it. -/
theorem confined {page : Nat} {body : ElfSymbols.Symbol} {T : Table}
    (hc : closed C M lo top body T = true) :
    ∀ {u v : State}, Steps page u v → ∀ {A}, A ∈ T.states → Approx C M lo top d A u →
      v.status ≠ .Running ∨ ∃ A' ∈ T.states, Approx C M lo top d A' v := by
  intro u v hs
  induction hs with
  | refl => intro A hA h; exact .inr ⟨A, hA, h⟩
  | tail _ h1 ih =>
    intro A hA h
    rcases ih hA h with e | ⟨A', hA', h'⟩
    · exact absurd h1 (Arm64Run.not_step_of_stopped e)
    · obtain ⟨-, succs, ht, hsub⟩ := closed_spec hc hA'
      rcases step_sound h' ht h1 with e | ⟨A'', hA'', h''⟩
      · exact .inl e
      · exact .inr ⟨A'', hsub _ hA'', h''⟩

/-- **No execution reaches the body**: from a state a member of a closed set describes, no running
state an execution reaches has its program counter in `body`'s extent. -/
theorem outside_body {page : Nat} {body : ElfSymbols.Symbol} {T : Table}
    (hc : closed C M lo top body T = true) {A : Abs} (hA : A ∈ T.states) (h : Approx C M lo top d A u)
    {v : State} (hv : Steps page u v) (run : v.status = .Running) :
    ¬(body.value ≤ v.pc.toNat ∧ v.pc.toNat < body.value + body.size) := by
  rcases confined hc hv hA h with e | ⟨A', hA', h'⟩
  · exact absurd run e
  · have := (closed_spec hc hA').1
    simp only [inBody, decide_eq_false_iff_not] at this
    rw [h'.pc]
    exact this

end Step

/-! ## The reference run keeps the code -/

/-- **A step of a state the relation's step check covers keeps every executable word**
(`Arm64AnyLaunch.looseOk`): its only stores go through the stack pointer to bytes the memory
accepts. -/
theorem code_step {page : Nat} {img : BitVec 64 → Bool} {lo top : Nat} {s s' : State}
    (hok : Arm64AnyLaunch.looseOk img lo top s = true) (hs : Step page s s') (a : BitVec 64) :
    codeWord s'.mem a = codeWord s.mem a := by
  cases hs with
  | svc _ hf hu hd hsvc =>
    have hnw := Arm64AnyLaunch.looseOk_svc hok hf hu hd
    cases hsvc with
    | write hc => exact absurd hc (hnw _ _ _)
    | sigpipe hc => exact absurd hc (hnw _ _ _)
    | exitGroup => rfl
    | refuse => rfl
  | inst _ hf hu hd hdom =>
    obtain ⟨f, hc, -, hfr⟩ := Arm64AnyLaunch.looseOk_inst hok hf hu hd
    have hi := classify_sound hc
    subst hi
    by_cases hp : f.pure = true
    · have e0 := Arm64Launch.pure_comm (h := noSyscalls) hp s.sp s.mem s
      rw [Arm64Launch.withSM_self] at e0
      rw [e0]; rfl
    · cases f with
      | spAdd => rw [Arm64Launch.exec_spAdd]; rfl
      | spSub => rw [Arm64Launch.exec_spSub]; rfl
      | ldr w sz sg rt base off =>
        simp only [Form.toInstr, execInstWithSvc, execLdr, evalAddrMode]
        split
        · rfl
        · rcases Bool.eq_false_or_eq_true (s.mem.canRead (s.readReg64 base.toReg + off) sz.bytes) with h | h <;>
            simp only [h, Bool.not_true, Bool.not_false, Bool.false_eq_true, ↓reduceIte] <;> rfl
      | str sz rt base off =>
        cases base with
        | reg r => simp [Arm64AnyLaunch.freshOk] at hfr
        | sp =>
          simp only [Form.toInstr, execInstWithSvc, execStr, evalAddrMode, Base.toReg]
          split
          · rfl
          · by_cases hw : s.mem.canWrite (s.readReg64 Reg.sp + off) sz.bytes = true
            · simp only [hw, Bool.not_true, Bool.false_eq_true, ↓reduceIte, Arm64Sym.mem_advancePC,
                Arm64Sym.mem_setMem]
              exact codeWord_writeSized hw a
            · simp only [hw, Bool.not_false, ↓reduceIte]; rfl
      | svc => cases hdom
      | _ => exact absurd rfl hp
  | undefined => rfl

/-! ## From the return state -/

/-- **The return state's abstract state describes every related running state**, with the code read
from any memory `C` whose executable words are `q`'s. -/
theorem approx_start {img : BitVec 64 → Bool} {lo top d : Nat} {C : Memory} {q t : State}
    (hC : ∀ a, codeWord q.mem a = codeWord C a)
    (hL : Arm64AnyLaunch.Loose img lo top d q t) (run : t.status = .Running) :
    Approx C q.mem lo top d (start q) t where
  run := run
  pc := hL.pc
  sp := hL.sp
  x30 v hv := by
    simp only [start, Option.some.injEq] at hv
    subst hv
    exact hL.gpr 30#5
  slots a v hv := by simp [start] at hv
  base a hs _ := by
    simp only [stored, List.all_eq_true, List.mem_range, Bool.and_eq_true, Bool.not_eq_true'] at hs
    have e : ∀ k < 8, t.mem.read8 (a - BitVec.ofNat 64 d + BitVec.ofNat 64 k) = q.mem.read8 (a + BitVec.ofNat 64 k) := by
      intro k hk
      obtain ⟨hw, hl⟩ := hs k hk
      unfold Memory.read8
      rw [BitVec.sub_add_comm, hL.mem.stack _ hw hl]
    unfold Memory.read64
    rw [show (0#64 : BitVec 64) = BitVec.ofNat 64 0 from rfl, show (1#64 : BitVec 64) = BitVec.ofNat 64 1 from rfl,
      show (2#64 : BitVec 64) = BitVec.ofNat 64 2 from rfl, show (3#64 : BitVec 64) = BitVec.ofNat 64 3 from rfl,
      show (4#64 : BitVec 64) = BitVec.ofNat 64 4 from rfl, show (5#64 : BitVec 64) = BitVec.ofNat 64 5 from rfl,
      show (6#64 : BitVec 64) = BitVec.ofNat 64 6 from rfl, show (7#64 : BitVec 64) = BitVec.ofNat 64 7 from rfl,
      e 0 (by decide), e 1 (by decide), e 2 (by decide), e 3 (by decide), e 4 (by decide), e 5 (by decide),
      e 6 (by decide), e 7 (by decide)]
  code a := (hL.mem.codeWord a).trans (hC a)

/-- **The confinement check is sound**: if it accepts the return state `q` with the code read from a
memory whose executable words are `q`'s, no running state that an execution reaches from a state
related to `q` (`Arm64AnyLaunch.Loose`) has its program counter in `body`'s extent. -/
theorem confineCheck_sound {page : Nat} {img : BitVec 64 → Bool} {lo top d : Nat} {C : Memory}
    {body : ElfSymbols.Symbol} {q : State} (hc : confineCheck C lo top body q = true)
    (hC : ∀ a, codeWord q.mem a = codeWord C a) {t : State}
    (hL : Arm64AnyLaunch.Loose img lo top d q t) {v : State} (hv : Steps page t v)
    (run : v.status = .Running) : ¬(body.value ≤ v.pc.toNat ∧ v.pc.toNat < body.value + body.size) := by
  unfold confineCheck at hc
  split at hc
  · next S _ =>
    rw [Bool.and_eq_true] at hc
    by_cases rt : t.status = .Running
    · exact outside_body hc.2 (Table.mem_of_memb hc.1) (approx_start hC hL rt) hv run
    · rcases Arm64Refine.Steps.cases_head hv with rfl | ⟨w, hw, -⟩
      · exact absurd run rt
      · exact absurd hw (Arm64Run.not_step_of_stopped rt)
  · cases hc

end Concrete.NativeImage.Arm64Confine
