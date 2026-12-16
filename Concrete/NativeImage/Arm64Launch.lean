import Concrete.NativeImage.Arm64Refine
import Concrete.NativeImage.Arm64Sym
import Concrete.NativeImage.Arm64WriteAllSafe

/-!
# One run for every launch: non-interference of the launch (R-0754, milestone 2, step 1)

The entry state of an image depends on the launch through the stack pointer, the stack's contents
and extent, and the vDSO's placement and bytes (`LinuxEntry.cellAt`). This file shows that a run
whose code touches the stack only relative to the stack pointer, and touches other memory only in
the image's segments, runs the same way under every launch: states of two launches correspond step
for step, up to the stack pointer and the bytes of memory outside what the code touches.

**The relation.** `Shifted img lo top d s t` says that `t` is `s` with the stack pointer moved down
by `d` (64-bit subtraction) and another memory (`eq`), where the memories agree (`MemShift`): at
every address `img` holds (the image), the same cell; at every address of the window `[lo, top)`
(`inWin`, the reference state's stack), the cell `s` has at `a` is the cell `t` has at `a - d`;
and outside `img`, no byte of either memory is executable. Every field of the vendored `State`
other than the stack pointer and the memory is equal. `Layout img lo top d` states the static facts
the step lemmas use: the window holds no image address, every image address `a` has
`a + d < lo`, `d ≤ lo ≤ top ≤ 2^64`, `d < 2^64`, and `d` is a multiple of 16.

**The instructions it covers.** `Form` lists the instruction forms of the census
(`tests/golden/native_image/census-aarch64-linux.txt`) other than `udf`, with no register operand
the stack pointer except `add`/`sub sp, sp, #imm` (`spAdd`, `spSub`) and a load's or store's base;
`classify` gives the form of a decoded instruction, checked (`classify_sound`).
`stepOk img lo top s` is a check on the state `s` of the reference run: the instruction `s` fetches
(if any, and not a UDF word) has a form (`classify`), and `formOk` holds: a load or store with an
unsigned offset has its bytes in the window when its base is the stack pointer and in the image
otherwise (`accessOk`, computed on `s`), and `svc #0` makes no `write` (`call`). A pure form
(`Form.pure`) commutes with changing the stack pointer and memory (`pure_comm`), as do `spAdd` and
`spSub` with a shift of the stack pointer (`spAdd_comm`, `spSub_comm`); `exec_shift` gives the
relation after each covered form.

`step_bwd` and `step_fwd`: from related states where `stepOk` holds of the reference state, every
step of either has a step of the other with related successors (`exit_group`, a refused call and a
UDF word included). `Shifted.ready`: every step of a state related to a checked one satisfies the
launch premise, since the check rules out a `write` there.
The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.

**Covering every launch.** `safe_cover` and `ready_cover` carry `Arm64Refine.AllSafe` and
`Arm64Run.AllReady` back through a checked reference step: if they hold at every state related to
each successor, they hold at every state related to the predecessor. `good_shift` carries `Good`
across the relation. `writeAllCall_shift` (with the reference checks `wallOk`: the frame in the
window, the buffer in the image), `MemShift.tailAt` and `MemShift.readBytes` carry the write loop's
call check, its `_exit` tail check and its buffer from the reference state to every related one,
where `writeAll_end` applies the loop theorems to each launch's state directly: over every
execution `Arm64WriteAll.writeAllCall_safe`, and under the launch premise the following.
The write loop's theorem is `Arm64WriteAll.writeAllCall_sound`, stated with its premises in its documentation.

**The reference state.** `refState p h get lo top` is the vendored state at the image's entry with
the stack pointer at `top`, the window `[lo, top)` zero and read-write, the image's segments where
the reader loads them (`Elf64.Headers.segmentAt`), and nothing else mapped. `entry_shifted`: for
every launch admissible for the headers (`LinuxEntry.Admissible`) with `top - lo` bytes of the
stack mapping below its stack pointer (`hroom`), every choice of the vDSO's bytes, and a window
above every segment's pages with `top` a multiple of 16 below `2^64` at or above the stack
mapping's end, the launch's vendored entry state (`Arm64Svc.ofEntry`) is `Shifted` from the
reference state by `top - stackPointer`, with `Layout`. `hroom` is not implied by `Admissible`,
which bounds the stack mapping's start only by the initial frame (`frameFits`); the kernel's
`setup_arg_pages` maps more below, which `LinuxEntry` does not model, so it is a launch premise of
every theorem using this one.
-/

namespace Concrete.NativeImage.Arm64Launch

open Arm64
open Concrete.NativeImage.Syscall (WriteOutcome Delivers)
open Concrete.NativeImage.Arm64Svc Concrete.NativeImage.Arm64Run Concrete.NativeImage.Arm64Refine
open Concrete.NativeImage.Arm64WriteAll (Backend writeAllCall blAt tailAt Returned Tail)

/-! ## Changing the stack pointer and the memory -/

/-- `s` with stack pointer `x` and memory `m`. -/
def withSM (x : BitVec 64) (m : Memory) (s : State) : State := { s with sp := x, mem := m }

@[simp] theorem withSM_self (s : State) : withSM s.sp s.mem s = s := rfl
@[simp] theorem sp_withSM (x : BitVec 64) (m : Memory) (s : State) : (withSM x m s).sp = x := rfl
@[simp] theorem mem_withSM (x : BitVec 64) (m : Memory) (s : State) : (withSM x m s).mem = m := rfl
@[simp] theorem pc_withSM (x : BitVec 64) (m : Memory) (s : State) : (withSM x m s).pc = s.pc := rfl
@[simp] theorem status_withSM (x : BitVec 64) (m : Memory) (s : State) :
    (withSM x m s).status = s.status := rfl
@[simp] theorem trace_withSM (x : BitVec 64) (m : Memory) (s : State) :
    (withSM x m s).trace = s.trace := rfl
@[simp] theorem pstate_withSM (x : BitVec 64) (m : Memory) (s : State) :
    (withSM x m s).pstate = s.pstate := rfl
@[simp] theorem readReg_withSM (x : BitVec 64) (m : Memory) (s : State) (w : Width) (i : BitVec 5) :
    (withSM x m s).readReg w (.gpr i) = s.readReg w (.gpr i) := rfl
@[simp] theorem readReg_withSM_xzr (x : BitVec 64) (m : Memory) (s : State) (w : Width) :
    (withSM x m s).readReg w .xzr = s.readReg w .xzr := rfl
@[simp] theorem readReg64_withSM (x : BitVec 64) (m : Memory) (s : State) (i : BitVec 5) :
    (withSM x m s).readReg64 (.gpr i) = s.readReg64 (.gpr i) := rfl
@[simp] theorem readReg64_withSM_xzr (x : BitVec 64) (m : Memory) (s : State) :
    (withSM x m s).readReg64 .xzr = s.readReg64 .xzr := rfl

/-! ## The instruction forms the argument covers -/

/-- A register operand other than the stack pointer. -/
inductive GReg where
  | gpr (i : BitVec 5)
  | xzr
  deriving DecidableEq, Repr

def GReg.toReg : GReg → Reg
  | .gpr i => .gpr i
  | .xzr => .xzr

/-- The base register of a load or store: the stack pointer or another register. -/
inductive Base where
  | sp
  | reg (r : GReg)
  deriving DecidableEq, Repr

def Base.toReg : Base → Reg
  | .sp => .sp
  | .reg r => r.toReg

/-- **The instruction forms the launch argument covers**: the census's forms
(`tests/golden/native_image/census-aarch64-linux.txt`) other than `udf`, with every register operand
other than the stack pointer, except for `add`/`sub sp, sp, #imm` (`spAdd`, `spSub`) and the base of
a load or store (`Base`). Loads and stores take an unsigned offset (`AddrMode.Offset`). -/
inductive Form where
  | adr (page : Bool) (rd : GReg) (off : BitVec 64)
  | addSubImm (w : RegWidth) (op : AddSubOp) (rd rn : GReg) (imm : BitVec 12) (sh : Bool)
  | spAdd (imm : BitVec 12) (sh : Bool)
  | spSub (imm : BitVec 12) (sh : Bool)
  | logicalImm (w : RegWidth) (op : LogicalOp) (rd rn : GReg) (mask : BitVec 64)
  | moveWide (w : RegWidth) (op : MoveWideOp) (rd : GReg) (imm : BitVec 16) (hw : Nat)
  | logicalShift (w : RegWidth) (op : LogicalOp) (rd rn rm : GReg) (st : ShiftType) (a : Nat)
  | addSubShift (w : RegWidth) (op : AddSubOp) (rd rn rm : GReg) (st : ShiftType) (a : Nat)
  | addSubExt (w : RegWidth) (op : AddSubOp) (rd rn rm : GReg) (e : ExtendType) (a : Nat)
  | condSelect (w : RegWidth) (op : CondSelectOp) (rd rn rm : GReg) (c : CondCode)
  | b (off : BitVec 64)
  | bl (off : BitVec 64)
  | bCond (c : CondCode) (off : BitVec 64)
  | nop
  | cbz (w : RegWidth) (nz : Bool) (rt : GReg) (off : BitVec 64)
  | tbz (w : RegWidth) (nz : Bool) (rt : GReg) (bit : Nat) (off : BitVec 64)
  | ret (rn : GReg)
  | ldr (w : RegWidth) (sz : MemWidth) (signed : Bool) (rt : GReg) (base : Base) (off : BitVec 64)
  | str (sz : MemWidth) (rt : GReg) (base : Base) (off : BitVec 64)
  | svc
  deriving DecidableEq, Repr

/-- The vendored instruction of a form. -/
def Form.toInstr : Form → Instr
  | .adr p rd off => .adr p rd.toReg off
  | .addSubImm w op rd rn imm sh => .addSubImm w op rd.toReg rn.toReg imm sh
  | .spAdd imm sh => .addSubImm .W64 .ADD .sp .sp imm sh
  | .spSub imm sh => .addSubImm .W64 .SUB .sp .sp imm sh
  | .logicalImm w op rd rn mask => .logicalImm w op rd.toReg rn.toReg mask
  | .moveWide w op rd imm hw => .moveWide w op rd.toReg imm hw
  | .logicalShift w op rd rn rm st a => .logicalShift w op rd.toReg rn.toReg rm.toReg st a
  | .addSubShift w op rd rn rm st a => .addSubShift w op rd.toReg rn.toReg rm.toReg st a
  | .addSubExt w op rd rn rm e a => .addSubExt w op rd.toReg rn.toReg rm.toReg e a
  | .condSelect w op rd rn rm c => .condSelect w op rd.toReg rn.toReg rm.toReg c
  | .b off => .b off
  | .bl off => .bl off
  | .bCond c off => .bCond c off
  | .nop => .nop
  | .cbz w nz rt off => .cbz w nz rt.toReg off
  | .tbz w nz rt bit off => .tbz w nz rt.toReg bit off
  | .ret rn => .ret rn.toReg
  | .ldr w sz signed rt base off => .ldr w sz signed rt.toReg (.Offset base.toReg off)
  | .str sz rt base off => .str sz rt.toReg (.Offset base.toReg off)
  | .svc => svc0

def GReg.ofReg : Reg → Option GReg
  | .gpr i => some (.gpr i)
  | .xzr => some .xzr
  | .sp => none

def Base.ofReg : Reg → Base
  | .sp => .sp
  | .gpr i => .reg (.gpr i)
  | .xzr => .reg .xzr

/-- A form for a vendored instruction, if one covers it (unchecked; `classify` checks it). -/
def formOf : Instr → Option Form
  | .adr p rd off => return .adr p (← GReg.ofReg rd) off
  | .addSubImm .W64 .ADD .sp .sp imm sh => some (.spAdd imm sh)
  | .addSubImm .W64 .SUB .sp .sp imm sh => some (.spSub imm sh)
  | .addSubImm w op rd rn imm sh => return .addSubImm w op (← GReg.ofReg rd) (← GReg.ofReg rn) imm sh
  | .logicalImm w op rd rn mask => return .logicalImm w op (← GReg.ofReg rd) (← GReg.ofReg rn) mask
  | .moveWide w op rd imm hw => return .moveWide w op (← GReg.ofReg rd) imm hw
  | .logicalShift w op rd rn rm st a =>
    return .logicalShift w op (← GReg.ofReg rd) (← GReg.ofReg rn) (← GReg.ofReg rm) st a
  | .addSubShift w op rd rn rm st a =>
    return .addSubShift w op (← GReg.ofReg rd) (← GReg.ofReg rn) (← GReg.ofReg rm) st a
  | .addSubExt w op rd rn rm e a =>
    return .addSubExt w op (← GReg.ofReg rd) (← GReg.ofReg rn) (← GReg.ofReg rm) e a
  | .condSelect w op rd rn rm c =>
    return .condSelect w op (← GReg.ofReg rd) (← GReg.ofReg rn) (← GReg.ofReg rm) c
  | .b off => some (.b off)
  | .bl off => some (.bl off)
  | .bCond c off => some (.bCond c off)
  | .nop => some .nop
  | .cbz w nz rt off => return .cbz w nz (← GReg.ofReg rt) off
  | .tbz w nz rt bit off => return .tbz w nz (← GReg.ofReg rt) bit off
  | .ret rn => return .ret (← GReg.ofReg rn)
  | .ldr w sz signed rt (.Offset base off) => return .ldr w sz signed (← GReg.ofReg rt) (Base.ofReg base) off
  | .str sz rt (.Offset base off) => return .str sz (← GReg.ofReg rt) (Base.ofReg base) off
  | .system false 0#16 => some .svc
  | _ => none

/-- **The form of an instruction, checked**: `formOf`'s answer, kept only when its instruction is
the given one. -/
def classify (i : Instr) : Option Form :=
  match formOf i with
  | some f => if f.toInstr = i then some f else none
  | none => none

theorem classify_sound {i : Instr} {f : Form} (h : classify i = some f) : f.toInstr = i := by
  unfold classify at h
  split at h
  · split at h
    · next he => cases h; exact he
    · cases h
  · cases h

/-- `classify` gives every form back from its instruction. -/
theorem classify_toInstr : ∀ f : Form, classify f.toInstr = some f := by
  intro f
  have : formOf f.toInstr = some f := by
    match f with
    | .adr p rd off => cases rd <;> rfl
    | .addSubImm w op rd rn imm sh => cases w <;> cases op <;> cases rd <;> cases rn <;> rfl
    | .spAdd imm sh => rfl
    | .spSub imm sh => rfl
    | .logicalImm w op rd rn mask => cases rd <;> cases rn <;> rfl
    | .moveWide w op rd imm hw => cases rd <;> rfl
    | .logicalShift w op rd rn rm st a => cases rd <;> cases rn <;> cases rm <;> rfl
    | .addSubShift w op rd rn rm st a => cases rd <;> cases rn <;> cases rm <;> rfl
    | .addSubExt w op rd rn rm e a => cases rd <;> cases rn <;> cases rm <;> rfl
    | .condSelect w op rd rn rm c => cases rd <;> cases rn <;> cases rm <;> rfl
    | .b off => rfl
    | .bl off => rfl
    | .bCond c off => rfl
    | .nop => rfl
    | .cbz w nz rt off => cases rt <;> rfl
    | .tbz w nz rt bit off => cases rt <;> rfl
    | .ret rn => cases rn <;> rfl
    | .ldr w sz sg rt base off => cases rt <;> cases base <;> (try rename_i r; cases r) <;> rfl
    | .str sz rt base off => cases rt <;> cases base <;> (try rename_i r; cases r) <;> rfl
    | .svc => rfl
  unfold classify
  simp [this]

/-- The forms that touch neither the stack pointer nor memory. -/
def Form.pure : Form → Bool
  | .spAdd .. | .spSub .. | .ldr .. | .str .. | .svc => false
  | _ => true

@[simp] theorem readReg_withSM_greg (x : BitVec 64) (m : Memory) (s : State) (w : Width) (r : GReg) :
    (withSM x m s).readReg w r.toReg = s.readReg w r.toReg := by cases r <;> rfl

@[simp] theorem readReg64_withSM_greg (x : BitVec 64) (m : Memory) (s : State) (r : GReg) :
    (withSM x m s).readReg64 r.toReg = s.readReg64 r.toReg := by cases r <;> rfl

theorem writeReg_withSM_greg (x : BitVec 64) (m : Memory) (s : State) (w : Width) (r : GReg)
    (v : BitVec 64) : (withSM x m s).writeReg w r.toReg v = withSM x m (s.writeReg w r.toReg v) := by
  cases r <;> rfl

theorem writeReg64_withSM_greg (x : BitVec 64) (m : Memory) (s : State) (r : GReg)
    (v : BitVec 64) : (withSM x m s).writeReg64 r.toReg v = withSM x m (s.writeReg64 r.toReg v) := by
  cases r <;> rfl

/-- **A pure form commutes with changing the stack pointer and the memory.** -/
theorem pure_comm {h : State → State} {f : Form} (hp : f.pure = true) (x : BitVec 64)
    (m : Memory) (s : State) :
    execInstWithSvc h f.toInstr (withSM x m s) = withSM x m (execInstWithSvc h f.toInstr s) := by
  cases f <;> (try simp only [Form.pure, Bool.false_eq_true] at hp)
  all_goals simp only [Form.toInstr, execInstWithSvc, execAddSubImm, execLogicalImm, execMoveWide,
    execLogicalShift, execAddSubShift, execAddSubExt, execCondSelect, readReg_withSM_greg,
    readReg64_withSM_greg, pstate_withSM, pc_withSM]
  all_goals first
    | rfl
    | (simp only [writeReg_withSM_greg, writeReg64_withSM_greg]; rfl)
    | (split <;> (try split) <;> (try simp only [*, ↓reduceIte, writeReg_withSM_greg]) <;> rfl)

theorem exec_spAdd (h : State → State) (imm : BitVec 12) (sh : Bool) (s : State) :
    execInstWithSvc h (Form.spAdd imm sh).toInstr s =
      (s.writeReg64 .sp (s.sp + (if sh then imm.zeroExtend 64 <<< 12 else imm.zeroExtend 64))).advancePC := by
  simp only [Form.toInstr, execInstWithSvc, execAddSubImm, evalAddSub, State.readReg, State.writeReg,
    Arm64Sym.readReg64_sp, Bool.false_eq_true, ↓reduceIte, Arm64Sym.awc_add]

theorem exec_spSub (h : State → State) (imm : BitVec 12) (sh : Bool) (s : State) :
    execInstWithSvc h (Form.spSub imm sh).toInstr s =
      (s.writeReg64 .sp (s.sp - (if sh then imm.zeroExtend 64 <<< 12 else imm.zeroExtend 64))).advancePC := by
  simp only [Form.toInstr, execInstWithSvc, execAddSubImm, evalAddSub, State.readReg, State.writeReg,
    Arm64Sym.readReg64_sp, Bool.false_eq_true, ↓reduceIte, Arm64Sym.awc_sub]

/-- **Moving the stack pointer commutes with a shift of it.** -/
theorem spAdd_comm (h : State → State) (imm : BitVec 12) (sh : Bool) (d : BitVec 64) (m : Memory)
    (s : State) :
    execInstWithSvc h (Form.spAdd imm sh).toInstr (withSM (s.sp - d) m s) =
      withSM ((execInstWithSvc h (Form.spAdd imm sh).toInstr s).sp - d) m
        (execInstWithSvc h (Form.spAdd imm sh).toInstr s) := by
  rw [exec_spAdd, exec_spAdd]
  show withSM (s.sp - d + _) m s.advancePC = withSM (s.sp + _ - d) m _
  rw [show s.sp - d + (if sh then imm.zeroExtend 64 <<< 12 else imm.zeroExtend 64) =
    s.sp + (if sh then imm.zeroExtend 64 <<< 12 else imm.zeroExtend 64) - d by bv_omega]
  rfl

theorem spSub_comm (h : State → State) (imm : BitVec 12) (sh : Bool) (d : BitVec 64) (m : Memory)
    (s : State) :
    execInstWithSvc h (Form.spSub imm sh).toInstr (withSM (s.sp - d) m s) =
      withSM ((execInstWithSvc h (Form.spSub imm sh).toInstr s).sp - d) m
        (execInstWithSvc h (Form.spSub imm sh).toInstr s) := by
  rw [exec_spSub, exec_spSub]
  show withSM (s.sp - d - _) m s.advancePC = withSM (s.sp - _ - d) m _
  rw [show s.sp - d - (if sh then imm.zeroExtend 64 <<< 12 else imm.zeroExtend 64) =
    s.sp - (if sh then imm.zeroExtend 64 <<< 12 else imm.zeroExtend 64) - d by bv_omega]
  rfl

/-! ## Memories that agree -/

/-- The window `[lo, top)` of the reference state's stack. -/
def inWin (lo top : Nat) (a : BitVec 64) : Bool := decide (lo ≤ a.toNat ∧ a.toNat < top)

/-- **The static facts about the reference window `[lo, top)`, the image's addresses `img` and the
shift `d`**: no image address in the window, every image address below the shifted window
(`a + d < lo`), `d ≤ lo ≤ top ≤ 2^64`, `d < 2^64` and `d` a multiple of 16. -/
structure Layout (img : BitVec 64 → Bool) (lo top d : Nat) : Prop where
  top_le : top ≤ 2 ^ 64
  lo_le : lo ≤ top
  d_le : d ≤ lo
  d_lt : d < 2 ^ 64
  winApart : ∀ a : BitVec 64, lo ≤ a.toNat → a.toNat < top → img a = false
  below : ∀ a : BitVec 64, img a = true → a.toNat + d < lo
  align : d % 16 = 0

/-- **Two memories that agree** on the image (same cells), on the window (the cell at `a` in `ms`
is the cell at `a - d` in `mt`), and in having no executable byte outside the image. -/
structure MemShift (img : BitVec 64 → Bool) (lo top d : Nat) (ms mt : Memory) : Prop where
  image : ∀ a, img a = true → mt.cells a = ms.cells a
  stack : ∀ a, inWin lo top a = true → mt.cells (a - BitVec.ofNat 64 d) = ms.cells a
  nxS : ∀ a, img a = false → (ms.perm a).x = false
  nxT : ∀ a, img a = false → (mt.perm a).x = false

variable {img : BitVec 64 → Bool} {lo top d : Nat}

theorem Layout.sub_toNat (L : Layout img lo top d) {a : BitVec 64} (ha : inWin lo top a = true) :
    (a - BitVec.ofNat 64 d).toNat = a.toNat - d := by
  simp only [inWin, decide_eq_true_eq] at ha
  have := L.d_le; have := L.d_lt
  rw [BitVec.toNat_sub, BitVec.toNat_ofNat, Nat.mod_eq_of_lt L.d_lt]
  have := a.isLt
  omega

/-- A window address, shifted, is not an image address. -/
theorem Layout.shiftApart (L : Layout img lo top d) {a : BitVec 64} (ha : inWin lo top a = true) :
    img (a - BitVec.ofNat 64 d) = false := by
  cases hi : img (a - BitVec.ofNat 64 d)
  · rfl
  · have := L.below _ hi
    rw [L.sub_toNat ha] at this
    simp only [inWin, decide_eq_true_eq] at ha
    have := L.d_le
    omega

theorem Layout.winApart' (L : Layout img lo top d) {a : BitVec 64} (ha : inWin lo top a = true) :
    img a = false := by
  simp only [inWin, decide_eq_true_eq] at ha
  exact L.winApart a ha.1 ha.2

/-- How an access reaches an address: in the image, at the same address (`E = 0`), or in the
window, at the address shifted by `d` (`E = d`). -/
def Via (img : BitVec 64 → Bool) (lo top d E : Nat) (a : BitVec 64) : Prop :=
  (E = 0 ∧ img a = true) ∨ (E = d ∧ inWin lo top a = true)

theorem MemShift.cell {ms mt : Memory} (h : MemShift img lo top d ms mt) {E : Nat} {a : BitVec 64}
    (hv : Via img lo top d E a) : mt.cells (a - BitVec.ofNat 64 E) = ms.cells a := by
  rcases hv with ⟨rfl, hi⟩ | ⟨rfl, hw⟩
  · rw [show BitVec.ofNat 64 0 = 0#64 from rfl, BitVec.sub_zero]; exact h.image a hi
  · exact h.stack a hw

theorem MemShift.perm_x {ms mt : Memory} (h : MemShift img lo top d ms mt) (a : BitVec 64) :
    (mt.perm a).x = (ms.perm a).x := by
  cases hi : img a
  · rw [h.nxS a hi, h.nxT a hi]
  · unfold Memory.perm; rw [h.image a hi]

/-- The cells of `n` bytes from `a` in `ms` are those from `a'` in `mt`. -/
def Agree (ms mt : Memory) (a a' : BitVec 64) (n : Nat) : Prop :=
  ∀ j < n, mt.cells (a' + BitVec.ofNat 64 j) = ms.cells (a + BitVec.ofNat 64 j)

theorem agree_of_via {ms mt : Memory} (h : MemShift img lo top d ms mt) {E n : Nat} {a : BitVec 64}
    (hv : ∀ j < n, Via img lo top d E (a + BitVec.ofNat 64 j)) :
    Agree ms mt a (a - BitVec.ofNat 64 E) n := by
  intro j hj
  rw [BitVec.sub_add_comm]
  exact h.cell (hv j hj)

theorem Agree.succ {ms mt : Memory} {a a' : BitVec 64} {n : Nat} (h : Agree ms mt a a' (n + 1)) :
    mt.cells a' = ms.cells a ∧ Agree ms mt (a + 1#64) (a' + 1#64) n := by
  refine ⟨by simpa using h 0 (by omega), fun j hj => ?_⟩
  have := h (j + 1) (by omega)
  rwa [BitVec.add_assoc, BitVec.add_assoc, ← BitVec.ofNat_add, Nat.add_comm 1 j]

theorem Agree.allPerm {ms mt : Memory} (p : Option Perm → Bool) :
    ∀ {a a' : BitVec 64} {n : Nat}, Agree ms mt a a' n → mt.allPerm p a' n = ms.allPerm p a n
  | _, _, 0, _ => rfl
  | a, a', n + 1, h => by
    obtain ⟨h0, hr⟩ := h.succ
    simp only [Memory.allPerm, Agree.allPerm p hr]
    unfold Memory.perm; rw [h0]

theorem Agree.allNoLazyFree {ms mt : Memory} :
    ∀ {a a' : BitVec 64} {n : Nat}, Agree ms mt a a' n → mt.allNoLazyFree a' n = ms.allNoLazyFree a n
  | _, _, 0, _ => rfl
  | a, a', n + 1, h => by
    obtain ⟨h0, hr⟩ := h.succ
    simp only [Memory.allNoLazyFree, Agree.allNoLazyFree hr]
    unfold Memory.isLazyFree; rw [h0]

theorem Agree.canRead {ms mt : Memory} {a a' : BitVec 64} {n : Nat} (h : Agree ms mt a a' n) :
    mt.canRead a' n = ms.canRead a n := by
  unfold Memory.canRead; rw [h.allPerm, h.allNoLazyFree]

theorem Agree.canWrite {ms mt : Memory} {a a' : BitVec 64} {n : Nat} (h : Agree ms mt a a' n) :
    mt.canWrite a' n = ms.canWrite a n := by
  unfold Memory.canWrite; rw [h.allPerm]

theorem Agree.read8 {ms mt : Memory} {a a' : BitVec 64} {n : Nat} (h : Agree ms mt a a' n) {j : Nat}
    (hj : j < n) : mt.read8 (a' + BitVec.ofNat 64 j) = ms.read8 (a + BitVec.ofNat 64 j) := by
  unfold Memory.read8; rw [h j hj]

theorem Agree.readSized {ms mt : Memory} {a a' : BitVec 64} {sz : MemWidth} (signed : Bool)
    (h : Agree ms mt a a' sz.bytes) : mt.readSized sz signed a' = ms.readSized sz signed a := by
  cases sz <;> simp only [MemWidth.bytes] at h
  · have e0 := h.read8 (j := 0) (by decide)
    simp only [BitVec.add_zero] at e0
    simp only [Memory.readSized, e0]
  · have e0 := h.read8 (j := 0) (by decide); have e1 := h.read8 (j := 1) (by decide)
    simp only [Memory.readSized, Memory.read16]
    rw [show (0#64 : BitVec 64) = BitVec.ofNat 64 0 from rfl, show (1#64 : BitVec 64) = BitVec.ofNat 64 1 from rfl,
      e0, e1]
  · have e0 := h.read8 (j := 0) (by decide); have e1 := h.read8 (j := 1) (by decide)
    have e2 := h.read8 (j := 2) (by decide); have e3 := h.read8 (j := 3) (by decide)
    simp only [Memory.readSized, Memory.read32]
    rw [show (0#64 : BitVec 64) = BitVec.ofNat 64 0 from rfl, show (1#64 : BitVec 64) = BitVec.ofNat 64 1 from rfl,
      show (2#64 : BitVec 64) = BitVec.ofNat 64 2 from rfl, show (3#64 : BitVec 64) = BitVec.ofNat 64 3 from rfl,
      e0, e1, e2, e3]
  · have e0 := h.read8 (j := 0) (by decide); have e1 := h.read8 (j := 1) (by decide)
    have e2 := h.read8 (j := 2) (by decide); have e3 := h.read8 (j := 3) (by decide)
    have e4 := h.read8 (j := 4) (by decide); have e5 := h.read8 (j := 5) (by decide)
    have e6 := h.read8 (j := 6) (by decide); have e7 := h.read8 (j := 7) (by decide)
    simp only [Memory.readSized, Memory.read64]
    rw [show (0#64 : BitVec 64) = BitVec.ofNat 64 0 from rfl, show (1#64 : BitVec 64) = BitVec.ofNat 64 1 from rfl,
      show (2#64 : BitVec 64) = BitVec.ofNat 64 2 from rfl, show (3#64 : BitVec 64) = BitVec.ofNat 64 3 from rfl,
      show (4#64 : BitVec 64) = BitVec.ofNat 64 4 from rfl, show (5#64 : BitVec 64) = BitVec.ofNat 64 5 from rfl,
      show (6#64 : BitVec 64) = BitVec.ofNat 64 6 from rfl, show (7#64 : BitVec 64) = BitVec.ofNat 64 7 from rfl,
      e0, e1, e2, e3, e4, e5, e6, e7]

/-- **A byte store through the access keeps the agreement.** -/
theorem MemShift.write8 {ms mt : Memory} (L : Layout img lo top d) (h : MemShift img lo top d ms mt)
    {E : Nat} {x : BitVec 64} (hv : Via img lo top d E x) (v : BitVec 8) :
    MemShift img lo top d (ms.write8 x v) (mt.write8 (x - BitVec.ofNat 64 E) v) := by
  have hc := h.cell hv
  have hraw : mt.rawPerm (x - BitVec.ofNat 64 E) = ms.rawPerm x := by unfold Memory.rawPerm; rw [hc]
  refine ⟨fun a ha => ?_, fun a ha => ?_, fun a ha => ?_, fun a ha => ?_⟩
  · show (if a = _ then _ else _) = (if a = _ then _ else _)
    rcases hv with ⟨hE, hx⟩ | ⟨hE, hx⟩ <;> subst E
    · rw [show BitVec.ofNat 64 0 = 0#64 from rfl, BitVec.sub_zero] at hraw ⊢
      by_cases e : a = x
      · subst e; simp only [↓reduceIte, hraw]
      · simp only [e, ↓reduceIte]; exact h.image a ha
    · have n1 : a ≠ x - BitVec.ofNat 64 d := fun e => by
        rw [e, L.shiftApart hx] at ha; cases ha
      have n2 : a ≠ x := fun e => by rw [e, L.winApart' hx] at ha; cases ha
      simp only [n1, n2, ↓reduceIte]; exact h.image a ha
  · show (if _ = _ then _ else _) = (if a = _ then _ else _)
    rcases hv with ⟨hE, hx⟩ | ⟨hE, hx⟩ <;> subst E
    · rw [show BitVec.ofNat 64 0 = 0#64 from rfl, BitVec.sub_zero] at hraw ⊢
      have n1 : a - BitVec.ofNat 64 d ≠ x := fun e => by
        rw [← e, L.shiftApart ha] at hx; cases hx
      have n2 : a ≠ x := fun e => by rw [← e, L.winApart' ha] at hx; cases hx
      simp only [n1, n2, ↓reduceIte]; exact h.stack a ha
    · by_cases e : a = x
      · subst e; simp only [↓reduceIte, hraw]
      · have n1 : a - BitVec.ofNat 64 d ≠ x - BitVec.ofNat 64 d := fun e' => e (by bv_omega)
        simp only [n1, e, ↓reduceIte]; exact h.stack a ha
  · rw [Arm64Sym.perm_write8]; exact h.nxS a ha
  · rw [Arm64Sym.perm_write8]; exact h.nxT a ha

theorem MemShift.write8_at {ms mt : Memory} (L : Layout img lo top d) (h : MemShift img lo top d ms mt)
    {E : Nat} {a : BitVec 64} {c : Nat} (hv : Via img lo top d E (a + BitVec.ofNat 64 c)) (v : BitVec 8) :
    MemShift img lo top d (ms.write8 (a + BitVec.ofNat 64 c) v)
      (mt.write8 (a - BitVec.ofNat 64 E + BitVec.ofNat 64 c) v) := by
  rw [BitVec.sub_add_comm]; exact h.write8 L hv v

/-- **A store through the access keeps the agreement.** -/
theorem MemShift.writeSized {ms mt : Memory} (L : Layout img lo top d) (h : MemShift img lo top d ms mt)
    {E : Nat} {a : BitVec 64} {sz : MemWidth} (hv : ∀ j < sz.bytes, Via img lo top d E (a + BitVec.ofNat 64 j))
    (v : BitVec 64) :
    MemShift img lo top d (ms.writeSized sz a v) (mt.writeSized sz (a - BitVec.ofNat 64 E) v) := by
  have w := fun {ms mt : Memory} (h : MemShift img lo top d ms mt) (c : Nat) (hc : c < sz.bytes) (v : BitVec 8) =>
    MemShift.write8_at L h (hv c hc) v
  cases sz <;> simp only [MemWidth.bytes] at w
  · have := w h 0 (by decide) (v.truncate 8)
    simp only [BitVec.add_zero] at this
    exact this
  · simp only [Memory.writeSized, Memory.write16]
    exact w (w h 0 (by decide) _) 1 (by decide) _
  · simp only [Memory.writeSized, Memory.write32]
    exact w (w (w (w h 0 (by decide) _) 1 (by decide) _) 2 (by decide) _) 3 (by decide) _
  · simp only [Memory.writeSized, Memory.write64]
    exact w (w (w (w (w (w (w (w h 0 (by decide) _) 1 (by decide) _) 2 (by decide) _) 3 (by decide) _)
      4 (by decide) _) 5 (by decide) _) 6 (by decide) _) 7 (by decide) _

/-! ## The relation -/

/-- **`t` is `s` with the stack pointer moved down by `d` and agreeing memory.** -/
structure Shifted (img : BitVec 64 → Bool) (lo top d : Nat) (s t : State) : Prop where
  eq : t = withSM (s.sp - BitVec.ofNat 64 d) t.mem s
  mem : MemShift img lo top d s.mem t.mem

variable {s t : State}

theorem Shifted.status (h : Shifted img lo top d s t) : t.status = s.status := by rw [h.eq]; rfl
theorem Shifted.pc (h : Shifted img lo top d s t) : t.pc = s.pc := by rw [h.eq]; rfl
theorem Shifted.sp (h : Shifted img lo top d s t) : t.sp = s.sp - BitVec.ofNat 64 d := by rw [h.eq]; rfl
theorem Shifted.readReg64 (h : Shifted img lo top d s t) (r : GReg) :
    t.readReg64 r.toReg = s.readReg64 r.toReg := by rw [h.eq]; simp
theorem Shifted.call (h : Shifted img lo top d s t) : call t = call s := by rw [h.eq]; rfl
theorem Shifted.stdout (h : Shifted img lo top d s t) : t.stdoutBytes = s.stdoutBytes := by
  rw [h.eq]; rfl
theorem Shifted.stderr (h : Shifted img lo top d s t) : t.stderrBytes = s.stderrBytes := by
  rw [h.eq]; rfl

/-- **The code reads the same**: at every address, the word an instruction fetch reads. -/
theorem MemShift.codeWord {ms mt : Memory} (h : MemShift img lo top d ms mt) (a : BitVec 64) :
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
      · unfold Memory.read8; rw [h.image _ hi]
    simp only [Memory.read32]
    rw [show (0#64 : BitVec 64) = BitVec.ofNat 64 0 from rfl, show (1#64 : BitVec 64) = BitVec.ofNat 64 1 from rfl,
      show (2#64 : BitVec 64) = BitVec.ofNat 64 2 from rfl, show (3#64 : BitVec 64) = BitVec.ofNat 64 3 from rfl,
      e 0 (by decide), e 1 (by decide), e 2 (by decide), e 3 (by decide)]
  · rfl

theorem Shifted.fetch (h : Shifted img lo top d s t) : Arm64Svc.fetch t = Arm64Svc.fetch s := by
  rw [Arm64Sym.fetch_eq_codeWord, Arm64Sym.fetch_eq_codeWord, h.pc, h.mem.codeWord]

theorem MemShift.decodedAt {ms mt : Memory} (h : MemShift img lo top d ms mt) (a : BitVec 64) :
    Arm64Sym.decodedAt mt a = Arm64Sym.decodedAt ms a := by
  unfold Arm64Sym.decodedAt; rw [h.codeWord]

theorem MemShift.udfAt {ms mt : Memory} (h : MemShift img lo top d ms mt) (a : BitVec 64) :
    Arm64Sym.udfAt mt a = Arm64Sym.udfAt ms a := by
  unfold Arm64Sym.udfAt; rw [h.codeWord]

theorem MemShift.codeAt {ms mt : Memory} (h : MemShift img lo top d ms mt) (B : BitVec 64)
    (tbl : List (Nat × Instr)) : Arm64Sym.codeAt mt B tbl = Arm64Sym.codeAt ms B tbl := by
  unfold Arm64Sym.codeAt; simp only [h.decodedAt]

theorem MemShift.readable {ms mt : Memory} (h : MemShift img lo top d ms mt) {x : Nat}
    (hx : img (BitVec.ofNat 64 x) = true) : Arm64Svc.readable mt x = Arm64Svc.readable ms x := by
  have e := h.image _ hx
  have hr : mt.canRead (BitVec.ofNat 64 x) 1 = ms.canRead (BitVec.ofNat 64 x) 1 := by
    simp only [Memory.canRead, Memory.allPerm, Memory.allNoLazyFree, Memory.perm, Memory.isLazyFree, e]
  unfold Arm64Svc.readable
  rw [hr]
  unfold Memory.read8; rw [e]

theorem MemShift.readBytes {ms mt : Memory} (h : MemShift img lo top d ms mt) :
    ∀ {buf n : Nat}, (∀ j < n, img (BitVec.ofNat 64 (buf + j)) = true) →
      Arm64Run.readBytes mt buf n = Arm64Run.readBytes ms buf n
  | _, 0, _ => rfl
  | buf, n + 1, hd => by
    simp only [Arm64Run.readBytes]
    rw [h.readable (by simpa using hd 0 (by omega)),
      MemShift.readBytes h (buf := buf + 1) (n := n) fun j hj => by
        have := hd (j + 1) (by omega); rwa [Nat.add_assoc, Nat.add_comm 1 j]]

/-! ## Updates that keep the relation -/

theorem Shifted.setStatus (hS : Shifted img lo top d s t) (e : ExecStatus) :
    Shifted img lo top d (s.setStatus e) (t.setStatus e) :=
  ⟨by rw [hS.eq]; rfl, hS.mem⟩

theorem Shifted.advancePC (hS : Shifted img lo top d s t) :
    Shifted img lo top d s.advancePC t.advancePC :=
  ⟨by rw [hS.eq]; rfl, hS.mem⟩

theorem Shifted.writeReg (hS : Shifted img lo top d s t) (w : Width) (r : GReg) (v : BitVec 64) :
    Shifted img lo top d (s.writeReg w r.toReg v) (t.writeReg w r.toReg v) := by
  refine ⟨?_, ?_⟩
  · rw [hS.eq]; cases r <;> rfl
  · cases r <;> exact hS.mem

theorem Shifted.noSyscalls (hS : Shifted img lo top d s t) :
    Shifted img lo top d (noSyscalls s) (noSyscalls t) := hS.setStatus _

/-- A stack pointer moved by a multiple of 16 keeps its alignment. -/
theorem aligned_sub (x : BitVec 64) {d : Nat} (hd : d % 16 = 0) (hlt : d < 2 ^ 64) :
    ((x - BitVec.ofNat 64 d) &&& 0b1111#64 == 0#64) = (x &&& 0b1111#64 == 0#64) := by
  have key : ∀ y : BitVec 64, (y &&& 0b1111#64 == 0#64) = decide (y.toNat % 16 = 0) := by
    intro y
    have e : (y &&& 0b1111#64).toNat = y.toNat % 16 := by
      rw [BitVec.toNat_and, show (0b1111#64).toNat = 2 ^ 4 - 1 from rfl, Nat.and_two_pow_sub_one_eq_mod]
    rw [Bool.eq_iff_iff, beq_iff_eq, decide_eq_true_eq, ← e]
    constructor
    · intro h; rw [h]; rfl
    · intro h; exact BitVec.eq_of_toNat_eq (by rw [h]; rfl)
  rw [key, key, BitVec.toNat_sub, BitVec.toNat_ofNat, Nat.mod_eq_of_lt hlt]
  have := x.isLt
  congr 1
  apply propext
  omega

/-! ## Loads and stores -/

/-- The amount an access's address moves: `d` through the stack pointer, nothing otherwise. -/
def Base.shift (d : Nat) : Base → Nat
  | .sp => d
  | .reg _ => 0

/-- **A load or store the argument covers**: its `n` bytes from `base + off` lie in the window when
`base` is the stack pointer and in the image otherwise. -/
def accessOk (img : BitVec 64 → Bool) (lo top : Nat) (base : Base) (off : BitVec 64) (n : Nat)
    (s : State) : Bool :=
  (List.range n).all fun j =>
    match base with
    | .sp => inWin lo top (s.readReg64 base.toReg + off + BitVec.ofNat 64 j)
    | .reg _ => img (s.readReg64 base.toReg + off + BitVec.ofNat 64 j)

theorem accessOk_via {base : Base} {off : BitVec 64} {n : Nat}
    (h : accessOk img lo top base off n s = true) :
    ∀ j < n, Via img lo top d (base.shift d) (s.readReg64 base.toReg + off + BitVec.ofNat 64 j) := by
  intro j hj
  have := List.all_eq_true.mp h j (List.mem_range.mpr hj)
  cases base with
  | sp => exact .inr ⟨rfl, this⟩
  | reg r => exact .inl ⟨rfl, this⟩

theorem Shifted.base (L : Layout img lo top d) (hS : Shifted img lo top d s t) (base : Base)
    (off : BitVec 64) :
    t.readReg64 base.toReg + off = s.readReg64 base.toReg + off - BitVec.ofNat 64 (base.shift d) ∧
      checkRegSPAligned t base.toReg = checkRegSPAligned s base.toReg := by
  cases base with
  | sp =>
    refine ⟨?_, ?_⟩
    · show t.sp + off = s.sp + off - _
      rw [hS.sp]; show _ = _ - BitVec.ofNat 64 d; bv_omega
    · show t.spAligned = s.spAligned
      simp only [Arm64Sym.spAligned_eq, hS.sp]
      exact aligned_sub _ L.align L.d_lt
  | reg r =>
    refine ⟨?_, ?_⟩
    · show t.readReg64 r.toReg + off = s.readReg64 r.toReg + off - BitVec.ofNat 64 0
      rw [hS.readReg64 r, show BitVec.ofNat 64 0 = 0#64 from rfl, BitVec.sub_zero]
    · cases r <;> rfl

theorem ldr_shift (L : Layout img lo top d) (hS : Shifted img lo top d s t) {h : State → State}
    {w : RegWidth} {sz : MemWidth} {sg : Bool} {rt : GReg} {base : Base} {off : BitVec 64}
    (hok : accessOk img lo top base off sz.bytes s = true) :
    Shifted img lo top d (execInstWithSvc h (Form.ldr w sz sg rt base off).toInstr s)
      (execInstWithSvc h (Form.ldr w sz sg rt base off).toInstr t) := by
  obtain ⟨hE, hal⟩ := hS.base L base off
  have hag := agree_of_via hS.mem (accessOk_via (d := d) hok)
  simp only [Form.toInstr, execInstWithSvc, execLdr, checkAddrSPAligned, AddrMode.baseReg, evalAddrMode]
  simp only [hal, hE, hag.canRead, hag.readSized]
  rcases Bool.eq_false_or_eq_true (checkRegSPAligned s base.toReg) with ha | ha <;>
    rcases Bool.eq_false_or_eq_true (s.mem.canRead (s.readReg64 base.toReg + off) sz.bytes) with hr | hr <;>
    simp only [ha, hr, Bool.not_true, Bool.not_false, Bool.false_eq_true, ↓reduceIte] <;>
    first | exact hS.setStatus _ | exact (hS.writeReg _ _ _).advancePC

theorem str_shift (L : Layout img lo top d) (hS : Shifted img lo top d s t) {h : State → State}
    {sz : MemWidth} {rt : GReg} {base : Base} {off : BitVec 64}
    (hok : accessOk img lo top base off sz.bytes s = true) :
    Shifted img lo top d (execInstWithSvc h (Form.str sz rt base off).toInstr s)
      (execInstWithSvc h (Form.str sz rt base off).toInstr t) := by
  obtain ⟨hE, hal⟩ := hS.base L base off
  have hv := accessOk_via (d := d) hok
  have hag := agree_of_via hS.mem hv
  simp only [Form.toInstr, execInstWithSvc, execStr, checkAddrSPAligned, AddrMode.baseReg, evalAddrMode]
  simp only [hal, hE, hag.canWrite, hS.readReg64 rt]
  rcases Bool.eq_false_or_eq_true (checkRegSPAligned s base.toReg) with ha | ha <;>
    rcases Bool.eq_false_or_eq_true (s.mem.canWrite (s.readReg64 base.toReg + off) sz.bytes) with hr | hr <;>
    simp only [ha, hr, Bool.not_true, Bool.not_false, Bool.false_eq_true, ↓reduceIte] <;>
    first | exact hS.setStatus _ | exact ⟨by rw [hS.eq]; rfl, hS.mem.writeSized L hv _⟩

/-! ## One step -/

/-- **The check of one reference state's instruction** (see the module documentation). -/
def formOk (img : BitVec 64 → Bool) (lo top : Nat) : Form → State → Bool
  | .ldr _ sz _ _ base off, s => accessOk img lo top base off sz.bytes s
  | .str sz _ base off, s => accessOk img lo top base off sz.bytes s
  | .svc, s =>
    match call s with
    | some (.write ..) => false
    | _ => true
  | _, _ => true

def stepOk (img : BitVec 64 → Bool) (lo top : Nat) (s : State) : Bool :=
  match fetch s with
  | none => true
  | some w =>
    if udfWord w then true
    else
      match Arm64.decode w with
      | none => true
      | some i =>
        match classify i with
        | some f => formOk img lo top f s
        | none => false

/-- The instruction of a covered form keeps the relation. -/
theorem exec_shift (L : Layout img lo top d) (hS : Shifted img lo top d s t) {h : State → State}
    {f : Form} (hok : formOk img lo top f s = true) (hf : f ≠ .svc) :
    Shifted img lo top d (execInstWithSvc h f.toInstr s) (execInstWithSvc h f.toInstr t) := by
  cases hp : f.pure
  · cases f <;> simp only [Form.pure, reduceCtorEq] at hp
    · rw [hS.eq, spAdd_comm]
      exact ⟨rfl, by rw [exec_spAdd]; exact hS.mem⟩
    · rw [hS.eq, spSub_comm]
      exact ⟨rfl, by rw [exec_spSub]; exact hS.mem⟩
    · exact ldr_shift L hS hok
    · exact str_shift L hS hok
    · exact absurd rfl hf
  · have e0 := pure_comm (h := h) hp s.sp s.mem s
    rw [withSM_self] at e0
    rw [hS.eq, pure_comm hp]
    refine ⟨?_, ?_⟩
    · rw [e0]; rfl
    · rw [e0]; exact hS.mem

/-- The reference state's check rules out a `write` at its `svc #0`. -/
theorem stepOk_svc {s : State} (hok : stepOk img lo top s = true) {w : BitVec 32}
    (hf : fetch s = some w) (hu : udfWord w = false) (hd : Arm64.decode w = some svc0) :
    ∀ fd buf count, call s ≠ some (.write fd buf count) := by
  intro fd buf count hc
  have hcl : classify svc0 = some .svc := rfl
  simp only [stepOk, hf, hu, Bool.false_eq_true, ↓reduceIte, hd, hcl, formOk, hc] at hok

/-- An instruction the check accepts has a form. -/
theorem stepOk_inst {s : State} (hok : stepOk img lo top s = true) {w : BitVec 32} {i : Instr}
    (hf : fetch s = some w) (hu : udfWord w = false) (hd : Arm64.decode w = some i) :
    ∃ f, classify i = some f ∧ formOk img lo top f s = true := by
  simp only [stepOk, hf, hu, Bool.false_eq_true, ↓reduceIte, hd] at hok
  split at hok
  · next f hc => exact ⟨f, hc, hok⟩
  · cases hok

/-- **Backward step**: a step of the related state has a step of the reference state with related
successors. -/
theorem step_bwd {page : Nat} (L : Layout img lo top d) (hS : Shifted img lo top d s t)
    (hok : stepOk img lo top s = true) {t' : State} (ht : Step page t t') :
    ∃ s', Step page s s' ∧ Shifted img lo top d s' t' := by
  have run_eq : t.status = s.status := hS.status
  cases ht with
  | svc run hf hu hd hsvc =>
    rw [hS.fetch] at hf
    have hnw := stepOk_svc hok hf hu hd
    cases hsvc with
    | write hc => rw [hS.call] at hc; exact absurd hc (hnw _ _ _)
    | sigpipe hc => rw [hS.call] at hc; exact absurd hc (hnw _ _ _)
    | exitGroup hc =>
      rw [hS.call] at hc
      refine ⟨_, .svc (run_eq ▸ run) hf hu hd (.exitGroup hc), ?_⟩
      rw [show t.readReg64 Reg.x0 = s.readReg64 Reg.x0 from hS.readReg64 (.gpr 0#5)]
      exact hS.setStatus _
    | refuse hc =>
      rw [hS.call] at hc
      exact ⟨_, .svc (run_eq ▸ run) hf hu hd (.refuse hc), hS.noSyscalls⟩
  | inst run hf hu hd hdom =>
    rw [hS.fetch] at hf
    obtain ⟨f, hc, hfo⟩ := stepOk_inst hok hf hu hd
    have he := classify_sound hc
    subst he
    have hne : f ≠ .svc := by rintro rfl; cases hdom
    exact ⟨_, .inst (run_eq ▸ run) hf hu hd hdom, exec_shift L hS hfo hne⟩
  | undefined run hf hu =>
    rw [hS.fetch] at hf
    exact ⟨_, .undefined (run_eq ▸ run) hf hu, hS.setStatus _⟩

/-- **Forward step**: a step of the reference state has a step of the related state with related
successors. -/
theorem step_fwd {page : Nat} (L : Layout img lo top d) (hS : Shifted img lo top d s t)
    (hok : stepOk img lo top s = true) {s' : State} (hs : Step page s s') :
    ∃ t', Step page t t' ∧ Shifted img lo top d s' t' := by
  have run_eq : t.status = s.status := hS.status
  have hft := hS.fetch
  cases hs with
  | svc run hf hu hd hsvc =>
    have hnw := stepOk_svc hok hf hu hd
    rw [← hft] at hf
    cases hsvc with
    | write hc => exact absurd hc (hnw _ _ _)
    | sigpipe hc => exact absurd hc (hnw _ _ _)
    | exitGroup hc =>
      rw [← hS.call] at hc
      refine ⟨_, .svc (run_eq ▸ run) hf hu hd (.exitGroup hc), ?_⟩
      rw [show t.readReg64 Reg.x0 = s.readReg64 Reg.x0 from hS.readReg64 (.gpr 0#5)]
      exact hS.setStatus _
    | refuse hc =>
      rw [← hS.call] at hc
      exact ⟨_, .svc (run_eq ▸ run) hf hu hd (.refuse hc), hS.noSyscalls⟩
  | inst run hf hu hd hdom =>
    obtain ⟨f, hc, hfo⟩ := stepOk_inst hok hf hu hd
    rw [← hft] at hf
    have he := classify_sound hc
    subst he
    have hne : f ≠ .svc := by rintro rfl; cases hdom
    exact ⟨_, .inst (run_eq ▸ run) hf hu hd hdom, exec_shift L hS hfo hne⟩
  | undefined run hf hu =>
    rw [← hft] at hf
    exact ⟨_, .undefined (run_eq ▸ run) hf hu, hS.setStatus _⟩

theorem Shifted.gpr (hS : Shifted img lo top d s t) (i : BitVec 5) :
    t.readReg64 (.gpr i) = s.readReg64 (.gpr i) := hS.readReg64 (.gpr i)

/-- **The launch premise holds of every step from a state related to a checked one.** -/
theorem Shifted.ready {page : Nat} (hS : Shifted img lo top d s t) (hok : stepOk img lo top s = true)
    (t' : State) : StderrReady page t t' := by
  intro w buf count hf hu hd hc
  rw [hS.fetch] at hf
  rw [hS.call] at hc
  exact absurd hc (stepOk_svc hok hf hu hd 2 buf count)

/-- **`Good` holds at every state related to a reference state where it holds.** -/
theorem good_shift {page : Nat} {o : Expected} (L : Layout img lo top d) (hS : Shifted img lo top d s t)
    (hok : s.status = .Running → stepOk img lo top s = true) (hg : Good page o s) : Good page o t where
  progress run := by
    rw [hS.status] at run
    obtain ⟨v, hv⟩ := hg.progress run
    obtain ⟨t', ht, -⟩ := step_fwd L hS (hok run) hv
    exact ⟨t', ht⟩
  noUdf run w hf := by
    rw [hS.status] at run; rw [hS.fetch] at hf; exact hg.noUdf run w hf
  noException msg := by rw [hS.status]; exact hg.noException msg
  stdout := by rw [hS.stdout]; exact hg.stdout
  stderr := by rw [hS.stderr]; exact hg.stderr
  ends hs := by rw [hS.status] at hs ⊢; exact hg.ends hs

/-! ## Covering every related state -/

/-- **The safety claim, carried back through a checked reference step**: if every state related to
each successor of `s` satisfies `AllSafe`, and `G` holds at every state related to `s`, every state
related to `s` satisfies `AllSafe`. -/
theorem safe_cover {page : Nat} {G : State → Prop} (L : Layout img lo top d)
    (hok : stepOk img lo top s = true) (hg : ∀ t, Shifted img lo top d s t → G t)
    (hn : ∀ s', Step page s s' → ∀ t', Shifted img lo top d s' t' → AllSafe page G t')
    (hS : Shifted img lo top d s t) : AllSafe page G t :=
  AllSafe.step (hg t hS) fun t' ht =>
    let ⟨s', hs, hS'⟩ := step_bwd L hS hok ht
    hn s' hs t' hS'

/-- **The claim under the launch premise, carried back through a checked reference step that has a
successor** (so the reference state is running). -/
theorem ready_cover {page b : Nat} {P : State → Prop} (L : Layout img lo top d)
    (hok : stepOk img lo top s = true) (hex : ∃ s', Step page s s')
    (hn : ∀ s', Step page s s' → ∀ t', Shifted img lo top d s' t' → AllReady page b P t')
    (hS : Shifted img lo top d s t) : AllReady page (b + 1) P t := by
  obtain ⟨s', hs⟩ := hex
  have run : s.status = .Running := Classical.byContradiction fun hne => not_step_of_stopped hne hs
  obtain ⟨t', ht, -⟩ := step_fwd L hS hok hs
  refine AllReady.step (by rw [hS.status]; exact run) ⟨t', ht, hS.ready hok t'⟩ fun t'' ht' _ => ?_
  obtain ⟨s'', hs', hS''⟩ := step_bwd L hS hok ht'
  exact hn s'' hs' t'' hS''

/-! ## The write loop at every related state -/

/-- **The reference checks that carry `writeAllCall` to every related state**: the frame lies in the
window, and the `n > 0` bytes of the buffer lie in the image, below `2^64`. -/
def wallOk (img : BitVec 64 → Bool) (lo top : Nat) (be : Backend) (t : State) : Bool :=
  (List.range be.frame).all (fun j => inWin lo top (t.sp - BitVec.ofNat 64 be.frame + BitVec.ofNat 64 j)) &&
    decide (0 < (t.readReg64 (.gpr 1#5)).toNat) &&
    decide ((t.readReg64 (.gpr 0#5)).toNat + (t.readReg64 (.gpr 1#5)).toNat ≤ 2 ^ 64) &&
    (List.range (t.readReg64 (.gpr 1#5)).toNat).all
      (fun j => img (BitVec.ofNat 64 ((t.readReg64 (.gpr 0#5)).toNat + j)))

theorem MemShift.blAt {ms mt : Memory} (h : MemShift img lo top d ms mt) (a : BitVec 64) :
    blAt mt a = blAt ms a := by
  unfold Arm64WriteAll.blAt; rw [h.decodedAt]

theorem MemShift.tailAt {ms mt : Memory} (h : MemShift img lo top d ms mt) (tail : Tail)
    (code : BitVec 16) (R : BitVec 64) : tailAt tail code mt R = tailAt tail code ms R := by
  unfold Arm64WriteAll.tailAt
  rw [h.blAt]
  simp only [h.codeAt, h.udfAt]

theorem writeAllCall_shift {page : Nat} {be : Backend} {u : State} (L : Layout img lo top d)
    (hS : Shifted img lo top d t u) (h : writeAllCall be page t = true)
    (hw : wallOk img lo top be t = true) : writeAllCall be page u = true := by
  simp only [wallOk, Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true, List.mem_range] at hw
  obtain ⟨⟨⟨hwin, hn⟩, hlt⟩, himg⟩ := hw
  unfold writeAllCall at h ⊢
  rw [hS.pc, hS.mem.blAt]
  split at h
  · next wr hbl =>
    simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq] at h ⊢
    obtain ⟨⟨⟨⟨⟨⟨⟨⟨run, hcode⟩, hstub⟩, hal⟩, hsep⟩, hF⟩, hmax⟩, hrd⟩, hwr⟩ := h
    have eS : u.sp - BitVec.ofNat 64 be.frame =
        t.sp - BitVec.ofNat 64 be.frame - BitVec.ofNat 64 d := by
      rw [hS.sp]; bv_omega
    have hpos : 0 < be.frame := by cases be <;> decide
    have h0 := hwin 0 hpos
    rw [show BitVec.ofNat 64 0 = 0#64 from rfl, BitVec.add_zero] at h0
    have eN : (t.sp - BitVec.ofNat 64 be.frame - BitVec.ofNat 64 d).toNat =
        (t.sp - BitVec.ofNat 64 be.frame).toNat - d := L.sub_toNat h0
    simp only [inWin, decide_eq_true_eq] at h0
    have hlast := L.below _ (himg _ (Nat.sub_lt hn Nat.one_pos))
    rw [BitVec.toNat_ofNat, Nat.mod_eq_of_lt (by omega)] at hlast
    have hag : Agree t.mem u.mem (t.sp - BitVec.ofNat 64 be.frame)
        (t.sp - BitVec.ofNat 64 be.frame - BitVec.ofNat 64 d) be.frame :=
      agree_of_via (E := d) hS.mem fun j hj => .inr ⟨rfl, hwin j hj⟩
    have halU := aligned_sub (t.sp - BitVec.ofNat 64 be.frame) L.align L.d_lt
    rw [hal] at halU
    rw [eS, hS.gpr, hS.gpr, hS.status, hS.mem.codeAt, hS.mem.codeAt, hag.canRead, hag.canWrite, eN]
    refine ⟨⟨⟨⟨⟨⟨⟨⟨run, hcode⟩, hstub⟩, beq_iff_eq.mp (halU.trans rfl)⟩, .inl (by omega)⟩,
      by omega⟩, hmax⟩, hrd⟩, hwr⟩
  · cases h

/-- **The write loop, then `_exit`, from a checked call**: every execution satisfies `Good`, and
under the launch premise every execution stops in `ReadyEnd` within the loop's and the tail's
steps. -/
theorem writeAll_end {page : Nat} {be : Backend} {o : Expected} {code : BitVec 16} {u : State}
    {bytes : List UInt8} (hw : writeAllCall be page u = true)
    (hb : readBytes u.mem (u.readReg64 (.gpr 0#5)).toNat (u.readReg64 (.gpr 1#5)).toNat = some bytes)
    (ht : tailAt .exit code u.mem (u.readReg64 (.gpr 0x1e#5)) = true)
    (hst : Syscall.exitStatus code.toNat = o.status) (hout : u.stdoutBytes = [])
    (herr : u.stderrBytes ++ bytes.map (·.toBitVec) = o.stderrBits) :
    AllSafe page (Good page o) u ∧
      AllReady page (Tail.cost .exit + be.cost (u.readReg64 (.gpr 1#5)).toNat) (ReadyEnd o) u := by
  refine ⟨Arm64WriteAll.writeAllCall_safe hw hb hout (herr ▸ List.prefix_refl _) fun j v _ hR => ?_,
    Arm64WriteAll.writeAllCall_sound hw hb fun v hR => ?_⟩
  · obtain ⟨e1, e2⟩ := Arm64WriteAll.streams_of_trace hR.trace
    refine Arm64WriteAll.tailAt_safe ht hR hst (by rw [e1, hout]) ?_
    rw [e2, ← herr, List.map_take]
    exact (List.prefix_append_right_inj _).mpr (List.take_prefix _ _)
  · refine (Arm64WriteAll.tailAt_sound ht hR).mono (Nat.le_refl _) fun w ⟨hs, htr⟩ => ?_
    obtain ⟨e1, e2⟩ := Arm64WriteAll.streams_of_trace (w := u) htr
    refine ⟨_, hs, ?_, by rw [e1, hout], by rw [e2, herr]⟩
    show Syscall.exitStatus (BitVec.ofNat 64 code.toNat).toNat = o.status
    rw [BitVec.toNat_ofNat, Nat.mod_eq_of_lt (by have := code.isLt; omega)]; exact hst

/-! ## The reference state -/

section Reference

open Concrete.NativeImage.Elf64 (Profile Headers)
open Concrete.NativeImage.LinuxEntry (Cell EntryState Launch Admissible stackPointer cellAt entryState)

/-- The image's segments where the reader loads them, nothing elsewhere. -/
def segCell (p : Profile) (h : Headers) (get : Nat → Option UInt8) (addr : Nat) : Cell :=
  match h.segmentAt p.pageSize addr with
  | some s => .data (s.loadedByte get p.pageSize addr) s.writable s.executable
  | none => .unmapped

/-- The reference address space: the window `[lo, top)` zero and read-write, the segments
elsewhere. -/
def refCell (p : Profile) (h : Headers) (get : Nat → Option UInt8) (lo top addr : Nat) : Cell :=
  if lo ≤ addr ∧ addr < top then .data 0 true false else segCell p h get addr

/-- **The reference state**: at the image's entry, the stack pointer at `top`, the address space
`refCell`. -/
def refState (p : Profile) (h : Headers) (get : Nat → Option UInt8) (lo top : Nat) : State :=
  ofEntry ⟨h.entry, top, refCell p h get lo top⟩ fun _ => 0#8

/-- The image's addresses: those in a segment's pages. -/
def imgAt (p : Profile) (h : Headers) (a : BitVec 64) : Bool := (h.segmentAt p.pageSize a.toNat).isSome

theorem segmentAt_mem {p : Profile} {h : Headers} {addr : Nat} {s : Elf64.Segment}
    (hs : h.segmentAt p.pageSize addr = some s) :
    s ∈ h.segments ∧ s.pageStart p.pageSize ≤ addr ∧ addr < s.pageEnd p.pageSize := by
  have hm := List.mem_of_find?_eq_some hs
  have hc := List.find?_some hs
  simp only [Elf64.Segment.pagesContain, decide_eq_true_eq] at hc
  exact ⟨hm, hc⟩

theorem segmentAt_none {p : Profile} {h : Headers} {lo addr : Nat}
    (hseg : h.segments.all (fun s => decide (s.pageEnd p.pageSize ≤ lo)) = true) (ha : lo ≤ addr) :
    h.segmentAt p.pageSize addr = none := by
  cases hs : h.segmentAt p.pageSize addr with
  | none => rfl
  | some s =>
    obtain ⟨hm, -, hlt⟩ := segmentAt_mem hs
    have := List.all_eq_true.mp hseg s hm
    simp only [decide_eq_true_eq] at this
    omega

theorem entryMemory_cells (st : EntryState) (v : BitVec 64 → BitVec 8) (a : BitVec 64) :
    (entryMemory st v).cells a = match st.cell a.toNat with
      | .unmapped => none
      | .data b w x => some (some (cellPerm w x), b.toBitVec)
      | .opaque => some (some Perm.ro, v a) := rfl

theorem perm_x_of_cell {st : EntryState} {v : BitVec 64 → BitVec 8} {a : BitVec 64}
    (h : st.cell a.toNat = .unmapped ∨ st.cell a.toNat = .opaque ∨ ∃ b w, st.cell a.toNat = .data b w false) :
    ((entryMemory st v).perm a).x = false := by
  unfold Memory.perm
  rw [entryMemory_cells]
  rcases h with h | h | ⟨b, w, h⟩ <;> rw [h] <;> rfl

theorem segCell_cases (p : Profile) (h : Headers) (get : Nat → Option UInt8) {addr : Nat}
    (hn : h.segmentAt p.pageSize addr = none) : segCell p h get addr = .unmapped := by
  simp only [segCell, hn]

/-- Every image address lies below the stack mapping of an admissible launch. -/
theorem img_below {p : Profile} {h : Headers} {l : Launch} (adm : Admissible .aarch64 p h l)
    {a : BitVec 64} (ha : imgAt p h a = true) : a.toNat < l.stackLow := by
  simp only [imgAt, Option.isSome_iff_exists] at ha
  obtain ⟨s, hs⟩ := ha
  obtain ⟨hm, -, hlt⟩ := segmentAt_mem hs
  have := List.all_eq_true.mp adm.aboveSegments s hm
  simp only [decide_eq_true_eq] at this
  omega

/-- A window above every segment's pages holds no image address. -/
theorem winApart_of {p : Profile} {h : Headers} {lo top : Nat}
    (hseg : h.segments.all (fun s => decide (s.pageEnd p.pageSize ≤ lo)) = true) (a : BitVec 64)
    (h1 : lo ≤ a.toNat) (_ : a.toNat < top) : imgAt p h a = false := by
  simp only [imgAt, segmentAt_none hseg h1, Option.isSome_none]

/-- **The stack pointer of a launch, from `top`**: `top - (top - sp) = sp`. -/
theorem entry_sp {p : Profile} {h : Headers} {l : Launch} {top : Nat} (adm : Admissible .aarch64 p h l)
    (wf : p.WellFormed) (htop : top < 2 ^ 64) (htopT : l.stackTop ≤ top) :
    BitVec.ofNat 64 top - BitVec.ofNat 64 (top - stackPointer .aarch64 p h l) =
      BitVec.ofNat 64 (stackPointer .aarch64 p h l) := by
  have lay := LinuxEntry.layout adm wf
  have hlen := LinuxEntry.stackBytes_length lay
  have := lay.low_le_sp; have := lay.frame_le; have := lay.random_platform
  have := lay.platform_top; have := lay.top_le_args; have := lay.args_top
  apply BitVec.eq_of_toNat_eq
  rw [BitVec.toNat_sub, BitVec.toNat_ofNat, BitVec.toNat_ofNat, BitVec.toNat_ofNat,
    Nat.mod_eq_of_lt htop, Nat.mod_eq_of_lt (by omega : top - stackPointer .aarch64 p h l < 2 ^ 64),
    Nat.mod_eq_of_lt (by omega : stackPointer .aarch64 p h l < 2 ^ 64)]
  omega

/-- **At an image address, an admissible launch's entry memory holds the reference memory's
cell**, for every choice of the vDSO's bytes and a window above every segment's pages. -/
theorem entry_image {p : Profile} {h : Headers} {get : Nat → Option UInt8} {l : Launch} {lo top : Nat}
    (vdso : BitVec 64 → BitVec 8) (adm : Admissible .aarch64 p h l)
    (hseg : h.segments.all (fun s => decide (s.pageEnd p.pageSize ≤ lo)) = true) {a : BitVec 64}
    (ha : imgAt p h a = true) :
    (ofEntry (entryState .aarch64 p h get l) vdso).mem.cells a = (refState p h get lo top).mem.cells a := by
  have hb := img_below adm ha
  have hvd : (l.vdso.any (·.contains a.toNat)) = false := by
    cases hl : l.vdso with
    | none => rfl
    | some v =>
      have hv := adm.vdso
      unfold LinuxEntry.vdsoAdmissible at hv
      rw [hl] at hv
      simp only [LinuxEntry.vdsoOk, Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true] at hv
      simp only [imgAt, Option.isSome_iff_exists] at ha
      obtain ⟨s, hs⟩ := ha
      obtain ⟨hm, hlo', hlt⟩ := segmentAt_mem hs
      have := hv.2 s hm
      simp only [Option.any_some, LinuxEntry.Vdso.contains, decide_eq_false_iff_not]
      omega
  have hwin : ¬(lo ≤ a.toNat ∧ a.toNat < top) := by
    intro hw; have := winApart_of (top := top) hseg a hw.1 hw.2; rw [ha] at this; cases this
  have hst : ¬(l.stackLow ≤ a.toNat ∧ a.toNat < l.stackTop) := by omega
  have e1 : (entryState .aarch64 p h get l).cell a.toNat = segCell p h get a.toNat := by
    simp only [entryState, cellAt, hst, ↓reduceIte, hvd, Bool.false_eq_true]; rfl
  have e2 : (⟨h.entry, top, refCell p h get lo top⟩ : EntryState).cell a.toNat =
      segCell p h get a.toNat := by
    simp only [refCell, hwin, ↓reduceIte]
  show (entryMemory _ vdso).cells a = (entryMemory _ _).cells a
  rw [entryMemory_cells, entryMemory_cells, e1, e2]
  unfold segCell
  cases h.segmentAt p.pageSize a.toNat <;> rfl

/-- Outside the image, the reference memory has no executable byte. -/
theorem ref_nx {p : Profile} {h : Headers} {get : Nat → Option UInt8} {lo top : Nat} {a : BitVec 64}
    (ha : imgAt p h a = false) : ((refState p h get lo top).mem.perm a).x = false := by
  apply perm_x_of_cell
  show refCell p h get lo top a.toNat = _ ∨ refCell p h get lo top a.toNat = _ ∨ _
  by_cases hw : lo ≤ a.toNat ∧ a.toNat < top
  · exact .inr (.inr ⟨0, true, by simp only [refCell, hw, and_self, ↓reduceIte]⟩)
  · simp only [imgAt] at ha
    cases hs : h.segmentAt p.pageSize a.toNat with
    | none => exact .inl (by simp only [refCell, hw, ↓reduceIte]; exact segCell_cases p h get hs)
    | some s => simp [hs] at ha

/-- Outside the image, a launch's entry memory has no executable byte. -/
theorem entry_nx {p : Profile} {h : Headers} {get : Nat → Option UInt8} {l : Launch}
    (vdso : BitVec 64 → BitVec 8) {a : BitVec 64} (ha : imgAt p h a = false) :
    ((ofEntry (entryState .aarch64 p h get l) vdso).mem.perm a).x = false := by
  apply perm_x_of_cell
  show cellAt .aarch64 p h get l a.toNat = _ ∨ cellAt .aarch64 p h get l a.toNat = _ ∨ _
  by_cases h1 : l.stackLow ≤ a.toNat ∧ a.toNat < l.stackTop
  · exact .inr (.inr ⟨_, true, LinuxEntry.cellAt_stack h1.1 h1.2⟩)
  · by_cases h2 : l.vdso.any (·.contains a.toNat) = true
    · exact .inr (.inl (by simp only [cellAt, h1, h2, ↓reduceIte]))
    · simp only [imgAt] at ha
      cases hs : h.segmentAt p.pageSize a.toNat with
      | none => exact .inl (by simp only [cellAt, h1, h2, hs, ↓reduceIte, Bool.false_eq_true])
      | some s => simp [hs] at ha

/-- **Every admissible launch with `top - lo` bytes of stack mapped below its stack pointer is
related to the reference state**, for every choice of the vDSO's bytes, with the shift
`top - stackPointer`, when the window lies above every segment's pages and `top` is a multiple of 16
below `2^64` at or above the stack mapping's end. -/
theorem entry_shifted {p : Profile} {h : Headers} {get : Nat → Option UInt8} {l : Launch} {lo top : Nat}
    (vdso : BitVec 64 → BitVec 8) (adm : Admissible .aarch64 p h l) (wf : p.WellFormed)
    (hroom : l.stackLow + (top - lo) ≤ stackPointer .aarch64 p h l)
    (hlo : lo ≤ top) (htop : top < 2 ^ 64) (htopT : l.stackTop ≤ top) (h16 : top % 16 = 0)
    (hseg : h.segments.all (fun s => decide (s.pageEnd p.pageSize ≤ lo)) = true) :
    Shifted (imgAt p h) lo top (top - stackPointer .aarch64 p h l) (refState p h get lo top)
        (ofEntry (entryState .aarch64 p h get l) vdso) ∧
      Layout (imgAt p h) lo top (top - stackPointer .aarch64 p h l) := by
  have lay := LinuxEntry.layout adm wf
  have hlen := LinuxEntry.stackBytes_length lay
  have hsp16 := lay.sp_aligned
  have hlowsp := lay.low_le_sp
  have L : Layout (imgAt p h) lo top (top - stackPointer .aarch64 p h l) := by
    refine ⟨by omega, hlo, by omega, by omega, winApart_of hseg, fun a ha => ?_, by omega⟩
    have := img_below adm ha; omega
  refine ⟨⟨?_, ?_⟩, L⟩
  · show _ = withSM (BitVec.ofNat 64 top - _) _ _
    rw [entry_sp adm wf htop htopT]; rfl
  · refine ⟨fun a ha => entry_image vdso adm hseg ha, fun a ha => ?_, fun a ha => ref_nx ha,
      fun a ha => entry_nx vdso ha⟩
    -- a window address: zero and read-write in both
    have e := L.sub_toNat ha
    simp only [inWin, decide_eq_true_eq] at ha
    have e1 := LinuxEntry.cell_below_sp (get := get) lay
      (addr := (a - BitVec.ofNat 64 (top - stackPointer .aarch64 p h l)).toNat) (by omega) (by omega)
    have e2 : (⟨h.entry, top, refCell p h get lo top⟩ : EntryState).cell a.toNat = .data 0 true false := by
      simp only [refCell, ha, and_self, ↓reduceIte]
    show (entryMemory _ vdso).cells _ = (entryMemory _ _).cells a
    rw [entryMemory_cells, entryMemory_cells, e1, e2]

end Reference

/-! Equation owner lines (import fidelity, `scripts/checks/compiler/import_fidelity.sh`). -/
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Launch.Base.shift.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Launch.Base.shift.eq_2
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Launch.Base.toReg.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Launch.Base.toReg.eq_2
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Launch.GReg.toReg.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Launch.GReg.toReg.eq_2

end Concrete.NativeImage.Arm64Launch
