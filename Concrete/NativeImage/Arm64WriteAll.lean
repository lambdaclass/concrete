import Concrete.NativeImage.Arm64Sym

/-!
# The runtime's write loop, under every schedule of short writes (R-0754)

`concrete_rt_write_all(buf, n)` is the runtime's loop that writes a buffer to stderr: it calls the
`write` stub with what is left and advances by what each call returns, until nothing is left or a
call returns `≤ 0`.
The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.
It admits several counts at a `write`, so the executions of one call of `write_all` branch there;
there are exponentially many schedules, and a kernel evaluation can follow only one. This file proves the
loop once, for every schedule, by following the vendored evaluator on symbolic states
(`Concrete.NativeImage.Arm64Sym`), for the code each backend emits:

- `llvmBody`, `lcbBody`: the expected instruction tables of the LLVM and LCB backends' `write_all`,
  at offsets from the entry; `codeAt` compares each entry with the vendored decode of the word at
  that offset in memory, and the `bl` to `write` is a parameter, read from memory by the call
  check below.
  `writeStub` is the `write` stub, `exitCall` and `exitStub` the return path to `_exit`.
- `Body`: a table checked in memory (`codeAt`) and a 16-byte-aligned frame base; `Body.inst`,
  `Body.ldr64`, … conclude `AllReady` at a state at one instruction of it from `AllReady` at its
  successors, the state's frame (`Frame`) a separate premise. `inst_at` and `exit_at` take the
  code check `codeAt M B tbl = true` in place of `Body` and no alignment premise; their `ha` is the
  state's running status, `Frame M S F s.mem` and program counter `B + off`.
- `LlvmHead`, `LcbHead`: the loop head with `j` of the `n` bytes delivered: the frame slots holding
  `buf + j`, `n - j` and the return address, the trace extended by the first `j` bytes.
- `llvm_iter`, `lcb_iter`: one iteration: from a continuation giving bounded `AllReady` at the
  head at every `j'` with `j < j' ≤ n`, bounded `AllReady` at the head at `j < n`; the `write` is
  the stub's `svc #0` making `write(2, buf + j, n - j)`, followed for every positive count `k` it
  delivers (`AllReady.write2`), and the compare of the return with zero takes the branch that
  continues, as `0 < k < 2^63`. `llvm_done`, `lcb_done`: at `j = n`, bounded `AllReady` from a
  continuation valid at every `Returned` state (running at `x30`, the frame popped, memory changed
  only in the frame). `llvm_loop`, `lcb_loop`: induction on `n - j`.
  `llvm_writeAll`, `lcb_writeAll`: bounded `AllReady` at the entry, through the prologue and the
  loop, from a continuation valid at every `Returned` state.
- `exit_tail`: from the return, `mov w0, #code; bl _exit; mov x8, #94; svc #0` exits with `code`;
  `udf_tail`: the same with a UDF word at `_exit`, killed by `SIGILL`.
- `tailAt`: a check a kernel evaluation decides on the state a run reaches
  (`ConcreteChecks.NativeImage.RunControls`), consumed by `tailAt_sound`.

The entry of `write_all` is the target of the `bl` that `Arm64WriteAll.callsWriteAll` checks, stated in its documentation.
The write loop's theorem is `Arm64WriteAll.writeAllCall_sound`, stated with its premises in its documentation.

The step bound is linear in `n`: 25 steps an iteration for LLVM, 42 for LCB (`Backend.cost`).
-/

namespace Concrete.NativeImage.Arm64WriteAll

open Arm64
open Concrete.NativeImage.Arm64Svc Concrete.NativeImage.Arm64Run Concrete.NativeImage.Arm64Sym

/-- The expected instruction table of the LLVM backend's `concrete_rt_write_all`, offsets from its
entry, which `codeAt` compares with memory; `wr` is the `bl` to `write`. -/
def llvmBody (wr : BitVec 64) : List (Nat × Instr) := [
  (0x00, .addSubImm .W64 .SUB .sp .sp 0x040#12 false),
  (0x04, .str .X64 (.gpr 0x1e#5) (.Offset .sp 0x30#64)),
  (0x08, .str .X64 (.gpr 0#5) (.Offset .sp 0x20#64)),
  (0x0c, .str .X64 (.gpr 1#5) (.Offset .sp 0x28#64)),
  (0x10, .b 0x4#64),
  (0x14, .ldr .W64 .X64 false (.gpr 9#5) (.Offset .sp 0x20#64)),
  (0x18, .ldr .W64 .X64 false (.gpr 8#5) (.Offset .sp 0x28#64)),
  (0x1c, .str .X64 (.gpr 8#5) (.Offset .sp 0x10#64)),
  (0x20, .str .X64 (.gpr 9#5) (.Offset .sp 0x18#64)),
  (0x24, .cbz .W64 false (.gpr 8#5) 0x48#64),
  (0x28, .b 0x4#64),
  (0x2c, .ldr .W64 .X64 false (.gpr 2#5) (.Offset .sp 0x10#64)),
  (0x30, .ldr .W64 .X64 false (.gpr 1#5) (.Offset .sp 0x18#64)),
  (0x34, .moveWide .W32 .MOVZ (.gpr 0#5) 0x0002#16 0),
  (0x38, .bl wr),
  (0x3c, .str .X64 (.gpr 0#5) (.Offset .sp 0x8#64)),
  (0x40, .addSubImm .W64 .SUBS (.gpr 8#5) (.gpr 0#5) 0x000#12 false),
  (0x44, .bCond .LE 0x28#64),
  (0x48, .b 0x4#64),
  (0x4c, .ldr .W64 .X64 false (.gpr 8#5) (.Offset .sp 0x10#64)),
  (0x50, .ldr .W64 .X64 false (.gpr 0xa#5) (.Offset .sp 0x8#64)),
  (0x54, .ldr .W64 .X64 false (.gpr 9#5) (.Offset .sp 0x18#64)),
  (0x58, .addSubShift .W64 .ADD (.gpr 9#5) (.gpr 9#5) (.gpr 0xa#5) .LSL 0),
  (0x5c, .addSubShift .W64 .SUBS (.gpr 8#5) (.gpr 8#5) (.gpr 0xa#5) .LSL 0),
  (0x60, .str .X64 (.gpr 9#5) (.Offset .sp 0x20#64)),
  (0x64, .str .X64 (.gpr 8#5) (.Offset .sp 0x28#64)),
  (0x68, .b 0xffffffffffffffac#64),
  (0x6c, .ldr .W64 .X64 false (.gpr 0x1e#5) (.Offset .sp 0x30#64)),
  (0x70, .addSubImm .W64 .ADD .sp .sp 0x040#12 false),
  (0x74, .ret (.gpr 0x1e#5))]

/-- The `write` stub: `mov x8, #64; svc #0; ret`. -/
def writeStub : List (Nat × Instr) := [
  (0x0, .moveWide .W64 .MOVZ (.gpr 8#5) 0x0040#16 0),
  (0x4, svc0),
  (0x8, .ret (.gpr 0x1e#5))]

variable {page b : Nat} {P : State → Prop} {M : Memory} {S B : BitVec 64} {F : Nat} {s : State}
  {tbl : List (Nat × Instr)}

/-! ## Symbolic steps

`Body M S B F tbl`: the entries of `tbl` checked against the vendored decode at their offsets from
`B` in `M` (`codeAt`), and the frame base `S` 16-byte aligned; `F` is not constrained by `Body`.
Each rule concludes `AllReady page (b + 1) P s` for a state `s` at offset `off`, from its premise
`ha` (the state's status, `Frame M S F s.mem`, program counter, and stack pointer for a load or
store), the instruction's own conditions (for a load or store, the slot inside `F`), and
`AllReady page b P` at the successor, written out as the vendored evaluator computes it; the
`write` rule takes one such continuation for every positive count up to the requested one. A proof
applies a rule and normalizes the state with the simplifier and its hypotheses (`simp [*]`), which
reads the frame slots back. -/

/-- A table checked in `M` at `B`, and an aligned frame base `S` (the frame is a separate premise). -/
structure Body (M : Memory) (S B : BitVec 64) (F : Nat) (tbl : List (Nat × Instr)) : Prop where
  code : codeAt M B tbl = true
  align : S &&& 0b1111#64 = 0#64

/-- `AllReady` at a state at offset `off` of `tbl`, checked at `B`, from `AllReady` at the
vendored evaluator's successor, for an instruction in the domain. -/
theorem inst_at (hcode : codeAt M B tbl = true) (off : Nat) {i : Instr}
    (hl : tbl.lookup off = some i) (hdom : inDomain i = true)
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off)
    (h : AllReady page b P (execInstWithSvc noSyscalls i s)) : AllReady page (b + 1) P s :=
  AllReady.code ha.1 ha.2.1 (ha.2.2 ▸ codeAt_lookup hcode hl) hdom h

/-- `AllReady page 1 P` at the `svc #0` of an `exit_group` at offset `off` of `tbl`, checked at
`B`, when `P` holds of the exited state. -/
theorem exit_at (hcode : codeAt M B tbl = true) (off : Nat) (hl : tbl.lookup off = some svc0)
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off)
    {code : Nat} (hc : call s = some (.exitGroup code))
    (hp : P (s.setStatus (.Exited (s.readReg64 Arm64.Reg.x0)))) : AllReady page 1 P s := by
  obtain ⟨w, hw, hu, hd⟩ := ha.2.1.fetch_of_decodedAt (ha.2.2 ▸ codeAt_lookup hcode hl)
  exact AllReady.exit ha.1 hw hu hd hc hp

namespace Body

theorem inst (hb : Body M S B F tbl) (off : Nat) {i : Instr} (hl : tbl.lookup off = some i)
    (hdom : inDomain i = true)
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off)
    (h : AllReady page b P (execInstWithSvc noSyscalls i s)) : AllReady page (b + 1) P s :=
  inst_at hb.code off hl hdom ha h

theorem ldr64 (hb : Body M S B F tbl) (off : Nat) {t : BitVec 5} {c : Nat}
    (hl : tbl.lookup off = some (.ldr .W64 .X64 false (.gpr t) (.Offset .sp (BitVec.ofNat 64 c))))
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off ∧ s.sp = S)
    (hc : c + 8 ≤ F)
    (h : AllReady page b P ((s.writeReg64 (.gpr t) (s.mem.read64 (S + BitVec.ofNat 64 c))).advancePC)) :
    AllReady page (b + 1) P s :=
  hb.inst off hl rfl ⟨ha.1, ha.2.1, ha.2.2.1⟩ (by
    rw [exec_ldr64_frame t ha.2.1 ha.2.2.2 hb.align hc]; exact h)

theorem ldr32 (hb : Body M S B F tbl) (off : Nat) {t : BitVec 5} {c : Nat}
    (hl : tbl.lookup off = some (.ldr .W32 .W32 false (.gpr t) (.Offset .sp (BitVec.ofNat 64 c))))
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off ∧ s.sp = S)
    (hc : c + 4 ≤ F)
    (h : AllReady page b P ((s.writeReg64 (.gpr t)
      ((s.mem.read32 (S + BitVec.ofNat 64 c)).zeroExtend 64)).advancePC)) :
    AllReady page (b + 1) P s :=
  hb.inst off hl rfl ⟨ha.1, ha.2.1, ha.2.2.1⟩ (by
    rw [exec_ldr32_frame t ha.2.1 ha.2.2.2 hb.align hc]; exact h)

theorem str64 (hb : Body M S B F tbl) (off : Nat) {t : BitVec 5} {c : Nat}
    (hl : tbl.lookup off = some (.str .X64 (.gpr t) (.Offset .sp (BitVec.ofNat 64 c))))
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off ∧ s.sp = S)
    (hc : c + 8 ≤ F)
    (h : AllReady page b P ((s.setMem (s.mem.write64 (S + BitVec.ofNat 64 c)
      (s.readReg64 (.gpr t)))).advancePC)) :
    AllReady page (b + 1) P s :=
  hb.inst off hl rfl ⟨ha.1, ha.2.1, ha.2.2.1⟩ (by
    rw [exec_str64_frame t ha.2.1 ha.2.2.2 hb.align hc]; exact h)

theorem str32 (hb : Body M S B F tbl) (off : Nat) {t : BitVec 5} {c : Nat}
    (hl : tbl.lookup off = some (.str .W32 (.gpr t) (.Offset .sp (BitVec.ofNat 64 c))))
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off ∧ s.sp = S)
    (hc : c + 4 ≤ F)
    (h : AllReady page b P ((s.setMem (s.mem.write32 (S + BitVec.ofNat 64 c)
      ((s.readReg64 (.gpr t)).truncate 32))).advancePC)) :
    AllReady page (b + 1) P s :=
  hb.inst off hl rfl ⟨ha.1, ha.2.1, ha.2.2.1⟩ (by
    rw [exec_str32_frame t ha.2.1 ha.2.2.2 hb.align hc]; exact h)

/-- The `svc #0` of a `write(2, buf, count)` with `0 < count ≤ MAX_RW_COUNT` and the `count` bytes
readable: `AllReady` from a continuation at the successor of every delivered count `0 < k ≤ count`. -/
theorem write (hb : Body M S B F tbl) (off : Nat) (hl : tbl.lookup off = some svc0)
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off)
    {buf count : Nat} {bytes : List UInt8}
    (hc : call s = some (.write 2 buf count)) (hpos : 0 < count)
    (hmax : count ≤ Syscall.maxRwCount page) (hbytes : readBytes s.mem buf count = some bytes)
    (h : ∀ k, 0 < k → k ≤ count → AllReady page b P (afterWrite s 2 (bytes.take k) (.delivered k))) :
    AllReady page (b + 1) P s := by
  obtain ⟨w, hw, hu, hd⟩ := ha.2.1.fetch_of_decodedAt (ha.2.2 ▸ codeAt_lookup hb.code hl)
  exact AllReady.write2 ha.1 hw hu hd hc hpos hmax hbytes h

end Body

/-- `write(2, buf, count)` in the registers. -/
theorem call_write {s : State} {a c : Nat} (h8 : s.readReg64 (.gpr 8#5) = 64#64)
    (h0 : s.readReg64 (.gpr 0#5) = 2#64) (h1 : s.readReg64 (.gpr 1#5) = BitVec.ofNat 64 a)
    (h2 : s.readReg64 (.gpr 2#5) = BitVec.ofNat 64 c) (ha : a < 2 ^ 64) (hc : c < 2 ^ 64) :
    call s = some (.write 2 a c) := by
  unfold call
  rw [show Arm64.Reg.x8 = .gpr 8#5 from rfl, show Arm64.Reg.x0 = .gpr 0#5 from rfl,
    show Arm64.Reg.x1 = .gpr 1#5 from rfl, show Arm64.Reg.x2 = .gpr 2#5 from rfl, h8, h0, h1, h2]
  simp only [BitVec.toNat_ofNat, Nat.mod_eq_of_lt ha, Nat.mod_eq_of_lt hc, Nat.reducePow, Nat.reduceMod]
  exact Syscall.decode_write .aarch64 2 a c

/-- With `x8 = 94`, the call decodes to `exit_group` with the low 32 bits of `x0` as its code. -/
theorem call_exit {s : State} (h8 : s.readReg64 (.gpr 8#5) = 94#64) :
    call s = some (.exitGroup (Syscall.low32 (s.readReg64 (.gpr 0#5)).toNat)) := by
  unfold call
  rw [show Arm64.Reg.x8 = .gpr 8#5 from rfl, show Arm64.Reg.x0 = .gpr 0#5 from rfl, h8]
  exact Syscall.decode_exitGroup .aarch64 _ _ _

theorem writeEvents_take (bytes : List UInt8) (j k : Nat) :
    writeEvents 2 (bytes.take j) ++ writeEvents 2 ((bytes.drop j).take k) =
      writeEvents 2 (bytes.take (j + k)) := by
  rw [← writeEvents_append, List.take_add]

theorem ofNat_ne_zero {x : Nat} (h0 : 0 < x) (hx : x < 2 ^ 64) : BitVec.ofNat 64 x ≠ 0#64 := by
  intro e
  have := congrArg BitVec.toNat e
  simp only [BitVec.toNat_ofNat, Nat.mod_eq_of_lt hx] at this
  omega

theorem ofNat_sub {x y : Nat} (h : y ≤ x) (hx : x < 2 ^ 64) :
    BitVec.ofNat 64 x - BitVec.ofNat 64 y = BitVec.ofNat 64 (x - y) := by
  apply BitVec.eq_of_toNat_eq
  simp only [BitVec.toNat_sub, BitVec.toNat_ofNat]
  rw [Nat.mod_eq_of_lt hx, Nat.mod_eq_of_lt (by omega : y < 2 ^ 64), Nat.mod_eq_of_lt (by omega : x - y < 2 ^ 64)]
  omega

theorem msb_ofNat {x : Nat} (h : x < 2 ^ 63) : (BitVec.ofNat 64 x).msb = false := by
  rw [BitVec.msb_eq_false_iff_two_mul_lt, BitVec.toNat_ofNat, Nat.mod_eq_of_lt (by omega)]
  omega

theorem maxRwCount_lt (page : Nat) : Syscall.maxRwCount page < 2 ^ 31 := by
  unfold Syscall.maxRwCount
  have := Nat.div_mul_le_self (2 ^ 31 - 1) page
  omega
/-- What the LLVM loop needs of the image: the body's and the `write` stub's instruction tables,
an aligned base `S` of a `0x40`-byte frame readable and writable in `M`, and a buffer readable as
`bytes`, of at most `MAX_RW_COUNT` bytes, whose addresses differ from the frame's. -/
structure LlvmCtx (page : Nat) (M : Memory) (S B wr : BitVec 64) (buf n : Nat) (bytes : List UInt8) :
    Prop where
  code : codeAt M B (llvmBody wr) = true
  stub : codeAt M (B + BitVec.ofNat 64 0x38 + wr) writeStub = true
  align : S &&& 0b1111#64 = 0#64
  buffer : readBytes M buf n = some bytes
  apart : ∀ i < n, ∀ c < 0x40, BitVec.ofNat 64 (buf + i) ≠ S + BitVec.ofNat 64 c
  max : n ≤ Syscall.maxRwCount page
  frameRead : M.canRead S 0x40 = true
  frameWrite : M.canWrite S 0x40 = true

/-- The loop head of the LLVM `write_all`, `j` of the `n` bytes delivered. -/
structure LlvmHead (M : Memory) (S B R : BitVec 64) (T : List TraceEvent) (buf n : Nat)
    (bytes : List UInt8) (j : Nat) (s : State) : Prop where
  run : s.status = .Running
  pc : s.pc = B + BitVec.ofNat 64 0x14
  sp : s.sp = S
  frame : Frame M S 0x40 s.mem
  ptr : s.mem.read64 (S + BitVec.ofNat 64 0x20) = BitVec.ofNat 64 (buf + j)
  left : s.mem.read64 (S + BitVec.ofNat 64 0x28) = BitVec.ofNat 64 (n - j)
  ret : s.mem.read64 (S + BitVec.ofNat 64 0x30) = R
  trace : s.trace = T ++ writeEvents 2 (bytes.take j)

theorem llvm_iter {R wr : BitVec 64} {T : List TraceEvent} {buf n j bk : Nat} {bytes : List UInt8}
    (cx : LlvmCtx page M S B wr buf n bytes) (hs : LlvmHead M S B R T buf n bytes j s) (hj : j < n)
    (ih : ∀ j' t, j < j' → j' ≤ n → LlvmHead M S B R T buf n bytes j' t →
      AllReady page (bk + 8 + 25 * (n - j')) P t) :
    AllReady page (bk + 8 + 25 * (n - j)) P s := by
  obtain ⟨run, hpc, hsp, hfr, h20, h28, h30, htr⟩ := hs
  have hb : Body M S B 0x40 (llvmBody wr) := ⟨cx.code, cx.align⟩
  have hw : Body M S (B + BitVec.ofNat 64 0x38 + wr) 0x40 writeStub := ⟨cx.stub, cx.align⟩
  have hlen := (readBytes_some cx.buffer).2.1 (by omega)
  have hmax := Nat.lt_of_le_of_lt cx.max (maxRwCount_lt page)
  have hz := ofNat_ne_zero (by omega : 0 < n - j) (by omega)
  rw [show bk + 8 + 25 * (n - j) = bk + 8 + 25 * (n - j - 1) + 25 by omega]
  refine hb.ldr64 0x14 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64 0x18 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64 0x1c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64 0x20 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.inst 0x24 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cbz64]; simp [*]
  refine hb.inst 0x28 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
  refine hb.ldr64 0x2c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64 0x30 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.inst 0x34 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz32]; simp [*]
  refine hb.inst 0x38 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_bl]; simp [*]
  refine hw.inst 0 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz64]; simp [*]
  refine hw.write 4 rfl (by simp (maxDischargeDepth := 16) [*]) (buf := buf + j) (count := n - j) (bytes := bytes.drop j)
    (call_write (by simp (maxDischargeDepth := 16) [*]) (by simp (maxDischargeDepth := 16) [*]) (by simp (maxDischargeDepth := 16) [*]) (by simp (maxDischargeDepth := 16) [*]) (by omega) (by omega))
    (by omega) (by have := cx.max; omega) ?_ ?_
  · rw [Frame.readBytes (M := M) (S := S) (F := 0x40) (by simp (maxDischargeDepth := 16) [*]) (fun i hi c hc => by
      simpa [Nat.add_assoc] using cx.apart (j + i) (by omega) c hc)]
    exact readBytes_drop j cx.buffer (Nat.le_of_lt hj)
  · intro k hk hkn
    have hk0 := ofNat_ne_zero hk (by omega)
    have hmsb := msb_ofNat (x := k) (by omega)
    rw [afterWrite_delivered]
    refine hw.inst 8 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_ret]; simp [*]
    refine hb.str64 0x3c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.inst 0x40 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_subs0]; simp [*]
    refine hb.inst 0x44 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_bCond]; simp [*, ConditionHolds]
    refine hb.inst 0x48 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
    refine hb.ldr64 0x4c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.ldr64 0x50 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.ldr64 0x54 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.inst 0x58 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_add]; simp [*]
    refine hb.inst 0x5c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_subs]; simp [*]
    refine hb.str64 0x60 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.str64 0x64 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.inst 0x68 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
    refine AllReady.mono (by omega) (fun _ h => h)
      (ih (j + k) _ (by omega) (by omega) ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩)
    all_goals simp (maxDischargeDepth := 16) [*]
    · rw [← BitVec.ofNat_add, Nat.add_assoc]
    · rw [ofNat_sub (by omega) (by omega), Nat.sub_sub]
    · exact writeEvents_take bytes j k

/-- The state `write_all` returns in: `R`, the frame popped, every byte of the buffer delivered. -/
structure Returned (M : Memory) (S R : BitVec 64) (F : Nat) (T : List TraceEvent) (bytes : List UInt8)
    (t : State) : Prop where
  run : t.status = .Running
  pc : t.pc = R
  sp : t.sp = S + BitVec.ofNat 64 F
  frame : Frame M S F t.mem
  trace : t.trace = T ++ writeEvents 2 bytes

theorem llvm_done {R wr : BitVec 64} {T : List TraceEvent} {buf n bk : Nat} {bytes : List UInt8}
    (cx : LlvmCtx page M S B wr buf n bytes) (hs : LlvmHead M S B R T buf n bytes n s)
    (hk : ∀ t, Returned M S R 0x40 T bytes t → AllReady page bk P t) :
    AllReady page (bk + 8 + 25 * (n - n)) P s := by
  obtain ⟨run, hpc, hsp, hfr, h20, h28, h30, htr⟩ := hs
  have hb : Body M S B 0x40 (llvmBody wr) := ⟨cx.code, cx.align⟩
  have hn := (readBytes_some cx.buffer).1
  rw [Nat.sub_self] at h28 ⊢
  refine hb.ldr64 0x14 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64 0x18 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64 0x1c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64 0x20 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.inst 0x24 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cbz64]; simp [*]
  refine hb.ldr64 0x6c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.inst 0x70 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_addImm_sp]; simp [*]
  refine hb.inst 0x74 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_ret]; simp [*]
  refine hk _ ⟨?_, ?_, ?_, ?_, ?_⟩
  all_goals simp (maxDischargeDepth := 16) [*]
  rw [← hn, List.take_length]

/-- **The LLVM loop from its head**, `j` bytes delivered: bounded `AllReady` at the head at every
`j ≤ n`, from a continuation valid at every `Returned` state (every byte of the buffer delivered). -/
theorem llvm_loop {R wr : BitVec 64} {T : List TraceEvent} {buf n bk : Nat} {bytes : List UInt8}
    (cx : LlvmCtx page M S B wr buf n bytes)
    (hk : ∀ t, Returned M S R 0x40 T bytes t → AllReady page bk P t) :
    ∀ j t, j ≤ n → LlvmHead M S B R T buf n bytes j t → AllReady page (bk + 8 + 25 * (n - j)) P t
  | j, t, hj, hs => by
    by_cases he : j = n
    · subst he; exact llvm_done cx hs hk
    · exact llvm_iter cx hs (by omega) fun j' t' _ hj' hs' => llvm_loop cx hk j' t' hj' hs'
  termination_by j => n - j

/-- **The LLVM `write_all`, from its entry**: `x0 = buf`, `x1 = n`, `x30 = R`, the stack pointer
`S + 0x40`. -/
theorem llvm_writeAll {R wr : BitVec 64} {buf n bk : Nat} {bytes : List UInt8}
    (cx : LlvmCtx page M S B wr buf n bytes) (run : s.status = .Running) (hm : s.mem = M)
    (hpc : s.pc = B) (hsp : s.sp = S + 0x40#64) (h0 : s.readReg64 (.gpr 0#5) = BitVec.ofNat 64 buf)
    (h1 : s.readReg64 (.gpr 1#5) = BitVec.ofNat 64 n) (h30 : s.readReg64 (.gpr 0x1e#5) = R)
    (hk : ∀ t, Returned M S R 0x40 s.trace bytes t → AllReady page bk P t) :
    AllReady page (bk + 8 + 25 * n + 5) P s := by
  have hb : Body M S B 0x40 (llvmBody wr) := ⟨cx.code, cx.align⟩
  have hfr : Frame M S 0x40 M := Frame.refl cx.frameRead cx.frameWrite
  have hS : S + 0x40#64 - 0x40#64 = S := BitVec.add_sub_cancel _ _
  refine hb.inst 0 rfl rfl (by simp [*]) ?_; rw [exec_subImm_sp]; simp [*]
  refine hb.str64 0x04 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64 0x08 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64 0x0c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.inst 0x10 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
  refine llvm_loop cx hk 0 _ (Nat.zero_le _) ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  all_goals simp (maxDischargeDepth := 16) [*, writeEvents_nil]

/-- The expected instruction table of the LCB backend's `concrete_rt_write_all`, offsets from its
entry, which `codeAt` compares with memory; `wr` is the `bl` to `write`. -/
def lcbBody (wr : BitVec 64) : List (Nat × Instr) := [
  (0x00, .addSubImm .W64 .SUB .sp .sp 0x060#12 false),
  (0x04, .str .X64 (.gpr 0x1e#5) (.Offset .sp 0x58#64)),
  (0x08, .str .X64 (.gpr 0#5) (.Offset .sp 0x0#64)),
  (0x0c, .str .X64 (.gpr 1#5) (.Offset .sp 0x8#64)),
  (0x10, .ldr .W64 .X64 false (.gpr 9#5) (.Offset .sp 0x8#64)),
  (0x14, .str .X64 (.gpr 9#5) (.Offset .sp 0x48#64)),
  (0x18, .ldr .W64 .X64 false (.gpr 9#5) (.Offset .sp 0x0#64)),
  (0x1c, .str .X64 (.gpr 9#5) (.Offset .sp 0x50#64)),
  (0x20, .ldr .W64 .X64 false (.gpr 9#5) (.Offset .sp 0x48#64)),
  (0x24, .str .X64 (.gpr 9#5) (.Offset .sp 0x10#64)),
  (0x28, .ldr .W64 .X64 false (.gpr 9#5) (.Offset .sp 0x50#64)),
  (0x2c, .str .X64 (.gpr 9#5) (.Offset .sp 0x18#64)),
  (0x30, .b 0x4#64),
  (0x34, .ldr .W64 .X64 false (.gpr 9#5) (.Offset .sp 0x10#64)),
  (0x38, .moveWide .W64 .MOVZ (.gpr 0xa#5) 0x0000#16 0),
  (0x3c, .addSubShift .W64 .SUBS .xzr (.gpr 9#5) (.gpr 0xa#5) .LSL 0),
  (0x40, .condSelect .W32 .CSINC (.gpr 9#5) .xzr .xzr .NE),
  (0x44, .str .W32 (.gpr 9#5) (.Offset .sp 0x20#64)),
  (0x48, .ldr .W32 .W32 false (.gpr 9#5) (.Offset .sp 0x20#64)),
  (0x4c, .cbz .W32 false (.gpr 9#5) 0x8#64),
  (0x50, .b 0x88#64),
  (0x54, .b 0x4#64),
  (0x58, .moveWide .W32 .MOVZ (.gpr 0#5) 0x0002#16 0),
  (0x5c, .ldr .W64 .X64 false (.gpr 1#5) (.Offset .sp 0x18#64)),
  (0x60, .ldr .W64 .X64 false (.gpr 2#5) (.Offset .sp 0x10#64)),
  (0x64, .bl wr),
  (0x68, .logicalShift .W64 .ORR (.gpr 9#5) .xzr (.gpr 0#5) .LSL 0),
  (0x6c, .str .X64 (.gpr 9#5) (.Offset .sp 0x28#64)),
  (0x70, .ldr .W64 .X64 false (.gpr 9#5) (.Offset .sp 0x28#64)),
  (0x74, .moveWide .W64 .MOVZ (.gpr 0xa#5) 0x0000#16 0),
  (0x78, .addSubShift .W64 .SUBS .xzr (.gpr 9#5) (.gpr 0xa#5) .LSL 0),
  (0x7c, .condSelect .W32 .CSINC (.gpr 9#5) .xzr .xzr .GT),
  (0x80, .str .W32 (.gpr 9#5) (.Offset .sp 0x30#64)),
  (0x84, .ldr .W32 .W32 false (.gpr 9#5) (.Offset .sp 0x30#64)),
  (0x88, .cbz .W32 false (.gpr 9#5) 0x8#64),
  (0x8c, .b 0x4c#64),
  (0x90, .b 0x4#64),
  (0x94, .ldr .W64 .X64 false (.gpr 9#5) (.Offset .sp 0x18#64)),
  (0x98, .ldr .W64 .X64 false (.gpr 0xa#5) (.Offset .sp 0x28#64)),
  (0x9c, .addSubShift .W64 .ADD (.gpr 9#5) (.gpr 9#5) (.gpr 0xa#5) .LSL 0),
  (0xa0, .str .X64 (.gpr 9#5) (.Offset .sp 0x38#64)),
  (0xa4, .ldr .W64 .X64 false (.gpr 9#5) (.Offset .sp 0x10#64)),
  (0xa8, .ldr .W64 .X64 false (.gpr 0xa#5) (.Offset .sp 0x28#64)),
  (0xac, .addSubShift .W64 .SUB (.gpr 9#5) (.gpr 9#5) (.gpr 0xa#5) .LSL 0),
  (0xb0, .str .X64 (.gpr 9#5) (.Offset .sp 0x40#64)),
  (0xb4, .ldr .W64 .X64 false (.gpr 9#5) (.Offset .sp 0x40#64)),
  (0xb8, .str .X64 (.gpr 9#5) (.Offset .sp 0x48#64)),
  (0xbc, .ldr .W64 .X64 false (.gpr 9#5) (.Offset .sp 0x38#64)),
  (0xc0, .str .X64 (.gpr 9#5) (.Offset .sp 0x50#64)),
  (0xc4, .ldr .W64 .X64 false (.gpr 9#5) (.Offset .sp 0x48#64)),
  (0xc8, .str .X64 (.gpr 9#5) (.Offset .sp 0x10#64)),
  (0xcc, .ldr .W64 .X64 false (.gpr 9#5) (.Offset .sp 0x50#64)),
  (0xd0, .str .X64 (.gpr 9#5) (.Offset .sp 0x18#64)),
  (0xd4, .b 0xffffffffffffff60#64),
  (0xd8, .ldr .W64 .X64 false (.gpr 0x1e#5) (.Offset .sp 0x58#64)),
  (0xdc, .addSubImm .W64 .ADD .sp .sp 0x060#12 false),
  (0xe0, .ret (.gpr 0x1e#5))]

/-- What the LCB loop needs of the image, as `LlvmCtx`, with a frame of `0x60` bytes. -/
structure LcbCtx (page : Nat) (M : Memory) (S B wr : BitVec 64) (buf n : Nat) (bytes : List UInt8) :
    Prop where
  code : codeAt M B (lcbBody wr) = true
  stub : codeAt M (B + BitVec.ofNat 64 0x64 + wr) writeStub = true
  align : S &&& 0b1111#64 = 0#64
  buffer : readBytes M buf n = some bytes
  apart : ∀ i < n, ∀ c < 0x60, BitVec.ofNat 64 (buf + i) ≠ S + BitVec.ofNat 64 c
  max : n ≤ Syscall.maxRwCount page
  frameRead : M.canRead S 0x60 = true
  frameWrite : M.canWrite S 0x60 = true

/-- The loop head of the LCB `write_all`, `j` of the `n` bytes delivered. -/
structure LcbHead (M : Memory) (S B R : BitVec 64) (T : List TraceEvent) (buf n : Nat)
    (bytes : List UInt8) (j : Nat) (s : State) : Prop where
  run : s.status = .Running
  pc : s.pc = B + BitVec.ofNat 64 0x34
  sp : s.sp = S
  frame : Frame M S 0x60 s.mem
  left : s.mem.read64 (S + BitVec.ofNat 64 0x10) = BitVec.ofNat 64 (n - j)
  ptr : s.mem.read64 (S + BitVec.ofNat 64 0x18) = BitVec.ofNat 64 (buf + j)
  ret : s.mem.read64 (S + BitVec.ofNat 64 0x58) = R
  trace : s.trace = T ++ writeEvents 2 (bytes.take j)

theorem lcb_iter {R wr : BitVec 64} {T : List TraceEvent} {buf n j bk : Nat} {bytes : List UInt8}
    (cx : LcbCtx page M S B wr buf n bytes) (hs : LcbHead M S B R T buf n bytes j s) (hj : j < n)
    (ih : ∀ j' t, j < j' → j' ≤ n → LcbHead M S B R T buf n bytes j' t →
      AllReady page (bk + 11 + 42 * (n - j')) P t) :
    AllReady page (bk + 11 + 42 * (n - j)) P s := by
  obtain ⟨run, hpc, hsp, hfr, h10, h18, h58, htr⟩ := hs
  have hb : Body M S B 0x60 (lcbBody wr) := ⟨cx.code, cx.align⟩
  have hw : Body M S (B + BitVec.ofNat 64 0x64 + wr) 0x60 writeStub := ⟨cx.stub, cx.align⟩
  have hlen := (readBytes_some cx.buffer).2.1 (by omega)
  have hmax := Nat.lt_of_le_of_lt cx.max (maxRwCount_lt page)
  have hz := ofNat_ne_zero (by omega : 0 < n - j) (by omega)
  rw [show bk + 11 + 42 * (n - j) = bk + 11 + 42 * (n - j - 1) + 42 by omega]
  refine hb.ldr64 0x34 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.inst 0x38 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz64]; simp [*]
  refine hb.inst 0x3c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cmp0] <;> simp [*]
  refine hb.inst 0x40 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cset]; simp [*, ConditionHolds]
  refine hb.str32 0x44 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr32 0x48 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.inst 0x4c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cbz32]; simp [*]
  refine hb.inst 0x54 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
  refine hb.inst 0x58 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz32]; simp [*]
  refine hb.ldr64 0x5c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64 0x60 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.inst 0x64 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_bl]; simp [*]
  refine hw.inst 0 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz64]; simp [*]
  refine hw.write 4 rfl (by simp (maxDischargeDepth := 16) [*]) (buf := buf + j) (count := n - j) (bytes := bytes.drop j)
    (call_write (by simp [*]) (by simp [*]) (by simp [*]) (by simp [*]) (by omega) (by omega))
    (by omega) (by have := cx.max; omega) ?_ ?_
  · rw [Frame.readBytes (M := M) (S := S) (F := 0x60) (by simp (maxDischargeDepth := 16) [*]) (fun i hi c hc => by
      simpa [Nat.add_assoc] using cx.apart (j + i) (by omega) c hc)]
    exact readBytes_drop j cx.buffer (Nat.le_of_lt hj)
  · intro k hk hkn
    have hk0 := ofNat_ne_zero hk (by omega)
    have hmsb := msb_ofNat (x := k) (by omega)
    rw [afterWrite_delivered]
    refine hw.inst 8 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_ret]; simp [*]
    refine hb.inst 0x68 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_mov]; simp [*]
    refine hb.str64 0x6c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.ldr64 0x70 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.inst 0x74 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz64]; simp [*]
    refine hb.inst 0x78 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cmp0] <;> simp [*]
    refine hb.inst 0x7c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cset]; simp [*, ConditionHolds]
    refine hb.str32 0x80 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.ldr32 0x84 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.inst 0x88 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cbz32]; simp [*]
    refine hb.inst 0x90 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
    refine hb.ldr64 0x94 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.ldr64 0x98 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.inst 0x9c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_add]; simp [*]
    refine hb.str64 0xa0 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.ldr64 0xa4 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.ldr64 0xa8 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.inst 0xac rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_sub]; simp [*]
    refine hb.str64 0xb0 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.ldr64 0xb4 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.str64 0xb8 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.ldr64 0xbc rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.str64 0xc0 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.ldr64 0xc4 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.str64 0xc8 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.ldr64 0xcc rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.str64 0xd0 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.inst 0xd4 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
    refine AllReady.mono (by omega) (fun _ h => h)
      (ih (j + k) _ (by omega) (by omega) ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩)
    all_goals simp (maxDischargeDepth := 16) [*]
    · rw [ofNat_sub (by omega) (by omega), Nat.sub_sub]
    · rw [← BitVec.ofNat_add, Nat.add_assoc]
    · exact writeEvents_take bytes j k

theorem lcb_done {R wr : BitVec 64} {T : List TraceEvent} {buf n bk : Nat} {bytes : List UInt8}
    (cx : LcbCtx page M S B wr buf n bytes) (hs : LcbHead M S B R T buf n bytes n s)
    (hk : ∀ t, Returned M S R 0x60 T bytes t → AllReady page bk P t) :
    AllReady page (bk + 11 + 42 * (n - n)) P s := by
  obtain ⟨run, hpc, hsp, hfr, h10, h18, h58, htr⟩ := hs
  have hb : Body M S B 0x60 (lcbBody wr) := ⟨cx.code, cx.align⟩
  have hn := (readBytes_some cx.buffer).1
  rw [Nat.sub_self] at h10 ⊢
  refine hb.ldr64 0x34 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.inst 0x38 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz64]; simp [*]
  refine hb.inst 0x3c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cmp0] <;> simp [*]
  refine hb.inst 0x40 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cset]; simp [*, ConditionHolds]
  refine hb.str32 0x44 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr32 0x48 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.inst 0x4c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cbz32]; simp [*]
  refine hb.inst 0x50 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
  refine hb.ldr64 0xd8 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.inst 0xdc rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_addImm_sp]; simp [*]
  refine hb.inst 0xe0 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_ret]; simp [*]
  refine hk _ ⟨?_, ?_, ?_, ?_, ?_⟩
  all_goals simp (maxDischargeDepth := 16) [*]
  rw [← hn, List.take_length]

/-- **The LCB loop from its head**, `j` bytes delivered. -/
theorem lcb_loop {R wr : BitVec 64} {T : List TraceEvent} {buf n bk : Nat} {bytes : List UInt8}
    (cx : LcbCtx page M S B wr buf n bytes)
    (hk : ∀ t, Returned M S R 0x60 T bytes t → AllReady page bk P t) :
    ∀ j t, j ≤ n → LcbHead M S B R T buf n bytes j t → AllReady page (bk + 11 + 42 * (n - j)) P t
  | j, t, hj, hs => by
    by_cases he : j = n
    · subst he; exact lcb_done cx hs hk
    · exact lcb_iter cx hs (by omega) fun j' t' _ hj' hs' => lcb_loop cx hk j' t' hj' hs'
  termination_by j => n - j

/-- **The LCB `write_all`, from its entry**: `x0 = buf`, `x1 = n`, `x30 = R`, the stack pointer
`S + 0x60`. -/
theorem lcb_writeAll {R wr : BitVec 64} {buf n bk : Nat} {bytes : List UInt8}
    (cx : LcbCtx page M S B wr buf n bytes) (run : s.status = .Running) (hm : s.mem = M)
    (hpc : s.pc = B) (hsp : s.sp = S + 0x60#64) (h0 : s.readReg64 (.gpr 0#5) = BitVec.ofNat 64 buf)
    (h1 : s.readReg64 (.gpr 1#5) = BitVec.ofNat 64 n) (h30 : s.readReg64 (.gpr 0x1e#5) = R)
    (hk : ∀ t, Returned M S R 0x60 s.trace bytes t → AllReady page bk P t) :
    AllReady page (bk + 11 + 42 * n + 13) P s := by
  have hb : Body M S B 0x60 (lcbBody wr) := ⟨cx.code, cx.align⟩
  have hfr : Frame M S 0x60 M := Frame.refl cx.frameRead cx.frameWrite
  have hS : S + 0x60#64 - 0x60#64 = S := BitVec.add_sub_cancel _ _
  refine hb.inst 0 rfl rfl (by simp [*]) ?_; rw [exec_subImm_sp]; simp [*]
  refine hb.str64 0x04 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64 0x08 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64 0x0c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64 0x10 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64 0x14 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64 0x18 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64 0x1c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64 0x20 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64 0x24 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64 0x28 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64 0x2c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.inst 0x30 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
  refine lcb_loop cx hk 0 _ (Nat.zero_le _) ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  all_goals simp (maxDischargeDepth := 16) [*, writeEvents_nil]

/-! ## After the return: `_exit` -/

/-- `mov w0, #code; bl e`: the call to `_exit` after `write_all` returns. -/
def exitCall (code : BitVec 16) (e : BitVec 64) : List (Nat × Instr) :=
  [(0, .moveWide .W32 .MOVZ (.gpr 0#5) code 0), (4, .bl e)]

/-- The `_exit` stub: `mov x8, #94; svc #0`. -/
def exitStub : List (Nat × Instr) := [(0, .moveWide .W64 .MOVZ (.gpr 8#5) 0x005e#16 0), (4, svc0)]

/-- **The return path to `_exit`**: from the state `write_all` returns in, the process exits with
`code` and nothing more written. -/
theorem exit_tail {R e : BitVec 64} {code : BitVec 16} {T : List TraceEvent} {bytes : List UInt8}
    {t : State} (hc : codeAt M R (exitCall code e) = true)
    (hs : codeAt M (R + BitVec.ofNat 64 4 + e) exitStub = true) (ht : Returned M S R F T bytes t) :
    AllReady page 4 (fun u => u.status = .Exited (BitVec.ofNat 64 code.toNat) ∧
      u.trace = T ++ writeEvents 2 bytes) t := by
  obtain ⟨run, hpc, hsp, hfr, htr⟩ := ht
  refine inst_at (S := S) (F := F) hc 0 rfl rfl (by simp [*]) ?_; rw [exec_movz32]; simp [*]
  refine inst_at (S := S) (F := F) hc 4 rfl rfl (by simp [*]) ?_; rw [exec_bl]; simp [*]
  refine inst_at (S := S) (F := F) hs 0 rfl rfl (by simp [*]) ?_; rw [exec_movz64]; simp [*]
  exact exit_at (S := S) (F := F) hs 4 rfl (by simp [*]) (call_exit (by simp)) ⟨by simp, by simp [*]⟩

/-- **The return path to a UDF word**: the `_exit` stub's first word replaced by `udf`, the process
is killed by `SIGILL`, nothing more written. -/
theorem udf_tail {R e : BitVec 64} {code : BitVec 16} {T : List TraceEvent} {bytes : List UInt8}
    {t : State} (hc : codeAt M R (exitCall code e) = true)
    (hs : udfAt M (R + BitVec.ofNat 64 4 + e) = true) (ht : Returned M S R F T bytes t) :
    AllReady page 3 (fun u => u.status = sigillStatus ∧ u.trace = T ++ writeEvents 2 bytes) t := by
  obtain ⟨run, hpc, hsp, hfr, htr⟩ := ht
  refine inst_at (S := S) (F := F) hc 0 rfl rfl (by simp [*]) ?_; rw [exec_movz32]; simp [*]
  refine inst_at (S := S) (F := F) hc 4 rfl rfl (by simp [*]) ?_; rw [exec_bl]; simp [*]
  obtain ⟨w, hw, hu⟩ := hfr.fetch_of_udfAt hs
  exact AllReady.undefined (by simp [*]) (by rw [fetch_eq_codeWord]; simpa [hpc] using hw) hu
    ⟨by simp, by simp [*]⟩

/-! ## A call of `write_all`, checked on a concrete state -/

/-- A buffer and a frame that do not overlap, as numbers below `2^64`, are apart as addresses. -/
theorem apart_of_le {S : BitVec 64} {buf n F : Nat} (hb : buf + n ≤ 2 ^ 64) (hF : S.toNat + F ≤ 2 ^ 64)
    (h : buf + n ≤ S.toNat ∨ S.toNat + F ≤ buf) :
    ∀ i < n, ∀ c < F, BitVec.ofNat 64 (buf + i) ≠ S + BitVec.ofNat 64 c := by
  intro i hi c hc e
  have := congrArg BitVec.toNat e
  simp only [BitVec.toNat_add, BitVec.toNat_ofNat] at this
  rw [Nat.mod_eq_of_lt (by omega : buf + i < 2 ^ 64), Nat.mod_eq_of_lt (by omega : c < 2 ^ 64),
    Nat.mod_eq_of_lt (by omega : S.toNat + c < 2 ^ 64)] at this
  omega

/-- The two backends' `write_all`. -/
inductive Backend where
  | llvm
  | lcb
  deriving DecidableEq, Repr

namespace Backend

/-- The instructions of `write_all`, `wr` its `bl` to `write`. -/
def body : Backend → BitVec 64 → List (Nat × Instr)
  | .llvm => llvmBody
  | .lcb => lcbBody

/-- The bytes of its stack frame. -/
def frame : Backend → Nat
  | .llvm => 0x40
  | .lcb => 0x60

/-- The offset of its `bl` to `write`. -/
def blOff : Backend → Nat
  | .llvm => 0x38
  | .lcb => 0x64

/-- The steps it takes, at most, for a buffer of `n` bytes. -/
def cost : Backend → Nat → Nat
  | .llvm, n => 8 + 25 * n + 5
  | .lcb, n => 11 + 42 * n + 13

end Backend

/-- The target offset of the `bl` decoded at `a`, if one is. -/
def blAt (M : Memory) (a : BitVec 64) : Option (BitVec 64) :=
  match decodedAt M a with
  | some (.bl off) => some off
  | _ => none

/-- **A call of `write_all` at `s`, checked**: `s` is running at the entry of `be`'s `write_all`
(its code checked at `s.pc`, and the `write` stub's at the target of its `bl`), with an aligned
stack frame of the `be.frame` bytes starting at `S = s.sp - be.frame` (64-bit subtraction) that `s`
can read and write, with `S.toNat + be.frame ≤ 2^64`; and the buffer `x0`, `x1` lies apart from that frame (`buf + n ≤ S` or
`S + be.frame ≤ buf`, as numbers) and has at most `MAX_RW_COUNT` bytes. It does not check that the
buffer is readable: that is the separate premise `hb` of `writeAllCall_sound`. -/
def writeAllCall (be : Backend) (page : Nat) (s : State) : Bool :=
  let S := s.sp - BitVec.ofNat 64 be.frame
  let buf := (s.readReg64 (.gpr 0#5)).toNat
  let n := (s.readReg64 (.gpr 1#5)).toNat
  match blAt s.mem (s.pc + BitVec.ofNat 64 be.blOff) with
  | some wr =>
    decide (s.status = .Running) && codeAt s.mem s.pc (be.body wr) &&
      codeAt s.mem (s.pc + BitVec.ofNat 64 be.blOff + wr) writeStub &&
      (S &&& 0b1111#64 == 0#64) && decide (buf + n ≤ S.toNat ∨ S.toNat + be.frame ≤ buf) &&
      decide (S.toNat + be.frame ≤ 2 ^ 64) && decide (n ≤ Syscall.maxRwCount page) &&
      s.mem.canRead S be.frame && s.mem.canWrite S be.frame
  | none => false

/-- **The write loop from a checked call**: from `writeAllCall be page s` (`h`), the `n = x1`
bytes at `x0` readable at `s` as `bytes` (`hb`, which `writeAllCall` does not check), and a
continuation `hk` giving `AllReady page bk P` at every state `write_all` can return in
(`Returned`: running at the return address `x30`, the frame popped, memory equal to `s.mem`
outside the `be.frame` bytes starting at `s.sp - be.frame` (64-bit subtraction), those bytes readable and writable at `t` and writable
at `s` (`Frame`), the trace `s.trace` followed by the writes of `bytes` to fd 2), `s` satisfies
`AllReady page (bk + be.cost n) P`. -/
theorem writeAllCall_sound {be : Backend} {bk : Nat} {bytes : List UInt8}
    (h : writeAllCall be page s = true)
    (hb : readBytes s.mem (s.readReg64 (.gpr 0#5)).toNat (s.readReg64 (.gpr 1#5)).toNat = some bytes)
    (hk : ∀ t, Returned s.mem (s.sp - BitVec.ofNat 64 be.frame) (s.readReg64 (.gpr 0x1e#5)) be.frame
      s.trace bytes t → AllReady page bk P t) :
    AllReady page (bk + be.cost (s.readReg64 (.gpr 1#5)).toNat) P s := by
  unfold writeAllCall at h
  split at h
  · next wr _ =>
    simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq] at h
    obtain ⟨⟨⟨⟨⟨⟨⟨⟨run, hcode⟩, hstub⟩, hal⟩, hsep⟩, hF⟩, hmax⟩, hrd⟩, hwr⟩ := h
    have hlen := (readBytes_some hb).2.1
    have apart : ∀ i < (s.readReg64 (.gpr 1#5)).toNat, ∀ c < be.frame,
        BitVec.ofNat 64 ((s.readReg64 (.gpr 0#5)).toNat + i) ≠
          s.sp - BitVec.ofNat 64 be.frame + BitVec.ofNat 64 c := by
      by_cases hn : (s.readReg64 (.gpr 1#5)).toNat = 0
      · intro i hi; omega
      · exact apart_of_le (hlen (by omega)) hF hsep
    have hsp : s.sp = s.sp - BitVec.ofNat 64 be.frame + BitVec.ofNat 64 be.frame :=
      (BitVec.sub_add_cancel _ _).symm
    cases be with
    | llvm =>
      have := llvm_writeAll (bk := bk) (s := s) (P := P)
        ⟨hcode, hstub, hal, hb, apart, hmax, hrd, hwr⟩ run rfl rfl hsp (by simp) (by simp) rfl hk
      simpa only [Backend.cost, Nat.add_assoc] using this
    | lcb =>
      have := lcb_writeAll (bk := bk) (s := s) (P := P)
        ⟨hcode, hstub, hal, hb, apart, hmax, hrd, hwr⟩ run rfl rfl hsp (by simp) (by simp) rfl hk
      simpa only [Backend.cost, Nat.add_assoc] using this
  · cases h

/-- **A call of `write_all` from its caller, checked**: the instruction at `s` is a `bl` (the word
fetched at `s.pc` and decoded by the vendored decoder), the step is determined there (`detAt`), the
step `next` takes lands at the `bl`'s target, and `writeAllCall` holds at the state it lands in. -/
def callsWriteAll (be : Backend) (page : Nat) (s : State) : Bool :=
  detAt s && match fetch s with
    | some w => !udfWord w && match Arm64.decode w with
      | some (.bl off) => match next page .full s with
        | some t => t.pc == s.pc + off && writeAllCall be page t
        | none => false
      | _ => false
    | none => false

/-- **What `callsWriteAll` establishes**: the step from `s` is determined, `next` takes a step from
`s` (the successor is part of the check, not an input), and the state `t` it lands in is the target
of the `bl` decoded at `s`, where `writeAllCall` holds. -/
theorem callsWriteAll_step {be : Backend} {s : State} (h : callsWriteAll be page s = true) :
    detAt s = true ∧ ∃ t, next page .full s = some t ∧ writeAllCall be page t = true ∧
      ∃ w off, fetch s = some w ∧ udfWord w = false ∧ Arm64.decode w = some (.bl off) ∧
        t.pc = s.pc + off := by
  unfold callsWriteAll at h
  rw [Bool.and_eq_true] at h
  obtain ⟨hdet, h⟩ := h
  split at h
  · next w hf =>
    rw [Bool.and_eq_true, Bool.not_eq_true'] at h
    obtain ⟨hu, h⟩ := h
    split at h
    · next off hd =>
      split at h
      · next t hn =>
        simp only [Bool.and_eq_true, beq_iff_eq] at h
        exact ⟨hdet, t, hn, h.2, w, off, hf, hu, hd, h.1⟩
      · cases h
    · cases h
  · cases h

/-- What follows the return of `write_all`. -/
inductive Tail where
  /-- `mov w0, #code; bl _exit`, and `_exit` is `mov x8, #94; svc #0`. -/
  | exit
  /-- `mov w0, #code; bl _exit`, and `_exit` begins with a UDF word. -/
  | udf
  deriving DecidableEq, Repr

namespace Tail

/-- The status the tail stops in. -/
def status (code : BitVec 16) : Tail → ExecStatus
  | .exit => .Exited (BitVec.ofNat 64 code.toNat)
  | .udf => sigillStatus

/-- The steps the tail takes. -/
def cost : Tail → Nat
  | .exit => 4
  | .udf => 3

end Tail

/-- **The tail at the return address `R`, checked**: `mov w0, #code; bl _exit` at `R`, then the
`_exit` stub, or a UDF word, at the `bl`'s target. -/
def tailAt (tail : Tail) (code : BitVec 16) (M : Memory) (R : BitVec 64) : Bool :=
  match blAt M (R + BitVec.ofNat 64 4) with
  | some e =>
    codeAt M R (exitCall code e) &&
      match tail with
      | .exit => codeAt M (R + BitVec.ofNat 64 4 + e) exitStub
      | .udf => udfAt M (R + BitVec.ofNat 64 4 + e)
  | none => false

theorem tailAt_sound {tail : Tail} {code : BitVec 16} {R : BitVec 64} {T : List TraceEvent}
    {bytes : List UInt8} {t : State} (h : tailAt tail code M R = true)
    (ht : Returned M S R F T bytes t) :
    AllReady page tail.cost (fun u => u.status = tail.status code ∧
      u.trace = T ++ writeEvents 2 bytes) t := by
  unfold tailAt at h
  split at h
  · rw [Bool.and_eq_true] at h
    cases tail with
    | exit => exact exit_tail h.1 h.2 ht
    | udf => exact udf_tail h.1 h.2 ht
  · cases h

end Concrete.NativeImage.Arm64WriteAll
