import Concrete.NativeImage.Arm64WriteAll
import Concrete.NativeImage.Arm64Refine

/-!
# The runtime's write loop, over every execution

`Concrete.NativeImage.Arm64WriteAll` follows `concrete_rt_write_all` under the launch premise
(every `write` to fd 2 delivers a positive count). This file follows the same code over **every**
`Arm64Svc.Step` execution, with no launch premise, and concludes
`Arm64Refine.AllSafe page (Arm64Refine.Good page o)` (every state every execution reaches satisfies
`Good page o`) in place of `Arm64Run.AllReady`. At the `write` (`svc #0` in the `write` stub) every
outcome `Arm64Svc.SvcStep` admits is followed (`Arm64Refine.AllSafe.write`):

- a delivered count `k > 0`: the loop continues with `j + k` of the `n` bytes delivered, as in
  `llvm_iter` and `lcb_iter`;
- a delivered count `0`, or a failure with `errno` (return word `2^64 - errno`, sign bit set): the
  loop leaves (LLVM: `subs x8, x0, #0; b.le` to the epilogue; LCB: `cmp; cset gt; cbz` falls
  through to the `b` to its epilogue) and `write_all` returns with only the first `j` bytes
  delivered (`llvm_out`, `lcb_out`);
- `SIGPIPE` after a readable prefix of what is left: the process stops with the first `j` bytes and
  that prefix delivered, a prefix of the buffer.

- `TraceOk o tr`: every state whose trace is `tr` has empty stdout and stderr a prefix of
  `o.stderrBits`; `TraceOk.take` keeps it for a prefix of the bytes written last to fd 2.
- `instSafe_at`, `exitSafe_at`, `Body.instSafe`, `Body.ldr64Safe`, `Body.ldr32Safe`,
  `Body.str64Safe`, `Body.str32Safe`, `Body.writeSafe`: the rules of `Arm64WriteAll`'s `Body`, for
  `AllSafe page (Good page o)`; each takes `TraceOk o s.trace` (the `write` rule `TraceOk` of the
  trace extended by the whole readable buffer `rest`) and gives `Good` at `s`, the `write` rule
  with one continuation for every allowed outcome `o'`, delivering `rest.take o'.count`.
- `llvm_iter_safe`, `llvm_done_safe`, `llvm_loop_safe`, `llvm_writeAll_safe` and the LCB versions:
  the loop from its head and from its entry, from a continuation valid at every `Returned` state
  with the first `j ≤ n` bytes delivered.
- `writeAllCall_safe`: from the checked call at `s`, the buffer readable as `bytes`, stdout empty
  at `s` and `s.stderrBytes ++ bytes` a prefix of `o.stderrBits`, and a continuation `hk` giving
  `AllSafe page (Good page o)` at every state `Returned` with `bytes.take j` delivered for every
  `j ≤ bytes.length`, `AllSafe page (Good page o) s`.
- `tailAt_safe`: from `tailAt .exit code M R`, a `Returned` state `t` with empty stdout and stderr a
  prefix of `o.stderrBits`, and `exitStatus code.toNat = o.status`, `AllSafe page (Good page o) t`.
-/

namespace Concrete.NativeImage.Arm64WriteAll

open Arm64
open Concrete.NativeImage.Syscall (WriteOutcome Delivers)
open Concrete.NativeImage.Arm64Svc Concrete.NativeImage.Arm64Run Concrete.NativeImage.Arm64Sym
open Concrete.NativeImage.Arm64Refine

/-! ## Streams read from the trace -/

/-- A state whose trace extends `w`'s by writes of `xs` to fd 2 has `w`'s stdout and `w`'s stderr
followed by `xs`. -/
theorem streams_of_trace {v w : State} {xs : List UInt8} (h : v.trace = w.trace ++ writeEvents 2 xs) :
    v.stdoutBytes = w.stdoutBytes ∧ v.stderrBytes = w.stderrBytes ++ xs.map (·.toBitVec) := by
  obtain ⟨h1, h2⟩ := (write_streams w 2 xs (.delivered 0)).2.1 rfl
  have e1 : v.stdoutBytes = (afterWrite w 2 xs (.delivered 0)).stdoutBytes := by
    unfold State.stdoutBytes; rw [h]; rfl
  have e2 : v.stderrBytes = (afterWrite w 2 xs (.delivered 0)).stderrBytes := by
    unfold State.stderrBytes; rw [h]; rfl
  exact ⟨e1.trans h2, e2.trans h1⟩

/-- Every state with trace `tr` has empty stdout and stderr a prefix of `o.stderrBits`. -/
def TraceOk (o : Expected) (tr : List TraceEvent) : Prop :=
  ∀ v : State, v.trace = tr → v.stdoutBytes = [] ∧ v.stderrBytes <+: o.stderrBits

theorem TraceOk.take {o : Expected} {T : List TraceEvent} {xs : List UInt8}
    (h : TraceOk o (T ++ writeEvents 2 xs)) (i : Nat) : TraceOk o (T ++ writeEvents 2 (xs.take i)) := by
  intro v hv
  obtain ⟨a1, a2⟩ := streams_of_trace (v := v) (w := { v with trace := T }) hv
  obtain ⟨b1, b2⟩ := streams_of_trace (v := { v with trace := T ++ writeEvents 2 xs })
    (w := { v with trace := T }) (xs := xs) rfl
  obtain ⟨c1, c2⟩ := h { v with trace := T ++ writeEvents 2 xs } rfl
  refine ⟨by rw [a1, ← b1, c1], ?_⟩
  rw [a2]
  rw [b2] at c2
  exact List.IsPrefix.trans ((List.prefix_append_right_inj _).mpr ((List.take_prefix i xs).map _)) c2

theorem TraceOk.self {o : Expected} {T : List TraceEvent} {xs : List UInt8}
    (h : TraceOk o (T ++ writeEvents 2 xs)) : TraceOk o T := by
  simpa [writeEvents_nil] using h.take 0

theorem traceOk_of {o : Expected} {s : State} {xs : List UInt8} (hout : s.stdoutBytes = [])
    (herr : s.stderrBytes ++ xs.map (·.toBitVec) <+: o.stderrBits) :
    TraceOk o (s.trace ++ writeEvents 2 xs) := fun _ hv =>
  let ⟨a, b⟩ := streams_of_trace hv
  ⟨a.trans hout, b ▸ herr⟩

/-- The state after a `write`, written out with `x0` as a general register. -/
theorem afterWrite_eq (s : State) (fd : Nat) (bytes : List UInt8) (o : WriteOutcome) :
    afterWrite s fd bytes o =
      ((s.appendTrace (writeEvents fd bytes)).writeReg64 (.gpr 0#5) (BitVec.ofNat 64 o.ret)).advancePC :=
  rfl

/-- A failed `write`'s return word `2^64 - errno` has its sign bit set. -/
theorem msb_failed {page count e : Nat} (h : (WriteOutcome.failed e).Allowed page count) :
    (BitVec.ofNat 64 (WriteOutcome.failed e).ret).msb = true := by
  have h1 := h.1; have h2 := h.2
  simp only [Syscall.maxErrno] at h2
  simp only [WriteOutcome.ret]
  rw [BitVec.msb_eq_decide]; simp only [BitVec.toNat_ofNat, decide_eq_true_eq]; omega

/-! ## Rules -/

variable {page : Nat} {o : Expected} {M : Memory} {S B : BitVec 64} {F : Nat} {s : State}
  {tbl : List (Nat × Instr)}

theorem good_of_inst {w : BitVec 32} {i : Instr} (run : s.status = .Running) (hf : fetch s = some w)
    (hu : udfWord w = false) (hd : Arm64.decode w = some i) (hdom : inDomain i = true)
    (hok : TraceOk o s.trace) : Good page o s :=
  good_running run ⟨_, .inst run hf hu hd hdom⟩ (fun w' hw' => by rw [hf] at hw'; cases hw'; exact hu)
    (hok s rfl).1 (hok s rfl).2

theorem instSafe_at (hcode : codeAt M B tbl = true) (off : Nat) {i : Instr}
    (hl : tbl.lookup off = some i) (hdom : inDomain i = true)
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off ∧ TraceOk o s.trace)
    (h : AllSafe page (Good page o) (execInstWithSvc noSyscalls i s)) : AllSafe page (Good page o) s := by
  obtain ⟨run, hfr, hpc, hok⟩ := ha
  obtain ⟨w, hw, hu, hd⟩ := hfr.fetch_of_decodedAt (hpc ▸ codeAt_lookup hcode hl)
  exact AllSafe.inst hw hu hd hdom (good_of_inst run hw hu hd hdom hok) h

theorem exitSafe_at (hcode : codeAt M B tbl = true) (off : Nat) (hl : tbl.lookup off = some svc0)
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off ∧ TraceOk o s.trace)
    {code : Nat} (hc : call s = some (.exitGroup code))
    (hp : Good page o (s.setStatus (.Exited (s.readReg64 Arm64.Reg.x0)))) : AllSafe page (Good page o) s := by
  obtain ⟨run, hfr, hpc, hok⟩ := ha
  obtain ⟨w, hw, hu, hd⟩ := hfr.fetch_of_decodedAt (hpc ▸ codeAt_lookup hcode hl)
  have hw : fetch s = some w := hw
  refine AllSafe.exit hw hu hd hc ?_ hp
  exact good_running run ⟨_, .svc run hw hu hd (.exitGroup hc)⟩
    (fun w' hw' => by rw [hw] at hw'; cases hw'; exact hu) (hok s rfl).1 (hok s rfl).2

namespace Body

theorem instSafe (hb : Body M S B F tbl) (off : Nat) {i : Instr} (hl : tbl.lookup off = some i)
    (hdom : inDomain i = true)
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off ∧ TraceOk o s.trace)
    (h : AllSafe page (Good page o) (execInstWithSvc noSyscalls i s)) : AllSafe page (Good page o) s :=
  instSafe_at hb.code off hl hdom ha h

theorem ldr64Safe (hb : Body M S B F tbl) (off : Nat) {t : BitVec 5} {c : Nat}
    (hl : tbl.lookup off = some (.ldr .W64 .X64 false (.gpr t) (.Offset .sp (BitVec.ofNat 64 c))))
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off ∧ s.sp = S ∧
      TraceOk o s.trace)
    (hc : c + 8 ≤ F)
    (h : AllSafe page (Good page o)
      ((s.writeReg64 (.gpr t) (s.mem.read64 (S + BitVec.ofNat 64 c))).advancePC)) :
    AllSafe page (Good page o) s :=
  hb.instSafe off hl rfl ⟨ha.1, ha.2.1, ha.2.2.1, ha.2.2.2.2⟩ (by
    rw [exec_ldr64_frame t ha.2.1 ha.2.2.2.1 hb.align hc]; exact h)

theorem ldr32Safe (hb : Body M S B F tbl) (off : Nat) {t : BitVec 5} {c : Nat}
    (hl : tbl.lookup off = some (.ldr .W32 .W32 false (.gpr t) (.Offset .sp (BitVec.ofNat 64 c))))
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off ∧ s.sp = S ∧
      TraceOk o s.trace)
    (hc : c + 4 ≤ F)
    (h : AllSafe page (Good page o) ((s.writeReg64 (.gpr t)
      ((s.mem.read32 (S + BitVec.ofNat 64 c)).zeroExtend 64)).advancePC)) :
    AllSafe page (Good page o) s :=
  hb.instSafe off hl rfl ⟨ha.1, ha.2.1, ha.2.2.1, ha.2.2.2.2⟩ (by
    rw [exec_ldr32_frame t ha.2.1 ha.2.2.2.1 hb.align hc]; exact h)

theorem str64Safe (hb : Body M S B F tbl) (off : Nat) {t : BitVec 5} {c : Nat}
    (hl : tbl.lookup off = some (.str .X64 (.gpr t) (.Offset .sp (BitVec.ofNat 64 c))))
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off ∧ s.sp = S ∧
      TraceOk o s.trace)
    (hc : c + 8 ≤ F)
    (h : AllSafe page (Good page o) ((s.setMem (s.mem.write64 (S + BitVec.ofNat 64 c)
      (s.readReg64 (.gpr t)))).advancePC)) :
    AllSafe page (Good page o) s :=
  hb.instSafe off hl rfl ⟨ha.1, ha.2.1, ha.2.2.1, ha.2.2.2.2⟩ (by
    rw [exec_str64_frame t ha.2.1 ha.2.2.2.1 hb.align hc]; exact h)

theorem str32Safe (hb : Body M S B F tbl) (off : Nat) {t : BitVec 5} {c : Nat}
    (hl : tbl.lookup off = some (.str .W32 (.gpr t) (.Offset .sp (BitVec.ofNat 64 c))))
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off ∧ s.sp = S ∧
      TraceOk o s.trace)
    (hc : c + 4 ≤ F)
    (h : AllSafe page (Good page o) ((s.setMem (s.mem.write32 (S + BitVec.ofNat 64 c)
      ((s.readReg64 (.gpr t)).truncate 32))).advancePC)) :
    AllSafe page (Good page o) s :=
  hb.instSafe off hl rfl ⟨ha.1, ha.2.1, ha.2.2.1, ha.2.2.2.2⟩ (by
    rw [exec_str32_frame t ha.2.1 ha.2.2.2.1 hb.align hc]; exact h)

/-- The `svc #0` of a `write(2, buf, count)` whose `count` bytes read as `rest`: `AllSafe` from a
continuation at the successor of every allowed outcome `o'`, which delivers `rest.take o'.count`;
the deaths by `SIGPIPE` deliver a prefix of `rest`, which `TraceOk` of the trace extended by `rest`
covers. -/
theorem writeSafe (hb : Body M S B F tbl) (off : Nat) (hl : tbl.lookup off = some svc0)
    (ha : s.status = .Running ∧ Frame M S F s.mem ∧ s.pc = B + BitVec.ofNat 64 off)
    {buf count : Nat} {rest : List UInt8} (hc : call s = some (.write 2 buf count))
    (hrd : readBytes s.mem buf count = some rest) (hok : TraceOk o (s.trace ++ writeEvents 2 rest))
    (h : ∀ o' : WriteOutcome, o'.Allowed page count →
      AllSafe page (Good page o) (afterWrite s 2 (rest.take o'.count) o')) :
    AllSafe page (Good page o) s := by
  obtain ⟨run, hfr, hpc⟩ := ha
  obtain ⟨w, hw, hu, hd⟩ := hfr.fetch_of_decodedAt (hpc ▸ codeAt_lookup hb.code hl)
  have hw : fetch s = some w := hw
  have hbuf := call_write_buf hc
  have hD := delivers_of_readBytes hbuf hrd
  have hlen := (readBytes_some hrd).1
  have huniq : ∀ bs : List UInt8, bs.length ≤ count → Delivers (readable s.mem) buf bs →
      bs = rest.take bs.length := fun bs hn hd' =>
    Syscall.delivers_unique hd'
      ⟨by have := hD.1; simp only [List.length_take]; omega, fun i hi => by
        simp only [List.length_take] at hi; rw [List.getElem_take]; exact hD.2 i (by omega)⟩
      (by simp only [List.length_take]; omega)
  have hok0 := hok.self
  refine AllSafe.write hw hu hd hc ?_ ?_ ?_
  · exact good_running run
      ⟨_, .svc run hw hu hd (.write hc (.failed 1) ⟨by decide, by decide⟩ [] rfl
        (Syscall.delivers_nil _ (by omega)))⟩
      (fun w' hw' => by rw [hw] at hw'; cases hw'; exact hu) (hok0 s rfl).1 (hok0 s rfl).2
  · intro o' bs ho hn hd'
    have e := huniq bs (hn ▸ WriteOutcome.count_le ho) hd'
    rw [e, hn]
    exact h o' ho
  · intro bs hn _ hd'
    have e := huniq bs hn hd'
    have hk := hok.take bs.length
    rw [← e] at hk
    exact good_stopped (by simp [killedAfter, sigpipeStatus]) (fun _ => by simp [killedAfter, sigpipeStatus])
      (hk _ rfl).1 (hk _ rfl).2 (.inr rfl)

end Body

/-! ## LLVM -/

/-- **The LLVM loop leaves**: at the `write` stub's `ret` after a `write` returning `0` or a
negative word, with `j` bytes delivered, `write_all` returns with `bytes.take j` delivered. -/
theorem llvm_out {R wr : BitVec 64} {T : List TraceEvent} {buf n j : Nat} {bytes : List UInt8}
    {u : State} (cx : LlvmCtx page M S B wr buf n bytes) (hok : TraceOk o (T ++ writeEvents 2 bytes))
    (hret : ∀ j t, j ≤ n → Returned M S R 0x40 T (bytes.take j) t → AllSafe page (Good page o) t)
    (hj : j ≤ n) (run : u.status = .Running)
    (hpc : u.pc = B + BitVec.ofNat 64 0x38 + wr + BitVec.ofNat 64 8) (hsp : u.sp = S)
    (hfr : Frame M S 0x40 u.mem) (h30 : u.mem.read64 (S + BitVec.ofNat 64 0x30) = R)
    (hx30 : u.readReg64 (.gpr 0x1e#5) = B + BitVec.ofNat 64 0x38 + 4#64)
    (hx0 : u.readReg64 (.gpr 0#5) = 0#64 ∨ (u.readReg64 (.gpr 0#5)).msb = true)
    (htr : u.trace = T ++ writeEvents 2 (bytes.take j)) : AllSafe page (Good page o) u := by
  have hb : Body M S B 0x40 (llvmBody wr) := ⟨cx.code, cx.align⟩
  have hw : Body M S (B + BitVec.ofNat 64 0x38 + wr) 0x40 writeStub := ⟨cx.stub, cx.align⟩
  have hokj := hok.take j
  rcases hx0 with h0 | h0 <;>
  · refine hw.instSafe 8 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_ret]; simp [*]
    refine hb.str64Safe 0x3c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.instSafe 0x40 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_subs0]; simp [*]
    refine hb.instSafe 0x44 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_bCond]; simp [*, ConditionHolds]
    refine hb.ldr64Safe 0x6c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.instSafe 0x70 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_addImm_sp]; simp [*]
    refine hb.instSafe 0x74 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_ret]; simp [*]
    refine hret j _ hj ⟨?_, ?_, ?_, ?_, ?_⟩
    all_goals simp (maxDischargeDepth := 16) [*]

theorem llvm_iter_safe {R wr : BitVec 64} {T : List TraceEvent} {buf n j : Nat} {bytes : List UInt8}
    (cx : LlvmCtx page M S B wr buf n bytes) (hok : TraceOk o (T ++ writeEvents 2 bytes))
    (hret : ∀ j t, j ≤ n → Returned M S R 0x40 T (bytes.take j) t → AllSafe page (Good page o) t)
    (hs : LlvmHead M S B R T buf n bytes j s) (hj : j < n)
    (ih : ∀ j' t, j < j' → j' ≤ n → LlvmHead M S B R T buf n bytes j' t → AllSafe page (Good page o) t) :
    AllSafe page (Good page o) s := by
  obtain ⟨run, hpc, hsp, hfr, h20, h28, h30, htr⟩ := hs
  have hb : Body M S B 0x40 (llvmBody wr) := ⟨cx.code, cx.align⟩
  have hw : Body M S (B + BitVec.ofNat 64 0x38 + wr) 0x40 writeStub := ⟨cx.stub, cx.align⟩
  have hlen := (readBytes_some cx.buffer).2.1 (by omega)
  have hmax := Nat.lt_of_le_of_lt cx.max (maxRwCount_lt page)
  have hz := ofNat_ne_zero (by omega : 0 < n - j) (by omega)
  have hokj := hok.take j
  refine hb.ldr64Safe 0x14 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64Safe 0x18 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64Safe 0x1c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64Safe 0x20 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.instSafe 0x24 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cbz64]; simp [*]
  refine hb.instSafe 0x28 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
  refine hb.ldr64Safe 0x2c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64Safe 0x30 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.instSafe 0x34 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz32]; simp [*]
  refine hb.instSafe 0x38 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_bl]; simp [*]
  refine hw.instSafe 0 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz64]; simp [*]
  refine hw.writeSafe 4 rfl (by simp (maxDischargeDepth := 16) [*]) (buf := buf + j) (count := n - j)
    (rest := bytes.drop j)
    (call_write (by simp (maxDischargeDepth := 16) [*]) (by simp (maxDischargeDepth := 16) [*]) (by simp (maxDischargeDepth := 16) [*]) (by simp (maxDischargeDepth := 16) [*]) (by omega) (by omega))
    ?_ ?_ ?_
  · rw [Frame.readBytes (M := M) (S := S) (F := 0x40) (by simp (maxDischargeDepth := 16) [*]) (fun i hi c hc => by
      simpa [Nat.add_assoc] using cx.apart (j + i) (by omega) c hc)]
    exact readBytes_drop j cx.buffer (Nat.le_of_lt hj)
  · simp only [trace_advancePC, trace_writeReg64, trace_setPC, trace_setMem, htr,
      List.append_assoc, ← writeEvents_append, List.take_append_drop]
    exact hok
  · intro o' ho
    cases o' with
    | failed e =>
      have hm := msb_failed ho
      rw [afterWrite_eq]
      refine llvm_out cx hok hret (j := j) (by omega) (by simp [*]) (by simp [*]) (by simp [*])
        (by simp (maxDischargeDepth := 16) [*]) (by simp (maxDischargeDepth := 16) [*])
        (by simp [*]) (.inr (by simpa using hm)) (by simp [*, WriteOutcome.count, writeEvents_nil])
    | delivered k =>
      by_cases hk0 : k = 0
      · subst hk0
        rw [afterWrite_eq]
        refine llvm_out cx hok hret (j := j) (by omega) (by simp [*]) (by simp [*]) (by simp [*])
          (by simp (maxDischargeDepth := 16) [*]) (by simp (maxDischargeDepth := 16) [*])
          (by simp [*]) (.inl (by simp [WriteOutcome.ret])) (by simp [*, WriteOutcome.count, writeEvents_nil])
      · have hk : 0 < k := Nat.pos_of_ne_zero hk0
        have hkn : k ≤ n - j := ho.1
        have hk0 := ofNat_ne_zero hk (by omega)
        have hmsb := msb_ofNat (x := k) (by omega)
        have hokk : TraceOk o (T ++ (writeEvents 2 (bytes.take j) ++ writeEvents 2 ((bytes.drop j).take k))) := by
          rw [writeEvents_take]; exact hok.take _
        rw [show (WriteOutcome.delivered k).count = k from rfl, afterWrite_delivered]
        refine hw.instSafe 8 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_ret]; simp [*]
        refine hb.str64Safe 0x3c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.instSafe 0x40 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_subs0]; simp [*]
        refine hb.instSafe 0x44 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_bCond]; simp [*, ConditionHolds]
        refine hb.instSafe 0x48 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
        refine hb.ldr64Safe 0x4c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.ldr64Safe 0x50 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.ldr64Safe 0x54 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.instSafe 0x58 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_add]; simp [*]
        refine hb.instSafe 0x5c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_subs]; simp [*]
        refine hb.str64Safe 0x60 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.str64Safe 0x64 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.instSafe 0x68 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
        refine ih (j + k) _ (by omega) (by omega) ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
        all_goals simp (maxDischargeDepth := 16) [*]
        · rw [← BitVec.ofNat_add, Nat.add_assoc]
        · rw [ofNat_sub (by omega) (by omega), Nat.sub_sub]
        · exact writeEvents_take bytes j k

theorem llvm_done_safe {R wr : BitVec 64} {T : List TraceEvent} {buf n : Nat} {bytes : List UInt8}
    (cx : LlvmCtx page M S B wr buf n bytes) (hok : TraceOk o (T ++ writeEvents 2 bytes))
    (hret : ∀ j t, j ≤ n → Returned M S R 0x40 T (bytes.take j) t → AllSafe page (Good page o) t)
    (hs : LlvmHead M S B R T buf n bytes n s) : AllSafe page (Good page o) s := by
  obtain ⟨run, hpc, hsp, hfr, h20, h28, h30, htr⟩ := hs
  have hb : Body M S B 0x40 (llvmBody wr) := ⟨cx.code, cx.align⟩
  have hokj := hok.take n
  rw [Nat.sub_self] at h28
  refine hb.ldr64Safe 0x14 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64Safe 0x18 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64Safe 0x1c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64Safe 0x20 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.instSafe 0x24 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cbz64]; simp [*]
  refine hb.ldr64Safe 0x6c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.instSafe 0x70 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_addImm_sp]; simp [*]
  refine hb.instSafe 0x74 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_ret]; simp [*]
  refine hret n _ (Nat.le_refl n) ⟨?_, ?_, ?_, ?_, ?_⟩
  all_goals simp (maxDischargeDepth := 16) [*]

/-- **The LLVM loop from its head**, every execution. -/
theorem llvm_loop_safe {R wr : BitVec 64} {T : List TraceEvent} {buf n : Nat} {bytes : List UInt8}
    (cx : LlvmCtx page M S B wr buf n bytes) (hok : TraceOk o (T ++ writeEvents 2 bytes))
    (hret : ∀ j t, j ≤ n → Returned M S R 0x40 T (bytes.take j) t → AllSafe page (Good page o) t) :
    ∀ j t, j ≤ n → LlvmHead M S B R T buf n bytes j t → AllSafe page (Good page o) t
  | j, t, hj, hs => by
    by_cases he : j = n
    · subst he; exact llvm_done_safe cx hok hret hs
    · exact llvm_iter_safe cx hok hret hs (by omega) fun j' t' _ hj' hs' =>
        llvm_loop_safe cx hok hret j' t' hj' hs'
  termination_by j => n - j

/-- **The LLVM `write_all`, from its entry**, every execution. -/
theorem llvm_writeAll_safe {R wr : BitVec 64} {buf n : Nat} {bytes : List UInt8}
    (cx : LlvmCtx page M S B wr buf n bytes) (run : s.status = .Running) (hm : s.mem = M)
    (hpc : s.pc = B) (hsp : s.sp = S + 0x40#64) (h0 : s.readReg64 (.gpr 0#5) = BitVec.ofNat 64 buf)
    (h1 : s.readReg64 (.gpr 1#5) = BitVec.ofNat 64 n) (h30 : s.readReg64 (.gpr 0x1e#5) = R)
    (hok : TraceOk o (s.trace ++ writeEvents 2 bytes))
    (hret : ∀ j t, j ≤ n → Returned M S R 0x40 s.trace (bytes.take j) t → AllSafe page (Good page o) t) :
    AllSafe page (Good page o) s := by
  have hb : Body M S B 0x40 (llvmBody wr) := ⟨cx.code, cx.align⟩
  have hfr : Frame M S 0x40 M := Frame.refl cx.frameRead cx.frameWrite
  have hS : S + 0x40#64 - 0x40#64 = S := BitVec.add_sub_cancel _ _
  have hok0 := hok.self
  refine hb.instSafe 0 rfl rfl (by simp [*]) ?_; rw [exec_subImm_sp]; simp [*]
  refine hb.str64Safe 0x04 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64Safe 0x08 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64Safe 0x0c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.instSafe 0x10 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
  refine llvm_loop_safe cx hok hret 0 _ (Nat.zero_le _) ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  all_goals simp (maxDischargeDepth := 16) [*, writeEvents_nil]

/-! ## LCB -/

/-- **The LCB loop leaves**: at the `write` stub's `ret` after a `write` returning `0` or a
negative word, with `j` bytes delivered, `write_all` returns with `bytes.take j` delivered. -/
theorem lcb_out {R wr : BitVec 64} {T : List TraceEvent} {buf n j : Nat} {bytes : List UInt8}
    {u : State} (cx : LcbCtx page M S B wr buf n bytes) (hok : TraceOk o (T ++ writeEvents 2 bytes))
    (hret : ∀ j t, j ≤ n → Returned M S R 0x60 T (bytes.take j) t → AllSafe page (Good page o) t)
    (hj : j ≤ n) (run : u.status = .Running)
    (hpc : u.pc = B + BitVec.ofNat 64 0x64 + wr + BitVec.ofNat 64 8) (hsp : u.sp = S)
    (hfr : Frame M S 0x60 u.mem) (h58 : u.mem.read64 (S + BitVec.ofNat 64 0x58) = R)
    (hx30 : u.readReg64 (.gpr 0x1e#5) = B + BitVec.ofNat 64 0x64 + 4#64)
    (hx0 : u.readReg64 (.gpr 0#5) = 0#64 ∨ (u.readReg64 (.gpr 0#5)).msb = true)
    (htr : u.trace = T ++ writeEvents 2 (bytes.take j)) : AllSafe page (Good page o) u := by
  have hb : Body M S B 0x60 (lcbBody wr) := ⟨cx.code, cx.align⟩
  have hw : Body M S (B + BitVec.ofNat 64 0x64 + wr) 0x60 writeStub := ⟨cx.stub, cx.align⟩
  have hokj := hok.take j
  rcases hx0 with h0 | h0 <;>
  · refine hw.instSafe 8 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_ret]; simp [*]
    refine hb.instSafe 0x68 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_mov]; simp [*]
    refine hb.str64Safe 0x6c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.ldr64Safe 0x70 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.instSafe 0x74 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz64]; simp [*]
    refine hb.instSafe 0x78 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cmp0] <;> simp [*]
    refine hb.instSafe 0x7c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cset]; simp [*, ConditionHolds]
    refine hb.str32Safe 0x80 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.ldr32Safe 0x84 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.instSafe 0x88 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cbz32]; simp [*]
    refine hb.instSafe 0x8c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
    refine hb.ldr64Safe 0xd8 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
    refine hb.instSafe 0xdc rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_addImm_sp]; simp [*]
    refine hb.instSafe 0xe0 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_ret]; simp [*]
    refine hret j _ hj ⟨?_, ?_, ?_, ?_, ?_⟩
    all_goals simp (maxDischargeDepth := 16) [*]

theorem lcb_iter_safe {R wr : BitVec 64} {T : List TraceEvent} {buf n j : Nat} {bytes : List UInt8}
    (cx : LcbCtx page M S B wr buf n bytes) (hok : TraceOk o (T ++ writeEvents 2 bytes))
    (hret : ∀ j t, j ≤ n → Returned M S R 0x60 T (bytes.take j) t → AllSafe page (Good page o) t)
    (hs : LcbHead M S B R T buf n bytes j s) (hj : j < n)
    (ih : ∀ j' t, j < j' → j' ≤ n → LcbHead M S B R T buf n bytes j' t → AllSafe page (Good page o) t) :
    AllSafe page (Good page o) s := by
  obtain ⟨run, hpc, hsp, hfr, h10, h18, h58, htr⟩ := hs
  have hb : Body M S B 0x60 (lcbBody wr) := ⟨cx.code, cx.align⟩
  have hw : Body M S (B + BitVec.ofNat 64 0x64 + wr) 0x60 writeStub := ⟨cx.stub, cx.align⟩
  have hlen := (readBytes_some cx.buffer).2.1 (by omega)
  have hmax := Nat.lt_of_le_of_lt cx.max (maxRwCount_lt page)
  have hz := ofNat_ne_zero (by omega : 0 < n - j) (by omega)
  have hokj := hok.take j
  refine hb.ldr64Safe 0x34 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.instSafe 0x38 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz64]; simp [*]
  refine hb.instSafe 0x3c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cmp0] <;> simp [*]
  refine hb.instSafe 0x40 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cset]; simp [*, ConditionHolds]
  refine hb.str32Safe 0x44 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr32Safe 0x48 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.instSafe 0x4c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cbz32]; simp [*]
  refine hb.instSafe 0x54 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
  refine hb.instSafe 0x58 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz32]; simp [*]
  refine hb.ldr64Safe 0x5c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64Safe 0x60 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.instSafe 0x64 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_bl]; simp [*]
  refine hw.instSafe 0 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz64]; simp [*]
  refine hw.writeSafe 4 rfl (by simp (maxDischargeDepth := 16) [*]) (buf := buf + j) (count := n - j)
    (rest := bytes.drop j)
    (call_write (by simp [*]) (by simp [*]) (by simp [*]) (by simp [*]) (by omega) (by omega))
    ?_ ?_ ?_
  · rw [Frame.readBytes (M := M) (S := S) (F := 0x60) (by simp (maxDischargeDepth := 16) [*]) (fun i hi c hc => by
      simpa [Nat.add_assoc] using cx.apart (j + i) (by omega) c hc)]
    exact readBytes_drop j cx.buffer (Nat.le_of_lt hj)
  · simp only [trace_advancePC, trace_writeReg64, trace_setPC, trace_setMem, trace_setPState, htr,
      List.append_assoc, ← writeEvents_append, List.take_append_drop]
    exact hok
  · intro o' ho
    cases o' with
    | failed e =>
      have hm := msb_failed ho
      rw [afterWrite_eq]
      refine lcb_out cx hok hret (j := j) (by omega) (by simp [*]) (by simp [*]) (by simp [*])
        (by simp (maxDischargeDepth := 16) [*]) (by simp (maxDischargeDepth := 16) [*])
        (by simp [*]) (.inr (by simpa using hm)) (by simp [*, WriteOutcome.count, writeEvents_nil])
    | delivered k =>
      by_cases hk0 : k = 0
      · subst hk0
        rw [afterWrite_eq]
        refine lcb_out cx hok hret (j := j) (by omega) (by simp [*]) (by simp [*]) (by simp [*])
          (by simp (maxDischargeDepth := 16) [*]) (by simp (maxDischargeDepth := 16) [*])
          (by simp [*]) (.inl (by simp [WriteOutcome.ret])) (by simp [*, WriteOutcome.count, writeEvents_nil])
      · have hk : 0 < k := Nat.pos_of_ne_zero hk0
        have hkn : k ≤ n - j := ho.1
        have hk0 := ofNat_ne_zero hk (by omega)
        have hmsb := msb_ofNat (x := k) (by omega)
        have hokk : TraceOk o (T ++ (writeEvents 2 (bytes.take j) ++ writeEvents 2 ((bytes.drop j).take k))) := by
          rw [writeEvents_take]; exact hok.take _
        rw [show (WriteOutcome.delivered k).count = k from rfl, afterWrite_delivered]
        refine hw.instSafe 8 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_ret]; simp [*]
        refine hb.instSafe 0x68 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_mov]; simp [*]
        refine hb.str64Safe 0x6c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.ldr64Safe 0x70 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.instSafe 0x74 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz64]; simp [*]
        refine hb.instSafe 0x78 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cmp0] <;> simp [*]
        refine hb.instSafe 0x7c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cset]; simp [*, ConditionHolds]
        refine hb.str32Safe 0x80 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.ldr32Safe 0x84 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.instSafe 0x88 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cbz32]; simp [*]
        refine hb.instSafe 0x90 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
        refine hb.ldr64Safe 0x94 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.ldr64Safe 0x98 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.instSafe 0x9c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_add]; simp [*]
        refine hb.str64Safe 0xa0 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.ldr64Safe 0xa4 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.ldr64Safe 0xa8 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.instSafe 0xac rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_sub]; simp [*]
        refine hb.str64Safe 0xb0 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.ldr64Safe 0xb4 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.str64Safe 0xb8 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.ldr64Safe 0xbc rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.str64Safe 0xc0 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.ldr64Safe 0xc4 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.str64Safe 0xc8 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.ldr64Safe 0xcc rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.str64Safe 0xd0 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
        refine hb.instSafe 0xd4 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
        refine ih (j + k) _ (by omega) (by omega) ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
        all_goals simp (maxDischargeDepth := 16) [*]
        · rw [ofNat_sub (by omega) (by omega), Nat.sub_sub]
        · rw [← BitVec.ofNat_add, Nat.add_assoc]
        · exact writeEvents_take bytes j k

theorem lcb_done_safe {R wr : BitVec 64} {T : List TraceEvent} {buf n : Nat} {bytes : List UInt8}
    (cx : LcbCtx page M S B wr buf n bytes) (hok : TraceOk o (T ++ writeEvents 2 bytes))
    (hret : ∀ j t, j ≤ n → Returned M S R 0x60 T (bytes.take j) t → AllSafe page (Good page o) t)
    (hs : LcbHead M S B R T buf n bytes n s) : AllSafe page (Good page o) s := by
  obtain ⟨run, hpc, hsp, hfr, h10, h18, h58, htr⟩ := hs
  have hb : Body M S B 0x60 (lcbBody wr) := ⟨cx.code, cx.align⟩
  have hokj := hok.take n
  rw [Nat.sub_self] at h10
  refine hb.ldr64Safe 0x34 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.instSafe 0x38 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_movz64]; simp [*]
  refine hb.instSafe 0x3c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cmp0] <;> simp [*]
  refine hb.instSafe 0x40 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cset]; simp [*, ConditionHolds]
  refine hb.str32Safe 0x44 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr32Safe 0x48 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.instSafe 0x4c rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_cbz32]; simp [*]
  refine hb.instSafe 0x50 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
  refine hb.ldr64Safe 0xd8 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.instSafe 0xdc rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_addImm_sp]; simp [*]
  refine hb.instSafe 0xe0 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_ret]; simp [*]
  refine hret n _ (Nat.le_refl n) ⟨?_, ?_, ?_, ?_, ?_⟩
  all_goals simp (maxDischargeDepth := 16) [*]

/-- **The LCB loop from its head**, every execution. -/
theorem lcb_loop_safe {R wr : BitVec 64} {T : List TraceEvent} {buf n : Nat} {bytes : List UInt8}
    (cx : LcbCtx page M S B wr buf n bytes) (hok : TraceOk o (T ++ writeEvents 2 bytes))
    (hret : ∀ j t, j ≤ n → Returned M S R 0x60 T (bytes.take j) t → AllSafe page (Good page o) t) :
    ∀ j t, j ≤ n → LcbHead M S B R T buf n bytes j t → AllSafe page (Good page o) t
  | j, t, hj, hs => by
    by_cases he : j = n
    · subst he; exact lcb_done_safe cx hok hret hs
    · exact lcb_iter_safe cx hok hret hs (by omega) fun j' t' _ hj' hs' =>
        lcb_loop_safe cx hok hret j' t' hj' hs'
  termination_by j => n - j

/-- **The LCB `write_all`, from its entry**, every execution. -/
theorem lcb_writeAll_safe {R wr : BitVec 64} {buf n : Nat} {bytes : List UInt8}
    (cx : LcbCtx page M S B wr buf n bytes) (run : s.status = .Running) (hm : s.mem = M)
    (hpc : s.pc = B) (hsp : s.sp = S + 0x60#64) (h0 : s.readReg64 (.gpr 0#5) = BitVec.ofNat 64 buf)
    (h1 : s.readReg64 (.gpr 1#5) = BitVec.ofNat 64 n) (h30 : s.readReg64 (.gpr 0x1e#5) = R)
    (hok : TraceOk o (s.trace ++ writeEvents 2 bytes))
    (hret : ∀ j t, j ≤ n → Returned M S R 0x60 s.trace (bytes.take j) t → AllSafe page (Good page o) t) :
    AllSafe page (Good page o) s := by
  have hb : Body M S B 0x60 (lcbBody wr) := ⟨cx.code, cx.align⟩
  have hfr : Frame M S 0x60 M := Frame.refl cx.frameRead cx.frameWrite
  have hS : S + 0x60#64 - 0x60#64 = S := BitVec.add_sub_cancel _ _
  have hok0 := hok.self
  refine hb.instSafe 0 rfl rfl (by simp [*]) ?_; rw [exec_subImm_sp]; simp [*]
  refine hb.str64Safe 0x04 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64Safe 0x08 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64Safe 0x0c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64Safe 0x10 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64Safe 0x14 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64Safe 0x18 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64Safe 0x1c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64Safe 0x20 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64Safe 0x24 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.ldr64Safe 0x28 rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.str64Safe 0x2c rfl (by simp (maxDischargeDepth := 16) [*]) (by decide) ?_; simp [*]
  refine hb.instSafe 0x30 rfl rfl (by simp (maxDischargeDepth := 16) [*]) ?_; rw [exec_b]; simp [*]
  refine lcb_loop_safe cx hok hret 0 _ (Nat.zero_le _) ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  all_goals simp (maxDischargeDepth := 16) [*, writeEvents_nil]

/-! ## A checked call, and the tail -/

/-- **The write loop from a checked call, every execution**: from `writeAllCall be page s` (`h`),
the `n = x1` bytes at `x0` readable at `s` as `bytes` (`hb`), stdout empty at `s` (`hout`),
`s.stderrBytes` followed by `bytes` a prefix of `o.stderrBits` (`herr`), and a continuation `hk`
giving `AllSafe page (Good page o)` at every state `write_all` can return in with the first `j`
bytes delivered, for every `j ≤ bytes.length` (`Returned` with `bytes.take j`), every state every
execution from `s` reaches satisfies `Good page o`. -/
theorem writeAllCall_safe {page : Nat} {be : Backend} {o : Expected} {bytes : List UInt8} {s : State}
    (h : writeAllCall be page s = true)
    (hb : readBytes s.mem (s.readReg64 (.gpr 0#5)).toNat (s.readReg64 (.gpr 1#5)).toNat = some bytes)
    (hout : s.stdoutBytes = [])
    (herr : s.stderrBytes ++ bytes.map (·.toBitVec) <+: o.stderrBits)
    (hk : ∀ j t, j ≤ bytes.length →
      Returned s.mem (s.sp - BitVec.ofNat 64 be.frame) (s.readReg64 (.gpr 0x1e#5)) be.frame s.trace
        (bytes.take j) t → AllSafe page (Good page o) t) :
    AllSafe page (Good page o) s := by
  have hok := traceOk_of (o := o) hout herr
  unfold writeAllCall at h
  split at h
  · next wr _ =>
    simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq] at h
    obtain ⟨⟨⟨⟨⟨⟨⟨⟨run, hcode⟩, hstub⟩, hal⟩, hsep⟩, hF⟩, hmax⟩, hrd⟩, hwr⟩ := h
    have hlen := (readBytes_some hb).2.1
    have hn := (readBytes_some hb).1
    have apart : ∀ i < (s.readReg64 (.gpr 1#5)).toNat, ∀ c < be.frame,
        BitVec.ofNat 64 ((s.readReg64 (.gpr 0#5)).toNat + i) ≠
          s.sp - BitVec.ofNat 64 be.frame + BitVec.ofNat 64 c := by
      by_cases hn : (s.readReg64 (.gpr 1#5)).toNat = 0
      · intro i hi; omega
      · exact apart_of_le (hlen (by omega)) hF hsep
    have hsp : s.sp = s.sp - BitVec.ofNat 64 be.frame + BitVec.ofNat 64 be.frame :=
      (BitVec.sub_add_cancel _ _).symm
    have hk' := fun j t (hj : j ≤ (s.readReg64 (.gpr 1#5)).toNat) => hk j t (by omega)
    cases be with
    | llvm =>
      exact llvm_writeAll_safe (s := s)
        ⟨hcode, hstub, hal, hb, apart, hmax, hrd, hwr⟩ run rfl rfl hsp (by simp) (by simp) rfl hok hk'
    | lcb =>
      exact lcb_writeAll_safe (s := s)
        ⟨hcode, hstub, hal, hb, apart, hmax, hrd, hwr⟩ run rfl rfl hsp (by simp) (by simp) rfl hok hk'
  · cases h

/-- **The `_exit` tail after `write_all` returns, every execution**: from `tailAt .exit code M R`,
a `Returned` state `t` with stdout empty and stderr a prefix of `o.stderrBits`, and
`exitStatus code.toNat = o.status`, every state every execution from `t` reaches satisfies
`Good page o`. -/
theorem tailAt_safe {page : Nat} {o : Expected} {M : Memory} {S R : BitVec 64} {F : Nat}
    {code : BitVec 16} {T : List TraceEvent} {bs : List UInt8} {t : State}
    (h : tailAt .exit code M R = true) (ht : Returned M S R F T bs t)
    (hst : Syscall.exitStatus code.toNat = o.status)
    (hout : t.stdoutBytes = []) (herr : t.stderrBytes <+: o.stderrBits) :
    AllSafe page (Good page o) t := by
  unfold tailAt at h
  split at h
  · next e _ =>
    rw [Bool.and_eq_true] at h
    obtain ⟨hc, hs⟩ := h
    obtain ⟨run, hpc, hsp, hfr, -⟩ := ht
    have hok : TraceOk o t.trace := fun v hv => by
      have e1 : v.stdoutBytes = t.stdoutBytes := by unfold State.stdoutBytes; rw [hv]
      have e2 : v.stderrBytes = t.stderrBytes := by unfold State.stderrBytes; rw [hv]
      exact ⟨e1.trans hout, e2 ▸ herr⟩
    refine instSafe_at (S := S) (F := F) hc 0 rfl rfl (by simp [*]) ?_; rw [exec_movz32]; simp [*]
    refine instSafe_at (S := S) (F := F) hc 4 rfl rfl (by simp [*]) ?_; rw [exec_bl]; simp [*]
    refine instSafe_at (S := S) (F := F) hs 0 rfl rfl (by simp [*]) ?_; rw [exec_movz64]; simp [*]
    refine exitSafe_at (S := S) (F := F) hs 4 rfl (by simp [*]) (call_exit (by simp)) ?_
    refine good_stopped (by simp) (fun _ => by simp) ((hok _ (by simp)).1) ((hok _ (by simp)).2)
      (.inl ⟨_, rfl, ?_⟩)
    simp
    rw [Nat.mod_eq_of_lt (by have := code.isLt; omega)]; exact hst
  · cases h

end Concrete.NativeImage.Arm64WriteAll
