import Concrete.NativeImage.Arm64Svc

/-!
# Runs of the aarch64-linux machine (R-0754)

`Steps page s s'` is the reflexive-transitive closure of the machine step `Arm64Svc.Step`: the
states a run from `s` can reach, under every choice the relation leaves to Linux.

**The launch premise.** Whether a `write` returns, and how much it delivers, is the environment's:
`SvcStep` admits several outcomes at a `write`: completion (`SvcStep.write`, every
`Syscall.WriteOutcome` it allows) and death by `SIGPIPE` (`SvcStep.sigpipe`). It has no waiting
transition, so a `write` that blocks forever is not an execution of the model.
The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.
`ConcreteChecks.NativeImage.RunControls` runs other outcomes of the `trap` image's `write`.

**Every execution under the premise.** `ReadyRun page n s u` is an execution of `n` steps from `s`
to `u`, each a machine step satisfying the premise. `AllReady page b P s` is the claim about every
such execution from `s` (its documentation states it); `AllReady.stops` derives from it that one
such execution stops. Its rules follow the machine one step at a time: `AllReady.inst` (an
instruction in the domain, whose step is unique), `AllReady.exit` (`exit_group`) and
`AllReady.write2` (a `write` to fd 2, one branch for every count the premise admits).

**Deterministic stretches, computed.** `next page pol s` computes at most one successor, with the
policy `pol` choosing a `write`'s outcome (`WritePolicy`); every successor it returns is a `Step`
(`next_step`), and it may return `none` where `Step` has successors (for example a `write` whose
count exceeds `MAX_RW_COUNT` under `.full`). `detRun page stop fuel s`
follows `next` from `s` until a state satisfying `stop`, refusing any `write` on the way (where the
premise leaves a choice); `detRun_sound` turns a kernel evaluation of it into `AllReady` of `s` from
`AllReady` of the state it stops at, with the bound increased by the steps taken. `runTo page pol stop fuel s` follows one policy to the first state
satisfying `stop`; `runTo_steps` proves that state reachable, so a kernel evaluation of `runTo`
proves that the image can reach it (the controls of those other outcomes), and under a
policy whose computed successors satisfy the premise (`WritePolicy.progress` selects `.full` and
`.upTo`) `runTo_ready` proves it reached by an execution under the premise. `write2At s` is the
`write` to fd 2 the instruction at `s` makes; where `next` returns a successor there under `.upTo k`
or `.failed errno`, `next_upTo_short` and `next_failed` classify it.
The write steps `Arm64Run.ShortWrite` and `Arm64Run.FailedWrite` are stated in their documentation.
-/

namespace Concrete.NativeImage.Arm64Run

open Arm64
open Arm64.Reg (x0 x1 x2 x8)
open Concrete.NativeImage.Syscall (Call WriteOutcome Delivers)
open Concrete.NativeImage.Arm64Svc

/-- **The states a run can reach**: the reflexive-transitive closure of `Step page`. -/
inductive Steps (page : Nat) : State → State → Prop where
  | refl (s : State) : Steps page s s
  | tail {s t u : State} : Steps page s t → Step page t u → Steps page s u

theorem Steps.trans {page : Nat} {s t u : State} (h₁ : Steps page s t) (h₂ : Steps page t u) :
    Steps page s u := by
  induction h₂ with
  | refl => exact h₁
  | tail _ h ih => exact .tail ih h

/-- The `n` bytes the process can read from `buf` on, in order. -/
def readBytes (m : Memory) (buf : Nat) : Nat → Option (List UInt8)
  | 0 => some []
  | n + 1 => do
    let b ← readable m buf
    let rest ← readBytes m (buf + 1) n
    pure (b :: rest)

theorem readable_lt {m : Memory} {addr : Nat} {b : UInt8} (h : readable m addr = some b) :
    addr < 2 ^ 64 := by
  unfold readable at h
  split at h
  · next hc => exact hc.1
  · cases h

theorem readBytes_some : ∀ {m : Memory} {buf n : Nat} {bytes : List UInt8},
    readBytes m buf n = some bytes →
      bytes.length = n ∧ (0 < n → buf + n ≤ 2 ^ 64) ∧
        ∀ i (h : i < bytes.length), readable m (buf + i) = some bytes[i]
  | _, _, 0, bytes, h => by
    simp only [readBytes, Option.some.injEq] at h
    subst h
    exact ⟨rfl, fun h => absurd h (Nat.lt_irrefl 0), fun _ h => absurd h (Nat.not_lt_zero _)⟩
  | m, buf, n + 1, bytes, h => by
    simp only [readBytes, Option.bind_eq_bind, Option.bind_eq_some_iff, Option.pure_def,
      Option.some.injEq] at h
    obtain ⟨b, hb, rest, hr, rfl⟩ := h
    obtain ⟨hl, hlt, hi⟩ := readBytes_some hr
    have hbuf := readable_lt hb
    refine ⟨by simp [hl], fun _ => ?_, ?_⟩
    · cases n with
      | zero => simp; omega
      | succ n => have := hlt (Nat.succ_pos n); omega
    · intro i hi'
      cases i with
      | zero => simpa using hb
      | succ i =>
        have := hi i (by simp at hi'; omega)
        simpa [Nat.add_assoc, Nat.add_comm 1 i] using this

/-- **Reading fewer bytes reads a prefix.** -/
theorem readBytes_take : ∀ {m : Memory} {buf n k : Nat} {bytes bs : List UInt8},
    readBytes m buf n = some bytes → k ≤ n → readBytes m buf k = some bs → bs = bytes.take k
  | _, _, _, 0, _, bs, _, _, hk => by simp only [readBytes, Option.some.injEq] at hk; simp [hk]
  | m, buf, n + 1, k + 1, bytes, bs, hn, hle, hk => by
    simp only [readBytes, Option.bind_eq_bind, Option.bind_eq_some_iff, Option.pure_def,
      Option.some.injEq] at hn hk
    obtain ⟨b, hb, rest, hr, rfl⟩ := hn
    obtain ⟨b', hb', rest', hr', rfl⟩ := hk
    rw [hb] at hb'; cases hb'
    rw [readBytes_take hr (by omega) hr']; rfl
  | _, _, 0, _ + 1, _, _, _, hle, _ => absurd hle (by omega)

/-- **The rest of the buffer, after its first `k` bytes.** -/
theorem readBytes_drop : ∀ {m : Memory} {buf n : Nat} {bytes : List UInt8} (k : Nat),
    readBytes m buf n = some bytes → k ≤ n → readBytes m (buf + k) (n - k) = some (bytes.drop k)
  | _, _, _, _, 0, h, _ => by simpa using h
  | m, buf, n + 1, bytes, k + 1, h, hle => by
    simp only [readBytes, Option.bind_eq_bind, Option.bind_eq_some_iff, Option.pure_def,
      Option.some.injEq] at h
    obtain ⟨b, _, rest, hr, rfl⟩ := h
    have := readBytes_drop k hr (by omega)
    rw [show buf + (k + 1) = buf + 1 + k by omega, show n + 1 - (k + 1) = n - k by omega]
    simpa using this
  | _, _, 0, _, _ + 1, _, hle => absurd hle (by omega)

/-- If `buf < 2^64` and `readBytes m buf n` returns `bytes`, then `Delivers (readable m) buf bytes`
holds. -/
theorem delivers_of_readBytes {m : Memory} {buf n : Nat} {bytes : List UInt8} (hbuf : buf < 2 ^ 64)
    (h : readBytes m buf n = some bytes) : Delivers (readable m) buf bytes := by
  obtain ⟨hl, hlt, hi⟩ := readBytes_some h
  refine ⟨?_, hi⟩
  cases n with
  | zero => simp [hl]; omega
  | succ n => rw [hl]; exact hlt (Nat.succ_pos n)

/-- The buffer argument of a `write` is a 64-bit register value. -/
theorem call_write_buf {s : State} {fd buf count : Nat} (hc : call s = some (.write fd buf count)) :
    buf < 2 ^ 64 := by
  obtain (⟨-, e⟩ | ⟨-, e⟩) := Syscall.decode_some_iff.mp hc
  · cases e; exact (s.readReg64 x1).isLt
  · cases e

/-! ## The launch premise and every execution under it -/

/-- **Launch premise `StderrReady`**, catalogued as `P_stderr_exit` (`Concrete/PremiseCatalog.lean`).
This documentation is the one statement of the premise. Other text cites it through a pointer
sentence, which `scripts/checks/doc_links.sh` enforces for Markdown and Lean module headers.

The definition constrains one step, from `s` to `s'`. The step is a *qualifying write* when the word
fetched at `s` is not a UDF word and decodes to `svc #0`, the call is `write(2, buf, count)`,
`0 < count`, and all `count` bytes at `buf` are readable (`readBytes s.mem buf count` is defined).
At a qualifying write, `s'` is `afterWrite s 2 bytes (.delivered k)` for some `k` with `0 < k`,
`k ≤ count` and `k ≤ MAX_RW_COUNT` (`Syscall.maxRwCount page`), `bytes` the first `k` bytes at
`buf`: the `write` returns `k`, does not return `-errno` (`EAGAIN`, `EINTR`, `EPIPE`, `ENOSPC` or any
other: no `.failed` outcome) and is not ended by `SIGPIPE` (no `SvcStep.sigpipe`). Short writes
(`k < count`) are admitted. Every other step satisfies the premise whatever it does: a `write` of
`0` bytes, a `write` whose `count` bytes at `buf` are not all readable, any other call or
instruction, and `SIGILL` at a UDF word (`Step.undefined`), a synchronous fault the image raises
itself.

Two parts of the launch assumption are outside this per-step definition:
- *Progress.* The launch assumes that a qualifying `write` returns, taking one of the steps this
  definition admits, rather than blocking forever. `SvcStep` has only completion (`SvcStep.write`)
  and signal (`SvcStep.sigpipe`) outcomes at a `write`, and no waiting transition: a call that
  blocks forever is outside the model's executions (no step of the relation waits at it), and this
  per-step definition does not mention it; the launch assumption excludes it. `AllReady`'s clause
  that every running state has a step satisfying the premise is not this assumption: theorems
  prove it about the relation (`AllReady.write2` at a `write` to fd 2 of `0 < count ≤ MAX_RW_COUNT`
  readable bytes).
- *External signals.* The launch assumes that no signal is sent to the process from outside it.
  The relation models no externally delivered signal, so this is the relation's scope, not a
  conjunct of the definition.

It is an environment premise, not a theorem, and it is behavioural: no property of the descriptor
is claimed sufficient for it. Examples of launches that usually satisfy it (examples, not
guarantees): fd 2 a terminal, a regular file on a filesystem with space, or a blocking pipe its
reader reads to the end. The launch assumption excludes outcomes, not descriptor settings; examples
of excluded outcomes at a qualifying write (through this definition, its progress part or a signal
the relation does not model), with settings that can produce them: `EAGAIN` from a full pipe or
socket with `O_NONBLOCK` set on fd 2, or from a socket whose `SO_SNDTIMEO` timeout expires;
`ENOSPC` from `/dev/full` or a full disk; `SIGXFSZ` (or `EFBIG` when it is ignored) from a file at
its `RLIMIT_FSIZE` limit; `SIGPIPE` (or `EPIPE` when `SIGPIPE` is ignored) from a closed pipe or
socket; a write that blocks forever because the reader stops reading; and a signal sent to the
process.

It does not say that a buffer is delivered whole; that is the runtime's write loop,
`Arm64WriteAll.writeAllCall_sound`, whose own premises are stated in its documentation. -/
def StderrReady (page : Nat) (s s' : State) : Prop :=
  ∀ w buf count, fetch s = some w → udfWord w = false → Arm64.decode w = some svc0 →
    call s = some (.write 2 buf count) → 0 < count → (readBytes s.mem buf count).isSome = true →
    ∃ k bytes, 0 < k ∧ k ≤ count ∧ k ≤ Syscall.maxRwCount page ∧ readBytes s.mem buf k = some bytes ∧
      s' = afterWrite s 2 bytes (.delivered k)

/-- A step from an instruction other than `svc #0` satisfies the premise: it constrains only
`write`s. -/
theorem ready_of_not_svc {page : Nat} {s s' : State} {w : BitVec 32} {i : Instr}
    (hf : fetch s = some w) (hd : Arm64.decode w = some i) (hi : i ≠ svc0) : StderrReady page s s' := by
  intro w' _ _ hf' _ hd'
  rw [hf] at hf'; cases hf'; rw [hd] at hd'; cases hd'; exact absurd rfl hi

theorem ne_svc0_of_inDomain {i : Instr} (h : inDomain i = true) : i ≠ svc0 := by
  rintro rfl; cases h

/-- A step at `svc #0` whose call is not a `write` to fd 2 satisfies the premise. -/
theorem ready_of_call {page : Nat} {s s' : State}
    (hc : ∀ buf count, call s ≠ some (.write 2 buf count)) : StderrReady page s s' :=
  fun _ buf count _ _ _ hc' => absurd hc' (hc buf count)

/-- **An execution of `n` steps under the premise**: each a machine step satisfying `StderrReady`. -/
inductive ReadyRun (page : Nat) : Nat → State → State → Prop where
  | refl (s : State) : ReadyRun page 0 s s
  | head {n : Nat} {s t u : State} (h : Step page s t) (hr : StderrReady page s t)
      (rest : ReadyRun page n t u) : ReadyRun page (n + 1) s u

/-- A stopped state has no step. -/
theorem not_step_of_stopped {page : Nat} {s t : State} (hs : s.status ≠ .Running) : ¬ Step page s t := by
  intro h
  cases h with
  | svc run => exact hs run
  | inst run => exact hs run
  | undefined run => exact hs run

/-- **Every execution from `s` under the premise** takes at most `b` steps, never reaches a running
state without a step satisfying the premise, and stops only in states satisfying `P`. -/
def AllReady (page b : Nat) (P : State → Prop) (s : State) : Prop :=
  ∀ n u, ReadyRun page n s u → n ≤ b ∧
    (u.status = .Running → ∃ v, Step page u v ∧ StderrReady page u v) ∧ (u.status ≠ .Running → P u)

namespace AllReady

variable {page b : Nat} {P : State → Prop} {s : State}

/-- A stopped state satisfying `P`. -/
theorem stop (hs : s.status ≠ .Running) (hp : P s) : AllReady page b P s := by
  intro n u hu
  cases hu with
  | refl => exact ⟨Nat.zero_le _, fun e => absurd e hs, fun _ => hp⟩
  | head h => exact absurd h (not_step_of_stopped hs)

/-- **One step, every outcome the premise admits**: a running state with a step satisfying the
premise, every such step leading to a state whose executions satisfy the claim. -/
theorem step (run : s.status = .Running) (hex : ∃ v, Step page s v ∧ StderrReady page s v)
    (hall : ∀ v, Step page s v → StderrReady page s v → AllReady page b P v) :
    AllReady page (b + 1) P s := by
  intro n u hu
  cases hu with
  | refl => exact ⟨Nat.zero_le _, fun _ => hex, fun e => absurd run e⟩
  | head h hr rest =>
    obtain ⟨hle, hrun, hp⟩ := hall _ h hr _ _ rest
    exact ⟨Nat.succ_le_succ hle, hrun, hp⟩

theorem mono {b' : Nat} {Q : State → Prop} (hb : b ≤ b') (hq : ∀ u, P u → Q u)
    (h : AllReady page b P s) : AllReady page b' Q s := fun n u hu =>
  let ⟨hle, hrun, hp⟩ := h n u hu
  ⟨Nat.le_trans hle hb, hrun, fun e => hq u (hp e)⟩

/-- The claim of a state after a step it makes, with one step fewer. -/
theorem after (h : AllReady page b P s) {v : State} (hs : Step page s v) (hr : StderrReady page s v) :
    AllReady page (b - 1) P v := by
  intro n u hu
  obtain ⟨hle, hrun, hp⟩ := h (n + 1) u (.head hs hr hu)
  exact ⟨by omega, hrun, hp⟩

/-- **Some execution under the premise stops.** -/
theorem stops : ∀ {b : Nat} {s : State}, AllReady page b P s →
    ∃ n u, ReadyRun page n s u ∧ u.status ≠ .Running
  | b, s, h => by
    by_cases hs : s.status = .Running
    · obtain ⟨v, hv, hr⟩ := (h 0 s (.refl s)).2.1 hs
      have hb : 1 ≤ b := (h 1 v (.head hv hr (.refl v))).1
      have : b - 1 < b := by omega
      obtain ⟨n, u, hu, hstop⟩ := stops (h.after hv hr)
      exact ⟨n + 1, u, .head hv hr hu, hstop⟩
    · exact ⟨0, s, .refl s, hs⟩
  termination_by b => b

/-- **An instruction in the domain**: its step is the vendored evaluator's, and it is the only one. -/
theorem inst {w : BitVec 32} {i : Instr} (run : s.status = .Running) (hf : fetch s = some w)
    (hu : udfWord w = false) (hd : Arm64.decode w = some i) (hdom : inDomain i = true)
    (h : AllReady page b P (execInstWithSvc noSyscalls i s)) : AllReady page (b + 1) P s := by
  have hi := ne_svc0_of_inDomain hdom
  refine step run ⟨_, .inst run hf hu hd hdom, ready_of_not_svc hf hd hi⟩ fun v hv _ => ?_
  cases hv with
  | svc _ hf' _ hd' => rw [hf] at hf'; cases hf'; rw [hd] at hd'; cases hd'; exact absurd rfl hi
  | inst _ hf' _ hd' => rw [hf] at hf'; cases hf'; rw [hd] at hd'; cases hd'; exact h
  | undefined _ hf' hu' => rw [hf] at hf'; cases hf'; rw [hu] at hu'; cases hu'

/-- **`exit_group`**: the only step sets the status to `.Exited x0`. -/
theorem exit {w : BitVec 32} {code : Nat} (run : s.status = .Running) (hf : fetch s = some w)
    (hu : udfWord w = false) (hd : Arm64.decode w = some svc0) (hc : call s = some (.exitGroup code))
    (hp : P (s.setStatus (.Exited (s.readReg64 x0)))) : AllReady page 1 P s := by
  have hready : ∀ v, StderrReady page s v := fun _ => ready_of_call fun _ _ e => by
    rw [hc] at e; cases e
  refine step run ⟨_, .svc run hf hu hd (.exitGroup hc), hready _⟩ fun v hv _ => ?_
  have := (step_svc_iff hf hu hd).mp hv
  exact stop (by rw [(exit_step this.2 hc).1]; nofun) (by rw [(exit_step this.2 hc).1]; exact hp)

/-- **A UDF word**: the only step kills the process with `SIGILL`. -/
theorem undefined {w : BitVec 32} (run : s.status = .Running) (hf : fetch s = some w)
    (hu : udfWord w = true) (hp : P (s.setStatus sigillStatus)) : AllReady page 1 P s := by
  have hready : ∀ v, StderrReady page s v := fun _ w' _ _ hf' hu' => by
    rw [hf] at hf'; cases hf'; rw [hu] at hu'; cases hu'
  refine step run ⟨_, .undefined run hf hu, hready _⟩ fun v hv _ => ?_
  cases hv with
  | svc _ hf' hu' => rw [hf] at hf'; cases hf'; rw [hu] at hu'; cases hu'
  | inst _ hf' hu' => rw [hf] at hf'; cases hf'; rw [hu] at hu'; cases hu'
  | undefined => exact stop (by nofun) hp

/-- **A `write` to fd 2 under the premise**, of `0 < count ≤ MAX_RW_COUNT` readable bytes: one
branch for every count `k`, `0 < k ≤ count`, the first `k` bytes delivered; full delivery is one of
them, so a step exists. -/
theorem write2 {w : BitVec 32} {buf count : Nat} {bytes : List UInt8} (run : s.status = .Running)
    (hf : fetch s = some w) (hu : udfWord w = false) (hd : Arm64.decode w = some svc0)
    (hc : call s = some (.write 2 buf count)) (hpos : 0 < count)
    (hmax : count ≤ Syscall.maxRwCount page) (hb : readBytes s.mem buf count = some bytes)
    (h : ∀ k, 0 < k → k ≤ count → AllReady page b P (afterWrite s 2 (bytes.take k) (.delivered k))) :
    AllReady page (b + 1) P s := by
  have hbuf := call_write_buf hc
  have hl := (readBytes_some hb).1
  have hfull : Step page s (afterWrite s 2 bytes (.delivered count)) :=
    .svc run hf hu hd (.write hc (.delivered count) ⟨Nat.le_refl _, hmax⟩ bytes hl
      (delivers_of_readBytes hbuf hb))
  have hready : StderrReady page s (afterWrite s 2 bytes (.delivered count)) := by
    intro w' buf' count' hf' _ _ hc' _ _
    rw [hc] at hc'; cases hc'
    exact ⟨count, bytes, hpos, Nat.le_refl _, hmax, hb, rfl⟩
  refine step run ⟨_, hfull, hready⟩ fun v _ hr => ?_
  obtain ⟨k, bs, hk, hkc, _, hbs, rfl⟩ := hr w buf count hf hu hd hc hpos (by rw [hb]; rfl)
  rw [readBytes_take hb hkc hbs]
  exact h k hk hkc

end AllReady

/-! ## Computed steps -/

/-- The outcome a computed step gives a `write`. -/
inductive WritePolicy where
  /-- Request delivery of all `count` bytes, returning `count`; `svcNext` computes it only when
  `count ≤ MAX_RW_COUNT` and the `count` bytes are readable. -/
  | full
  /-- Request delivery of `min (max k 1) count` bytes (which may be all of them, and is zero when
  `count = 0`), returning that number; `svcNext` computes it only when that number is at most
  `MAX_RW_COUNT` and those bytes are readable. -/
  | upTo (k : Nat)
  /-- Request the return `-errno`, delivering nothing; `svcNext` computes it only when
  `Syscall.ErrnoValid errno`. -/
  | failed (errno : Nat)
  /-- Request delivery of `min k count` bytes, then death by `SIGPIPE`; `svcNext` computes it only
  when that number is at most `MAX_RW_COUNT` and those bytes are readable. -/
  | sigpipeAfter (k : Nat)
  deriving DecidableEq, Repr

/-- The successor `next` takes at `svc #0` under policy `pol`. -/
def svcNext (page : Nat) (pol : WritePolicy) (s : State) : Option State :=
  match call s with
  | some (.write fd buf count) =>
    match pol with
    | .full =>
      if count ≤ Syscall.maxRwCount page then
        (readBytes s.mem buf count).map fun bytes => afterWrite s fd bytes (.delivered count)
      else none
    | .upTo k =>
      if min (max k 1) count ≤ Syscall.maxRwCount page then
        (readBytes s.mem buf (min (max k 1) count)).map fun bytes =>
          afterWrite s fd bytes (.delivered (min (max k 1) count))
      else none
    | .failed errno =>
      if Syscall.ErrnoValid errno then some (afterWrite s fd [] (.failed errno)) else none
    | .sigpipeAfter k =>
      if min k count ≤ Syscall.maxRwCount page then
        (readBytes s.mem buf (min k count)).map fun bytes => killedAfter s fd bytes
      else none
  | some (.exitGroup _) => some (s.setStatus (.Exited (s.readReg64 x0)))
  | none => some (noSyscalls s)

/-- The successor `nextWith decode` computes, for an instruction decoder `decode`: `none` at a state
that is not running, at a fetch that fails, at a word other than a UDF word that `decode` refuses,
at an instruction outside the domain other than `svc #0`, and at a `svc #0` where `svcNext` returns
`none` (a `write` whose policy's requested successor it cannot compute). The decoder is a parameter
only so that R-0746's conformance check can plant a decoder bug (`IsaConformance.Mutation.decode`)
in the model it tests; the checker's step is `next`, the vendored decoder's. -/
def nextWith (decode : BitVec 32 → Option Instr) (page : Nat) (pol : WritePolicy) (s : State) :
    Option State :=
  if s.status = .Running then
    match fetch s with
    | none => none
    | some w =>
      if udfWord w then some (s.setStatus sigillStatus)
      else
        match decode w with
        | none => none
        | some i =>
          if i = svc0 then svcNext page pol s
          else if inDomain i then some (execInstWithSvc noSyscalls i s)
          else none
  else none

/-- The successor the checker computes: `nextWith` under the vendored decoder `Arm64.decode`. -/
def next (page : Nat) (pol : WritePolicy) (s : State) : Option State :=
  nextWith Arm64.decode page pol s

/-- **`svcNext` takes a `SvcStep`**, under every policy. -/
theorem svcNext_step {page : Nat} {pol : WritePolicy} {s s' : State} (h : svcNext page pol s = some s') :
    SvcStep page s s' := by
  unfold svcNext at h
  split at h
  · next fd buf count hc =>
    have hbuf := call_write_buf hc
    split at h
    · split at h
      · next hmax =>
        obtain ⟨bytes, hb, rfl⟩ := Option.map_eq_some_iff.mp h
        exact .write hc (.delivered count) ⟨Nat.le_refl _, hmax⟩ bytes (readBytes_some hb).1
          (delivers_of_readBytes hbuf hb)
      · cases h
    · next k =>
      split at h
      · next hmax =>
        obtain ⟨bytes, hb, rfl⟩ := Option.map_eq_some_iff.mp h
        exact .write hc (.delivered _) ⟨Nat.min_le_right _ _, hmax⟩ bytes (readBytes_some hb).1
          (delivers_of_readBytes hbuf hb)
      · cases h
    · split at h
      · next errno he =>
        cases h
        exact .write hc (.failed errno) he [] rfl (Syscall.delivers_nil _ (Nat.le_of_lt hbuf))
      · cases h
    · next k =>
      split at h
      · next hmax =>
        obtain ⟨bytes, hb, rfl⟩ := Option.map_eq_some_iff.mp h
        have hl := (readBytes_some hb).1
        exact .sigpipe hc bytes (hl ▸ Nat.min_le_right _ _) (hl ▸ hmax) (delivers_of_readBytes hbuf hb)
      · cases h
  · next code hc => cases h; exact .exitGroup hc
  · next hc => cases h; exact .refuse hc

/-- **`next` takes a machine step**, under every policy. -/
theorem next_step {page : Nat} {pol : WritePolicy} {s s' : State} (h : next page pol s = some s') :
    Step page s s' := by
  unfold next nextWith at h
  split at h
  · next run =>
    split at h
    · cases h
    · next w hf =>
      split at h
      · next hu => cases h; exact .undefined run hf hu
      · next hu =>
        have hu : udfWord w = false := by simpa using hu
        split at h
        · cases h
        · next i hd =>
          split at h
          · next hi => subst hi; exact .svc run hf hu hd (svcNext_step h)
          · split at h
            · next hdom => cases h; exact .inst run hf hu hd hdom
            · cases h
  · cases h

/-- Selects `.full` and `.upTo`, the policies whose computed successors satisfy `StderrReady`
(`next_ready`). Each policy selects the bytes it delivers: `.full` all `count`, `.upTo k` the first
`min (max k 1) count`. Where `svcNext` computes a successor at a `write` (the selected bytes are
readable and their number is within `MAX_RW_COUNT`), that successor delivers at least one byte when
the call asks for any. The flag promises no successor: `svcNext` returns `none` at a `write` whose
selected bytes are not all readable or whose selected number exceeds `MAX_RW_COUNT`. Readability is
of the selected bytes only, so on one partly readable buffer the policies can differ: a write of
two bytes with only the first readable has no successor under `.full` and a one-byte delivery under
`.upTo 1`. -/
def WritePolicy.progress : WritePolicy → Bool
  | .full | .upTo _ => true
  | .failed _ | .sigpipeAfter _ => false

/-- **A computed step under a `WritePolicy.progress` policy satisfies the premise**: every step
`next page pol` returns under `.full` or `.upTo k` does. -/
theorem next_ready {page : Nat} {pol : WritePolicy} {s t : State} (hp : pol.progress = true)
    (h : next page pol s = some t) : StderrReady page s t := by
  intro w buf count hf hu hd hc hpos _
  unfold next nextWith at h
  split at h
  · rw [hf] at h
    simp only [hu, Bool.false_eq_true, ↓reduceIte, hd] at h
    unfold svcNext at h
    rw [hc] at h
    cases pol with
    | full =>
      simp only at h
      split at h
      · next hmax =>
        obtain ⟨bytes, hb, rfl⟩ := Option.map_eq_some_iff.mp h
        exact ⟨count, bytes, hpos, Nat.le_refl _, hmax, hb, rfl⟩
      · cases h
    | upTo k =>
      simp only at h
      split at h
      · next hmax =>
        obtain ⟨bytes, hb, rfl⟩ := Option.map_eq_some_iff.mp h
        exact ⟨_, bytes, by omega, Nat.min_le_right _ _, hmax, hb, rfl⟩
      · cases h
    | failed => cases hp
    | sigpipeAfter => cases hp
  · cases h

/-- The first state, within `fuel` steps of `next page pol` from `s`, that satisfies `stop`; `none`
if `next` has no successor first or the fuel runs out. -/
def runTo (page : Nat) (pol : WritePolicy) (stop : State → Bool) : Nat → State → Option State
  | 0, s => if stop s then some s else none
  | fuel + 1, s =>
    if stop s then some s
    else match next page pol s with
      | some t => runTo page pol stop fuel t
      | none => none

/-- **The state `runTo` returns is reachable and satisfies `stop`**, for every page size, policy,
fuel and start state. -/
theorem runTo_steps {page : Nat} {pol : WritePolicy} {stop : State → Bool} :
    ∀ {fuel : Nat} {s t : State}, runTo page pol stop fuel s = some t → Steps page s t ∧ stop t = true
  | 0, s, t, h => by
    unfold runTo at h
    split at h
    · next hs => cases h; exact ⟨.refl s, hs⟩
    · cases h
  | fuel + 1, s, t, h => by
    unfold runTo at h
    split at h
    · next hs => cases h; exact ⟨.refl s, hs⟩
    · split at h
      · next s' hs =>
        obtain ⟨ht, hstop⟩ := runTo_steps h
        exact ⟨(Steps.tail (.refl s) (next_step hs)).trans ht, hstop⟩
      · cases h

/-- **Under a policy whose computed successors satisfy the premise, the state `runTo` returns is
reached by an execution under the premise.** -/
theorem runTo_ready {page : Nat} {pol : WritePolicy} {stop : State → Bool} (hp : pol.progress = true) :
    ∀ {fuel : Nat} {s t : State}, runTo page pol stop fuel s = some t →
      ∃ n, ReadyRun page n s t ∧ stop t = true
  | 0, s, t, h => by
    unfold runTo at h
    split at h
    · next hs => cases h; exact ⟨0, .refl s, hs⟩
    · cases h
  | fuel + 1, s, t, h => by
    unfold runTo at h
    split at h
    · next hs => cases h; exact ⟨0, .refl s, hs⟩
    · split at h
      · next s' hs =>
        obtain ⟨n, hr, hstop⟩ := runTo_ready hp h
        exact ⟨n + 1, .head (next_step hs) (next_ready hp hs) hr, hstop⟩
      · cases h

/-- A state that is not running: where `runTo` stops to follow a run to its end. -/
def stopped (s : State) : Bool := decide (s.status ≠ .Running)

theorem stopped_iff {s : State} : stopped s = true ↔ s.status ≠ .Running := by
  simp [stopped]

/-- A running state with no step: the fetch fails, or the word is not a UDF word and is either
refused by the decoder or decodes outside the domain to an instruction other than `svc #0`. -/
def noStep (s : State) : Bool :=
  decide (s.status = .Running) &&
    match fetch s with
    | none => true
    | some w => !udfWord w && match Arm64.decode w with
      | none => true
      | some i => !inDomain i && decide (i ≠ svc0) && match i with | .udf _ => false | _ => true

theorem noStep_sound {page : Nat} {s : State} (h : noStep s = true) : ∀ v, ¬ Step page s v := by
  intro v hv
  unfold noStep at h
  rw [Bool.and_eq_true] at h
  obtain ⟨-, h'⟩ := h
  split at h'
  · next hf =>
    cases hv with
    | svc _ hf' => rw [hf] at hf'; cases hf'
    | inst _ hf' => rw [hf] at hf'; cases hf'
    | undefined _ hf' => rw [hf] at hf'; cases hf'
  · next w hf =>
    rw [Bool.and_eq_true, Bool.not_eq_true'] at h'
    obtain ⟨hu, h''⟩ := h'
    split at h''
    · next hd =>
      cases hv with
      | svc _ hf' _ hd' => rw [hf] at hf'; cases hf'; rw [hd] at hd'; cases hd'
      | inst _ hf' _ hd' => rw [hf] at hf'; cases hf'; rw [hd] at hd'; cases hd'
      | undefined _ hf' hu' => rw [hf] at hf'; cases hf'; rw [hu] at hu'; cases hu'
    · next i hd =>
      simp only [Bool.and_eq_true, Bool.not_eq_true', decide_eq_true_eq] at h''
      obtain ⟨⟨hdom, hi⟩, hudf⟩ := h''
      exact outside_no_step hf hd hdom hi (by rintro imm rfl; cases hudf) hv

/-! ## Deterministic stretches -/

/-- A running state whose instruction is not a non-UDF `svc #0` making a `write` (also true at a
running state whose fetch fails, where there is no step). Where it holds and `next page .full`
returns a successor, that successor is the only `Step` successor (`det_step`). -/
def detAt (s : State) : Bool :=
  s.status = .Running &&
    match fetch s with
    | none => true
    | some w =>
      if udfWord w = false ∧ Arm64.decode w = some svc0 then
        match call s with
        | some (.write ..) => false
        | _ => true
      else true

/-- **Where `detAt` holds and `next page .full s` returns `t`, `t` is the only `Step` successor,
and the step satisfies the premise.** -/
theorem det_step {page : Nat} {s t : State} (hr : detAt s = true) (hn : next page .full s = some t) :
    Step page s t ∧ StderrReady page s t ∧ ∀ u, Step page s u → u = t := by
  have hstep := next_step hn
  unfold detAt at hr
  rw [Bool.and_eq_true, decide_eq_true_eq] at hr
  obtain ⟨run, hr⟩ := hr
  unfold next nextWith at hn
  rw [ite_eq_left_of_eq_true _ _ (eq_true run)] at hn
  cases hs : hstep with
  | svc _ hf hu hd hsvc =>
    rw [hf] at hr hn
    simp only [hu, hd, and_self, ↓reduceIte, Bool.false_eq_true] at hr hn
    have hnw : ∀ buf count, call s ≠ some (.write 2 buf count) := fun buf count e => by
      rw [e] at hr; cases hr
    refine ⟨hstep, ready_of_call hnw, fun u hu' => ?_⟩
    have hsvc' := ((step_svc_iff hf hu hd).mp hu').2
    unfold svcNext at hn
    cases hsvc' with
    | write hc => rw [hc] at hr; cases hr
    | sigpipe hc => rw [hc] at hr; cases hr
    | exitGroup hc => rw [hc] at hn; cases hn; rfl
    | refuse hc => rw [hc] at hn; cases hn; rfl
  | inst _ hf hu hd hdom =>
    have hi := ne_svc0_of_inDomain hdom
    refine ⟨hstep, ready_of_not_svc hf hd hi, fun u hu' => ?_⟩
    rw [hf] at hn
    simp only [hu, Bool.false_eq_true, ↓reduceIte, hd, hi, hdom] at hn
    cases hn
    cases hu' with
    | svc _ hf' _ hd' => rw [hf] at hf'; cases hf'; rw [hd] at hd'; cases hd'; exact absurd rfl hi
    | inst _ hf' _ hd' => rw [hf] at hf'; cases hf'; rw [hd] at hd'; cases hd'; rfl
    | undefined _ hf' hu' => rw [hf] at hf'; cases hf'; rw [hu] at hu'; cases hu'
  | undefined _ hf hu =>
    clear hn
    refine ⟨hstep, ?_, fun u hu' => ?_⟩
    · intro w' _ _ hf' hu' _
      rw [hf] at hf'; cases hf'; rw [hu] at hu'; cases hu'
    · cases hu' with
      | svc _ hf' hu' => rw [hf] at hf'; cases hf'; rw [hu] at hu'; cases hu'
      | inst _ hf' hu' => rw [hf] at hf'; cases hf'; rw [hu] at hu'; cases hu'
      | undefined => rfl

/-- Follow `next page .full` from `s` until a state satisfying `stop`, within `fuel` steps; return
how many steps that took and the state. At each state `stop` is checked first (so a state satisfying
it is returned with `0` steps even with no fuel left); otherwise the result is `none` unless fuel
remains, `detAt` holds and `next page .full` returns a successor. -/
def detRun (page : Nat) (stop : State → Bool) : Nat → State → Option (Nat × State)
  | 0, s => if stop s then some (0, s) else none
  | fuel + 1, s =>
    if stop s then some (0, s)
    else if detAt s then
      match next page .full s with
      | some t => (detRun page stop fuel t).map fun p => (p.1 + 1, p.2)
      | none => none
    else none

/-- **What `detRun` establishes**: if `detRun page stop fuel s = some (m, t)`, then `stop t = true`,
and `AllReady page b P t` implies `AllReady page (b + m) P s`. -/
theorem detRun_sound {page : Nat} {stop : State → Bool} : ∀ {fuel : Nat} {s t : State} {m : Nat},
    detRun page stop fuel s = some (m, t) → stop t = true ∧
      ∀ {b : Nat} {P : State → Prop}, AllReady page b P t → AllReady page (b + m) P s
  | 0, s, t, m, h => by
    unfold detRun at h
    split at h
    · next hs => cases h; exact ⟨hs, fun h => h⟩
    · cases h
  | fuel + 1, s, t, m, h => by
    unfold detRun at h
    split at h
    · next hs => cases h; exact ⟨hs, fun h => h⟩
    · split at h
      · next hr =>
        split at h
        · next t' hn =>
          obtain ⟨⟨m', t''⟩, hrest, he⟩ := Option.map_eq_some_iff.mp h
          cases he
          obtain ⟨hstop, hall⟩ := detRun_sound hrest
          refine ⟨hstop, fun {b P} hP => ?_⟩
          obtain ⟨hstep, hready, huniq⟩ := det_step hr hn
          have run : s.status = .Running := by
            unfold detAt at hr; rw [Bool.and_eq_true, decide_eq_true_eq] at hr; exact hr.1
          have := AllReady.step run ⟨_, hstep, hready⟩ fun v hv _ => (huniq v hv) ▸ hall hP
          simpa [Nat.add_assoc] using this
        · cases h
      · cases h


/-! ## Short and failed writes -/

/-- The `write` to fd 2 that the instruction at `s` makes, as `(buf, count)`: `s` is running at
`svc #0` and the call is `write(2, buf, count)`. -/
def write2At (s : State) : Option (Nat × Nat) :=
  if s.status = .Running then
    match fetch s with
    | some w =>
      if udfWord w = false ∧ Arm64.decode w = some svc0 then
        match call s with
        | some (.write fd buf count) => if fd = 2 then some (buf, count) else none
        | _ => none
      else none
    | none => none
  else none

theorem write2At_some {s : State} {buf count : Nat} (h : write2At s = some (buf, count)) :
    ∃ w, s.status = .Running ∧ fetch s = some w ∧ udfWord w = false ∧
      Arm64.decode w = some svc0 ∧ call s = some (.write 2 buf count) := by
  unfold write2At at h
  split at h
  · next run =>
    split at h
    · next w hf =>
      split at h
      · next hw =>
        split at h
        · next fd b c hc =>
          split at h
          · next hfd => cases h; subst hfd; exact ⟨w, run, hf, hw.1, hw.2, hc⟩
          · cases h
        · cases h
      · cases h
    · cases h
  · cases h

/-- At a running state whose instruction is `svc #0`, `next` takes `svcNext`'s step. -/
theorem next_svc {page : Nat} {pol : WritePolicy} {s : State} {w : BitVec 32}
    (run : s.status = .Running) (hf : fetch s = some w) (hu : udfWord w = false)
    (hd : Arm64.decode w = some svc0) : next page pol s = svcNext page pol s := by
  unfold next nextWith
  simp only [run, ↓reduceIte, hf, hu, Bool.false_eq_true, hd]

/-- **A short write to fd 2 returning `k`**: `s` is running, the instruction at `s` is `svc #0`
making a `write(2, buf, count)` whose `count` bytes at `buf` are readable (the antecedents of
`StderrReady`, so the premise constrains this step), and `t` is the state after that call returned
`k`, `0 < k < count`, having delivered the first `k` bytes (`t`'s `x0` is `k`: `ShortWrite.ret`).
It describes the step's shape; the controls establish the step itself (`Step`) separately. -/
def ShortWrite (k : Nat) (s t : State) : Prop :=
  ∃ w buf count bytes, s.status = .Running ∧ fetch s = some w ∧ udfWord w = false ∧
    Arm64.decode w = some svc0 ∧
    call s = some (.write 2 buf count) ∧ (readBytes s.mem buf count).isSome = true ∧
    0 < k ∧ k < count ∧ readBytes s.mem buf k = some bytes ∧ t = afterWrite s 2 bytes (.delivered k)

/-- The return word of a short write is the count it returned. -/
theorem ShortWrite.ret {k : Nat} {s t : State} (h : ShortWrite k s t) :
    t.readReg64 x0 = BitVec.ofNat 64 k := by
  obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, _, rfl⟩ := h
  exact (write_frame s 2 _ _).2.2.2.2.1

/-- A `write` to fd 2 of more than `k` readable bytes, `0 < k` (`k ≤ MAX_RW_COUNT` is not checked):
where `next` under `.upTo k` returns a successor, it is a short write returning `k`
(`next_upTo_short`). -/
def shortAt (k : Nat) (s : State) : Bool :=
  match write2At s with
  | some (buf, count) => decide (0 < k ∧ k < count) && (readBytes s.mem buf count).isSome
  | none => false

/-- **Where `shortAt k` holds and `next` under `.upTo k` returns a successor, that step is a short
write returning `k`.** -/
theorem next_upTo_short {page k : Nat} {s t : State} (hs : shortAt k s = true)
    (hn : next page (.upTo k) s = some t) : ShortWrite k s t := by
  unfold shortAt at hs
  split at hs
  · next buf count hw =>
    obtain ⟨w, run, hf, hu, hd, hc⟩ := write2At_some hw
    simp only [Bool.and_eq_true, decide_eq_true_eq] at hs
    obtain ⟨⟨hk0, hlt⟩, hread⟩ := hs
    rw [next_svc run hf hu hd] at hn
    unfold svcNext at hn
    rw [hc] at hn
    simp only [show min (max k 1) count = k by omega] at hn
    split at hn
    · obtain ⟨bytes, hb, rfl⟩ := Option.map_eq_some_iff.mp hn
      exact ⟨w, buf, count, bytes, run, hf, hu, hd, hc, hread, hk0, hlt, hb, rfl⟩
    · cases hn
  · cases hs

/-- **A failed write to fd 2**: `s` is running, the instruction at `s` is `svc #0` making a
`write(2, buf, count)`, `errno` is in the modeled range (`Syscall.ErrnoValid`:
`1 ≤ errno ≤ MAX_ERRNO`, which contains every errno Linux's `write` returns and values it never
returns), and `t` is the state after the call returned `-errno`, delivering
nothing (`t`'s `x0` is the word `2^64 - errno`: `FailedWrite.ret`). The bound keeps `errno = 0`
out: `.failed 0` returns the word `0`, the state a successful write of no bytes leaves
(`FailedWrite.not_delivered`). -/
def FailedWrite (errno : Nat) (s t : State) : Prop :=
  ∃ w buf count, s.status = .Running ∧ fetch s = some w ∧ udfWord w = false ∧
    Arm64.decode w = some svc0 ∧ call s = some (.write 2 buf count) ∧
    Syscall.ErrnoValid errno ∧ t = afterWrite s 2 [] (.failed errno)

/-- The return word of a failed write is `-errno`. -/
theorem FailedWrite.ret {errno : Nat} {s t : State} (h : FailedWrite errno s t) :
    t.readReg64 x0 = BitVec.ofNat 64 (2 ^ 64 - errno) := by
  obtain ⟨_, _, _, _, _, _, _, _, _, rfl⟩ := h
  exact (write_frame s 2 _ _).2.2.2.2.1

/-- **A successful write of no bytes is not a failed write**: for every `errno` and states, the step
to `afterWrite s 2 [] (.delivered 0)` (return word `0`) is not `FailedWrite errno`, whose return
word `2^64 - errno` is nonzero because `1 ≤ errno ≤ MAX_ERRNO`. -/
theorem FailedWrite.not_delivered {errno : Nat} {s : State}
    (h : FailedWrite errno s (afterWrite s 2 [] (.delivered 0))) : False := by
  have hret := h.ret
  obtain ⟨_, _, _, _, _, _, _, _, ⟨h1, h2⟩, -⟩ := h
  rw [(write_frame s 2 _ _).2.2.2.2.1] at hret
  have := congrArg BitVec.toNat hret
  simp only [BitVec.toNat_ofNat, Syscall.WriteOutcome.ret, Syscall.maxErrno] at this h2
  omega

/-- **At a `write` to fd 2, a successor `next` returns under `.failed errno` is a failed write.** -/
theorem next_failed {page errno : Nat} {s t : State} (hs : (write2At s).isSome = true)
    (hn : next page (.failed errno) s = some t) : FailedWrite errno s t := by
  obtain ⟨⟨buf, count⟩, hw⟩ := Option.isSome_iff_exists.mp hs
  obtain ⟨w, run, hf, hu, hd, hc⟩ := write2At_some hw
  rw [next_svc run hf hu hd] at hn
  unfold svcNext at hn
  rw [hc] at hn
  simp only at hn
  split at hn
  · next he => cases hn; exact ⟨w, buf, count, run, hf, hu, hd, hc, he, rfl⟩
  · cases hn

end Concrete.NativeImage.Arm64Run
