import Concrete.NativeImage.Arm64Svc

/-!
# Runs of the aarch64-linux machine (R-0754)

`Steps page s s'` is the reflexive-transitive closure of the machine step `Arm64Svc.Step`: the
states a run from `s` can reach, under every choice the relation leaves to Linux.

**Computed runs.** `run page pol fuel s` is one run, computed: at most `fuel` steps of
`next page pol`, which fetches, decodes and executes exactly as `Step` does and, at a `write`, takes
the outcome the policy `pol` names (`WritePolicy`: deliver the whole buffer, fail with an `errno`,
or be killed by `SIGPIPE`). It returns the first state that is no longer running. `run_steps`
proves that state reachable (`Steps`), for every policy, fuel and start state, so a kernel
evaluation of `run` on a concrete image proves that the image can stop in the state it computes.

**The launch premise `StderrReady`.** Whether a `write` returns, and how much it delivers, is the
environment's: `SvcStep` admits a short write, a failure (`EPIPE`, `EINTR`, …) and death by
`SIGPIPE`, and a blocking write may never return, which a relation of steps represents as a run
that never ends. `StderrReady page s s'` is the premise that excludes all of them for the trap
line: fd 2 is open and writable and every write to it completes without blocking, `SIGPIPE` has its
default disposition, and no signal is delivered. In the relation it says: a step from `s` at
`svc #0` making `write(2, buf, count)`, with `count ≤ MAX_RW_COUNT` and the whole buffer readable,
delivers the whole buffer and returns `count`. It constrains nothing else, and nothing in the
relation besides it excludes the other outcomes (`ConcreteChecks.NativeImage.RunControls` runs
them). It is catalogued as `Concrete.PremiseCatalog.stderrReady`. The "no signal is delivered"
part has no counterpart in the relation, which models no signal sent from outside the process:
that part is what makes the relation's omission of them faithful.

**Every run under the premise.** `ReadyRun page n s u` is an execution of `n` steps from `s` to
`u`, each a machine step satisfying `StderrReady`. `allRuns page goal fuel s` is a kernel-evaluable
check that holds only when, from `s`, every such execution is determined: each running state's
next instruction is in the domain, a `write` it makes is to fd 2 with at most `MAX_RW_COUNT` bytes,
and the full-delivery step exists. `allRuns_sound` turns it into a statement about every execution
satisfying the premise: each takes at most `fuel` steps, never reaches a running state without a
successor, and every state it stops in satisfies `goal`; and one execution does stop.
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

/-- The outcome a computed run gives every `write`. -/
inductive WritePolicy where
  /-- Deliver the whole buffer and return its length. -/
  | full
  /-- Fail with this `errno`, delivering nothing. -/
  | failed (errno : Nat)
  /-- Do not return: `SIGPIPE` kills the process. -/
  | sigpipe
  deriving DecidableEq, Repr

/-- The successor `run` takes at `svc #0` under policy `pol`. -/
def svcNext (page : Nat) (pol : WritePolicy) (s : State) : Option State :=
  match call s with
  | some (.write fd buf count) =>
    match pol with
    | .full =>
      if count ≤ Syscall.maxRwCount page then
        (readBytes s.mem buf count).map fun bytes => afterWrite s fd bytes (.delivered count)
      else none
    | .failed errno =>
      if 1 ≤ errno ∧ errno ≤ Syscall.maxErrno then some (afterWrite s fd [] (.failed errno)) else none
    | .sigpipe => some (s.setStatus (.Signaled (BitVec.ofNat 7 Syscall.sigpipe)))
  | some (.exitGroup _) => some (s.setStatus (.Exited (s.readReg64 x0)))
  | none => some (noSyscalls s)

/-- The successor `run` takes: none once the process stops running, at a fetch that fails, at a
word the vendored decoder refuses, or at an instruction outside the domain. -/
def next (page : Nat) (pol : WritePolicy) (s : State) : Option State :=
  if s.status = .Running then
    match fetch s with
    | none => none
    | some w =>
      if udfWord w then some (s.setStatus sigillStatus)
      else
        match Arm64.decode w with
        | none => none
        | some i =>
          if i = svc0 then svcNext page pol s
          else if inDomain i then some (execInstWithSvc noSyscalls i s)
          else none
  else none

/-- The first state, within `fuel` steps of `next page pol` from `s`, that is not running; `none`
if the run is stuck first or the fuel runs out. -/
def run (page : Nat) (pol : WritePolicy) : Nat → State → Option State
  | 0, s => if s.status = .Running then none else some s
  | fuel + 1, s =>
    if s.status = .Running then
      match next page pol s with
      | some t => run page pol fuel t
      | none => none
    else some s

/-! ## Soundness of computed runs -/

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

/-- The buffer argument of a `write` is a 64-bit register value. -/
theorem call_write_buf {s : State} {fd buf count : Nat} (hc : call s = some (.write fd buf count)) :
    buf < 2 ^ 64 := by
  obtain (⟨-, e⟩ | ⟨-, e⟩) := Syscall.decode_some_iff.mp hc
  · cases e; exact (s.readReg64 x1).isLt
  · cases e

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
        obtain ⟨hl, hlt, hi⟩ := readBytes_some hb
        refine .write hc (.delivered count) ⟨Nat.le_refl _, hmax⟩ bytes hl ⟨?_, hi⟩
        cases count with
        | zero => simp [hl]; omega
        | succ n => rw [hl]; exact hlt (Nat.succ_pos n)
      · cases h
    · split at h
      · next errno he =>
        cases h
        exact .write hc (.failed errno) he [] rfl (Syscall.delivers_nil _ (Nat.le_of_lt hbuf))
      · cases h
    · cases h; exact .sigpipe hc
  · next code hc => cases h; exact .exitGroup hc
  · next hc => cases h; exact .refuse hc

/-- **`next` takes a machine step**, under every policy. -/
theorem next_step {page : Nat} {pol : WritePolicy} {s s' : State} (h : next page pol s = some s') :
    Step page s s' := by
  unfold next at h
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
          · next hi =>
            split at h
            · next hdom => cases h; exact .inst run hf hu hd hdom
            · cases h
  · cases h

/-- **The state `run` returns is reachable and stopped**, for every page size, policy, fuel and start
state. -/
theorem run_steps {page : Nat} {pol : WritePolicy} : ∀ {fuel : Nat} {s t : State},
    run page pol fuel s = some t → Steps page s t ∧ t.status ≠ .Running
  | 0, s, t, h => by
    unfold run at h
    split at h
    · cases h
    · next hs => cases h; exact ⟨.refl s, hs⟩
  | fuel + 1, s, t, h => by
    unfold run at h
    split at h
    · split at h
      · next s' hs =>
        obtain ⟨ht, hstop⟩ := run_steps h
        exact ⟨(Steps.tail (.refl s) (next_step hs)).trans ht, hstop⟩
      · cases h
    · next hs => cases h; exact ⟨.refl s, hs⟩

/-! ## The launch premise and every run under it -/

/-- **Launch premise `StderrReady`** (catalogued as `Concrete.PremiseCatalog.stderrReady`): fd 2 is
open and writable and every write to it completes without blocking, `SIGPIPE` has its default
disposition, and no signal is delivered. For a step from `s` to `s'`: if the instruction at `s` is
`svc #0` making `write(2, buf, count)` with `count ≤ MAX_RW_COUNT` and the `count` bytes at `buf`
readable, then `s'` is the state after delivering all of them. -/
def StderrReady (page : Nat) (s s' : State) : Prop :=
  ∀ w buf count bytes, fetch s = some w → udfWord w = false → Arm64.decode w = some svc0 →
    call s = some (.write 2 buf count) → count ≤ Syscall.maxRwCount page →
    readBytes s.mem buf count = some bytes → s' = afterWrite s 2 bytes (.delivered count)

/-- **An execution of `n` steps under the premise**: each a machine step satisfying `StderrReady`. -/
inductive ReadyRun (page : Nat) : Nat → State → State → Prop where
  | refl (s : State) : ReadyRun page 0 s s
  | head {n : Nat} {s t u : State} (h : Step page s t) (hr : StderrReady page s t)
      (rest : ReadyRun page n t u) : ReadyRun page (n + 1) s u

/-- Where the premise leaves no choice at `s`: if the instruction is `svc #0` making a `write`, the
write is to fd 2 of at most `MAX_RW_COUNT` bytes. -/
def readyAt (page : Nat) (s : State) : Bool :=
  match fetch s with
  | none => true
  | some w =>
    if udfWord w = false ∧ Arm64.decode w = some svc0 then
      match call s with
      | some (.write fd _ count) => fd = 2 ∧ count ≤ Syscall.maxRwCount page
      | _ => true
    else true

/-- The full-delivery step satisfies the premise. -/
theorem next_ready {page : Nat} {s t : State} (h : next page .full s = some t) : StderrReady page s t := by
  intro w buf count bytes hf hu hd hc hmax hb
  unfold next at h
  split at h
  · rw [hf] at h
    simp only [hu, Bool.false_eq_true, ↓reduceIte, hd] at h
    unfold svcNext at h
    rw [hc] at h
    simp only [hmax, ↓reduceIte, hb, Option.map_some, Option.some.injEq] at h
    exact h.symm
  · cases h

/-- **Under the premise, the step where `readyAt` holds is the full-delivery step.** -/
theorem ready_step_eq {page : Nat} {s t u : State} (hr : readyAt page s = true)
    (hn : next page .full s = some t) (hs : Step page s u) (hp : StderrReady page s u) : u = t := by
  cases hs with
  | svc run hf hu hd hsvc =>
    unfold next at hn
    rw [ite_eq_left_of_eq_true _ _ (eq_true run), hf] at hn
    simp only [hu, Bool.false_eq_true, ↓reduceIte, hd] at hn
    unfold readyAt at hr
    rw [hf] at hr
    simp only [hu, hd, and_self, ↓reduceIte] at hr
    cases hsvc with
    | write hc =>
      rw [hc] at hr
      simp only [decide_eq_true_eq] at hr
      obtain ⟨rfl, hmax⟩ := hr
      unfold svcNext at hn
      rw [hc] at hn
      simp only [hmax, ↓reduceIte] at hn
      obtain ⟨bytes, hb, rfl⟩ := Option.map_eq_some_iff.mp hn
      exact hp _ _ _ _ hf hu hd hc hmax hb
    | sigpipe hc =>
      rw [hc] at hr
      simp only [decide_eq_true_eq] at hr
      obtain ⟨rfl, hmax⟩ := hr
      unfold svcNext at hn
      rw [hc] at hn
      simp only [hmax, ↓reduceIte] at hn
      obtain ⟨bytes, hb, rfl⟩ := Option.map_eq_some_iff.mp hn
      exact hp _ _ _ _ hf hu hd hc hmax hb
    | exitGroup hc =>
      unfold svcNext at hn; rw [hc] at hn; cases hn; rfl
    | refuse hc =>
      unfold svcNext at hn; rw [hc] at hn; cases hn; rfl
  | inst run hf hu hd hdom =>
    unfold next at hn
    rw [ite_eq_left_of_eq_true _ _ (eq_true run), hf] at hn
    simp only [hu, Bool.false_eq_true, ↓reduceIte, hd, hdom] at hn
    split at hn
    · next e => subst e; cases hdom
    · cases hn; rfl
  | undefined run hf hu =>
    unfold next at hn
    rw [ite_eq_left_of_eq_true _ _ (eq_true run), hf] at hn
    simp only [hu, ↓reduceIte] at hn
    cases hn; rfl

/-- The check that every execution from `s` under the premise is determined, takes at most `fuel`
steps, and stops only in states satisfying `goal`. -/
def allRuns (page : Nat) (goal : State → Bool) : Nat → State → Bool
  | 0, s => if s.status = .Running then false else goal s
  | fuel + 1, s =>
    if s.status = .Running then
      readyAt page s &&
        match next page .full s with
        | some t => allRuns page goal fuel t
        | none => false
    else goal s

/-- A stopped state has no step. -/
theorem not_step_of_stopped {page : Nat} {s t : State} (hs : s.status ≠ .Running) : ¬ Step page s t := by
  intro h
  cases h with
  | svc run => exact hs run
  | inst run => exact hs run
  | undefined run => exact hs run

/-- **What `allRuns` establishes, for every execution under the premise**: each takes at most
`fuel` steps; a running state it reaches has a step satisfying the premise (it is never stuck);
a state it reaches that is not running satisfies `goal`; and some execution stops. -/
theorem allRuns_sound {page : Nat} {goal : State → Bool} : ∀ {fuel : Nat} {s : State},
    allRuns page goal fuel s = true →
      (∀ n u, ReadyRun page n s u → n ≤ fuel ∧
        (u.status = .Running → ∃ v, Step page u v ∧ StderrReady page u v) ∧
        (u.status ≠ .Running → goal u = true)) ∧
      ∃ n u, ReadyRun page n s u ∧ u.status ≠ .Running
  | 0, s, h => by
    unfold allRuns at h
    split at h
    · cases h
    · next hs =>
      refine ⟨fun n u hu => ?_, ⟨0, s, .refl s, hs⟩⟩
      cases hu with
      | refl => exact ⟨Nat.le_refl _, fun e => absurd e hs, fun _ => h⟩
      | head hstep => exact absurd hstep (not_step_of_stopped hs)
  | fuel + 1, s, h => by
    unfold allRuns at h
    split at h
    · next hs =>
      rw [Bool.and_eq_true] at h
      obtain ⟨hr, h⟩ := h
      split at h
      · next t hn =>
        obtain ⟨hall, n', u', hu', hstop⟩ := allRuns_sound h
        refine ⟨fun n u hu => ?_, ⟨n' + 1, u', .head (next_step hn) (next_ready hn) hu', hstop⟩⟩
        cases hu with
        | refl =>
          exact ⟨Nat.zero_le _, fun _ => ⟨t, next_step hn, next_ready hn⟩, fun e => absurd hs e⟩
        | head hstep hp rest =>
          have := ready_step_eq hr hn hstep hp
          subst this
          obtain ⟨hle, hrun, hgoal⟩ := hall _ _ rest
          exact ⟨Nat.succ_le_succ hle, hrun, hgoal⟩
      · cases h
    · next hs =>
      refine ⟨fun n u hu => ?_, ⟨0, s, .refl s, hs⟩⟩
      cases hu with
      | refl => exact ⟨Nat.zero_le _, fun e => absurd e hs, fun _ => h⟩
      | head hstep => exact absurd hstep (not_step_of_stopped hs)

end Concrete.NativeImage.Arm64Run
