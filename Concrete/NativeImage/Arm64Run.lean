import Concrete.NativeImage.Arm64Svc

/-!
# Runs of the aarch64-linux machine (R-0754, round 6)

`Steps page s s'` is the reflexive-transitive closure of the machine step `Arm64Svc.Step`: the
states a run from `s` can reach, under every choice the relation leaves to Linux.

`runToExit page fuel s` is one run, computed: at most `fuel` steps of `next`, which fetches,
decodes and executes exactly as `Step` does and, at `svc #0`, makes one of the choices `SvcStep`
allows (a `write` delivers its whole buffer, when the process can read it and the count is at most
`MAX_RW_COUNT`; any number other than `write`'s and `exit_group`'s is refused). It stops at the
first state whose next instruction is `svc #0` making `exit_group` (`atExit`), and returns it.
`runToExit_steps` proves that this state is reachable (`Steps`) and `atExit_step` that the
`exit_group` step from it is a machine step, for every state and fuel; so a kernel evaluation of
`runToExit` on a concrete image proves that the image reaches `exit_group` with the state it
computes. The evaluation is the evidence, not a trace written by hand.

What this does not prove: that a run reaches only these states. `SvcStep` also allows short and
failed writes, so other runs exist; the general theorem over every run is the next step
(`docs/project/final-image-decoder-plan.md`, round 6).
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

/-- The successor `run` takes at `svc #0`. -/
def svcNext (page : Nat) (s : State) : Option State :=
  match call s with
  | some (.write fd buf count) =>
    if count ≤ Syscall.maxRwCount page then
      (readBytes s.mem buf count).map fun bytes => afterWrite s fd bytes (.delivered count)
    else none
  | some (.exitGroup _) => some (s.setStatus (.Exited (s.readReg64 x0)))
  | none => some (noSyscalls s)

/-- The successor `run` takes: none once the process stops running, at a fetch that fails, or at a
word the vendored decoder refuses. -/
def next (page : Nat) (s : State) : Option State :=
  if s.status = .Running then
    match fetch s with
    | none => none
    | some w =>
      match Arm64.decode w with
      | none => none
      | some i => if i = svc0 then svcNext page s else some (execInstWithSvc noSyscalls i s)
  else none

/-- The code `c` when the next instruction at `s` is `svc #0` making `exit_group(c)`. -/
def atExit (s : State) : Option Nat :=
  if s.status = .Running then
    match fetch s with
    | none => none
    | some w =>
      if Arm64.decode w = some svc0 then
        match call s with
        | some (.exitGroup c) => some c
        | _ => none
      else none
  else none

/-- The first state, within `fuel` steps of `next` from `s`, whose next instruction makes
`exit_group`; `none` if the run stops before one or the fuel runs out. -/
def runToExit (page : Nat) : Nat → State → Option State
  | 0, _ => none
  | fuel + 1, s =>
    match atExit s with
    | some _ => some s
    | none =>
      match next page s with
      | some s' => runToExit page fuel s'
      | none => none

/-! ## Soundness -/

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

/-- **`svcNext` takes a `SvcStep`.** -/
theorem svcNext_step {page : Nat} {s s' : State} (h : svcNext page s = some s') : SvcStep page s s' := by
  unfold svcNext at h
  split at h
  · next fd buf count hc =>
    split at h
    · next hmax =>
      obtain ⟨bytes, hb, rfl⟩ := Option.map_eq_some_iff.mp h
      obtain ⟨hl, hlt, hi⟩ := readBytes_some hb
      have hbuf := call_write_buf hc
      refine .write hc (.delivered count) ⟨Nat.le_refl _, hmax⟩ bytes hl ⟨?_, hi⟩
      cases count with
      | zero => simp [hl]; omega
      | succ n => rw [hl]; exact hlt (Nat.succ_pos n)
    · cases h
  · next code hc => cases h; exact .exitGroup hc
  · next hc => cases h; exact .refuse hc

/-- **`next` takes a machine step.** -/
theorem next_step {page : Nat} {s s' : State} (h : next page s = some s') : Step page s s' := by
  unfold next at h
  split at h
  · next run =>
    split at h
    · cases h
    · next w hf =>
      split at h
      · cases h
      · next i hd =>
        split at h
        · next hi => subst hi; exact .svc run hf hd (svcNext_step h)
        · next hi => cases h; exact .inst run hf hd hi
  · cases h

/-- **The state `runToExit` returns is reachable**, for every page size, fuel and start state. -/
theorem runToExit_steps {page : Nat} : ∀ {fuel : Nat} {s t : State}, runToExit page fuel s = some t →
    Steps page s t
  | 0, _, _, h => by cases h
  | fuel + 1, s, t, h => by
    unfold runToExit at h
    split at h
    · cases h; exact .refl s
    · split at h
      · next s' hs => exact (Steps.tail (.refl s) (next_step hs)).trans (runToExit_steps h)
      · cases h

/-- **At a state `atExit` accepts, the machine makes `exit_group(c)`**: the call in the registers
is `exit_group(c)`, `c` is `x0`, and the step that sets the exit status is a machine step. -/
theorem atExit_step {page : Nat} {s : State} {c : Nat} (h : atExit s = some c) :
    call s = some (.exitGroup c) ∧ c = (s.readReg64 x0).toNat ∧
      Step page s (s.setStatus (.Exited (s.readReg64 x0))) := by
  unfold atExit at h
  split at h
  · next run =>
    split at h
    · cases h
    · next w hf =>
      split at h
      · next hd =>
        split at h
        · next c' hc =>
          cases h
          have hs : SvcStep page s (s.setStatus (.Exited (s.readReg64 x0))) := .exitGroup hc
          exact ⟨hc, (exit_step hs hc).2.1, .svc run hf hd hs⟩
        · cases h
      · cases h
  · cases h

end Concrete.NativeImage.Arm64Run
