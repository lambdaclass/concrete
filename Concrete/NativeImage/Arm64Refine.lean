import Concrete.NativeImage.Arm64Run

/-!
# What an accepted image's runs must satisfy (R-0754, milestone 2)

`RunsRefine page bound s₀ o` is the claim the final-image checker makes about the vendored
machine state `s₀` at an image's entry, for an expected observation `o` (`Expected`: the exit status
a parent observes and the exact stderr bytes; stdout is always empty in slice 0). It has the clauses
of `docs/proposals/final-image-decoder-plan.md`, "The general theorem":

- over **every** `Arm64Svc.Step` execution from `s₀` (`Arm64Run.Steps`, with no launch premise):
  progress at every running state reached; no state reached with the refused call's status
  (`.Exception "unmodeled syscall (svc)"`) nor any other `.Exception _` status; no running state
  reached whose fetched word is a UDF word; stdout empty and stderr a prefix of `o.stderr` at every
  state reached; every stopped state reached exited with `exitStatus c = o.status` or was killed by
  `SIGPIPE`;
- over every execution under the launch premise (`Arm64Run.ReadyRun`): at most `bound` steps, a
  running state reached has a step satisfying the premise, and every stopped state reached exited
  with `o.status` having written exactly `o.stderr`.

The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.

The every-execution clauses are proved through `AllSafe page G s` (every state every execution from
`s` reaches satisfies `G`), whose rules follow the machine one step at a time like
`Arm64Run.AllReady`'s: `AllSafe.inst` (an instruction of the domain, whose step is unique),
`AllSafe.exit`, `AllSafe.undefined`, `AllSafe.det` (a step `Arm64Run.det_step` shows unique) and
`AllSafe.write` (a `write`, one branch for each of its outcomes: every delivered count, every
`errno`, and `SIGPIPE` after every readable prefix). `Good o` is the state predicate the
every-execution clauses need; `runsRefine_of` assembles `RunsRefine` from `AllSafe page (Good o)`
and `Arm64Run.AllReady` with the readiness claim `ReadyEnd o`.
-/

namespace Concrete.NativeImage.Arm64Refine

open Arm64
open Arm64.Reg (x0)
open Concrete.NativeImage.Syscall (WriteOutcome Delivers)
open Concrete.NativeImage.Arm64Svc Concrete.NativeImage.Arm64Run

/-- The observation a run is expected to have: the exit status a parent observes (`exitStatus` of
the exit code) and the exact bytes written to stderr. Stdout is expected empty. -/
structure Expected where
  status : Nat
  stderr : List UInt8
  deriving DecidableEq, Repr

/-- The bytes of `o.stderr` as the vendored trace records them. -/
def Expected.stderrBits (o : Expected) : List (BitVec 8) := o.stderr.map (·.toBitVec)

/-- **A state an execution may reach**, for the every-execution clauses: running with a step and a
fetched word that is not a UDF word; no exception status; stdout empty; stderr a prefix of
`o.stderr`; stopped only as an exit with status `o.status` or as death by `SIGPIPE`. -/
structure Good (page : Nat) (o : Expected) (u : State) : Prop where
  progress : u.status = .Running → ∃ v, Step page u v
  noUdf : u.status = .Running → ∀ w, fetch u = some w → udfWord w = false
  noException : ∀ msg, u.status ≠ .Exception msg
  stdout : u.stdoutBytes = []
  stderr : u.stderrBytes <+: o.stderrBits
  ends : u.status ≠ .Running →
    (∃ c, u.status = .Exited c ∧ Syscall.exitStatus c.toNat = o.status) ∨ u.status = sigpipeStatus

/-- **A stopped state under the launch premise**: exited with status `o.status`, having written
exactly `o.stderr` to stderr and nothing to stdout. -/
def ReadyEnd (o : Expected) (u : State) : Prop :=
  ∃ c, u.status = .Exited c ∧ Syscall.exitStatus c.toNat = o.status ∧ u.stdoutBytes = [] ∧
    u.stderrBytes = o.stderrBits

/-- **The checker's claim about the runs from `s₀`** (the plan's `RunsRefine`). -/
structure RunsRefine (page bound : Nat) (s₀ : State) (o : Expected) : Prop where
  /-- (i) Every running state an execution reaches has a step. -/
  progress : ∀ u, Steps page s₀ u → u.status = .Running → ∃ v, Step page u v
  /-- (ii) No execution reaches the refused call's status. -/
  noRefused : ∀ u, Steps page s₀ u → u.status ≠ .Exception "unmodeled syscall (svc)"
  /-- (iii) No execution reaches any other exception status (a vendored fault). -/
  noFault : ∀ u, Steps page s₀ u → ∀ msg, msg ≠ "unmodeled syscall (svc)" → u.status ≠ .Exception msg
  /-- (iv) No execution reaches a running state whose fetched word is a UDF word. -/
  noUdf : ∀ u, Steps page s₀ u → u.status = .Running → ∀ w, fetch u = some w → udfWord w = false
  /-- Effects: stdout stays empty. -/
  stdout : ∀ u, Steps page s₀ u → u.stdoutBytes = []
  /-- Effects: stderr is always a prefix of the expected stderr. -/
  stderr : ∀ u, Steps page s₀ u → u.stderrBytes <+: o.stderrBits
  /-- Ends: a stopped state exited with the expected status, or was killed by `SIGPIPE`. -/
  ends : ∀ u, Steps page s₀ u → u.status ≠ .Running →
    (∃ c, u.status = .Exited c ∧ Syscall.exitStatus c.toNat = o.status) ∨ u.status = sigpipeStatus
  /-- Ends under the launch premise: exactly the expected status and stderr. -/
  readyEnds : ∀ n u, ReadyRun page n s₀ u → u.status ≠ .Running → ReadyEnd o u
  /-- Terminates: an execution under the launch premise has at most `bound` steps. -/
  bounded : ∀ n u, ReadyRun page n s₀ u → n ≤ bound
  /-- Terminates: a running state an execution under the premise reaches has a step under it, so a
  maximal such execution stops. -/
  readyProgress : ∀ n u, ReadyRun page n s₀ u → u.status = .Running →
    ∃ v, Step page u v ∧ StderrReady page u v

/-! ## Every execution -/

/-- A run of steps from `s` begins with a step from `s`, unless it is empty. -/
theorem Steps.head {page : Nat} {s t u : State} (h : Step page s t) (hr : Steps page t u) :
    Steps page s u :=
  (Steps.tail (.refl s) h).trans hr

theorem Steps.cases_head {page : Nat} {s u : State} (h : Steps page s u) :
    u = s ∨ ∃ t, Step page s t ∧ Steps page t u := by
  induction h with
  | refl => exact .inl rfl
  | tail _ hs ih =>
    rcases ih with rfl | ⟨t, ht, hr⟩
    · exact .inr ⟨_, hs, .refl _⟩
    · exact .inr ⟨t, ht, .tail hr hs⟩

/-- **Every state every execution from `s` reaches satisfies `G`.** -/
def AllSafe (page : Nat) (G : State → Prop) (s : State) : Prop := ∀ u, Steps page s u → G u

namespace AllSafe

variable {page : Nat} {G : State → Prop} {s : State}

theorem here (h : AllSafe page G s) : G s := h s (.refl s)

theorem after (h : AllSafe page G s) {t : State} (hs : Step page s t) : AllSafe page G t :=
  fun u hu => h u (Steps.head hs hu)

/-- **One step, every successor.** -/
theorem step (hg : G s) (hall : ∀ v, Step page s v → AllSafe page G v) : AllSafe page G s := by
  intro u hu
  rcases Steps.cases_head hu with rfl | ⟨t, ht, hr⟩
  · exact hg
  · exact hall t ht u hr

/-- A stopped state has no successor. -/
theorem stop (hs : s.status ≠ .Running) (hg : G s) : AllSafe page G s :=
  step hg fun _ hv => absurd hv (not_step_of_stopped hs)

theorem mono {G' : State → Prop} (hg : ∀ u, G u → G' u) (h : AllSafe page G s) : AllSafe page G' s :=
  fun u hu => hg u (h u hu)

/-- **A determined step**: where `detAt` holds and `next page .full` returns `t`, `t` is the only
successor (`Arm64Run.det_step`). -/
theorem det {t : State} (hr : detAt s = true) (hn : next page .full s = some t) (hg : G s)
    (h : AllSafe page G t) : AllSafe page G s :=
  step hg fun v hv => by rw [(det_step hr hn).2.2 v hv]; exact h

/-- **An instruction in the domain**: its step is the vendored evaluator's, and it is the only one. -/
theorem inst {w : BitVec 32} {i : Instr} (hf : fetch s = some w) (hu : udfWord w = false)
    (hd : Arm64.decode w = some i) (hdom : inDomain i = true) (hg : G s)
    (h : AllSafe page G (execInstWithSvc noSyscalls i s)) : AllSafe page G s := by
  have hi := ne_svc0_of_inDomain hdom
  refine step hg fun v hv => ?_
  cases hv with
  | svc _ hf' _ hd' => rw [hf] at hf'; cases hf'; rw [hd] at hd'; cases hd'; exact absurd rfl hi
  | inst _ hf' _ hd' => rw [hf] at hf'; cases hf'; rw [hd] at hd'; cases hd'; exact h
  | undefined _ hf' hu' => rw [hf] at hf'; cases hf'; rw [hu] at hu'; cases hu'

/-- **`exit_group`**: the only step sets the status to `.Exited x0`. -/
theorem exit {w : BitVec 32} {code : Nat} (hf : fetch s = some w) (hu : udfWord w = false)
    (hd : Arm64.decode w = some svc0) (hc : call s = some (.exitGroup code)) (hg : G s)
    (hp : G (s.setStatus (.Exited (s.readReg64 x0)))) : AllSafe page G s := by
  refine step hg fun v hv => ?_
  have h := (step_svc_iff hf hu hd).mp hv
  rw [(exit_step h.2 hc).1]
  exact stop (by nofun) hp

/-- **A `write`, every outcome**: from a continuation at the state after every allowed return
(every delivered count up to `count` and `MAX_RW_COUNT`, and every valid `errno`), delivering the
first bytes of the buffer, and the state's claim at every death by `SIGPIPE` after a readable
prefix. -/
theorem write {w : BitVec 32} {fd buf count : Nat} (hf : fetch s = some w) (hu : udfWord w = false)
    (hd : Arm64.decode w = some svc0) (hc : call s = some (.write fd buf count)) (hg : G s)
    (hret : ∀ (o : WriteOutcome) (bytes : List UInt8), o.Allowed page count → bytes.length = o.count →
      Delivers (readable s.mem) buf bytes → AllSafe page G (afterWrite s fd bytes o))
    (hpipe : ∀ bytes : List UInt8, bytes.length ≤ count → bytes.length ≤ Syscall.maxRwCount page →
      Delivers (readable s.mem) buf bytes → G (killedAfter s fd bytes)) : AllSafe page G s := by
  refine step hg fun v hv => ?_
  have h := (step_svc_iff hf hu hd).mp hv
  rcases write_step h.2 hc with ⟨o, bytes, ho, hn, -, hdl, rfl, -⟩ | ⟨bytes, hn, hmax, hdl, rfl, -, hst⟩
  · exact hret o bytes ho hn hdl
  · exact stop (by rw [hst]; nofun) (hpipe bytes hn hmax hdl)

/-- **A UDF word**: the only step kills the process with `SIGILL`. -/
theorem undefined {w : BitVec 32} (hf : fetch s = some w) (hu : udfWord w = true) (hg : G s)
    (hp : G (s.setStatus sigillStatus)) : AllSafe page G s := by
  refine step hg fun v hv => ?_
  cases hv with
  | svc _ hf' hu' => rw [hf] at hf'; cases hf'; rw [hu] at hu'; cases hu'
  | inst _ hf' hu' => rw [hf] at hf'; cases hf'; rw [hu] at hu'; cases hu'
  | undefined => exact stop (by nofun) hp

end AllSafe

/-! ## Assembling the claim -/

/-- **`RunsRefine` from its two halves**: `Good o` at every state every execution reaches, and
`AllReady` with `ReadyEnd o` at the entry. -/
theorem runsRefine_of {page bound : Nat} {s₀ : State} {o : Expected} (hs : AllSafe page (Good page o) s₀)
    (hr : AllReady page bound (ReadyEnd o) s₀) : RunsRefine page bound s₀ o where
  progress u hu := (hs u hu).progress
  noRefused u hu := (hs u hu).noException _
  noFault u hu msg _ := (hs u hu).noException msg
  noUdf u hu := (hs u hu).noUdf
  stdout u hu := (hs u hu).stdout
  stderr u hu := (hs u hu).stderr
  ends u hu := (hs u hu).ends
  readyEnds n u hu := (hr n u hu).2.2
  bounded n u hu := (hr n u hu).1
  readyProgress n u hu := (hr n u hu).2.1

/-- **Some execution under the launch premise stops**, from the readiness half of the claim. -/
theorem RunsRefine.stops {page bound : Nat} {s₀ : State} {o : Expected}
    (h : RunsRefine page bound s₀ o) : ∃ n u, ReadyRun page n s₀ u ∧ u.status ≠ .Running :=
  AllReady.stops (P := ReadyEnd o) (b := bound) fun n u hu =>
    ⟨h.bounded n u hu, h.readyProgress n u hu, h.readyEnds n u hu⟩

/-! ## `Good` from a state's status and trace -/

/-- `Good` at a stopped state reads only its status and trace. -/
theorem good_stopped {page : Nat} {o : Expected} {u : State} (hs : u.status ≠ .Running)
    (hexc : ∀ msg, u.status ≠ .Exception msg) (hout : u.stdoutBytes = [])
    (herr : u.stderrBytes <+: o.stderrBits)
    (hend : (∃ c, u.status = .Exited c ∧ Syscall.exitStatus c.toNat = o.status) ∨
      u.status = sigpipeStatus) : Good page o u :=
  ⟨fun e => absurd e hs, fun e => absurd e hs, hexc, hout, herr, fun _ => hend⟩

/-- `Good` at a running state with a step and a fetched word that is not a UDF word. -/
theorem good_running {page : Nat} {o : Expected} {u : State} (run : u.status = .Running)
    (hstep : ∃ v, Step page u v) (hudf : ∀ w, fetch u = some w → udfWord w = false)
    (hout : u.stdoutBytes = []) (herr : u.stderrBytes <+: o.stderrBits) : Good page o u where
  progress _ := hstep
  noUdf _ := hudf
  noException msg e := by rw [run] at e; cases e
  stdout := hout
  stderr := herr
  ends e := absurd run e

end Concrete.NativeImage.Arm64Refine
