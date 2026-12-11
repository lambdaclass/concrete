import Concrete.Certificate
import Concrete.NativeImage.Arm64Check
import Concrete.NativeImage.Reference

/-!
# The image claim of a checked aarch64-linux image (R-0754, milestone 2, step 5)

`imageCorrect`: if the final-image checker accepts an image (`Arm64Check.check`) with a certificate
whose expected observation the registered source evaluator (`ImageTheorem.admittedCoreSemantics`)
observes, then the image is correct (`ImageTheorem.ImageCorrect`) against that evaluator, for the
registered aarch64-linux process (`ImageTheorem.aarch64LinuxReference`) under the aarch64-linux
policy (`ImageTheorem.aarch64LinuxPolicy`), with any intermediate views, on every profile whose
image stack bound covers the certificate's window:

- every finite execution of every admitted launch with that much provisioned stack is safe (no
  fault, no `SIGILL`, empty stdout), and its stderr is a prefix of the source's;
- every maximal execution of a launch that is also ready (stderr accepts writes) ends in the
  source's observation, with the source's trace; none diverges and none is stuck;
- every ready launch observes something.

The process executions are the checker's (`Arm64ProcessLink.covered`), and the checker's soundness
(`Arm64Check.check_sound`) gives each of these for its entry states. `imageClaim` adds the decoding
and a ready launch, giving `ImageClaim.conditionalStack.proposition`. The proved-stack claim is not
available: the stack's provisioning is the residual premise `P_stack_provision`, and an admitted
launch may provision less than the bound (`ConcreteChecks.NativeImage.ImageClaims`).
-/

namespace Concrete.NativeImage.Arm64Claim

open Arm64
open ConcreteSpec.Transition
open Concrete.Contracts
open Concrete.ImageTheorem
open Concrete.Certificate (ImageClaim)
open Concrete.NativeImage.Elf64 (LEBytes parseWith readLE readLEFrom Headers)
open Concrete.NativeImage.LinuxEntry (Admissible StackProvision entryState)
open Concrete.NativeImage.Arm64Svc (Step ofEntry sigillStatus sigpipeStatus)
open Concrete.NativeImage.Arm64Run (StderrReady ReadyRun)
open Concrete.NativeImage.Arm64Refine (Expected RunsRefine ReadyEnd)
open Concrete.NativeImage.Arm64Check (check check_sound)
open Concrete.NativeImage.Arm64Process
open Concrete.NativeImage.Arm64ProcessLink (profiles)

/-- The aarch64-linux models on a profile, with the intermediate views of `views`. -/
abbrev Models (profile : Profile) :=
  NativeModels Env profile (aarch64LinuxReference profile.target)

/-! ## Executions of the process and of the machine -/

theorem steps_machine {env : Env} {a b : State} (h : Steps (step env) a b) :
    Arm64Run.Steps env.profile.pageSize a b := by
  induction h with
  | nil => exact .refl _
  | cons hs _ ih => exact Arm64Refine.Steps.head hs.1 ih

theorem steps_ready {env : Env} (ready : env.stderrReady = true) {a b : State}
    (h : Steps (step env) a b) : ∃ n, ReadyRun env.profile.pageSize n a b := by
  induction h with
  | nil => exact ⟨0, .refl _⟩
  | cons hs _ ih =>
    obtain ⟨n, hn⟩ := ih
    exact ⟨n + 1, .head hs.1 (hs.2 ready) hn⟩

theorem ready_steps {env : Env} {n : Nat} {a b : State} (h : ReadyRun env.profile.pageSize n a b) :
    Steps (step env) a b := by
  induction h with
  | refl => exact .nil _
  | head hs hr _ ih => exact .cons ⟨hs, fun _ => hr⟩ ih

theorem map_ofNat_toBitVec (l : List UInt8) : l.map (fun b => UInt8.ofNat b.toBitVec.toNat) = l := by
  simp only [UInt8.toNat_toBitVec, UInt8.ofNat_toNat, List.map_id']

/-- The stderr bytes are a prefix of the expected ones. -/
theorem stderr_prefix {s : State} {o : Expected} (h : s.stderrBytes <+: o.stderrBits) :
    ∃ more, stderr s ++ more = o.stderr := by
  obtain ⟨more, hm⟩ := h
  refine ⟨more.map fun b => UInt8.ofNat b.toNat, ?_⟩
  have := congrArg (List.map fun b : BitVec 8 => UInt8.ofNat b.toNat) hm
  simp only [List.map_append, Expected.stderrBits, List.map_map] at this
  rw [stderr, this]
  exact map_ofNat_toBitVec _

theorem stderr_exact {s : State} {o : Expected} (h : s.stderrBytes = o.stderrBits) :
    stderr s = o.stderr := by
  rw [stderr, h, Expected.stderrBits, List.map_map]
  exact map_ofNat_toBitVec _

theorem reads_stderr {status : Nat} {bytes : List UInt8} {o : Observation} (h : Reads status bytes o) :
    o.stderr.data.toList = bytes := by
  cases o with
  | returned st e => obtain ⟨-, hb, he⟩ := h; rw [he, hb]; rfl
  | trapped st kind site e => exact h.2.2.1
  | startupRefused => exact h.elim
  | resourceExhausted => exact h.elim

/-! ## The checker's runs are the process's -/

section Runs

variable {bytes : LEBytes} {cert : Arm64Check.Certificate} {file : ByteArray}

theorem readLE_agree (agree : ∀ i, file.data[i]? = bytes.get i) : readLE file = readLEFrom bytes.get := by
  show readLEFrom (fun i => file.data[i]?) = _
  rw [funext agree]

theorem decode_of_check (ok : check bytes cert = true) (agree : ∀ i, file.data[i]? = bytes.get i) :
    Arm64ProcessLink.decode file = some file := by
  have hall : profiles.all (fun p => (parseWith p file.size (readLE file)).isOk) = true := by
    refine List.all_eq_true.mpr fun p hp => ?_
    obtain ⟨h, hparse, -⟩ := check_sound bytes cert ok p hp
    rw [Elf64.LEBytes.size_of_agree agree, readLE_agree agree, hparse]
    rfl
  simp only [Arm64ProcessLink.decode, hall, ite_true]

/-- **Every launch the policy admits with the certificate's window provisioned runs as the
certificate claims**, from the process's initial state. -/
theorem runs (ok : check bytes cert = true) (agree : ∀ i, file.data[i]? = bytes.get i) {env : Env}
    (hp : env.profile ∈ profiles)
    (adm : Admissible .aarch64 env.profile (launchHeaders file) env.launch)
    (prov : StackProvision .aarch64 env.profile (launchHeaders file) env.launch cert.window) :
    RunsRefine env.profile.pageSize cert.bound (initialState file env) cert.observation := by
  obtain ⟨h, hparse, hall⟩ := check_sound bytes cert ok env.profile hp
  have hfile : parseWith env.profile file.size (readLE file) = .ok h := by
    rw [Elf64.LEBytes.size_of_agree agree, readLE_agree agree, hparse]
  have hH := Arm64ProcessLink.launchHeaders_eq hfile
  rw [Arm64ProcessLink.initial_eq hfile, funext agree]
  rw [hH] at adm prov
  exact hall env.launch env.vdso (Arm64ProcessLink.admissible_iff.mp adm) prov

/-- The launch judgments of the policy, on the checker's parsed headers. -/
theorem policy_parsed (agree : ∀ i, file.data[i]? = bytes.get i) {env : Env} {h : Headers}
    (hparse : parseWith env.profile bytes.length (readLEFrom bytes.get) = .ok h) {profile : Profile}
    (views : Models profile) :
    ((aarch64LinuxPolicy.models views).launchAdmitted file env ↔
      env.profile ∈ profiles ∧ Admissible .aarch64 env.profile h env.launch) ∧
    ∀ k, (aarch64LinuxPolicy.models views).stackAdequate file env k ↔
      StackProvision .aarch64 env.profile h env.launch k := by
  have hfile : parseWith env.profile file.size (readLE file) = .ok h := by
    rw [Elf64.LEBytes.size_of_agree agree, readLE_agree agree, hparse]
  have hH := Arm64ProcessLink.launchHeaders_eq hfile
  refine ⟨?_, fun k => ?_⟩
  · show (_ ∧ Admissible .aarch64 env.profile (launchHeaders file) env.launch) ↔ _
    rw [hH, Arm64ProcessLink.admissible_iff]
  · show StackProvision .aarch64 env.profile (launchHeaders file) env.launch k ↔ _
    rw [hH]
    exact Iff.rfl

/-- **A ready launch**, from the checker's parsed headers. -/
theorem runReady_of_parsed (agree : ∀ i, file.data[i]? = bytes.get i) {env : Env} {h : Headers}
    (hparse : parseWith env.profile bytes.length (readLEFrom bytes.get) = .ok h) {profile : Profile}
    (views : Models profile) (hp : env.profile ∈ profiles) (hready : env.stderrReady = true)
    (adm : Admissible .aarch64 env.profile h env.launch)
    (prov : StackProvision .aarch64 env.profile h env.launch profile.maxImageStackBytes) :
    RunReady (aarch64LinuxPolicy.models views) file env :=
  have hpol := policy_parsed agree hparse views
  ⟨⟨(hpol.2 _).mpr prov, hpol.1.mpr ⟨hp, adm⟩⟩, trivial, hready⟩

end Runs

/-- The bytes of an `LEBytes`, as the array the process reads. -/
def bytesOf (b : LEBytes) : ByteArray :=
  ⟨((List.range b.length).map fun i => UInt8.ofNat (b.value / 256 ^ i % 256)).toArray⟩

theorem bytesOf_agree (b : LEBytes) (i : Nat) : (bytesOf b).data[i]? = b.get i := by
  unfold bytesOf LEBytes.get
  simp only [List.getElem?_toArray, List.getElem?_map]
  split
  · next hi => rw [List.getElem?_eq_getElem (by simpa using hi), List.getElem_range]; rfl
  · next hi => rw [List.getElem?_eq_none (by simpa using hi)]; rfl

/-! ## The image is correct -/

variable {bytes : LEBytes} {cert : Arm64Check.Certificate} {file : ByteArray} {profile : Profile}
  {path : String} {core : Elab.Output} {o : Observation}

/-- A launch ready at the profile's stack bound runs as the certificate claims. -/
theorem runs_of_launchReady (ok : check bytes cert = true) (agree : ∀ i, file.data[i]? = bytes.get i)
    (views : Models profile) (window : cert.window ≤ profile.maxImageStackBytes) {env : Env}
    (hl : LaunchReady (aarch64LinuxPolicy.models views) file env) :
    RunsRefine env.profile.pageSize cert.bound (initialState file env) cert.observation := by
  obtain ⟨hs, hp, adm⟩ := hl
  refine runs ok agree hp adm ?_
  have hs' : StackProvision .aarch64 env.profile (launchHeaders file) env.launch
      profile.maxImageStackBytes := hs
  unfold StackProvision at hs' ⊢
  omega

theorem safe_of_runs {page bound : Nat} {s₀ q : State} {e : Expected} (hr : RunsRefine page bound s₀ e)
    (hq : Arm64Run.Steps page s₀ q) : Safe q := by
  refine ⟨fun msg => ?_, ?_, hr.stdout q hq⟩
  · by_cases hm : msg = "unmodeled syscall (svc)"
    · rw [hm]; exact hr.noRefused q hq
    · exact hr.noFault q hq msg hm
  · intro hill
    have hstop : q.status ≠ .Running := by rw [hill]; nofun
    rcases hr.ends q hq hstop with ⟨c, hc, -⟩ | hpipe
    · rw [hill] at hc; cases hc
    · rw [hill] at hpipe
      exact absurd hpipe (by decide)

theorem events_eq (o : Observation) : o.events = o.stderr.data.toList.map ProcessEvent.stderr := rfl

/-- **The image's executions refine the registered source evaluator's.** -/
theorem imageCorrect (ok : check bytes cert = true) (agree : ∀ i, file.data[i]? = bytes.get i)
    (views : Models profile) (window : cert.window ≤ profile.maxImageStackBytes)
    (obs : admittedCoreSemantics.observes (path, core) o)
    (reads : Reads cert.observation.status cert.observation.stderr o)
    (unique : ∀ o', Reads cert.observation.status cert.observation.stderr o' → o' = o) :
    ImageCorrect (aarch64LinuxPolicy.models views) admittedCoreSemantics path core file := by
  obtain ⟨p, pfin, pres⟩ := obs
  have ptrace := admitted_trace_of_result pres
  have pstderr := reads_stderr reads
  refine ⟨fun env hl => ?_, fun env hready => ?_, fun _ env hready => ?_⟩
  · -- Every finite execution is safe and its trace a prefix of the source's.
    have hr := runs_of_launchReady ok agree views window hl
    intro q ⟨start, hs, steps⟩
    change start = initialState file env at hs
    subst hs
    have hq := steps_machine steps
    refine ⟨safe_of_runs hr hq, fun e _ => ⟨runtimePermitted_all e, runtimePermitted_all e⟩,
      p, pfin, admitted_safe_of_result pres, ?_⟩
    obtain ⟨more, hm⟩ := stderr_prefix (hr.stderr q hq)
    refine ⟨more.map ProcessEvent.stderr, ?_⟩
    change (stderr q).map ProcessEvent.stderr ++ _ = _
    rw [ptrace, events_eq, pstderr, ← hm, List.map_append]
  · obtain ⟨hl, -, hready⟩ := hready
    change env.stderrReady = true at hready
    have hr := runs_of_launchReady ok agree views window hl
    refine ⟨fun q o' ⟨start, hs, steps⟩ hres => ?_, fun run ⟨h0, hsteps⟩ => ?_, fun q ⟨⟨start, hs, steps⟩, hno, hnores⟩ => ?_⟩
    · -- A result is the source's observation, with the source's trace.
      change start = initialState file env at hs
      subst hs
      obtain ⟨n, hn⟩ := steps_ready hready steps
      obtain ⟨c', hc', hreads⟩ := hres
      have hstop : q.status ≠ .Running := by rw [hc']; nofun
      obtain ⟨c, hc, hst, -, hse⟩ := hr.readyEnds n q hn hstop
      rw [hc] at hc'
      cases hc'
      rw [hst, stderr_exact hse] at hreads
      have e := unique o' hreads
      subst e
      refine ⟨p, pfin, pres, ?_⟩
      rw [ptrace]
      change _ = (stderr q).map ProcessEvent.stderr
      rw [events_eq, pstderr, stderr_exact hse]
    · -- No execution under the premise diverges.
      exfalso
      change run 0 = initialState file env at h0
      have chain : ∀ n k, ReadyRun env.profile.pageSize n (run k) (run (k + n)) := by
        intro n
        induction n with
        | zero => intro k; exact .refl _
        | succ n ih =>
          intro k
          have hk := hsteps k
          have := ih (k + 1)
          rw [show k + 1 + n = k + (n + 1) by omega] at this
          exact .head hk.1 (hk.2 hready) this
      have := hr.bounded (cert.bound + 1) (run (cert.bound + 1))
        (by have c := chain (cert.bound + 1) 0; rw [Nat.zero_add, h0] at c; exact c)
      omega
    · -- No execution under the premise is stuck.
      change start = initialState file env at hs
      subst hs
      obtain ⟨n, hn⟩ := steps_ready hready steps
      by_cases hrun : q.status = .Running
      · obtain ⟨v, hv, hrv⟩ := hr.readyProgress n q hn hrun
        exact hno v ⟨hv, fun _ => hrv⟩
      · obtain ⟨c, hc, hst, -, hse⟩ := hr.readyEnds n q hn hrun
        exact hnores o ⟨c, hc, by rw [hst, stderr_exact hse]; exact reads⟩
  · -- A ready launch observes the source's observation.
    obtain ⟨hl, -, hready⟩ := hready
    change env.stderrReady = true at hready
    have hr := runs_of_launchReady ok agree views window hl
    obtain ⟨n, u, hu, hstop⟩ := hr.stops
    obtain ⟨c, hc, hst, -, hse⟩ := hr.readyEnds n u hu hstop
    exact ⟨o, u, ⟨initialState file env, rfl, ready_steps hu⟩,
      c, hc, by rw [hst, stderr_exact hse]; exact reads⟩

/-- **The conditional-stack image claim of a checked image**, given a ready launch. -/
theorem imageClaim (ok : check bytes cert = true) (agree : ∀ i, file.data[i]? = bytes.get i)
    (views : Models profile) (window : cert.window ≤ profile.maxImageStackBytes)
    (obs : admittedCoreSemantics.observes (path, core) o)
    (reads : Reads cert.observation.status cert.observation.stderr o)
    (unique : ∀ o', Reads cert.observation.status cert.observation.stderr o' → o' = o)
    (ready : ∃ env, RunReady (aarch64LinuxPolicy.models views) file env) :
    ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models views) path core file :=
  ⟨⟨file, decode_of_check ok agree⟩, ready, imageCorrect ok agree views window obs reads unique, trivial⟩

/-- An observation read from an exit status and empty stderr is the return of that status. -/
theorem reads_returned {status : Nat} (hs : status < 256) {o : Observation} :
    Reads status [] o ↔ o = .returned (UInt8.ofNat status) ByteArray.empty := by
  constructor
  · intro h
    cases o with
    | returned st e =>
      obtain ⟨hst, -, he⟩ := h
      rw [he, ← hst]
      simp
    | trapped _ _ _ _ => exact absurd rfl h.2.1
    | startupRefused => exact h.elim
    | resourceExhausted => exact h.elim
  · rintro rfl
    exact ⟨by simp [Nat.mod_eq_of_lt hs], rfl, rfl⟩

end Concrete.NativeImage.Arm64Claim
