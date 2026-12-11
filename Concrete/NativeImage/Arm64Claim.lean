import Concrete.Certificate
import Concrete.NativeImage.Arm64Check
import Concrete.NativeImage.Reference

/-!
# The image claim of a checked aarch64-linux image (R-0754, milestone 2, step 5)

`imageCorrect`: if the final-image checker accepts an image (`Arm64Check.check`) with a certificate
whose expected observation reads as an observation of the Slice 0 source semantics
(`Slice0Source.Execution`, the semantics `Slice0EndToEnd.registered_refines` is stated against) at a
source project and program, then the image is correct (`ImageTheorem.ImageCorrect`) against that
semantics at the certificate's checked stack window (`imageCorrect`), for the registered
aarch64-linux process (`ImageTheorem.aarch64LinuxReference`) under the aarch64-linux policy
(`ImageTheorem.aarch64LinuxPolicy`), with any intermediate views:

- every finite execution of every admitted launch whose stack mapping reaches the window below the
  stack pointer is safe (no fault, no `SIGILL`, empty stdout), and its stderr is a prefix of the
  source's;
- every maximal execution of such a launch that is also ready (stderr accepts writes) ends in the
  source's observation, with the source's trace; none diverges and none is stuck;
- every such ready launch observes something.

The checker's soundness (`Arm64Check.check_sound`) gives each of these for the decoded machine's
entry state (`Arm64ProcessLink.decodedInitial`, `runs`), and the decoded-process bridge
(`Arm64ProcessLink.prefixSafety_iff`, `maximalRefinement_iff`, `observes_iff`) carries them to the
process. The same bridge discharges the image premises relating the two
(`ImagePremises.decoder`, `decodedExecution`, `decodedLiveness`) for any image with a claim
(`decodedPremises`). The process's reading of an
observation is a function (`Arm64Process.Reads.unique`), so no uniqueness premise is needed.
`imageClaim` gives `ImageClaim.conditionalStack.proposition`, which is stated at the image's stack
demand (`Arm64Check.stackDemand`, the least window of a certificate `check` accepts for the bytes,
which the given certificate's window bounds): the least-window certificate makes the image correct
there, reading the same observation (`reads_of_accepted`); the decoding, the demand's bound by the
profile's image stack bound and a launch ready at the demand follow from the given certificate, its
window's bound and a launch ready at its window. The proved-stack claim is not available: the
stack's provisioning is the residual premise `P_stack_provision`, and an admitted launch may
provision less than the demand (`ConcreteChecks.NativeImage.ImageClaims`).
-/

namespace Concrete.NativeImage.Arm64Claim

open Arm64
open ConcreteSpec.Transition
open Concrete.Contracts
open Concrete.ImageTheorem
open Concrete.Certificate (ImageClaim)
open Concrete.NativeImage.Elf64 (LEBytes parseWith readLE readLEFrom Headers arm64Profiles)
open Concrete.NativeImage.LinuxEntry (Admissible StackProvision entryState)
open Concrete.NativeImage.Arm64Svc (Step ofEntry sigillStatus sigpipeStatus)
open Concrete.NativeImage.Arm64Run (StderrReady ReadyRun)
open Concrete.NativeImage.Arm64Refine (Expected RunsRefine ReadyEnd)
open Concrete.NativeImage.Arm64Check (check check_sound)
open Concrete.NativeImage.Arm64Process

/-- The aarch64-linux models on a profile of the aarch64-linux target, with the intermediate views
of `views`. -/
abbrev Models (profile : Profile) (aarch64 : profile.target = .aarch64Linux) :=
  NativeModels Env profile (aarch64LinuxReference profile.target aarch64)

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
  have hall : arm64Profiles.all (fun p => (parseWith p file.size (readLE file)).isOk) = true := by
    refine List.all_eq_true.mpr fun p hp => ?_
    obtain ⟨h, hparse, -⟩ := check_sound bytes cert ok p hp
    rw [Elf64.LEBytes.size_of_agree agree, readLE_agree agree, hparse]
    rfl
  simp only [Arm64ProcessLink.decode, hall, ite_true]

/-- **Every launch the policy admits with the certificate's window provisioned runs as the
certificate claims**, from the decoded machine's entry state (`Arm64ProcessLink.decodedInitial`). -/
theorem runs (ok : check bytes cert = true) (agree : ∀ i, file.data[i]? = bytes.get i) {env : Env}
    (hp : env.profile ∈ arm64Profiles)
    (adm : Admissible .aarch64 env.profile (launchHeaders file) env.launch)
    (prov : StackProvision .aarch64 env.profile (launchHeaders file) env.launch cert.window) :
    RunsRefine env.profile.pageSize cert.bound
      (Arm64ProcessLink.decodedInitial (Arm64ProcessLink.decode file, env)) cert.observation := by
  obtain ⟨h, hparse, hall⟩ := check_sound bytes cert ok env.profile hp
  have hfile : parseWith env.profile file.size (readLE file) = .ok h := by
    rw [Elf64.LEBytes.size_of_agree agree, readLE_agree agree, hparse]
  have hH := Arm64ProcessLink.launchHeaders_eq hfile
  rw [decode_of_check ok agree]
  show RunsRefine _ _ (match parseWith env.profile file.size (readLE file) with
    | .ok h => _ | .error _ => _) _
  rw [hfile, funext agree]
  rw [hH] at adm prov
  exact hall env.launch env.vdso (Arm64ProcessLink.admissible_iff.mp adm) prov

/-- The launch judgments of the policy, on the checker's parsed headers. -/
theorem policy_parsed (agree : ∀ i, file.data[i]? = bytes.get i) {env : Env} {h : Headers}
    (hparse : parseWith env.profile bytes.length (readLEFrom bytes.get) = .ok h) {profile : Profile}
    {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ((aarch64LinuxPolicy.models views).launchAdmitted file env ↔
      env.profile ∈ arm64Profiles ∧ Admissible .aarch64 env.profile h env.launch) ∧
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
    {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) (hp : env.profile ∈ arm64Profiles) (hready : env.stderrReady = true)
    (adm : Admissible .aarch64 env.profile h env.launch) {k : Nat}
    (prov : StackProvision .aarch64 env.profile h env.launch k) :
    RunReadyAt (aarch64LinuxPolicy.models views) file env k :=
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
  {project : ConcreteSpec.Core.SourcePathSpan.Project} {program : ConcreteSpec.Surface0.Program}
  {o : Observation}

/-- A launch ready at the certificate's window runs as the certificate claims. -/
theorem runs_of_launchReady (ok : check bytes cert = true) (agree : ∀ i, file.data[i]? = bytes.get i)
    {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) {env : Env}
    (hl : LaunchReadyAt (aarch64LinuxPolicy.models views) file env cert.window) :
    RunsRefine env.profile.pageSize cert.bound
      (Arm64ProcessLink.decodedInitial (Arm64ProcessLink.decode file, env)) cert.observation :=
  have ⟨hs, hp, adm⟩ := hl
  runs ok agree hp adm hs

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

/-- **The image's executions refine the Slice 0 source semantics'**, at the certificate's window:
proved over the decoded machine, where the checker's runs are (`runs`), and carried to the process
by the decoded-process bridge (`Arm64ProcessLink.prefixSafety_iff`, `maximalRefinement_iff`,
`observes_iff`), in scope because the launch is admitted (an arm64 profile) and the checker accepted
the bytes (`decode_of_check`). -/
theorem imageCorrect (ok : check bytes cert = true) (agree : ∀ i, file.data[i]? = bytes.get i)
    {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64)
    (obs : ConcreteSpec.Slice0Source.Execution.observes (project, program) o)
    (reads : Reads cert.observation.status cert.observation.stderr o) :
    ImageCorrect (aarch64LinuxPolicy.models views) ConcreteSpec.Slice0Source.Execution
      (project, program) file cert.window := by
  obtain ⟨p, pfin, pres⟩ := obs
  have ptrace := ConcreteSpec.Slice0Source.terminal_trace pres
  have psafe : ConcreteSpec.Slice0Source.Execution.safe (project, program) p :=
    .inl (by rw [show ConcreteSpec.Slice0Source.observe (project, program) p = some o from pres]; rfl)
  have pstderr := reads_stderr reads
  have hd := decode_of_check ok agree
  refine ⟨fun env hl => ?_, fun env hready => ?_, fun _ env hready => ?_⟩
  · -- Every finite execution is safe and its trace a prefix of the source's.
    have hr := runs_of_launchReady ok agree views hl
    refine (Arm64ProcessLink.prefixSafety_iff hl.2.1 hd).mpr ?_
    intro q ⟨start, hs, steps⟩
    change start = Arm64ProcessLink.decodedInitial (Arm64ProcessLink.decode file, env) at hs
    subst hs
    have hq := steps_machine steps
    obtain ⟨more, hm⟩ := stderr_prefix (hr.stderr q hq)
    have hpre : TracePrefix (Arm64ProcessLink.decodedProcess.trace (file, env) q)
        (ConcreteSpec.Slice0Source.Execution.trace (project, program) p) := by
      refine ⟨more.map ProcessEvent.stderr, ?_⟩
      change (stderr q).map ProcessEvent.stderr ++ _ = _
      rw [ptrace, pstderr, ← hm, List.map_append]
      rfl
    obtain ⟨start, hstart, psteps⟩ := pfin
    change start = ConcreteSpec.Slice0Source.start program at hstart
    subst hstart
    refine ⟨safe_of_runs hr hq, fun e he => ⟨⟨p, psteps, ?_⟩, runtimePermitted_all e⟩,
      p, ⟨_, rfl, psteps⟩, psafe, hpre⟩
    obtain ⟨suffix, hsuffix⟩ := hpre
    show e ∈ ConcreteSpec.Slice0Source.Execution.trace (project, program) p
    rw [← hsuffix]
    exact List.mem_append_left _ he
  · obtain ⟨hl, -, hready⟩ := hready
    change env.stderrReady = true at hready
    have hr := runs_of_launchReady ok agree views hl
    refine (Arm64ProcessLink.maximalRefinement_iff hl.2.1 hd).mpr ?_
    refine ⟨fun q o' ⟨start, hs, steps⟩ hres => ?_, fun run ⟨h0, hsteps⟩ => ?_, fun q ⟨⟨start, hs, steps⟩, hno, hnores⟩ => ?_⟩
    · -- A result is the source's observation, with the source's trace.
      change start = Arm64ProcessLink.decodedInitial (Arm64ProcessLink.decode file, env) at hs
      subst hs
      obtain ⟨n, hn⟩ := steps_ready hready steps
      obtain ⟨c', hc', hreads⟩ := hres
      have hstop : q.status ≠ .Running := by rw [hc']; nofun
      obtain ⟨c, hc, hst, -, hse⟩ := hr.readyEnds n q hn hstop
      rw [hc] at hc'
      cases hc'
      rw [hst, stderr_exact hse] at hreads
      have e := Reads.unique hreads reads
      subst e
      refine ⟨p, pfin, pres, ?_⟩
      rw [ptrace]
      change _ = (stderr q).map ProcessEvent.stderr
      rw [pstderr, stderr_exact hse]
    · -- No execution under the premise diverges.
      exfalso
      change run 0 = Arm64ProcessLink.decodedInitial (Arm64ProcessLink.decode file, env) at h0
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
      change start = Arm64ProcessLink.decodedInitial (Arm64ProcessLink.decode file, env) at hs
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
    have hr := runs_of_launchReady ok agree views hl
    obtain ⟨n, u, hu, hstop⟩ := hr.stops
    obtain ⟨c, hc, hst, -, hse⟩ := hr.readyEnds n u hu hstop
    exact ⟨o, (Arm64ProcessLink.observes_iff hl.2.1 hd o).mpr
      ⟨u, ⟨_, rfl, ready_steps hu⟩, c, hc, by rw [hst, stderr_exact hse]; exact reads⟩⟩

/-- **Accepted certificates read the same observation** at a launch ready at the larger window: the
ready execution that stops (`RunsRefine.stops`) ends in each certificate's exit status and stderr. -/
theorem reads_of_accepted {bytes' : LEBytes} {cert' : Arm64Check.Certificate}
    (ok : check bytes cert = true) (agree : ∀ i, file.data[i]? = bytes.get i)
    (ok' : check bytes' cert' = true) (agree' : ∀ i, file.data[i]? = bytes'.get i)
    {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) {env : Env}
    (ready : RunReadyAt (aarch64LinuxPolicy.models views) file env cert.window)
    (le : cert'.window ≤ cert.window)
    (reads : Reads cert.observation.status cert.observation.stderr o) :
    Reads cert'.observation.status cert'.observation.stderr o := by
  obtain ⟨hl, -, -⟩ := ready
  have hr := runs_of_launchReady ok agree views hl
  have hr' := runs_of_launchReady ok' agree' views
    ⟨aarch64LinuxPolicy_stackMonotone profile file env le hl.1, hl.2⟩
  obtain ⟨n, u, hu, hstop⟩ := hr.stops
  obtain ⟨c, hc, hst, -, hse⟩ := hr.readyEnds n u hu hstop
  obtain ⟨c', hc', hst', -, hse'⟩ := hr'.readyEnds n u hu hstop
  rw [hc] at hc'
  cases hc'
  rw [← hst', hst, ← stderr_exact hse', stderr_exact hse]
  exact reads

/-- **The conditional-stack image claim of a checked image**, given that the certificate's window is
within the profile's image stack bound and a launch ready at that window. The claim is at the image's
stack demand (`Arm64Check.stackDemand`, the least window `check` accepts for the bytes), which the
certificate's window bounds (`Arm64Check.stackDemand_le`): the image is correct there by the
least-window certificate (`imageCorrect`), whose observation is the given certificate's
(`reads_of_accepted`), and the ready launch provides it (`aarch64LinuxPolicy_stackMonotone`). -/
theorem imageClaim (ok : check bytes cert = true) (agree : ∀ i, file.data[i]? = bytes.get i)
    {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) (window : cert.window ≤ profile.maxImageStackBytes)
    (obs : ConcreteSpec.Slice0Source.Execution.observes (project, program) o)
    (reads : Reads cert.observation.status cert.observation.stderr o)
    (ready : ∃ env, RunReadyAt (aarch64LinuxPolicy.models views) file env cert.window) :
    ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models views) project program file := by
  obtain ⟨stack, demand, le⟩ := Arm64Check.stackDemand_le agree ok
  obtain ⟨⟨bytes', cert', agree', ok', rfl⟩, -⟩ := Arm64Check.stackDemand_spec demand
  obtain ⟨env, hready⟩ := ready
  have ⟨⟨hs, adm⟩, live, available⟩ := hready
  exact ⟨⟨file, decode_of_check ok agree⟩, ⟨o, obs⟩, cert'.window, demand, Nat.le_trans le window,
    ⟨env, ⟨aarch64LinuxPolicy_stackMonotone profile file env le hs, adm⟩, live, available⟩,
    imageCorrect ok' agree' views obs (reads_of_accepted ok agree ok' agree' views hready le reads),
    trivial⟩

/-- **The image step of a claim under the aarch64-linux policy**: the claim transports to the
composed theorem's source-to-image correspondence (`Premises.SourceImageObservations`), whose
readiness is at the image's stack demand. -/
theorem sourceImage {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64)
    {claim : ImageClaim}
    (holds : claim.proposition (aarch64LinuxPolicy.models views) project program file) :
    Premises.SourceImageObservations (aarch64LinuxPolicy.models views) project program file :=
  ImageClaim.sourceImageObservations holds

/-- **The decoded-process image premises of a claim under the aarch64-linux policy**: the fields
`ImagePremises.decoder`, `decodedExecution` and `decodedLiveness` hold for an image with a claim. The
claim decodes the image, and at its stack demand (where every `LaunchReady` launch is ready,
`launchReady_iff`) the image is correct, so the process's finite states are safe and none is stuck;
the decoded-process bridge (`Arm64ProcessLink.decoderPrefixSafety`, `decodedMaximalRefinement`,
`decodedLiveness`) gives the three fields from these. -/
theorem decodedPremises {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64)
    {claim : ImageClaim}
    (holds : claim.proposition (aarch64LinuxPolicy.models views) project program file) :
    (∀ env, LaunchReady (aarch64LinuxPolicy.models views) file env →
      (∃ decoded, (aarch64LinuxReference profile.target aarch64).decode file = some decoded) ∧
      PrefixSafety (aarch64LinuxReference profile.target aarch64).decodedProcess
        (aarch64LinuxPolicy.models views).process (file, env) (file, env)) ∧
    (∀ env, RunReady (aarch64LinuxPolicy.models views) file env →
      MaximalRefinement (aarch64LinuxReference profile.target aarch64).decodedProcess
        (aarch64LinuxPolicy.models views).process (file, env) (file, env)) ∧
    (∀ env, RunReady (aarch64LinuxPolicy.models views) file env →
      (∃ o, (aarch64LinuxReference profile.target aarch64).decodedProcess.observes (file, env) o) →
      ∃ o, (aarch64LinuxPolicy.models views).process.observes (file, env) o) := by
  obtain ⟨⟨decoded, hdec⟩, -, stack, demand, -, -, correct, -⟩ := holds
  have hd := Arm64ProcessLink.decode_some hdec
  refine ⟨fun env ready => ?_, fun env ready => ?_, fun env ready observed => ?_⟩
  · have hl := (launchReady_iff demand).mp ready
    exact ⟨⟨decoded, hdec⟩, Arm64ProcessLink.decoderPrefixSafety hl.2.1 hd
      fun q f => (correct.1 env hl q f).1⟩
  · have hr := (runReady_iff demand).mp ready
    exact Arm64ProcessLink.decodedMaximalRefinement hr.1.2.1 hd (correct.2.1 env hr).2.2
  · have hl := (launchReady_iff demand).mp ready.1
    exact Arm64ProcessLink.decodedLiveness hl.2.1 hd observed

/-! ## Returned words at the image (obligation O-IW)

The runtime's `main` calls `concrete_body` and renders the low 32 bits of `x0` at the return: a
word below 256 is the exit status, a word `256 + i` the diagnostic line `i` of the table linked
into the image, and any other word reaches `invalidLine` and `abort`. `ReturnWords` is that no
return into `main` (at the return address `ret` after the call) carries another word.
`BodySimulation` is the native body simulation milestone 3 owes (obligation O-IW,
`docs/proposals/final-image-decoder-plan.md`): every return into `main` is matched by a reachable
return of the LCB body with the same word. `returnWords_of_simulation` composes it with the LCB
level (`Slice0EndToEnd.registered_returnWords`): for an image built from a registered output, the
simulation gives `ReturnWords` against the table the output's runtime renders. The checked images
need no simulation: `Arm64Check.noAbort` excludes `abort` from them directly. -/

section ReturnWords

open Concrete.Interfaces (LCBInput Route Registry)

/-- The word `concrete_body` returns at a state: the low 32 bits of `x0`. -/
def returnWord (q : State) : Nat := (q.readReg64 Arm64.Reg.x0).toNat % 2 ^ 32

/-- **No return into `main` carries an invalid word**: at every running state of a launch whose
program counter is the return address `ret`, the returned word is below 256 or indexes the
`lines`-line diagnostic table. -/
def ReturnWords (file : ByteArray) (env : Env) (ret : BitVec 64) (lines : Nat) : Prop :=
  ∀ q, process.finite (file, env) q → q.status = .Running → q.pc = ret →
    returnWord q < 256 ∨ returnWord q - 256 < lines

/-- **The body simulation O-IW needs** (owed by milestone 3): every return into `main` of a launch
is matched by a reachable return of the LCB body of `output`, in `project`, returning the same
word. -/
def BodySimulation {profile : Concrete.Interfaces.Profile} (output : LCBInput profile)
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (file : ByteArray) (env : Env)
    (ret : BitVec 64) : Prop :=
  ∀ q, process.finite (file, env) q → q.status = .Running → q.pc = ret →
    ∃ s word, (LCBInput.Execution
        (ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0).operands.Event project).finite
        output (some s) ∧ LeanCompilerBackend.Verified.Source.step output.body s =
        .ok (.returned (.word word)) ∧
      word.toNat = returnWord q

/-- **O-IW at the image, from the body simulation.** For every successful registered run on an
LCB profile, an image whose returns into `main` the output's body simulates returns only valid
words, against the diagnostic table the output's runtime renders. -/
theorem returnWords_of_simulation {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (route : Route) {input : ConcreteSpec.StageInterface.Source}
    {output : LCBInput (Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)}
    (ran : (Registry.pipeline (Slice0EndToEnd.passes
      (Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)) route).run input = .ok output)
    {file : ByteArray} {ret : BitVec 64}
    (simulation : ∀ env, BodySimulation output input.project file env ret) :
    ∃ diagnostics, output.runtimeInput = (Backend.Runtime.qbeDiagnostics diagnostics).toUTF8 ∧
      ∀ env, ReturnWords file env ret diagnostics.length := by
  obtain ⟨diagnostics, rendered, words⟩ := Slice0EndToEnd.registered_returnWords route ran
  refine ⟨diagnostics, rendered, fun env q reached running atRet => ?_⟩
  obtain ⟨s, word, reachedBody, returns, same⟩ := simulation env q reached running atRet
  obtain ⟨word', hv, bound⟩ := words reachedBody returns
  injection hv with hw
  rw [← same, hw]
  exact bound

end ReturnWords

end Concrete.NativeImage.Arm64Claim
