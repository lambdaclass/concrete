import Concrete.Certificate
import Concrete.NativeImage.Arm64Check
import Concrete.NativeImage.Reference
import Concrete.NativeImage.ElfSymbols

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
demand (`Arm64Check.stackDemand`, the window of the certificate the bytes determine,
`Arm64Check.certificateOf`, when `check` accepts it): for that certificate the image is correct at
its window, and the decoding, the demand's bound by the profile's image stack bound and a launch
ready at the demand follow from the certificate, its window's bound and a launch ready at its
window. The proved-stack claim is not available: the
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

/-- **The conditional-stack image claim of a checked image**, for the certificate the image's bytes
determine (`Arm64Check.certificateOf`) when `check` accepts it, given that its window is within the
profile's image stack bound and a launch ready at that window. The image's stack demand
(`Arm64Check.stackDemand`) is that window (`Arm64Check.demand_spec`), and the image is correct there
(`imageCorrect`). -/
theorem imageClaim (derived : Arm64Check.certificateOf bytes = some cert) (ok : check bytes cert = true)
    (agree : ∀ i, file.data[i]? = bytes.get i)
    {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) (window : cert.window ≤ profile.maxImageStackBytes)
    (obs : ConcreteSpec.Slice0Source.Execution.observes (project, program) o)
    (reads : Reads cert.observation.status cert.observation.stderr o)
    (ready : ∃ env, RunReadyAt (aarch64LinuxPolicy.models views) file env cert.window) :
    ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models views) project program file :=
  ⟨⟨file, decode_of_check ok agree⟩, cert.window,
    (Arm64Check.stackDemand_of_agree agree).trans (Arm64Check.demand_spec.mpr ⟨cert, derived, ok, rfl⟩),
    window, ready, imageCorrect ok agree views obs reads, trivial⟩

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
  obtain ⟨⟨decoded, hdec⟩, stack, demand, -, -, correct, -⟩ := holds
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
into the image, and any other word reaches `invalidLine` and `abort`. The statement is bound to the
image, read from its own bytes, on both ends:

- the call (`callSite`): `main` is the target of the entry object's `bl main`; its first call
  (`firstCall`, reached through instructions that neither branch nor return) must call the image's
  `concrete_body`, the one symbol of that name, placed in an executable section
  (`ElfSymbols.placedNamed`); the return site is the address after that call. An image without such
  a call has no site, and the statement is then false;
- the table (`linkedTable`): what `main`'s return handler does with each word, as the image
  executes it. The reference run (the checker's, `Arm64Check.follow` under the 4 KiB profile) is
  followed to its first return from `concrete_body` into the return site (`bodyReturnAt`). From
  that state, with `x0` set to `256 + i`, the run is followed to its first `write_all` call
  (`dispatch`): the extent the call writes (`x0`, `x1`), the bytes the run's memory holds there at
  the call (`Arm64Run.readBytes`, so a handler that overwrites a line before writing it writes what
  it overwrote it with), and where it returns, either to `mov w0, #134; bl _exit` (a diagnostic
  line) or to `bl abort` (the invalid-word arm). The table is those bytes of each diagnostic arm for
  `i = 0, 1, ...`, and the arm after the last must be the invalid-word arm. Each arm's extent must be the extent of the image's `site{i}` object
  (`siteExtents`: every symbol named `site` and decimal digits is one of `site0`, ...,
  `site{n-1}`, each named once, placed in a data section, no two overlapping), so an ambiguous,
  gapped, unplaced or overlapping symbol table, and a handler that writes another extent than the
  symbol's, are refused (`none`). O-IW requires the table to be the lines of the table
  `output.runtimeInput` renders (`TableLinked`), so the bound on the word is the table the handler
  dispatches, not one the caller supplies.

**A return** is identified by the transfer itself (`BodyReturn`): a step of the machine from a
running state whose instruction lies in `concrete_body`'s extent to a state at the return site,
whatever the instruction (a `ret`, a branch, `br x30`), so every exit from the body into the site
is one. `ReturnWords` (the invariant milestone 3 proves) quantifies over every
execution of the machine relation (`Arm64Run.Steps`) from the process's entry state
(`Arm64Process.initialState`) in every environment whose launch Linux admits for the file
(`Arm64Process.Admitted`), provisioned or not and with stderr ready or not: at every such return
the returned word is below 256 or indexes the table. An environment Linux does not admit can place
the vDSO or the stack over a load, or read the loads through another page size, and so change what
the image executes (`ConcreteChecks.NativeImage.ReturnControls`). `ImageReturnWords` (the obligation) is stated
for an image, under the registered aarch64-linux policy (`aarch64LinuxPolicy.models views`): the
image has a call site, its table is the rendered one, some run-ready launch reaches such a return
(`Reaches`, so neither a site no execution returns to, nor a model that admits no launch, nor an
image without a stack demand satisfies it), and `ReturnWords`. It is not stated over the build's
handoff, which does not determine the image (`handoffs_relink`). `BodySimulation` is the native body
simulation milestone 3 owes (`docs/proposals/final-image-decoder-plan.md`): such a return is
reached, and every return of every execution is matched by a reachable return of the LCB body with
the same word (`ReturnsSimulate`). `returnWords_of_simulation` composes it and `TableLinked` with the
LCB level (`Slice0EndToEnd.registered_returnWords`). The checked images need no simulation for the absence of
`abort`: `Arm64Check.noAbort` excludes every reachable UDF word from them, which says nothing of the
returned word. -/

section ReturnWords

open Concrete.Interfaces (LCBInput Route Registry)
open Concrete.NativeImage.Arm64Launch (classify refState)
open Concrete.NativeImage.Arm64Check (follow demandFuel)
open Concrete.NativeImage.Arm64WriteAll (Backend writeAllCall tailAt blAt)

/-- The word `concrete_body` returns at a state: the low 32 bits of `x0`. -/
def returnWord (q : State) : Nat := (q.readReg64 Arm64.Reg.x0).toNat % 2 ^ 32

/-- `main`, in the image's memory `M` with entry `E`: the target of the entry object's `bl main`. -/
def mainAt (M : Memory) (E : BitVec 64) : Option (BitVec 64) :=
  (Arm64WriteAll.blAt M E).map (E + ·)

/-- **The first call** from `a`, scanning at most `n` instructions: the target of the first `bl` and
the address after it, through covered forms (`Arm64Launch.classify`) that neither branch, return
nor make a system call; `none` if one of those, or an uncovered word, comes first. -/
def firstCall (M : Memory) : Nat → BitVec 64 → Option (BitVec 64 × BitVec 64)
  | 0, _ => none
  | n + 1, a =>
    match (Arm64Sym.decodedAt M a).bind classify with
    | some (.bl off) => some (a + off, a + 4)
    | some (.b _) | some (.bCond ..) | some (.cbz ..) | some (.tbz ..) | some (.ret _) | some .svc =>
      none
    | some _ => firstCall M n (a + 4)
    | none => none

/-- The instructions `callSite` scans from `main`'s entry. -/
def mainScan : Nat := 16

/-- The symbol `main` calls. -/
def bodySymbol : String := "concrete_body"

/-- `callSite` on the parsed headers `h`, the bytes `get` and the image's sections and symbols. -/
def callSiteIn (h : Headers) (get : Nat → Option UInt8) (t : ElfSymbols.Table) :
    Option (ElfSymbols.Symbol × BitVec 64) :=
  let M := Arm64Check.imageMemory Elf64.aarch64Linux h get
  match (mainAt M (BitVec.ofNat 64 h.entry)).bind (firstCall M mainScan),
      ElfSymbols.placedNamed t true bodySymbol with
  | some (target, ret), some body => if target.toNat = body.value then some (body, ret) else none
  | _, _ => none

/-- `callSite` on the bytes `get` of length `len`. -/
def callSiteWith (len : Nat) (get : Nat → Option UInt8) : Option (ElfSymbols.Symbol × BitVec 64) :=
  match parseWith Elf64.aarch64Linux len (readLEFrom get), ElfSymbols.table len get with
  | .ok h, some t => callSiteIn h get t
  | _, _ => none

/-- **The image's call of `concrete_body`**, from its exact bytes: the image's `concrete_body`
symbol and the return site into `main`, the address after `main`'s first call (`firstCall` from
`mainAt`), whose target must be that symbol's value, in the image's memory as the checker's reader
loads it under the 4 KiB profile. -/
def callSite (file : ByteArray) : Option (ElfSymbols.Symbol × BitVec 64) :=
  callSiteWith file.size fun i => file.data[i]?

theorem callSite_of_agree {file : ByteArray} {bytes : LEBytes}
    (agree : ∀ i, file.data[i]? = bytes.get i) :
    callSite file = callSiteWith bytes.length bytes.get := by
  unfold callSite
  rw [Elf64.LEBytes.size_of_agree agree, funext agree]

/-- **A return from `body` into `ret`**: a step of the machine from a running state whose
instruction lies in `body`'s extent to a state at `ret`, whatever the instruction (a `ret`, a branch
to `ret`, `br x30`, ...): every transfer from the body into the return site. -/
def BodyReturn (page : Nat) (body : ElfSymbols.Symbol) (ret : BitVec 64) (p q : State) : Prop :=
  Step page p q ∧ p.status = .Running ∧ body.value ≤ p.pc.toNat ∧ p.pc.toNat < body.value + body.size ∧
    q.pc = ret

/-- **The return from `body` into `ret` at `p`**, computed: the state the executor's step takes a
running state in `body`'s extent to, if it is at `ret`. -/
def bodyReturnAt (page : Nat) (body : ElfSymbols.Symbol) (ret : BitVec 64) (p : State) : Option State :=
  if p.status = .Running ∧ body.value ≤ p.pc.toNat ∧ p.pc.toNat < body.value + body.size then
    match Arm64Run.next page .full p with
    | some q => if q.pc = ret then some q else none
    | none => none
  else none

theorem bodyReturn_of {page : Nat} {body : ElfSymbols.Symbol} {ret : BitVec 64} {p q : State}
    (h : bodyReturnAt page body ret p = some q) : BodyReturn page body ret p q := by
  unfold bodyReturnAt at h
  split at h
  · next inBody =>
    split at h
    · next t hn =>
      split at h
      · next at_ =>
        cases h
        exact ⟨Arm64Run.next_step hn, inBody.1, inBody.2.1, inBody.2.2, at_⟩
      · cases h
    · cases h
  · cases h

/-- The name of the runtime's data object holding diagnostic line `i` (`$site{i}` in
`Backend.Runtime.qbeDiagnostics`). -/
def siteName (i : Nat) : String := s!"site{i}"

/-- A name that is `site` followed by one or more decimal digits. -/
def siteLike (name : List UInt8) : Bool :=
  match name with
  | 0x73 :: 0x69 :: 0x74 :: 0x65 :: digits => !digits.isEmpty && digits.all fun d => 0x30 ≤ d && d ≤ 0x39
  | _ => false

/-- **The extents of the diagnostic-line objects**, in index order: with `n` the number of distinct
names of the form `site` followed by decimal digits, the extents of `site0`, ..., `site{n-1}`, each
the one symbol of its name and placed in a data section (`ElfSymbols.placedNamed`), no two
overlapping; `none` otherwise (a name two symbols share, a gap, a name not in canonical decimal, an
unplaced symbol or an overlap). -/
def siteExtents (t : ElfSymbols.Table) : Option (List (Nat × Nat)) :=
  ((List.range ((t.symbols.map (·.name)).filter siteLike).eraseDups.length).mapM fun i =>
      (ElfSymbols.placedNamed t false (siteName i)).map fun s => (s.value, s.size)).bind fun extents =>
    if extents.Pairwise (fun a b => a.1 + a.2 ≤ b.1 ∨ b.1 + b.2 ≤ a.1) then some extents else none

/-- `bl abort` at `R`: a `bl` whose target holds a UDF word. -/
def abortAt (M : Memory) (R : BitVec 64) : Bool :=
  match blAt M R with
  | some e => Arm64Sym.udfAt M (R + e)
  | none => false

/-- One arm of the return handler: the extent its `write_all` call writes (`x0`, `x1`), the bytes
the memory holds there at the call (`none` if one is unreadable), and whether the call returns to
the exit tail (`true`) or to `bl abort` (`false`). -/
structure Arm where
  buf : Nat
  size : Nat
  bytes : Option (List UInt8)
  exits : Bool

/-- **The arm of a `write_all` call at `s`**: `none` if no backend's `write_all` is called at `s`;
otherwise `some` of the arm, the bytes read from `s`'s memory (`Arm64Run.readBytes`), returning to
`mov w0, #134; bl _exit` (`tailAt .exit`) or to `bl abort`, or `some none` if it returns
elsewhere. -/
def armAt (page : Nat) (s : State) : Option (Option Arm) :=
  [Backend.llvm, Backend.lcb].findSome? fun be =>
    if writeAllCall be page s then
      let R := s.readReg64 (.gpr 0x1e#5)
      let buf := (s.readReg64 (.gpr 0#5)).toNat
      let size := (s.readReg64 (.gpr 1#5)).toNat
      let bytes := Arm64Run.readBytes s.mem buf size
      some (if tailAt .exit 134#16 s.mem R then some ⟨buf, size, bytes, true⟩
        else if abortAt s.mem R then some ⟨buf, size, bytes, false⟩ else none)
    else none

/-- **What the return handler does with the word `w`**: from the state `q` with `x0` set to `w`,
the run followed (`Arm64Check.follow`) to its first `write_all` call, and that call's arm
(`armAt`); `none` if it reaches none within `demandFuel` steps or the call returns elsewhere. -/
def dispatch (q : State) (w : Nat) : Option Arm :=
  match follow Elf64.aarch64Linux.pageSize (fun _ s => armAt Elf64.aarch64Linux.pageSize s) demandFuel
      (q.writeReg64 (.gpr 0#5) (BitVec.ofNat 64 w)) [] 0 0 with
  | some (.stopped (some arm), _) => some arm
  | _ => none

/-- **The state at the body's return**: where the reference run on the headers `h` and the bytes `get`
first returns from `body` into `ret` (`bodyReturnAt`); `none` if it does not within `demandFuel` steps. -/
def returnState (h : Headers) (get : Nat → Option UInt8) (body : ElfSymbols.Symbol) (ret : BitVec 64) :
    Option State :=
  let top := Elf64.aarch64Linux.userLimit
  match follow Elf64.aarch64Linux.pageSize
      (fun _ s => bodyReturnAt Elf64.aarch64Linux.pageSize body ret s) demandFuel
      (refState Elf64.aarch64Linux h get (top - LinuxEntry.stackExpand) top) [] top 0 with
  | some (.stopped q, _) => some q
  | _ => none

/-- The line the return handler writes from `q` for the `i`-th diagnostic object, at `extent`: the bytes
of the arm for the word `256 + i`, if it exits and writes exactly that extent. -/
def siteLine (q : State) : (Nat × Nat) × Nat → Option (List UInt8)
  | ((addr, size), i) =>
    match dispatch q (256 + i) with
    | some ⟨buf, n, some bytes, true⟩ => if buf = addr ∧ n = size then some bytes else none
    | _ => none

/-- The return handler aborts from `q` for the word after the last of `sites` diagnostic objects. -/
def endsAt (q : State) (sites : Nat) : Bool :=
  match dispatch q (256 + sites) with
  | some ⟨_, _, _, false⟩ => true
  | _ => false

/-- `linkedTable` on the parsed headers `h` and the bytes `get`. -/
def linkedTableIn (h : Headers) (get : Nat → Option UInt8) (t : ElfSymbols.Table) :
    Option (List (List UInt8)) := do
  let (body, ret) ← callSiteIn h get t
  let sites ← siteExtents t
  let q ← returnState h get body ret
  let lines ← sites.zipIdx.mapM (siteLine q)
  if endsAt q sites.length then some lines else none

/-- `linkedTable` on the bytes `get` of length `len`. -/
def linkedTableWith (len : Nat) (get : Nat → Option UInt8) : Option (List (List UInt8)) :=
  match parseWith Elf64.aarch64Linux len (readLEFrom get), ElfSymbols.table len get with
  | .ok h, some t => linkedTableIn h get t
  | _, _ => none

/-- **The diagnostic table `main`'s return handler dispatches**, from the image's exact bytes, as
the checker's reader loads it under the 4 KiB profile: for each `i`, the bytes the handler writes
for the word `256 + i` (`dispatch`, from the reference run's first return from `concrete_body`: the
bytes the run's memory holds at the `write_all` call), each from the extent of the image's `site{i}`
object (`siteExtents`), and the invalid-word arm for the word after the last; `none` if the image
has no such call site, return, table or arms, or a line is unreadable at its call. -/
def linkedTable (file : ByteArray) : Option (List (List UInt8)) :=
  linkedTableWith file.size fun i => file.data[i]?

theorem linkedTable_of_agree {file : ByteArray} {bytes : LEBytes}
    (agree : ∀ i, file.data[i]? = bytes.get i) :
    linkedTable file = linkedTableWith bytes.length bytes.get := by
  unfold linkedTable
  rw [Elf64.LEBytes.size_of_agree agree, funext agree]

/-- The lines of the table `diagnostics`, as the runtime renders them (each line's UTF-8 bytes). -/
def tableLines (diagnostics : List String) : List (List UInt8) :=
  diagnostics.map (·.toUTF8.data.toList)

variable {profile : Profile} {aarch64 : profile.target = .aarch64Linux}

/-- **A run-ready launch returns from `body` into `ret`**: some launch of the image is run-ready (so
the image has a stack demand and the model admits the launch), and some execution of it reaches a
return from `body` into `ret` (`BodyReturn`). -/
def Reaches (n : Models profile aarch64) (file : ByteArray) (body : ElfSymbols.Symbol)
    (ret : BitVec 64) : Prop :=
  ∃ env, RunReady n file env ∧ ∃ p q, process.finite (file, env) p ∧
    BodyReturn env.profile.pageSize body ret p q

/-- **No return from `body` into `ret` carries an invalid word**: in every environment whose launch
Linux admits for the file (`Arm64Process.Admitted`: an arm64 profile, and a launch admissible for
the file's headers, so the initial memory holds the loads' bytes at their pages under the stack and
vDSO), at every return from `body` into `ret` (`BodyReturn`) of every execution of the machine
relation from the process's entry state, the returned word is below 256 or indexes the `lines`-line
diagnostic table. The environment is not otherwise constrained: its stack provisioning, its vDSO
bytes and whether stderr accepts writes are arbitrary. -/
def ReturnWords (file : ByteArray) (body : ElfSymbols.Symbol) (ret : BitVec 64) (lines : Nat) :
    Prop :=
  ∀ env : Env, Admitted file env → ∀ p q : State,
    Arm64Run.Steps env.profile.pageSize (initialState file env) p →
    BodyReturn env.profile.pageSize body ret p q → returnWord q < 256 ∨ returnWord q - 256 < lines

/-- **The table linked into the image is the rendered one** (owed by milestone 3): every table
`diagnostics` whose rendering is `output.runtimeInput` is the table the image's return handler
dispatches (`linkedTable`). -/
def TableLinked (output : LCBInput (Premises.RegistryLCBProfile profile)) (file : ByteArray) : Prop :=
  ∀ diagnostics, output.runtimeInput = (Backend.Runtime.qbeDiagnostics diagnostics).toUTF8 →
    linkedTable file = some (tableLines diagnostics)

/-- **Every return from the body simulates the LCB body** (owed by milestone 3, plan steps 4 and 5):
every return from `body` into `ret`, of every execution of the machine relation in every environment
whose launch Linux admits for the file (`Arm64Process.Admitted`, as in `ReturnWords`), is matched by
a reachable return of the LCB body of `output`, in `project`, returning the same word. -/
def ReturnsSimulate (output : LCBInput (Premises.RegistryLCBProfile profile))
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (file : ByteArray) (body : ElfSymbols.Symbol)
    (ret : BitVec 64) : Prop :=
  ∀ env : Env, Admitted file env → ∀ p q : State,
    Arm64Run.Steps env.profile.pageSize (initialState file env) p →
    BodyReturn env.profile.pageSize body ret p q →
    ∃ s word, (LCBInput.Execution
        (ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0).operands.Event project).finite
        output (some s) ∧ LeanCompilerBackend.Verified.Source.step output.body s =
        .ok (.returned (.word word)) ∧
      word.toNat = returnWord q

/-- **The body simulation O-IW needs** (owed by milestone 3), under the registered aarch64-linux
policy (`aarch64LinuxPolicy.models views`): a run-ready launch returns from `body` into `ret`
(`Reaches`), and every return simulates the LCB body of `output` (`ReturnsSimulate`). -/
def BodySimulation (output : LCBInput (Premises.RegistryLCBProfile profile))
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (views : Models profile aarch64)
    (file : ByteArray) (body : ElfSymbols.Symbol) (ret : BitVec 64) : Prop :=
  Reaches (aarch64LinuxPolicy.models views) file body ret ∧ ReturnsSimulate output project file body ret

/-- **O-IW at the image** (stated here, proved by milestone 3), for an image `file` under the
registered aarch64-linux policy (`aarch64LinuxPolicy.models views`; a model that admits no launch
reaches nothing, `ConcreteChecks.NativeImage.ImageClaims.suppressed_unreached`): the image calls its
`concrete_body` from `main` (`callSite`), the table `output.runtimeInput` renders is the table the
image's return handler dispatches (`linkedTable`), a run-ready launch returns from the body into the
return site (`Reaches`), and no return there, in any execution from a launch Linux admits for the
image (`ReturnWords`), carries a word outside that table. Everything it names is read from the
image's bytes; nothing is read from the build that produced it (`handoffs_relink`). -/
def ImageReturnWords (views : Models profile aarch64)
    (output : LCBInput (Premises.RegistryLCBProfile profile)) (file : ByteArray) : Prop :=
  ∃ body ret diagnostics, callSite file = some (body, ret) ∧
    output.runtimeInput = (Backend.Runtime.qbeDiagnostics diagnostics).toUTF8 ∧
    linkedTable file = some (tableLines diagnostics) ∧
    Reaches (aarch64LinuxPolicy.models views) file body ret ∧ ReturnWords file body ret diagnostics.length

/-- **O-IW at the image, from the body simulation.** For every successful registered run on an LCB
profile, an image that holds the rendered table (`TableLinked`) and has a call site at whose return
the output's body simulates it under the registered policy (`BodySimulation`) satisfies O-IW there
(`ImageReturnWords`). -/
theorem returnWords_of_simulation (views : Models profile aarch64) (route : Route)
    {input : ConcreteSpec.StageInterface.Source}
    {output : LCBInput (Premises.RegistryLCBProfile profile)}
    (ran : (Registry.pipeline (Slice0EndToEnd.passes (Premises.RegistryLCBProfile profile)) route).run
      input = .ok output)
    {file : ByteArray} {body : ElfSymbols.Symbol} {ret : BitVec 64}
    (linked : TableLinked output file) (site : callSite file = some (body, ret))
    (simulation : BodySimulation output input.project views file body ret) :
    ImageReturnWords views output file := by
  obtain ⟨reaches, simulates⟩ := simulation
  obtain ⟨diagnostics, rendered, words⟩ := Slice0EndToEnd.registered_returnWords route ran
  refine ⟨body, ret, diagnostics, site, rendered, linked diagnostics rendered, reaches,
    fun env admitted p q reached returns => ?_⟩
  obtain ⟨s, word, reachedBody, stepped, same⟩ := simulates env admitted p q reached returns
  obtain ⟨word', hv, bound⟩ := words reachedBody stepped
  injection hv with hw
  rw [← same, hw]
  exact bound

/-! ### The handoff does not determine the image

`RegistryLCBHandoffs` constrains `build.image` only through the attested link
(`NativeTools.link`), an opaque tool's proposition, so the same handoff holds with any image linked
in its place (`handoffs_relink`). Milestone 3's first statement as the plan writes it, a call site
(and with it the table link and the body simulation) for the image of every build whose handoff
consumes the output, therefore holds of an output only when no build's handoff consumes it
(`siteObligation_vacuous`): the image with no bytes has no call site (`callSite_empty`). The bound
must come from the image's own bytes (a checked image), not from the handoff. -/

/-- **Relinking keeps the handoff**: a handoff from `output` to `build` is also a handoff to the build
with any `image` in its place, attested by tools that agree with `tools` except at the link, which
attests `image` exactly when `tools` attests `build.image`. -/
theorem handoffs_relink {tools : NativeTools} {resolve : ToolResolver}
    {output : LCBInput (Premises.RegistryLCBProfile profile)} {build : Premises.RegistryLCBBuild}
    (handoffs : Premises.RegistryLCBHandoffs profile tools resolve output build) (image : ByteArray) :
    Premises.RegistryLCBHandoffs profile
      { tools with link := fun pin binary objects inputs _ => tools.link pin binary objects inputs build.image }
      resolve output { build with image } := by
  obtain ⟨rev, ident, body, lower, asmBody, asmRuntime, ⟨pin, binary, inv, res, linked⟩⟩ := handoffs
  exact ⟨rev, ident, body, lower, asmBody, asmRuntime, ⟨pin, binary, inv, res, linked⟩⟩

/-- The image with no bytes has no call site: the ELF reader refuses it. -/
theorem callSite_empty : callSite ByteArray.empty = none := by decide

/-- **The call-site obligation over the handoff is vacuous.** If every build whose handoff consumes
`output` links an image with a call site, no build's handoff consumes `output`. -/
theorem siteObligation_vacuous {output : LCBInput (Premises.RegistryLCBProfile profile)}
    (sites : ∀ tools resolve build, Premises.RegistryLCBHandoffs profile tools resolve output build →
      ∃ body ret, callSite build.image = some (body, ret))
    (tools : NativeTools) (resolve : ToolResolver) (build : Premises.RegistryLCBBuild) :
    ¬ Premises.RegistryLCBHandoffs profile tools resolve output build := fun handoffs => by
  obtain ⟨body, ret, site⟩ := sites _ _ _ (handoffs_relink handoffs ByteArray.empty)
  rw [show ({ build with image := ByteArray.empty } : Premises.RegistryLCBBuild).image =
    ByteArray.empty from rfl, callSite_empty] at site
  cases site

end ReturnWords

/-! Equation owner lines (import fidelity, `scripts/checks/compiler/import_fidelity.sh`). -/
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Claim.callSiteIn._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Claim.callSiteWith._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Claim.tableLines.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Claim.bodyReturnAt.eq_1

end Concrete.NativeImage.Arm64Claim
