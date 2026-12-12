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

- the call and its return site (`returnSite`): `main` is the target of the entry object's `bl main`;
  its first call (`firstCall`, reached through instructions that neither branch nor return) must
  call the image's `concrete_body`, the address of the one symbol of that name in the image's symbol
  table (`ElfSymbols.symbols`); the site is the address after that call. An image without such a
  call has no site, and the statement is then false;
- the table (`linkedTable`): the diagnostic lines the runtime's data objects `site0`, `site1`, ...
  (`Backend.Runtime.qbeDiagnostics`) hold in the loaded image, each the bytes of its symbol's extent,
  up to the first index with no such symbol. O-IW requires them to be the lines of the table
  `output.runtimeInput` renders (`TableLinked`), so the bound on the word is the table linked into
  the image, not one the caller supplies.

`ImageReturnWords` (the obligation milestone 3 proves) is that the image's table is the rendered one,
some run-ready launch reaches the site (`Reaches`, so neither an unreachable address, nor a model
that admits no launch, nor an image without a stack demand satisfies it), and no return there, in a
launch-ready execution, carries a word outside the table (`ReturnWords`, which also requires a
launch-ready environment). `BodySimulation` is the native body simulation milestone 3 owes
(`docs/proposals/final-image-decoder-plan.md`): the site is reached, and every return there is
matched by a reachable return of the LCB body with the same word. `returnWords_of_simulation`
composes it and `TableLinked` with the LCB level (`Slice0EndToEnd.registered_returnWords`). The
checked images need no simulation for the absence of `abort`: `Arm64Check.noAbort` excludes every
reachable UDF word from them, which says nothing of the returned word. -/

section ReturnWords

open Concrete.Interfaces (LCBInput Route Registry)
open Concrete.NativeImage.Arm64Launch (Form classify segCell)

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

/-- The instructions `returnSite` scans from `main`'s entry. -/
def mainScan : Nat := 16

/-- The symbol `main` calls. -/
def bodySymbol : String := "concrete_body"

/-- `returnSite` on the bytes `get` of length `len`. -/
def returnSiteWith (len : Nat) (get : Nat → Option UInt8) : Option (BitVec 64) :=
  match parseWith Elf64.aarch64Linux len (readLEFrom get), ElfSymbols.symbols len get with
  | .ok h, some table =>
    let M := Arm64Check.imageMemory Elf64.aarch64Linux h get
    match (mainAt M (BitVec.ofNat 64 h.entry)).bind (firstCall M mainScan),
        ElfSymbols.symbolNamed table bodySymbol with
    | some (target, ret), some body => if target.toNat = body.value then some ret else none
    | _, _ => none
  | _, _ => none

/-- **The image's return site into `main`**, from its exact bytes: the address after `main`'s call
of `concrete_body`, its first call (`firstCall` from `mainAt`), whose target must be the value of
the image's `concrete_body` symbol, in the image's memory as the checker's reader loads it under the
4 KiB profile. -/
def returnSite (file : ByteArray) : Option (BitVec 64) :=
  returnSiteWith file.size fun i => file.data[i]?

theorem returnSite_of_agree {file : ByteArray} {bytes : LEBytes}
    (agree : ∀ i, file.data[i]? = bytes.get i) :
    returnSite file = returnSiteWith bytes.length bytes.get := by
  unfold returnSite
  rw [Elf64.LEBytes.size_of_agree agree, funext agree]

/-- The name of the runtime's data object holding diagnostic line `i` (`$site{i}` in
`Backend.Runtime.qbeDiagnostics`). -/
def siteName (i : Nat) : String := s!"site{i}"

/-- The lines from index `i` on: the bytes of each `site{i}` symbol's extent, read by `byte`, up to
the first index with no such symbol (at most `n` more). -/
def tableFrom (table : List ElfSymbols.Symbol) (byte : Nat → Option UInt8) : Nat → Nat →
    Option (List (List UInt8))
  | 0, _ => none
  | n + 1, i =>
    match ElfSymbols.symbolNamed table (siteName i) with
    | none => some []
    | some s => do
      let line ← (List.range s.size).mapM fun j => byte (s.value + j)
      let rest ← tableFrom table byte n (i + 1)
      pure (line :: rest)

/-- `linkedTable` on the bytes `get` of length `len`. -/
def linkedTableWith (len : Nat) (get : Nat → Option UInt8) : Option (List (List UInt8)) :=
  match parseWith Elf64.aarch64Linux len (readLEFrom get), ElfSymbols.symbols len get with
  | .ok h, some table =>
    tableFrom table (fun a => match segCell Elf64.aarch64Linux h get a with
      | .data b _ _ => some b
      | _ => none) (table.length + 1) 0
  | _, _ => none

/-- **The diagnostic table linked into the image**, from its exact bytes: the lines the data
objects `site0`, `site1`, ... hold in the loaded image (as the checker's reader loads it under the
4 KiB profile), up to the first index with no such symbol; `none` if a symbol's extent is not
loaded or the image has no readable symbol table. -/
def linkedTable (file : ByteArray) : Option (List (List UInt8)) :=
  linkedTableWith file.size fun i => file.data[i]?

theorem linkedTable_of_agree {file : ByteArray} {bytes : LEBytes}
    (agree : ∀ i, file.data[i]? = bytes.get i) :
    linkedTable file = linkedTableWith bytes.length bytes.get := by
  unfold linkedTable
  rw [Elf64.LEBytes.size_of_agree agree, funext agree]

/-- The lines of the table `diagnostics`, as the runtime renders them (each line's UTF-8 bytes). -/
def tableLines (diagnostics : List String) : List (List UInt8) :=
  diagnostics.map (·.toUTF8.toList)

variable {profile : Profile} {aarch64 : profile.target = .aarch64Linux}

/-- **A run-ready launch reaches `ret`**: some launch of the image is run-ready (so the image has a
stack demand and the model admits the launch) and some execution of it reaches a running state at
`ret`. -/
def Reaches (n : Models profile aarch64) (file : ByteArray) (ret : BitVec 64) : Prop :=
  ∃ env, RunReady n file env ∧ ∃ q, process.finite (file, env) q ∧ q.status = .Running ∧ q.pc = ret

/-- **No return into `main` carries an invalid word**: some launch of the image is launch-ready,
and at every running state of a launch-ready execution whose program counter is the return site
`ret`, the returned word is below 256 or indexes the `lines`-line diagnostic table. -/
def ReturnWords (n : Models profile aarch64) (file : ByteArray) (ret : BitVec 64) (lines : Nat) :
    Prop :=
  (∃ env, LaunchReady n file env) ∧
  ∀ env, LaunchReady n file env → ∀ q, process.finite (file, env) q → q.status = .Running →
    q.pc = ret → returnWord q < 256 ∨ returnWord q - 256 < lines

/-- **The table linked into the image is the rendered one** (owed by milestone 3): every table
`diagnostics` whose rendering is `output.runtimeInput` is the image's linked table. -/
def TableLinked (output : LCBInput (Premises.RegistryLCBProfile profile)) (file : ByteArray) : Prop :=
  ∀ diagnostics, output.runtimeInput = (Backend.Runtime.qbeDiagnostics diagnostics).toUTF8 →
    linkedTable file = some (tableLines diagnostics)

/-- **The body simulation O-IW needs** (owed by milestone 3): a run-ready launch reaches `ret`,
and every return there of a launch-ready execution is matched by a reachable return of the LCB body
of `output`, in `project`, returning the same word. -/
def BodySimulation (output : LCBInput (Premises.RegistryLCBProfile profile))
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (n : Models profile aarch64)
    (file : ByteArray) (ret : BitVec 64) : Prop :=
  Reaches n file ret ∧
  ∀ env, LaunchReady n file env → ∀ q, process.finite (file, env) q → q.status = .Running →
    q.pc = ret →
    ∃ s word, (LCBInput.Execution
        (ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0).operands.Event project).finite
        output (some s) ∧ LeanCompilerBackend.Verified.Source.step output.body s =
        .ok (.returned (.word word)) ∧
      word.toNat = returnWord q

/-- **O-IW at the image** (stated here, proved by milestone 3): for the image the registered build
links from `output` (`Premises.RegistryLCBHandoffs`), the table `output.runtimeInput` renders is the
image's linked table (`linkedTable`), the image has a return site from `main`'s call of its
`concrete_body` (`returnSite`), a run-ready launch reaches it, and no return there carries a word
outside that table. -/
def ImageReturnWords (n : Models profile aarch64) (tools : NativeTools) (resolve : ToolResolver)
    (output : LCBInput (Premises.RegistryLCBProfile profile)) (build : Premises.RegistryLCBBuild) :
    Prop :=
  Premises.RegistryLCBHandoffs profile tools resolve output build →
    ∃ ret diagnostics, returnSite build.image = some ret ∧
      output.runtimeInput = (Backend.Runtime.qbeDiagnostics diagnostics).toUTF8 ∧
      linkedTable build.image = some (tableLines diagnostics) ∧
      Reaches n build.image ret ∧ ReturnWords n build.image ret diagnostics.length

/-- **O-IW at the image, from the body simulation.** For every successful registered run on an LCB
profile, if the image its registered build links holds the rendered table (`TableLinked`) and has a
return site at which the output's body simulates it (`BodySimulation`), O-IW holds at the image
(`ImageReturnWords`). -/
theorem returnWords_of_simulation (n : Models profile aarch64) (route : Route)
    {input : ConcreteSpec.StageInterface.Source}
    {output : LCBInput (Premises.RegistryLCBProfile profile)}
    (ran : (Registry.pipeline (Slice0EndToEnd.passes (Premises.RegistryLCBProfile profile)) route).run
      input = .ok output)
    {tools : NativeTools} {resolve : ToolResolver} {build : Premises.RegistryLCBBuild}
    (simulation : Premises.RegistryLCBHandoffs profile tools resolve output build →
      TableLinked output build.image ∧
        ∃ ret, returnSite build.image = some ret ∧ BodySimulation output input.project n build.image ret) :
    ImageReturnWords n tools resolve output build := by
  intro handoffs
  obtain ⟨linked, ret, site, reaches, simulates⟩ := simulation handoffs
  obtain ⟨diagnostics, rendered, words⟩ := Slice0EndToEnd.registered_returnWords route ran
  obtain ⟨env, ready, -⟩ := id reaches
  refine ⟨ret, diagnostics, site, rendered, linked diagnostics rendered, reaches,
    ⟨⟨env, ready.1⟩, fun env ready q reached running atRet => ?_⟩⟩
  obtain ⟨s, word, reachedBody, returns, same⟩ := simulates env ready q reached running atRet
  obtain ⟨word', hv, bound⟩ := words reachedBody returns
  injection hv with hw
  rw [← same, hw]
  exact bound

end ReturnWords

end Concrete.NativeImage.Arm64Claim
