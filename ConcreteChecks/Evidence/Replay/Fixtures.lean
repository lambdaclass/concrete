import Concrete.Evidence.Produce
import Concrete.Driver.Slice0Registration
import ConcreteChecks.Evidence.Fixture

/-!
# Kernel replay controls: the LCB fixtures (R-0743 step 7d.4)

The inputs and the produced publication the LCB replay controls share
(`ConcreteChecks.Evidence.Replay`, header): the CLI's registration, the answer program in a project
whose manifest pins the language-rules version, the replay environment's 32-byte fixtures, and the
producer's publication of the checked build on `aarch64-macos` (`Produce.lcbPublish`: the body that
build publishes and the receipt recorded for it, from one run).
-/

namespace ConcreteChecks.Evidence.Replay

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

/-- The CLI's registration of Slice 0, with an evidence reader that accepts nothing (replay of a
driver-attested receipt reads no evidence). -/
def registry : ClaimRegistry := slice0Claims ⟨fun _ _ => False⟩

/-- The LCB instance key of `route` for Slice 0. -/
def key (route : Interfaces.Route) : Driver.InstanceKey :=
  ⟨ConcreteSpec.StageInterface.slice0, .lcb, route⟩

/-- The claim the registration records for the LCB key of `route`. -/
def claimFor (route : Interfaces.Route) : Driver.ClaimId :=
  ((registry.claims (key route)).map (·.claim)).getD ⟨key route, .anonymous, 0, 0⟩

/-- The claim the registration records for the checked LCB key. -/
def claim : Driver.ClaimId := claimFor .checked

/-- The production LCB profile on `target`, listing the invocations of the LCB plan's fixture pins
(`lcbPins`). -/
def profile (target : Backend.LCB.Target) : ImageTheorem.Profile :=
  ⟨target, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork,
   (lcbPins target).map (·.invocation)⟩

/-- The replay environment: fixture compiler and specification digests, no replay commands, one
execution-trust entry. -/
def env : Replay.Environment :=
  ⟨fixture .compiler 1, fixture .spec 2, [], ["fixture execution trust"]⟩

/-- The native digests: fixture object, link-input and executable digests. -/
def native : Replay.NativeDigests :=
  ⟨fixture .objectFile 3, fixture .objectFile 4, [fixture .linkInput 5, fixture .linkInput 6],
    fixture .executable 7⟩

/-- The project's root manifest: the language-rules pin alone, so the effective SSA work limit is the
compiler's default. -/
def manifest : ByteArray := "language-rules-version = \"0.1\"\n".toUTF8

/-- The registered run of `route` (checked unless given) on the answer program at the production
profile of `target`, through the sparse parse, handed to `f`. -/
def withRun {β : Type} (target : Backend.LCB.Target) (fallback : β)
    (f : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLCBProfile (profile target)) → β)
    (route : Interfaces.Route := .checked) : β :=
  match Driver.selectClaim registry (key route) ⟨Premises.RegistryLCBProfile (profile target), rfl⟩
      (claimFor route) with
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) route
        (Sanity.answerInput.stageSourceFor ConcreteSpec.StageInterface.slice0) with
    | some (.ok c) => f c
    | _ => fallback
  | .error _ => fallback

/-- The run's inputs (the build's but the published body) with route `route` and target `target`. -/
def publishing (route : Interfaces.Route) (target : Backend.LCB.Target) : Replay.RunInputs :=
  ⟨ConcreteSpec.StageInterface.slice0, route, target, Sanity.answerInput, some manifest, .empty, env, native⟩

/-- The verifier's inputs with route `route`, target `target` and published body `body`. -/
def build (route : Interfaces.Route) (target : Backend.LCB.Target) (body : ByteArray) :
    Replay.BuildInputs :=
  ⟨publishing route target, body⟩

/-- The producer's publication of the build of `route` on `aarch64-macos`: the body it publishes and
the receipt recorded for the inputs with that body, from one run (`Produce.lcbPublish`). -/
def publicationFor (route : Interfaces.Route) : Option (ByteArray × Receipt) :=
  Produce.lcbPublish registry (claimFor route) (profile .aarch64Macos) (lcbPins .aarch64Macos) (publishing route .aarch64Macos)

set_option maxRecDepth 100000

/-- The kernel evaluates the producer on the checked run: it publishes. -/
theorem published : (publicationFor .checked).isSome = true := by decide +kernel

/-- The checked build's publication. -/
def publication : ByteArray × Receipt := (publicationFor .checked).get published

/-- The checked build's published body: the in-process assembly of the run's output. -/
def bodyFile : ByteArray := publication.1

/-- The produced receipt of the checked build. -/
def receipt : Receipt := publication.2

/-- Another published body: the kernel's assembly with one more byte. -/
def otherBody : ByteArray := bodyFile.push 0x0a

/-- The checked term on the file of receipt `r`, with the verifier's inputs `i`. -/
def replay (i : Replay.BuildInputs) (r : Receipt) : Bool :=
  Replay.check registry ⟨i, Records.receiptFile.encode r⟩

/-- The checked build's publication, as the producer returns it. -/
theorem publication_eq : publicationFor .checked = some (bodyFile, receipt) :=
  (Option.some_get published).symm.trans (congrArg some (Prod.eta publication).symm)

/-- **What the checked term decides of a receipt with the produced certificate**
(`Produce.lcbPublish_check_fields`): with the published body, exactly the record limits, the
receipt's own fields and the admission of its two graphs against a Slice 0 run, which has no
SSA-pass fields (`Certificate.ssaFieldsOf_other`), so neither graph may hold an SSA-pass node. -/
theorem replay_fields {r : Receipt} (cert : r.certificate = receipt.certificate)
    (digest : r.certificateDigest = receipt.certificateDigest) :
    replay (build .checked .aarch64Macos bodyFile) r =
      (Records.within (Records.receiptFile.encode r) &&
        (decide (Replay.ReceiptFieldChecks env native.executable r .lcb) && decide (Replay.Admits none r))) := by
  obtain ⟨fields, other, -, hashed, decided⟩ := Produce.lcbPublish_check_fields publication_eq
  rw [other (by decide)] at decided
  exact decided (Replay.Regraphs.of_same hashed cert digest)

/-- The registration records a claim in the library's record format for the LCB key of each route,
and the project's manifest resolves to the default SSA work limit and image stack budget. -/
theorem claimFor_format : (claimFor .checked).format = Records.format ∧ (claimFor .unchecked).format = Records.format ∧
    (manifestSelection (some manifest)).map (·.2.2) =
      some (Driver.productionSSAWork, Driver.productionImageStackBytes) := by
  decide +kernel

/-- What a successful registered run gives `withRun`: the selection, the run through the sparse
parse, and `f` of its carriers. -/
theorem withRun_eval {target : Backend.LCB.Target} {route : Interfaces.Route}
    (ran : withRun target false (fun _ => true) route = true) :
    ∃ sel, Driver.selectClaim registry (key route) ⟨Premises.RegistryLCBProfile (profile target), rfl⟩
        (claimFor route) = .ok sel ∧
    ∃ c, Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) route
        (Sanity.answerInput.stageSourceFor ConcreteSpec.StageInterface.slice0) = some (.ok c) ∧
      ∀ {β : Type} (fallback : β) f, withRun target fallback f route = f c := by
  unfold withRun at ran ⊢
  split at ran
  · rename_i sel selected
    split at ran
    · rename_i c sparse
      refine ⟨sel, selected, c, sparse, fun fallback f => ?_⟩
      simp only
    · cases ran
  · cases ran

/-- The receipt recorded, without the producer's guards (`Produce.lcbRecord`), for the registered run
of `route` on `target` with the body `body` published, with no SSA-pass fields: the producer's
fields of a Slice 0 run (`Certificate.ssaFieldsOf_other`, used by `recordFor_check`). -/
def recordFor (route : Interfaces.Route) (target : Backend.LCB.Target) (body : ByteArray) : Option Receipt :=
  withRun target none (fun c =>
    Produce.lcbRecord (build route target body) (claimFor route) (profile target) (lcbPins target) c.bir c.output none) route

/-- The registration records a claim in the library's record format for the LCB key of every route. -/
theorem claimFor_format_of (route : Interfaces.Route) : (claimFor route).format = Records.format := by
  cases route
  · exact claimFor_format.1
  · exact claimFor_format.2.1

/-- A value `withRun` hands back from `f` (not the `none` fallback) comes from a successful
registered run. -/
theorem withRun_some {α : Type} {target : Backend.LCB.Target} {route : Interfaces.Route}
    {f : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLCBProfile (profile target)) → Option α}
    {a : α} (ran : withRun target none f route = some a) : withRun target false (fun _ => true) route = true := by
  unfold withRun at ran ⊢
  split at ran
  · split at ran
    · rfl
    · cases ran
  · cases ran

/-- A recorded receipt comes from a successful registered run. -/
theorem recordFor_ran {route : Interfaces.Route} {target : Backend.LCB.Target} {body : ByteArray} {r : Receipt}
    (recorded : recordFor route target body = some r) : withRun target false (fun _ => true) route = true :=
  withRun_some recorded

/-- **What the checked term decides of a recorded receipt** (`Produce.lcbRecord_check`): on the
inputs it was recorded for, within the record limits, exactly `kernelBody` of the run's output and the
published body. The run and the claim's format are the record's (`recordFor_ran`, `claimFor_format_of`). -/
theorem recordFor_check {route : Interfaces.Route} {target : Backend.LCB.Target} {body : ByteArray}
    {r : Receipt} (recorded : recordFor route target body = some r)
    (within : Records.within (Records.receiptFile.encode r) = true) :
    replay (build route target body) r =
      withRun target false (fun c => Replay.kernelBody (lcbPath target) c.output body) route := by
  obtain ⟨sel, selected, c, sparse, eval⟩ := withRun_eval (recordFor_ran recorded)
  unfold recordFor at recorded
  rw [eval] at recorded
  rw [eval]
  rw [← ssaFieldsOf_other (passes := sel.inst.passes sel.profile) c (by unfold key; exact (by decide : ConcreteSpec.StageInterface.slice0 ≠ ConcreteSpec.StageInterface.sliceOne))] at recorded
  exact Produce.lcbRecord_check (i := build route target body) selected sparse rfl (claimFor_format_of route)
    claimFor_format.2.2 ⟨rfl, rfl, rfl⟩ recorded within

/-- A recorded receipt records the claim of its route and the profile of its target. -/
theorem recordFor_certificate {route : Interfaces.Route} {target : Backend.LCB.Target} {body : ByteArray}
    {r : Receipt} (recorded : recordFor route target body = some r) :
    r.certificate.claim = claimFor route ∧ r.certificate.profile = profile target := by
  obtain ⟨_, _, c, _, eval⟩ := withRun_eval (recordFor_ran recorded)
  unfold recordFor at recorded
  rw [eval] at recorded
  exact Produce.lcbRecord_certificate recorded

end ConcreteChecks.Evidence.Replay
